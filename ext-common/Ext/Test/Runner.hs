{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
module Ext.Test.Runner
  ( RunError(..)
  , TestSummary(..)
  , TestInfo(..)
  , RunSuccess(..)
  , IsolatedSuccess(..)
  , matchesAnyGlob
  , run
  , runIsolated
  , runIsolatedWith
  , checkIsolated
  , checkIsolatedWith
  , checkWorkerMain
  , docsIsolated
  , docsIsolatedWith
  , docsWorkerMain
  , workerMain
  ) where

import qualified Control.Concurrent as Concurrent
import qualified Control.Concurrent.MVar as MVar
import qualified Control.Exception as Exception
import qualified Data.Aeson as JSON
import Data.Aeson ((.:), (.:?), (.=))
import qualified Data.ByteString.Lazy as LBS
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.NonEmptyList as NE
import qualified Data.Name as Name
import qualified BackgroundWriter
import qualified Elm.ModuleName as ModuleName
import qualified Elm.Docs as Docs
import qualified Ext.CompileProxy as CompileProxy
import qualified Ext.CompileHelpers.Generic as CompileHelpers
import qualified Watchtower.Live.Client as Client
import qualified Json.Encode as Encode
import qualified Json.Decode as Decode
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.ByteString.Builder as Builder
import qualified Ext.CompileMode
import qualified Ext.Test.Discover as Discover
import qualified Ext.Test.Parse as Parse
import qualified Ext.Test.Generate as Generate
import qualified Ext.Test.Compile as TestCompile
import qualified Ext.Test.Result.Report as TestReport
import qualified System.Directory as Dir
import qualified System.Environment as Env
import qualified System.Exit as Exit
import qualified System.FilePath as FP
import qualified System.IO as IO
import qualified System.IO.Temp as Temp
import qualified System.Process as Process
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS.Char8
import qualified Data.ByteString.UTF8 as UTF8
import qualified Ext.Test.Templates.Loader as Templates
import qualified Ext.Log
import qualified Gen.Javascript as Javascript
import qualified Gen.Generate as AppGenerate
import qualified Ext.Test.Result
import qualified System.Timeout as Timeout
import qualified Reporting.Exit as CompilerExit
import qualified Watchtower.Server.LSP.Protocol as LSP
import System.IO.Unsafe (unsafePerformIO)
import qualified Data.Time.Clock as Time
import System.Random (getStdRandom, random)
#ifndef mingw32_HOST_OS
import qualified System.Posix.Signals as Signals
#endif
-- Only depend on the LSP wire types, never on Watchtower state.


-- | Failure cases for running tests
data RunError
  = RunFailed String
  | TimedOut Int -- ^ seconds waited

data TestSummary = TestSummary
  { summaryTotal :: Int
  , summaryPassed :: Int
  , summaryFailed :: Int
  , summaryFailures :: [String]
  }

data TestInfo = TestInfo
  { tiSuites :: [(ModuleName.Raw, Name.Name)]
  , tiFiles :: [FilePath]
  , tiSummary :: TestSummary
  }

data RunSuccess = RunSuccess
  { info :: TestInfo
  , reports :: [Ext.Test.Result.Report]
  , seed :: Int
  , fuzz :: Int
  }


data IsolatedSuccess = IsolatedSuccess
  { isolatedRendered :: String
  , isolatedTestFiles :: [FilePath]
  , isolatedSummary :: TestSummary
  , isolatedSeed :: Int
  , isolatedFuzz :: Int
  , isolatedDurationMs :: Int
  }


data WorkerRequest = WorkerRequest
  { requestTimeoutSeconds :: Maybe Int
  , requestGlobs :: Maybe [String]
  , requestSeed :: Maybe Int
  , requestFuzz :: Maybe Int
  , requestRoot :: FilePath
  }


data WorkerResponse
  = WorkerSucceeded IsolatedSuccess
  | WorkerFailed String (Maybe Int)


instance JSON.ToJSON WorkerRequest where
  toJSON request = JSON.object
    [ "timeoutSeconds" .= requestTimeoutSeconds request
    , "globs" .= requestGlobs request
    , "seed" .= requestSeed request
    , "fuzz" .= requestFuzz request
    , "root" .= requestRoot request
    ]


instance JSON.FromJSON WorkerRequest where
  parseJSON = JSON.withObject "WorkerRequest" $ \obj ->
    WorkerRequest
      <$> obj .:? "timeoutSeconds"
      <*> obj .:? "globs"
      <*> obj .:? "seed"
      <*> obj .:? "fuzz"
      <*> obj .: "root"


instance JSON.ToJSON WorkerResponse where
  toJSON response =
    case response of
      WorkerSucceeded success -> JSON.object
        [ "status" .= ("ok" :: String)
        , "rendered" .= isolatedRendered success
        , "testFiles" .= isolatedTestFiles success
        , "total" .= summaryTotal (isolatedSummary success)
        , "passed" .= summaryPassed (isolatedSummary success)
        , "failed" .= summaryFailed (isolatedSummary success)
        , "failures" .= summaryFailures (isolatedSummary success)
        , "seed" .= isolatedSeed success
        , "fuzz" .= isolatedFuzz success
        , "durationMs" .= isolatedDurationMs success
        ]
      WorkerFailed message timeoutSeconds -> JSON.object
        [ "status" .= ("error" :: String)
        , "message" .= message
        , "timeoutSeconds" .= timeoutSeconds
        ]


instance JSON.FromJSON WorkerResponse where
  parseJSON = JSON.withObject "WorkerResponse" $ \obj -> do
    status <- obj .: "status"
    case (status :: String) of
      "ok" -> do
        summary <- TestSummary
          <$> obj .: "total"
          <*> obj .: "passed"
          <*> obj .: "failed"
          <*> obj .: "failures"
        WorkerSucceeded <$> (IsolatedSuccess
          <$> obj .: "rendered"
          <*> obj .: "testFiles"
          <*> pure summary
          <*> obj .: "seed"
          <*> obj .: "fuzz"
          <*> obj .: "durationMs")
      "error" -> WorkerFailed <$> obj .: "message" <*> obj .:? "timeoutSeconds"
      _ -> fail ("Unknown worker response status: " ++ status)

-- | Run tests. If a timeout (in seconds) is provided, enforce it; otherwise run without a timeout.
-- Optionally filter which tests run using glob patterns matched against
-- fully-qualified test IDs like \"Module.Submodule.testName\".
-- Optionally provide seed and fuzz (runs) values; if not provided, seed is randomly generated and fuzz defaults to 100.
run :: Maybe Int -> Maybe [String] -> Maybe Int -> Maybe Int -> FilePath -> IO (Either RunError RunSuccess)
run mSeconds mGlobs mSeed mFuzz root = do
  -- Generate seed if not provided
  actualSeed <- case mSeed of
    Just s -> pure s
    Nothing -> do
      s <- getStdRandom random
      pure (abs s)
  -- Use fuzz value or default to 100
  let actualFuzz = maybe 100 id mFuzz
  -- Optionally apply timeout to runNode
  let runWithTimeout root' = case mSeconds of
        Nothing -> fmap Just (runNode mGlobs actualSeed actualFuzz root')
        Just seconds -> Timeout.timeout (seconds * 1000000) (runNode mGlobs actualSeed actualFuzz root')
  let timeoutSeconds = maybe 0 id mSeconds
  r <- runWithTimeout root
  case r of
    Nothing ->
      pure (Left (TimedOut timeoutSeconds))
    Just (Left e) -> case e of
      Javascript.ThreadKilled ->
        pure (Left (TimedOut timeoutSeconds))
      Javascript.Other msg ->
        pure (Left (RunFailed msg))
    Just (Right (out, tests, testFiles)) ->
      case Ext.Test.Result.decodeReportsStrict out of
        Left e -> pure (Left (RunFailed e))
        Right reports -> do
          let allResults = concatMap (concatMap Ext.Test.Result.testRunResult . Ext.Test.Result.reportRuns) reports
          let total = length allResults
          let passed = length [ () | res <- allResults, case res of { Ext.Test.Result.Passed -> True; _ -> False } ]
          let failed = length [ () | res <- allResults, case res of { Ext.Test.Result.Failed{} -> True; _ -> False } ]
          -- Check for empty test results
          if total == 0 && not (null tests)
            then pure (Left (RunFailed "No test results returned (tests may have timed out or failed to execute)"))
            else do
              let failures =
                    take 100 $ map (take 4096) $
                    concatMap
                      (\rep ->
                         concatMap
                           (\run ->
                              let labelPath = List.intercalate " › " (Ext.Test.Result.testRunLabel run)
                              in [ labelPath ++ " - " ++ msg
                                 | res <- Ext.Test.Result.testRunResult run
                                 , case res of { Ext.Test.Result.Failed{} -> True; _ -> False }
                                 , let msg = case res of { Ext.Test.Result.Failed{ Ext.Test.Result.failureMessage = m } -> m; _ -> "" }
                                 ]
                           )
                           (Ext.Test.Result.reportRuns rep)
                      )
                      reports
              let summary = TestSummary total passed failed failures
              let info = TestInfo
                           { tiSuites = tests
                           , tiFiles = testFiles
                           , tiSummary = summary
                           }
              pure (Right (RunSuccess info reports actualSeed actualFuzz))


runIsolated :: Maybe Int -> Maybe [String] -> Maybe Int -> Maybe Int -> FilePath -> IO (Either RunError IsolatedSuccess)
runIsolated mSeconds mGlobs mSeed mFuzz root = do
  executable <- Env.getExecutablePath
  runIsolatedWith executable mSeconds mGlobs mSeed mFuzz root


runIsolatedWith :: FilePath -> Maybe Int -> Maybe [String] -> Maybe Int -> Maybe Int -> FilePath -> IO (Either RunError IsolatedSuccess)
runIsolatedWith executable mSeconds mGlobs mSeed mFuzz root =
  launchWorker executable "__elm-dev-test-worker"
    (WorkerRequest mSeconds mGlobs mSeed mFuzz root) decodeWorkerResponse


-- Serialize diagnostic, documentation and execution workers together. They must
-- not regenerate the same test manifest while another worker is compiling it.
{-# NOINLINE testWorkerLock #-}
testWorkerLock :: MVar.MVar ()
testWorkerLock = unsafePerformIO (MVar.newMVar ())


launchWorker :: JSON.ToJSON request => FilePath -> String -> request -> (FilePath -> IO (Either RunError a)) -> IO (Either RunError a)
launchWorker executable command request decodeResponse =
  Exception.handle workerIOFailure $
  MVar.withMVar testWorkerLock $ \_ ->
  Temp.withSystemTempDirectory "elm-dev-test-worker" $ \tempDir -> do
    environment <- Env.getEnvironment
    let requestPath = tempDir FP.</> "request.json"
        responsePath = tempDir FP.</> "response.json"
        stdoutPath = tempDir FP.</> "stdout"
        stderrPath = tempDir FP.</> "stderr"
        workerEnvironment =
          setEnvironmentVariable "MODE" (if command == "__elm-dev-test-docs-worker" then "memory" else "disk") $
          setEnvironmentVariable "GHCRTS"
            (if command == "__elm-dev-test-worker" then "-M1024m -N2" else "-M2048m -N2") $
            setEnvironmentVariable "NODE_OPTIONS" "--max-old-space-size=768" environment
    LBS.writeFile requestPath (JSON.encode request)
    exitCode <-
      IO.withBinaryFile stdoutPath IO.WriteMode $ \stdoutHandle ->
        IO.withBinaryFile stderrPath IO.WriteMode $ \stderrHandle ->
          Process.withCreateProcess
            ((Process.proc executable [command, requestPath, responsePath])
              { Process.std_in = Process.NoStream
              , Process.std_out = Process.UseHandle stdoutHandle
              , Process.std_err = Process.UseHandle stderrHandle
              , Process.create_group = True
              , Process.env = Just workerEnvironment
              })
            (\_ _ _ processHandle -> waitForProcessGroup processHandle)
    case exitCode of
      Exit.ExitSuccess -> decodeResponse responsePath
      Exit.ExitFailure code -> do
        stdout <- readIfPresent stdoutPath
        stderr <- readIfPresent stderrPath
        pure (Left (RunFailed ("Test worker exited with code " ++ show code ++ processDetails stdout stderr)))


workerIOFailure :: Exception.IOException -> IO (Either RunError a)
workerIOFailure problem =
  pure (Left (RunFailed ("Test worker I/O failed: " ++ Exception.displayException problem)))


-- The parent retains only rendered diagnostics, never Reactor errors (which can
-- reference source bytes, types and compiler graphs).
checkIsolated :: FilePath -> IO (Either RunError (Maybe (Map.Map FilePath [LSP.Diagnostic])))
checkIsolated root = do
  executable <- Env.getExecutablePath
  checkIsolatedWith executable root


checkIsolatedWith :: FilePath -> FilePath -> IO (Either RunError (Maybe (Map.Map FilePath [LSP.Diagnostic])))
checkIsolatedWith executable root =
  withCheckTimeout $ launchWorker executable "__elm-dev-test-check-worker"
    (WorkerRequest Nothing Nothing Nothing Nothing root) $ \responsePath -> do
      bytes <- readWorkerResponse responsePath
      pure $ case bytes of
        Left message -> Left (RunFailed message)
        Right contents ->
          case JSON.eitherDecodeStrict' contents of
            Left message -> Left (RunFailed ("Invalid test diagnostic response: " ++ message))
            Right result -> Right result
  where
    withCheckTimeout action = do
      result <- Timeout.timeout (900 * 1000000) action
      pure (maybe (Left (TimedOut 900)) id result)


checkWorkerMain :: (CompilerExit.Reactor -> Map.Map FilePath [LSP.Diagnostic]) -> FilePath -> FilePath -> IO ()
checkWorkerMain renderDiagnostics requestPath responsePath = do
  Ext.CompileMode.setModeDisk
  requestBytes <- LBS.readFile requestPath
  case JSON.eitherDecode requestBytes of
    Left message -> ioError (userError ("Invalid test diagnostic request: " ++ message))
    Right request -> do
      let root = requestRoot request
      generated <- AppGenerate.run root
      either (ioError . userError) pure generated
      files <- Discover.discoverTestFiles root
      result <- case files of
        [] -> pure (Right ())
        first : rest -> TestCompile.compile root (NE.List first rest)
      diagnostics <- case result of
        Right () -> pure Nothing
        Left problem ->
          let rendered = renderDiagnostics problem
          in if Map.null rendered
               then ioError (userError (CompilerExit.toString (CompilerExit.reactorToReport problem)))
               else pure (Just rendered)
      LBS.writeFile responsePath (JSON.encode diagnostics)

-- Documentation is test compilation too. Only the requested module's serialized
-- docs cross this boundary, not FileInfo thunks or the test dependency graph.
docsIsolated :: FilePath -> FilePath -> IO (Either RunError Docs.Documentation)
docsIsolated root path = do
  executable <- Env.getExecutablePath
  docsIsolatedWith executable root path

docsIsolatedWith :: FilePath -> FilePath -> FilePath -> IO (Either RunError Docs.Documentation)
docsIsolatedWith executable root path = do
  result <- Timeout.timeout (900 * 1000000) $
    launchWorker executable "__elm-dev-test-docs-worker" (root, path) $ \responsePath -> do
      response <- readWorkerResponse responsePath
      pure $ case response of
        Left message -> Left (RunFailed message)
        Right bytes ->
          case JSON.eitherDecodeStrict' bytes :: Either String (Either String Text.Text) of
            Left message -> Left (RunFailed ("Invalid test documentation response: " ++ message))
            Right (Left message) -> Left (RunFailed message)
            Right (Right encoded) ->
              case Decode.fromByteString Docs.decoder (Text.encodeUtf8 encoded) of
                Left _ -> Left (RunFailed "Invalid documentation in test worker response")
                Right docs -> Right docs
  pure (maybe (Left (TimedOut 900)) id result)

docsWorkerMain :: FilePath -> FilePath -> IO ()
docsWorkerMain requestPath responsePath = do
  requestBytes <- LBS.readFile requestPath
  request <- either (ioError . userError) pure (JSON.eitherDecode requestBytes)
  let (root, path) = request :: (FilePath, FilePath)
      context = root FP.</> "elm-stuff/elm-dev-test"
      flags = CompileHelpers.Flags CompileHelpers.Dev CompileHelpers.NoOutput CompileHelpers.DebuggerNone
  Ext.CompileMode.setModeMemory
  -- FileProxy's pure getMode is evaluated once. Choose memory before preparing
  -- the persisted test manifest, rather than trying to switch modes afterward.
  prepared <- TestCompile.prepare root [path]
  response <- case prepared of
    Left problem -> pure (Left problem)
    Right () -> do
      -- Full analysis is required even when disk artifacts are already warm.
      -- This process-local memory cache dies with the worker.
      (result, infos) <- CompileProxy.compileFullAnalysis context (NE.List path []) flags Nothing
      case result of
        Left problem -> pure (Left (CompilerExit.toString (CompilerExit.reactorToReport problem)))
        Right _ -> do
          entries <- mapM (\(file, fileInfo) -> do
            canonical <- Dir.canonicalizePath file
            pure (canonical, fileInfo)) (Map.toList infos)
          canonical <- Dir.canonicalizePath path
          pure $ case Map.lookup canonical (Map.fromList entries) of
            Just fileInfo | Just name <- Client.moduleName fileInfo, Just docs <- Client.docs fileInfo ->
              Right $ Text.decodeUtf8 $ LBS.toStrict $ Builder.toLazyByteString $
                Encode.encodeUgly (Docs.encode (Map.singleton name docs))
            _ -> Left ("Compilation succeeded but did not produce docs for " ++ path)
  LBS.writeFile responsePath (JSON.encode (response :: Either String Text.Text))


workerMain :: FilePath -> FilePath -> IO ()
workerMain requestPath responsePath = do
  Ext.CompileMode.setModeDisk
  requestBytes <- LBS.readFile requestPath
  response <-
    case JSON.eitherDecode requestBytes of
      Left message -> pure (WorkerFailed ("Invalid test worker request: " ++ message) Nothing)
      Right request -> runWorkerRequest request
  LBS.writeFile responsePath (JSON.encode response)


runWorkerRequest :: WorkerRequest -> IO WorkerResponse
runWorkerRequest request = do
  startedAt <- Time.getCurrentTime
  result <- run
    (requestTimeoutSeconds request)
    (requestGlobs request)
    (requestSeed request)
    (requestFuzz request)
    (requestRoot request)
  finishedAt <- Time.getCurrentTime
  let durationMs = round (realToFrac (Time.diffUTCTime finishedAt startedAt) * 1000 :: Double)
  pure $ case result of
    Left (TimedOut seconds) -> WorkerFailed ("Tests timed out after " ++ show (seconds * 1000) ++ "ms") (Just seconds)
    Left (RunFailed message) -> WorkerFailed (boundWorkerText message) Nothing
    Right success ->
      let rendered = TestReport.renderReportsWithDuration False (Just durationMs) (Just (seed success)) (Just (fuzz success)) (reports success)
      in WorkerSucceeded IsolatedSuccess
        { isolatedRendered = boundWorkerText rendered
        , isolatedTestFiles = tiFiles (info success)
        , isolatedSummary = tiSummary (info success)
        , isolatedSeed = seed success
        , isolatedFuzz = fuzz success
        , isolatedDurationMs = durationMs
        }


boundWorkerText :: String -> String
boundWorkerText value
  | length value <= maxWorkerOutputChars = value
  | otherwise = take maxWorkerOutputChars value ++ "\n\n[Output truncated by elm-dev test worker.]"


maxWorkerOutputChars :: Int
maxWorkerOutputChars = 256 * 1024


decodeWorkerResponse :: FilePath -> IO (Either RunError IsolatedSuccess)
decodeWorkerResponse responsePath = do
  contents <- readWorkerResponse responsePath
  case contents of
    Left message -> pure (Left (RunFailed message))
    Right bytes ->
      pure $ case JSON.eitherDecodeStrict' bytes of
        Left message -> Left (RunFailed ("Invalid test worker response: " ++ message))
        Right (WorkerSucceeded success) -> Right success
        Right (WorkerFailed message maybeTimeout) ->
          case maybeTimeout of
            Just seconds -> Left (TimedOut seconds)
            Nothing -> Left (RunFailed message)


-- Bound what crosses into the long-lived process, including malformed workers.
-- Fail explicitly instead of silently dropping diagnostics on oversized results.
readWorkerResponse :: FilePath -> IO (Either String BS.ByteString)
readWorkerResponse path = do
  exists <- Dir.doesFileExist path
  if not exists
    then pure (Left "Test worker exited without producing a result.")
    else IO.withBinaryFile path IO.ReadMode $ \handle -> do
      let maxBytes = 8 * 1024 * 1024
      bytes <- BS.hGet handle (maxBytes + 1)
      pure $ if BS.length bytes > maxBytes
        then Left "Test worker result exceeded the 8 MiB limit."
        else Right bytes


waitForProcessGroup :: Process.ProcessHandle -> IO Exit.ExitCode
waitForProcessGroup processHandle = do
#ifndef mingw32_HOST_OS
  -- Capture before waiting: getPid can return Nothing after the leader exits,
  -- even when its compiler/Node descendants are still alive.
  maybePid <- Process.getPid processHandle
#endif
  let
    wait = do
      maybeExit <- Process.getProcessExitCode processHandle
      case maybeExit of
        Just exitCode -> pure exitCode
        Nothing -> Concurrent.threadDelay 10000 >> wait
    stop = do
#ifdef mingw32_HOST_OS
      _ <- Exception.try (Process.interruptProcessGroupOf processHandle) :: IO (Either Exception.SomeException ())
      Concurrent.threadDelay 100000
      maybeExit <- Process.getProcessExitCode processHandle
      case maybeExit of
        Just _ -> pure ()
        Nothing -> Process.terminateProcess processHandle
#else
      case maybePid of
        Nothing -> do
          maybeExit <- Process.getProcessExitCode processHandle
          case maybeExit of
            Just _ -> pure ()
            Nothing -> Process.terminateProcess processHandle
        Just pid -> do
          _ <- Exception.try (Signals.signalProcessGroup Signals.sigINT (fromIntegral pid)) :: IO (Either Exception.SomeException ())
          Concurrent.threadDelay 100000
          _ <- Exception.try (Signals.signalProcessGroup Signals.sigKILL (fromIntegral pid)) :: IO (Either Exception.SomeException ())
          pure ()
#endif
      _ <- Exception.try (Process.waitForProcess processHandle) :: IO (Either Exception.SomeException Exit.ExitCode)
      pure ()
  -- Also reap descendants after a worker crash or an otherwise normal exit.
  wait `Exception.finally` stop


setEnvironmentVariable :: String -> String -> [(String, String)] -> [(String, String)]
setEnvironmentVariable name value environment =
  (name, value) : filter ((/= name) . fst) environment


readIfPresent :: FilePath -> IO String
readIfPresent path = do
  exists <- Dir.doesFileExist path
  if exists
    then IO.withBinaryFile path IO.ReadMode $ \handle ->
      BS.Char8.unpack <$> BS.hGet handle maxWorkerOutputChars
    else pure ""


processDetails :: String -> String -> String
processDetails stdout stderr
  | not (null stderr) = ":\n" ++ stderr
  | not (null stdout) = ":\n" ++ stdout
  | otherwise = ""


-- Returns (JSON test result bytes, discovered tests, discovered test files).
runNode :: Maybe [String] -> Int -> Int -> FilePath -> IO (Either Javascript.RunError (BS.ByteString, [(ModuleName.Raw, Name.Name)], [FilePath]))
runNode mGlobs seed runs root = do
  generated <- AppGenerate.run root
  case generated of
    Left problem -> pure (Left (Javascript.Other problem))
    Right () -> runPreparedNode mGlobs seed runs root


runPreparedNode :: Maybe [String] -> Int -> Int -> FilePath -> IO (Either Javascript.RunError (BS.ByteString, [(ModuleName.Raw, Name.Name)], [FilePath]))
runPreparedNode mGlobs seed runs root = do
  BackgroundWriter.withScope $ \scope -> do
    Ext.CompileMode.setModeDisk
    testFiles <- Discover.discoverTestFiles root
    case testFiles of
      [] -> pure (Left $ Javascript.Other $ "No .elm files found in " ++ (root FP.</> "tests"))
      _ -> do
        -- Parse all test files to find potential test values
        parsedModules <- mapM (\filePath -> do
          content <- BS.readFile filePath
          case Parse.parseModule filePath content of
            Left err -> pure (Left err)
            Right parsed -> pure (Right (filePath, parsed))
          ) testFiles
        
        -- Collect all parsing errors
        let parseErrors = [err | Left err <- parsedModules]
        if not (null parseErrors)
          then pure (Left $ Javascript.Other $ "Failed to parse test files: " ++ List.intercalate "; " parseErrors)
          else do
            let parsed = [(fp, pm) | Right (fp, pm) <- parsedModules]
            
            -- Extract all potential test values from parsed modules
            let allPotentialTests = concatMap (Parse.potentialTestValues . snd) parsed
            
            let toId (modName, valName) = ModuleName.toChars modName ++ "." ++ Name.toChars valName
            
            -- Filter by globs if provided
            let filteredTests = case mGlobs of
                  Nothing -> allPotentialTests
                  Just globs -> filter (\t -> matchesAnyGlob globs (toId t)) allPotentialTests
            
            -- Check if no tests found
            case filteredTests of
              [] -> do
                let errorMsg = case mGlobs of
                      Just [single] -> "No tests matching glob pattern: " ++ single
                      Just globs -> "No tests matching glob patterns: " ++ List.intercalate ", " globs
                      Nothing -> "No tests found"
                pure (Left $ Javascript.Other errorMsg)
              _ -> do
                Ext.Log.log Ext.Log.Test ("Found " <> show filteredTests)
                _ <- Generate.writeAggregator root filteredTests
                let genDir = Generate.generatedDir root
                Dir.createDirectoryIfMissing True genDir
                let runnerPath = genDir `FP.combine` "Runner.elm"
                BS.writeFile runnerPath Templates.runnerElm
                compiledR <- TestCompile.compileRunner root (NE.List runnerPath [])
                case compiledR of
                  Left err -> pure (Left (Javascript.Other err))
                  Right compiledJs -> do
                    -- Build list of test IDs
                    let testIds = fmap toId filteredTests
                    let finalJs = replaceOnceBytes "/* {{COMPILED_ELM}} */" compiledJs Templates.nodeRunnerJs
                        inputJson = makeInputJson seed runs testIds

                    execResult <- Javascript.runBytes finalJs (UTF8.fromString inputJson)
                    case execResult of
                      Left e -> pure (Left e)
                      Right out -> pure (Right (out, filteredTests, testFiles))

-- | Check whether a target string matches any of the provided glob patterns.
--
-- Patterns support:
--   - '*' matching zero or more characters
--   - '?' matching exactly one character
--
-- Examples:
--
-- >>> matchesAnyGlob [\"My.Module.*\"] \"My.Module.tests\"
-- True
--
-- >>> matchesAnyGlob [\"My.Module.*\"] \"Other.Module.tests\"
-- False
--
-- >>> matchesAnyGlob [\"Tests.*.foo\", \"*Bar\"] \"Tests.One.foo\"
-- True
--
-- >>> matchesAnyGlob [\"*\"] \"Anything.Goes\"
-- True
--
-- >>> matchesAnyGlob [] \"Anything.Goes\"
-- False
matchesAnyGlob :: [String] -> String -> Bool
matchesAnyGlob globs target = any (\g -> globMatch g target) globs

-- Internal: glob matching for '*' and '?'
globMatch :: String -> String -> Bool
globMatch [] [] = True
globMatch [] (_:_) = False
globMatch ('*':ps) s = globMatch ps s || (not (null s) && globMatch ('*':ps) (tail s))
globMatch ('?':ps) (_:s) = globMatch ps s
globMatch (p:ps) (c:cs) = p == c && globMatch ps cs
globMatch _ _ = False


replaceOnceBytes :: BS.ByteString -> BS.ByteString -> BS.ByteString -> BS.ByteString
replaceOnceBytes needle replacement haystack =
  let (before, rest) = BS.breakSubstring needle haystack
  in if BS.null rest
       then haystack
       else before <> replacement <> BS.drop (BS.length needle) rest

-- | Build minimal JSON for the node runner
makeInputJson :: Int -> Int -> [String] -> String
makeInputJson seed runs ids =
  let quote s = '"' : escape s ++ "\""
      escape = concatMap esc
      esc c = case c of
        '"' -> "\\\""
        '\\' -> "\\\\"
        '\n' -> "\\n"
        '\r' -> "\\r"
        '\t' -> "\\t"
        _ -> [c]
      idsJson = "[" ++ List.intercalate "," (map quote ids) ++ "]"
  in
  "{\"flags\":{\"seed\":" ++ show seed ++ ",\"runs\":" ++ show runs ++ "},\"tests\":" ++ idsJson ++ "}"


 
 
 


 
