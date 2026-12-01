{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
module Ext.Debug.Loader
  ( runtimeJs
  , debuggerElm
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as B
import qualified Data.FileEmbed as FileEmbed
import qualified Language.Haskell.TH as TH
import qualified Language.Haskell.TH.Syntax as TH
import System.FilePath ((</>))


runtimeJsTemplate :: BS.ByteString
runtimeJsTemplate = $( do
  let path = "ext-debug" </> "runtime" </> "elm-dev-debugger.js"
  TH.addDependentFile path
  FileEmbed.bsToExp =<< TH.runIO (BS.readFile path)
  )


debuggerAppJsTemplate :: BS.ByteString
debuggerAppJsTemplate = $( do
  let path = "ext-debug" </> "app" </> "compiled" </> "elm-dev-debugger-app.js"
  TH.addDependentFile path
  FileEmbed.bsToExp =<< TH.runIO (BS.readFile path)
  )


debuggerAppJs :: BS.ByteString
debuggerAppJs =
  -- The UI is a separate, page-wide app, not part of the user's Elm exports or
  -- hot registry. Evaluate its unmodified compiler IIFE once in a private scope.
  BS.concat
    [ "(function () {\n"
    , "var host = typeof window !== 'undefined' ? window : globalThis;\n"
    , "if (host.__ELM_DEV_DEBUGGER_APP__) return;\n"
    , "var uiScope = {};\n"
    , "(function () {\n"
    , debuggerAppJsTemplate
    , "\n}).call(uiScope);\n"
    , "host.__ELM_DEV_DEBUGGER_APP__ = uiScope.Elm.ElmDev.Debugger;\n"
    , "})();\n"
    ]


debuggerElm :: BS.ByteString
debuggerElm = $( do
  let path = "ext-debug" </> "app" </> "src" </> "ElmDev" </> "Debugger.elm"
  TH.addDependentFile path
  FileEmbed.bsToExp =<< TH.runIO (BS.readFile path)
  )


runtimeJs :: B.Builder
runtimeJs =
  B.byteString debuggerAppJs <> B.byteString runtimeJsTemplate
