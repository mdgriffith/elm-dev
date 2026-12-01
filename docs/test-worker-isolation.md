# Test worker isolation

The long-lived MCP/LSP server does not compile or execute test runs in its
compiler session. Test diagnostic checks and test execution launch disposable
`elm-dev` processes with `MODE=disk`.

- Diagnostic workers discover test files, run code generation, prepare the test
  manifest, and compile with no output. They serialize rendered LSP diagnostics;
  compiler errors, source buffers, ASTs and dependency graphs stay in the worker.
- Execution workers discover/parse tests, generate the aggregator and runner,
  and execute Node. Runner compilation uses a separate disk-based `elm-dev make`
  process, as before.
- Generated runner/aggregator files are written directly to disk, not to the
  in-memory file cache. Incremental build artifacts survive under
  `elm-stuff/elm-dev-test`; process-local compiler data does not.
- Diagnostic and execution workers share a parent-side lock, avoiding concurrent
  test-manifest regeneration and limiting simultaneous test-worker memory use.
- On Unix, worker exit, cancellation or a diagnostic timeout tears down the
  worker process group, including descendants left behind by a crash. Windows
  retains the existing best-effort process interruption/termination behavior.
  Request, response and log files live in a temporary directory that is removed
  when the operation finishes.

Diagnostic compilation uses saved filesystem contents, not unsaved editor/VFS
overlays. The normal production compiler, source tracking and documentation
queries retain their existing behavior.

## Limits

Diagnostic workers have a 2 GiB GHC heap cap and a 900-second timeout (including
time waiting for the worker lock). Execution workers retain their 1 GiB GHC
heap cap and 768 MiB Node old-space cap. Runner compiler processes default to a
2 GiB GHC heap cap, configurable with `ELM_DEV_TEST_COMPILER_GHCRTS`.
These are heap limits, not total RSS limits.

The parent reads at most 8 MiB of worker response data. Malformed, missing or
oversized results are reported as failures, not silently accepted as success.
Infrastructure failures are exposed as test diagnostics.

Job history retains at most 20 terminal jobs per project and 100 overall, for
up to one hour (pruned on registry activity), with a 256 Ki-character body limit.
Bodies/messages are copied and counts evaluated before storage so a truncation
slice or lazy calculation cannot retain the original report. Multi-configuration
jobs aggregate reports incrementally with the same size limit, rather than
holding every configuration's report until the batch finishes.

## Verification

Run the targeted regression tests:

```sh
stack test elm-dev:elm-dev-tests --test-arguments="--isolated-test-launcher-tests"
```

These cover repeated real diagnostic compiles, type-error recovery, disk rather
than VFS inputs, unchanged parent file-cache size, worker environment/response
limits, failure visibility, and cancellation of worker descendants.

For RSS checks, measure the long-lived server PID separately from temporary
workers across repeated diagnostic checks and test runs. Worker RSS may spike
during compilation; it must disappear on worker exit. This boundary does not
eliminate unrelated production-compiler or documentation-query retention.
