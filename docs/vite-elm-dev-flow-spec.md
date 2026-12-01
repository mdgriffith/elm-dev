# Vite + elm-dev Information Flow Spec

This document describes the runtime data flow when using `elm-dev` through the Vite plugin (`apps/ts-tool/vite.mjs` and `installers-elm-dev/npm/ts-tool/vite.mjs`).

It also clarifies ownership boundaries so we can fix stale-update bugs in the right place.

## Scope

- Vite plugin path for `.elm` imports
- `elm-dev` daemon endpoints used by the plugin
- HMR/update signaling paths
- Where stale compiles can originate

## Components

- Browser App Runtime: your app code (`src/main.ts`, Elm runtime, etc.)
- Vite Client Runtime: `@vite/client` websocket + HMR protocol
- Vite Dev Server: module graph + plugin container
- Elm Vite Plugin: `vite-plugin-elm-dev` (`apps/ts-tool/vite.mjs`)
- elm-dev Daemon HTTP: `/dev/js`, `/dev/fileChanged`
- elm-dev Daemon WS: `/ws` (`ext-watchtower/Watchtower/Server/DevWS.hs`)

## Responsibility Model

- `elm-dev` daemon is the source of compiled Elm artifacts and compile status.
- Vite/plugin is the source of truth for browser module invalidation and HMR signaling in a Vite session.
- Browser reflects changes only after Vite decides modules are invalid and sends an update/full-reload over Vite's HMR socket.

That means daemon compile success is necessary but not sufficient for browser freshness under Vite.

## Two Distinct Realtime Channels

1. Vite HMR websocket (`@vite/client`)
   - Owned by Vite
   - Drives module replacement/reload in the browser

2. elm-dev websocket (`ws://.../ws`)
   - Owned by daemon
   - Broadcasts daemon-level messages (`Compiled`, `CompilationError`, etc.) from `Watchtower.Server.DevWS`

These are separate protocols. The daemon websocket does not automatically mutate Vite's module graph.

## Initial Load Flow

```mermaid
sequenceDiagram
    participant B as Browser
    participant V as Vite Dev Server
    participant P as Elm Vite Plugin
    participant D as elm-dev Daemon

    B->>V: GET /src/main.ts
    V->>B: transformed TS (imports Main.elm)

    B->>V: GET /src/Main.elm?import
    V->>P: load(id=.elm)
    P->>D: GET /dev/js?dir=...&file=...&debug=...
    D-->>P: compiled Elm JS
    P->>P: wrap + cache compiled module code
    P-->>V: module code
    V-->>B: JS module for Main.elm
```

## Development Source Maps

The plugin's development `load()` result is `{ code, map: { mappings: '' } }`
for every compiled Elm module, including cache hits and CLI/daemon compilation.
The generated JavaScript wrapper has no meaningful mapping to Elm source.
Returning a string or `map: null` lets Vite generate an inline fallback source
map of that wrapper, substantially increasing large module responses.

The explicit empty map suppresses that fallback without changing HMR, debugger
selection, compiler modes, non-Elm modules, or production builds.
The canonical plugin lives in `apps/ts-tool/vite.mjs`; npm's prepack script
copies it into `installers-elm-dev/npm/ts-tool/vite.mjs`.

Run the focused real-server regression with
`node --test scripts/test-vite-sourcemaps.mjs`. It uses local fake compiler/daemon
fixtures rather than a compiler build or external service.

## Development JavaScript Representation

The previous development wrapper encoded the complete compiled program with
`JSON.stringify`, then executed that string with `new Function`. Escaped
newlines, quotes, and backslashes increase the module response size. A measured
Lore program contained 11.90 MB of compiled JavaScript but required 13.94 MB
after wrapping and string encoding, even with source maps disabled.

The development wrapper now embeds compiled JavaScript directly as executable
content inside an ordinary function called with a fresh private export scope:

```js
const __elmScope = {};
(function () {
    // Verbatim compiled JavaScript
}).call(__elmScope);
```

The compiler emits `(function(scope){ 'use strict'; ... }(this));`.
Its outer `this` becomes the private scope; its runtime already executes in
strict mode. Module-level `this` or an arrow function would instead pass
`undefined`. Keeping the compiler's IIFE intact also isolates compiler locals
from the module's export/reload bindings. No whole-program quoting, `eval`, or
`new Function` is added by the Vite wrapper. Compiler runtime comments may still
mention `new Function`; the separate non-Vite hot loader still uses it.

Each hot update must create a fresh scope and pass it to the existing reload
mechanism. Preserve initial loading, module exports, HMR state retention, and
standard and advanced debugger behavior across CLI and daemon compilation.
Keep the explicit empty source map described above.

Run `node --test apps/elm-dev/tests/development-wrapper.test.mjs` with `elm-dev`
on PATH and the app's Playwright Chromium installed. This uses actual compiler
output and real Vite HMR, not fake compiler fixtures. It checks initial exports,
Elm state and port subscriptions, changed event handlers over two updates,
fresh scopes, stable initialization counts, empty maps, and byte overhead.
The fixture runs under `script-src 'self'` (no `unsafe-eval`). Daemon cases use
an isolated `ELM_DEV_HOME`, reuse the installed package cache, and stop their own
daemon before deleting fixtures; they assert that compilation actually used
the daemon rather than silently falling back to CLI.
It exercises CLI and daemon paths in development and debug modes, including the
advanced-debugger option. The CLI still selects debug mode via `--debug`; only
the daemon path selects the advanced debugger injection. This is existing mode
selection behavior, not a new CLI advanced-debugger implementation.

The advanced debugger UI is a separate Elm program. `Ext.Debug.Loader` executes
its unmodified compiler IIFE once in its own private scope, retaining the UI
export in the internal `window.__ELM_DEV_DEBUGGER_APP__` singleton. It does not
export into `window.Elm` or share the application's hot registry. The public
debugger registry remains `window.__ELM_DEV_DEBUGGER__`.

Previously the UI re-exported `Elm.ElmDev.Debugger` to `window` on every compile,
causing duplicate-module errors before the application could reload. This also
failed with the old string wrapper (`d12fe47a`), and was recorded as a TODO in
the representation-only commit (`0915cd94`).

The debugger runtime adapter now returns compiler-compatible initializers with
hot-reload data and a mutable per-instance implementation record. Reloading
replaces the view, update and subscriptions without rerunning init, replacing
the app's debugger identity/history, or discarding port subscribers. Updates
remain instrumented for the existing instance. Each new compiler scope also
installs lazy profiling on its own VirtualDom kernel, using the page-wide
registry's current-app context. The UI's own hot registry stays private and
does not receive application reloads.

The Vite reload protocol and separate non-Vite hot loader are unchanged. When
upgrading from the old debugger runtime, restart any already-running daemon
after rebuilding the compiler, then reload the page once: existing processes
and pages deliberately retain their already-loaded compiler/debugger code.

This representation inherits ES-module strictness in the outer function.
Current compiler output is already strict; arbitrary third-party JavaScript
that depends on sloppy-mode execution outside its own IIFE is not a supported
compiler-output contract. Production wrapping, compiler selection, cache/error
handling and the daemon's separate non-Vite hot loader are unchanged by the
representation change.

### Size verification

Measured with the local Lore `app/src/app/Main.elm`, compiled using
`elm-dev make --optimize`, and Vite 6 serving both wrappers with the explicit
empty map. Both wrappers consumed exactly the same actual compiler output;
the previous wrapper was loaded from `d12fe47a`. These are uncompressed UTF-8 bytes:

| Representation | Bytes |
| --- | ---: |
| Compiled program | 11,901,771 |
| Previous wrapped module | 13,942,997 |
| Previous Vite response | 13,943,132 |
| Direct wrapped module | 11,902,463 |
| Direct Vite response | 11,902,597 |

The direct wrapper adds 692 bytes, instead of 2,041,226 bytes.
The served response shrank by 2,040,535 bytes (14.6%). Neither response contained
a source-map directive. This is a response-size measurement, not a Lore browser
or performance benchmark. The browser fixture also reports old/new wrapped and
served sizes for each compiler/debugger combination; its observation-only
instrumentation is excluded from reported response bytes.

The browser matrix also covers advanced-debugger `Browser.document`,
`Browser.application`, multiple running instances of one module, and an instance initialized
from the latest export after HMR. It checks stable debugger identities, model
snapshots, event observers, lazy profiling, one UI initialization and no global
debugger exports. Verification includes `stack build`, the browser matrix
(18 passing tests, no TODO), source-map regressions (4), the existing HMR harness
(8), and production regressions (18, including subtests). The standalone
daemon WebSocket hot-loader path, debugger popout/time-travel interactions and
older external kernel versions were not exercised. This is not a full
repository test-suite run or a benchmark of the debugger UI.

## File Change Flow (Current)

```mermaid
sequenceDiagram
    participant FS as Filesystem
    participant V as Vite Dev Server
    participant P as Elm Vite Plugin
    participant D as elm-dev Daemon
    participant B as Browser

    FS->>V: Main.elm changed
    V->>P: handleHotUpdate(ctx)
    P->>D: GET /dev/fileChanged?path=abs
    D->>D: update cache + mark fs version + compile relevant project(s)
    D-->>P: { ok: true, compiled: true }

    Note over P: Current code path returns [] early when compiled=true
    Note over P,V: No plugin cache invalidation and no Vite reload signal

    B->>V: later requests Main.elm module
    V->>P: load(id=.elm)
    P->>P: cache hit returns previous code
    V-->>B: stale module code
```

## Why stale behavior is possible

- Plugin caches transformed Elm code in `compilationCache` in `apps/ts-tool/vite.mjs`.
- `load()` serves cached code immediately when present.
- On hot update, current fast path (`result.ok && result.compiled`) returns before invalidating plugin cache/module graph.
- Therefore daemon can compile fresh output while Vite still serves old transformed module.

## What "Vite/plugin owns invalidation + HMR signaling" means

- Invalidation: tell Vite that a module is stale so next read goes through plugin compile path again.
- HMR signaling: notify browser (via Vite websocket) that an update/full reload is required.

In Vite plugin terms, this is typically done by:

- invalidating module nodes in `server.moduleGraph`
- returning affected module nodes from `handleHotUpdate`
- or sending `server.ws.send({ type: 'full-reload' })` when needed

Without these, browser may never request fresh module code even if daemon compiled it.

## Without Vite

The daemon can still be useful independently (compile endpoints + daemon websocket), but freshness semantics are then owned by whatever client protocol consumes daemon events.

Under Vite, the browser's live-update semantics are controlled by Vite HMR.

## Non-Vite Hot Loading (Direct daemon path)

There is a direct daemon->browser hot path, but it is implemented by an injected runtime script (`ext-generate/Modify/Inject/hot.js`), not by Vite.

- `/dev/js` prepends `hot.js` to returned compiled JS in `ext-watchtower/Watchtower/Server/Dev.hs`.
- `hot.js` connects to daemon websocket `/ws`.
- On daemon websocket message `{ msg: "Compiled", details: "...js..." }`, `hot.js` executes code and calls `window.Elm.hot.reload(newScope)`.
- On `{ msg: "CompilationError", ... }`, it does not apply new code.

That direct hot path exists independently of Vite.

```mermaid
sequenceDiagram
    participant B as Browser (non-Vite)
    participant D as elm-dev Daemon
    participant H as injected hot.js runtime

    B->>D: GET /dev/js?dir=...&file=...
    D-->>B: hot.js + compiled Elm JS
    B->>H: execute boot bundle
    H->>D: WebSocket connect /ws

    Note over D: file change triggers recompile
    D-->>H: { msg: "Compiled", details: "compiled js" }
    H->>H: new Function(details)
    H->>B: window.Elm.hot.reload(newScope)
```

## What currently consumes daemon `Compiled` messages

- `ext-generate/Modify/Inject/hot.js` consumes `Compiled` and `CompilationError` for runtime code-apply.
- Vite plugin (`apps/ts-tool/vite.mjs`) does not consume daemon websocket messages for module replacement.
- The UI client in `apps/elm-dev2/src/main.ts` forwards daemon websocket JSON into Elm ports as status/events, but does not execute compiled JS payloads.

So if Vite is active, daemon websocket broadcasts may still happen, but they are not the authority that updates Vite's module graph.

## Candidate Fix Layers

1. Plugin-layer fix (recommended)
   - Always invalidate Elm plugin cache + module graph for relevant Elm changes.
   - Use daemon response to decide update strategy, not to skip invalidation.

2. Daemon-layer fix (possible but secondary)
   - Richer revision metadata in `/dev/fileChanged` and `/dev/js`.
   - Helps race handling, but does not replace Vite invalidation responsibilities.

3. Browser-only fallback
   - Force full reload every Elm change.
   - Safe but lower DX/perf; still should keep cache correctness.

## Validation Plan

- Keep and run the HMR harness (`apps/elm-dev2/tests/hmr-harness.test.mjs`).
- Add temporary correlated logging IDs in plugin + daemon:
  - file path
  - daemon compiled bool
  - plugin invalidation event
  - module fetch result token
- Confirm causal chain for one failing case before/after plugin fix.

## Key Code References

- `apps/ts-tool/vite.mjs` (plugin logic)
- `installers-elm-dev/npm/ts-tool/vite.mjs` (published copy)
- `ext-watchtower/Watchtower/Server/Dev.hs` (`/dev/js`, `/dev/fileChanged`)
- `ext-watchtower/Watchtower/State/Compile.hs` (recompile/versioning)
- `ext-watchtower/Watchtower/Server/DevWS.hs` (daemon websocket messages)
