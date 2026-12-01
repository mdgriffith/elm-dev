# VFS Disk and Editor Overlay Handoff

## Summary

elm-dev currently stores one effective copy of each file in a process-global
`Ext.FileCache`. Editor updates, filesystem refreshes, compiler artifacts, and
other virtual files all share this cache.

This caused a P0 data-loss-like editor experience in Zed:

1. Zed sent `textDocument/didChange` with the latest unsaved source.
2. elm-dev correctly applied the change to `Ext.FileCache`.
3. A debounced compile called `updateVfsFromFs`.
4. `updateVfsFromFs` reloaded the older on-disk file into the same cache entry.
5. Zed requested `textDocument/formatting`.
6. elm-dev formatted the stale cache entry and returned a full-document edit.
7. Zed applied that edit, apparently reverting the user's change.

A narrow P0 fix now prevents compile-time filesystem refreshes from updating
files currently marked open by an LSP client. The filesystem watcher already
had the same open-file exclusion. A regression test verifies that compile-time
refresh preserves editor content when disk contains an older version.

That fix restores normal editing, but it is an ownership convention around a
single cache. It is not a complete disk/editor isolation model.

## Current P0 Fix

The current worktree changes are in:

- `ext-watchtower/Watchtower/State/Compile.hs`
- `tests/TestMain.hs`

`updateVfsFromFs` now accepts `Client.State`, reads `projectsBeingEdited`, and
filters out paths for which `EditorsOpen.isFileOpen` is true.

The new test is:

```text
compile refresh preserves open editor contents
```

Verification performed:

```text
cabal test elm-dev-tests
```

All 122 tests passed.

## Current Semantics

The effective ownership rule after the P0 fix is:

- `didOpen` inserts the editor's full text into `Ext.FileCache` and marks the
  path open.
- `didChange` applies incremental edits to that cache entry.
- `didSave` updates the cache from included text, or from disk when text is not
  included.
- Filesystem watcher refreshes skip paths open in any editor connection.
- Compile-time filesystem refreshes skip paths open in any editor connection.
- `didClose` releases open-file ownership. A later watcher event or compile
  refresh can make disk authoritative again.

This is based on whether a file is open, not whether it is dirty.

## Why The Current Model Is Incomplete

The process-global cache has no structural distinction among:

- Filesystem content
- Unsaved editor content
- Per-editor document versions
- Virtual project files
- Generated files
- Compiler artifacts such as interfaces, objects, and details

Every consumer that calls `Ext.FileCache.readUtf8` or reaches it through
`Ext.FileProxy` sees whichever content was written most recently.

Consequences include:

- Vite may compile an unsaved editor buffer instead of saved disk content.
- MCP may report diagnostics or docs derived from another client's editor
  buffer.
- Two LSP connections editing the same file cannot hold independent versions.
- A compile from one view can replace global diagnostics, ASTs, docs, generated
  JavaScript, and project status used by another view.
- Incremental compiler artifacts generated from one view may be reused by
  another view.

The P0 fix also retains a possible time-of-check/time-of-use race: a refresh can
snapshot the open-file set, then a file can become open before the refresh
reads and inserts its disk content.

## Target Semantics

Use a persistent disk layer and complete temporary editor overlays:

```text
DiskStore[path] = latest known filesystem content

OverlayStore[connectionId, path] =
    { documentVersion, content }

effectiveContent(DiskView, path) =
    DiskStore[path]

effectiveContent(EditorView connectionId, path) =
    OverlayStore[connectionId, path]
        if present
        otherwise DiskStore[path]
```

An overlay contains the complete logical document even when it is maintained
through incremental `didChange` edits.

Filesystem updates should always update `DiskStore`. They must never replace an
overlay. Closing an editor document removes that connection's overlay and
reveals the latest disk version.

### Consumer Views

The initial policy should be:

| Consumer | Source view |
| --- | --- |
| LSP requests and diagnostics | `EditorView connectionId` |
| Zed formatting | `EditorView connectionId` |
| Vite/dev-server compilation | `DiskView` |
| Filesystem watcher | Writes `DiskStore` |
| MCP reads and compilation | `DiskView` by default |
| CLI compilation | `DiskView` |
| Interactive/virtual compilation | Private ephemeral view |

MCP has no standard document synchronization or overlay semantics. If MCP is
later allowed to inspect an editor view, that view must be selected explicitly
rather than inferred from global state.

### Compilation Status

There cannot be one unqualified global compilation status after views are
introduced. Status and derived analysis need provenance:

```text
Disk revision 42: successful
Editor connection A, overlay revision 17: failed
Editor connection B, overlay revision 9: successful
```

On save, disk and editor views normally converge. On close without saving, the
editor view disappears and that connection returns to the disk result.

## Existing Architecture

### File Storage

`ext-common/Ext/FileCache.hs` defines a process-global hash table:

```haskell
fileCache :: HashTable FilePath (Time, BS.ByteString)
```

Important operations include:

- `insertIfChanged`
- `edit`
- `readUtf8`
- `upsertPath`
- `handleIfChanged`
- `writeUtf8`
- `writeUtf8AllTheWayToDisk`
- `readBinary` and `writeBinary`

`ext-common/Ext/FileProxy.hs` selects `Memory`, `Disk`, or `Race` globally. It
does not accept a request, connection, project, snapshot, or source view.

Compiler code therefore accesses the current global cache implicitly.

### LSP State

`Watchtower.Live.Client.State` already tracks connection IDs and open files:

```haskell
projectsBeingEdited :: TVar EditorsOpen.EditorsOpen
```

This provides a useful ownership boundary for per-connection overlays.

However, most LSP request handlers do not currently receive `connId`. For
example, formatting resolves a URI and directly reads the global file cache.
Those handlers will need an explicit `SourceView` or connection context.

### Global Derived State

The following are global rather than view-specific:

- `ProjectCache.compileResult`
- `Client.State.fileInfo`
- Project filesystem, compile, and test versions
- Source graph caches
- Docs snapshots
- Test compilation state
- Compiler interfaces, objects, and details stored in the memory cache
- Compile debounce jobs, currently grouped by project and changed paths

Separating only source bytes would leave these products vulnerable to
cross-view contamination.

### Vite And Dev Server

`Watchtower.Server.Dev` serves Vite through endpoints including `/dev/js` and
`/dev/fileChanged`. These currently use the same project compile state and
global cache as LSP compilation.

Vite should use `DiskView`. Only disk-view compilation should drive Vite HMR
results and compilation broadcasts.

### MCP

MCP compile, diagnostic, documentation, module graph, test, and dependency
operations currently consume global project state. The safe initial behavior
is for MCP to use `DiskView` exclusively.

MCP mutations should update disk state through one centralized persisted-file
operation that also bumps disk revisions and invalidates affected snapshots.

### Code Generation

Code generation currently reads configuration and writes generated files on
disk, while the surrounding compile can read source from the memory cache.

Recommended initial policy:

- Code generation always uses saved `elm.dev.json` from disk.
- Generated files update `DiskStore`.
- Editor views see generated files through disk fallback unless they have an
  overlay for the same path.
- Unsaved `elm.dev.json` behavior is explicitly unsupported until generation
  can run against a private view.

The same initial restriction should be considered for structural changes in an
unsaved `elm.json`, such as dependencies, source directories, and entrypoints.

## Proposed Types

The exact representation is open, but view identity must be explicit:

```haskell
data SourceView
  = DiskView
  | EditorView ConnectionId OverlayRevision
  | EphemeralView EphemeralViewId

data DocumentOverlay = DocumentOverlay
  { documentVersion :: Int
  , content :: BS.ByteString
  }

data SnapshotKey = SnapshotKey
  { viewIdentity :: SourceView
  , baseRevision :: Int
  , overlayRevision :: Maybe OverlayRevision
  }
```

Compilation should receive an immutable snapshot rather than consulting a
mutable process-global current view while it runs:

```haskell
data CompileContext = CompileContext
  { snapshotKey :: SnapshotKey
  , sourceSnapshot :: SourceSnapshot
  , artifactNamespace :: ArtifactNamespace
  }
```

Avoid implementing source selection as a process-global or thread-local switch.
Compiles for different projects and connections can overlap, and compiler
background writers fork threads. Implicit context would be easy to lose and
difficult to verify.

## Recommended Refactor Boundaries

### 1. Document Store

Replace ambiguous generic cache mutations with operations that express intent:

```text
refreshBaseFromDisk
writePersisted
openOverlay
editOverlay
saveOverlay
closeOverlay
snapshotView
writeVirtual
writeArtifact
```

Canonical path identity should be enforced at this boundary.

### 2. Compile Context

Introduce a view-aware compilation boundary at `Ext.CompileProxy`, then thread
the immutable source snapshot and artifact namespace through memory-mode
compilation.

Likely affected modules include:

- `ext-common/Ext/CompileProxy.hs`
- `ext-common/Ext/CompileHelpers/Memory.hs`
- `ext-common/Ext/MemoryCached/Build.hs`
- `ext-common/Ext/MemoryCached/Details.hs`
- `ext-common/Ext/MemoryCached/Generate.hs`
- `ext-common/Ext/MemoryCached/BackgroundWriter.hs`

Disk-mode compiler code may be left unchanged initially if view-aware behavior
is implemented at the memory compilation boundary.

### 3. Snapshot-Keyed Results

Move compile results, file analysis, docs, and test state behind a repository
keyed by `SnapshotKey` and compile flags. `ProjectCache` should retain project
structure; it should not contain one result that means different things to
different consumers.

At minimum, isolate:

- Disk-view compile result and generated JavaScript
- Per-editor current compile result
- `FileInfo` and canonical ASTs
- Docs snapshots
- Test compilation state
- Source graph state
- Incremental compiler artifacts

### 4. Protocol Ingress

Resolve the source view once at each request boundary:

```text
LSP request/notification -> EditorView connId
MCP request              -> DiskView
Vite/dev HTTP request    -> DiskView
CLI request              -> DiskView
Interactive request      -> EphemeralView requestId
```

Pass the resolved view through request handlers instead of allowing lower
layers to infer it.

### 5. Mutation And Invalidation

Centralize persisted mutations from watchers, Vite, MCP, dependency changes,
and code generation. A base mutation should atomically:

1. Update disk or accept a confirmed disk update.
2. Update `DiskStore`.
3. Advance the base revision.
4. Invalidate affected disk compilation state.
5. Invalidate editor snapshots that inherit the changed base path.
6. Schedule the appropriate recompilations.

## Suggested Implementation Stages

### Stage 1: Specify Behavior

Decide and document:

- Save and close behavior
- MCP's default view
- Whether MCP can explicitly select an editor view
- Policy for disk mutations under an open overlay
- Policy for unsaved `elm.json` and `elm.dev.json`
- Snapshot retention and eviction

### Stage 2: Add Disk And Overlay Storage

- Add per-connection overlays with document versions.
- Keep disk contents independently refreshed.
- Add immutable view snapshots.
- Clean overlays on `didClose` and connection termination.
- Add canonical path handling.

### Stage 3: Make LSP Content Reads View-Aware

- Route formatting through the connection's overlay.
- Route direct source reads through the selected view.
- Track and validate LSP document versions.
- Correct UTF-16 position conversion.
- Surface rejected incremental edits rather than silently retaining stale
  content.

### Stage 4: Isolate Compilation

- Pass `CompileContext` through memory compilation.
- Freeze source contents for each compile.
- Isolate or content-address incremental compiler artifacts.
- Reject publication when a compile finishes for an obsolete snapshot.

### Stage 5: Isolate Derived Results

- Key compile status, `FileInfo`, source graphs, docs, and test state by
  snapshot.
- Make diagnostic publication select the requesting connection's result.
- Separate debounce jobs by project and view.

### Stage 6: Make Non-LSP Consumers Explicit

- Force Vite/dev-server requests to `DiskView`.
- Only broadcast disk-view JavaScript to Vite/HMR clients.
- Force MCP to `DiskView` by default.
- Give interactive compilation a private ephemeral view.
- Route persisted mutations through the centralized mutation service.

### Stage 7: Remove Temporary Ownership Checks

Once disk and overlays are structurally separate:

- The filesystem watcher should always refresh `DiskStore`, including for open
  files.
- `updateVfsFromFs` should always refresh `DiskStore`.
- The P0 open-file filters can be removed because disk writes can no longer
  overwrite overlays.

## Important Risks

### Artifact Contamination

Source isolation is insufficient if one view can reuse `.elmi`, `.elmo`, or
details data produced by another view. Initially, use a private artifact
namespace per active view or a content-addressed cache with verified inputs.

### Mixed-Snapshot Compilation

A compile must not read some files before an editor change and others after it.
Freeze an immutable snapshot at job creation.

### Stale Result Publication

An old compile can finish after a new compile. Publish through a compare-and-set
against the current `SnapshotKey`; discard obsolete results.

### Multiple Editors

Two clients can hold different versions of the same path. Incremental changes,
analysis, diagnostics, and formatting must be isolated by connection.

### Disk Mutations Under Overlays

Git operations, generators, and MCP tools may change disk while an overlay is
open. Disk should update independently, the overlay should remain intact, and
the editor view should inherit unrelated base changes. Mutations to an
overlaid `elm.json` require an explicit reject, diverge, or rebase policy.

### Path Aliases

Relative paths, symlinks, casing, and deleted paths can defeat overlay lookup
if paths are not normalized consistently.

### Overlay And Artifact Leaks

Connection cleanup must remove overlays, cancel pending jobs, and evict private
artifacts. Stdio and HTTP lifecycle handling require special attention because
their cleanup differs from normal daemon TCP connections.

## Acceptance Tests

### Document Store

- Disk fallback works without an overlay.
- Two connections can hold different contents for the same path.
- Editing one connection does not change another connection or disk.
- Disk updates remain recorded while an overlay is open.
- Closing one overlay reveals current disk content only for that connection.
- Disconnect removes all overlays owned by that connection.
- Path aliases resolve to one document identity.

### LSP

- Formatting always uses the requesting connection's latest document version.
- Hover, definition, references, diagnostics, and code actions use the same
  immutable editor snapshot.
- Rejected or out-of-order `didChange` notifications cannot silently leave a
  stale document.
- UTF-16 edits after non-BMP characters are applied correctly.
- An obsolete compile cannot publish diagnostics over a newer compile.

### Compilation

- Two connections can compile contradictory versions of one file and receive
  different diagnostics.
- Overlay compiler artifacts cannot make a disk compile succeed or fail.
- Disk compilation remains unchanged while an LSP overlay contains errors.
- Repeated compilation of the same snapshot can reuse its own artifacts.
- Superseded overlay snapshots and artifacts are evicted.

### Vite

- `/dev/js` compiles saved disk content while an LSP overlay differs.
- `/dev/fileChanged` updates disk without replacing any overlay.
- Only disk-view compilation drives HMR output.
- Concurrent Vite and LSP compiles do not share incompatible artifacts or
  status.

### MCP

- Diagnostics, docs, module graph, and compile tools use disk while an LSP
  overlay differs.
- Dependency operations do not mistake another connection's overlay for an
  unsaved MCP change.
- Persisted MCP mutations invalidate disk and inherited editor snapshots.

### Code Generation

- Generated disk output becomes visible through editor-view fallback.
- Generated output does not overwrite an overlay for the same path.
- Unsaved `elm.dev.json` follows the documented initial restriction.

## Complexity Assessment

The storage layer alone is a small change. Correctly isolating compilation and
derived state is the majority of the work.

Rough estimates for one engineer familiar with the codebase:

| Scope | Estimate |
| --- | --- |
| Disk/overlay document store and lifecycle | 1-2 weeks |
| View-aware compiler and artifact isolation | 2-3 weeks |
| Snapshot-keyed analysis, docs, tests, and status | 1-2 weeks |
| Vite, MCP, codegen, mutation routing, and integration tests | 1-3 weeks |

A pragmatic production implementation is approximately 3-6 focused
engineer-weeks if initial restrictions are accepted. A fully robust
multi-client implementation with complete mutation and generated-file behavior
is approximately 6-10 engineer-weeks.

## Recommended Initial Restrictions

To keep the first implementation bounded:

- MCP uses `DiskView` only.
- Vite uses `DiskView` only.
- Only the newest overlay snapshot per connection is retained.
- Compiles for different views of one project may be serialized initially.
- Unsaved structural `elm.json` changes require save before project discovery
  or dependency changes take effect.
- Unsaved `elm.dev.json` changes require save before generation changes take
  effect.
- Overlay-aware MCP mutations are deferred.

These restrictions preserve the core user-visible goal: LSP features operate
on unsaved editor content while builds and external tooling operate on saved
disk content.

## Immediate Follow-Ups Before The Larger Refactor

Even if the overlay project is deferred, the existing synchronization path
should be hardened:

1. Track LSP document versions and reject out-of-order changes.
2. Implement UTF-16-aware range conversion.
3. Log and recover from rejected incremental edits instead of discarding the
   error.
4. Normalize paths at the file-cache and editor-open boundaries.
5. Add an integration test covering `didChange`, delayed compile refresh, and
   formatting.

These items reduce the chance of another stale-format incident while the full
disk/overlay architecture is being implemented.
