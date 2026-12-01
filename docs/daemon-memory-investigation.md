# Daemon memory investigation (December 2026)

## Reproduction

`scripts/bench-daemon-memory.py` starts an instrumented daemon on private ports
with its own `ELM_DEV_HOME`. It copies application source directories, rewrites
the copied manifest's source paths, and copies the package cache. It does not
compile in the original project or connect to an existing daemon.

Example (macOS, with an existing populated package cache):

```sh
python3 scripts/bench-daemon-memory.py \
  --binary /absolute/path/to/elm-dev \
  --project /absolute/path/to/lore/app \
  --output /absolute/path/to/new-results-directory \
  --rounds 3 --phase docs --probe-test \
  --docs-file src/app/Main.elm --docs-file tests/MemoryProbe.elm
```

Set `ELM_DEV_HOME` to the application's populated cache if it uses a non-default
one. The benchmark **overrides it for the daemon and workers**. `--probe-test`
creates a test-only module importing `Main` in the copy, exercising a large test
dependency graph without depending on an application's in-progress test changes.
Use `--include-tests` and real `--docs-file` paths to exercise actual test files.

The results directory contains:

- `config.json`: workload and binary path.
- `samples.jsonl`: post-major-GC live heap, RTS heap capacity, process RSS,
  cumulative allocation, VFS size, project counts and elapsed time.
- `elm-dev.hp`: GHC closure-type heap census (`-hT`).
- `daemon.log` and `state.json`: diagnostic process output and ports.

`--phase all` also exercises saved edits, LSP initialization, actual `main`
hovers and diagnostics. All runs finish with a 12-second idle sample and stop
their own daemon. The 4 GiB heap cap is diagnostic protection, not a production
default or an RSS bound. Worker subprocess memory is not included in parent RSS.

## What the measurements distinguish

1. **Live heap**: objects surviving a major GC.
2. **RTS heap capacity**: live objects plus heap space retained by GHC.
3. **RSS / physical footprint**: pages charged to the process by the OS.

A large RSS immediately after compilation does not prove that the corresponding
amount of compiler data remains live. In the initial Lore reproduction, ordinary
compiles stabilized near 550 MiB live while RSS stayed around 2.4 GiB. An idle
LSP run fell to about 1.1 GiB RSS with 468 MiB live. Enabling
`--disable-delayed-os-memory-return` was not a demonstrated cure; default idle
collection also returned memory. Production builds now enable `-T` by default
so `/dev/memory` can distinguish these quantities without restarting merely to
enable statistics.

## Confirmed documentation problems

Before this fix, every local file/module/value docs request called
`compileFullAnalysis`, even when normal compilation had already published fresh
docs. A repeated Main-file request in Lore allocated roughly 14 GiB per request
(cumulative allocation, **not** retained memory).

Test-context docs also called that compiler in the long-lived daemon. This
bypassed 0.7.0's diagnostic/execution isolation and added test-context source and
binary artifacts to its global file cache. A preliminary test-doc workload grew
the cache from about 82 to 145 MiB and left additional live data in the daemon.

The fix reuses fresh production snapshots and compiles test docs in disposable,
serialized, bounded workers. Only the requested module's serialized docs return.
This does not remove normal editor analysis, bound the entire daemon's RSS, or
establish the exact request history behind the original 8.2 GiB process.

## Before / after

One run per binary against a copied Lore app: cold production check, then three
rounds querying both `Main` and a test-only `MemoryProbe` importing `Main`, then
12 seconds idle and a major GC. The baseline is Lore's packaged 0.7.0 binary;
the patched binary is this working tree. These are workload measurements, not
statistical performance guarantees.

| Parent daemon, final idle sample | Packaged 0.7.0 | Patched |
| --- | ---: | ---: |
| Live heap | 784 MiB | 463 MiB |
| RTS heap capacity | 1,770 MiB | 1,008 MiB |
| RSS | 3,686 MiB | 1,232 MiB |
| File cache | 142 MiB | 78 MiB |
| File-cache entries | 3,974 | 2,525 |

The baseline's cache grew from 2,497 entries after cold compilation; the patched
daemon started at 2,511 and stabilized at 2,525. The small production-cache
refresh is distinct from retaining an additional test compiler context.

Each warm two-query round took about 34–38 seconds before, versus 17 seconds
after. Parent allocation fell from approximately 29–31 GiB per warm round to
100 MiB. Work performed in a disposable worker is **excluded** from those parent
allocation and RSS figures; test documentation still requires compilation.

An additional patched editor workload (three edits, three Main docs queries,
LSP initialization, three non-null hovers and diagnostics) stabilized at
466 MiB live and a 78 MiB file cache. Main docs took about 0.34 seconds each.
However, RSS remained about 2.9 GiB even after the idle interval, while RTS heap
capacity had fallen to 1.0 GiB. Therefore **the 1.2 GiB result above is not an RSS
ceiling or a guarantee of prompt OS page reclamation**. The fix removes the
demonstrated test-context retention and repeated full analysis; it does not
explain every page charged to the original daemon.

The full Haskell regression suite passed all 158 tests. Targeted regressions
also check repeated workers, changed files, type errors, malformed and oversized
responses, and production snapshot reuse. The diagnostic data is intentionally
kept out of the repository: results contain a private source copy and paths.

## Follow-up: where the remaining memory went

### Live data versus reclaimed pages

An instrumented **disposable** daemon removed individual cache roots, requesting
a heap census and major collection after each removal. These destructive
diagnostic hooks were removed from the source afterward; they are not shipped.
One run began with 463 MiB live:

| Diagnostic removal, in order | Live heap afterward |
| --- | ---: |
| Nothing | 463 MiB |
| Warnings | 341 MiB |
| Import-name localizers | 271 MiB |
| Deferred hover indexes | 271 MiB |
| Canonical ASTs | 171 MiB |
| Documentation and its snapshots | 94 MiB |
| Remaining file-info records | 92 MiB |
| Dependency package docs | 89 MiB |
| Compilation results | 89 MiB |
| File cache | 1.4 MiB |

These are **marginal reductions in that order**, not independent object sizes:
several roots share canonical types and source data. The closure census confirms
that the major groups are canonical types/ASTs, maps/lists, and byte arrays, not
unaccounted native allocations.

Despite dropping essentially all live compiler data, RSS remained 2.2–2.5 GiB.
The default-runtime control also stayed at 2.7 GiB physical footprint after 30
seconds idle with only 465 MiB live and about 1.0 GiB of RTS heap capacity.
`--disable-delayed-os-memory-return` likewise left a multi-GiB footprint.

### macOS/GHC memory-return behavior

GHC 9.2.8's [`rts/posix/OSMem.c`](https://github.com/ghc/ghc/blob/ghc-9.2.8-release/rts/posix/OSMem.c)
uses `madvise(MADV_FREE)` for released heap pages, or `MADV_DONTNEED` with the
eager-return flag. A separate 256 MiB native allocation test on this Mac measured:

| Advice on the touched allocation | Physical footprint afterward |
| --- | ---: |
| `MADV_FREE` | 257 MiB |
| `MADV_DONTNEED` | 257 MiB |
| `MADV_FREE_REUSABLE` | 1 MiB (256 MiB marked reusable) |

`MADV_FREE` pages are real resident pages, but the application has discarded
them and the kernel can reclaim them under pressure. They are not live Haskell
objects. More application-level GC cannot collect them again.

A diagnostic-only Darwin interposition shim changed the GHC heap's release
advice to `MADV_FREE_REUSABLE`, paired with `MADV_FREE_REUSE` on recommit.
The otherwise unmodified editor workload then finished at **1.1 GiB physical
footprint**, although raw RSS still read 2.4 GiB. This independently confirms the
origin of much of the gap and also shows why RSS and Activity Monitor's charged
footprint must not be treated interchangeably.

The shim is **not installed or shipped**. A durable accounting/reclamation
change belongs in the Darwin RTS memory-management path, with its allocation
and reuse behavior tested—not in a process-wide injected workaround.

### Additional application retention fixed

The root-removal experiment identified unnecessary retention, not just useful
editor state:

- Warning enrichment was deferred, keeping source/canonicalization inputs and
  dependency interface maps reachable.
- An unevaluated localizer kept a source module alive just to eventually
  construct its small import lookup table.
- Deferred documentation extraction retained canonical/type-inference inputs.
- The file cache accepted deferred strict-ByteString computations from binary
  encoders/builders. Until evaluated, these entries could hold the original
  optimized graphs instead of just their serialized bytes. Even reading cache
  statistics could force serialization, making diagnostic reads affect liveness.

Successful memory compilation now materializes warnings (including inferred
types and alias bodies), localizers, and documentation before caching them.
Hover inference remains lazy: it only needs the canonical AST already retained
for editor functionality. The file cache also evaluates ByteString values
before insertion, making its stated byte count represent materialized contents.
No diagnostics, docs, or canonical editor ASTs are deliberately discarded.

With derived values materialized, the same three-edit/docs/hover workload
stabilized at **272 MiB live**, down from approximately 466 MiB. RTS heap capacity
fell from about **1,012 to 624 MiB**. Warm edits took about 0.8 seconds, docs
0.17 seconds, and hover/diagnostic rounds 0.12 seconds in that run. RSS still
reflected the cold-compilation high-water pages, as expected from the native
experiment. This is a live-retention improvement, not a claimed RSS ceiling.

After also materializing file-cache bytes on insertion, a clean control run
started at **273 MiB live immediately after the cold compile**, rather than
536 MiB with derived-value forcing alone (or 559 MiB before either fix).
It stayed at approximately **274 MiB live / 628 MiB RTS capacity** through all
three edits, docs queries, hovers, diagnostics and the idle interval. The file
cache held about 79 MiB of payload, with additional heap cost for path keys and
table entries. The rest of the live heap is primarily the intentionally retained
canonical editor AST/type data and materialized metadata.

All **161 regression tests passed**, including weak-reference tests showing that
cached warnings, docs and byte contents release their deferred input objects
while the cached result itself remains alive. These tests complement the RSS
measurements: an OS page-accounting change cannot make them pass by merely
changing a memory counter.

As a collector control, `--rts-option=-c` reduced final RSS to about 1.7 GiB
with 279 MiB live, versus 2.6 GiB RSS / 274 MiB live for the ordinary collector
in the adjacent run. However, the cold check plus its GC measurement took about
20 seconds instead of 14 seconds. Compacting collection also makes the forced-GC
measurement rounds more expensive. This is a potential low-memory tradeoff,
not a default change or a replacement for correct Darwin page-return accounting.
