<!-- SPDX-License-Identifier: Apache-2.0 -->
# Compiled Haskell compact empty-region acceptance

`Main.hs` drives the three implemented empty-region primops
`compactNew#`, `compactResize#`, and `compactSize#` through an ordinary
`main :: IO ()`. It checks the pinned new/resize/size chain, region
independence, rounding boundaries, clamp bounds, shrink-still-appends,
and allocator-not-used reporting. Success prints exactly `compact:ok\n`
(11 bytes). Each failed predicate has a distinct error label and must
fail the run.

## Surface (reachability evidence, HEAD 9bda3a43)

- Pinned primops (`primops/vendor/primops.txt.pp`): `CompactNewOp
  "compactNew#"` (row 3509, `Word# -> State# RealWorld -> (#
  State# RealWorld, Compact# #)`), `CompactResizeOp "compactResize#"`
  (row 3519, `Compact# -> Word# -> State# RealWorld -> State#
  RealWorld`), and `CompactSize "compactSize#"` (row 3605, `Compact# ->
  State# RealWorld -> (# State# RealWorld, Word# #)`), all `GenPrimOp`.
- Real Haskell surface: `import GHC.Exts` with `MagicHash` and
  `UnboxedTuples`, proven by in-tree call sites already built against
  pinned GHC: `tests/primops/fixtures/compact-region/CompactRegionEntry.hs`
  (all three primops, differential arms 0..11),
  `tests/primops/fixtures/compact-region/CompactRegionNegative.hs` (all
  three through `IO`), and `oracle/0005/corpus/N05Compact/N05Compact.hs`
  (`compactNew#`). This fixture follows the `CompactRegionEntry`
  discipline (NOINLINE helpers, literal `Word#` sizes) in `IO` form so
  every size is a runtime primop call at both `-O0` and `-O1`.
- JVM implementation: the three `CompactRegionFamily` plain emitters
  (one exact static call each into `CompactRegionOps`: `newRegion`,
  `resize`, `size`), pinned by `CompactRegionCheck` (the
  `new0 -> 4096, resize0 -> 8192, resize0 -> 12288` chain, independence,
  rounding, clamp, shrink, allocator-not-used).

## Predicates (exact pinned values, both backends)

Every value below is differential: `CompactRegionEntry` arms 0..11
require the JVM leg to match the pinned native oracle exactly.

1. `compact:new0-size` — `newSize 0## == 4096` (Entry arm 0).
2. `compact:resize0-size` — `resizeSize 0## == 8192` (Entry arm 1).
3. `compact:chain-size` — new0, resize0, resize0 `== 12288` (Entry arm 2).
4. `compact:indep-resized` — resized twin `== 8192` (Entry arm 3, first).
5. `compact:indep-untouched` — untouched twin `== 4096` (Entry arm 3, rest).
6. `compact:new-round-down` — `newSize 3992## == 4096` (Entry arm 4).
7. `compact:new-round-up` — `newSize 3993## == 8192` (Entry arm 5).
8. `compact:resize-round-down` — `resizeSize 4072## == 8192` (Entry arm 6).
9. `compact:resize-round-up` — `resizeSize 4073## == 12288` (Entry arm 7).
10. `compact:new-clamp` — `newSize 10000000## == 1032192` (Entry arm 8).
11. `compact:resize-clamp` — `resizeSize 50000000## == 1036288` (Entry arm 9).
12. `compact:shrink-appends` — new(10000000), resize(4073) `== 1040384`
    (Entry arm 10).
13. `compact:allocator-not-used` — `newSize 100## == 4096` (Entry arm 11).

No size, region count, or address appears in stdout: only the fixed
`compact:ok` marker (the clock pattern).

## Scope

Empty regions only. Explicitly excluded from this acceptance
— no fake full coverage is claimed:

- Graph operations `compactAdd#` and `compactAddWithSharing#`.
- Membership tests `compactContains#` and `compactContainsAny#`.
- Block walks `compactGetFirstBlock#` and `compactGetNextBlock#`,
  `compactAllocateBlock#`, and `compactFixupPointers#`.
- The native-invalid zero-block refusal sub-case (JVM-only refusal,
  covered by `CompactRegionCheck` and the `CompactRegionNegative`
  sites, never run natively).
- High-bit `Word#` wrap/clamp values (same unsigned path on both
  targets; differential arms are future work per `CompactRegionEntry`).
- Concurrent-resize linearization (a `CompactRegionCheck` property, not
  a Haskell predicate).

`tests/e2e/test_packaged_haskell_compact.py` copies this exact source
into fresh directories outside the checkout. Native GHC compiles it
separately at `-O0` and `-O1`. The installed CLI compiles fresh source at
`-O1`; a separate explicit opt-in covers `-O0` after `-O1` qualification.
Only the resulting jar is copied into the JVM run directory. Both
backends require exit 0, exactly 11 stdout bytes, and empty stderr. The
existing demo and sandbox helpers provide sanitized environments,
restricted filesystem access, no network, owned process cleanup, and
separate stdout/stderr logs. Compile wall limits are 1,800 seconds;
runtime wall limits are 120 seconds; native runtime CPU is limited to 60
seconds. Sources and artifacts are retained before execution.

The prepared install must be refreshed with the current compact RTS and
compiler before JVM qualification, using the accepted boot snapshot and
frontend producer. The test checks the installed driver against this tree,
reads the install's recorded JDK, and never installs, rebuilds the
frontend, or falls back to a cached Main program.

Focused commands for a leased window, using Nix-provided pinned tools:

```sh
GHC_JVM_COMPACT_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact.PackagedHaskellCompact.test_native_O0 \
    tests.e2e.test_packaged_haskell_compact.PackagedHaskellCompact.test_native_O1 -v
GHC_JVM_COMPACT_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact.PackagedHaskellCompact.test_01_installed_O1 -v
GHC_JVM_COMPACT_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_COMPACT_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact.PackagedHaskellCompact.test_02_installed_O0 -v
```

## OWED (not claimed by this fixture)

- Leased qualification: DONE 4/4 actual PASS 2026-10-16 (native
  `-O0`/`-O1` + installed JVM `-O1` + explicit JVM `-O0` opt-in;
  exact 11B/empty/0; proof in `out/compact-bound-20261016/`).
- The eight graph/block primops above (genuinely implemented; their
  own compact-graph acceptance prep, OWED) before any full-compact
  claim.
- High-bit wrap/clamp differential arms (pending a leased native
  capture, per `CompactRegionEntry`).
- Zero-block JVM-only negative runs from the `CompactRegionNegative`
  sites (expecting an exception, never a value).

Status: QUALIFIED 4/4 2026-10-16 (native `-O0`/`-O1`, installed JVM
`-O1`, JVM `-O0` opt-in; exact 11B/empty/0). Missing selectors still
produce explicit `SKIP (NOT ACCEPTANCE)` results; a skip is never a
passed acceptance case.
