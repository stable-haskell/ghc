<!-- SPDX-License-Identifier: Apache-2.0 -->
# Compiled Haskell compact-graph acceptance

`Main.hs` drives the seven genuinely implemented graph/block primops
`compactAdd#`, `compactAddWithSharing#`, `compactContains#`,
`compactContainsAny#`, `compactGetFirstBlock#`,
`compactGetNextBlock#`, and `compactAllocateBlock#` through an
ordinary `main :: IO ()`. It checks graph copies equal their
originals, membership bits read 1 inside and 0 outside (including
cross-region), block walks report the pinned 104/24/0 utilized bytes
with a null terminator and stable handles, and import blocks are real
writable chained memory. Success prints exactly `compact-graph:ok\n`
(17 bytes). Each failed predicate has a distinct error label and must
fail the run.

## Surface (reachability evidence, HEAD cfc92ad8)

- Pinned primops (`primops/vendor/primops.txt.pp`): `CompactAdd
  "compactAdd#"` (row 3584, `Compact# -> a -> State# RealWorld ->
  (# State# RealWorld, a #)`), `CompactAddWithSharing
  "compactAddWithSharing#"` (row 3597, same shape),
  `CompactContainsOp "compactContains#"` (row 3529, `Compact# -> a ->
  State# RealWorld -> (# State# RealWorld, Int# #)`),
  `CompactContainsAnyOp "compactContainsAny#"` (row 3535, `a ->
  State# RealWorld -> (# State# RealWorld, Int# #)`),
  `CompactGetFirstBlockOp "compactGetFirstBlock#"` (row 3541,
  `Compact# -> State# RealWorld -> (# State# RealWorld, Addr#,
  Word# #)`), `CompactGetNextBlockOp "compactGetNextBlock#"` (row
  3548, `Compact# -> Addr# -> State# RealWorld -> (# State#
  RealWorld, Addr#, Word# #)`), and `CompactAllocateBlockOp
  "compactAllocateBlock#"` (row 3556, `Word# -> Addr# -> State#
  RealWorld -> (# State# RealWorld, Addr# #)`), all `GenPrimOp`.
- Real Haskell surface: `import GHC.Exts` with `MagicHash` and
  `UnboxedTuples`, following the `CompactRegionEntry`/`Probe`
  discipline (NOINLINE helpers, custom manifest constructors,
  case-forced graphs so no thunk reaches a copy). Aux primops are
  landed scaffolding only: `eqAddr#`, the `nullAddr#` literal
  pseudoop, `readWord8OffAddr#`/`writeWord8OffAddr#` with
  `wordToWord8#`/`word8ToWord#` (the where-from fill/snap idiom).
- JVM implementation: the eight `CompactRegionFamily` codegen-owned
  handlers dispatching into `CompactBlockOps` (registered in
  `Primops`, wired in `Codegen`), with copies running the retained
  `CompactGraphOps.copyInto` explicit-deque session; pinned by
  `CompactBlockCheck` (membership, adds, re-adds, walks, stability,
  allocation, links, fixup refusal) and `CompactGraphCheck`
  (sharing, cycles, elision, capacity, deep chains, refusals), plus
  `CompactBlockEmitCheck` live tail/non-tail/fault emission legs.
  This is genuine implementation behind every driven op, not
  registration alone.

## Predicates (exact pinned values, both backends)

Every value below is differential: native GHC at `-O0`/`-O1` and the
installed JVM jar must agree exactly.

1. `g:contains-fresh` — contains of a never-added leaf `== 0`.
2. `g:contains-any-fresh` — containsAny of a never-added leaf `== 0`.
3. `g:add-leaf-equal` — added leaf copy equals the original.
4. `g:add-leaf-contains` — contains of the leaf copy `== 1`.
5. `g:add-leaf-contains-any` — containsAny of the leaf copy `== 1`.
6. `g:add-leaf-original-outside` — contains of the original `== 0`.
7. `g:add-pair-left` — added pair left field equals.
8. `g:add-pair-right` — added pair right field equals.
9. `g:add-pair-contains` — contains of the pair copy `== 1`.
10. `g:sharing-left` — sharing-added dag left field equals.
11. `g:sharing-right` — sharing-added dag right field equals.
12. `g:sharing-contains` — contains of the sharing copy `== 1`.
13. `g:sharing-contains-any` — containsAny of the sharing copy `== 1`.
14. `g:cross-region-outside` — copy owned by A reads `0` in B.
15. `g:walk-first-size` — first-block utilized `== 104`.
16. `g:walk-first-stable` — repeated first handles `eqAddr#`-equal.
17. `g:walk-second-size` — next-block utilized `== 24`.
18. `g:walk-second-nonnull` — second handle is not null.
19. `g:walk-past-last-size` — past-last size `== 0`.
20. `g:walk-past-last-null` — past-last handle is null.
21. `g:alloc-nonnull` — import block handle is not null.
22. `g:alloc-roundtrip` — byte 90 written at offset 32 reads back.
23. `g:alloc-chain-nonnull` — chained second block is not null.

No size, region count, or address appears in stdout: only the fixed
`compact-graph:ok` marker (the clock pattern).

## Scope

Seven graph/block primops over evaluated constructor graphs and
graph-free regions, matching the implemented slice. Explicitly
excluded — no fake full coverage is claimed:

- `compactFixupPointers#`: always refusing by design (serialized-CNF
  import has no JVM counterpart); no positive predicate exists.
- Unevaluated thunks anywhere in an added graph (JVM refuses loudly;
  native copies them): every graph here is case-forced first.
- Cyclic graphs (the no-sharing copy diverges boundedly by design).
- Static/nullary elision legs (static-sensitive; covered by
  `CompactGraphCheck`/`CompactBlockCheck`, never run here).
- Over-capacity and other refusal negatives (faults, not values;
  covered by the RTS checks).
- Sharing identity itself (reference identity is unobservable from
  Haskell; both variants assert equal copies plus membership).
- Block walks on regions holding copied graphs (refuse loudly by
  design); walks here use dedicated graph-free regions.
- Import-block sizing (unobservable from Haskell; exact
  `BLOCK_ROUND_UP` is pinned by `CompactBlockCheck`).
- `compactNew#`/`compactResize#` sizing (accepted empty-region slice;
  used here only as region scaffolding).

`tests/e2e/test_packaged_haskell_compact_graph.py` copies this exact
source into fresh directories outside the checkout. Native GHC
compiles it separately at `-O0` and `-O1`. The installed CLI compiles
fresh source at `-O1`; a separate explicit opt-in covers `-O0` after
`-O1` qualification. Only the resulting jar is copied into the JVM run
directory. Both backends require exit 0, exactly 17 stdout bytes, and
empty stderr. The existing demo and sandbox helpers provide sanitized
environments, restricted filesystem access, no network, owned process
cleanup, and separate stdout/stderr logs. Compile wall limits are
1,800 seconds; runtime wall limits are 120 seconds; native runtime CPU
is limited to 60 seconds. Sources and artifacts are retained before
execution.

The prepared install must be refreshed with the current compact RTS
and compiler before JVM qualification, using the accepted boot snapshot
and frontend producer. The test checks the installed driver against
this tree, reads the install's recorded JDK, and never installs,
rebuilds the frontend, or falls back to a cached Main program.

Focused commands for a leased window, using Nix-provided pinned tools:

```sh
GHC_JVM_COMPACT_GRAPH_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact_graph.PackagedHaskellCompactGraph.test_native_O0 \
    tests.e2e.test_packaged_haskell_compact_graph.PackagedHaskellCompactGraph.test_native_O1 -v
GHC_JVM_COMPACT_GRAPH_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact_graph.PackagedHaskellCompactGraph.test_01_installed_O1 -v
GHC_JVM_COMPACT_GRAPH_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_COMPACT_GRAPH_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact_graph.PackagedHaskellCompactGraph.test_02_installed_O0 -v
```

## OWED (not claimed by this fixture)

- Leased qualification itself: native `-O0`/`-O1` plus installed JVM
  `-O1` and the explicit JVM `-O0` opt-in (this prep was written
  source-only, with no build or run).
- `compactFixupPointers#` import publication (unimplemented; needs
  its own slice before any full-compact claim).
- Real-Haskell end-to-end proof that linker-built constructors flow
  through `copyInto` (no known blocker: the linker emits semantic
  tags for all manifest constructors, but only qualification proves
  the path).
- High-bit `Word#` wrap/clamp differential arms for the graph ops.
- Over-capacity, thunk, and cycle JVM-only negative runs (expecting
  a fault, never a value).

Status: PREP-ONLY, UNVERIFIED. Written source-only at HEAD cfc92ad8
with no build or run. Missing selectors still produce explicit
`SKIP (NOT ACCEPTANCE)` results; a skip is never a passed acceptance
case.
