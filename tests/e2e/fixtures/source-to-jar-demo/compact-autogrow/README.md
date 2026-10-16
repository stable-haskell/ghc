<!-- SPDX-License-Identifier: Apache-2.0 -->
# Compiled Haskell compact-autogrow acceptance

`Main.hs` drives packaged-Haskell compact auto-growth through the real
primops `compactAdd#`, `compactAddWithSharing#`, `compactContains#`,
and `compactSize#` over an ordinary `main :: IO ()`. It checks a fit
leg stays at 4096 bytes, two growth legs reach 8192 bytes, and a
fragmentation leg reaches 8192 bytes after 125 sequential fresh values
then 12288 bytes after the 126th; copies equal their originals
(lengths and checksums), and membership reads 1 inside and 0 outside.
Success prints exactly `compact-autogrow:ok\n` (20 bytes). Each failed
predicate has a distinct error label and must fail the run.

## Surface (reachability evidence, HEAD bc2f6a27)

- Pinned primops (`primops/vendor/primops.txt.pp`): `CompactNewOp
  "compactNew#"` (row 3509, `Word# -> State# RealWorld -> (#
  State# RealWorld, Compact# #)`), `CompactAdd "compactAdd#"` (row
  3584, `Compact# -> a -> State# RealWorld -> (# State# RealWorld, a
  #)`), `CompactAddWithSharing "compactAddWithSharing#"` (row 3597,
  same shape), `CompactContainsOp "compactContains#"` (row 3529,
  `Compact# -> a -> State# RealWorld -> (# State# RealWorld, Int#
  #)`), and `CompactSize "compactSize#"` (row 3605, `Compact# ->
  State# RealWorld -> (# State# RealWorld, Word# #)`), all
  `GenPrimOp`.
- Real Haskell surface: `import GHC.Exts` with `MagicHash` and
  `UnboxedTuples`, following the `compact-region`/`compact-graph`
  discipline (NOINLINE helpers, literal sizes, as-pattern-bound
  case-forced graphs so no thunk reaches a copy or membership test).
  `mkChain` builds bottom-up via a case on the recursive result with
  own-line alternatives (`t@End`, `t@(Node _ _)`); every Chain root
  and copy binds `root@(Node _ _)` / `cp@(Node _ _)` so fields are
  actual `Con` values. `mkWide` is a dynamic NOINLINE producer of 7
  `Int#` payloads. Sequential Wide adds thread `Compact#` and
  `State#` explicitly through NOINLINE `State#` helpers (never bound
  from `IO`, since `Compact#` is unlifted).
- JVM implementation (current, prep-only): copies run the retained
  `CompactGraphOps.copyInto` explicit-deque session
  (`CompactCopySession.executeBuild` charges `closureSize#` words via
  `CompactGraphStorage.tryCharge` against pinned group capacity and
  refuses loudly past capacity — never silent overrun, never implicit
  resize); sizes report allocator bytes via
  `CompactRegionOps.size` (`totalGroupAllocatorBytes`); the pure
  growth step `CompactBlockAccounting.autoAppend` exists but no copy
  path calls it. This test FAILS on the current runtime (fault or
  size mismatch on the growth/fragmentation legs) and PASSES after
  the auto-growth family implementation lands. That implementation is
  OWED, as is the final read-only auto-growth contract.

## Predicates (exact pinned values, both backends)

Every value below is differential after the implementation lands:
native GHC at `-O0`/`-O1` and the installed JVM jar must agree
exactly. All numeric expectations derive from the native header
model in Derivation, never from JVM counters.

1. `a:fit166-size` — Chain166 region size `== 4096` (no growth).
2. `a:fit166-len` — Chain166 copy length `== 166`.
3. `a:fit166-sum` — Chain166 copy checksum `== 13861`.
4. `a:fit166-contains` — contains of the Chain166 copy `== 1`.
5. `a:fit166-original-outside` — contains of the Chain166 original `== 0`.
6. `a:grow167-size` — Chain167 region size `== 8192` (one grown group).
7. `a:grow167-len` — Chain167 copy length `== 167`.
8. `a:grow167-sum` — Chain167 copy checksum `== 14028`.
9. `a:grow167-contains` — contains of the Chain167 copy `== 1`.
10. `a:grow167-original-outside` — contains of the Chain167 original `== 0`.
11. `a:grow200-size` — Chain200 sharing-region size `== 8192`.
12. `a:grow200-len` — Chain200 copy length `== 200`.
13. `a:grow200-sum` — Chain200 copy checksum `== 20100`.
14. `a:grow200-contains` — contains of the Chain200 copy `== 1`.
15. `a:grow200-original-outside` — contains of the Chain200 original `== 0`.
16. `a:frag125-size` — size after 125 sequential Wides `== 8192`.
17. `a:frag126-size` — size after the 126th Wide `== 12288`.
18. `a:frag-wide-equal` — the 126th Wide copy fields equal 126..132.

No size, region count, or address appears in stdout: only the fixed
`compact-autogrow:ok` marker (the clock pattern).

## Derivation (native header model only)

Frozen 64-bit contract (`rts/sm/CNF.c`, `rts/sm/BlockAlloc.c`,
`rts/include/rts/storage/Block.h`, `rts/Compact.cmm`, pinned by
`CompactBlockAccounting` and `CompactRegionOps`): 4096-byte blocks;
new-region overhead 104 bytes (`sizeof(StgCompactNFData)=80` +
`sizeof(StgCompactNFDataBlock)=24`); later-group overhead 24 bytes.
`compactSize#` reports allocator bytes (`totalW * 8`), never used
bytes. Growth appends whole block groups; the autosize step is
`max(autoBlockW * 8, BLOCK_ROUND_UP(sizeW * 8 + 24))` without a clamp
(`allocateForCompact`, `CNF.c:464-528`); placement is per-group
bump allocation with nursery/hp/hpLim advance (`CNF.c:443-527`): an
object that does not fit the current group's remaining usable words
triggers a new group, and leftover fragments do not combine across
groups.

- New0: `BLOCK_ROUND_UP(0 + 104) = 4096` (1 block, allocator 4096).
  First-group usable: `(4096 - 104) / 8 = 499` words. Later-group
  usable: `(4096 - 24) / 8 = 509` words.
- `Node Int# Chain`: header 1 word + 1 payload word + 1 pointer
  word = 3 words (same rule as `HeapClosureOps.constructorSizeWords`:
  `1 + max(1, payloadWords)`).
- `End`: static nullary with zero pointers, elided on both backends
  (native `Compact.cmm:271-280`; JVM `CompactGraphOps.isEligibleStatic`
  over the linker `guestStatic` bit): 0 words charged. This is an
  explicit assumption the native-first repro confirms; see OWED.
- `Wide` (7 `Int#`): header 1 word + 7 payload words = 8 words,
  always dynamic via the `NOINLINE mkWide` parameter (never static,
  never elided).
- Chain166: `166 * 3 = 498` words, fits the first 499 usable with 1
  word spare: no growth, size stays 4096.
- Chain167: `167 * 3 = 501` words, exceeds 499: the 167th node (3
  words) does not fit the 1 remaining word, so one group appends
  (`max(4096, BLOCK_ROUND_UP(3*8+24)) = 4096`); total allocator 8192,
  total usable `499 + 509 = 1008`.
- Chain200: `200 * 3 = 600` words, same one-group growth to 8192.
  Checksums are `sum 1..N`: 13861 (166), 14028 (167), 20100 (200).
- Wide fragmentation: first group holds `62 * 8 = 496` words and
  leaves 3; the 63rd Wide (8 words) does not fit 3, so a second
  group appends. The second group holds `63 * 8 = 504` words and
  leaves 5. After `62 + 63 = 125` Wides, aggregate free is `3 + 5 =
  8` words, yet no single group has 8 free, so the 126th Wide needs
  a third group. Sizes: 8192 after 125, 12288 after 126.

## Shared vs target-defined decisions

Every asserted predicate above is semantically shared (differential
after the implementation); every excluded behavior below is
target-defined or out of scope, with reasons.

Shared (asserted, must agree on both backends):

- Allocator sizes (4096/8192/12288): both backends report allocator
  bytes from the same header/block contract (native `totalW * 8`;
  JVM `totalGroupAllocatorBytes`). Growth counts follow the same
  per-group placement rule, not aggregate free words.
- Lengths, checksums, Wide field equality: copy correctness of
  evaluated constructor graphs is semantic; both backends copy field
  values exactly.
- Membership bits (1 inside, 0 outside): both backends implement the
  same owner-edge contract (native `BF_COMPACT` plus
  `objectGetCompact`; JVM copy-written `compactOwner`).
- `End` elision (0 words): both backends elide static constructors
  with zero GC-pointer fields by the pinned static rule. Reason it
  stays shared: the rule text matches (`Compact.cmm:271-280` vs
  `isEligibleStatic`); risk recorded under OWED (linker static
  marking must hold for `End`, else the fit leg moves to 8192 and
  the fixture revises — but the task pins Chain166, so Root confirms
  before any revision).
- `add` and `addWithSharing` coverage: both primops share the growth
  path (one leg each); sharing-vs-plain duplication is irrelevant
  here because chains are linear (no repeats), so both legs assert
  the same sizes and correctness.

Target-defined or out of scope (never asserted here):

- Fault text on exhaustion: the current JVM `REFUSED` diagnostic has
  no native counterpart (native grows); the test asserts success, so
  pre-implementation JVM runs fail by fault or size mismatch. Fault
  strings are never compared.
- Block walks on regions holding copied graphs: JVM refuses loudly
  (per-group utilized unrepresentable once copies exist as ordinary
  objects); native reports serialization sizes. Serialization is out
  of scope for this slice, so no walk appears here.
- Import allocation (`compactAllocateBlock#`) and fixup
  (`compactFixupPointers#`): no JVM publication counterpart; same
  exclusion as the compact-graph slice.
- Unevaluated thunks anywhere in an added graph: JVM refuses loudly
  while native evaluates them during the copy. Thunk forcing is out
  of scope; every graph here is as-pattern-bound post-case.
- Cyclic graphs, static elision beyond `End`, high-bit `Word#`
  wrap/clamp, concurrent-resize linearization, and autosize internals
  (`autoBlockW` values are unobservable except through the asserted
  growth sizes): covered by RTS checks or sibling slices, never run
  here.

## Scope

Auto-growth of evaluated constructor graphs through `compactAdd#`
and `compactAddWithSharing#`, observed via `compactSize#` allocator
bytes plus copy correctness and membership. Explicitly excluded — no
fake full coverage is claimed:

- Serialization and block-export sizing (walks refuse once copies
  exist; this slice never walks a region holding a graph).
- Thunk evaluation during copy (explicit JVM partial; all inputs
  evaluated).
- Cycles, import/fixup, `compactResize#` interplay with grown
  regions, and `compactNew#` sizing beyond new0 scaffolding.
- `compactContainsAny#` (covered by the compact-graph slice).
- Any JVM-counter-derived expectation: every number above comes from
  the native header/layout model.

`tests/e2e/test_packaged_haskell_compact_autogrow.py` copies this
exact source into fresh directories outside the checkout. Native GHC
compiles it separately at `-O0` and `-O1`. The installed CLI compiles
fresh source at `-O1`; a separate explicit opt-in covers `-O0` after
`-O1` qualification. Only the resulting jar is copied into the JVM run
directory. Both backends require exit 0, exactly 20 stdout bytes, and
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
GHC_JVM_COMPACT_AUTOGROW_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact_autogrow.PackagedHaskellCompactAutogrow.test_native_O0 \
    tests.e2e.test_packaged_haskell_compact_autogrow.PackagedHaskellCompactAutogrow.test_native_O1 -v
GHC_JVM_COMPACT_AUTOGROW_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact_autogrow.PackagedHaskellCompactAutogrow.test_01_installed_O1 -v
GHC_JVM_COMPACT_AUTOGROW_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_COMPACT_AUTOGROW_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_compact_autogrow.PackagedHaskellCompactAutogrow.test_02_installed_O0 -v
```

## OWED (not claimed by this fixture)

- Leased qualification itself: native `-O0`/`-O1` first (confirms
  the header-model derivations and the `End`-elision assumption on
  pinned native GHC), then installed JVM `-O1` and the explicit JVM
  `-O0` opt-in (this prep was written source-only, with no build or
  run). Current-JVM runs are the failing-first repro: growth legs
  fail by `REFUSED` fault (Chain200, fragmentation) or size mismatch
  (Chain167 reports 4096 instead of 8192).
- The final actionable read-only auto-growth contract (Root-owned):
  per-group usable accounting, nursery advance, autosize handling,
  and the exact growth sizes above.
- The compact-family auto-growth implementation (a followup by this
  lane owner on these same plus compact-family paths): copy-path
  growth through the `autoAppend` step with per-group placement (not
  aggregate capacity), so the fragmentation leg needs its third
  group despite 8 aggregate free words.
- `End`-elision confirmation on both backends: if either backend
  charges `End`, Chain166 becomes 500 words and the fit leg reports
  8192; the native-first repro settles this before any fixture change
  (the task pins Chain166/167/200, so no silent revision).
- Real-Haskell end-to-end proof that `Compact#`-taking `State#`
  helpers and the `Chain`/`Wide` layouts flow through `copyInto`
  (no known blocker, but only qualification proves the path).
- Block-export-after-growth, import/fixup, thunk, and cycle slices
  (each needs its own contract before any full-compact claim).

Status: QUALIFIED 4/4 (2026-10-16). JVM window (exec45371, install
04b4a06c-nullary with NULLARY-STATIC-REUSE, rts d2208cf4/compiler
9bab343a): installed JVM O1/O0 BOTH PASS, exact 20B stdout, empty
stderr, exit 0, 71.52s, + carried unchanged native O0/O1 (exact 20B)
=> 4/4; all 18 boundary/fragmentation/member/length/sum predicates
pass. Binding `88b624293f5f17fc`
(`out/compact-autogrow-jvm3-qual-20261016/`). Failing-first record
retained: parent patError compile-RED, then fit166-size runtime RED
(`out/compact-autogrow-jvm2-red-20261016/`). No reruns on unchanged
relevant inputs. Missing selectors still produce explicit `SKIP (NOT
ACCEPTANCE)` results; a skip is never a passed acceptance case.
