<!-- SPDX-License-Identifier: Apache-2.0 -->
# Compiled Haskell THUNK/PAP observation acceptance

`Main.hs` drives the frozen THUNK/PAP no-force carrier seam (Goal 0024,
"No-force carrier image/layout/ownership contract", sections 1-9) through
an ordinary `main :: IO ()`: `whereFrom# :: a -> Addr# -> State# s ->
(# State# s, Int# #)` via `import GHC.Prim` (hidden from `GHC.Exts`) and
`unpackClosure# :: a -> (# Addr#, ByteArray#, Array# b #)` via
`GHC.Exts`. Pinned provenance: ghc-src rev `2c2ebfa8`,
`compiler/GHC/Builtin/primops.txt.pp` `WhereFromOp` (row 714) and
`UnpackClosureOp`, `GenPrimOp`, `NoEffect`, out-of-line; native oracle is
pinned GHC 9.14 with `-finfo-table-map` for the native HIT legs.

## Fixture design

Two local application thunks over opaque `NOINLINE` producers:

- `t1 = mkT1 i ba`: payload one pointer (`ba`, a one-word
  `ByteArray#` holding 42, allocated and frozen by state-threaded
  primops inside `shared`/`jvm-admit` just before the observation
  lets) plus one full-word `Int#` lane — shape (1,1), native type
  19 (`THUNK_1_1`). `ByteArray#` is an unlifted GC-traced pointer,
  so the capturing thunk keeps it alive from the pointer section
  and `unpackClosure#` reports one pointer. The shape is pinned by
  data dependence on IO-produced state at every `-O` level (the
  allocation cannot float or fold, the primop read in `mkT1`'s body
  cannot resolve against a runtime array, and floating the unlifted
  read out of the never-entered `t1` would speculate evaluation),
  not by demand. The trailing box-value guard (shared and
  `jvm-admit`, sequenced after all observation) reads the array
  through `w64` and pins the payload VALUE (42); `t1`/`t2`
  themselves are never forced anywhere. An earlier lifted-`box`
  sibling-pin design is RETIRED: single-use `box` collapsed into
  `t1`'s body at both levels (phase-1 native-O0 RED root cause),
  and the two-use guard variant still measured (0,1) at native
  `-O1` (fresh `-O1` STG: `-ffull-laziness` floated the closed box
  RHS to top level, leaving `t1` with free vars `{i}`; see the
  `mkT1` note in `Main.hs`).
- `t2 = mkT2 i w`: payload two full-word lanes (`Int#`, `Word#`), no
  pointers — shape (0,2), native type 20 (`THUNK_0_2`).

Opacity discipline: `NOINLINE` on every producer keeps `-O1` from
case-of-known-constructor folding either thunk into a `Con`; the let
bindings keep all free variables local so full laziness cannot float
either thunk into a CAF. Both thunks are observed with `whereFrom#` and
`unpackClosure#` strictly before any forcing — nothing in the program
ever forces them — so both backends observe dynamic `UNEVALUATED`
suspensions. On the JVM this maps to plain-constructor `Thunk` values
(`Codegen` local-thunk sites, never `cafThunk`), admitted by the gate
(dynamic, `UNEVALUATED`, non-caf, clean env, width-proofed `Int#`/`Word#`
lanes) once the integrator's wiring batch lands.

PAP legs observe fun-values (lambdas with distinct bodies), which
allocate directly as `Pap` objects (`Codegen` fun-value sites,
reentrant + non-empty args). Forced under-application suspensions would
`IND` on the JVM, and indirectee observation is not claimed (contract
section 9), so the fixture never forces for PAP observation.

## Modes

`main` dispatches on `argv` (`getArgs`, precedented by the `args`
fixture). Native runs pass no arguments and always execute `shared`.

- `shared` (no arguments): six backend-agnostic predicates plus the
  load-bearing box-value guard, exit 0 with exactly `thunkobs:ok\n`
  (12 bytes), empty stderr. Any predicate failure carries the full
  `thunkobs:diag` observation vector (flags, descs, pointer counts,
  box value) on stderr; success bytes are unchanged.
- `jvm-admit`: JVM-only admits plus the load-bearing box-value guard,
  exit 0 with exactly `thunkobs:jvm-admit-ok\n` (22 bytes), empty
  stderr. Never run natively. Any predicate failure carries the full
  `thunkobs:jvm-diag` vector (sizes, pointer counts, ordinals,
  reserved words, ptr slot, payload words, PAP words, box value)
  on stderr; success bytes are unchanged.
- `jvm-refuse-caf`: unpacks the never-forced top-level CAF; must die
  with the named CAF diagnostic on stderr and nonzero exit. The
  `thunkobs:caf-admitted` fallback (marker + geometry since the
  phase-5 DCE fix) exists only to fail loudly if the refusal ever
  stops firing. Never run natively.
- `jvm-refuse-pap`: unpacks a PAP fun-value; must die with the named
  fun-descriptor diagnostic on stderr and nonzero exit (fallback is
  marker + geometry since phase 5). Never run natively.

## Shared vs target-defined (every decision cited)

Shared legs (`shared`, asserted identically on both backends):

- `wherefrom` HIT flags (`== 1`) on both thunks: native via
  `-finfo-table-map` (HIT-fixture precedent), JVM via lazy attach plus
  publish (contract sections 5-6).
- THUNK native-type shape rule: desc `19` for (1,1), `20` for (0,2)
  (contract section 3; pinned `ClosureTypes.h` THUNK 15-20). The
  specialized descs pin the full classified `(ptrs, nonptrs)` shape on
  both backends.
- Pointer counts: `sizeofArray#` `1`/`0` (contract section 4,
  classification over `refs[]`).

The shared mode asserts nothing about header words, total sizes, word
offsets, or word values: native thunk headers and payload layout are
link-defined (threaded vs non-threaded header width), while the JVM
two-word header, reserved zero, zero ptr slots, and numeric base are
explicitly target-defined (contract section 4).

Target-defined legs (`jvm-admit`, never run natively, never compared):

- THUNK data image: total `8*(2+ptrs+nptrs)` bytes (`32`/`32`),
  stable per-image ordinals (repeat-equal, nonzero, distinct across the
  two code sites), reserved word `0`, ptr-slot zeros, exact full-word
  payload (`17212176183586094827` from `opaqueI`,
  `18446744073709551615` from `opaqueW = maxBound` — the same
  derivation as the unpack-closure fixture) at the numeric base
  (contract section 4). `t2`'s two word lanes are asserted as a set:
  capture order follows an implementation-keyed sort the source cannot
  pin, so no lane order is asserted.
- PAP `whereFrom`: flag `1`, desc `25`, ONE shared image (equal
  nonzero info echoes), plus per-PAP typed generic-entry content
  (contract sections 2, 5-6): each fun-value is decoded with the
  qualified where-from-hit `getIPE` core and must read
  `ipName`/`ipLabel` `"PAP"`, `ipDesc` `25`, and empty
  `ty_desc`/`unit`/`module`/`src_file`/`src_span`, all forced
  inside the continuation. Cross-query `table_name`/`label`
  pointer identity is NOT asserted: `IpeOps.lookup` makes private
  per-call snapshot copies, so addresses differ across queries by
  design (`IpeOps.java:118-125`); the `jvm-pap-table`/`jvm-pap-label`
  tags now guard pap1/pap2 typed content respectively (tag strings
  kept). Only the info echo is compared across queries (the
  canonical shared-image key, stable by construction).
- `ofFunction`-as-25 (bare-FUN fun-values observing as PAP) is
  target-defined and never asserted as native equality (contract
  section 2; section 9 reserves native FUN-equivalence).
- Named refusals: the CAF needle
  `CAF/static thunk: THUNK_STATIC semantics outstanding` (contract
  sections 1, 5) and the PAP unpack needle `PAP` /
  `descriptor, not a closure` (contract section 4), each with the
  `REFUSED` + `unpackClosure#` framing the checks require. The fault
  surfaces as `ghc-jvm: fault: ...` on stderr with nonzero exit
  (`Main.java`, `Abi.EXIT_FAULT`).

The generic `PAP`/`PAP` entry bytes ARE covered at Haskell level via
the typed `InfoProv` selectors (`ipName`/`ipLabel`, forced inside
`getIPE`), the same qualified core as the where-from-hit fixture —
no raw `Addr#` dereference (`readAddrOffAddr#` stays out: a
restricted F-A2 bridge requiring NATIVE profile plus registered
cells). The same bytes stay independently pinned by
`WhereFromThunkPapCheck` (`cellMatches` on `OFF_TABLE_NAME`/
`OFF_LABEL` plus empty `ty_desc`/`unit`/`module`/`src_file`/
`src_span`, pap-hit legs). Deliberately not covered at Haskell
level: `IND`/`BLACKHOLE` observation, narrow captures, per-PAP
provenance, and cross-fiber races (all contract section 9).

## Scope and execution

`tests/e2e/test_packaged_haskell_thunk_observation.py` copies this exact
source into fresh directories outside the checkout. Native GHC compiles
it separately at `-O0` and `-O1` (always with `-finfo-table-map`; without
the flag native `whereFrom` always misses and the HIT legs cannot run).
The installed CLI compiles fresh source at `-O1` and runs all four
modes; a separate explicit opt-in covers `-O0` after `-O1`
qualification. Only the resulting jar is copied into each JVM run
directory. Success legs require exit 0, exact stdout bytes, and empty
stderr; refusal legs require nonzero exit plus the needles on stderr
(stdout explicitly unchecked). The existing demo and sandbox helpers
provide sanitized environments, restricted filesystem access, no
network, owned process cleanup, and separate stdout/stderr logs. Compile
wall limits are 1,800 seconds; runtime wall limits are 120 seconds;
native runtime CPU is limited to 60 seconds. Sources and artifacts are
retained before execution.

The prepared install must be refreshed with the current THUNK/PAP RTS
and compiler (integrator wiring batch: `Thunk.caf` + `cafThunk`,
`Info.thunkBlock` + per-site proof, `Code.markTrusted` +
`Linker.instance` call, `StackDecodeItbl` `imageForThunk`/`imageForPap`,
lazy attach/publish, gate widening, Codegen CAF emission sites plus
per-site proof computation) before JVM qualification, using the
accepted boot snapshot and frontend producer. The test checks the
installed driver against this tree, reads the install's recorded JDK,
and never installs, rebuilds the frontend, or falls back to a cached
Main program. `ThunkPapLayout`, `WhereFromThunkPapCheck`, and
`UnpackThunkPapCheck` remain the authoritative pins; this fixture adds
the compiled-Haskell end without touching them.

Focused commands for a leased window, using Nix-provided pinned tools
(native first for failing-first fixture validation, JVM after wiring):

```sh
GHC_JVM_THUNKOBS_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_thunk_observation.PackagedHaskellThunkObservation.test_native_O0 \
    tests.e2e.test_packaged_haskell_thunk_observation.PackagedHaskellThunkObservation.test_native_O1 -v
GHC_JVM_THUNKOBS_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_thunk_observation.PackagedHaskellThunkObservation.test_01_installed_O1 -v
GHC_JVM_THUNKOBS_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_THUNKOBS_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_thunk_observation.PackagedHaskellThunkObservation.test_02_installed_O0 -v
```

## Status and owed items

Status: QUALIFIED 4/4 (2026-10-16, exec75658 TERMINAL0, 154.34s,
stable, no skips): native O0/O1 + installed JVM O1/O0 ALL PASS on
install 04b4a06c-nullary (rts d2208cf4/compiler 9bab343a) — shared
12B, typed PAP admit 22B, both CAF/PAP refusals nonzero with named
needles. Binding `e1ce66cbbc335e5e`
(`out/thunk-observation-all4-20261016/`). Failing-first history
retained below (each RED with cause and fix); no reruns on
unchanged relevant inputs.

History (preserved). Phase-1 RED: native
`-O0` observed `desc-t1` with directly printed `d1 = 17`
(`THUNK_0_1`), `ptrs-t1` firing (`sizeofArray# ptrs1 = 0`,
inference), `f1 == f2 == 1` HITs passing. Root cause (proved from
dumps, NOT a backend bug): single-use `box` collapsed into `t1`'s
body at both levels (O0 STG nests the `mkBox` application inside
`t1`; O1 STG evaluates `$wmkBox` strictly inside `t1`'s body), so
`t1`'s genuine free variables were `{i}` = (0,1) — tag, asm,
runtime, and unpack all agree; `t2` = (0,2) fully consistent.
Dumps: `/tmp/obs-dump-20261016` (`stg-O0.txt`, `stg-O1.txt`,
`asm-O0.txt`, `cmm-O0.txt`, `Dbg*` sources/binaries); full phase-1
report in the coordinator session dir.

The option-a correction (`085c5991`) added a trailing strict
`box /= 42` guard as a second observable use. Leased qualification
then measured native `-O0` PASS (`thunkobs:ok`, 12 bytes, genuine
(1,1) with `d1 = 19`, `p1sz = 1`) but native `-O1` still RED with
the full vector `f1=1 d1=17 p1sz=0 f2=1 d2=20 p2sz=0 bx=42` plus
`ErrorCall desc-t1`. Fresh `-O1` STG of the corrected fixture
(`/tmp/obs-dump-20261016-corrected/stg-O1.txt`) root-caused it:
`-ffull-laziness` floated the CLOSED box RHS (`mkBox opaqueB`
mentions no local) to top level (lines 318-322, `box = \u [] ...`
among the top-level binds) while `t1` stays local (lines 373-378,
`t1 = \u [] case box of ...`); a top-level reference is static,
not payload, so `t1`'s local free variables are `{i}` = (0,1).
The guard's strict demand made float-OUT profitable instead of
pinning a sibling; `-O0` has no such float-out, hence the split.
Evidence: coordinator outcome
`/private/tmp/jvm-ghc-thunk-observation-corrected-qual-20261016-4a51dx11/outcome.json`
(2 tests, 1 failure).

Both RED records — the original reproducer (source `6b74b9c3`,
test `d23afb68`) and the corrected-`085c5991` O1 RED — are
IMMUTABLE and preserved in history; this revision is a new
correction, never an overwrite. The sealed binding
(`install_fixture` exact-bytes assertion between this fixture and
the test's embedded copy) is preserved: both copies were updated
identically in this revision (verified byte-equal after
unescaping).

Correction (phase 3, Root-authorized direction — more opacity):
RETIRE the lifted-box sibling pin and give `t1` a runtime-frozen
one-word `ByteArray#` pointer lane (`t1 = mkT1 i ba`;
`mkT1 :: Int# -> ByteArray# -> Int` reads the word plus `i`).
The (1,1) shape is pinned by data dependence on IO-produced state
rather than demand (see the `mkT1` note in `Main.hs`); the
trailing guard now pins the payload VALUE through a `w64` read.
A `mkBox (I# i)` re-anchor was evaluated and REJECTED on STG
grounds (wrapper unfolding would expose `case (I# i) of`, a
manifest constructor the simplifier resolves, making the box
trivial/duplicable). All 19/20 and ptrs 1/0 expectations, all
numeric payload words, all refusal needles, and all success bytes
are kept; the print-all diagnostic (`thunkobs:diag` /
`thunkobs:jvm-diag`, `bx=` now from the array read, same value)
stays bound BEFORE the acceptance predicates. No (1,1)-Haskell
coverage is lost; no shape is loosened; no observed thunk is
forced; no IND is observed; no independent-oracle file is
touched. No 19-at-O1 claim is made until the leased window
measures it.

Authored against the frozen contract sections 1-9,
`ThunkPapLayout.java`, both checks' headers and refusal needles, the
pinned primop rows (`WhereFromOp` row 714, `UnpackClosureOp`),
`WhereFromOps`/`UnpackClosureOps` javadoc (`PrimOps.cmm` notes), and
`Codegen` `allocateLocalThunks`/`fillLocalThunkEnvs` plus
`Admission.isThunkShape` (verified: local lets over application/lambda
`Closure` RHS map to `Thunk`/`Pap` with full free-variable capture;
`ConRhs` lets build eagerly and are avoided for observed thunks).

Owed until the integrator's wiring batch lands (genuine dependency, not
a re-run): every JVM leg (shared admit, `jvm-admit`, both refusals).
Native legs are fixture-validating (no JVM dependency). Missing
selectors produce explicit `SKIP (NOT ACCEPTANCE)` results; a skip is
never a passed acceptance case.

Load-bearing assumptions the leased window must confirm (recorded, not
weakened): data dependence on the runtime-frozen array pins a
genuine (1,1) `t1` (desc 19, ptrs 1) at both `-O0` and `-O1` on both
backends, with the trailing guard pinning the payload VALUE (42);
pinned GHC emits specialized `THUNK_1_1`/`THUNK_0_2` info tables for
(1,1)/(0,2) application thunks at both levels and keeps a
`ByteArray#` capture in the pointer section (GC-traceability
requires it); native `whereFrom` HITs thunks under
`-finfo-table-map`; the integrator's per-site width proof admits
full-word `Int#`/`Word#` captures and the whitelisted `ByteArray`
guest pointer; fault framing keeps the `REFUSED` + `unpackClosure#`
convention the checks assert. Any window RED —— native or JVM —— is
a finding under the usual failing-first discipline (fixture
corrected, never predicates weakened).

Correction (phase 4, governor-directed PAP-table predicate fix):
JVM-admit RED `thunkobs:jvm-pap-table` (`tn1=42604560336` vs
`tn2=42605777840`) root-caused to a false fixture assumption, NOT a
backend bug: the predicates asserted raw-CString ADDRESS equality
across two separately materialized output buffers, while frozen
contract section 6 promises generic PAP/PAP string CONTENT and
`IpeOps.lookup` deliberately makes private per-call snapshot copies
(`IpeOps.java:118-125`), so cross-call pointer equality is
structurally impossible (the `IpeCheck380-392` distinct-owners
requirement confirms it). No interning was added (unpromised
identity, explicitly refused). The fix replaces ONLY the two
cross-query pointer-identity predicates with per-PAP typed content
observations (`papProvOk`, the qualified where-from-hit `getIPE`
core, all comparisons case-forced inside the continuation):
`ipName`/`ipLabel` `"PAP"`, `ipDesc` `25`, remaining provenance
fields empty. Kept byte-unchanged: shared legs, native expectations,
all other admit predicates (including `e1 == e2`, the canonical
shared-image pin), success bytes, diag vectors, error labels, and
the `jvm-pap-table`/`jvm-pap-label` tag strings (now guarding
pap1/pap2 typed content respectively). Both copies (fixture and the
test's embedded mirror) were updated identically, verified
byte-equal after unescaping.

Correction (phase 5, refusal-leg DCE fix): the `-O1` leased window
measured `run-refuse-caf` printing the exact 22-byte
`thunkobs:caf-admitted` fallback with rc 0 and empty stderr (same
defect in `jvmRefusePap`), root-caused to a fixture bug, NOT a
backend bug: `case unpackClosure# caf of (# _,_,_ #) -> putStrLn
<constant>` discards every result, so GHC dead-code-eliminated the
pure primop and the leg never observed anything. Retained-JAR
evidence (`compile.retained-ThunkObs.jar`, `hs/main/Main.link.json`
plus `javap -p -c`): `jvmRefuseCaf`/`jvmRefusePap` (labels 11/16)
reference only the print chain (`hPutStr2` over `unpackCString#`
materializations of `thunkobs:caf-admitted` /
`thunkobs:pap-unpack-admitted`); their six emitted methods
(`b9`-`b11`, `b14`-`b16`) contain no `UnpackClosureOps.unpack` --
the class's exactly 5 unpack sites all belong to `shared` (2) plus
`jvm-admit` (3). The fix forces the returned array geometry
(`sizeofByteArray#`/`sizeofArray#`, runtime values GHC cannot fold,
same primop surface as the admit legs) into the fallback output,
case-forced before any print: the expected path faults during
evaluation, while an admit-bug path prints marker + geometry (rc 0,
failing `assertNotEqual` honestly). Carrier confirmations from the
same JAR: `caf` retains `kind=caf` (label 8, `refs [$wmkCaf, I#]`;
`b8` emits the dynamic worker application `w[0]=41, jump $wmkCaf`)
with no `Con` entry in the 9 `static_defs` -- not O1-folded
(`NOINLINE` on `mkCaf` + `caf` held despite the worker leak), absent
from `statics[]` and the 33 `CafRegistry` keys only through deadness
(DCE removed its sole use). The refuse-PAP `pap`/`x` have no
bindings at all (fully dead), while the textually identical admit
`pap1` (label 42, `kind=function arity=2`) compiles to the dynamic
`Pap` shape -- so no carrier pinning change was needed on either
leg, and a float of the closed-over-`x` fun-value would still be a
dynamic PAP (still refused). Refusal needles, deny tags/labels/modes,
success bytes, and diag vectors are unchanged; both copies were
updated identically, verified byte-equal after unescaping.
RED-UNVERIFIED until the leased rerun.
