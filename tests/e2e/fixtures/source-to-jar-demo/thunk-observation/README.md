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

- `t1 = mkT1 i box`: payload one pointer (`box`, a non-trivial local
  `mkBox` application that can neither inline nor vanish) plus one
  full-word `Int#` lane — shape (1,1), native type 19 (`THUNK_1_1`).
  The trailing `box /= 42` guard (shared and `jvm-admit`, sequenced
  after all observation) is load-bearing for this shape: it is a
  second, strict, observable use that pins `box` as a sibling
  let-bound closure captured by `t1`. Single-use `box` collapses
  into `t1`'s body at both levels (measured native-O0 RED root
  cause: O0 STG nests the `mkBox` application inside `t1`, O1 STG
  evaluates `$wmkBox` strictly inside `t1`'s body — both leave a
  genuine (0,1) with desc 17 and zero pointers). With two uses —
  one lazy capture inside the never-entered `t1`, one strict demand
  after observation — float-in has no single inward target (O0)
  and the O1 inliner will not duplicate a non-trivial thunk RHS at
  two sites; `t1`/`t2` themselves are never forced anywhere.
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
  `thunkobs:caf-admitted` fallback exists only to fail loudly if the
  refusal ever stops firing. Never run natively.
- `jvm-refuse-pap`: unpacks a PAP fun-value; must die with the named
  fun-descriptor diagnostic on stderr and nonzero exit. Never run
  natively.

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
  nonzero info echoes), shared `table_name`/`label` pointers across
  two differently-sourced fun-values (contract sections 2, 5-6).
  Pointer words are compared within a run only, never dereferenced.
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

Deliberately not covered at Haskell level: literal `PAP`/`PAP` entry
bytes (no CString dereference in the fixture's pinned surface —
`readAddrOffAddr#` is a restricted F-A2 bridge requiring NATIVE profile
plus registered cells, and typed `InfoProv` selectors are unverifiable
in-repo; the literal bytes stay pinned by `WhereFromThunkPapCheck`
post-wiring), `IND`/`BLACKHOLE` observation, narrow captures, per-PAP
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

Status: CORRECTION (option-a shape enforcement), RED-UNVERIFIED until
coordinator qualification. Native-O0 RED was observed under the
coordinator lease: `desc-t1` fired with directly printed `d1 = 17`
(`THUNK_0_1`), the `d2 == 20` guard passed (inference), the `ptrs-t1`
guard fired (`sizeofArray# ptrs1 = 0`, inference), and `f1 == f2 == 1`
HITs passed. Phase-1 root-cause analysis proved this a disproven
fixture assumption, NOT a backend bug: single-use `box` was floated
into `t1`'s body (O0 STG) / specialized strictly into it (O1 STG), so
`t1`'s genuine free variables were `{i}` = (0,1) at both levels —
tag, asm, runtime, and unpack all agree; `t2` = (0,2) fully
consistent. Dumps: `/tmp/obs-dump-20261016` (`stg-O0.txt`,
`stg-O1.txt`, `asm-O0.txt`, `cmm-O0.txt`, `Dbg*` sources/binaries);
full phase-1 report in the coordinator session dir.

The original RED reproducer (source `6b74b9c3`, test `d23afb68`) is
IMMUTABLE and preserved in history; this revision is a new
correction, never an overwrite of the RED record. The sealed binding
(`install_fixture` exact-bytes assertion between this fixture and the
test's embedded copy) is preserved: both copies were updated
identically in this revision.

Correction (smallest runnable, Root-authorized): keep the intended
genuine (1,1) `t1` via the trailing strict `box /= 42` guard in both
`shared` and `jvm-admit` — a second observable use that pins `box`
as a sibling free variable at O0 (float-in has no single inward
target) and O1 (the inliner will not duplicate a non-trivial thunk
RHS at two sites); see the `mkBox` note in `Main.hs`. All 19/20 and
ptrs 1/0 expectations are kept, and a print-all diagnostic
(`thunkobs:diag` / `thunkobs:jvm-diag`) is bound BEFORE the
acceptance predicates so any RED carries the full observation vector
together on stderr (success bytes unchanged). No (1,1)-Haskell
coverage is lost; no shape is loosened; no observed thunk is forced;
no IND is observed; no independent-oracle file is touched.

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
weakened): the trailing box guard pins a genuine (1,1) `t1` (desc 19,
ptrs 1) at both `-O0` and `-O1` on both backends; pinned GHC emits
specialized `THUNK_1_1`/`THUNK_0_2` info tables for (1,1)/(0,2)
application thunks at both levels; native `whereFrom` HITs thunks
under `-finfo-table-map`; the integrator's per-site width proof
admits full-word `Int#`/`Word#` captures; fault framing keeps the
`REFUSED` + `unpackClosure#` convention the checks assert. Any window
RED —— native or JVM —— is a finding under the usual failing-first
discipline (fixture corrected, never predicates weakened).
