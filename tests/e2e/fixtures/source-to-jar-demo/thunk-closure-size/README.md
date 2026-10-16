<!-- SPDX-License-Identifier: Apache-2.0 -->
# Compiled Haskell dynamic-THUNK closureSize# acceptance

`Main.hs` drives the frozen dynamic-THUNK `closureSize#` seam (Goal
0024, THUNK-CLOSURE-SIZE-ADOPTED) through an ordinary `main :: IO ()`:
geometry via `whereFrom# :: a -> Addr# -> State# s -> (# State# s,
Int# #)` (`import GHC.Prim`, hidden from `GHC.Exts`) and
`unpackClosure# :: a -> (# Addr#, ByteArray#, Array# b #)` (via
`GHC.Exts`), plus size numerics via `closureSize# :: a -> Int#` (via
ordinary `GHC.Exts` -- the pinned fork documents it as "Added to
`GHC.Prim`" in the ghc-prim changelog and `GHC.Internal.Exts`
re-exports `GHC.Internal.Prim` without hiding it; a Root probe proved
`import GHC.Exts(closureSize#)` typechecks, outcome
`/private/tmp/jvm-ghc-native-closure-size-exposure-20261016-vucfz9aq/outcome.json`).
Pinned provenance: ghc-src rev `2c2ebfa8`,
`compiler/GHC/Builtin/primops.txt.pp` `ClosureSizeOp` (rows
3893-3898, `GenPrimOp`, out-of-line, "returns the size of the given
closure in machine words"); native entry `rts/PrimOps.cmm:2257-2261`
(`stg_closureSizzezh` -- `size` z-encodes to `sizze`, same as the
`resizze`/`compactSizze` precedents) over `rts/Heap.c:18-20`
(`heap_view_closureSize` -> `closure_sizeW_` in `rts/ClosureSize.c`);
the symbol is defined in the built threaded and nonthreaded RTS
archives. Native oracle is pinned GHC 9.14 with `-finfo-table-map`
for the native HIT legs, compiled and linked without `-prof` and
without `-threaded` (non-profiling two-word `StgThunkHeader`).

An early prep reading ("no native closureSize#") was FALSIFIED during
authoring: text greps for `stg_closureSize`/`closuresize` miss the
z-encoded `stg_closureSizzezh`, and archive scans for `closuresize`
miss `closureSizze` the same way. The corrected chain above (plus the
Root exposure probe) is why this fixture asserts full native size
numerics rather than geometry-only. If the selected native compiler
ever rejects the import, its diagnostic is retained verbatim at
qualification and geometry-only becomes the explicit fallback -- but
the default is the full numeric differential.

## Fixture design

Three local application thunks over opaque `NOINLINE` producers and
one runtime-frozen array, with NO intermediate sibling lets between
the binders/array and the thunks:

- `t0 = mkT0 i w`: payload two full-word lanes (`Int#`, `Word#`), no
  pointers -- shape (0,2), native type 20 (`THUNK_0_2`), size 4. The
  lanes sit directly over the enclosing case binders: no closed
  sibling exists to float OUT at -O1 (the obs lesson), no single-use
  sibling exists to collapse IN at -O0 (the obs lesson), and wrapper
  unfolding at the call site still mentions `i` and `w`, so t0 stays
  (0,2) at every level.
- `tb = mkTb ba`: payload one pointer (`ba`, a one-word `ByteArray#`
  holding 42, allocated and frozen by state-threaded primops inside
  `shared`/`jvm-admit` just before the observation lets), zero
  non-pointer lanes -- shape (1,0), native type 16 (`THUNK_1_0`),
  size 3. `ByteArray#` is an unlifted GC-traced pointer, so the
  capturing thunk keeps it alive from the pointer section and
  `unpackClosure#` reports one pointer. The shape is pinned by data
  dependence on IO-produced state (the accepted obs pin, minus the
  `Int#` lane): the allocation cannot float or fold, the primop read
  in `mkTb`'s body cannot resolve against a runtime array, and
  floating the unlifted read out of the never-entered `tb` would
  speculate evaluation. The trailing box-value guard reads the array
  through `w64` (`indexWord64Array#`), textually distinct from
  `mkTb`'s `indexWordArray#`, so the two reads cannot CSE.
- `tm = mkTm i ba`: the array plus one `Int#` lane -- shape (1,1),
  native type 19 (`THUNK_1_1`), size 4. The identical accepted obs-t1
  recipe (see the `mkT1` note in the thunk-observation fixture).

Opacity discipline: `NOINLINE` on every producer keeps `-O1` from
case-of-known-constructor folding any thunk into a `Con`; the lets
keep all free variables local so full laziness cannot float any
thunk into a CAF. `shared` and `jvm-admit` never force anything, so
both backends observe dynamic `UNEVALUATED` suspensions there. On
the JVM this maps to plain-constructor `Thunk` values (Codegen
local-thunk sites, never `cafThunk`), admitted by the gate (dynamic,
`UNEVALUATED`, non-caf, clean env; the refs-only `tb` needs no
width proof, the word lanes need the per-site full-width proof) once
the integrator's wiring batch lands.

The `jvm-admit` repeat leg (`remeasure`, `NOINLINE`) keeps the two
same-thunk t0 readings textually distinct (direct call versus helper
call) so same-body CSE cannot silently unify them into one
evaluation and defang the stability check; authoritative
non-disturbance additionally lives in the RTS-level checks.

The force leg builds a fresh t0, pins the unforced carrier in an
owned `MutVar#` (`newMutVar#` BEFORE forcing), forces it through
the STATEFUL primop `seq#` consuming the post-store state s1
(`case seq# t0 s1 of (# s2, forced #)`), checks the computed
result `-1234567890123456790` (= opaqueI + word2Int# maxBound =
-1234567890123456789 + (-1), no overflow) on the seq# RETURN,
proving the body really ran from suspension, then loads the SAVED
reference with `readMutVar#` on the post-force state s2 and
measures THAT with `closureSize#`. The cell still designates the
same heap object after the update, so the operand is the genuine
post-update IND; `saved` is a fresh read result opaque to
case-binder substitution (never the `I#` Con). Post-force, the JVM
carrier is an IND and `closureSize#` must FAULT without chasing;
natively an IND measures 2 (`sizeofW(StgInd)`), so the
force-fault mode is JVM-only by design.

Anti-demand mechanism: the strict use of t0 lives INSIDE `seq#`,
whose input `State#` token is produced by the store -- floating
the evaluation ahead of `newMutVar#` would break `State#`
linearity, so the simplifier cannot do it. State-token data
dependence is the only order the simplifier must respect; the
whole chain (store -> force -> read -> measure) is one unbroken
`State#` thread (s0 -> s1 -> s2 -> s3). The previous form used a
pure `case t0` force and FAILED at measured -O1 STG-final: demand
analysis saw the strict use and produced `case mkT0 i w of t0 {
__DEFAULT -> case newMutVar# [t0 ...] ... }`, and a case
scrutinee is ALWAYS entered to WHNF (`__DEFAULT` waives matching,
never evaluation) -- so the cell held the evaluated `I#` Con and
the leg would ADMIT with a Con size. The as-pattern form was
likewise wrong: `case t0 of t@(I# r)` binds `t` to the CASE
RESULT (the evaluated Con), not the IND object.

Predicted -O1 STG shape (coordinator check): a local updatable
THUNK `t0 = mkT0 i w` (or its unfolded body, still mentioning the
local `i`/`w` binders) allocated and passed UNEVALUATED to
`newMutVar#`; NO case scrutinises `t0`/`mkT0` ahead of the store;
the only strict use is `seq# t0 s1` (or its CorePrep-ordered case
equivalent); the numeric case scrutinises the seq# return; the
final `readMutVar#` consumes post-force state s2; `closureSize#`
applies to the read result `saved` with its `Int#` demanded via
`show` into the fallback `putStrLn`.

## Modes

`main` dispatches on `argv` (`getArgs`, precedented by the `args`
fixture). Native runs pass no arguments and always execute `shared`.

- `shared` (no arguments): the full cross-backend differential --
  whereFrom HIT flags, descs, pointer counts, and `closureSize#`
  numerics for all three shapes, plus the load-bearing box-value
  guard. Exit 0 with exactly `thunksize:ok\n` (13 bytes), empty
  stderr. Any predicate failure carries the full `thunksize:diag`
  observation vector (flags, descs, pointer counts, sizes, box value)
  on stderr; success bytes are unchanged.
- `jvm-admit`: the JVM size battery -- t0 measured twice (direct,
  then via `remeasure`), tb, tm, plus the box-value guard. Exit 0
  with exactly `thunksize:jvm-admit-ok\n` (23 bytes), empty stderr.
  Never run natively (native numerics already run in `shared`; the
  repeat is a JVM admission check). Any predicate failure carries the
  full `thunksize:jvm-diag` vector on stderr.
- `jvm-refuse-forced`: forces t0, checks the numeric result, then
  measures the forced carrier; must die with the `REFUSED` +
  `closureSize#` fault framing on stderr and nonzero exit. A wrong
  force result errors WITHOUT the needles (fail-closed RED carrying
  the observed value). The `thunksize:forced-admitted` fallback
  exists only to fail loudly if the refusal ever stops firing. Never
  run natively (native measures IND as 2 instead of faulting).

## Shared vs target-defined (every decision cited)

Shared legs (`shared`, asserted identically on both backends):

- `wherefrom` HIT flags (`== 1`) on all three thunks: native via
  `-finfo-table-map` (HIT-fixture precedent), JVM via lazy attach
  plus publish (no-force carrier contract sections 5-6; the (1,0)
  attach is new shape coverage for the wiring batch).
- THUNK native-type shape rule: desc `20` for (0,2), `16` for (1,0),
  `19` for (1,1) (pinned `rts-headers/.../ClosureTypes.h:42-48`;
  THUNK range 15-20). The specialized descs pin the full classified
  `(ptrs, nonptrs)` shape on both backends.
- Pointer counts: `sizeofArray#` `0`/`1`/`1` (classification over
  the payload pointer section on both backends).
- Size numerics: `closureSize#` `4`/`3`/`4`. Native rule
  (`rts/ClosureSize.c`: `sizeofW(StgThunk)` + lanes over the
  unconditional two-word `StgThunkHeader`,
  `rts/include/rts/storage/Closures.h:53-83`) agrees numerically
  with the frozen JVM rule (`2+ptrs+nonptrs` for dynamic
  UNEVALUATED non-CAF full-width THUNKs), so one assertion covers
  both.

The shared mode asserts nothing about header words beyond the
pinned two-word rule, word offsets, or word values.

JVM-only legs (never run natively, never compared):

- `jvm-admit` repeat stability: two same-thunk t0 readings agree at
  4 with tb/tm readings interleaved (no attach growth, no state
  change from measurement).
- Named refusal: post-force `closureSize#` dies with the `REFUSED`
  + `closureSize#` framing (the `HeapClosureOps` convention the
  `HeapClosureSizeCheck` battery asserts: fault message contains
  both). Carrier-specific wording beyond the framing is
  target-defined and never asserted. The fault surfaces on stderr
  with nonzero exit (`Main.java`, `Abi.EXIT_FAULT`).

Deliberately not covered at Haskell level: CAF/BH carriers (fault
per the frozen rule; covered by RTS-level refusal batteries, not
this fixture), `Con` sizes (unchanged behavior, covered by the
heapclosure fixture), PAP sizes, literal entry bytes, per-shape IPE
provenance, and cross-fiber races.

## Scope and execution

`tests/e2e/test_packaged_haskell_thunk_closure_size.py` copies this
exact source into fresh directories outside the checkout. Native GHC
compiles it separately at `-O0` and `-O1` (always with
`-finfo-table-map`; without the flag native `whereFrom` always
misses and the HIT legs cannot run) and links against the pinned
RTS, which defines `stg_closureSizzezh` -- no stub, no special
flags. The installed CLI compiles fresh source at `-O1` and runs
all three modes; a separate explicit opt-in covers `-O0` after
`-O1` qualification. Only the resulting jar is copied into each JVM
run directory. Success legs require exit 0, exact stdout bytes, and
empty stderr; the refusal leg requires nonzero exit plus the needles
on stderr (stdout explicitly unchecked). The existing demo and
sandbox helpers provide sanitized environments, restricted
filesystem access, no network, owned process cleanup, and separate
stdout/stderr logs. Compile wall limits are 1,800 seconds; runtime
wall limits are 120 seconds; native runtime CPU is limited to 60
seconds. Sources and artifacts are retained before execution.

The prepared install must be refreshed with the current THUNK RTS
and compiler (integrator wiring batch: dynamic-THUNK `closureSize#`
admission in `HeapClosureOps` + registration, per-site width
proofs, lazy attach/publish covering (1,0)/(1,1)/(0,2), gate
widening, forced-carrier (IND) refusal) before JVM qualification,
using the accepted boot snapshot and frontend producer. The test
checks the installed driver against this tree, reads the install's
recorded JDK, and never installs, rebuilds the frontend, or falls
back to a cached Main program. `HeapClosureOps`,
`HeapClosureSizeCheck`, `ThunkPapLayout`, `WhereFromThunkPapCheck`,
and `UnpackThunkPapCheck` remain the authoritative pins; this
fixture adds the compiled-Haskell end without touching them.

Focused commands for a leased window, using Nix-provided pinned tools
(native first for failing-first fixture validation, JVM after wiring):

```sh
GHC_JVM_THUNKSIZE_NATIVE_GHC=/absolute/path/to/pinned/ghc \
  python3 -m unittest tests.e2e.test_packaged_haskell_thunk_closure_size.PackagedHaskellThunkClosureSize.test_native_O0 \
    tests.e2e.test_packaged_haskell_thunk_closure_size.PackagedHaskellThunkClosureSize.test_native_O1 -v
GHC_JVM_THUNKSIZE_INSTALL_HOME=/absolute/path/to/refreshed/install \
  python3 -m unittest tests.e2e.test_packaged_haskell_thunk_closure_size.PackagedHaskellThunkClosureSize.test_01_installed_O1 -v
GHC_JVM_THUNKSIZE_INSTALL_HOME=/absolute/path/to/refreshed/install GHC_JVM_THUNKSIZE_O0=1 \
  python3 -m unittest tests.e2e.test_packaged_haskell_thunk_closure_size.PackagedHaskellThunkClosureSize.test_02_installed_O0 -v
```

## Status and owed items

Status: PREP, RED-UNVERIFIED until coordinator qualification under
lease. Source-only authoring, no runs; no shape or numeric claim is
made until the leased window measures it.

Authored against the frozen THUNK-CLOSURE-SIZE rule, the no-force
carrier contract sections 1-9, `HeapClosureOps`/`HeapClosureSizeCheck`
(headers plus the REFUSED/closureSize# convention), the pinned
primop row (`ClosureSizeOp` rows 3893-3898), the pinned native entry
(`stg_closureSizzezh`, `PrimOps.cmm:2257-2261`) and implementation
(`heap_view_closureSize`, `Heap.c:18-20`; `closure_sizeW_`,
`ClosureSize.c`), the pinned header layouts (`Closures.h:53-83`,
`StgInd`), the pinned closure-type tags (`ClosureTypes.h:42-48`),
the fork ghc-prim changelog ("Added to `GHC.Prim`"), the
`GHC.Internal.Exts` re-export (hiding list covers only
coerce/dataToTag*/whereFrom), the Root exposure probe outcome, and
`Codegen` local-thunk allocation (verified for the obs fixture:
local lets over application RHS map to `Thunk` with full
free-variable capture).

Owed until the integrator's wiring batch lands (genuine dependency,
not a re-run): every JVM leg (shared admit incl. sizes, `jvm-admit`
repeat, the force-fault refusal). Native legs are fixture-validating
(no JVM dependency). Missing selectors produce explicit `SKIP (NOT
ACCEPTANCE)` results; a skip is never a passed acceptance case.

Load-bearing assumptions the leased window must confirm (recorded,
not weakened): direct-over-binder lanes pin genuine
(0,2)/(1,0)/(1,1) shapes (descs 20/16/19, ptrs 0/1/1, sizes 4/3/4)
at both `-O0` and `-O1` on both backends, with the trailing guard
pinning the payload VALUE (42); pinned GHC emits specialized
`THUNK_0_2`/`THUNK_1_0`/`THUNK_1_1` info tables for these
application thunks at both levels and keeps each `ByteArray#`
capture in the pointer section (GC-traceability requires it);
native `whereFrom` HITs all three shapes under `-finfo-table-map`;
native `closureSize#` links (defined `stg_closureSizzezh`) and
returns 4/3/4; the integrator's per-site width proof admits the
full-word `Int#`/`Word#` lanes and the whitelisted `ByteArray`
guest pointer; the (1,0) whereFrom attach publishes; measurement
never disturbs (repeat reads 4); forced t0 computes
-1234567890123456790 and its carrier refuses without chasing;
fault framing keeps the `REFUSED` + `closureSize#` convention.
Any window RED -- native or JVM -- is a finding under the usual
failing-first discipline (fixture corrected, never predicates
weakened).
