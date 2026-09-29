<!-- SPDX-License-Identifier: Apache-2.0 -->
# Void-argument application design note (post-DNI)

Status: DRAFT skeleton. Authority: verdict `VOID-ARG-APPLY-56e2c3e3.md`
(DO-NOT-INTEGRATE) over review `VOID-ARG-APPLY-56e2c3e3-REVIEW.md`.
Prose + tables only; no code, no fixtures, no pins.

## VD-1: Arity counting rule (void formals count)

**Rule.** The runtime PAP/function arity is the number of JSTG
(post-unarise) formals — GHC's RepArity — and a void formal counts as
one. A void application step decrements the outstanding count by one
and consumes no payload. Filling the last lane of `\x s -> ...`
therefore yields a PAP with one argument still outstanding — it waits
for the void step (`stg_ap_v` analogue) — and only the void step may
saturate and enter it. The "every formal" scale is exact in both
directions: a void-only unboxed tuple formal (`(# State#, State# #)`)
counts as 1 (one `voidArgId`), while a void component *inside* a
non-void lane tuple (`(# State#, a #)` → `[LiftedRep]`) counts as 0.
"Counts every `State#` formal" would be wrong for both shapes; only
"counts every post-unarise formal" is correct.

**GHC reference** (pinned `ghc-src` rev
`2c2ebfa8a18a017f023d3681efc98e6731281abd`, narHash verified against
`sources/manifest.json:9-23`):

- `compiler/GHC/Stg/Unarise.hs:360-366` (Note [Unarisation and
  arity]): the info-table arity is RepArity, the "number of
  (possibly-void) *registers*".
- `compiler/GHC/Stg/Unarise.hs:1002-1054` (Note [Unarisation of Void
  binders and arguments]) and `:1063-1068`: a function binder whose
  `typePrimRep` is `[]` becomes exactly one `voidArgId` — for
  `State# s`, for `(# #)`, and for `(# State# s, State# s #)`.
  `unariseFunArg` (`:1098-1108`) keeps a void argument as one
  `voidPrimId`.
- `compiler/GHC/StgToCmm/ArgRep.hs:155-172`: `slowCallPattern` counts
  void reps toward the generic-apply arity — `(P:P:V:_)` selects
  `stg_ap_pv` with RepArity 2 (:162) and `(V:_)` selects `stg_ap_v`
  with RepArity 1 (:164).
- `utils/genapply/Main.hs:692-694,982,994`: the generated apply loads
  `StgFunInfoExtra_arity` / `StgPAP_arity` and compares it against that
  void-counting argument count (`arity == n_args`).
- `rts/include/stg/MiscClosures.h:331`: `RTS_RET(stg_ap_v)` — the void
  apply is a real entry point, not an erasure.

**JVM counter-shape that disagrees** (master @ `a97dfe89`):

- `jvm/rts/src/ghcjvm/rts/Pap.java:109-115`: `ofFunction` sets
  `arity = fun.wordArgs + fun.refArgs` — lanes only. The javadoc at
  `:105-108` states the lanes-only scale explicitly.
- `jvm/rts/src/ghcjvm/rts/Info.java:21-23`: `Info` carries `wordArgs`
  / `refArgs` only; there is no void-formal count.
- `jvm/compiler/src/ghcjvm/compiler/Codegen.java:914-915`: local
  function values set `arityLeft` to the `laneCounts` sum.
- `jvm/compiler/src/ghcjvm/compiler/Codegen.java:1253-1257`:
  `undersatPap` skips zero-width formals while filling, with a comment
  asserting the lane-only scale.
- Consequence (the VA-1 mechanism): filling the last lane of a
  2-formal `\x s -> ...` reaches `arityLeft == 0`, so `applyWord`
  returns `Saturated` (`Pap.java:127-139`) and the function runs
  before the void step is reached.

**Localization.** Known-call arity already counts voids:
`Admission.java:129` sets `Top` arity to `c.args().size()` (all
formals). Only the *runtime* PAP count omits them. The code WP must
move the runtime count (`Info` + `Pap.arityLeft` + the
`applyWord`/`applyRef` countdown + the `undersatPap` fill loop) onto
the all-formals scale; no `Admission` arity change is implied.

## VD-1b: RTS void-step sites (every lanes-only-count dependant)

The count change alone is not a working slice: master depends on the
lanes-only scale **as its implicit void step** everywhere the RTS runs
an IO action or handler. Each site below must move to one explicit
`Apply.applyVoid` (the `stg_ap_v` analogue, with the thunk path) in
the same slice as the VD-1 count change, or the slice turns green
tests into faults or silent wrong code:

- `Codegen.catchHandlerTrampoline` (`Codegen.java:2206-2228`): the
  raise path calls `Apply.applyRef(handler, exception)` and nothing
  else. Today the lane saturates `\e s -> ...` and runs it. GHC
  applies the handler with `stg_ap_pv` (`rts/Exception.cmm:639`;
  async: `rts/RaiseAsync.c:973` pushes `stg_ap_pv_info`). Under VD-1
  the lane-only call returns a PAP that waits for a void — **the
  handler would silently never run** on every caught exception. The
  trampoline must follow the lane apply with `Apply.applyVoid`.
- `Codegen.enterNullary` (`Codegen.java:2109-2166`), serving `catch#`
  io (`:1761`), `mask*`/`unmask` (`:1795`) and the `:1902`/`:1938`
  STM callers: accepts a PAP only when `arityLeft == 0`, then calls
  `Pap.enterSaturated`, else faults `catch# io PAP is not saturated`
  (`:2148`).
- `Stm.enterNullaryAction` (`Stm.java:65-78`), used by
  `AtomicallyFrame:105`, `AtomicallyResume:46` and
  `CatchRetryFrame:85`: same `enterSaturated` rule.
- Value constructors that feed those consumers: local all-void
  function values get `arityLeft = 0` (`Codegen.java:914-915`), and
  top-level all-void functions used as values get `Pap.ofFunction`
  = 0 (`Pap.java:109-115`; `Apply.asPap` `:66-73`). Under VD-1 both
  become 1, so every `arityLeft == 0` consumer above faults unless
  rewritten to take the void step.

In GHC every one of these primops applies void explicitly:
`stg_catchzh` (`rts/Exception.cmm:416`), the mask family
(`:188,:218,:270,:297`), `stg_atomicallyzh`
(`rts/PrimOps.cmm:1370`), `stg_atomically_frame` (`:1262`),
`stg_catchRetryzh` (`:1424`) and `stg_keepAlivezh` (`:2672`), all
via `stg_ap_v_fast` (or the pushed `stg_ap_v_info` at `:270`).

**Invariant: no PAP or function value has `arityLeft == 0`.** This is
GHC's `ASSERT(arity > 0)` (`utils/genapply/Main.hs:965,983,995`).
`Pap.enterSaturated` is retired or made a fault; nothing in the RTS
may construct or accept a zero-`arityLeft` value.

**Future sites** are obliged to call `Apply.applyVoid` as well:
`fork#`, `keepAlive#`, `catchSTM#`, and finalizers. The code WP names
each site it finds or records its absence on its base.

**Atomicity.** The count change and all sites above land in **one
commit/slice** (migration slice S1). Acceptance: existing-suite
parity for `catch#`/`mask`/STM/conformance features, a new probe
showing a `catch#` handler `\e s -> ...` runs exactly once with its
effect counted, the VN-8 thunk-action probes, and a regression test
asserting no PAP ever has `arityLeft == 0`.

## VD-1c: Representation and ABI (VN-7)

- **Info.** `Info` gains a formal-arity field: free variables
  excluded, voids included. Formal (not "word+ref plus voids")
  because local function value blocks put free variables into
  `wordArgs`/`refArgs` (`Codegen.java:945-948`), so the lane
  counts alone cannot reconstruct the arity. The void-formal
  predicate must be single and shared: master accepts two
  zero-width spellings (empty reps, or a single VOID — both
  accepted at `Codegen.java:267,2421` and `Admission.java:708`),
  while the erasure sites test only `reps().isEmpty()`
  (`:1181,:1255,:1283`) and `laneCountsOfReps` (`:3227-3239`)
  counts a `[VOID]` binder as a word lane. The code WP must
  confirm which spelling JSTG emits for formals and use one
  predicate for the void-arity count.
- **Pap.** `arityLeft` moves to the RepArity scale. `argReps`,
  `words` and `refs` stay lane-only — voids have no payload —
  matching GHC's PAP (`n_args` counts payload words; `arity` is
  the remainder). New entry point `Pap.applyVoid() → Pap |
  Saturated`: decrement, enter at 0.
- **Explicit stack.** A void actual after the first applied
  argument is a marker-only APPLY frame carrying no payload
  slots, **pushed before** the lane `Apply` (rightmost-first, as
  `pushApplyFrames` does), because `Apply.apply*` may ENTER or
  CONTINUE. The frame exists and is required by
  INV-STACK-002/003; it holds no unique state at a safe point
  because it carries no payload. Reserve `(0,1)` (review §VN-7;
  the code WP confirms the exact `Info.block` counts against
  `ApplyFrame.java:19-29` on its base).
- **Thunk path.** Identical to the lane path: push the void
  frame, then ENTER the thunk (`Apply.enterThenApply*`,
  `Apply.java:44-62`; GHC `genapply` THUNK/BLACKHOLE case,
  `utils/genapply/Main.hs:1005-1019`).
- **RTS ABI.** `Info`'s constructor/fields and the `Pap`
  semantics change, so `Abi.RTS_ABI` (`"ghc-jvm-rts-0.2-draft"`,
  `Abi.java:14`, checked by `Linker.java:126`) must be bumped.
  Every generated jar changes bytes, which invalidates the
  byte-identity samples used by earlier reviews; the code WP
  must re-baseline them explicitly (S1) and not report them as
  regressions.
- **JSTG.** No change and no `jstg_abi` bump. JSTG already keeps
  void binders and arguments (ADR 0010 §3 "arguments as GHC keeps
  them"; `Unarise.hs` keeps `voidArgId`).

## VD-2: Per-shape payload-less void convention

Shared rule for every shape: a void step delivers one void actual to the
*function value it is applied to* — it decrements `arityLeft`, and enters
the function exactly once if the count reaches zero. The step never
re-enters the function's *result*. (Violating the second sentence is the
iu/ifk silent wrong code: the void frame saw the result `inner` and ran
it.) Payload in every shape: none — no register, fiber word, or frame
slot is consumed by a void actual.

**Known function, saturated including voids** (`f x void#`, `f` known).
Erase void actuals at the call site and emit the ordinary direct known
call with lane arguments only; the callee is entered once. Saturation is
measured on the all-formals scale, which `Admission` already uses
(`Admission.java:129`; `oversatCall` splits formal/surplus at
`top.arity()`, `Codegen.java:1279-1280`). Return-point convention: the
callee returns to the caller's continuation exactly as a void-free known
call does (tail transfer or return block). Example: `entry n = k n void#`
with `k = \x s -> x` returns `7` (native `ek` line = 7 at -O0/-O1; VD-4).

**Unknown function** (`u2 f x = f x void#`, `f` unknown). Apply the lane
arguments through `Apply`, one per value, as `genericApply` does today
(`Codegen.java:1419-1434`); the trailing void becomes one "apply now"
step on the resulting function value (the `stg_ap_v` analogue). With VD-1
counting, that value is always the *unentered* function: `k` applied to
`x` is a PAP with one void outstanding, and the void step saturates and
enters it. Return-point convention: the void step returns directly to the
unknown call's own continuation. A void actual after the first applied
argument still materializes its marker-only APPLY frame on the explicit
stack (VD-1c) — the frame exists and is required by
INV-STACK-002/003; it is unobservable only in that it carries no
payload and holds no unique state at a safe point. Example: `uk n = u2
k n` returns `7` (native `uk` line = 7 at -O0/-O1; VD-4).

**PAP awaiting only voids.** A PAP whose `arityLeft` covers only
outstanding voids (e.g. `k n`, or `f k n` with `f` known) accepts the
void step by decrementing to zero and entering. This is also the shape
of an all-void action value: `act` (`\s -> 42`) has `arityLeft = 1`
under VD-1, not 0 — there is no saturated-including-voids PAP
(VD-1b invariant) — so `act void#` decrements to zero and enters,
running `act` once (this is the CF-1 control, already positive on
master: `CompilerAbiCheck.java:1884-1885` asserts `act void#` runs to
42). Return-point convention: the entered function's normal return
point; the value produced is handed to the caller untouched. Examples:
`ek n = let p = k n in p void#` returns `7` (native `ek` = 7); `entry =
act void#` returns `42` (master control).

**Over-saturated** (surplus args beyond arity, e.g. `o2 g x y = g x s y`
with `g` unknown of arity 3). Surplus arguments become APPLY frames
rightmost-first (`pushApplyFrames`, `Codegen.java:1352-1392`); a surplus
void among them is a marker-only frame with no payload slots (master's
comment at `Codegen.java:1355-1357` already names this shape
`stg_ap_v`), pushed before the lane `Apply`. When the frame is reached,
it delivers the void step to the function value on top and continues
with the next frame.
Return-point convention: each frame returns to the next frame, innermost
first; the final value returns to the caller's continuation. Example:
`o2 k2 7# 5#` with `k2 = \x s y -> x +# y` returns `12` (native `o2`
line = 12 at -O0/-O1; VD-4).

**Undersaturated: thunk re-entry vs named fault.** A call that leaves
only void formals unfilled (`pu n = k n`) builds a PAP with `arityLeft`
equal to the outstanding void count (VD-1) — a first-class function
value awaiting void. No fault, no early run. When a void step later meets
that PAP it saturates and enters it (see PAP above). Two further cases
for the void step's target: (a) a THUNK value is forced and the void is
re-delivered to the forced function (re-entry; mirrors GHC's THUNK case
in generic apply, `genapply/Main.hs:1005-1019`, which pushes the apply
info and enters the thunk). This covers the RTS void-step sites too:
`Codegen.enterNullary` (`:2129-2137`) and `Stm.enterNullaryAction`
(`Stm.java:66-68`) ENTER a thunk `io` today and return the evaluated
action to the pop-catch/mask/atomically frame *without running it*;
under VD-1b they must push the void frame and re-deliver the void
after evaluation, exactly as `stg_ap_v_fast` does on a THUNK (VD-4c
probes this failing-first); (b) a non-function value (fully saturated
data) is a named runtime fault, `apply of void# to a non-function value`
— fail-closed defense in depth, unreachable on correctly admitted
programs. Return-point convention: case (a) resumes the delayer's
continuation after forcing; case (b) faults the fiber with the named
reason. Example: `pu n = k n` is a PAP, and `(pu n) void#` returns `7`
(native `ek` = 7). Open questions OQ-1 (blackholed-thunk behavior) and
OQ-2 (fault-vs-verifier-proof) are recorded below.

| Shape | Convention | Return point / payload |
|---|---|---|
| known function, saturated | erase voids; direct call, enter once | caller's continuation / none |
| unknown function | lanes via `Apply`, then one void step | call's own continuation / none |
| PAP awaiting only voids (incl. all-void action values, `arityLeft` 1) | void step decrements to 0, enter | entered function's return point / none |
| over-saturated | surplus void = marker-only APPLY frame | next frame, innermost first / none |
| undersaturated, only voids left | build PAP with void `arityLeft` | value (no call) / none |
| void step meets THUNK | force, re-deliver void once per forcing | delayer's continuation / none |
| void step meets data | named fault `apply of void# to a non-function value` | fiber fault / none |

## VD-3: Refusal-test flip table

Counts below are FACT-by-citation from the DNI review's 202-doc run on
master `78c0a900` (`VOID-ARG-APPLY-56e2c3e3-REVIEW.md`, VA-1 "Real
exposure" + scope item 3; CF8-3 for the 86): 159 void-arity refusals =
86 all-void (`unknown apply passes only zero-width arguments`,
`Codegen.java:1411`) + 73 mixed (`zero-width argument in an
unknown/surplus application ... (void arity, ADR pending)`,
`Codegen.java:1360` surplus-void / `:1417` mixed-unknown). Of the 73,
41 bindings contain an unknown call with lane arguments before a
trailing void (the VA-1 shape; e.g.
`GHC.Internal.AllocationLimitHandler.runAllocationLimitHandler1`,
`ipv1 runAllocationLimitHandler1_sat void#` with `ipv1 :: ThreadId ->
IO ()` read from an `IORef`). A further 46 contain a known
lane-before-void call (INFERENCE upper bound, unfiltered for
oversaturation, same source). This worktree's base (`a97dfe89`)
postdates that master; the code WP must recount per site (OQ-3) and
claim no tighter split than its own census.

Flip rule (negatives standing rule): a committed refusal assertion
flips to a positive value assertion only for the shape the code WP
proves correct, in the same commit that commits the replacement
negative. Flipping `CompilerAbiCheck.java:1849-1904` (`FC-1`, `CF-1`
probe, `FC-2`) or `:1954-1969` (`FC-5`, `FC-6`) needs the explicit
governor decision VA-3 names (INV-TEST-003); it must not be a silent
edit. `FC-1: void surplus interns nothing` (`:1859-1860`) never flips.

| Shape (VD-2) | Refusals flipping | New negative gained |
|---|---|---|
| unknown function (lane then trailing void) | the 41 VA-1-shape bindings of the 73; `FAct.u` link refusal (`CompilerAbiCheck.java:1886-1892`) | void step applied to evaluated data faults `apply of void# to a non-function value` (committed fault test); `iu`/`ifk` return the action unrun — effect counter 0 before, 7 + count 1 after one run (VD-4) |
| over-saturated (void in surplus) | the known-oversat-with-void-surplus subset of the 73 (inside the 32 outside the 41; exact count OQ-3); `FC-1` g/entry (`:1849-1863`), `FC-2` h (`:1902-1904`), `FC-5`/`FC-6` where oversat | surplus-void frame onto evaluated data faults with the same named reason; per-binding reason check (CF8-2 fix) stays — a flip that moves a refusal to another binding without the value proof fails |
| known function, saturated incl. voids | none — already admitted by formal-based erasure (`Codegen.java:1120-1126`, CF8-4) | none (control row; the `ek`/`o2` positives in VD-4 guard it) |
| undersaturated, only voids left | 0 of the 73 — admitted today; this is the CF8-1 runtime hole (VD-5), not a refusal. The 3-census bindings (`Conc.Sync.lvl14` hFlush 1/2, `Base.$fAlternativeIO_$cmany` mplusIO 2/3, `Weak.Finalize.printToHandleFinalizerExceptionHandler1` hPutStrLn 2/3; DNI review VA-2) become reachable positives in combined compiles | lane actual applied to a void-pending PAP faults named (shape mismatch); `pu` returns a PAP and `(pu n) void#` = 7 (VD-4) |
| PAP awaiting only voids, all-void unknown apply | the 86 all-void refusals (separate count, CF8-3), when `Apply.applyVoid` on a 1-void PAP lands; `CF-1` control (`act void#` = 42, `:1880-1885`) already positive and stays | all-void apply to evaluated data faults with the same named reason |
| void step meets THUNK / data | no direct refusal count | the named fault *is* the negative, shared by every row above; OQ-1/OQ-2 settle its exact scope |

## VD-4: Reviewer probes as acceptance hooks

Native quotes below are VERIFIED-BY-EXECUTION against the pinned 9.14
oracle (INV-COMP-003 profile: source `stable-ghc-9.14`, oracle
`artifacts/native-ghc/manifest.json` →
`/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc`,
`--version` = "The Glorious Glasgow Haskell Compilation System,
version 9.14 (Stable Haskell Edition)"). The earlier 9.8.4 bootstrap
quotes are superseded; every value below was re-measured, and every
value agrees with the old quote. Probe sources are committed with
this note under `notes/evidence/void-arg/` (`VoidProbe914.hs`,
`FActNative.hs`, plus the VN-6/VN-8 files named below) — no
throwaway `/tmp` source.

Commands (worktree `.build` only, `nix develop --offline`, each
session under `timeout 550`, network disabled):

```
ghc --make -O0 -threaded -outputdir out0 -o prog0 Main.hs   # rc=0
ghc --make -O1 -threaded -outputdir out1 -o prog1 Main.hs   # rc=0
./prog0 7   # rc=0
./prog1 7   # rc=0
```

Output identical at both levels (`uk=7 fk=7 ek=7 pu=7 iu=0,7,1
gu=0,7,1 entry=42 mv=0,7,1 lv=7,1 tv=7,1 iv=12,1`; `FActNative`
prints `42`). Shapes: `k = \x s -> x`, `u2 f x s = f x s`,
`kE` (effectful `k`), `k3 _ _ = inner`, `u3 f x s = f x s`,
`fident = \x -> x` (= `FCallee.f`), `mkAct (I# n) _ = n +# 35#`,
`k2v` (multi-void `\x s t -> bump; x`), `kl` (leading void),
`kt` (unboxed tuple of voids formal), `kv`/`uv` (interleaved
void). The `entry=42` line independently confirms the review's
`VoidRevDirect` native 42/42 (VA-1). The code WP must commit
failing-first JVM versions of every row; the JVM must match the
quoted value AND the quoted effect timing.

| Probe | Native -O0 | Native -O1 | Pins shape (VD-2) | Code WP must match |
|---|---|---|---|---|
| `uk` (`u2 k n`) | 7 | 7 | unknown function, lane then trailing void | 7 (master refuses; DNI tip faulted) |
| `fk` (`fident k n realWorld#`, same-shape `NOINLINE` stand-in) | 7 | 7 | unknown function; cross-module-ness is JVM-linking-only with no native analogue | 7 through a cross-module unknown callee |
| `ek` (`let p = k n in p realWorld#`) | 7 | 7 | PAP awaiting only voids: void step decrements to 0, enter | 7 |
| `iu` (`u3 k3 n`, result is the all-void action `inner`) | `iu=0,7,1` (counter 0 before, value 7 + count 1 after one run) | same | unknown function + result non-reentry: the void step returns the result untouched, never re-enters it. Natively `k3` is arity 3 here (state hack) — see VD-4b for the arity-2 pin | return the action unrun (counter 0); one run gives 7, count 1 (DNI tip returned 7 directly — silent wrong code) |
| `ifk` (same via cross-module callee) | `iu=0,7,1` shape | same | same as `iu` + cross-module callee (OQ-4) | same as `iu` through a cross-module unknown callee |
| `pu` (`k n`, applied via `fident pu realWorld#`) | 7; `pu n` is a function value (static type `State# RealWorld -> Int#`) | same | undersaturated leaving only voids → PAP; PAP awaiting only voids | `pu n` links as a PAP (assert dynamically — natively this is static), and applying void gives 7 (master: CCE) |
| `gu` (`fident kE n`, void-pending PAP) | `gu=0,7,1` (counter 0 before void, 7, count 1 after) | same | over-saturated through unknown yielding a void-pending PAP | must not run `k` at application time (counter 0); void step gives 7, count 1 (master: silent 7 with empty result) |
| `u mkAct` (`entry n = u2 mkAct n realWorld#`) | 42 | 42 | unknown function end-to-end (boxed `Int`, `realWorld#`) | 42 at -O0 and -O1 native parity (DNI tip faulted) |
| `FAct.entry` (`entry n = fident act realWorld#`, `FActNative.hs`) | 42 | 42 | all-void unknown apply, the CF-1 `FAct.entry` shape | 42 |
| `mv` (`fident k2v n realWorld#`, one void of two outstanding) | `mv=0,7,1` (builds a PAP, no effect; then 7, count 1) | same | multi-void partial: one void step decrements once, does not enter | `0,7,1` |
| `lv` (leading void, then a lane) | `lv=7,1` | same | void-first formal order | `7,1` |
| `tv` (unboxed tuple of voids formal = one void) | `tv=7,1` | same | void-only tuple formal counts 1 (VD-1) | `7,1` |
| `iv` (void interleaved between lanes, unknown caller) | `iv=12,1` | same | void between lanes | `12,1` |

## VD-4b: Emitted-arity record and the arity-2 `k3` pin (VN-6)

At default flags the `iu` probe does not pin the shape it claims:
with the state hack, GHC 9.14 eta-expands `k3 _ _ = inner` to
**arity 3** at both -O0 and -O1, so natively `u3 k3 n realWorld#`
builds a PAP waiting for a void rather than returning `inner` as a
result. The `iu=0,7,1` value is correct in every configuration, but
the shape "function of arity 2 whose *result* is an action" is
reachable from source only with non-default flags or in
hand-authored JSTG. Emitted arities below are VERIFIED-BY-EXECUTION
(`-ddump-cmm -ddump-to-file`, same oracle/commands as VD-4):

| Function (type) | Info `arity` (-O0 = -O1) | `fun_type` |
|---|---|---|
| `k :: Int -> State# -> Int#` | 2 | ARG_P (5) |
| `k2v :: Int -> State# -> State# -> …` | 3 | ARG_P |
| `kt :: Int -> (# State#, State# #) -> …` | **2** (tuple of voids = 1) | ARG_P |
| `kv :: Int -> State# -> Int -> …` | 3 | ARG_PP (15) |
| `kl :: State# -> Int -> …` | 2 | ARG_P |
| `inner :: State# -> …` | 1 | ARG_NONE (3) |
| `k3` (`_ _ = inner`, default flags) | 3 | ARG_P |

Arity is identical at -O0 and -O1 for every probe function. GHC
keeps two separate facts: the arity counts voids, the argument
pattern omits them.

The `pick` variant (`k3 x _ = pick x`, `pick` NOINLINE;
`notes/evidence/void-arg/VoidProbe914-pick.hs`) forces the
arity-2 shape at -O0 only:

| Flags | -O0 `k3` arity | -O1 `k3` arity |
|---|---|---|
| default | 3 | 3 |
| `-fno-state-hack -fno-do-lambda-eta-expansion` | **2** | 3 |

Values are unchanged in every case (`iu=0,7,1` in all three
builds; all other rows identical too).

Required of the code WP, for `iu` and `ifk`:

- (a) a JSTG-level probe whose `k3` has exactly 2 formals:
  `notes/evidence/void-arg/VQ.jstg.json` (`k3`: formals `x`
  (reps `int`), `s` (reps `[]`); `inner`: 1 void formal; `u3`:
  3 formals; `entry n = u3 k3 n void#`; profile
  `stable-ghc-9.14`, `jstg-2.0-draft`). The JVM must return the
  action unrun on this fixture.
- (b) the native differential at -O0 with `-fno-state-hack
  -fno-do-lambda-eta-expansion` (arity 2, `iu=0,7,1`).
- (c) for every probe, a record of the arity GHC actually
  emitted (this section is that record for the current probes).

Otherwise a lowering that re-enters results could pass every
native row.

## VD-4c: Thunk-action probes (VN-8)

`notes/evidence/void-arg/ThunkVoid914.hs`: a lazily selected action
(`getAct b = if b then a1 else a2`, NOINLINE; `a1 → 101`, `a2 →
202`, each bumping an effect counter once) reached through an
unknown void application or through `catch#`. Same oracle/commands
as VD-4; run with `7` (selects `a2`) and `200` (selects `a1`).
VERIFIED-BY-EXECUTION, identical at -O0 and -O1, all rc=0:

| Probe | Arg 7 | Arg 200 | Shape |
|---|---|---|---|
| `th` (`runThunk (getAct b)`) | `th=202,1` | `th=101,1` | unknown void application of a lazily selected action |
| `thb` (cell-parked action via `mkCell`/`useCell`) | `thb=202,1` | `thb=101,1` | same value through an `IORef`-parked action |
| `cth` (`catch (IO (if b then a1 else a2)) …`) | `cth=202,1` | `cth=101,1` | lazily selected action under `catch#` |

The `cth` line is the genuine-THUNK evidence: `-O0
-ddump-stg-final` shows the `catch#` action as `{b} \u [] case b of
{...}` (an updatable thunk), so `stg_catchzh` takes its `stg_ap_v`
THUNK case — the exact native mirror of the JVM `enterNullary`
path. (The `th`/`thb` shapes eta-expand to `\r [void]` FUNs at
-O0; they pin the same end-to-end value, not the mechanism.)

Required of the code WP (S1, failing-first): JVM versions of all
three rows through `Codegen.enterNullary` and
`Stm.enterNullaryAction` — the evaluated action must be *run*,
not returned unrun. Master behavior is the unrun return (VD-2
case (a)).

## VD-5: CF8-1 (`pu` CCE, `gu` 7)

CF8-1 (`CODEGEN-FAILCLOSED-8488dae3-REVIEW.md`, pre-existing HIGH) is
the runtime mirror of CF-1 with the same root cause as VA-1: the
runtime PAP arity omits void formals (`Pap.ofFunction` lanes-only,
`Pap.java:109-115`; `applyWord`/`applyRef` saturate on the last lane,
`:127-139`). Filling the last lane of `k = \x s -> x` runs `k` at
once — the RTS applies a void nobody passed.

**Fit in VD-2.** `pu n = k n` (known undersaturated, only a void
formal left) is the "undersaturated, only voids left" row: it must
build a PAP with void `arityLeft`, and the later void step (the
"PAP awaiting only voids" row) saturates and enters it. `gu n =
FCallee.f k n` with `FCallee.f = \x -> x` (fixture
`failclosed/FCallee.jstg.json`) is the over-saturated row through an
unknown: `(f k)` is `k`, `k n` is a void-pending PAP, and the surplus
lane `n` must not run `k`. Master behavior (FACT, both reviews):
`pu` throws `ClassCastException` (`Pap$Saturated` vs `Pap`),
`gu` silently returns 7 with an empty result.

**Fit in VD-3.** CF8-1 contributes 0 of the 73: both bindings are
admitted today, so there is no refusal to flip — the flip is from
runtime misbehavior to PAP semantics when the undersaturated +
PAP-awaiting-voids shapes land. The 3-census undersat bindings (VD-3
table) are its corpus reach.

**Required of the code WP.** (a) Fix CF8-1 with the VD-1 counting
change, not separately: filling the last lane must yield a
void-pending PAP, which fixes VA-1 and CF8-1 together (DNI review
VA-1 "Fix"). The interim fail-closed refusal the CF8-1 review offers
(refuse `undersatPap` when only voids remain; fault in `Pap.apply*`
when the `Info` marks trailing voids) is a governor-scoped fallback
only, not completion. (b) Commit failing-first `pu`/`gu` probes with
the VD-4 native values (`pu` links as PAP, `(pu n) void#` = 7;
`gu` counter 0/1). (c) Cover multi-void partial application (VA-4)
in the same change: one void step against 2+ outstanding void
formals decrements once and does not enter — same root cause, same
ADR (OQ-5).

## ADR impact

No accepted ADR changes. The lanes-only runtime count lives in code
and comments (`Pap.java:105-115`, `Codegen.java:1253-1257`), not in an
ADR: the only `arity` statements under `docs/adr/` concern
linker/interface kind-arity-reps checks (ADR 0010, 0012, 0016), which
this note leaves untouched. No OD-A erratum text is drafted. The note
recommends the operator commission a new void-arity ADR (not an
erratum) settling VD-1 counting + VA-4 multi-void + the OQ-1/OQ-2
scope below before the code WP lands, as the DNI review VA-4 already
requires.

## Open questions for adversarial review

- OQ-1 (blackholed-thunk behavior): when a void step meets a THUNK
  already under evaluation by the same capability, does it block (GHC
  blackhole semantics) or fault named? VD-2 case (a) covers
  unevaluated thunks only. The code WP must pin one behavior with a
  deterministic scheduler test.
- OQ-2 (fault-vs-verifier-proof): is the void-to-data named fault
  specified reachable behavior (committed negative test, kept
  forever) or defense-in-depth unreachable (admission guarantees it,
  test documents the guarantee)? Either way the fault stays in the
  code; the review decides what the test proves.
- OQ-3 (73-split recount): the 41/32 split and the 86 count were
  measured on master `78c0a900`; this note's base is `a97dfe89` and
  the per-site (`Codegen.java:1360` vs `:1417`) decomposition of the
  32 is unmeasured. The code WP must recount on its own base and tabulate
  per-site flips; this note claims no tighter split.
- OQ-4 (`fk`/`ifk` cross-module acceptance): cross-module unknown
  application has no native analogue (VD-4). Is a same-module JVM
  probe plus a cross-module link-shape test sufficient, or must the
  code WP commit the full cross-module `VCallee` fixtures? Review decides.
- OQ-5 (multi-void ADR scope): VA-4 agrees multi-void partial
  application needs the same ADR as VA-1/VA-2. Does the code WP land
  the decrement-once-no-early-enter rule (VD-5c) in the same WP, or
  refuse multi-void shapes until the ADR lands? Either is consistent
  with this note; the review picks one.
