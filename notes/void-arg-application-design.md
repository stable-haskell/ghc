<!-- SPDX-License-Identifier: Apache-2.0 -->
# Void-argument application design note (post-DNI)

Status: DRAFT skeleton. Authority: verdict `VOID-ARG-APPLY-56e2c3e3.md`
(DO-NOT-INTEGRATE) over review `VOID-ARG-APPLY-56e2c3e3-REVIEW.md`.
Revision authority: verdict `VOID-ARG-DESIGN-NOTE-0926e4f1.md`
(ACCEPT-WITH-REVISIONS) over review
`VOID-ARG-DESIGN-NOTE-0926e4f1-REVIEW.md` (VN-3..VN-11) + operator
`OPERATOR-DECISION-VOID-ARITY-2026-09-29.md`. Prose + tables +
committed probe fixtures; no product code, no pins.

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
  trampoline must push the void frame before the lane apply (the
  pending void lives only in that frame, because the lane
  `Apply.applyRef` may ENTER or CONTINUE); the void step runs
  when the lane value returns.
- `Codegen.enterNullary` (`Codegen.java:2109-2166`), serving `catch#`
  io (`:1761`), `mask*`/`unmask` (`:1795`) and the `:1902`/`:1938`
  STM callers: accepts a PAP only when `arityLeft == 0`, then calls
  `Pap.enterSaturated`, else faults `catch# io PAP is not saturated`
  (`:2148`). Its bare-`Info` branch (`:2160-2165`) enters any
  FUNCTION `Info` directly today; under VD-1 it goes through
  `Apply.applyVoid`, which takes the void step on formal arity 1
  and enters-then-applies-void on formal arity 0 (the `\r []`
  action, like THUNK — ADR 0018 §3).
- `Stm.enterNullaryAction` (`Stm.java:65-78`), used by
  `AtomicallyFrame:105`, `AtomicallyResume:46` and
  `CatchRetryFrame:85`: same `enterSaturated` rule, and the same
  bare-`Info` branch obligation (`Stm.java:73-75` — through
  `Apply.applyVoid`, same formal-1/formal-0 rule).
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
may construct or accept a zero-`arityLeft` value. The invariant is
structural: the `Pap` constructor faults unless `arityLeft >= 1`
(`Pap.java:83` accepts `>= 0` today). Formal arity 0 on a FUNCTION
`Info` means "entered, never a value" (`<ap_stack>`,
`\r []` tops); `Pap.ofFunction`/`asPap` fault on it, while
`applyVoid` enters it and then applies the void (like THUNK —
ADR 0018 §3). `<catch-handler>` is formal arity 1, not 0: it
takes the exception in `r[0]` (`Codegen.java:2207-2209`,
`refArgs = 1`). The Linker cross-checks `Info` formal
arity against the manifest export `arity` (entry `:211`, imports
`:292-299`), guarding the cross-module path (ADR 0018 §1).

**Future sites** are obliged to call `Apply.applyVoid` as well:
`fork#`, `keepAlive#`, `catchSTM#`, and finalizers. The code WP names
each site it finds or records its absence on its base.

**Atomicity.** The count change and all sites above land in **one
commit/slice** (migration slice S1). S1 keeps every master refusal
(no flip), so its acceptance probes must be reachable without
flipping one: existing-suite parity for
`catch#`/`mask`/STM/conformance features; a new probe showing a
`catch#` handler `\e s -> ...` runs exactly once with its effect
counted; the `cth` thunk-action probe (VD-4c — the only VN-8 row
that reaches the void step through `enterNullary` in S1); RTS unit
tests on hand-built values for `Apply.applyVoid` / `Pap.applyVoid`
(single- and multi-void decrement, thunk re-entry, the named
fault); and a regression test asserting no PAP ever has
`arityLeft == 0`. The end-to-end native differentials for
`pu`/`gu`/`mv`/`th`/`thb` move to the slice that flips their
refusal (S2 for `th`/`thb`, S4 for `pu`/`gu`/`mv` — see the
migration plan).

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
- **Explicit stack.** Every void actual not consumed by an
  immediate `Apply.applyVoid` call — including every surplus
  void — is a marker-only APPLY frame carrying no payload
  slots, **pushed before** the lane `Apply` (rightmost-first, as
  `pushApplyFrames` does), because `Apply.apply*` may ENTER or
  CONTINUE. The frame `Info` is `Info.block(code, 0,
  RETURN_POINT, "<apply/v>", wordArgs 0, refArgs 1, wordSlots 0,
  refSlots 0)` — `refArgs 1` for the returned function value
  in `r[0]` — pushed after `reserve(0, 1)`; it must not copy
  `REF_FRAME` (`ApplyFrame.java:22`, `refSlots 1`), or every
  slot-counted unwind (`Code.unwind`, `Fiber.snapAndPop`,
  `ApStack` replay) pops one slot too many. INV-STACK-003 holds
  because the frame *is* the pending void state and lives on the
  explicit stack — no Java local or flag records it. (Prior
  READY open question 1, settled; ADR 0018 §1 states the tuple
  as ABI, with the async clause and the S1 `throwTo` test.)
- **Thunk path.** Identical to the lane path: push the void
  frame, then ENTER the thunk (`Apply.enterThenApply*`,
  `Apply.java:44-62`; GHC `genapply` THUNK/BLACKHOLE case,
  `utils/genapply/Main.hs:1005-1019`).
- **RTS ABI.** `Info`'s constructor/fields and the `Pap`
  semantics change, so `Abi.RTS_ABI` (`"ghc-jvm-rts-0.2-draft"`
  — `"ghc-jvm-rts-0.3-draft"`, `Abi.java:14`, checked by
  `Linker.java:127`) must be bumped atomically with the
  profile's `rts_abi` (`profiles/initial-profile.json`) in one
  S1 commit — the exact hunks are drafted in ADR 0018 §1, and
  `test_the_profile_equals_the_runtime_constants` fails if only
  one side moves. The bump serializes with the live
  TAGTOENUM-CODE WP (`jstg_abi`, same two files; assumed order:
  tagToEnum first, void S1 rebases — ADR 0018 §1).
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
unknown call's own continuation. Any void actual not consumed by
an immediate `Apply.applyVoid` call still materializes its
marker-only APPLY frame on the
explicit stack (VD-1c) — the frame exists and is required by
INV-STACK-002/003; it carries no payload, and it *is* the
pending void state, so INV-STACK-003 holds because that state
lives on the explicit stack. Example: `uk n = u2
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

Units (VN-11): the flip table counts *bindings* (159 = 86 + 73; 41;
46 upper bound), while the HELLO motivation counts *call sites* (59
known + 237 unknown, verdict 6eb55b03). These are different units.
The code WP recount (OQ-3) tabulates both, per refusal site
(`:1360`, `:1411`, `:1417`), on its own base.

| Shape (VD-2) | Refusals flipping | New negative gained | Proved in |
|---|---|---|---|
| unknown function (lane then trailing void) | the 41 VA-1-shape bindings of the 73; `FAct.u` link refusal (`CompilerAbiCheck.java:1886-1892`) | void step applied to evaluated data faults `apply of void# to a non-function value` (committed fault test); `iu`/`ifk` return the action unrun — effect counter 0 before, 7 + count 1 after one run (VD-4) | S3 end-to-end (the `:1417` flip); the named-fault unit test lands in S1 |
| over-saturated (void in surplus) | the known-oversat-with-void-surplus subset of the 73 (inside the 32 outside the 41; exact count OQ-3); `FC-1` g/entry (`:1849-1863`), `FC-2` h (`:1902-1904`), `FC-5`/`FC-6` where oversat | surplus-void frame onto evaluated data faults with the same named reason; per-binding reason check (CF8-2 fix) stays — a flip that moves a refusal to another binding without the value proof fails | S4 end-to-end (the `:1360` flip, incl. `pu`/`gu`/`mv`); FC flips under D2 |
| known function, saturated incl. voids | none — already admitted by formal-based erasure (`Codegen.java:1181`, CF8-4) | none (control row; the `ek`/`o2` positives in VD-4 guard it) | S1 as the admitted control (`ek` needs no void step) |
| undersaturated, only voids left | 0 of the 73 — admitted today; this is the CF8-1 runtime hole (VD-5), not a refusal. The 3-census bindings (`Conc.Sync.lvl14` hFlush 1/2, `Base.$fAlternativeIO_$cmany` mplusIO 2/3, `Weak.Finalize.printToHandleFinalizerExceptionHandler1` hPutStrLn 2/3; DNI review VA-2) become reachable positives in combined compiles | `pu` returns a PAP and `(pu n) void#` = 7 (VD-4). No shape-mismatch negative: GHC has no per-formal void bitmap (its arity counts voids, `fun_type` omits them — VD-4b), so a "lane actual onto void-pending PAP faults" test has no native basis and is dropped (VN-10) | S1 builds the void-pending PAP (count change); end-to-end value proof in S4 |
| PAP awaiting only voids, all-void unknown apply | the 86 all-void refusals (separate count, CF8-3), when `Apply.applyVoid` on a 1-void PAP lands; `CF-1` control (`act void#` = 42, `:1880-1885`) already positive and stays | all-void apply to evaluated data faults with the same named reason | S2 (the `:1411` flip; `th`/`thb` move here); `CF-1` stays positive |
| void step meets THUNK / data | no direct refusal count | the named fault *is* the negative, shared by every row above; OQ-1/OQ-2 settle its exact scope | S1 (RTS unit tests on hand-built values; no refusal to flip) |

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
| `ek` (`let p = k n in p realWorld#`) | 7 | 7 | value control — natively the known saturated call (VD-4b); the PAP-awaiting-void shape is pinned by `VEk.jstg.json` | 7 natively (S1 control) and on `VEk.jstg.json` (S4 pin) |
| `iu` (`u3 k3 n`, result is the all-void action `inner`) | `iu=0,7,1` (counter 0 before, value 7 + count 1 after one run) | same | unknown function + result non-reentry: the void step returns the result untouched, never re-enters it. Natively `k3` is arity 3 here (state hack) — see VD-4b for the arity-2 pin | return the action unrun (counter 0); one run gives 7, count 1 (DNI tip returned 7 directly — silent wrong code) |
| `ifk` (same via cross-module callee) | `iu=0,7,1` shape | same | same as `iu` + cross-module callee (OQ-4) | same as `iu` through a cross-module unknown callee |
| `pu` (`k n`, applied via `fident pu realWorld#`) | 7; `pu n` is a function value (static type `State# RealWorld -> Int#`) | same | value control — natively an eta-expanded local FUN (VD-4b); the undersaturated→PAP shape is pinned by `VPu.jstg.json`; also exercises the all-void local fun value constructor (`Codegen.java:914-915`, `arityLeft` 0→1) | 7 natively; S1 proves the FUN-value constructor, S4 proves end-to-end on `VPu.jstg.json` (`(pu n)` links as a PAP — assert dynamically — completion gives 7; master: CCE) |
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

Native call shapes (R-5) are recorded alongside the arities: the
shape a probe needs is not always the shape GHC emits.
VERIFIED-BY-EXECUTION (`-ddump-stg-final -ddump-to-file`, same
oracle/commands as VD-4; `-O0`, `-O1`, and `-O0
-fno-do-lambda-eta-expansion` for `pu`):

| Probe | Native shape | JSTG shape pin |
|---|---|---|
| `ek` | known saturated call `k n realWorld#` (-O0 verified; -O1 folds past recognition, value still 7) — no PAP awaits a void | `VEk.jstg.json`: `p n = k n` is an undersaturated known call returning a void-only PAP; `go q = q void#` delivers the void step |
| `pu` | eta-expanded local FUN `{n} \r [void] k n void#` (all three flag configs) — not an undersaturated PAP | `VPu.jstg.json`: the same shape as `VEk` (`pu n = k n` undersaturated, `go` completes it) — the two fixtures pin one shape with different provenance (native control vs constructor exercise) |

`ek`/`pu` stay as native value controls (VD-4). `pu` additionally
exercises the all-void local function value constructor
(`Codegen.java:914-915`): the `{n} \r [void]` value has
`arityLeft` 0 on master, 1 under VD-1 — S1 proves the
constructor, S4 the end-to-end. Both fixtures share one
ANF-compatible structure (a PAP-building binding plus a `go`
completion fragment; application arguments are atoms, so the S4
JVM test composes them in two harness steps — evaluate the
builder, feed the PAP to `go`) because a strict let-bound PAP is
not a backend-admittable shape (`let` binds thunks, fun-values,
known functions, and constructors only) and `case`+`DEFAULT` on
lifted is an unexercised path. The fixtures are committed in
canonical rendering (`jstg2.canonical.rendering`) and validate
as committed (`python3 -m jstg2`, exit 0); S4 admits them (same
caveat as `VQ.jstg.json`, prior READY OQ3) and canonicalizes any
regenerated fixture before `jstg2`/reader admission.

Required of the code WP, for `ek` and `pu`: (a) the JVM matches
the native value (7) AND the fixture shape assertion (`(pu n)` /
`(p n)` links as a PAP — asserted dynamically — and `go`
completion gives 7); (b) the native differential at -O0 and -O1;
(c) this shape record is extended to every further probe whose
claimed shape differs from the emitted shape.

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

Required of the code WP, split by slice (each failing-first on
its own parent). **S1:** a JVM `cth` through
`Codegen.enterNullary` and `Stm.enterNullaryAction` — the
evaluated action must be *run*, not returned unrun (master
behavior is the unrun return, VD-2 case (a)). `cth` is the only
one of the three rows that reaches the void step through
`enterNullary` (the genuine `stg_catchzh` THUNK case);
`th`/`thb` are unknown all-void applications and hit the `:1411`
refusal. **S2:** JVM `th`/`thb` with the `:1411` flip, same
values.

## VD-4d: Acceptance-hook index (VN-9)

- `mv`/`lv`/`tv`/`iv`: rows in VD-4 with 9.14 native values.
- `catch#`-handler probe (VD-1b): handler `\e s -> …` runs
  exactly once, effect counted. New JVM-side probe, S1.
- `uk` tail-position and non-tail variants: `genericApply`'s Tail
  and non-Tail branches differ (`Codegen.java:1419-1445`), so the
  code WP commits both JVM variants. Both share the `uk` native
  value 7 — the distinction is JVM-codegen-internal, with no
  native analogue (inference, not a second differential).
- `IO (IO a)`: covered by `iu`, subject to the VD-4b revision.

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

A new void-arity ADR is required, and the operator has approved it
(`OPERATOR-DECISION-VOID-ARITY-2026-09-29.md`): it refines ADR 0012
§1 and ADR 0013 §4 (the lanes-only runtime count is a deviation in
code/comments, not ADR text, so no erratum; exact additive texts in
ADR §8, and 0012/0013 stay byte-identical with frozen pins
unchanged), settles VD-1 counting
+ VA-4 multi-void + the OQ scope below, and authorizes the RTS_ABI
bump. Draft: `docs/adr/0018-void-arity-counting.md` (VR-2, this
branch; renumbered from 0017 by the VOID-ARG delta R-1 — the
accepted tagToEnum ADR owns 0017). No accepted ADR changes
besides the refinement; no JSTG change and no `jstg_abi` bump.

## Open questions — adopted answers (review §"Open questions — disposition")

None of OQ-1…OQ-5 is a true operator decision; GHC's semantics
settle each one. Adopted verbatim from the review:

| OQ | Adopted answer |
|---|---|
| OQ-1 blackholed thunk | Not a void-specific question. The void step uses the lane-apply thunk path unchanged: push the void frame, then ENTER. Blackhole behaviour (block, or `NonTermination` on self-loop) belongs to `Thunk.enter` under Goal 0006/ADR 0013. Test: the void step on a thunk under evaluation by another fiber blocks and then resumes, like the existing lane-apply case (deterministic scheduler). |
| OQ-2 fault vs proof | Defense in depth. GHC barfs, which is unreachable for well-typed STG. Reuse `Apply.asPap`'s existing `apply of non-function` path, or give it one void-specific name. Pin it with an RTS unit test on hand-built values. Label it "target-defined, unreachable from admitted GHC output". It is not a differential negative. |
| OQ-3 recount | A mandatory WP step, not a question. Count per site and in both units (VN-11). |
| OQ-4 cross-module `fk`/`ifk` | Commit both: the full cross-module JSTG fixtures (the DNI failure was observed there; reuse `VCallee`/`VAct`) and the same-shape native differential. Cross-module import resolves an `Info` from the defining module, so the arity field must travel in `Info` (VN-7). Test it. |
| OQ-5 multi-void | Same WP (S1). Under VD-1, "decrement once, do not enter" is the natural behaviour. A refusal would need *extra* code. Native `mv=0,7,1` is the acceptance value. |

True operator/governor decisions (review §"Open questions —
disposition", decided or scoped as noted):

- **(D1)** Commission and accept the void-arity ADR. Operator:
  approved (`OPERATOR-DECISION-VOID-ARITY-2026-09-29.md` §1);
  adversarial review of the ADR text counts as its event review
  (OD-A). Recommend: yes, before S1.
- **(D2)** Governor decision (INV-TEST-003/VA-3) letting S2–S4 flip
  the committed `FC-1`/`CF-1`/`FC-2`/`FC-5`/`FC-6` refusal
  assertions, each in the same commit as its value proof.
  Recommend: yes, scoped per slice.
- **(D3)** Accept the `RTS_ABI` bump and the all-jar byte change,
  with a new byte-identity baseline. Operator: approved
  (`OPERATOR-DECISION-VOID-ARITY-2026-09-29.md` §2). Recommend:
  yes, recorded in S1.

## Migration plan (review §"Migration plan", adopted verbatim)

Recommended slice order; each slice failing-first on its own parent.

1. **S1: count + RTS void steps (atomic).**
   - Scope: `Info` formal arity; `Pap` RepArity plus `applyVoid`;
     `Apply.applyVoid` with the thunk path; the marker-only void
     `ApplyFrame`; `undersatPap` and local fun value arity; every
     VN-3 site; `RTS_ABI` bump.
   - Refusals: all master refusals stay (no flip).
   - Tests (every one reachable with the refusals kept):
     - `ek` as the admitted control (known saturated call; needs
       no void step — R-5);
     - the void step delivered through the primop sites:
       `catch# (k n) h` (the `pu`/`ek` shapes), `catch# (k2v n) h`
       (the `mv` shape), and `cth` (VD-4c), plus
       `mask*`/`atomically#`/`catchRetry#` analogues;
     - the handler-runs-once probe (a `catch#` handler
       `\e s -> ...` runs exactly once, effect counted);
     - RTS unit tests on hand-built values for `Apply.applyVoid`
       / `Pap.applyVoid` (single- and multi-void decrement,
       thunk re-entry, the named fault on evaluated data);
     - full existing `catch#`/`mask`/STM/conformance parity;
     - a regression that no PAP has `arityLeft == 0`.
2. **S2: flip `:1411` (all-void unknown, 86).**
   - Probes: `entry = fident act realWorld#` (42); `th`/`thb`
     (VD-4c, moved from S1 — unknown all-void applies); plus FC
     flips under a governor decision.
   - Negative: void onto evaluated data gives a named fault (RTS
     unit test, shared with S1).
3. **S3: flip `:1417` (mixed unknown, the 41 VA-1 shape and the rest).**
   - Probes: `uk`, `fk`, `iu`, `ifk` (JSTG arity-2 `k3`, VN-6),
     `u mkAct` (42), `lv`, `iv`, `tv`; tail and non-tail variants.
4. **S4: flip `:1360` (surplus void, known and local oversat).**
   - Tests: `o2`, `FC-1`/`FC-2`/`FC-5`/`FC-6` (governor decision,
     INV-TEST-003), `pu`/`gu`/`mv` end-to-end (moved from S1:
     each completes its void through a surplus void — `fident`
     takes 1 formal, so the trailing `void#` is surplus).
   - `FC-1: void surplus interns nothing` never flips.

Each flip also needs:

- a per-binding reason check (CF8-2);
- a 202-doc combined recount with a per-site table;
- native differentials at -O0 and -O1 on the **9.14 oracle**;
- the new `voidapply` feature added to the `Makefile:129-135`
  lists (VA-5, governor-owned).
