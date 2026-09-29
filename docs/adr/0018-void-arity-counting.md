<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0018: Void-arity counting (runtime arity counts every post-unarise formal)

- **Status:** Accepted (OD-A batch with the speed-batch `review-*`
  tag: adversarial review off the delta READY as the event review
  (`VOID-ARG-DELTA-2c64ff97-REVIEW.md`, verdict
  `VOID-ARG-DELTA-2c64ff97.md`), findings VD-1..VD-5 folded;
  shared review-state test move; `make check-report` quoted
  green before the tag)
- **Date:** 2026-09-29
- **Goal:** Goal 0005 void-argument application (post-DNI)
- **Refines:** ADR 0012 §1 (the `Info` "arity" is the RepArity-scale
  formal arity, voids included — §1 already says `Info` carries "the
  arity"; the lanes-only runtime count is the deviation, not the ADR)
  and ADR 0013 §4 (APPLY frames: a void actual is a marker-only frame;
  PAP payload stays lane-only). Exact additive texts in §8.
- **Does not amend in place:** the accepted ADR 0012/0013 bodies stay
  byte-identical as audit trails (frozen pins unchanged — §8).
- **Implements operator decision:**
  `coord/verdicts/OPERATOR-DECISION-VOID-ARITY-2026-09-29.md` §1–§2
  (new void-arity ADR approved; RTS_ABI bump approved with
  every-jar-bytes-change; no JSTG change)
- **Research basis (evidence, not authority):**
  `notes/void-arg-application-design.md` VD-1/VD-1b/VD-1c/VD-2/VD-4–VD-4d
  (revised per verdict `VOID-ARG-DESIGN-NOTE-0926e4f1.md` over review
  `VOID-ARG-DESIGN-NOTE-0926e4f1-REVIEW.md` VN-3..VN-11);
  `notes/evidence/void-arg/` probes on the pinned 9.14 oracle
- **Numbering note:** this draft was first written as 0017 and
  renumbered to 0018 in the VOID-ARG delta (R-1): the accepted
  tagToEnum ADR owns 0017
  (`docs/adr/0017-tagtoenum-result-tycon.md`, verdict
  `TAGTOENUM-ADR-32dcdfb8.md` "ACCEPT → INTEGRATE"). ADR numbers
  are governor-owned; 0018 is the next free number after the accepted,
  not-yet-landed 0017.

## Context

Master's runtime PAP/function arity counts lane (payload) formals
only: `Pap.ofFunction` sets `arity = fun.wordArgs + fun.refArgs`
(`Pap.java:109-115`), local function values use the `laneCounts` sum
(`Codegen.java:914-915`), and `undersatPap` skips zero-width formals
(`:1253-1257`). GHC's info-table arity instead counts every
post-unarisation formal, each void formal as one (RepArity —
`compiler/GHC/Stg/Unarise.hs:360-366`, Note [Unarisation and arity];
one `voidArgId` per void binder, `:1063-1068`). The mismatch silently
runs functions before their void argument arrives (VA-1), breaks
undersaturated PAPs (CF8-1), and forces 159 void-arity refusals in
the 202-doc corpus. Master also leans on the lanes-only scale as its
*implicit* void step everywhere the RTS runs an action or handler
(VD-1b sites), so the count change and those sites must move together.

## Decision

### 1. The count rule and its mechanisms

**Arity is the GHC RepArity of the post-unarise JSTG formals.**
Each void formal counts 1; a void-only unboxed tuple formal counts
1 (one `voidArgId`); a void component inside a non-void lane tuple
counts 0. Only the "number of JSTG formals" wording is correct for
all three shapes. The void-formal predicate is single and shared
(see §2).

- `Info` carries the **formal arity** (free variables excluded,
  voids included) next to the lane counts. Formal, not derivable,
  because local function value blocks put free variables into
  `wordArgs`/`refArgs`.
- `Pap.arityLeft` moves to the RepArity scale. `argReps`, `words`
  and `refs` stay lane-only (voids have no payload). New entry
  point `Pap.applyVoid() → Pap | Saturated`: decrement by exactly
  one, enter at 0.
- Every void actual not consumed by an immediate `Apply.applyVoid`
  call — including every surplus void — is a **marker-only
  APPLY frame** (no payload slots), pushed before the lane `Apply`
  (rightmost-first). The frame's `Info` is ABI, not a WP choice:
  `Info.block(code, 0, RETURN_POINT, "<apply/v>", wordArgs 0,
  refArgs 1, wordSlots 0, refSlots 0)` — `refArgs 1` for the
  returned function value in `r[0]`, zero payload slots — pushed
  after `reserve(0, 1)`. The synchronous RAISE walk
  (`Code.unwind`), the asynchronous walk (`Fiber.snapAndPop`, used
  by `AsyncUnwind`), and `ApStack` replay all pop by the frame
  `Info`'s slot counts, so copying `REF_FRAME`
  (`ApplyFrame.java:22`, `refSlots 1`) would pop one slot too many
  and corrupt the stack.
- INV-STACK-003 holds because the frame *is* the pending void
  state and that state lives on the explicit stack: the pending
  void application is represented only by the frame — no Java
  local or flag records it. At the handler trampoline in
  particular, the frame is pushed before `Apply.applyRef`,
  because `applyRef` may ENTER or CONTINUE.
- Async exceptions meet the void frame exactly as GHC's
  `raiseAsync` meets a frozen `stg_ap_v` frame: above an update
  frame, the void frame is captured into the `ApStack` with an
  empty payload and replayed when the thunk is re-entered; above
  the catching `CatchFrame` with no intervening update frame, it
  is discarded. S1 proves it with
  a `throwTo`-while-void-frame-pending test on the deterministic
  scheduler: `throwTo` is delivered while a void frame sits on
  the stack inside a thunk evaluation, the thunk is then
  re-forced, and the action's effect runs exactly once.
- One void step, `Apply.applyVoid` (the `stg_ap_v` analogue, with
  the thunk path), is used at **every** site that runs an action or
  handler, in the same slice as the count change: the
  `catch#`-handler trampoline, `catch#` io, `mask*`/`unmask`, the
  STM callers (`atomically#`, `catchRetry#`), and future sites
  (`fork#`, `keepAlive#`, `catchSTM#`, finalizers).
- **Invariant: `1 ≤ arityLeft`, enforced structurally.** The
  `Pap` constructor faults unless `arityLeft >= 1` (`Pap.java:83`
  accepts `>= 0` today), so no PAP or function value has
  `arityLeft == 0` (GHC's `ASSERT(arity > 0)`).
  `enterSaturated` is retired or made a fault.
- **Formal arity 0 means "entered, never a value".** A FUNCTION
  `Info` with formal arity 0 — RTS-internal `<ap_stack>`
  (`ApStack.java:21`), any `\r []` top-level closure (emitted
  `Info` is FUNCTION kind per `Codegen.java:312`, since
  `Admission.isThunkShape` makes only updatable/single-entry
  nullary closures thunks) — is entered directly, never wrapped
  by `Pap.ofFunction`/`asPap`, which fault on it. `applyVoid`
  treats it like THUNK (§3: push the void frame, then ENTER).
  `<catch-handler>` (`Codegen.java:2207-2209`) is NOT in this
  class: it takes the exception in `r[0]` (`refArgs = 1`), so
  the §8 default rule gives it formal arity 1.
- **The Linker cross-checks formal arity against the manifest.**
  The entry check (`Linker.java:211`) and the import check
  (`:292-299`), which already compare manifest `arity`, also
  compare the defining module's `Info` formal arity — guarding
  the cross-module (OQ-4) path against a skewed count.
- `Abi.RTS_ABI` is bumped from `"ghc-jvm-rts-0.2-draft"` to
  `"ghc-jvm-rts-0.3-draft"`, atomically in S1 across `Abi.java`
  (`RTS_ABI`, `Abi.java:14`) and `profiles/initial-profile.json`
  (`rts_abi`) — the profile is the INV-COMP-003 compatibility
  claim, so this is a compatibility-claim change, and
  `tests/e2e/test_profile.py::test_the_profile_equals_the_runtime_constants`
  fails if only one side moves (no new test case needed).
  Exact hunks (drafted against the delta base; S1 applies them
  in one commit):
  ```diff
  --- a/jvm/rts/src/ghcjvm/rts/Abi.java
  +++ b/jvm/rts/src/ghcjvm/rts/Abi.java
  @@
  -  public static final String RTS_ABI = "ghc-jvm-rts-0.2-draft";
  +  public static final String RTS_ABI = "ghc-jvm-rts-0.3-draft";
  --- a/profiles/initial-profile.json
  +++ b/profiles/initial-profile.json
  @@
     "jstg_abi": "jstg-2.0-draft",
  -  "rts_abi": "ghc-jvm-rts-0.2-draft",
  +  "rts_abi": "ghc-jvm-rts-0.3-draft",
     "jdk_profile": "jdk-25",
  ```
  Serialization: the live TAGTOENUM-CODE WP bumps `jstg_abi`
  `2.0-draft` — `2.1-draft` in the same two files (profile +
  `Abi.java`, plus `Export.hs`, atomically per its TC-1), so the
  two WPs serialize on `profiles/initial-profile.json` and
  `Abi.java` ("never parallelise across an unfrozen interface").
  Assumed order: TAGTOENUM-CODE first (it is a live code WP;
  void S1 is specified here and starts later); S1 rebases onto
  it. The `rts_abi` change is a single line independent of the
  `jstg_abi` line content, so if that context line reads
  `2.1-draft` at S1 time the hunk re-applies trivially
  (rebase-by-merge, governor-sequenced).
  **Every generated jar changes bytes**; earlier byte-identity
  samples are re-baselined explicitly in the count slice and
  never reported as regressions.
- No JSTG change and no `jstg_abi` bump: JSTG already keeps void
  binders and arguments.

### 2. The void-formal predicate

One predicate names a void formal everywhere (codegen erasure,
`undersatPap` fill, `Info` construction). Master accepts two
zero-width spellings (empty reps, or a single VOID) while the
erasure sites test only `reps().isEmpty()` and `laneCountsOfReps`
counts `[VOID]` as a word lane; the implementing slice confirms
which spelling JSTG emits for formals and uses the one predicate
for the void-arity count.

### 3. Void-step semantics per target kind (`stg_ap_v`)

- PAP or FUNCTION with formal arity ≥ 1: decrement `arityLeft`
  by exactly one; enter at 0.
- THUNK or blackhole, or FUNCTION with formal arity 0: push the
  void frame, then ENTER (the lane thunk path unchanged —
  `Apply.enterThenApply*`; the formal-0 FUNCTION case is the
  `\r []` action, entered like GHC's `stg_ap_v` on a THUNK).
- Anything else: the named fault (target-defined, §6).

Blackhole semantics (block, or `NonTermination` on self-loop) belong
to `Thunk.enter` under Goal 0006/ADR 0013, not to the void step.

### 4. RTS primop sites (explicit void step each)

`catch#` handlers (push the void frame before the lane apply;
the pending void lives only in that frame, because the lane
`Apply.applyRef` may ENTER or CONTINUE), `catch#` io,
`mask*`/`unmask`, `atomically#` (frame and resume),
`catchRetry#` — all via `Apply.applyVoid`. The implicit
lanes-only saturation (`arityLeft == 0` + `enterSaturated`) is
removed. GHC reference: `stg_catchzh`, the mask family,
`stg_atomicallyzh`/`stg_atomically_frame`, `stg_catchRetryzh`,
`stg_keepAlivezh`, all via `stg_ap_v_fast`.

### 5. Probes and acceptance values (pinned 9.14 oracle)

Acceptance probes and values come from the **9.14 oracle**, with
the emitted arities and call shapes recorded (note VD-4–VD-4d;
`ek`/`pu` are native value controls, their shapes pinned by
`VEk`/`VPu.jstg.json`): `uk/fk/ek/pu/gu`
(7-shapes), `iu/ifk` (`0,7,1`, plus the JSTG arity-2 `k3`
fixture and the `-O0 -fno-state-hack
-fno-do-lambda-eta-expansion` differential), `mv` (`0,7,1`),
`lv`/`tv` (`7,1`), `iv` (`12,1`), `FAct.entry` (42), the VN-8
thunk-action rows (`cth` in S1, `th`/`thb` in S2), the
`catch#`-handler-runs-once probe, the `throwTo`-while-void-frame-pending
probe (S1, deterministic scheduler — §1), `uk` tail/non-tail variants,
full `catch#`/`mask`/STM/conformance parity, and a
no-`arityLeft == 0` regression. Slice placement is the note's
migration plan: S1 greens the S1 subset (primop-site probes,
`cth`, the `ek` control, RTS unit tests, parity, the no-0
regression); `th`/`thb` land in S2 and `pu`/`gu`/`mv`
end-to-end in S4.

### 6. Target-defined behaviour

- The named fault on the unreachable void-onto-data path
  ("target-defined, unreachable from admitted GHC output"; RTS
  unit test on hand-built values; not a differential negative).
- An optional checked-mode shape check would need an `Info`
  formal-kind vector the design does not specify; the
  shape-mismatch negative is dropped (note VN-10).

### 7. Explicit non-goals

No `Admission` arity change; no JSTG change; no independent
frontend work (INV-COMP-004); no Java interop (INV-COMP-005);
no packed guest heap (INV-HEAP-004).

### 8. Refinement texts, test migration, and pin plan

**Quoted sources** (lines at `c04a6e0d`, the delta tip under this
commit; precedent: ADR 0016 quotes `:183`, `:162-164` and gives
exact replacement text):

- ADR 0012 §1,
  `docs/adr/0012-dispatcher-execution-abi.md:51-55`: "Every entry
  point, return point, join-point block and constructor has an
  immutable descriptor, `ghcjvm.rts.Info`: the `Code` instance
  that holds its block, a block label, a kind, the arity, the
  argument and result representations, the frame layout (word and
  reference slot counts), the constructor tag, and a diagnostic
  name."
- ADR 0013 §4,
  `docs/adr/0013-inv-rts-004-confinement-and-thunk-ordering.md:67-68`:
  "UPDATE and APPLY are frame kinds on `Fiber`'s explicit stack
  (ADR 0012 Why; RTS-SEMANTICS §3/§5; goal escalation on
  Java-frame hiding)." (§4's other two bullets — the UPDATE
  install rule and the deterministic-wait rule — are unchanged.)

**Exact additive texts.** The quoted sentences are
underdetermined, not wrong, so these refine rather than
supersede:

> **Refines ADR 0012 §1.** In the §1 descriptor sentence, "the
> arity" is the formal arity on the RepArity scale: the number of
> post-unarise JSTG formals, each void formal counting one, free
> variables excluded. It is carried next to — not derived from
> — the lane counts (`wordArgs`/`refArgs`), because local
> function value blocks put free variables into the lane counts.
> `Pap.arityLeft` is measured on this scale; payload counts stay
> lane-only.

> **Refines ADR 0013 §4.** The §4 APPLY frame kinds include the
> marker-only void APPLY frame (§1): an APPLY frame with zero
> payload slots carrying a pending void application. It is
> subject to the same explicit-stack obligation — the pending
> void is represented only by the frame — and to the
> slot-counted unwind/replay walks.

Readers of ADR 0012/0013 treat the quoted sentences as refined by
the texts above; the accepted files stay byte-identical, so their
frozen pins (`test_normative_documents_frozen.py:170`
`c898a546cd7159e8`, `:174` `255ecb1cf8060716`) do not change.

**Test migration rule** (choice (a) of the review's two): the
`Info` constructor gains the formal-arity field, and `Info.block`
keeps its 8-argument signature with the formal arity defaulting
to `wordArgs + refArgs` (the lanes sum) — today's tests keep
today's meaning. A new explicit-arity overload (name chosen by
S1) carries void-bearing functions from codegen. S1 codegen
uses ONLY the explicit-arity overload for FUNCTION `Info`s — a
compiler test or grep gate proves no codegen site uses the
defaulting overload — so the lanes-sum default is test-only and
no missed codegen site can silently keep the lanes-only count.
A 0-lane
FUNCTION `Info` defaults to formal arity 0, which means
"entered, never a value" (R-7): tests that enter such `Info`s
directly are unaffected; tests that wrap them via
`Pap.ofFunction`/`asPap` or `applyVoid` must pass explicit
formal arity ≥ 1 — mechanical migration, enumerated by the S1
recount, governor sign-off under "never change tests".
Recounted on this base: 120 literal-`Abi.FUNCTION` `Info.block`
sites + 3 kind-conditional sites + 1 `new Info` = 124 candidate
sites (strict third-argument parse over `jvm/rts/test` +
`jvm/compiler/test`; the review's "84" does not reproduce here
under any same-line or strict predicate tried). S1 recounts on
its own base and enumerates the 0-lane-as-value subset.

**Frozen-pin plan:** this ADR is unpinned while Status is Draft
(precedent: 0015 "was unpinned while status was DRAFT"). On
acceptance (OD-A: the adversarial review off the delta READY is
the event review, then operator/governor acceptance), the
acceptance commit adds `docs/adr/0018-void-arity-counting.md` to
the frozen dict in `tests/foundation/test_normative_documents_frozen.py`
with a recomputed digest (`_normalise` + `sha256[:16]`, never
copied), in the same commit (precedent: 0016 "a batch that adds
or changes a normative document re-pins it in the same batch").
The acceptance lands as an OD-A batch item: the shared
review-state test move to the batch tag, the same-batch
`review-*` tag, and the quoted-green `make check-report` on the
complete batch before the tag (TAGTOENUM precedent: verdict
`TAGTOENUM-ADR-32dcdfb8.md`).

## Consequences

- VA-1/VA-2/CF8-1 root cause fixed by construction: filling the
  last lane yields a void-pending PAP instead of running early.
- The 159 void-arity refusals become flippable per the note's
  4-slice migration plan (S1 atomic count+sites; S2–S4 per-site
  flips under scoped governor decisions, INV-TEST-003).
- Every generated jar changes bytes (RTS_ABI bump): one explicit
  re-baseline, then byte-identity review continues.
- A partial count-only slice would silently stop `catch#`
  handlers and fault every `catch#`/`mask`/STM action — hence
  the S1 atomicity requirement.

## Rejected alternatives

- **Count-only slice, RTS sites later:** rejected — silent wrong
  code / faults on every exception-masked/STM path (VD-1b).
- **`Info` formal-kind vector + shape-mismatch fault:** rejected
  for this version — GHC has no such bitmap; kept as an optional
  checked-mode extension (§6).
- **Refusing multi-void until a later ADR:** rejected — under the
  count rule "decrement once, do not enter" is the natural
  behaviour; a refusal would need extra code (OQ-5).

## Acceptance checklist (operator / reviewer)

- [x] Adversarial review of this text completed off the delta
      READY (event review per OD-A); findings VD-1..VD-5 folded
      (verdict `VOID-ARG-DELTA-2c64ff97.md`).
- [ ] Count rule names the RepArity scale with the tuple edge
      cases (§1–§2 unambiguous).
- [ ] S1 slice lands count + all §4 sites + RTS_ABI bump atomically
      with the S1 §5 subset green (§5) and parity held; the S2/S4
      §5 probes green in their own slices without touching S1's
      refusals-kept core.
