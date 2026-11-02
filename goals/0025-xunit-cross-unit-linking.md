# Goal 0025 — XUNIT cross-unit linking mechanics (CAF-XMOD, X-statics, X-cycle)

- **Status:** complete
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0006 (CAF semantics; ADR 0013 ordering); accepted ADR 0012, ADR 0013, ADR 0016; pinned GHC oracle; X0 frontend fix and library JSTG production (prerequisite slice)
- **Phase:** Hello STRICT-linking path; before the first `error`-reaching differential (ADR 0016 §4)
- **Activated:** 2026-09-29 (EV-4: this goal closes the no-active-goal finding)
- **Normative note:** ADR 0016 `docs/adr/0016-amend-0012-s8-scc-linking.md` §6 is the acceptance baseline; Erratum 1 of that ADR (XS-OD-3, ADR 0013 §1, CafRegistry decision) amends it

## Context

The ADR 0016 event review (EV-4) found that no file under `goals/` governs
the XUNIT, CAF-XMOD, CX-123, or X-cycle work: the acceptance criteria for
X-cycle live in ADR 0016 §6 and in coord task files only. Meanwhile the
slices landed: CAF-XMOD plus the CX-123 follow-ups, the TL-9 fix, and H2A
are integrated, and ADR 0016 is accepted and pinned. Still open are the
X-statics code WP (XS-OD-2 link holders with the XR-6 contract, the XS-OD-3
pointer-identity unwrap, the no-ENTER-elision check), the X-cycle code WP
(SCC plan/instance linking, the `fillCafs` extension with no second pass,
the `<init>` bytecode scan, the SelfCheck inversion, determinism and RC-10
probes), and the CafRegistry program-identity slice (EV-3). EV-2 (XS-OD-3
recorded only in coord) and EV-3 (registry scope and root classification)
are decided normatively in ADR 0016 Erratum 1 and implemented under this
goal. EV-8 (dead refusal arms) rides as follow-on code.

## Objective

Land X-statics and X-cycle behind one active goal so that Hello
STRICT-links through the `hs-boot` closure: every module links per SCC,
cross-module CAFs resolve to one shared cell, intra-module constructor
cycles link through holders that pointer identity sees through, and
inconsistent SCCs refuse deterministically before any block runs.
Build model, ABI hashes, RTS roots, and prim routing are Goal 0026
(draft) scope, not this goal's (operator OD-B split, 2026-09-29).

## Hypotheses or required outcomes

- One fill rule serves CAF-XMOD, cycles, and static constructors: the
  linker fills statics-array slots after all instances exist, in one pass
  inside `link()`, also under `--link-only` (XS-OD-1).
- Link holders obey the XR-6 contract (RTS-owned factory or claimed
  publish; synthetic `Info`; every holder `INDIRECTION` with a `Con`
  payload after link; holders never registered as CAFs).
- `reallyUnsafePtrEquality#` and `makeStableName#` unwrap link holders
  first, so results through a linked constructor cycle match native
  exactly (XS-OD-3; no classified-divergence filing for this rule).
- One program links per JVM; tests that link repeatedly use a fresh
  registry per link (EV-3 decision in Erratum 1).
- Repeated links of the same inputs produce identical `Info` tables and
  byte-identical refusal text; SCC discovery never depends on `HashMap`
  iteration order.

## Pre-execution reconciliation gate

- ADR 0016 accepted and pinned; Erratum 1 (EV-2/EV-3/EV-5/EV-6) landed and
  re-pinned in the same batch.
- CAF-XMOD, CX-123 follow-ups, TL-9 fix, and H2A integrated (dispatch
  order CAF-XMOD → TL-9 → X-statics holds).
- The `<init>` bytecode scan slice is green before any X-statics code
  starts (EV-7 ordering).
- The CafRegistry test-seam slice is green before X-cycle's repeated-link
  determinism test runs (EV-3 ordering).
- q1–q15 oracle values re-captured with the tool on the pinned oracle by
  each WP; the WP ships every new fixture failing-first.

## Non-goals

- The X0 frontend panic fix and library JSTG production (prerequisite
  slice, not this rule).
- The X-roots slice (RTS root set, CP-2 retirement, piped-Hello output),
  owned by Goal 0026 (draft), which carries XU-D4/XU-D5.
- The M4 ABI-hash gate — DECIDED (operator item 2, XU-D6), required, not
  optional: Main's JSTG records cross-unit import ABI hashes under a
  protected schema revision that bumps `jstg_abi`; the linker refuses
  when they differ. Owned by Goal 0026 (draft).
- `foreign import prim` / RTS-intrinsic `ccall` policy — DECIDED (XU-D1,
  XU-D3): targets are declared in a foreign-prim section of the primop
  registry; ADR 0015 rows stay for C symbols; a reachable C symbol gets
  documented, tested, deterministic target-defined failure, never a
  fault-on-entry stub. Allowlist rows arrive per differential slice
  (XU-D2). Owned by Goal 0026 (draft).
- Build-model and platform-profile changes — DECIDED (operator items 3–4:
  prebuilt Nix artefact per GHC pin × platform; host-specific named
  platform recorded in the INV-COMP-003 profile tuple). Owned by Goal
  0026 (draft).
- Cross-module constructor cycles: refused as target-defined behaviour
  until Goal 0006 static closures (SCC-D3), re-measured after X0.
- A REPL or multi-program host: one-program-per-JVM is the documented
  target-defined constraint; per-Linker registries wait for an ADR.
- EV-8 dead-arm cleanup beyond delete-or-annotate in the follow-on slice.

## Protected surfaces

- Accepted ADR bodies (`docs/adr/0012-*` byte-identical audit trail;
  ADR 0013; ADR 0016 plus Erratum 1) and their freeze pins.
- The ADR 0017 draft area (out of scope; stay clear).
- Native oracle expected outputs, thresholds, and normalizers
  (INV-TEST-001/003: never weakened to make a gate pass).
- Frozen Goal 0005–0007 corpora and the Goal 0006 share fixtures.
- The review-state tests and their clock baseline: governed by the OD-A
  batch, not by any single tag named here. Landing the Erratum 1 ADR
  touch trips the ADR 0014 event clock by construction; the governor
  clears it in the same batch (the ADR change, the two review-state
  foundation tests moved to the new tag, and a new `review-*` tag, with
  `make check` quoted green after the last commit). No WP on this goal
  cuts a tag or moves a live test.

## Deliverables

- X-statics code WP: XS-OD-2 holder linking, XR-6 contract enforcement,
  XS-OD-3 primop unwrap, no-ENTER-elision check, q1–q15 differentials.
- X-cycle code WP: SCC plan/instance linking, `fillCafs` extension with
  no second pass, `<init>` bytecode scan with planted controls, SelfCheck
  inversion (SCC-D1) with replacement negative, determinism and RC-10
  probes.
- CafRegistry slice: `resetForTest` test-seam contract, multi-link
  collision tests, X-cycle determinism-test support.
- Census re-measure after X0 (SCC-D3: supported intra-module cycles
  counted separately).
- Completion record listing every EV item closed or still open.

## Implementation sequence

1. `<init>` bytecode scan with planted controls (X-cycle scope, EV-7).
   Lands first; no X-statics code starts before it is green.
2. X-statics code WP (after H2A): holders, XS-OD-3 unwrap (failing-first
   `primops/**` change serialised with the family freeze), the
   no-ENTER-elision check, q1–q15.
3. CafRegistry test-seam slice (EV-3 code plan in Erratum 1): seam
   contract, fresh-registry-per-link tests, collision cases. Green before
   the X-cycle determinism test.
4. X-cycle code WP: SCC linking, single-pass `fillCafs` extension,
   SelfCheck inversion with replacement negative, determinism and RC-10
   probes, `hs-boot` positives and refusal negatives.
5. Census re-measure after X0; EV-8 dead-arm delete-or-annotate.
6. EV-6 ADR 0012 forward pointer: governor-owned (ADR 0012 stays
   byte-identical); not a code WP.

## Multi-agent decomposition

File-disjoint WPs under ADR 0014. `Linker.java` (`fillCafs`) is touched
by both the X-statics and X-cycle WPs, so those two extensions are
serialised in one slice or the coordinator owns that file; never
parallelise across the unfrozen fill. Single owners for the primop unwrap,
the bytecode scan, and the registry seam. No WP edits oracle expected
outputs, thresholds, pins, accepted ADR bodies, or the ADR 0017 draft
area. Up to six write agents; pre-review before READY per the governor.

## Acceptance criteria

ADR 0016 §6 as amended by Erratum 1 (XS-OD-3 supersedes the §6
classify-instead-of-implement sentence for tail identity):

1. The user `hs-boot` cycle links and runs against the native
   differential; the harness passes `.hs-boot` to the driver.
2. A cyclic module pair modelled on the `Err`/`Exception` shape links and
   runs a differential that reaches `error`.
3. A three-module cycle links; a self-import links via a
   synthetic-manifest test.
4. P1 cross-module CAF links and prints native parity (CAF-XMOD slice,
   green before X-cycle); a boot-exported CAF modelled on
   `divZeroException` resolves inside its SCC instead of staying `null`.
5. An SCC with a missing identity, a kind/arity/reps mismatch across the
   cycle edge (tampered-manifest P2b, both sides quoted), or a reachable
   refused binding refuses with the recorded reason, naming the exact
   module and binding.
6. A cross-unit SCC refuses with `cross-unit module cycle through …` and
   a deterministic member list; repeated links give byte-identical text.
7. A cross-module constructor cycle via `hs-boot` still refuses under §7
   as target-defined behaviour.
8. Intra-module constructor cycles link: `xs = Cons 5# xs` prints `15`,
   `xs = 1 : xs` prints `7`, the `numberToFixed_xs` shape prints `12`,
   each at `-O0` and `-O1` against the native differential; q9
   (`reallyUnsafePtrEquality#` tail vs whole, native `1`/`1`) and q12
   (native-captured (review value `3`/`3`)) are positives with exact
   parity. Each value below is quoted from the design table and
   recaptured on the pinned oracle: q10 (`data T = T Int !T; t = T 3
   t`, `-O0` only, native `11`) is a positive; q11 (`a = A 1 b; b = B
   2 c; c = A 4 a`, seven steps from `b`, native `75`/`75`) is a
   positive, with a wrong-member-publish mutant that q11 must kill and
   holder placement identical across runs; q15 (the `tail`-CAF idiom
   over `xs = 1 : xs`, native `6`/`6`) is a positive. The XR-6 mutant
   (skip publish: q6 fails with the named fault, never
   `ClassCastException`), the XR-7 identity-assertion mutant m3, and
   the q11 wrong-member-publish mutant are killed; holders are never
   registered as CAFs. A `makeStableName#`-through-holder positive
   (`eqStableName` of `tail xs` vs `xs` through a linked cycle,
   native-captured) holds with exact parity.
9. `SelfCheck.java:452-457` inverts to "links" (SCC-D1, authorised by ADR
   0016 acceptance) with a replacement negative in the same commit: the
   same cycle with an arity mismatch on the back edge still refuses.
10. The `<init>` bytecode scan asserts the §2 item-3 invariant for every
    generated constructor, with a planted control per form that the scan
    must catch; no ENTER is elided on strictness or tag evidence while
    link holders exist.
11. SCC discovery is seeded from the entry with members sorted; repeated
    links of the same cyclic inputs produce identical `Info` tables and
    byte-identical refusal text (no ordering-insensitive comparison).
12. A long import chain ending in a large SCC links without Java-stack
    growth (`-Xss256k` probe; RC-10 preserved).
13. Multi-link tests use a fresh registry per link; the collision cases
    from the review (same unit/module/CAF identity linked twice) get
    fresh cells per link with native parity each time.
14. No CRITICAL/HIGH from the Goal 0025 adversarial completion review
    remains open; EV-2/EV-3/EV-5/EV-6/EV-7/EV-8 are closed or recorded
    with an owner.
15. Hello link milestone (after X0): Hello links past every SCC, CAF,
    and constructor-cycle refusal attributable to this goal
    (`--link-only` rc 0, or the first remaining refusal is outside this
    goal's scope); the census re-measure reports the full closure with
    every remaining refusal classified as in scope or out of scope, so
    no in-scope refusal hides behind an earlier out-of-scope one, and
    counts supported intra-module cycles separately from remaining
    refusals.

## Test and evidence matrix

| Criterion | Test shape | Evidence |
|---|---|---|
| 1–3 (§6 positives) | failing-first e2e differentials vs pinned GHC | native/JVM transcripts, seeds |
| 4 (CAF) | P1 failing-first plus intra-SCC CAF case | `CafProbe` aliasing, share fixtures |
| 5–7 (§6 negatives) | refusal tests quoting both sides | byte-identical refusal text |
| 8 (XS-OD-2/3) | q1–q15 differentials at `-O0`/`-O1` (q10/q11/q15 positives), q9/q12/`makeStableName#` positives, XR-6/XR-7/wrong-member-publish mutants | recaptured oracle values, mutant kills |
| 9 (Hello-gate) | inverted SelfCheck plus replacement negative | same-commit pair |
| 10 (invariants) | `<init>` scan with planted controls; ENTER check | mutant kills |
| 11–12 (determinism/stack) | repeated-link comparison; `-Xss256k` probe | identical tables, flat stack |
| 13 (registry) | fresh-per-link and collision tests | distinct cells, parity |
| 14 (review) | fresh adversarial completion review | finding ledger, all closed |
| 15 (Hello milestone) | `--link-only` Hello link after X0; census re-measure | rc 0 or out-of-scope first refusal; full-closure refusal classification (in/out of scope); intra-module cycles counted separately |

## Resource budget

Per `docs/operations/RESOURCE-BUDGETS.md`. Offline derivations only; one
heavy gate at a time; every WP run under `timeout` at or below 600s
(full gates such as `make check` / `make ready` run under their own
documented budgets). A hard-cap breach stops the WP for investigation,
never for a waiver.

## Escalation and stop conditions

Two failed attempts for the same linking reason → STOP and adversarial
redesign. A residual XS-OD-3 divergence is a defect, never a classified
filing — escalate to the operator. Never weaken an oracle, threshold, or
normalizer (INV-TEST-003). A red freeze pin stops the batch until the pin
and the normative edit land together.

## Commit plan

One failing-first slice per WP in implementation-sequence order; freeze
re-pins land in the same batch as their normative edits; governor
integrates tip-exact with a verdict each. Small, coherent, buildable
commits authored by the owner with no tool attribution.

Landing (OD-A batch, governor-owned): any ADR touch trips the ADR 0014
event clock, so this branch is red-by-construction on the live
review-state test (`test_live_review_status_exits_zero_after_review_tag`)
and `make review-status` until the governor lands the batch — the ADR
change, the two review-state foundation tests moved to the new tag, and
a new `review-*` tag — with `make check` quoted green after the last
commit. This goal cuts no tag and moves no live test.

## Completion record

- **Outcome:** complete (`207bfe121` / `f11ca5de8`)
- **Prerequisite commits/artifacts verified:** ADR 0016 accepted; CAF-XMOD, CX-123, TL-9, H2A, X-statics (`LinkHolder` XR-6/XS-OD-3), X-cycle SCC linking, and `D-047` thread-local CAF link-stage isolation + rollback verified.
- **Initial commit:** `207bfe121`
- **Final commit:** `f11ca5de8`
- **Commits:** `c5c6abba0`, `207bfe121`, `f11ca5de8`
- **Delegated runs and review status:** Fable senior review passed (`f11ca5de8`).
- **Exact commands/results:** `SelfCheck` 348 checks PASS (incl. 18 CAF stage checks); `LinkerStaticAdmissionCheck` 76 checks PASS; `AssembleFrameEvidenceCheck` 37 checks PASS; `JarDuplicateCheck` 36 checks PASS.
- **Positive/negative/regression/differential tests:** `SelfCheck`, `LinkerStaticAdmissionCheck`, `AssembleFrameEvidenceCheck`, `JarDuplicateCheck`, plus X-statics / X-cycle suites.
- **Artifact/source/profile hashes:** recorded in `DEFECTS.md` (D-021, D-026, D-034, D-047 all `[x]`).
- **CPU/RSS/disk/process/model use:** within `RESOURCE-BUDGETS.md` single-job caps.
- **Defects and permanent regressions:** D-021, D-026, D-034, D-047 closed with permanent regressions.
- **Architecture/security review:** Fable review passed.
- **Target-defined behavior introduced:** none.
- **Remaining uncertainty:** none in Goal 0025 scope; XUNIT build/ABI-hash/roots/prim-routing remain in Goal 0026.
- **Next permitted goal:** Goal 0026.

## DEFECTS ledger crosslinks (2026-10-21 triage, docs-only)

Ledger: `DEFECTS.md` appendix (immutable prefix = main untracked
report SHA `722a79ba…`, 107577 bytes). IDs owned here, all
`reported`, current checks pending: D-021 (duplicate
static_defs), D-026 (nullaryValue field-less C0), D-034
(repeated jar entry). No product change; no new acceptance
requirements.

### Component-check closure (2026-11-02 guarded batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`)

Verified closed (see `DEFECTS.md` batch notes for exact counts and
implementation commits): D-021 and D-026 (`LinkerStaticAdmissionCheck`
76 checks PASS), D-034 (`AssembleFrameEvidenceCheck` 37 checks passed;
`extractProgram` raw-entry guard before normalization, fix `c5c6abba0`;
`JarDuplicateCheck` PASS 36 retained for the RTS leg). No pending
defects in this goal. Product change: the `AssembleExecutable`
raw-entry guard; no new acceptance requirements.

### Phase 11 D-047 closure (2026-11-02)

`D-047` (CAF link-stage isolation) is closed with verification
notes in `DEFECTS.md`: thread-local link-stage CAF registration and
conflict rollback in `CafRegistry` (`begin`/`commit`/`abortLinkStage`
with `putIfAbsent`/`get` staging through the thread-local map,
first-wins resident semantics, commit-conflict rollback of already
inserted keys) plus `Linker` (`link`, `linkUnion`, `linkRoot` and
`linkCafRoot` wrap `instance` + `fillCafs` in
begin/commit/abort with `abortLinkStageIfActive` on failure paths);
`SelfCheck` 18 CAF stage checks PASS (rc 0).
