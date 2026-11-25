# Goal 0024 — Primop calling ABI, BLOCK resume, generated table, and family corpora

- **Status:** active
- **Mode:** implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0009; Wave 0 inputs W0.5 (primop table), W0.6 (conformance), W0.8 (compiler ABI freeze)
- **Phase:** before Goal 0010/0011 complete; before Goal 0012; feeds Goal 0013
- **Activated:** 2026-09-22 (operator D3)
- **Evidence owed from:** Goals 0006 (AC4), 0007, 0008, 0009 (record "evidence owed to Goal 0024")
- **Freeze:** `docs/testing/GOAL-0024-FREEZE.md`
- **Scope revision:** 2026-10-02 bounded numeric preparation; implementation dispatch is gated below

## Context

Admission/primops review and RTS core review showed: incomplete `Spec`, no
`BLOCK` resume point (RC-2), no generated primop table, and Goals 0008–0011
signed or advanced without compiled-Haskell differential corpora for concurrency
and memory.

## Objective

Extend the primop calling ABI (reference lanes, `State#` token, operand and
result reps in `Spec`), implement the `BLOCK` resume point (RC-2), consume one
generated primop table (W0.5), then land exception, concurrency, STM, and memory
primop families each with a differential corpus and structural-shape census.
Include D5 `target_defined` rows and D6 class/method/pool limits in the compiler
slice.

The operator requested preparation of three additional scalar numeric lanes on
2026-10-02. This separately reviewed revision names their exact candidate rows
in `goal-prompts/0024-numeric-candidates-2026-10-02.json` and their ownership and
dispatch conditions in `goal-prompts/GOVERNOR-2026-10-02-PARALLEL-PLAN.goal`.
It does not activate Goal 0013 or claim primop completeness. Until the governor
adopts this revision and the reviewed lane contract, only numeric research and
task preparation may proceed. Immutable tested trees and the active GHC-JVM
lease remain unchanged.

## Hypotheses or required outcomes

- `Spec` carries reps, reference lanes, `State#`, and unboxed-tuple result shapes;
  PR-3 and PR-7 are closed by construction.
- `Abi.BLOCK` has a resume point; black-hole and other parks do not re-enter the
  issuing block from the top without a snapshot (RC-2).
- One generated table drives admission and stubs; the 240 implemented arithmetic
  rows map exactly.
- Each named family has a conformance corpus with shape census, not ok-line counts.
- D5's eleven measured rows are pinned by differential cases.
- D6 limits: pre-check, owner attribution, class sharding in ClassEmit.

## Pre-execution reconciliation gate

- W0.5, W0.6, and W0.8 tips integrated (or this goal's WPs blocked on those freezes).
- WE/RC ledger ids in scope are named in the Wave 1 WP list of the wave-plan goal.
- Goals 0006 AC4, 0007, 0008, 0009 annotated that differential evidence is owed here.

## Non-goals

- Primop completeness beyond the named families (remains Goal 0013).
- Numeric operations outside the exact 102 scalar candidates, SIMD expansion,
  and a compatibility or speedup claim from candidate/agent counts.
- Boot libraries (Goal 0013).
- Lock granularity tuning (Goal 0018).
- Full V3 JSTG contract beyond what W0.9 already landed.

## Protected surfaces

- Accepted ADRs, oracle expected outputs, `oracle/0010/model/` reference model,
  frozen Goal 0005–0007 corpora (extend only via conformance importer rules).

## Deliverables

- ABI/`Spec` extension and Codegen emission for State# and reference lanes.
- RC-2 resume point with failing-first tests.
- Per-family conformance corpora under `conformance/` with census.
- D5 profile section and D6 limit enforcement.
- Completion record listing every in-scope ledger id closed or still open.

## Implementation sequence

See wave-plan Goal 0024 WPs (W0.5/W0.6/W0.8 inputs; Wave 1 ABI, BLOCK resume,
and per-family corpora) in `goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal`.

## Multi-agent decomposition

File-disjoint WPs under ADR 0014. Single owners of `Spec`, Codegen ABI core,
and Admission primop rules live in W0.8 / Goal 0024 compiler slices. No WP
edits frozen oracle expected outputs (INV-TEST-001).

### Bounded numeric scope revision (2026-10-02)

The added candidate families are Word bit operations (34 rows), integer
carry/wide-result arithmetic and sized quotient/remainder (15), and Float/Double
operations including FMA (53). The JSON manifest pins the inventory tip,
source hashes, internal names, external names and representations. These are
planning counts. A row is admitted only after its unchanged source contract,
lane ABI, executable positive/negative and native differential evidence pass
independent exact-tip review. A difficult or target-defined result needs a
separate reviewed decision; it must not be silently accepted or normalized.

Use the existing frozen PrimopFamilySpi and Spec/Codegen lane contract where
sufficient. No new shared extension seam may be used until its owner, behavior,
tests and immutable freeze reference are independently reviewed and committed.
The governor owns shared Spec/registration, Codegen/Admission ABI wiring,
generated inventories/counts, manifests, goal state and integration. Numeric
writers own only their distinct family classes, claims, helpers and tests.
The plan defines the exact ownership and lane sub-slices. Existing Goal 0024
criteria 1–7 remain unchanged. Goal 0013 and Goal 0027 remain blocked.

## Acceptance criteria

1. `Spec` and admission agree with the generated table for every implemented row.
2. RC-2 has a failing-first test that fails on master without the resume point and
   passes with it; black-hole parks do not double-push frames.
3. Exception family (`catch#`, `raise#`, `raiseIO#`, masks) has a differential
   corpus with real Haskell `catch`.
4. Memory families (MutVar, Array, ByteArray, Addr/Stable, atomics) close MM-1
   wiring and the HIGH MM findings owned by those WPs, with differential evidence.
5. Concurrency/STM/delay families land after the corresponding Goal 0023 WPs and
   carry differential corpora.
6. D5 rows and D6 limits are enforced and tested.
7. No CRITICAL/HIGH from the Goal 0024 adversarial completion review remains open.
8. The numeric scope/ownership revision and lane contract are accepted before
   non-Hello implementation dispatch; any new extension seam is frozen first.
9. Every accepted numeric row has table/Spec/claim/emitter agreement, verifier
   and emit/run coverage, and native differential positive and boundary cases;
   malformed arity/result/representation inputs are refused. Preserve existing
   baseline rows, corpora, expected outputs and thresholds.
10. FP sub-slices freeze their observation/edge policy before results: signed
    zero, subnormals, infinities, NaNs, rounding, domain/range and fused results.
    Native divergence is a finding. No tolerance, NaN normalization or target
    classification is introduced merely to make an observed failure pass.
11. Numeric slices integrate only after independent exact-tip verdicts, narrow
    gates and one leased full integration gate; immutable tested trees and the
    active GHC-JVM lease receive no numeric changes or competing heavy job.
12. Record accepted distinct primops/slices per elapsed hour, review returns,
    review duration and gate waiting time with timestamped events. Agent count
    and candidate count do not establish throughput or compatibility.

## Test and evidence matrix

Compiled Haskell vs native GHC through the conformance runner; shape census;
failing-first for RC-2 and each MM/CC id owned here.

## Resource budget

Per wave-plan machine budgets; one heavy gate at a time.
ADR 0014 permits up to six file-disjoint writers, not six heavy jobs. Numeric
preparation may overlap batch5c only within host limits. Stop new work at 80%
project memory use and obey the existing hard caps. Record resources and use
bounded, independently timed sub-slices; this revision raises no host/run cap.

## Escalation and stop conditions

Two failed attempts for the same ABI reason → STOP and adversarial redesign.
Never weaken an oracle or threshold (INV-TEST-003).

## Commit plan

Per Wave 1 WP list in `goal-prompts/GOVERNOR-2026-09-22-WAVE-PLAN.goal`.

## Completion record

- **Outcome:** active implementation slices landed on master; goal status in state/goal-state.json is active; in-scope slices: boot-primop admission (`14eaac9ec`), Float# lane zero-extension (`4a607e004`), D-032/D-035 pinned target-defined in `primops/target_defined.json`
- **Final commit:** pending (status in state/goal-state.json is active)
- **Commits:** `207bfe121` (Phase 11 DEFECTS 48/48 closure); `927fbe68a` (Phase 20 performGC routing, HRP closure tracing, Weak finalizers); `14eaac9ec` (Phase 21 boot-library closure, rintDouble/rintFloat, AllocationCounterFamily, Fingerprint/Typeable/Natural/UnboxedSums/RealFrac); `4a607e004` (Phase 22 52-row FFIAdmissionCheck wiring and `__int_encodeFloat`)
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); goal-relevant pins D-032/D-035 (pinned target-defined behavior in `primops/target_defined.json`); no new defects in this turn
- **Next permitted goal:** Goal 0010/0011 completion reviews, then Goal 0012

## Prospective H2 wake/exit + FD2 contract scope (CORRECTED proposal; review/adoption/freeze owed)

NOW (this cache preparation): read-only proposal work ONLY. It
grants no decisions, modes, tests, gates, adoption or freeze,
and confers no implementation or execution authority. FUTURE
(if separately adopted): the named H2/FD2 contract scope,
effective only after complete-delta review, a Muse separate
scope/rationale adoption commit and root binding, permits
drafting/selecting reviewed D1-D3 contract wording including
terminal lifecycle authority and FD2 modes/HB/SPI. Required
INV-RTS-004/ADR0019 admission remains. Independent contract
review and governor freeze are permitted only after H1+FD1
qualified. Plans specify failing-first evidence; runs, gates
and implementation need separate bounded root scope. No
Goal13/27 activation, waiver, or original criteria edit.
Original Goal24 criteria 1-12 are unchanged and are NOT
satisfied by contract text alone.

Binding references (immutable, carried in goal text): decision
review /Users/angerman/Projects/zw3rk/jvm-ghc-gates/coord/tasks/ROOT-H2-FD2-MINIMAL-DECISIONS-REVIEW-20261006/REPORT.json
7476B 6b349ece49e532bb7b0e07680ba4bcff57eba216bede84cdf08e543c911bd076;
UNADOPTED candidate /Users/angerman/Projects/zw3rk/jvm-ghc-gates/coord/tasks/ROOT-H2-PRECISION-DELTA-PREP-20261004T050800Z/CONTRACT-CANDIDATE.json
6634B 2f19473cb01e941501f1d55a05312275575a9d21936ee80eb14841d4f354740a
(not frozen; authoritative only after future decision/adoption).
D1/D2/D3 summaries below are NONAUTHORITATIVE pointers; full
constraints resolve through these files, not abbreviations.

D1 terminal lifecycle authority (OPEN): designated RTS owner,
deathReceipt, immutable original request/sender-generation/
owner receipts with routing; winning PENDING->RELEASED only;
RAISED/REVOKED preserved; sender release != writer ACK; no
fabricated discard ticket; saved-resume roots through use;
OS death != returning notice/teardown/M07 proof. D2 FD2
actors/HB/SPI (OPEN): one R/E/N/P/S/L table; WE2 retained;
no native Scheduler/control access; no current-capId routing.
D3 closure conjunction (OPEN): sole original owner survives
migration/forward/replacement; unavailable lawful drain
forbids retirement; free-once conjunction; DISPOSED needs
terminal authority. Four lifecycles preserved distinctly:
park/claim/publish/consume; registration OPEN/SEALED; ingress
OPEN/DRAIN_ONLY/CLOSED; request PENDING/RAISED/REVOKED/
RELEASED. CR01/CR02 READY guard, owner-only consume/admit/
dispose, publisher result/output/errno limits, errno/native
HB/FFM/SPI/modes OPEN, roots classified through actual use.

Observable future milestones: production scheduler/runtime
startup and event-manager path, then actual Hello stdout.
Full-closure producer (Goal28) stays primary; H1+FD1 ordering,
Bound05/H3/A-B-C-D/native/normal-fast-fault/Error/inbox/ADR/
FD2 holds, caps, criteria, oracles and ADRs all preserved.

## Synthetic single-capability --io bootstrap scope R4 (PROPOSED; review/adoption/freeze owed)

R4 corrects R3 (preserved): read-only proposal ONLY; no decisions, modes,
tests, gates, adoption, freeze, implementation or execution. FUTURE (if
adopted after delta review, Muse adoption commit, root binding + freeze):
ONE single-capability `--io` bootstrap writer slice after task-specific
ownership/resources/outputs/review/seam-freeze.

Additive scope ONLY: configured-root seam + dispatch-status map (D1/D4),
CLI + IO Stop(0,1), snapshot outcome (D2), self-binding loop + precedence
(D3/D5), StartupCheck + bare-FAULT regression (D6). D1: package-visible
`Fiber newRoot(...)` (cap/fuel/stack/checking/entry; cap!=0, fuel<=0,
stack<=0, null rejected BEFORE id/registry/queue/trace/map mutation) and
`int rootDispatchStatus(Fiber root)` (private identity map, initial
CONTINUE, foreign/non-root rejected; runOne records raw root st BEFORE
drains, Exception arm FAULT); factories/step/Error behavior unchanged.
D2: snapshot (status/state/fault/uncaught) BEFORE shutdown; clean DONE
only with raw DONE => 0 empty stdout; USER => 1; raw FAULT/root fault
=> 4 with fallback bare-FAULT diagnostic; idle/BLOCK/guard-breach => 4;
never infer from null metadata/idle/DONE-state/exitStatus. D3: Main
Scheduler(1); NO pre-bind/step/runUntilIdle/pump; guarded `while
(stepCapability(0))`, 100000 successful-step cap, breach => 4; bound
drains/shutdown/snapshot; outer-finally unbind (no-throw); bind
conflict => 4, never drains another owner. D4: CLI parse/arity/link-only
order kept; positive CLI fuel/stack validation => 2 before startup;
internal startup faults => 4. D5: ONE table -- primary 1/4 survives all
cleanup failures; cleanup-only failure turns 0 into 4 + diagnostic; SOE
message kept. D6: linked entry reads existing scheduler/yield fields,
yields once, resumes owned (parent fails behaviorally); matrix clean/
message-fault/bare-FAULT/USER/Error/BLOCK + atomicity + CLI/link-only/
legacy + acquired-binding/dual-failure; SelfCheck/DeviceCheck kept.
Criterion 13 (sole new; 1-12 unchanged, none met by prep): synthetic IO
entry shows registered cap0 ownership + config, yields once owned,
completes rc 0, empty stdout, raw DONE; paths map per D2; link-only
idles; cleanup per D3/D5; tests fail-without/pass-with. Boot-libraries
exclusion exact; H2/FD2 order kept, no held authority selected. Actual
Hello/event-manager/BLOCK pump/timer/NIO/buffering/library JSTG held.
No numerics. Functional Hello first. Order: review, adoption, freeze,
one bounded implementation.

## Adoption record — synthetic bootstrap scope (ADOPTED 2026-10-08, goal-only)

Muse goal-only adoption. Adopts EXACTLY the R4 proposed scope as applied
above (goal patch 2931B 1853b790, freeze patch 1410B aa73dc15) under the
effective composite contract: R4 contract 7682B 27ceee4c; R4D delta 2946B
8d20e5f0 (D3 replacement, D6 jar); R4E applicable clauses 4682B 8968df35
(E1 guarded snapshots, E2 legal jar surface, E4 remainder, E5; E3
superseded); R4F F1-F7 4876B b98fea02 (CAF Fiber bridge + host
observation; final D3). Root verdicts: scope 3727B 65e9129b
(goal-adoption ONLY) + CAF source 1506B 94098f60 + R4F scope 3943B
7c1d335a. Contract paths: .cache/muse-goal0024-r4-20261007/,
.cache/muse-goal0024-r4d-20261007/, .cache/muse-goal0024-r4e-20261007/,
.cache/muse-goal0024-r4f-20261007/ (this worktree). R4F supersedes all
earlier literal D6 direct-entry-field-read wording and earlier
loop/cleanup shapes; the bridge + E1/F7 final D3 govern. Criterion 13
UNCHANGED: requires the ACTUAL Main-run owned fiber/YIELD/DONE. "Proven"
in R4F is FUTURE acceptance: no parent-red/green ran, criterion 13 NOT
achieved, no Hello/event-manager/stdout observed. Criteria 1-12,
protected oracles, H2+FD2 order, boot-libraries exclusion unchanged. No
writer/source/test/build/ENTRY: awaits Root adopted-bytes verification +
exact-interface freeze.

## Recovery exception E-STARTUP-001 (PROPOSED; review/adoption/freeze owed)

One-time infrastructure-budget exception for slice 0024-startup-writer
ONLY: +ONE bounded attempt (attempt sequence W1/W2/extra3). Cause: W1
and W2 both died provider-side with zero source verdicts (terminals
1274B 9d05f5cd + 2351B f87f0b07); reproducer preserved (12309B
c69938bb) and RED-proven by coordinator recovery (transcript 1106B
d788ef54). No further retries under this or any exception. UNCHANGED:
frozen source scope/interfaces (R4+R4D+R4E+R4F), acceptance incl.
criterion 13, protected tests/oracles, tool pins, resource caps, gates,
freeze. Seeded with the RED-proven reproducer. Dispatchable ONLY on
explicit Root authorization AFTER independent review + adoption +
freeze-numbering of this exception. Budget pointer (not a substitute
for this revision): docs/operations/RESOURCE-BUDGETS.md 3543B 408f0d07
line 14 (Infrastructure retry per slice = 1, exhausted for this slice).

## Recovery disposition E-STARTUP-002 (PROPOSED; review/adoption/freeze owed)

Sole-owner direct implementation by Muse (integrator) for the REMAINING
frozen slice 0024-startup work ONLY: Main.java + Scheduler.java +
StartupCheck.java from the exact retained seed (12309B c69938bb) and the
accepted behavioral parent RED (transcript 1106B d788ef54, RECORD 2300B
3b2b1144), carried unchanged. Cause: extra3 spent with zero source verdict
(worker terminal on coordinator hold-ack 2026-10-08T10:28:54Z; branch at
508 zero commits, zero runs); W1/W2 provider-terminal before it. No new
source-writer dispatch and no renamed-slice retry under this disposition.
ONE admitted direct attempt: <=2h soft / 4h hard wall, each command <=600s
wall / 300s silence, heap<=2g explicit, owned outputs only, sandboxed, no
network, cleanup owned temp outputs, no heavy gate until approved
integration. E-STARTUP-001 record text is PRESERVED unchanged as history,
but E-STARTUP-002 expressly SUPERSEDES its "No further retries under this
or any exception" prohibition SOLELY for this ONE admitted Muse-direct
attempt; no additional retries under any reading. UNCHANGED: frozen source
scope/interfaces (R4+R4D+R4E+R4F, freeze 8e5954a3), acceptance criteria
1-13, protected tests/oracles, tool pins, resource caps. REMAINING
OBLIGATIONS: independent exact-tip source/control review, full matrix
GREEN, ONE leased integration gate. First milestone: actual-Main
owned-root YIELD+DONE GREEN. Executable ONLY after independent review +
goal-only adoption + Root freeze-numbering of this disposition.

## Build note 2026-10-12 (E002 SR1-SR4; no new packet)

E003 retained proposed/unadopted per operator BUILD instruction; HOLD
lifted for BUILD (not a review-status/production claim). SR1: guard
breach iff 100000 successes executed with runq non-idle (never executes
step 100001). SR2: normal snapshot gated on ownedBySelf; mismatch skips
snapshot/drain/shutdown. SR3: Main helpers private; D5 rows tested via
reflection, no new package API. SR4 (adversarial review 01a12ddc):
retry-captured USER/primary survives snapshot-failure-ever; failure-ever
turns clean 0 into 4 only; unsaved never inferred clean. Matrix 81/81
GREEN (pinned javac/java, -Xmx2g). Next: actual compiled Haskell Hello.

## Build note 2026-10-12 (mixed-unit compiler seam; decision ACCEPT, no new packet)

Fresh adversarial decision review COMPLETE: MODIFY->ACCEPT (Root read
Main/Admission/RTSLinker/rootspec guards). Bounded compiler-ONLY seam;
Linker needs no edit for honest inputs given distinct modules + entry
refusal. FROZEN seam: (a) disjoint module names across units +
emitted-JAR entry uniqueness (Main.entries.putAll refuses a duplicate
entry pre-merge; namespaces unchanged, no migration); (b) full
canonical keys resolved by the supplied defining unit (dep.unit==d.unit
same-unit iface guard); (c) constructor coherence incl. worker-as-value
owner agreement (ADR0012 descriptor-only/zero-width preserved); (d)
known-call prefix check min(actual,formal) reps, void-preserving, valid
under/oversaturation kept; (e) existing SCC/root controls unchanged.
Intended-correct mixed-unit linkage is the new behavior; the
unsupplied-foreign negative is UNCHANGED (test_xstatics 334-349).
UNCHANGED: criteria, oracles, root identity (synthesized Main.main
roots main/unit main), RTS. Ownership: ONE isolated writer
(Main.java+Admission.java+MixedUnitCheck + committed 2-doc failing-first
fixture) after freeze; Muse keeps producer/export + sole integration +
shared Primops/Codegen/registration. Budget: task <=1200s, commands
<=300s, Java heap <=2g, no heavy gate, E002 spent lease never revived.
No full-Hello gate or fresh driver build as writer prereq.
DefaultMain.main success claims NO root-wrapper/TopHandler
qualification; full closure/event path still owed.

## Build note 2026-10-12 (mutableByteArrayContents bridge; decision ACCEPT, no new packet)

Bounded adversarial decision review COMPLETE in 401s: ACCEPT corrected
contents bridge, no unresolved consequential finding (4 RTS paths read
efaf7fa3..bddce7a7 unchanged + ADR5/19/Goal11/JDK/pinned declaration;
no builds). FROZEN external helper:
ByteArrayOps.mutableByteArrayContents(Object):Addr, JVM descriptor
(Ljava/lang/Object;)Lghcjvm/rts/Addr;; Spec 1|1|UNLIFTED|ADDR (no
State), no park/control. Exact runtime contract: mutable +
declared-pinned checks before pin mutation; serialized
materialization/cache install/replacement/unpin invalidation on shared
Pin; cache identity is the actual direct allocation (not
duplicates/equals); full nativeView.capacity() span; logical
shrink/limit retains owner; borrowed package-private trusted
ByteArray.allocateDirect-only FFM view, no guest backref; borrowed
close refuses before CAS, owning close unchanged; old Addr retains
exact old storage/span after replacement/unpin (explicit
target-defined divergence); payload races/unqualified alignment
unchanged. Required checks: alias+repeat/shared-mutable-alias;
invalid-type/frozen/unpinned-no-mutation; zero-length/bounds;
shrink/replacement/unpin/borrowed-close; bounded two-reader
first-extract; structural storage-only fields + owning close.
Ownership: TWO isolated disjoint writers after freeze (runtime:
ByteArray/ByteArrayOps/NativeSegment+ContentsCheck; compiler:
MutableByteArrayContentsFamily+claim+emitter test); Muse retains
shared Primops/generated registration, test scope, integration, next
Hello. Inputs d298e476 already integrated (f3910135). UNCHANGED:
criteria, oracles. No push/heavy gate.

## Build note 2026-10-12 (writeWideChar neighbor scope; delta ACCEPT, no new packet)

Short independent wide-write delta review ACCEPT: no new
ordering/lifetime seam. Prospective neighboring-family BUILD
scope/freeze (no criteria changes): NativeSegment.setInt(long
byteOffset,int bits):(JI)V uses requireOpen + existing
INT_LE_UNALIGNED FFM bounded/plain store;
Addr.writeWideCharOff(long index,long value):(JJ)V mirrors read
native/open owner guards, exact index*4/exact token addition, stores
low32, no Unicode validation; PURE/STATIC refusals unchanged,
negative index allowed if effective span valid. Spec
4|1|ADDR,INT,WORD,VOID|VOID, 3 physical args/0 results, all claim
flags false. Preserve source ReadWriteEffect; ordinary emitter is NOT
a pure write. Ownership: content-runtime owner may add setter only
after this commit (same NativeSegment file/cap); third isolated
wide-writer owns Addr.java + newWriteWideCharFamily + claim + focused
tests; Muse registration. Actual neighbor in Text.$wwriteBlocks, NOT
an observed link blocker or compatibility claim. Enables a useful
third lane while contents authors work; no heavy/full gate.

## Build note 2026-10-12 (immutable byteArrayContents freeze; delta ACCEPT, no new packet)

Independent decision delta ACCEPT (verified exact 2c78b916 objects +
pinned alloca source: allocate aligned pinned array -> unsafeFreeze
-> byteArrayContents -> writable action under keepAlive). FROZEN:
ByteArrayOps.byteArrayContents(Object):Addr, JVM descriptor
(Ljava/lang/Object;)Lghcjvm/rts/Addr;; Spec 1|1|UNLIFTED|ADDR, no
State/control/park. Require frozen + pinned before any
allocation/cache change; under the existing Pin monitor, materialize
and reuse canonical writable storage (refactor private
materialization as needed). Public pin(): frozen+pinned before
physical materialization becomes canonical; frozen+unpinned remains
the exact snapshot/no-shared-mutation behavior. UNCHANGED: frozen
payload mutation refusals, borrowed close, storage-only refs, owner
identity, detached-old-storage rules. Required checks:
freeze-before/after materialization, both aliases, concurrent
mutable/frozen first extraction, invalid mutable/unpinned refusal,
zero length, unchanged snapshot/lifecycle guards. ALIGNMENT LIMIT
(recorded, not granted): newAlignedPinnedByteArray discards requested
alignment as advisory while GHC requires it; actual alloca alignment
is dynamic; diagnose any concrete required alignment before claiming
the actual FFI path works. No general allocation redesign in this
slice. Separate runtime + compiler writers dispatch after this
freeze; wide work continues. No heavy gate/push.

## Build note 2026-10-12 (keepAlive# seam MODIFY->ACCEPT; corrected scope, no new packet)

Short adversarial decision: MODIFY->ACCEPT by Root after the exact
Loader addition + strict source-rep guard below. (Delivery exceeded
its 240s wall cap — 172s reads/267s delivery self-reported, 95s
overhead cause UNKNOWN; finding stands independently checked, no
retro-extension, no further review work.) FROZEN shapes: kept operand
LIFTED or UNLIFTED boxed reference (a_levpoly = TYPE(BoxedRep
levity), NOT word); State VOID; action LIFTED; EXACTLY 1 LIFTED
result. Spec representative 3|1|LIFTED,VOID,LIFTED|LIFTED. Narrow
Admission guard checks the full formal shape from authoritative local
binder reps / External.reps / defining Top binder reps, refusing
unknown/inconsistent shapes (current argReps defaults global
nonempty externals to LIFTED except ADDR — not relied on for
malformed global action/ref operands; no general argReps rewrite).
Family defense checks count/exact LIFTED result + 2 ref locals, never
argValState; existing CodegenCtx only, no extension. Negatives in
scope+tests: local+external wrongword/ADDR/UNLIFTED-action/VOID-state.
Actual Alloc site UNLIFTED/VOID/LIFTED->LIFTED. FROZEN runtime:
KeepAlive.apply(Fiber,Object,Object):int reserves (0,2), pushes kept
Object + return Info, calls Apply.applyVoid, propagates status; fixed
frame 0wordArgs/1refArgs/0wordSlots/1refSlot pops 2 only preserving
return registers. Non-tail handler first ctx.pushReturnFrameIfNeeded;
tail pushes keeper via helper. Generic unwind/async snapshot
unchanged; blocked/yield stack kept. FAULT retains keeper existing
cleanup (no prompt-release claim). No casts/forcing kept. Ordinary
emitter placeholder throws; owned/control flags true. Loader: exact
one-class entry ghcjvm/rts/KeepAlive (Muse only); all other exclusions
preserved; checked-loader positive + forbidden Main/Linker/Loader
negatives tested; no blanket RTS permission. Root classification: no
per-field schema/generator/gate exists at 3ace; rts-roots.json is the
Haskell RTS root list, not field metadata; Goal27 interim classes
classify at governor first freeze. KeepAlive.CODE/FRAME recorded as
immutable stateless metadata administration with NO guest backrefs
(kept lives only existing semantic stack/snap refs). No descriptor
framework invented; Goal27/ADRs untouched. Frozen input task: NOINLINE
roundTrip Addr#->State#RealWorld->Int writes 255@0/128@1, reads both,
returns I#(lo+256*hi); entry Int#->Int# via runRW (newPinned
2/freeze/byteArrayContents addr, keepAlive# kept s2 (roundTrip addr)),
unboxes +n. Action captures ADDR only; keeper is frozen ByteArray
ref; no alignment/private C. Expected 33023\n declared from source;
actual -O1 JSTG must confirm keepAlive [UNLIFTED,VOID,LIFTED]->[LIFTED]
+ one formal State before qualified run. OWNERS: RTS author
KeepAlive.java+KeepAliveCheck.java; compiler author
KeepAliveFamily+claim+focused tests; input author 2 legal files. Muse:
Loader entry, shared Primops/Admission narrow guards, handler
registration, inventory/counts, test scope, root classification +
integration. Author localSpec tests labelled partial; liveSpec +
checkedLoader qualification at approved integration. UNCHANGED:
criteria, oracles. No push/heavy gate.

## Scope revision 2026-10-12 (underflow dependency repair ownership; no criteria change)

ACCEPTED bounded dependency (independent review MODIFY->ACCEPT): ONE
private read-only effectiveReceiver Info lookup in Fiber for canonical
Underflow, consumed by liveExtentViolation AND resumeSnap savedNext
when next is underflow; EXACT receiver refArgs; UnderflowFrame
identity/static metadata, stack slot guard, and highwater update
preserved; no capacity-wide counts, no clearing results/skip
checking, no new public ABI/field framework, no broad stack audit.
OWNER: separate isolated writer /root/driver_io_build_fix owns
Fiber.java + NEW UnderflowResultCheck.java (not Muse implementation).
Required cases: original segmented keeper RED->GREEN (keeper 90 held
until GREEN), parent RED, no-spill/word/ref/mixed/multi-segment
results, stale r0 zero-ref / stale r1 one-ref / stale current /
saved stack slot negatives, real spill threshold boundaries, lookup
no-mutation/canonical identity, async underflow UPDATE resume once.
Muse retains ALL shared Spec/Primops/Codegen/Admission
guards/tests + integration; repair overlaps strict Admission+wiring.
UNCHANGED: criteria, oracles, assertions. No push/heavy gate.

## Scope revision 2026-10-12 (compiler phase tracing ownership; no criteria change)

Next step after keepalive1 compile timeout (exit 6, link not
reached): default-off phase instrumentation before any measured
retry (not optimisation). OWNER: one isolated
/root/driver_io_build_fix owns
jvm/compiler/src/ghcjvm/compiler/Main.java + NEW
jvm/compiler/test/ghcjvm/compiler/CompilerPhasesCheck.java.
Existing compile(List<Path>)/writeJar API preserved; CLI adds
optional --trace-phases; private per-run tracer; flushed JSON
stderr begin/end records with elapsed plus narrow Runtime heap
used/committed/max (not RSS). Bounds: Files.readAllBytes/
Reader.read per doc, Admission constructor plus per-module
binding admission, each Codegen constructor/compile attempt
with attempt counter, manifest/entry merge/agree/writeJar/
total; outer records non-additive. Default OFF: status and
output jar byte-exact; ON: same jar/status; errors close the
trace correctly. No Codegen edits and no performance fix yet.
Writer bounds: source 1200s, commands 180s, heap 1g. Muse
retains the streamed attempt launcher (owned /tmp tooling, no
new framework) plus shared integration; Hello retry only after
trace commit, focused checks, and fresh admission, with no cap
increase or heap change. UNCHANGED: criteria, oracles. No
push/heavy gate.

## Scope revision 2026-10-12 (Admission lookup index ownership; no criteria change)

ACCEPT index direction (97s read-only semantic review of
Admission.top114-142 linear scan); measured cause still open.
OWNER: one isolated writer, 600s budget (commands 180s, heap
1g). THREE PATHS ONLY:
jvm/compiler/src/ghcjvm/compiler/Admission.java (modify) +
jvm/compiler/src/ghcjvm/compiler/Main.java (ONE line: line 168
new Admission(program) becomes the frozen-factory call, no
other Main change) + NEW
jvm/compiler/test/ghcjvm/compiler/TopLookupCheck.java.
Contract: program-entry module key first, then explicit
doc.unit match; exact Ident.key string; first occurrence
across BindGroup binds AND StringItems in source order via
putIfAbsent; original doc/bind retained; lookup-time
classification (THUNK/FUNCTION/STATIC_CON/OTHER/ADDR) and
null misses unchanged; no eager RHS classification or
shadowed-invalid inspection. API boundary: public
Admission(Map) keeps the dynamic scan (mutable-list callers
see live results); package-private forFrozenProgram(Map) (or
constructor flag) builds the index once for the
Reader-frozen production path ONLY. Tests compare original
scan vs index: Top kinds/arity, duplicate Bind/String
precedence, local/missing/wrong-unit/distinct-Ident-equal-key,
program-entry key != Doc.module, outer mutation (old API
stays dynamic). Hypothesis-aware acceptance: a timeout alone
does NOT falsify lookup improvement; compare constructor +
Types binding + remaining phase/total spans, and report a
censored run truthfully. Functional Hello still owed.
Existing 48 off/on equality carries until a meaningful
focused rerun on the new artifact; iff targeted PASS, ONE
subsequent 205-doc/280s/1g measured validation with the
existing Main tracer. No claimed speedup until remeasured.
UNCHANGED: criteria, oracles. No MainSchema/Spec/Codegen/
oracle/broad-gate edits, no review packet, no budget
increase, no bare retry. No push/heavy gate.

## Scope revision 2026-10-12 (known-oversat VOID residual ownership; no criteria change)

Offender confirmed by two independent readers: known
withFrozenCallStack arity-2 LIFTED; Alloc call 4 args
[lvl,ioError1,sat4,VOID] with residual [sat4,VOID] on the
invalid-alignment error branch; no evidence Hello executes
that branch. ADR0018 ACCEPTED already defines the
ApplyFrame.voidFrame zeroPayload/refArgs1 marker + logical
arity (§6: formal-kind vector optional UNSPECIFIED,
shape-mismatch negative dropped, returned DATA named fault
target-defined); the guard's ADR-pending text is a legacy
hold. No new ABI/vector/ADR/kind-bitmap. FROZEN S4
candidate (delta review MODIFY, narrower): KNOWN
TOP-LEVEL oversaturation + callee.typeReps EXACT [LIFTED]
+ EXACT residual [one REF, one VOID]; opt-in only from
oversatCall (Codegen.java:1654), push VOID first then
REF. Generic Apply/local oversat/single VOID/all other
shapes unchanged; generic unknown guards and
nonlifted-surplus invalid negatives kept; no blanket guard
removal. Existing ApplyFrame.voidFrame marker +
reserve/pushInfo order/failures/unwind unchanged (no RTS
edit). Protected negatives preserved: ZUser.f/FCallee.f
single VOID (LIFTED, not word),
ZUser/FCallerV.g/FCallerR.h/FAct.entry + scalar/unknown
refusals (CompilerAbiCheck + failclosed fixtures
untouched). OWNER: one isolated writer owns TWO PATHS
ONLY: jvm/compiler/src/ghcjvm/compiler/Codegen.java +
NEW jvm/compiler/test/ghcjvm/compiler/
KnownOversatVoidCheck.java (no Ctx/RTS/Spec/oracle/
old-fixture edits). Separate disjoint owner: native input
preparation (reproducer/differential fixtures only;
pu/gu/mv shapes per notes/evidence/void-arg/ as
applicable). Muse retains integration + next Hello link.
Gates: writer source/node tests PASS + minimal
differential (typed Alloc/Stack vs pinned native oracle)
BEFORE acceptance; then ONE full 205 validation.
UNCHANGED: criteria, oracles. No push/heavy gate.

## Clarification 2026-10-12 (S4 minimal-differential rationale; no criteria change)

S4 source 1902f1c8 ACCEPTED (41 node PASS, 246s review;
exact Codegen 60e14934 / test ebbd845): the 4-doc
candidate clears the Frozen.invoke#0 guard, but the
normal link then refuses the copied old Alloc module
(no JVM107). Traced cause: retained
Stack.withFrozenCallStack1 -> Err.errorWithoutStackTrace
-> Exception/Typeable -> Fingerprint -> Alloc — the
original withFrozen fixture inherits unrelated closure
holds even when the caller is fixed. Preserve the
original failure and native107 unchanged. RATIONALE: the
minimal differential MAY use an actual producer-generated
typed known-top function with the same exact
immediate/residual shape (NEW minimal typed polymorphic
OPAQUE pick -> REF -> VOID, effect count/result 107, no
callstack/error imports; separate input owner). The
retained Alloc/Stack shape remains a REQUIRED independent
source binding, and the original withFrozen native/JVM
closure remains UNQUALIFIED until its dependencies clear.
NO original test/source/oracle weakening, NO full-Hello
criterion change or bypass: integrate ONLY after the new
actual native/JVM differential is accepted. Existing
source/runtime review carries exact bindings. UNCHANGED:
criteria, oracles. No push/heavy gate.

## Evidence 2026-10-12 (keepalive4 S4 validation; no criteria change)

Integrated 1902f1c8 as 5d20e424 (temp-index, 2 paths,
blobs 60e14934/ebbd845 exact, Makefile+ITA byte-identical).
keepalive4 (compiler ab573a01 + RTS 464df192, same 205/280s/1g):
compile exit 0 wall 19.8s jar 4815324B fp
21e23350; link exit 3 wall 1.6s. FIRST refusal now:
Fingerprint.$wfingerprintData / foreign operation
__hsbase_MD5Init (verbatim in outcome); the
$wallocaBytesAligned refusal is GONE. Pre/post hashes
equal; argv 213 args fp 03645dcd. No stdout/root-wrapper/
production claim. Retained PREP budget notes: MD5
look-ahead 136>120s, native PREP 18s breach; both PREP
only, root refreshed qualification in the new 600
lease. UNCHANGED: criteria, oracles. No push/heavy gate.

## Scope revision 2026-10-12 (OPAQUE fixture-retention ownership; no criteria change)

Fixture retention ONLY (no semantic/interface change).
Isolated input owner writes TWO NEW PATHS ONLY:
tests/primops/fixtures/OpaqueRefVoid.hs (exact original
UNMARKED source 952B sha b6c116da...) +
tests/primops/fixtures/OpaqueRefVoidNativeMain.hs
(original unmarked NativeMain importing OpaqueRefVoid;
182B sha 5b0b4f01aeb8df7a8673c479b2a7bb5619d7836
f488b8c208e366c13bcd98c56; corrects root clerical 188B,
original byte copy unchanged). Producer: -O1 -fno-full-laziness +
source OPAQUE -> JSTG 15054B ca3bdd45...; native/JVM107
differential already accepted (root qualified logs
/tmp/known-ref-void-root-unmarked*). OWNER: input owner
copy+commit after this freeze; NO reruns, NO old-fixture/
oracle/Makefile edits. Muse retains shared integration/
registration/metadata. Exact bytes/sha verified at
dispatch/integration. UNCHANGED: criteria, oracles. No
push/heavy gate.

## Scope 2026-10-12 (MD5 provider bridge; PROPOSED, adoption after delta verdict + pin)

Provider research FEASIBLE (172s<300): BC 1.83 public
encoded-state API can reconstruct each call from the raw
88B C ctx and serialize back, no handles/globalMap. All
MD5 algorithm/padding/compression stays established BC;
adapter only ABI encoding + memcpy buffer preservation +
count serialization. Official MD5Digest/GeneralDigest/
CryptoServicePurpose source + MIT license verified by
reader. BC encoding is version-specific: explicit pin to
tag commit
d4cc9614fc849e840ffdc7941f4a2941131d0c9c
REQUIRED; raw C ctx/stale buffer/copy fork/full zeroing
semantics cannot drop. PROSPECTIVE OWNERSHIP: one
isolated writer owns ONE NEW RTS adapter file + ONE NEW
test file (exact paths frozen at adoption);
COORDINATOR-ONLY: versioned 3 MD5 symbol rows, foreign-op
allowlist, Loader entry, declared BC dependency + pin,
driver wiring. Milestone: MD5/Fingerprint port allowing
the next Hello link. NOT ADOPTED: no implementation/
download/dependency activation until delta verdict +
pin; no opaqueCtx waiver; no general FFI/SDK repair.
UNCHANGED: criteria, oracles. No push/heavy gate.

## Scope revision 2026-10-12 (MD5 provider bridge ADOPTED with aliases; no criteria change)

Independent fresh review ACCEPTS source feasibility; the
freeze HOLD is lifted by the alias requirements below.
Stateless each-call raw 88B ctx import/export; no
handles/attachments/globalMap. Init writes first 24
only; Update publishes TOTAL count BEFORE input reads,
mirrors native C copy/block boundaries/stale buffer,
exports chaining after EACH completed block BEFORE later
alias reads; Final writes 16 then zeros 88. REQUIRED
alias regressions: Init; Update(ctx,ctx+16,8) hashes NEW
count; alloc 152/ctx@64/input@0/len 88 later 24B tail
sees NEW chain/count; Final(ctx+16,ctx) output zeros;
Final(ctx+80,ctx) first 8 zeros, last 8 digest survives.
No blanket alias ban / whole-input snapshot. Checked
spans/live owners/bounded temps/plain accesses;
same-context concurrent mutation is C-undefined (no
invented atomicity); separate ctx independent; errno
unchanged. Admit ONLY 3 pinned ccall unsafe static
function exact reps; Transform refused. FROZEN helper
API: void init(Addr), void update(Addr,Addr,int signed
CInt), void finish(Addr output,Addr ctx). OWNER: one
isolated writer owns TWO NEW PATHS ONLY:
jvm/rts/src/ghcjvm/rts/FingerprintMd5.java +
jvm/rts/test/ghcjvm/rts/FingerprintMd5Check.java
(existing Addr/NativeSegment API, no mutable carrier
change). COORDINATOR-ONLY: versioned 3 MD5 symbol rows,
Admission/Codegen/allowlist, Loader entry, declared BC
dependency + pin, driver classpath+hash+sandbox-readable,
license record. PIN (root-verified official sidecars
repo.maven.apache.org AND repo1): BC 1.83 artifact
SHA256 82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc77
6e8a227a45d8daaafb, 8492458B; source commit
d4cc9614fc849e840ffdc7941f4a2941131d0c9c; MIT
2000-2023 retained. Declaration path: NEW
nix/bcprov-1.83.nix reusing the fetchurl idiom; upstream
JAR intact beside RTS, no shading. Fast module RTS
classpath + launcher/conformance/bundle/replay/sandbox
must include the pinned jar; no Nix provenance claim on
the direct artifact. All MD5 algorithm/padding/
compression exclusively BC API. Coordinator workplan
preserves user Makefile MM + ITA byte-identical (named
paths only, pre/post verified, no commit-all). No
opaqueCtx waiver; no general FFI/SDK repair; no C-context
weakening. No duplicate full 205 until approved batch.
Milestone: MD5 rows compile/native differential, then
next Hello link. UNCHANGED: criteria, oracles. No
push/heavy gate.

## Concurrent BASE implementation (operator-authorized 2026-10-12; no criteria change)

Operator explicitly authorizes sustained parallel BASE
implementation in BUILD, executed by coordinator Muse as
sole integrator. Six queues with genuine dependencies:
(1) foreign/devices/buffers: MD5 rows first (adopted
eac21a92), then HelloIO as each next link names its
blocker. (2) application/exceptions/stack VOID/cloning:
source-independent of (1); shares integration + heavy
slot. (3) production scheduler/event manager: BLOCKED on
slice-scope freeze (none exists); feeds actual-stdout
qualification. (4) Word bits, (5) Integer carry/wide/
sized quot-rem, (6) Float/Double/FMA small slices:
source-independent lanes on frozen PrimopFamilySpi (no
new seam); depend on coordinator serial Spec/
registration wiring; validation via focused + pinned-
Haskell native/JVM differential (heavy slot shared).
LIFTS historical non-Hello numeric holds for this
concurrent implementation ONLY; does NOT activate Goal
0013 or mark compatibility/completion. Pins/invariants/
protected oracles/resource limits remain.
BUILD operating rules: no routine new goals/packets/
review clocks/named routing/per-commit full gates.
Authors fix their slices; focused regression + actual
compiled pinned-Haskell native/JVM differential per
slice; integrate continuously; broader relevant checks
once per assembled warranted batch; after 2 same-blocker
failures STOP and diagnose. Preserve passed bound
evidence. ONE heavy compile/test at a time; heavy GHC/
FE/Java jobs need coordinated permit — acknowledge slot
use BEFORE starting; MD5 critical native proof may take
priority; Word holds a conditional <=180s native+FE
capture grant iff no MD5 oracle running. Narrow checks
within host caps. Max 6 actual writers including
integrator-if-editing; reduce under contention. User
Makefile MM + frontend ITA preserved byte-identical
(named paths, pre/post verified, no commit-all). No push.
ACTIVE OWNERSHIP (coordinator Muse: sole integrator +
shared Spec/registration/Codegen ABI/dispatch/metadata/
counts/manifests; serializes those edits):
- MD5 helper: Muse-dispatched isolated writer, NEW
jvm/rts/src/ghcjvm/rts/FingerprintMd5.java + NEW
jvm/rts/test/ghcjvm/rts/FingerprintMd5Check.java only
(identity/WT announced at dispatch). Coordinator wires 3
rows + classpaths + Nix dep + driver.
- L4 Word: /root/base_word_bit_writer (WT
jvm-ghc-wt-0024-base-word-bits, kept through fixes):
WordFamily.java, primops/families/word.json, NEW
WordBitOps.java if needed, WordBitOpsCheck.java,
WordBitSlice*.hs fixtures only. Selected 10 small rows:
popCnt8#/16#/32#/popCnt#/clz#/ctz#/byteSwap16#/32#/
byteSwap#/bitReverse# (all 1WORD->1WORD pending
verified Spec).
- L5 Integer: /root/base_integer_writer (WT
jvm-ghc-wt-0024-base-integer-wide): IntFamily.java +
SizedFamily.java, int.json + sized.json, NEW
IntegerArithmetic.java + IntegerArithmeticCheck.java +
IntegerArithmeticSlice*.hs only. Selecting small
carry/quotRem slice.
- L6 Float: /root/base_float_writer (WT
jvm-ghc-wt-0024-base-float-fma): FloatFamily.java +
DoubleFamily.java, float.json + double.json, NEW
FloatingPointOps.java + FloatingPointOpsCheck.java +
FloatingFmaSlice*.hs only. Selecting small FMA slice.
Lane rules: no shared Spec/Codegen/registration/
EmitterSupport edits; no oracle expected modifications;
report exact rows/reps for coordinator serial wiring;
new wide helper/family needs first-report. Integrator
does NOT duplicate lanes 4-6.
NEXT RUNNABLES: MD5 helper slice -> coordinator 3-row +
classpath wiring -> MD5 rows compile/native differential
-> next Hello link; numerics -> coordinator wiring ->
focused + differential per lane; scheduler slice
scoping; native MD5 oracle capture once (libiconv -L +
sandbox read allow; heavy slot by permit). No duplicate
full 205 until approved batch.
TIMING LEDGER (criterion-12 clocks; tallies update as
slices land): T0 2026-10-12T11:56:54Z concurrent ack.
No agent-count speedup inference. UNCHANGED: criteria,
oracles. No push/heavy gate.

## BASE shared Spec requests + slot protocol (2026-10-12; no criteria change)

Shared Spec request queue (20 new ops, all plain
emitters / control false / parks false; lanes own
family claims, coordinator wires Spec/registration
serially as READY tips arrive):
- Word 10: popCnt8#/16#/32#/popCnt#/clz#/ctz#/
byteSwap16#/32#/byteSwap#/bitReverse#, all WORD->WORD
unary (pending verified Spec at request time).
- Integer 6: addIntC#/subIntC# INT,INT->INT,INT;
quotRemInt8#/Word8#/Int16#/Word16# sameNarrow,Narrow->
sameNarrow,Narrow.
- Float 4: fmaddFloat#/fmsubFloat# (FLOATx3->FLOAT),
fmaddDouble#/fmsubDouble# (DOUBLEx3->DOUBLE).
NATIVE FMA COMPARISON CONTRACT (fixed before execution):
exact finite/zeros/subnormal/inf bits; NaN only
result!=itself, no invented payload guarantee. Pin
semantics verified source (root-provided).
SHARED SLOT PROTOCOL: Word native GHC+FE capture leased
11:59:01Z-12:05:01Z (root closes early on cleanup); no
overlapping heavy MD5native/Hello/fullmodule from this
side. Narrow direct-Java jobs 512m max 2 slots.
Integrator heavy jobs (MD5 oracle capture, full 205)
run ONLY by explicit permit with prior acknowledgment.
UNCHANGED: criteria, oracles. No push/heavy gate.

## Evidence 2026-10-12 (ka5 MD5 clear + S3/first continuations; no criteria change)

TIMING (root figures, existing T0): T0 11:56:54Z -> first-batch
qualification 22:17:57Z = 37263s; 3 slices/20 primops = 0.290
slices/hr / 1.932 primops/hr over THAT window incl capacity gap +
integration wait (not project-wide, no speedup claim). S2 quals ALL
PASS (Word144 0570b54c, Int28x2 891c63cc, Float64 0c83bf78;
snapshot compiler98292ecc/RTS464df192/Test4c5091db): six actual
slices / 33 numeric primops, source-pin/profile-bound only.
MD5 native 1231 PASS carries (expect 34bb8465; exec 22:36:47Z
within cap, admin close 22:38:41Z late 36s, no revive).
ka5 (HEAD 750a8603 jars, same 205 docs, lease state/leases/ka5.json,
OUTROOT /tmp/ka5-hello-md5): compile exit 0 wall 18.3s jar
4854266B (compiler c213e8d6, rts 74809838, cleanup proven);
link --io exit 3 wall 1.8s. MD5 REFUSAL GONE: Fingerprint
manifest 25 bindings (5 addr/12 function/1 caf/7 static), ZERO
refused (was $wfingerprintData/MD5Init at ka4). FIRST refusal
now: GHC.Internal.Exception.errorCallWithCallStackException /
zero-width argument in unknown/surplus application not lowered
(void arity, ADR pending). Run skipped (link gate red).
Wiring stack (temp-index, delta-verified): 0aaf7a23 S1-20,
681d6f7e/fcfa3643/8355a98a S2-13, d02174ed MD5 helper+BC cp,
673a853b v4 3-symbol Admission/Codegen/Loader + 9 fixtures
(CompilerAbiCheck 1343/1343; checkcast mutation-proven at
Loader verify), 164431c3 S3 word-brev + 3 Specs, d08574da
regen 435 (names/specs/tables, check_primops PASS), d51fd551
ADR 0021 + v4 table (exact md5.h:6-14/Fingerprint.hs:111-116
bindings; v3 bytes frozen), 750a8603 BC in fast/nix compile
(RTS jar carries FingerprintMd5). S3 program leg: FE->compile
->link->run reproduces native corpus byte-equal (72 lines
943c980b; jsonschema validator unavailable offline, Reader
exactKeys still enforced). Wave-2: file handoff primary
(synthesis bodies unreadable 2/2 waves, lane work recovered
via /tmp + retained WTs): sched-io e0526d0f (synthetic label
MODIFIED per root verdict; repair lane done, report on disk),
scout arity verdicts + stack note, critic 4 P1s -> event
writer. Live writers (5+me, ceiling): word DONE (integrated),
int-carry READY (2304 cases, native dac79d6a, pending my
3 Specs + regen 438 + --haskell run), float-conv, sched-repair
(green, pending report read + Main-attach serialization),
event-repair. NEXT: void-arity app slice (Arr.fill unknown-
single-VOID, root-authorized, frozen ABI) when capacity frees;
BEFORE it: int-carry integration + pending report reads.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (S5 single-VOID + ka6 + approved batch; no criteria change)

S5 (10d91d6c): known [LIFTED] call + single zero-width surplus lowers
through the marker-only void frame (ka5's withFrozenCallStack +
realWorld# shape). KnownOversatVoidCheck 66 (formal-1 saturates+runs
with (0,0,1) descriptor, formal-2 (0,1,2) leaves arityLeft-1 pap,
non-tail saturates on marker, control42 retained, boundaries tail 2/1
case 4/3); CompilerAbiCheck 1353 (FC-1/CF-1/FC-2/FC-5/FC-6/S1-VK puE/guE
admitted+linked, entry/u/mvE/thE refused, CS1-10 +puE/guE); s2b
golden ZUser rows mechanical (all other rows byte-identical).
ka6 (tip 81a3eceb jars compiler 886e48e6/rts 74809838, same 205 docs,
lease state/leases/ka6.json, OUTROOT /tmp/ka6-hello-delta): compile
exit 0 wall 8.5s jar 4895734B, errorCall refusal GONE (0 mentions);
link --io exit 3 wall 0.8s on the NEXT shape:
Backtrace.collectExceptionAnnotation1 tail-calls unknown local ds
with [LIFTED sat, Prim.void#] = unknown REF+VOID (genericApply
mixed, still refused by design). S6 early design received (exact
2-arg unknown/local ref target + ref + zero-width: return frame,
reserve(0,1)+voidFrame, Apply.applyRef, ireturn; no LIFTED-result
guard; pushApplyFrames unchanged); final verdict pending, Codegen
edit queued (Muse). REF+VOID genuine-Haskell fixture author
dispatched (dynamic/PAP/thunk).
Batch integrated (temp-index, Root-verdict-gated): carry files
640c7f97 + Specs 81a3eceb (438 digest 73a0f9f0; direct/registered/
--haskell 36/36 O0+O1 byte-identical dac79d6a); app test-only
53f8998d (ErrorCallVoidCheck 6/6 on tip; Root S5 JVM leg 8/8
00c91077); float files 829239e1 + Specs d3df593e (442 digest
1a45f8f9; 4 emitters/64 edges; --haskell 59/59 +5 UNDEF agree);
pdep files 5bb55e9d (coordinator 1-comment javadoc fix, byte-proven)
+ Specs 035415ea (444 digest c296a25e; 26442 cases; --program 66/66
d5e8bca5); event RTS a554f444 (credit-lock correction PASS, 31/31
inspected, no suite repeat; RTS rebuild clean). Tip gates green:
ABI 1371, void 66, carry/float/pdep/app checks PASS. Inventory:
names=specs=444; s2b registers +3+4+2 names (36 pre-existing extras
+ 5 md5 fixtures remain other-owned).
Writers (3+me): timesword2 + refvoid-fixtures + quotremword2 running;
mayoflo returned (Root reviewing, no Hello gate); narrow-pdep queued
post-pdep; continuations + sched held for explicit source verdicts
(sched schema f123a87a + sandbox 49B e02b5da8 legs done by Root).
Schema env fixed: Nix py3.12 set + typing_extensions (no 3.14 paths).
Makefile MM + frontend_reuse intent-to-add preserved byte-exact;
15dfdc62 Makefile sweep repaired as 10d91d6c (5 files).
UNCHANGED: criteria, oracles. No push.

## Wave dispatched 2026-10-13 (sized-quotrem + word-add2; no criteria change)

Freed slots (timesword2, refvoid-fixtures returned; narrow-pdep
returned with /tmp/NARROWPDEP-REPORT.md, 6 narrow pdep/pext ops,
WordFamily additive-only) refilled with 2 file-disjoint writers
(base 1c0716ae, isolated WTs, distinct /tmp OUTROOTs, frozen SPI,
new-files-only except additive family edits, coordinator wires
Spec/registration serially): (A) sized-quotrem (SizedFamily.java,
8/16-bit quot/rem/quotRem Int+Word; Specs wired 9 rows, author
reports missing singles) + NEW SizedQuotRemCheck + fixtures;
(B) word-add2 (WordArithmeticFamily.java additive, WordAdd2Op
claimed but unwired/unemitted) + NEW WordAdd2Check + fixtures.
Each: focused check + pinned-Haskell native/JVM differential,
narrow Java <=1g, native+FE capture <=180s with slot ack, no
Hello/full gate/push/oracle edits. Preserved: quotremword2
(active, pending integration), mayoflo (Root review), S6 (Muse).
WordFamily closed until narrow-pdep integrates (serialize same
file). Queued follow-ups: sized narrow# (6 ops, claimed only),
double2Int# acceptance, sized 32-bit division.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (S6 + ka7 + Wave-3/4 integrations; no criteria change)

S6 committed 46758841 (Codegen 40-line exact unknown REF+VOID branch,
KnownOversatVoidCheck 108 with formal-3 captured-PAP + distinct
saved-lane probes, CompilerAbiCheck 1371, FAct.u golden migration,
s2b Root accounting: 36 accepted names + 9 v4 MD5 fixtures explicit,
394 golden rows byte-exact, 9/9 green; RefVoidField fixtures in-repo).
Field proof /tmp/s6-shrunk: O0 Box-field f + O1 worker ww applied to
[x, void#] in case position; native 5edf71a3 O0/O1 byte-identical
incl counter 6, stderr empty. Generated-JVM execution/counter leg
PENDING (labeled in commit).
ka7 (lease state/leases/ka7.json, OUTROOT /tmp/ka7-hello-delta, tip
46758841 jars compiler ff5d75f8/rts 4625fb49): compile exit 0 wall
10.0s jar 4907126B; link --io exit 3 wall 1.4s. S6 VERIFIED
end-to-end: collectExceptionAnnotation1 refusal GONE (0 mentions).
NEXT blocker: Backtrace.$wcollectBacktraces' -> primcall
stg_cloneMyStack# (site: Backtrace.jstg.json $wcollectBacktraces'
case scrutinee, op {k primcall, label stg_cloneMyStackzh}, args
[void#], result [unlifted]; refused at Admission prim-call
feature). Run skipped (link gate red). Cleanup proven both steps.
Wave-3 close-out (both impl premises stale, acceptance kept):
c359f354 sized quotrem 8/16 acceptance (134960 direct cases,
120-row f07b8de4, Root schema+sandbox qualified) incl
author-specified fail-closed CLI (exact modes, exit 2 verified);
79a4d15b plusWord2# acceptance (828 cases, 30-row 835b179a, Root
sandbox qualified, CLI already fail-closed); ff08a81c refvoid
fixtures (Dyn/Thunk genuine O0 sites, Pap join control; report
labels corrected per review). Lesson: verify emitter/spec/coverage
at all four levels (vendor+live+s2b+checks) before dispatch; name
greps alone re-staled twice (addWord2 vs plusWord2#, sized() helper).
Wave-4 live: regsuite-writer/57 (fed S6 fixtures/checks + sized CLI
contract), doubleconv/58 RETURNED (3 new files, needs coordinator
review+integration), narrowconv/59 (verified: 6 narrow emitters live
+ specs 196-201 + zero coverage). Active writers: 57 + 59 + Muse.
Stack-clone lane NOT dispatched: needs slice-scope freeze first
(Stack# representation, clone fidelity on the explicit stack,
backtrace-consumer scope; no ordinary-CFFI treatment per
INV-FFI-003; retained CONT work to survey). Queued behind Root
verdict/mini-ADR, not behind capacity.
Branch incident 2026-10-13: first S6 landing attempt wrote an
empty-tree commit (per-shell $$ temp-index pitfall); repaired to
46758841 with guarded ref updates, verified 7-file +422/-18, no
Makefile in commit; MM Makefile staged hunk + ITA frontend_reuse
preserved byte-exact throughout (Root confirmed).
UNCHANGED: criteria, oracles. No push.

## Base inventory connection 2026-10-13 (table a83af73c at 46758841)

765 rows / 762 names / 444 implemented / 318 missing names (321 rows
= 291 scalar + 30 unexpanded SIMD). Counts claim no qualification
rate. Post-46758841 commits add no names (acceptance only).
Implemented AND compiled-Haskell qualified (native/JVM retained):
carry 36 dac79d6a; float-conv 59+5UNDEF; pdep64 66 d5e8bca5;
narrow-pdep 846 b10eff7b (pending integration); FMA/word-bits/int
via S2 quals (Word144 0570b54c, Int28x2 891c63cc, Float64 0c83bf78)
+ S3 bitrev 72 943c980b; sized-quotrem8/16 120 f07b8de4; plusWord2
30 835b179a; MD5 native 1231 34bb8465; S6 field native 5edf71a3
(JVM leg pending). Implemented, qualification PENDING: double2Int/
sqrtDouble (58 returned, coordinator review next); narrow6 (59
running); narrow-pdep integration (Muse: 6 Specs + regen + 846 +
FE program + sandbox); quotrem/timesword2/mayoflo (verdicts PASS,
Muse serial wiring). Missing-block leaders: Addr# 110, Byte Arrays
31, SIMD 30 (unexpanded, out), Double# 21, Float# 20, Prefetch 16,
Word# 15, Compact 11, Concurrency 10. Next runnable owners: S6 JVM
leg (Muse/Root), doubleconv review (Muse), startup Main fix
(Muse, coordinator-owned, isolated), narrow-pdep + verdicts (Muse
serial), suite Make wiring (Muse on 57 return), stack-clone scope
(Root verdict then lane).
Suite integrated 4e9d7385: tests/primops/reg_suite.py + docs + 11
reg_cases manifests (9 author + sizedquotrem/wordadd2 at
integration). Coordinator deltas disclosed in commit (native
stderr capture, app-void accuracy). Small-first green: --list
11/11, narrow pass w/ heavy skip, exit codes 0/1/2, temp clean
(marked --no-sandbox: sandbox-exec denied in this shell).
Runnable now: make regsuite-list/narrow/family/case/heavy (wired +
tested in worktree; history commit follows pre-existing MM hunk
landing, preserved exactly).
Contract reviews landed: STACKCLONE-CONTRACT (0bc928b7: [VOID]->
[UNLIFTED] cold clone, pinned Cmm/C sources, decoder explicitly
out) -> stackclone-slice/60 dispatched (NEW StackClone RTS helper
+ probes 1-5 check + fixtures; Admission/Codegen/Fiber wiring
stays coordinator-owned; dashboard paths excluded). DOUBLECONV
PASS (29 exact + 4 NaN + 5 UNDEF; CLI exact-mode fix requested
from author, no recapture; Root closes schema/sandbox after fix).
Dashboard data/UI = Root's 2 isolated writers (paths
scripts/project_dashboard/** + tests/dashboard/** reserved, no
heavy). Writers: 59 + 60 + Muse + Root2 = 5 of 6; no heavy job.
Integrated 83f23bd0 narrowconv (16482 direct, 354-row 8df1dc10
byte-equal O0+O1, fail-closed CLI; coordinator-reviewed) +
b9fc4a3f doubleconv (Root PASS; 38-row 33DEF+5UNDEF, author CLI
fix applied+verified, DIGESTS chain ok; schema/sandbox pending
Root) + 470373b2 suite manifests (13 cases; doubleconv declares
5 UNDEF indices). Writers now: 60 + Muse + Root2 = 4 of 6.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (startup fixes + CCS qualification + FPEXACT-001; no criteria change)

Startup attach 0405e688 (MainAttach 26 + StartupEvents 14 +
SchedIoExample 16, ABI 1402, s2b OK) + containment cb91465a/1b7fbb34
(concurrent drains, fail-closed ulimit 256, 4096 backstop, metDeadline,
exit-0: 29 green; Root PASS) + NioWait rollback 3fb8b729 (failed
constructor closes acquired channels). Correction review
92915550...: child fixes PASS; 3fb8b729 rollback HOLD (closeQuietly
catches only IOException, unchecked cleanup can replace primary/skip
closes; discriminating probe owed). Narrow repair 2dcd2558 already
landed post-snapshot: catch-union + closeInto (primary by identity,
every close attempted, suppressed appended) + ChannelOpener seam +
11 scripted-channel probes (failing-first 4 red observed, then 25
green exit 0). HOLD answer ready for narrow-delta re-review only.
CCS Root sandbox qualification PASS (632ca61e...: native+JVM O0/O1,
stdout 1 LF, stderr 0, cleanup true; 23 checks carried; regsuite
case/receipt to follow when convenient; no binary-chain claim).
FPEXACT-001 (/tmp/FPEXACT-ZERO-ROOT-REVIEW.md 3bc33196...): pinned
primops requires decodeDouble_2Int# sign -1 or 1 (no zero clause);
pinned native zero branch never writes man_sign (StgPrimFloat.c
154-158) and Cmm loads stale storage (indices 92/96 garbage,
O0/O1 disagree, constraint violated); pinned JS backend chooses raw
sign (+0 -> (1,0,0,0), -0 -> (-1,0,0,0)). TARGET DECISION: JVM keeps
the JS-corroborated raw-sign behavior for all seven fp-exact
implementations; P6 stays 170 exact + 2 exact failures + 24
observation-only (not 194 exact); zero is NOT UNDEF; separate
full-tuple JVM target-contract checks to be added; native programs,
outputs, comparisons unchanged; no native-qualification/goal-acceptance
claim. Other six ops progress under unchanged policies.
UNCHANGED: criteria, oracles. No push.

## Wave dispatched 2026-10-13 (float/double math exp+trig+hyperbolic; no criteria change)

Root diagnosis: 34 scalar rows beyond pending 7 (10 exp/expM1/log/
log1p/power incl **## + powerFloat#, 12 trig, 12 hyperbolic).
Coordinator verified all four layers pre-dispatch: vendor declares
all 34 (32 unary Double#/Float#->same, 2 binary powers; powerDouble#
does not exist, Double power is **## DoublePowerOp); zero claims in
primops/families/*.json; zero emitters in FloatFamily/DoubleFamily;
zero Specs in Primops.java + zero names in implemented-names.txt.
Dispatched 3 isolated new-file-only authors (leases
state/leases/0024-math-{exp,trig,hyp}.json, OUTROOTs
/tmp/math-{exp,trig,hyp}-own, frozen SPI): helper + Check + slice/
NativeMain each; shared family/json/Spec/regen/s2b wiring stays
coordinator-owned. No FE program builds by authors (coordinator runs
post-wiring Haskell legs, serializing the heavy permit; Hello
prioritized). Exact edge/differential evidence required; numerical
mismatches reported verbatim, no tolerance invented, no oracle
weakening. Writers: Muse + 2 Hello (libdw-disabled, s6jvmleg) + 3
math = 6 of 6. Root has no writers; read-only reviews finished.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (trig staged, libdw PASS + correction; no criteria change)

Trig author returned complete (/tmp/MATH-TRIG-REPORT.md): 12 unary
emitters (Math mapping, float f2d/d2f double-round documented),
mattrig.json, TrigCheck 4 modes, 2380-line exact-bit native corpus
O0==O1 b719b949, failing-first red, 6444x2 direct green. All 5 file
hashes verified against the report. Differential: 208/2380 mismatch,
all finite same-sign 1-2 ulp (NaN/inf/zero/subnormal clean), every
row verbatim in the report. STAGED, wiring HELD for a target
numerical-policy decision (FPEXACT-001 pattern; no tolerance invented
here). Exp/hyp authors still running.
Libdw helper Root review PASS (98772169..., 4 files, 36 inputs
unchanged; no semantic blocker) + native sandbox qualification
(9afdc263...: O0/O1 8f27133a, stderr empty, cleanup true). Retained
author for one requested test correction (worker catch misses Error,
fiber.threads false-pass); ka9 strict-link refusal carried as the
real reproducer (not missing-class red). Coordinator wiring (six
rows/addresses/profile) + compiled slice + next Hello link runs after
the correction; weak/finalizer requirements preserved.
Nio comment dbad5e58 (no universal no-fail guarantee).
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (quotrem landed, math wave staged, libdw corrected; no criteria change)

quotremword2 55a1a893 (1 Spec, 459, ABI 1416, 44-row FE leg
8095d771 byte-identical): post-wiring Loader refusal of explicit
ArithmeticException construction fixed by admitting the class to
JAVA_ALLOWLIST + profile in lockstep (established fault carrier;
reviewed messages kept); profile==AbiReport verified manually.
All 3 math authors complete and hash-verified: exp (5/5, O0==O1
c67c2feb, 16/1060 verbatim), trig (5/5, b719b949, 208/2380),
hyp (5/5, 306d4692, 439 rows). All STAGED pending a target
numerical-policy decision (FPEXACT pattern); zero wiring, zero
tolerance invented. Libdw test correction applied by retained
author (worker catch Throwable + class/message, assertions intact,
report amended); helper ready for coordinator six-row/address/
profile wiring + slice + next Hello link (weak/finalizer preserved).
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (ka10 libdw cleared, cascade to weak; no criteria change)

ka10 (/tmp/ka10-hello-libdw, snapshots compiler 1b87a82e + rts
d437a552 at 22b1eff4, same 205 docs): compile exit 0 (6.9s,
cleanup proven), link exit 3 (0.6s, cleanup proven).
libdwPoolTake refusal GONE (0 libdw mentions in every ka10 log);
cascade moved to `primop mkWeakNoFinalizer# is not supported` in
GHC.Internal.ForeignPtr.$winsertCFinalizer — the preserved weak/
finalizer downstream dependency, not a libdw residual. Run skipped
(link gate red). Lease state/leases/ka10.json closed.
S6 sandbox qualification PASS carried (0e8879eb...: O1 kernel
exact 19B 5edf71a3, pre-S6 overlay exit 1, CLI pins; O0 full-loop/
full-Haskell-IO/production waits remain unqualified, Java rendering
explicit). CCS+S6 regsuite cases/receipts owed once, no packet.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (exp repair measured; no criteria change)

Exp repair complete per fa60e912 (retained author, disjoint files):
raw-word pow guards (+1 non-sNaN -> 1; -1 infinite-exp -> 1) +
quiet-NaN pass-through for log/log1p, inline in the 6 emitters, no
shared SPI/FFI/StrictMath/trig change, alias layouts kept. Extended
corpus 1140 rows (80 new edges); old 1060 prefix byte-identical
(c67c2feb). Residual MEASURED 4/1140, all retained 1-ulp rows
(verbatim in report); zero mismatches in new rows. 212 precision
findings stay open; no tolerance/normalization. Exp stays STAGED
with trig/hyp pending the target numerical-policy decision.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (static labels + slice boundary; no criteria change)

Static-constructor label support committed (Linker LABEL flavor +
staticDef/manifest arms; SelfCheck 3 rows; helper bytes untouched):
real top-level FunPtr bindings lower to token values. Closed
206-doc slice compile exit 0, zero libdw diagnostics. Slice-program
link pins general gates: first refusal \$fMonadIO1 unknown-apply
(weak family behind it); the 8f27133a run comparison awaits those
families, not libdw work. Hyp repair guidance 6d82809e forwarded
to the retained author (fdlibm-referenced branches; audit +
guards first, formula tuning per guidance).
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (hyp repair collected; no criteria change)

Hyp repair complete per /tmp/MATH-HYP-REPORT.md (retained author,
isolated worktree, exactly 5 new files, no strays): PHASE1 audit
reproduces Root 234/49/74/82 (other=0); bounded piecewise inverse
repairs in HypFamily only (guards + T/L + log1p middles + large
log+ln2, RAW integer classification, alias-safe); corpus 3048 rows
(old 2304 prefix byte-identical, O0==O1); residual MEASURED 44/3048
all finite 1ULP verbatim (35 direct + 9 inverse); false atanh
ratio-overflow claim retracted in source + report. mathyp.json hash
unchanged (da3f79fb). Hyp stays STAGED with exp/trig: 12-Spec
wiring is coordinator-owned; 44-row numerical policy is an open
coordinator/ADR decision (no tolerance invented here).
UNCHANGED: criteria, oracles. No push.

## Weak/finalizer scope reconciliation (once, 2026-10-13; implements Root edb1e511)

ka10 cascade (`mkWeakNoFinalizer# is not supported` in
$winsertCFinalizer; all five rows absent, no production Weak/HRP)
requires genuine semantic weak support. Admission-only staging is
progress, not completion. No JavaWeakReference-only ephemeron, no immortal retention, no branch pruning.

OWNERSHIP. Coordinator (Muse) owns: 5 Spec rows + family JSON +
registration/Admission/Codegen/Handler, Loader/profile/root wiring,
Scheduler.handshake running-fiber + TRACE publication, batch-root +
finalizer-exception-handler root ($wrunFinalizerBatch policy per
Finalize.hs:38-65), BLOCK/ResumePoint pass entry, staged safe-ccall
GC rows, shared manifests, all integration, Hello link/run. Isolated
authors own disjoint new files only: (A) queue2 VOID helper +
fixtures for the unknown-apply sole-VOID refusal ($fMonadIO1,
$wrunFinalizerBatch admission); Codegen/Admission wiring stays
coordinator; (B) weak state/helper/edge visitors (Weak registry +
5 helpers, RootSnapshot, fixed-point trace port of SemanticPass
d01fd828 + DeadlockPass joint iteration 92d70ca4, typed semantic
roots, focused checks); (C) native/Haskell weak test preparation
(WeakKeyLive/WeakKeyDeadCycle/WeakChain sources, resurrection-order
discriminating witness, action-handler-failure cases, ForeignPtr/C
order-env-backing cases; pinned GHC 9.14 oracle evidence). ADR0019
is PRESERVED as-is; the MarkWeak.c:198-218 rerun-after-resurrection
order is recorded as a source-backed correction candidate pending
the discriminating native/JVM witness (no silent ADR edit).

FROZEN SEAM (fixed before dependent writers; changes need an explicit
coordinator revision, never a silent author edit):
- Helpers (new ghcjvm.rts.Weak, existing-SPI shape `static int
  h(Fiber,...)`, Abi status in return, results in f.w/f.r, no tuples):
  mk(Fiber,key,value,action)->r[0]=weak wrapper, RETURN;
  mkNoFinalizer(Fiber,key,value)->r[0]=weak wrapper, RETURN;
  addC(Fiber,fp,ptr,flag,env,weak)->w[0]=1 attached/0 dead, RETURN;
  deRef(Fiber,weak)->w[0]=1+value/0+dummy, RETURN;
  finalizeExplicit(Fiber,weak)->w[0]=1+action/0+dummy, RETURN.
  Object lanes validate kinds (pointer levity P; Weak# UNLIFTED
  wrapper; wrong kind fails closed). Never enter/evaluate
  key/value/action at creation (PrimOps.cmm:794-943).
- Flags/dummies: one volatile LIVE->DEAD CAS, acquire reads, one
  pass/explicit winner (ADR0019 S5); addC serializes against claim
  (0 dead else prepend newest-first, return 1); explicit finalize
  marks DEAD before synchronous C calls; flag 0 may mean
  live-without-action; dead deRef/finalize return the canonical
  dummy defined once in Weak.java (no Just-null, no eager clear).
- Threshold bounce (REV2 2026-10-13 per Root WEAK-SEAM-BOUNCE
  43b7444d; supersedes REV wording; contract was incomplete, no
  impl defect alleged):
  1. BEFORE any helper may yield, the coordinator-owned WeakHandler
  materializes every post-call live local via the existing return
  frame (non-tail; tail uses the caller frame), installs a
  completed-operation ResumePoint into f.next, and establishes
  result-lane/live-register extent. Resume is AFTER the weak op and
  never re-invokes the helper. Frame-reserve failure faults before
  weak mutation. ContinueResume-supported with caveats: the marker
  advertises wordArgs=0/refArgs=1 — preserve deref/finalize w[0],
  never infer result shape from the marker; word-only addC clears
  unused refs; an issuing FUNCTION is not a ResumePoint
  (Dispatcher.hasResumeNext:169-180). Java frames/locals never
  supply trace roots.
  2. Each helper validates, performs the operation exactly once,
  writes its complete results (including ignored dummy lanes),
  THEN publishes/coalesces the pending request and chooses RETURN
  or YIELD. No successful mutation is retried merely because a
  pass is requested; no partial result becomes traceable. Dummy is
  non-null and a classified leaf/recognized RTS value (no generic
  Object default); flag0 is ignored dummy including live-no-action
  finalize; Java-null guest-pointer operands are rejected; no
  dummy under flag1, no Just-null window.
  3. The owner scheduler recognizes the pending request before
  ordinary YIELD requeue/resume and parks/records the caller at
  the existing BLOCK/ResumePoint boundary. Pending caller, result
  registers, continuation, and in-flight completion are true roots
  through pass and completion; registry stays physical/nonsemantic.
  Only a completed successful pass resumes the stored continuation;
  abort preserves state and follows bounded incident/fault policy
  with zero transitions, never reissuing mk. Own threshold T: T
  returns without request for >T policy, T+1 creates once/requests/
  yields; crossings coalesce; the request is serviced even with an
  empty runq; the removed caller is retained. No inline trace, no
  replay, no continuation executing while the request is unserviced.
  Required focused tests (coordinator-owned): compiled-Haskell
  tail/non-tail mk crossing (1 operation / 1 Weak identity / frame
  push-pop; post-call key + unrelated local rooted; resume AFTER
  helper; stale-f.next and missing-saved-root mutants must fail;
  current-off-runq; --check-live-extent); mixed flags/refs through
  a pending pass (flag1 value/action, flag0 dummy, w[0] survives
  marker/frame, double-finalize/pass-explicit once, word-only addC
  no stale ref, abort/inbox/async no replay); T/T+1 + coalesce +
  empty-runq + snapshot/work-cap-failure zero-transition arms;
  unknown kind/field/dummy rejection pre-transition. Paired with
  unchanged WeakKeyLive/WeakKeyDeadCycle/WeakChain native/JVM cases.
  Relay: final seam recorded here before lane-B delivery. Lane B
  commits nothing (isolated, no commit authority); its
  YIELD-protocol surface is conformed by the coordinator at
  integration (handler + tests). Authors retained on state/visitor
  scope. Single-cap-first is implementation order, not a redefined
  outcome.
- Root snapshot (frozen contents; unknown fields fail closed):
  current/runq/external-waker/reachable-ThreadId fibers (r[], live
  rs[]/SavedSegment, next/resume, async/STM/native completion; no
  retained live-array view); StablePtr until free; CAF cells; linked
  static/nullary/generated statics/RTS roots (durable, published);
  marked Con/ConN/Pap/Thunk/MutVar/HsArray/TVar/MVar/ApStack/
  FrameSnap/HsException/RaiseClosure payloads; ByteArray/Addr/
  NativeSegment leaf/key + backing-owner edges; inbox/throwTo/
  ingress/native payloads until use; Scheduler.registry/StableName
  tables/AsyncHarness ADMIN_ONLY; sparks weak; THUNK INDIRECTION
  followed without entering (GCAux.c:33-126); registry physically
  retains active key/value/action/C-list as NON-semantic storage.
- C scope: both distinct nonzero PURE library-lifetime LibdwDisabled
  tokens callable through callPoolRelease/callBacktraceFree, flag0
  exact one-pointer shape, ignored ptr/unchanged errno; unknown/
  data/env shapes refused, never arbitrary-fp no-op. General C FFI
  (descriptors/allowlist/lifetimes/classification) stays out.
- Producer Spec shapes (coordinator): MkWeak P,P,LIFTED,VOID ->
  VOID,UNLIFTED; MkWeakNoFinalizer P,P,VOID -> VOID,UNLIFTED;
  AddCFinalizer ADDR,ADDR,INT,ADDR,UNLIFTED,VOID -> VOID,INT;
  DeRefWeak UNLIFTED,VOID -> VOID,INT,P; FinalizeWeak UNLIFTED,VOID
  -> VOID,INT,LIFTED. Weak pointer checks added; VOID slot-free.

MILESTONES. First honest runnable: compiled Haskell Main --io with
live primitive key across GC => Just, dropped key/value back-cycle
=> Nothing, one real unmasked RTS-fiber Haskell finalizer, repeat
explicit finalize no-op. Then actual ForeignPtr insertion/
finalization with callable no-libdw tokens, then unchanged-205 Hello
link/stdout (owner: coordinator; dependency: weak family + queue2
VOID repair + batch/handler roots; numeric STAGED slices excluded).
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (hyp repair review accepted, bounce REV2, word phase 1; no criteria change)

Hyp repair review 44f984ee (9480B): no consequential repair defect;
old-prefix 439 -> 23, full 3048 all 44 finite 1ULP, zero value-class
failures, inputs/seeds unchanged, no tolerance/normalization. HOLD
stands on exact-native admission (criteria 9-10) and the Haskell JVM
leg (--registered/--haskell post-wiring, actual program jar). One
minor comment wording fix at HypFamily:37 (guard-result lanes); the
Hyp author is re-retained at integration for that + post-wiring
runs. Original evidence preserved (306d4692 prefix, e0aaada8
prefail, 917f5458 stashed check).
Weak-bounce REV2 recorded above (Root 43b7444d, 6731B): 3-rule
completion-before-YIELD + ContinueResume caveats + T/T+1 + focused
test list; relayed to lane B via this record before delivery (B
commits nothing; conformance at coordinator integration).
Word-qual phase-1 author spawned (isolated, light prep only):
registered Word64/bit --program fixtures/bound inputs through
existing checks; timesWord2/mulIntMayOflo excluded (already
delivered); heavy capture gated on lane-C permit release.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (F1 Reader profile-ID enforcement landed; no criteria change)

F1 (Root LIBDW-SHARED-DELTA 128dbccb): Reader enforces profile_id +
source_profile == stable-ghc-9.14 (V2.6 unknown-name refusal before
call/label admission; typed wrong-type refusals). Failing-first red
on exactly the 5 new arms pre-fix; post-fix CompilerAbiCheck RC=0,
1451 ok (1446+5), zero FAIL. LibdwOk positive retained; 3 SDR p/s
fixtures repaired to stable IDs (dead_end semantics intact).
initial-profile gains target_defined.libdw_disabled (fixed disabled
target, no enabled variant, V2.6 refusal; native producer setting
is not the target's); v5 capability wording tightened accordingly.
Adjacent: tests/jstg_reader 1 failure is environmental (jsonschema
missing in this python; all Reader checks ok); test_rts_roots and
test_profile un-runnable here (same env gap) — substituted by
assertion inspection (no exact-keys on target_defined; oor entry
read + per-entry schema validation + runtime-constants equality on
untouched fields) plus structural mini-validation (top-level keys
identical, only additive entry, all entries schema-shape valid,
oor unchanged). test_manifest 2 fails are pre-existing stale-
manifest drift (dozens of files incl. untouched Admission/Codegen;
v5 file still missing 2 commits after landing); refresh is
governor-owned at integration.
UNCHANGED: criteria, oracles. No push.

## Note 2026-10-13 (lane-A early findings pending full report; no criteria change)

Root static review of the lane-A author tree (full bounded report
pending): (1) Queue2VoidCheck.assertRefused matches binding name +
ANY refused row across concatenated manifests, so entryTwo can mask
wrongly-admitted entryLocal/entryGlobal — must parse .link.json and
check each selected binding's own kind/refusal. (2) applyVoids takes
an unbounded int count — formal0/Thunk + Integer.MAX_VALUE overflows
the reserve totalR negative, risking Java array failure instead of
Haskell STACK_OVERFLOW — minimum fix is the honored single-VOID
contract (reject voids!=1 before mutation) or overflow-safe
count/cap validation; add safe-MAX invalid-count/no-partial-stack
probes. Disposition: lane A is a workflow child with no message
channel, so the retained A role applies these exact findings after
collection and before acceptance/wiring; no wiring until fixed.
Stage boundary stays honest (synthetic JSTG only, no Haskell/native
proof claimed).
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (word phase 1 integrated, env-gated reruns green; no criteria change)

Word-qual phase 1 collected and integrated (9 new files under
tests/primops/fixtures/word-qual/, hashes verified against
newfiles.sha256, verify_corpora.py ALL OK): 34 registered bit ops
across the 6 existing checks inventoried; bound corpora (20/24/26/
33/77+64 inputs; 200/144/72/66/196/846 retained lines); phase-2
capture plan with O0/O1 + native/JVM + program gates and stop
rules. timesWord2/mulIntMayOflo excluded (verified unregistered,
not duplicated). Heavy phase-2 capture stays gated on lane-C
permit release.
Env-gated reruns with the pinned repair (nix python3.12.14 +
PYTHONPATH from /tmp/ccs-jvm/pypp.txt, jsonschema 4.26.0,
flake.nix:106): tests/jstg_reader OK (validator agreement arm
passes with the F1 Reader change), test_rts_roots + test_profile
OK (12 tests — protected schema PASS for the additive
target_defined.libdw_disabled entry, superseding the manual
substitute). Reader checks carried.
UNCHANGED: criteria, oracles. No push.

## Note 2026-10-13 (queue2 HOLD + v5 metadata correction; no criteria change)

Queue2 full report b852bc8e (9473B, read): HOLD on Q2-R1 (refusal
assertion not per-binding associated) + Q2-R2 (unbounded voids int
can overflow reserve counts); exact-one-VOID delegation source-
sound to Apply.applyVoid. Retained-A fixes stand before acceptance/
wiring; targeted single-void program + adjacent controls run when
shared wiring lands (continuation/PAP/exception/async/Haskell legs
unproven by synthetic checks; scope boundary preserved; Thunk
re-enter-after-overflow noted as pre-existing dependency risk, no
unrelated repair).
v5 metadata correction (Root-directed, governor-owned record):
libdw_oracle now carries the exact bound outcome copied from
qualification.json (O0/O1 stdout
8f27133a38c91805695ec181f78987664aa8a51b4377442daa08ef27e0812ad1,
74B/4 lines each, stderr empty:
collectNothing=3, sessionNothing=3, actionEntries=0,
LIBDW-DISABLED-SLICE-OK; 9afdc263), replacing the falsified full
SHA + 8-lines claim; disabled-source bounds corrected to Libdw.c
428-443 and LibdwPool.c 57-65 in note + oracle_evidence + all six
rows (64-136/25-66 were enabled-body lines; helper comments were
already right). 9 lines changed, JSON valid, zero stale refs. No
oracle/source/output change, no rerun. Input pins, native
original, and evidence caps preserved. Short-prefix 8f27133a goal
refs remain true.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (ABC workflow collected; no criteria change)

Workflow goal0024-weak-lanes-ABC terminal, complete:true. All three
isolated worktrees retained dirty at base 98baa195 (no shared
edits anywhere).
Lane A (queue2, WT 7fb6): 3 files, hashes re-verified identical to
Root pins (8732a7f5/069ff5fd/89be7d9e). HOLD stands (Q2-R1/R2);
NOT integrated. Retained-A fix author recycled on this turn
(Q2-R1 per-binding association + Q2-R2 single-VOID contract +
safe-MAX/no-partial-stack probes; JVM-only; no wiring until fixed).
Lane B (weak state, WT b714): Weak.java 1d4c1f08 (17435B),
RootSnapshot.java 8a1511da (22693B), WeakTrace.java cd05d161
(16557B), WeakCheck.java de489520 (29555B). Author evidence:
failing-first red RC=1 (93 cannot-find-symbol on base); green RTS
87 files RC=0; WeakCheck 96 ok/0 FAIL; LibdwDisabledCheck 31/31;
KeepAliveCheck 90/90 (all timeout 120 -Xmx1g). Carried to
coordinator: 7 accessor asks (U-THUNK-ENV, U-APSTACK, U-STM-TXN,
U-FIBER-PENDING, U-STABLE-ENUM/U-CAF-ENUM, U-MVAR-PEEK — interim
abort/tryRead behaviors documented), REV2 YIELD-protocol
conformance, Dispatcher BLOCK/ResumePoint pass entry + trigger
drain, Haskell-finalizer fiber scheduling, hard-cap exit-3
mapping, multi-cap handshake. B integration (my wiring) is the
next major work; author evidence is staged, not yet re-verified in
my tree.
Lane C (test prep, WT ed74): 10 files under
weak-oracle-candidates/ (7 witnesses + d2flag.c + EVIDENCE.md +
RED.log), staged as CANDIDATES (no oracle/0001 admission claimed).
Pinned GHC 9.14 (binary 4239868a verified), 14 O0/O1 binaries,
zero warnings, 4-run byte-identical. Deterministic verbatim
outputs recorded (WEAKLIVE-001, WEAKDEAD-002, WEAKCHAIN-003,
RESURRECT-004, HANDLER-005, REPEAT-007); ForeignPtrOrder stable
skeleton + scheduling-dependent D1/D2 buckets (88-vs-100, 18/2-vs-
20/0) needing a distributional criterion (conformance-owned).
Native findings pinned: O1 root-folding (touch# roots), O1
box-split (key primitive MutVar#), C-finalizer no-callback abort,
pinned-key rule (mallocForeignPtr conc finals only via explicit
finalize), add-races, finalizeForeignPtr sync LIFO, Unmasked GC
finalizers + handler policy per Finalize:38-65. Failing-first red:
all 5 weak primops REFUSED via refusing stubs (static; dynamic JVM
RED leg is coordinator-owned). RESURRECT-004 observed: in-finalizer
deRef of both weaks reads Nothing despite reachable weak objects;
fin:end precedes watcher:got; explicit finalize after GC-death is
a no-op (count 1). ADR 0019 preserved as-is; the MarkWeak.c
rerun-after-resurrection source order stands as the correction
candidate with this witness recorded — verdict explicitly open
pending the JVM-side discriminating run + governor/Root acceptance.
Heavy permit freed by lane-C completion: word phase-2 capture
author spawned on this turn (PLAN.md gates 1-4, OUTROOT evidence,
stop rules honored).
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (queue2 A-fix integrated, word phase 2 collected; no criteria change)

Queue2 A-fix integrated (582b61b0): Q2-R1 per-binding .link.json
association + Q2-R2 exact-one-VOID contract (voids!=1 faults
pre-mutation, no count arithmetic) + safe-MAX/no-partial-stack
probes. Failing-first red reproduced both findings (mask demo;
EXECUTED ArrayIndexOutOfBoundsException via totalR int wrap at
Fiber.pushInfo). Queue2VoidCheck 65 passed/0 FAIL, independently
re-verified in this tree (rts + compiler-test rebuild). Fixture
89be7d9e unchanged. Multi-VOID stays excluded; Haskell/program
legs await shared wiring. HOLD-lift re-review owed. (Author caught
a truncated hash in the task brief and verified against the review
pins instead — no harm.)
Word phase 2 collected (report-only, worktree cleaned, evidence in
/tmp/word-qual-phase2, heavy slot released): gate 1 O0/O1 6/6
PASS, gate 2 native/JVM 5/5 PASS, gate 3 narrow replay PASS — all
three independently re-verified by cmp in this turn (zero
divergences; line counts 200/144/72/66/196/846 exact);
--registered legs green (Word64 31182 cases, narrow admission ok).
Gate 4 partial: 3/6 program legs PASS byte-identical (WordBit,
Narrow, Reverse); PdepPext/Word64/NarrowPdepPext BLOCKED at FEB
build link (entry-shape boundary: program root must take 1x[int],
deposit takes [word,word], popcount64 takes [word] — plan gap, no
int-shaped root entry exists in those slices; not a product
failure). Blocked legs stand at gate 2/3 emitter-vs-native
agreement; a wrapper entry could close them later (new fixture
work, not scheduled). No gate weakened; binaries/corpora/transcript
hashes preserved in OUTROOT.
UNCHANGED: criteria, oracles. No push.

## Note 2026-10-13 (B/C HOLD corrections, bounds relabeled; no criteria change)

Root fresh source reviews (full reports pending) found real
corrections; ONLY the named slices are held, authors retained.
Lane B HELD (WT b714, fixes to retained-B author, JVM-only):
HIGH Weak:121-124 final key/value/action fields permanently retain
the dead graph when Haskell retains the wrapper — needs safe-point
holder clearing preserving readers/results; WeakTrace:168-191
releases registry records while PassResult:93-107 carries counts
only and Death:77-89 is never returned — transfer claimed
actions/C backing as immutable delivery roots BEFORE release;
WeakTrace:285/173 probes raw w.key so a settled-thunk key with
only payload rooted dies wrongly — canonicalize the probe
(test:375 reverse shape misses); Snapshot.messageRoots:407-429
drops target/sender and WeakTrace:326-354 omits
reachableThreadId/live/in-flight-handoff roots; unclassified
Weak.DUMMY aborts the next valid dead-deref pass — recognize the
sentinel leaf. B integration stays staged; no B code in this tree.
Lane C HELD in part (WT ed74, fixes to retained-C author after my
heavy legs free the permit): CORRECTION to this record —
RESURRECT-004 does NOT discriminate unreachable-thread
resurrection order (watcher holds sig/events/ack but no key;
parent roots sig/ack; the MVar wake proves finalizer-callback
sequence only). The 14 source/binary/output + 28 rerun + 130
inventory bindings verify, but claims exceed evidence: EVIDENCE
findings 4-5 and ForeignPtrOrder MUST be relabeled from
"pinnedByteArray keys NEVER die / conc finals ONLY explicit" to
bounded 400-loop non-delivery observations (no blanket
pinned-alive rule in GCAux; no permanent-retention JVM oracle);
D2/E MUST NOT natively rerun before the safe-lifetime correction
(timeout-success discard then env-buffer free risks late C writes
into freed memory); FinalizerHandlerFailure needs a same-batch
ordered discriminator (two independent weaks leave B2-before-
handler and cross-batch outcomes unbound — no proof the batch
continues after a handler throw). Native outputs preserved
verbatim; only the claim bounds change. My S2/queue2 wiring,
e2e-under flip, and ka10 rerun are unaffected slices and continue.
Full B review 41d6f762 (9761B, read): CHANGES REQUIRED H1-H8 +
M1-M3; B hashes unchanged; CAS/addC/token sequencing good; shared
Thunk/ApStack accessors + caller f.next/stack/result publication
explicitly coordinator-owned (not defects). The running B-fix
author carries the 5 early items (H1/H2/H3/H4/H6-dummy); a second
retained round will carry the delta (H5 pending count/supply,
H6 field validation, H8 work/edge caps + exact T-RETURN/T+1-YIELD,
M1 helper-next preservation, M2 kind checks, M3 NPE/C-list
prestaging) after round 1 delivers. My shared adapter/handler/
TRACE work proceeds concurrently under frozen REV2.
Full C review b018ed9c (9844B, read): F1-HIGH (no causal
resurrection witness — NOINLINE MutVar-key/unreachable-child case
owed), F2-MEDIUM (relabel to bounded observations), F3-HIGH (free
only after delivery; NO D2/E rerun before lifetime fix), F4-MEDIUM
(same-batch ordered discriminator via runFinalizerBatch).
Retained-C author spawns after my heavy S2 legs (e2e-under + ka10)
free the permit; corrected runs use the existing bounded wrapper/
minimal pinned env, no new framework; oracles/acceptance unchanged.
Preserved: primitive-key/dead-cycle/chain/unmasked/repeat/LIFO +
all 14/28/130 verified bytes.
UNCHANGED: criteria, oracles. No push.

## Evidence 2026-10-13 (S2 single-VOID wiring landed; no criteria change)

S2 (7cebe1ed, 12 files): exact unknown single-VOID lowers through
Queue2VoidApply (voids=1, pre-mutation contract); Loader admits
only the helper class. Queue2VoidCheck 78 (admission + tail/non-
tail execution + kept two-void refusal), CompilerAbiCheck 1455,
s2b 9/9 (F1 allowlist + surgical 4-line FVoidKeep migration; full
regen correctly rejected — 326 unrelated rows), e2e under flipped
to positive (EXPECTED := NATIVE 47). Real Haskell proof: under
links+runs O0+O1, 47 == native == EXPECTED both levels (JVM run
via direct bounded java — sandbox-exec nesting denied in this
shell, documented substitute, all other bounds kept; prebuilt Oct
12 frontend verified working after nix fetcher-lock denial).
ka10 205-doc S2 relink (/tmp/ka10-s2-relink, snapshots 07209c0c/
56cbad78): compile exit 0, unknown-apply refusals 108 -> 0
($fMonadIO1 + finalizer cluster admitted, jar +52KB); link RC=3 on
the sole next blocker ($winsertCFinalizer via
mkWeakNoFinalizer#) — B integration is the Hello path now.
C-fix phase 1 (light, no builds) spawned; B-fix round 1 running;
round 2 carries H5/H6-field/H8/M1/M2/M3 delta after.
B-fix round 1 collected: 4 files (de655cf8/ab07dafc/3b34e6a1/
88e38251), WeakCheck 96 -> 124 cases, Libdw 31/31, KeepAlive
90/90, zero FAIL, red+green probe pairs F1-F5, scope clean.
Round 2 spawned on the recorded delta.
C-fix phase 1 failed on child timeout after copying files only
(zero fixes; no partial work). Retried as two tight disjoint
authors: p1a (F2 relabel + F3 lifetime source, 3 files) and p1b
(F1 causal witness + F4 same-batch fixture, 2 new files), both
light with write-promptly instruction.
B-fix round 2 failed on child timeout with zero file changes (all
4 SAME as round 1; 634 rows, 40 tool completions). Retried as
tighter sequential halves: r2a (H5 pending guard + H8
caps/threshold only) spawned; r2b (M1/M2/M3/H6-field) follows from
r2a files. If tight authors also time out, cause is transient
runtime, not brief size.
C-fix p1a collected: 3 files (4fc128d7/d32640db/e25ed7c1),
scope clean. F2 relabel verified (bounded-observation language,
bytes verbatim, C/F/CaseC out of permanent-retention acceptance);
F3 code fix verified on D2+E legs (free only after delivery,
visible failure with buffer state, retain-on-timeout, no fp
rooting, bound unchanged) + delayed-beyond-bound case shape
(source-only, unwired). Staged, not integrated (phase-2 runs +
admission decision owed). Tight briefs complete — size was the
cause. p1b + B-r2a running.
C-fix p1b collected: 2 new sources (77b587ac ResurrectionCausal
7423B, 44e83828 FinalizerBatchOrder 4925B), scope clean, zero
runs. F1 design verified in review: NOINLINE setup dropping
parent key/priv-MVar/ThreadId, primitive MutVar# key, unreachable
blocked child, handler deref + flag-only report, post-mortem
death leg, bounded fail-closed wait, accidental-roots audit,
O0/O1 capture owed (touch#-on-MutVar# levity is a phase-2
compile watch item). F4 design verified: direct runFinalizerBatch
over frozen [throw, complete] (reversed per n-1..0 order),
recording-then-throwing handler, completion-time log snapshot
proving throw->handler->completion + main survival; fully
synchronous/deterministic (runFinalizerBatch exact signature is a
phase-2 compile watch item). Predictions explicitly unpinned.
Staged; phase-2 runs gated on heavy-permit release.
B-fix r2a collected: 4 files (a8f96e6e/e9d8b66b/8469a94b/
c59a4001), WeakCheck 124 -> 146 cases, Libdw 31/31, KeepAlive
90/90, FAIL only in red log, scope clean. r2b (M1/M2/M3/H6-field
final) spawned from r2a pins.
B-fix r2b collected and INTEGRATED (1517bcfd): 4 files
(b1eec19b/f18d4628/56ee6662/49efc7b5), WeakCheck 146 -> 198
cases, Libdw 31/31, KeepAlive 90/90, RC=0 zero FAIL,
independently re-built and re-run in this tree. All B author
slices complete; coordinator-owned remainder: typed Thunk/
ApStack accessors, caller f.next/stack/result publication,
WeakHandler + 5 Specs, handshake running-fiber/TRACE, BLOCK
pass entry + trigger drain, finalizer scheduling, hard-cap
mapping, threshold tests, batch/handler roots, Hello link.
Accessors landed (067ed424): 7 U-* methods + WeakAccessorsCheck
16/16; adjacent WeakCheck 198, SelfCheck, StmCheck 224,
BlackholeHello 14, RtsIface, AsyncCheck 110 all green. B files
untouched (Root re-review undisturbed). C-phase2 (heavy) +
word-g4prep (light) launched and running.
Next actual milestone: Haskell weak live/dead-key + cycle + one
action + repeat-finalize through Main --io (owner: coordinator;
blocker: WeakHandler + 5 Specs + snapshot builder + BLOCK entry,
then batch/handler roots); unchanged-205 Hello link/stdout follows
the same chain (owner: coordinator; blocker: weak family link).
Word g4prep collected + integrated (71e42e22): 3 root shims
(b168ba9f/1314a122/e95115c9, root n = n) so blocked program builds
link while slices compile alongside; slice retention is a gated
phase-2 run question. C-phase2 (heavy) running.
C-phase2 collected (permit released): ResurrectionCausal FIRED —
handler-flag=1 + postmortem=0, 4/4 runs identical per level, O0 ==
O1 byte-identical — weak survived with key held only by the
resurrected child, supporting MarkWeak.c resurrect->rerun->death
over the ADR0019-inferred opposite (ADR verdict stays OPEN,
governor/Root owned). ForeignPtrOrder F3-fixed green both levels
(D2/E (1,1,True) delivered, G delivered, no timeout path; D1
buckets 88-vs-100 stay empirical). FinalizerBatchOrder
COMPILE_FAIL (author bug: lifted tuple around Array#, GHC-83865)
— retained p1c spawned (unboxed-tuple fix + capture, heavy).
Per-case input bindings incl. d2flag.c verified present.
C-p1c collected (permit released): boxed-FrozenBatch fix
(a393cf4c, minimal, design preserved) + capture — causal order
throw->handler->complete in one batch with main survival, 8/8
runs byte-identical, O0 == O1. All C corrections now captured:
F1 fired, F2 relabeled, F3 green, F4 proven. Candidates stay
staged; admission decision governor/Root owned.
Snapshot taker landed (6ad52fd6): WeakSnapshotTaker + Scheduler
attachProgram/fibersSnapshot/throwToPendingSnapshot +
Linker.staticsSnapshot + SparkPool.thunksSnapshot + Main.runIo
linker wiring; WeakSnapshotTakerCheck 6/6, adjacent
MainAttach/StartupEvents/WeakCheck 198 green. Fail-closed: no
program aborts; ThreadId/RTS-roots/native empty with stated
reasons. Non-io has no Scheduler (weak passes need --io).
Word gate 4 CLOSED: all 3 wrapper-rooted program legs PASS
(prog==jvm==native-O0 byte-identical, 66/196/846 lines,
independently re-verified by cmp); slice-in-jar retention
confirmed (8/7/6 function entries in jars). Numeric word
qualification complete 6/6. Heavy permit free.
Root correction accepted: C bindings + F1/F3/F4 observations verified,
but capture scripts used inherited env + GNU timeout without
sandbox/supervisor or owned cleanup proof — preserved as OBSERVATIONS,
not sandbox qualification. Root sole-heavy owner for short
qualification: unchanged scripts/jvm_sandbox.py, only SIX retained
O0/O1 binaries (ResurrectionCausal, lifetime-fixed ForeignPtrOrder,
boxed FinalizerBatchOrder), no compilation/broad suite, 30s wall /
20s CPU / 64KiB outputs each, minimal fixed env, exact readable libs,
owned output/cleanup. All our heavy runs QUEUED until Root releases;
light implementation + B-r3 repair continue. Free writer capacity to
disjoint source-only prep (no runs/builds).
Qual-source prep collected + integrated: 5 standalone Main --io
Haskell sources (live/dead/cycle/single-finalizer/repeat-finalize)
+ README under tests/weak-qual-src/, zero execution by design,
predictions UNVERIFIED, oracles untouched. Await Root heavy release
for any compile/run; B-r3 still running.
B-r3 collected + INTEGRATED: R1 ledger gates (beforeKeyHop/
beforeSelect/beforeClaim, isKeyLive takes ledger) + R2 Con action
rejection aligned with Apply.applyVoid + R3 exact generated-module
quartet exemption with separately-rooted statics (RootSnapshot
unchanged, pin holds). WeakCheck 198 -> 215 (17 new probes, flipped
m2.con-action, mechanical box->act swaps, no assertion weakened),
Libdw 31/31, KeepAlive 90/90, RC=0 zero FAIL, independently rebuilt
and re-run in this tree. R3 base blobs identical to HEAD: clean overlay.
Root heavy RELEASED: six retained C O0/O1 binaries passed unchanged
jvm_sandbox.py execution (all exit 0, empty stderr, captured bytes
unchanged, pgroups absent/workdirs removed, inputs unchanged); receipt
qualification.json SHA7229256cfdbb5070d3265f6dd050eb229816dfc46710e0
f7e91249e526cf869d; native execution only (0.166/0.178/6.889/5.024/
0.068/0.062s), no compilation/JVM/admission/conformance. Original
scripts stay observations. S2 HOLD lifted per QUEUE2-S2-CORRECTION
(PASS; numeric 47 bound, 3 bytes on the wire, not a 47-byte oracle;
direct-Java-not-sandbox limit kept).
C: WeakKeyLive18-22 relabeled in phase-1 candidate worktree, comments
only, original quoted verbatim, executable bytes untouched, no pinned
bytes affected (file outside capture set, staged corpus only, frozen
oracle/0001 file untouched); F2 closure Root-owned. B remainder to
B-r4 author (from ef32329b): VERIFIED R3 defect — beforeClaim sits
inside the committing loop, so two dead weaks + maxEdges=3 spends 2
in selection, claims+clears the first, then aborts the second while
reporting aborted/deaths=0/empty records with the first DEAD and its
action lost (one-weak/budget1 probe aborts pre-first-claim and misses
it). Minimum repair: reserve/check ALL claim cost + final wall
deadline BEFORE FIRST CAS, no structured budget-abort in commit, plus
deterministic two-weak boundary (both LIVE, holders/registry
unchanged, empty records on budget abort) and scan-work budget gates
(null-HsArray/Code-field/Object[] loops). Focused red-green only; no
successful-suite repeat on unchanged inputs. One heavy resumed for
coordinator WeakHandler/Specs/TRACE/BLOCK + real Haskell weak/Hello.
R3-delta review read + hash-verified (SHA32464f9e, 9600B): R1a
commit-loop defect == B-r4 order (B-r4 queued sharpening: bill nulls/
absent edges too, sparse-array + safe-leaf probes; exemption rework
FORBIDDEN this round, coordinator owns diagnosis first); R2/Con +
hop/select retained; R3 quartet judged name/type-only heuristic.
Coordinator provenance diagnosis (source-read, no edits): Codegen
emits PUBLIC|FINAL direct-Code subclass (Code declares zero instance
fields) with EXACTLY 4 declared PRIVATE|FINAL instance fields
(infos/imports/cons Info[], statics Object[]; no other withField in
emitter; sharded path adds methods only) + public ctor
(Info[],Object[],Info[]) that stores params and builds infos via
Info.block[WithFormal](this,...) so every infos entry .code == the
instance; Linker instantiates via that exact ctor (Linker:614),
registers instance + importTables + plan statics/constructors BY
IDENTITY, fills intra-SCC/CAF slots pre-Fiber on the linking thread;
imports entries are other registered instances' infos or null, cons
entries are code==null CONSTRUCTOR descriptors. Exact recognition
available: structural (direct-Code-superclass + final + declared
fields exactly the 4 w/ modifiers) AND registry-backed (instance
registered, field arrays == linker-issued identities, infos entries
.code == self, imports entries' .code registered-or-null, cons
code==null/CONSTRUCTOR) AND contents-validated (no blind skip);
statics stay untraced here, snapshot-rooted. Kills same-named,
inherited/distributed, and nested-capturing-import evasions while
preserving unknown-capture refusal. Implementation (mine, after B-r4
integrates to avoid same-file collision): provenance source into
runPass (identity consult only, confers no liveness), handwritten
fixtures replaced/augmented by real emitted+linked module positive.
Qual-src fix author spawned (MutVar# rekey + opaque touch, C pattern,
source-only, disjoint).
Qual-fix r1 collected + INTEGRATED: all 5 rekeyed mkWeak -> mkWeakIORef
(primitive MutVar# key, never the box); live + repeat gain opaque
touch# roots after observation (MagicHash/UnboxedTuples, base otherwise);
dead/cycle/finalizer rekey-only, no roots by intent. Stdout shapes
byte-identical, SPDX kept, README lineage + open questions updated,
Case C exclusion noted, predictions UNVERIFIED (zero execution).
CORRECTION (r1 note "Type-checked by review" was FALSE — withdrawn):
System.Mem.Weak does not export mkWeakIORef; Data.IORef's takes 2 args,
so all 5 r1 sources use a nonexistent 3-arg form (cycle also mistyped).
Coordinator conflated mkWeak/mkWeakIORef from memory instead of reading
pinned signatures. r2 retained author ordered: pinned-exports-first,
raw MutVar#/mkWeak# helper pattern, ONE tiny pinned compile preflight
(shape only), no unchanged-r1 compile/run, no mechanical rename.
Fixture hold only; Specs/Hello critical path continues concurrently.
Num-qual-src prep collected + INTEGRATED: 5 standalone Main --io Int
boundary sources (extrema/wraparound/division/bitcounts/bitops) +
README under tests/num-qual-src/, zero execution, predictions
UNVERIFIED (hand-checked arithmetic, 64-bit + arithmetic-shift
assumptions open), shifts in defined ranges only, zero-division
guarded total.
B-r4 delta review PASS (SHA7540782f; binds 79eede63/7ad6267b match
67cf6c57): pre-first-CAS reservation + scan billing source-resolved;
provenance/application/quiescence/actual-Haskell stay coordinator-owned.
Qual r2 collected + INTEGRATED: pinned-exports-first repair via
IORef-extract mkWeakCell (raw mkWeak#/mkWeakNoFinalizer#, Weak# wrapped
in lifted Weak), key-only touchPrim, LiveKey payload-through-weak
(+payload= line), Repeat before-control (+before= line), settle kept
bounded-observation. Tiny pinned preflight re-run here independently:
ghc -fno-code Probe.hs exit 0 (shape only; outputs still UNVERIFIED).
Fixture hold lifted for shape; first individual compiles still owed.
Five weak Specs/dispatch WIRED: WeakFamily (5 codegen-owned handlers,
FAULT/YIELD dispatch, M1 WeakResume frames 0W/1R create + 1W/0R attach
returning RETURN, never enter) + Specs + repPoly + Admission BoxedRep
narrowing (k/v + deRef value restricted to Lifted/Unlifted, unknown
refuses) + Loader Weak/WeakResume + table regen 459->464. Review
findings actioned: ReEnter replaced (ENTER-on-result defect), addr/word/
float k/v/result refused, same-named/inherited/distributed quartet +
nested-capture evasion still coordinator-queued behind real diagnosis
(provenance implementation next). Narrow checks: s2b 9/9 (10 generated
coverage docs, golden intact), A1 30/30, AR-6 PASS, weak emitrun 36
checks green direct (14 func incl unlifted controls + 2 fault
propagations, 6 resume groups at 257 incl distinctness/aliveness, 6
BoxedRep refusals byte-exact; committed runner skips here — nested
sandbox-exec denied — keepalive precedent). Hello 205 compile exit 0,
zero weak/boxed refusals in 856-row manifest survey. Baseline guard 2
mutant arms red PRE-EXISTING (stale sized-quotRem premises, untouched
by this slice). ccs.json key-order canonicalized (pre-existing A1 red,
semantics identical). Next: bound205 Hello link + Main --io.
B-r4 collected + INTEGRATED: beforeClaim-in-loop replaced by
beforeCommit(n) (ALL claim cost + wall reserved pre-first-CAS, commit
loop performs no budget-abort) + beforeScan (HsArray/FrameSnap/Code-
field/Object[]/shape-discovery slots billed incl nulls/absent edges).
Exemption semantics untouched per order. WeakCheck 215 -> 227 (12 new:
two-weak atomicity incl retry-after-abort control + 3 scan families
w/ 1000-edge controls; no existing probe modified), RC=0 zero FAIL,
independently rebuilt and re-run in this tree. Red verified by author
standalone probe (w1 DEAD/key=null, w2 LIVE, deaths=0) + in-suite
FAIL->ok. Libdw/KeepAlive not repeated (inputs unchanged per Root).
Next: coordinator provenance-bound exemption implementation.
Five weak Specs/dispatch WIRED (WeakFamily + Specs + BoxedRep admission
+ WeakResume + Loader + table 459->464; evidence in commit 7072c833).
Hello relink past weak (same 205 docs, /tmp/weak-hello-compile/):
compile exit 0, link exit 3 with the weak cascade GONE — first refusal
is now `primop atomicModifyMutVar2# is not supported` in
GHC.Internal.ForeignPtr.$winsertCFinalizer (compile+survey: all 37 weak
sites admit/codegen, zero weak rows in the 856-refusal survey; strict link
stops at the first refusal, so full linkage of all sites is NOT
established). No Hello run (link red on the new family). atomicModifyMutVar2# is an independent
concurrency slice (CAS/retry, needs its own JMM-reviewed slice per
rule 7): exact next blocker, not implemented here. Link gates serially;
further blockers may follow. No bounce qualification claimed.
UNCHANGED: criteria, oracles. No push.

## ALL-remaining campaign scope adoption (2026-10-13; no criteria change)

Single adopted scope = recovered wave1 queue-synth .data (15 evidence +
6 unresolved + 9051-char notes, in-session submit_result; the wave1 parent
script ignored .data and read empty .text — fixed in the wave2 script with
inline briefs + result.data validation; diagnosis
/tmp/WAVE1-SCRIPT-TRANSPORT-ROOT-DIAGNOSIS.md 5789B SHA256 0cd9071a70b98629
dd74718b59129c8e6a877b7ee595386af7eb9c906a591231 verified) + existing
2026-10-12 BASE six queues + shared Spec queue (20 ops). No new census, no
approval packet. Manifest base 3d9e7b63, table 765 rows / 301 unimpl /
464 names: Q-ADDR 110 PART-FROZEN (7: ord5+arith2; addr2Int/int2Addr
refused T-D; OffAddr/atomics blocked); Q-FP 41 STAGED-PENDING-POLICY (no
first slice); Q-ARRAY 45 PART-FROZEN (5: sizeof4+getSizeof1; stateful
deferred G0011 MM; cas/fetch JMM-blocked); Q-CONC 45 ALL BLOCKED
(sched/STM/JMM/reachability/profiling); Q-SCALAR-VEC 60 PART-FROZEN (2:
timesWord2#/mulIntMayOflo#; SIMD/prefetch/BCO/cont blocked).
Launched wave2 (3 isolated, existing-family extends per Root steer; briefs
verbatim except the family-file delta recorded here): W2-R1 ADDR-ORD 5
ops (EDIT EqAddrFamily.java + eqaddr.json; claims AddrLt/Le/Gt/Ge/NeOp);
W2-R2 ARRAY-SIZE 5 ops (EDIT ArrayFamily.java + array.json; Sizeof*Op +
GetSizeofSmallMutableArrayOp); W2-R3 ADDR-ARITH 2 ops (EDIT
AddrAddFamily.java + addradd.json; AddrMinusOp/AddrRemOp). All plain
emitters; coordinator wires Spec/registration/AR-6/counts serially at
READY; native-differential fixtures authored by writers, run by the
integrator (heavy slot).
WITHHELD, not launched: R4 WIDE-MUL (timesWord2#/mulIntMayOflo#)
duplicates retained L4/L5 lanes (jvm-ghc-wt-0024-base-word-bits @8e4f2a42,
jvm-ghc-wt-0024-base-integer-wide @2fb4782f) — brief staged for retained
authors, no duplicate writer. R5 NO-SLICE honored: no 5th frozen slice
exists (raise trio needs routing freeze; copy-ToAddr/setAddrRange G0011;
prefetch policy; FP AC10; SIMD ADR); slot held for refill, never filled
with unfrozen work.
Blocked list carried: MutVar atomics (JMM; coordinator slice in flight,
pinned contract /tmp/ATOMIC-MUTVAR-PINNED-CONTRACT-ROOT-REVIEW.md 9799B
SHA256 8bd6462d38f1fcedf2d6f4f020a8fd499029b435945fd67d360f8804a61eb371);
OffAddr; array cas/fetch; SIMD; prefetch; FP/libm; addr2Int/int2Addr;
sched/STM/stable/compact/BCO/cont; raise trio; trace/CCS/counters; stack
observability.
Goal0013 truthful state: blocked on 0012, NOT activated, no criteria edit.
Operator ALL-remaining authorization (BUILD) replaces bounded-prep-only
ceremony: routine slices need no new goals, approval packets,
freeze-re-review, review clocks, or orchestration, and older process gates
(lease/ENTRY/hold-lift per slice) do not gate BUILD. Recorded scope is the
adopted manifest above, implemented directly. Technical prerequisites,
protected oracles, and resource caps still hold; genuine dependencies are
never silently waived: G0023 scheduler, G0010 STM/delay, JMM decisions,
G0011 MM, G0012/0027 reachability, profiling/eventlog + BCO/cont scope
decisions, AC10 edge policy, SIMD expansion ADR.
Capacity: wave2 writers terminal (all 3 READY, real diffs); R1 ADDR-ORD
integrated below. Retained L4/L5/L6 authors INACTIVE (last commits 07:09Z,
07:20Z, 07:20Z, clean trees; no R4 delta exists repo-wide per git -S):
R4 timesWord2#/mulIntMayOflo# TRANSFERRED to a fresh writer with carried
brief + precedent evidence (nonduplicating; recorded at dispatch). R2-copy
continuation running (copyArray# + optional sibling). FP AC10 mismatch
under investigation against the unchanged oracle. Genuine blocks held open:
shrinkSmallMutableArray# (R2 shrink arm), SIMD expansion, scheduler/JMM
interfaces; ready existing-interface work is never blanket-blocked.
Classpath serialization: writers typecheck/run against live PARENT_JARS
(.build/jvm x3); fixed snapshot /tmp/w2-parent-jars/SHA256SUMS (compiler
02ca1395c862ec203e354ddba38992898f2f131246642e038f3a7bf427aaed4b, test
6bc01bd0c9b5f48f1d73b798fc04ca52f57ba68b6eb3f0371d065b79ddded22b, rts
cc9bb0bcac36b3122a60979d57a77f547f449b02df113673f43dc71d3e30c152). Build
script has no outdir: live .build rebuilds HELD until wave2 writers are
terminal. Atomic codes now, builds after the window.
Weak close-out: W-CW1/2/3 CLOSED (Root delta PASS 7491B SHA256
7f09e1fa54908f37fc2e736f672f65154b2688ab78f8965ecc34146dde12a051;
1c69bb83 + 7072c833; no new defect). Pending pass service, global roots,
finalization, and sandbox qualification remain prerequisites, not blockers
for disjoint writers. 37-site wording corrected above (survey vs link).
R1 ADDR-ORD integrated (5 ops, 464->469): author delta + coordinator
compareSpecs/AR-6/counts/regen; AddrCmpCheck 10/10 green; check_primops
PASS; s2b 9/9 (accounting, golden untouched); A1 30/30; native O0==O1
e16ddbc06da8be0f; JVM O0==O1==native incl entries 14/15, survival all 5
both levels (OUTROOTs /tmp/addrcmp-diff-own, /tmp/addrcmp-jvm-own;
jstg2-validate + sandbox-exec owed environmentally, same class failure as
committed test_eqaddr_exec.py here). Root source PASS 7966B SHA256
90632304b4a73f14b16a13f628976eea4a8212490640b7d98367c45eb598f141;
nonblocking prose fixes applied; native high-bit/owner bounds kept.
R2 ARRAY-SIZE/COPY integrated (7 ops, 469->476): author delta (size 5 +
copyArray#/copySmallArray# sharing copyMutable) + coordinator Specs/regen;
ArraySizeCheck 270 cases incl registered gate; check_primops PASS; s2b
9/9; A1 30/30; native O0==O1 daac2c73f69f5e0a (42 lines, also proves the
fixture fix compiles); entry arms 53/53 == corpus; JVM O0==O1==native
6fe64b53db1fd20b, survival all 7 both levels (OUTROOTs
/tmp/arrsize-diff-own, /tmp/arrsize-jvm-own; jstg2-validate + sandbox owed
environmentally). Fixture fix reviewed (Root 9380B SHA256
8da6e8afafc33b6f7c43adfdc85f7e79523cdf54d17c23e9dfad1d7eec3a9c82, F1/F2
closed in source at b0c73360; copy extension keeps size corpus intact).
Shrink arm excluded on JVM (shrinkSmallMutableArray# missing, MM review
owed); --io/Show link gap recorded (startup-hello scope). -Werror
redundant-cast fix at integration (behavior-preserving).
R3 ADDR-ARITH integrated (2 ops, 476->478): author delta + coordinator
Specs/regen; AddrArithCheck 312+332+12 incl registered gate;
check_primops PASS; s2b 9/9; A1 30/30; native O0==O1 5ca759abd09b2d6e
(41 lines); entry arms 41/41 == corpus; JVM O0==O1==native
44c9f3f39dcda591, both-primop survival both levels (OUTROOTs
/tmp/addrarith-diff-own, /tmp/addrarith-jvm-own; jstg2-validate + sandbox
owed environmentally). Claim names AddrSubOp/AddrRemOp per pinned vendor
(my brief draft said AddrMinusOp; writer was right). Static/cross-owner/
by-zero/negative-modulus arms pinned by Check, never byte-compared.
ATOMIC HELPER SEAM FROZEN (Hello critical path; pinned contract 9799B
SHA256 8bd6462d38f1fcedf2d6f4f020a8fd499029b435945fd67d360f8804a61eb371):
MutVar.modify2/modify (allocate/install only, RAW cas, fresh captures per
retry, never evaluate f) + nested AtomicApply (Apply.applyRef, THUNK
refArgs 2) / AtomicSelectEnter (push zero-payload RETURN_POINT, ENTER z)
/ AtomicSelectCont (pop frame, field0 via Con R1/R2/W1R1/ConN.r(0), clear
r[1+], tail-ENTER under outer UPDATE). Consequential decision: lazy shared
install per native PrimOps.cmm (CAS linearizes installation; f unforced
at install; losing attempts only touch unexposed candidates); no new
fences (existing Thunk payload/state release/acquire + CAS suffice);
WeakTrace U-THUNK-ENV stays a genuine reachability dependency (never
bypassed, no HRP qualification claimed). Isolated helper+fixtures author
dispatched (MutVar.java nested-only + MutVarAtomicCheck + single-threaded
fixtures per proposed cases 1-6); coordinator retains MutVarFamily/Specs/
Admission/table/s2b/swap/Hello wiring. Cases 7-8 (concurrency/deep-chain)
stay coordinator/Root scope.
Slots: shrinkSmallMutableArray# DELIVERED, pending integrator review;
atomic-helper author running; FP-exp complete=false (4 edge-policy rows
need a freeze decision; code unchanged, staged). Counts use exact
language: 480 registered names; missing external names and unimplemented
rows (incl 30 unexpanded SIMD templates) reported separately, never as
compatibility.
R4 WIDE-MUL integrated (2 ops, 478->480): transfer delta + coordinator
Specs/regen; WideMulCheck incl registered gate + adjacent rows;
check_primops PASS; s2b 9/9; A1 30/30; native O0==O1 44316c24c4ac973e
(24 lines); entry arms 36/36 == corpus; JVM link-check + --haskell
wrapper diff identical both levels (OUTROOTs /tmp/widemul-diff-own,
/tmp/widemul-jvm-own; jstg2-validate + sandbox owed environmentally).
Link check needs unary entry (WideMulEntry added); -O0 keeps
ghc-internal dictionaries that -O1 folds (maxBound finding, unboxed
literals used; startup-hello scope). Reg manifest widemul.json proven.
SHRINK integrated (1 op, 480->481): author delta + coordinator Spec/regen;
ArraySizeCheck 316 cases incl registered gate; check_primops PASS; s2b
9/9; vendor ShrinkSmallMutableArrayOp_Char + HsArray.shrink contract
verified (newSize <= oldSize, grow/negative IOOBE); entry arms extended
53-58, 59/59 == corpus; JVM O0==O1==native a71eae3446f6b372, all-8
survival both levels (OUTROOTs /tmp/arrsize-diff-own /tmp/arrsize-jvm-own;
validate + sandbox owed environmentally). Corpus shrink arm complete.
ATOMIC integrated (3 ops, 481->484): helper (MutVar.modify2/modify +
AtomicApply/SelectEnter/SelectCont per frozen seam) + coordinator
emitters/Specs/claims/poly + atomicSwapShape narrowing (reference lanes;
A1 forced a/c result-poly, Codegen enforces lanes at lowering).
MutVarAtomicCheck 23/23; MutVarAtomicEmitCheck PASS; check_primops PASS;
s2b 9/9; A1 30/30; native O0==O1 df3eccbc857983a3 (23 lines, exact
contract behaviors incl c5box unlifted swap). Known wart (documented in
Check): thunk-function apply leaves r[1] live in CHECKED mode
(pre-existing ENTER convention, non-semantic root; production unchecked).
Manifest mutvar-atomic.json wired-unproven (Main diff pending --io).
HELLO RELINK (same 205 docs, /tmp/atomic-hello-own): compile exit 0 (793
refusals, zero atomic rows); $winsertCFinalizer GONE (zero mentions) —
link now stops at GHC.Internal.Stack.Decode.$wdecodeStackWithIpe via
unpackStackFrameWithIpe#0 <- lvl14#0 <- primcall getStackFieldszh.
Next blocker is stack-observability foreign primcalls (+ OffAddr/float
survey rows), a genuine manifest-blocked dependency, not a freezable
slice. No Hello run yet.
FP-exp freeze input (complete=false, staged, undecided): 4/1140 residual,
all edge-policy, zero code changes. Observed pairs: 4005bf0a8b145769 vs
..76a, 3f07cd79b5647c9b vs ..c9a, 3ffb7e151628aed3 vs ..ed2 (1-ulp), and
fff8000000000000 vs 7ff8000000000000 (negative vs positive quiet NaN).
Full per-row analysis in the retained transfer worktree
(subagent-v2-...-01a1349e-741a-7da3-aff1-a66dfae148b0) + lease
state/leases/0024-math-exp.json + /tmp/MATH-EXP-REPORT.md. AC10 requires
the observation/edge policy frozen BEFORE any result change; no tolerance
or NaN normalization may be introduced to pass. Decision owed to the
operator/governor, not taken here.
UNCHANGED: criteria, oracles. No push.

## Max-concurrency refill 2026-10-13 (slots 6/6 FULL; no criteria change)

Capacity: ka5-self (integrator + Hello stack-observability diagnosis) +
luna-av (arrayview impl, Root-run) + C1 (FP exact-vs-policy partition) + C2
(prefetch contract) + C3 (bytearray/Addr MM contract) + C4 (raise-trio
routing contract). Heavy owner: NONE active (ka5 holds the token; next
heavy = ka5 same205 link/run attempt once diagnosis yields a seam).
Host mem note (Root): 37% free (-Q memory_pressure; capacity, not rate).

RESERVED (Root/Luna; ACKED by ka5 — ka5 writers stay off): remaining six
object-array views cloneArray#/cloneSmallArray#, thawArray#/thawSmallArray#,
unsafeThawArray#/unsafeThawSmallArray#. Paths: ArrayFamily.java,
primops/families/array.json, NEW ArrayViewCheck, NEW fixtures/arrayview/*
(+ focused NEW runner if needed). Helpers VERIFIED present in RTS jar via
javap: HsArray.unsafeThaw(), freezeSlice(int,int), cloneSlice(int,int),
length(). No new SPI/runtime/JMM: immutable clone = freezeSlice, copying
thaw = cloneSlice, unsafe thaw = same-object API. Luna delivers buildable
local commit + exact tests/wiring request; no Primops/Codegen/Admission/
Loader/ABI/generated/counts/goals/manifests/oracle edits. Fixed parent jars
for Luna narrow javac/tests: /tmp/w3-parent-jars (compiler a0857de4...,
compiler-test a26c5620..., rts 5feb952a...; SHA256SUMS recorded there).
Current HEAD at snapshot: 49c862b5.

ka5-owned contract/diagnosis writers (bounded; read-mostly; OUTROOT-only NEW
files; no tree writes incl no Spec/ABI/table/goal/oracle edits; no GHC/
native/heavy; narrow javac probes allowed only against /tmp/w3-parent-jars):
each delivers per-op verdicts (implementable-as-is with exact seam vs
policy/materially-blocked with exact freeze owed), precedent file:line
citations, emitter sketch for any implementable subset, exact Spec shapes,
and the freeze question in governor-answerable form. Queued next: C5
trace-event contract.
- C1 /tmp/ka5-c1-fp: partition missing Float 20 + Double 21 into bit-exact/
  total (decodes/encodes/bitcasts/comparisons — unlocks implementable
  slice incl Hello-survey decodeDouble_Int64#/decodeFloat_Int#) vs
  precision-policy-needing. No FP implementation in C1.
- C2 /tmp/ka5-c2-prefetch: 16 prefetch ops — native hint semantics, no-op
  lowering proposal + precedent, freeze owed or directly implementable.
- C3 /tmp/ka5-c3-mm: G0011 input — native-memory ownership/lifetime/copy
  contract for copy-ToAddr/setAddrRange/index-Addr-StablePtr + OffAddr
  read/write rows (Hello top-8); per-op verdicts + helper inventory.
- C4 /tmp/ka5-c4-raise: raiseUnderflow#/raiseOverflow#/raiseDivZero# routing
  to existing fault-carrier/control-effect machinery; exact carrier/effect
  + Spec shape; freeze owed if any.
UNCHANGED: criteria, oracles. No push.

## C2 prefetch verdict ACCEPTED + P1 dispatched 2026-10-13 (slots still 6/6; UNCOMMITTED record)

C2 contract (/tmp/ka5-c2-prefetch/CONTRACT.md, 106 lines) validated: PPC
No-Op quote + never-changes-answer quote verified verbatim in pinned
primops/vendor/primops.txt.pp:4345,4370-4374; 16 rows all unimplemented,
can_fail=false confirmed in table.jsonl; zero C2 tree writes; OUTROOT
holds CONTRACT.md only. Verdict READY-FOR-IMPLEMENTATION accepted: pure
empty-emitter erasure (PPC parity), Specs 12x(3,1)+4x(2,1 levpoly),
4 argRepPoly arms, NEW prefetch.json claims (codegen_owned:false).
No freeze owed; Luna paths untouched.
P1 PREFETCH-IMPL dispatched (isolated worktree, branch
agent/grok/0024-prefetch, OUTROOT /tmp/ka5-p1-prefetch): owns NEW
PrefetchFamily.java + NEW prefetch.json + NEW PrefetchCheck + NEW
fixtures/prefetch/*; frozen input = C2 contract; red-gate vs
/tmp/w3-parent-jars; no shared-file edits. Coordinator keeps
Primops/Specs/regen/differential. C1, C3, C4 still running.
NOTE: this record left UNCOMMITTED per source-control safety (no
explicit commit ask this session); operator to commit or authorize.

## C1 FP partition ACCEPTED + P2 dispatched 2026-10-13 (slots still 6/6; UNCOMMITTED)

C1 contract (/tmp/ka5-c1-fp/CONTRACT.md, 400 lines) validated: FPEXACT-001
raw-sign pin confirmed at goal §1066-1077; min/max "unspecified which one"
confirmed vendor :1138/1146/1320/1328; decode decls latitude-free
(:1273-1285,1450-1455); native zero branches confirmed
(StgPrimFloat.c:154-158 no man_sign write; :198-207 zero-init wrapper;
:228-230 writes both). C1 "Table" numbers are 1-based file lines (verified:
lines 294/295/332 = the 3 decodes, all implemented=false). Zero C1 writes.
ACCEPTED: (a) 3-decode slice implementable as-is (decodeDouble_Int64#/
decodeFloat_Int# zero-deterministic in native; decodeDouble_2Int# under
taken FPEXACT-001 pin — no new freeze); (b) 38 rows policy-blocked with
governor questions Q1-Q5 (precision/rounding, pow special-cases, Float
double-round, min/max selection, CanFail) — decisions OWED, not taken here.
Coordinator ruling (C1 aliasing point): P2 holds all result values on the
stack, stores r[0..n] forward, never reads result slots.
P2 FP-DECODE-IMPL dispatched (isolated worktree, branch
agent/grok/0024-fpdecode, OUTROOT /tmp/ka5-p2-fpdecode): owns
DoubleFamily.java + FloatFamily.java + double.json + float.json deltas
(disjoint from Luna-array/P1-prefetch) + NEW FpDecodeCheck + NEW
fixtures/fpdecode/* (edge corpus per C1 §5 incl zero-tuple distinction
(1,0,0,0)/(-1,0,0,0) vs (0,0), NaN payloads, hidden-bit boundary);
red-gate vs /tmp/w3-parent-jars. Coordinator keeps Primops/Specs/regen/
differential. P1, C3, C4 still running.

## C3 MM contract ACCEPTED + P3 dispatched 2026-10-13 (slots still 6/6; UNCOMMITTED)

C3 contract (/tmp/ka5-c3-mm/CONTRACT.md, 25.6KB) validated: Hello counts
match EXACTLY (14/11/11/10/9/8/7/7/7/6); Addr helpers confirmed via javap
(readInt8Off/writeInt8Off/readWideCharOff/writeWideCharOff/readCharOff
present; NO 16/64-bit entries — HOLD/H confirmed); all 18 GO/GO-R names
resolve with exact internal ops, all implemented=false; DONE precedent in
implemented-names; zero C3 writes. C3 uncertainty (b) (Word8As byte-offset
inference) is NIL-risk for the width-1 Char rows in scope (byte offset ==
element offset x1).
BUILD RULINGS (recorded, falsifiable via differential + negative tests):
R-32 YES (Int32/Word32/Float element-indexed share frozen 4B LE-unaligned
cell; reuse WideChar helpers + emitter extension); F-P1 YES (pure index =
same load, sequencing-only difference, no new target_defined flag);
F-B1 YES (fail-closed bounds, precedent-consistent); F-E1 confirmed
established; F-L1 YES (no extra keepAlive for synchronous calls —
structural); Float OffAddr = bit-exact reinterpret, no AC10 policy.
OWED to governor (not ruled): F-A2 (Addr-valued, Hello #1/#6), F-N1/F-O1/
F-O2 (bulk), F-N2 (16/64/byte32 helpers, Hello #4/#7/#8), F-S1/F-S2
(StablePtr), F-A1 (alignment).
P3 OFFADDR-IMPL dispatched (18 ops: 6 GO + 12 GO/R incl Hello #2/#3/#5 +
writeInt8 tie; isolated worktree branch agent/grok/0024-offaddr, OUTROOT
/tmp/ka5-p3-offaddr): owns NEW OffAddrFamily.java + NEW offaddr.json +
NEW OffAddrCheck + NEW fixtures/offaddr/* (incl fail-closed negative
bounds tests); red-gate vs /tmp/w3-parent-jars. Coordinator keeps
Primops/Specs/regen/differential. P1, P2, C4 still running.

## Capacity truth + C4/P4 + C5/C6 + Luna mapping 2026-10-13 (UNCOMMITTED)

CORRECTION (Root steer): C-workers are READ-ONLY (ADR 0014 uncapped), not
writers. True implementation writers = ka5-self + luna-av + P1(prefetch) +
P2(fpdecode) + P3(offaddr) + P4(raise) = 6/6 writer cap. Earlier "6/6 FULL"
labels counted agents, not writers — superseded. Read-only live: C5(trace),
C6(CCS/counters); C1-C4 terminal. Every ready contract converted to code
immediately (C2->P1, C1->P2, C3->P3, C4->P4); no idle writer slot is
justified by agent count.
LUNA MAPPING CORRECTION (recorded for integration): VOID slots stripped =>
physical result r[0], NOT tuple-index r[1]; immutable clone = freezeSlice,
copying thaw = cloneSlice, unsafeThaw = alias. Luna implementing in
wt-0024-root-luna-array-views @49c862b5, w3 jars full-SHA verified.
PREFETCH OWNERSHIP: MINE (P1 running, owns PrefetchFamily/prefetch.json/
PrefetchCheck/fixtures-prefetch) — Luna stays off. Root second-lane offer
declined-by-occupancy. Arch 12.4 (prefetch initially target-defined no-op
where permitted, ReadWriteEffect + State# sequencing preserved, never
force/dereference) corroborates C2; recorded, no new approval loop.
C4 VALIDATED + ACCEPTED: trio table lines 631-633 ThrowsException
implemented=false; JSTG-V2 §8 names trio (:442-443); frontend
neverReturningRaisePrimops lists trio (Export.hs:532-539) with lifted
placeholder; RtsExceptions tagToEnum precedent (:75-98), Fiber.raise,
HsException.USER, raise# Spec/arms, Codegen control-effect branch
(:2270-2276) all confirmed; OUTROOT holds CONTRACT.md + 7 fetched pinned
sources only; zero C4 writes. READY accepted: control-effect subset with
HELD typed-ArithException matching (XU-D5, tagToEnum TC-R2 discipline).
P4 RAISE-IMPL dispatched (isolated worktree branch agent/grok/0024-raise,
OUTROOT /tmp/ka5-p4-raise): owns ExceptionFamily + exception.json deltas +
RtsExceptions placeholders + TopHandler arms (pinned Show texts) + NEW
RaiseCheck + NEW fixtures/raise/*; red-gate vs w3 jars. C5/C6 read-only
contracts dispatched (trace; CCS/counters). Heavy owner: none active.
STALE TERMINAL reconciled: orphaned owned managed_bash 'Show native
build error' (20min, never delivered output) stopped via work_stop
supervisor; a second reaped item (old mutatomic O0 probe, GHC-01928 in
stale output, terminated earlier) is superseded — ATOMIC evidence
(df3eccbc857983a3, 23/23) stands. No live owned shell work remains; no
unrelated process signaled.

## P2 failure + relaunch 2026-10-13 (UNCOMMITTED)

P2 (fpdecode) child failed INFRASTRUCTURALLY: model-stream idle timeout
(180s) during a single long denorm-loop reasoning block; session tail
sequences 460-463 confirm. Zero state left (no worktree/branch/OUTROOT/
files; tree verified clean of P2 writes). No task-content defect.
Relaunched as P2b (accepted): identical brief + incremental-work
instruction (worktree/skeletons first, short reasoning blocks, tool call
per step). Writer count unchanged (6/6).

## C6 CCS/counters ACCEPTED + P5 queued 2026-10-13 (UNCOMMITTED)

C6 contract (/tmp/ka5-c6-ccs/CONTRACT.md, 303 lines) validated: table lines
710-719 match EXACTLY (names/sections/effects/flags; GetCurrentCCSOp
implemented); vendor decls confirmed (:3913-3928, :4039-4045); CcsFamily
nullAddr emitter + argRepPoly :249 confirmed; profiling refusal boundary
confirmed (Admission ccs-singleton -> needFeature, SUPPORTED empty);
CodegenCtx.pushReturnFrameIfNeeded + enterNullary confirmed frozen. Zero
C6 writes; OUTROOT holds CONTRACT.md only. (First-action wrong-filename
read honestly reported and recovered; content cites correct paths.)
ACCEPTED: getCCSOf# implementable (getCurrentCCS# mirror, null token,
nonforcing); clearCCS# implementable (Codegen-owned transparent-apply
handler per C6 §5). BUILD RULING Q2 YES: standard slice under wave2/
R-pattern precedent (frozen ctx pair, no new RTS/Loader/frame), no
new-seam freeze owed. Setters MATERIALLY BLOCKED with governor Q1
(refuse-as-out-of-profile vs authorize accounting design) — decision
owed, not taken; no stub acceptable. P5 CCS-IMPL (2 ops: CcsFamily +
ccs.json deltas + NEW CcsOf/CcsClear Checks + fixtures; coordinator keeps
Specs/isControlEffect/family-list/regen/differential) QUEUED for the
next free writer slot — writers genuinely 6/6 (self+Luna+P1+P2b+P3+P4).
C5 still running.

## P3 OFFADDR integrated 2026-10-13 (18 ops, 484->502; UNCOMMITTED)

Author commit 798207ac (8 NEW files, correct author) reviewed emitter by
emitter: all 18 match C3 §4 + R-32/F-P1/F-B1/F-E1 rulings (8-bit via
readInt8Off/writeInt8Off + extension; 32-bit/Float via readWideCharOff/
writeWideCharOff; Float identity reinterpret, no arithmetic). Red-gate
verified (registered-red.log shows pre-wiring refusal).
Coordinator wiring: registerOffAddrFamily + 18 Specs (C3 §4 shapes) in
Primops.java; implemented-names/specs.tsv 484->502 (C-locale parallel
sort, verified); regen flips 18 table flags; s2b additive name-set
extension (golden file byte-exact, untouched).
GATES: check_primops PASS (byte-identical regen OK); s2b 9/9; A1 30/30;
OffAddrCheck 156 family cases + registered mode GREEN post-wiring.
DIFFERENTIAL (heavy token held): fixture corpus native O0==O1 6b47ba31
(8 lines; coordinator fix-forward: missing (+#) import — P3 could not
run GHC); entry corpus 41 arms native O0==O1 d6fc399f; JVM O0==O1==
native d6fc399f 41/41 (manual pipeline: frontend+compiler+link+run per
arm; closed unary entry links clean, no base pull); 18/18 primop
survival both levels. OUTROOTs /tmp/offaddr-diff-own + /tmp/offaddr-
jvm-own. Owed environmentally (R-precedent): jstg2-validate (jsonschema
absent; nix develop sandbox-blocked on fetcher lock) + sandbox-exec.
No Hello relink per slice (link blocker unchanged; relink batched for
post-queue).

## Luna-atomic reservation ACK + C5 ruling + D-STACK 2026-10-13 (UNCOMMITTED)

ACK (paths verified: MutVar.java + MutVarAtomicCheck.java exist): Root/
Luna owns ONLY those two files (takeR repair + checked regressions) in
wt-0024-root-luna-atomic-liveextent @77a4bbbc; ka5 writers stay off.
Atomic delta report /tmp/ATOMIC-INTEGRATION-DELTA-ROOT-REVIEW.md (10674B,
sha 6f48ba2b…) received; (A)=Luna runtime, (B)+(C)=ka5 compiler/
admission (resultRepPoly narrowing + result-rep negatives; swap-shape
isRef->LIFTED/UNLIFTED per weakBoxedShape) queued after P3 gates.
Luna arrayview 5b8bb705 READY in integration queue (terminal, zero
occupancy); author preserved through corrections (no ka5 rewrite of
Luna's 5 files; fixes via Root).
C5 VALIDATED (table 715-717, vendor :4011-4034, Trace.c gates, zero-sink
inventory confirmed) but R-TRACE-1 goes to GOVERNOR, not ruled inline:
(a) goal text explicitly reserves eventlog scope decisions; (b) NO
native backend erases (unlike PPC prefetch) — erasure is target-chosen;
(c) output-existence is unfalsifiable by our default-flag gates, unlike
R-32/F-P1/F-B1 (all differential/negative-falsifiable). Trace HOLD
pending governor; P6 NOT dispatched. Honest, no silent waiver.
D-STACK carrier/IPE design worker dispatched (read-only, accepted):
per-primcall semantic mapping + explicit-stack carrier design + IPE
emission + exact slice breakdown + conformance sketch; design only.
Live writers: ka5-self + luna-atomic = 2/6. Integration queue: P1 ->
P4 -> P2b -> P5 -> LunaArray (all delivered). P1/P3/P4/P2b/P5 terminal
(zero occupancy).

## Atomic (A)+(B)+(C) integrated 2026-10-13 (UNCOMMITTED)

(A) Luna commit 07f7aefd (MutVar.java takeR(0)/takeR(1) + 2 checked
regressions + checked raise/share fibers, correct author) reviewed
(minimal existing seam, no CAS/JMM/ABI change) + applied + verified:
MutVarAtomicCheck 26/26 (-Xverify:all) in ka5 build (was 23/23).
(B)+(C) ka5-owned Admission narrowing (failing-first: 8 negatives added
to committed MutVarAtomicEmitCheck, observed RED "swap ADDR value
admitted", then narrowed): atomicSwapShape isRef -> exact boxed
(LIFTED/UNLIFTED, weakBoxedShape precedent) for value + old; new
atomicModifyShape narrows BOTH modify doc results to source-lifted
(a/c :: Type); resultRepPoly declarations UNCHANGED (A1 bits
preserved). Gates: EmitCheck PASS, A1 30/30 (unweakened), s2b 9/9,
check_primops PASS, RTS 26/26. Counts unchanged (502).

## F-N2 seam ADOPTED + C7 dispatched 2026-10-13 (UNCOMMITTED)

F-N2 ADOPTED under BUILD (Root-authored exact seam, atomic-seam
precedent): NativeSegment getShort/setShort/getLong/setLong LE-
unaligned + Addr read/writeInt16/Int64Off (element-scale 2/8) + At
twins byte-offset + read/writeInt32OffAt (byte-offset 4); signed
16/32, raw 64, checked arithmetic, native/open-only, STATIC/PURE
refuse, WideChar unchanged, no registry/lifetime/JMM change. All
semantic content = already-ruled F-B1/F-E1/F-L1 on new widths; zero
new invention. RESERVED to Luna: Addr.java, NativeSegment.java, NEW
AddrCellCheck.java (isolated @77a4bbbc, narrow w3 javac/Java only,
no heavy). ka5 writers stay off; ka5 retains consumer OffAddrFamily
extension + wiring/differential AFTER seam freeze (P3-author reuse
candidate). PRECISION: readWordOffAddr# removes the Stack.Decode
$wdecodeLargeBitmap#0 leaf refusal only; the 8 stack primcalls still
need D-STACK's carrier design. No overclaim.
C7 exception-roots scoping dispatched (read-only, accepted): true
SomeException-wrapped representation slice (XU-D5/CP-2) — frozen-
interface verdict or exact freeze owed + transition plan.
Live writers: ka5-self + luna-fn2 = 2/6. Read-only: D-STACK + C7.
Writer slots open with exact reasons (trace/CCS-setters/FP-38/bulk/
Addr-valued/StablePtr all governor-held; 16/64-consumer after F-N2
freeze; exception-roots after C7). Integration queue unchanged.

## D-STACK design validated + D-STACK2 dispatched 2026-10-13 (UNCOMMITTED)

D-STACK DESIGN.md (§0-§2, 267 lines) validated: 13-primop chain
confirmed (StackClone.java:44); InfoProv adjacent members confirmed
(compile.log:561-563); getWordzh LATENT confirmed (primcall refs in
Decode JSTG sat wrappers — first-refusal masking real); zero tick
nodes confirmed (corpus grep); §1 purity/shape spot-checks confirmed
against sibling GHC cache (getWord pure, Stack.cmm lines match).
CORRECTIONS to ka5 diagnosis: family is 13+3 not 8+1 (5 latent
primcalls + lookupIPE/readAddrOffAddr# InfoProv adjacency; whereFrom#
separate); carrier = native-layout emulator over immutable Snapshot
(virtual word space + materialized StgInfoTable structs + IPE
registry + bitmap pool), NOT a raw walker; IPE content has NO JSTG
source (zero ticks) — conformance target is the default-flag
disabled path. No waiver/stub proposed. DESIGN TRUNCATED at S0c
(§3 S1-S7 + §4 + freeze questions missing — delivery cut). D-STACK2
dispatched (read-only, accepted): writes ONLY the remainder to
/DESIGN-2.md (separate small file). Sibling-cache caveat retained:
slices must re-verify byte-exactness vs pinned rev before coding.

## Atomic repair PASS + local commits 2026-10-13

Root bounded repair-delta review PASS (/tmp/ATOMIC-REPAIR-DELTA-ROOT-
REVIEW.md 2937B sha 2013725d… verified): A/B/C closed, Main source
hashes unchanged start/end, A1 declaration untouched. Standing commit
authorization received (coherent LOCAL commits required; no push).
Committed: 74d0cdb8 P3 slice, ac7abfef atomic repair, e317b0f7 goal
records. Others' staged files (Makefile, frontend_reuse x2) preserved
untouched. P4 caveat received (placeholder matching too broad; exact
Exception.Type capture forwarded to C7); full P4 report forthcoming.
Luna F-N2 implementing on 3 reserved paths. No push.

## F-N2 55-row split: Luna-16 reserved, P6+P7 dispatched 2026-10-13

Missing-OffAddr census reconciled EXACTLY: 73 missing = 55 in scope +
18 excluded (Addr-valued 6, StablePtr 6, Vec/SIMD templates 6).
Scope: F16 Luna 12 (Int16/Word16 element + Word8As), F64 ka5 30
(Int/Word/Int64/Word64/Double element + Word8As), F32BYTE ka5 13
(Word8As WideChar/Int32/Word32/Float + indexWideCharOffAddr). All 55
external names verified present+unimplemented with type sigs.
Word8As semantics confirmed = GHC AccessOps unaligned (N-byte cell
at byte offset, NOT single-byte+widen): element rows use Off
(scale), Word8As rows use OffAt twins (byte-offset); Double/Float
raw-bits only; Int/Word = 8-byte cells on this profile.
RESERVED to Luna-16: OffAddr16Family.java + offaddr16.json +
OffAddr16Check.java + fixtures/offaddr16/* + test_offaddr16 runner
(5 paths). P6-64 + P7-32byte dispatched (accepted, isolated
worktrees, compile-only helper checkout of 5c24352b, owned-NEW-files
commits). ka5 retains registrations/ABI/counts/integration/heavy.
Live writers: ka5-self + luna-16 + P6 + P7 = 4/6.
C2 LEVITY CORRECTION (found via P1 edge FAIL): prefetchValue vendor
decl is plain-a (lifted-only), NOT a_levpoly (touch# is the true
levpoly). Fixture WORD arms were source-invalid; fixed to reference
lanes (barr/a2) + WORD refusal pinned in runner + Check (fail-
closed, Codegen reference-lane guard is the true backstop).
argRepPoly arms retained as precedent-consistent harmless
over-acceptance (slot unread). No Codegen change needed.

## P1 PREFETCH integrated 2026-10-13 (16 ops, 502->518; 4cdfc754)

Author commit e00c1ac2 (7 NEW files, correct author) reviewed: 16 empty
emitters exact; red-gate verified. Coordinator wiring:
registerPrefetchFamily + 16 Specs + 4 argRepPoly arms; counts 518/518;
regen flips 16 flags; s2b additive sets; prefetch.json canonicalized
(A1 canonical gate). Fixture/Check corrections for the plain-a levity
finding (WORD arms -> reference lanes; WORD refusal pinned in runner
+ Check). GATES: check_primops PASS, s2b 9/9, A1 30/30, admission
10/10, PrefetchCheck direct 77 + registered 116. DIFFERENTIAL (heavy
held): 33-arm entry corpus native O0==O1 d743fcef; JVM O0==O1==native
d743fcef 33/33 (closed unary entry, manual pipeline); 16/16 survival
both levels. OUTROOTs /tmp/prefetch-diff-own + /tmp/prefetch-jvm-own.
Owed environmentally: jstg2-validate + sandbox-exec (R-precedent).

## P4 RAISE integrated 2026-10-13 (3 ops, 518->521; 9985cadc)

Author commit a43a2567 (17 files) hash-verified against Root prep
bindings (ExceptionFamily 1b38f0e3, RtsExceptions 8d65a760, TopHandler
7d416929). Prep docs read (correction first; hashes verified).
Corrections applied: RaiseFloat ScopedTypeVariables pragma; RtsExceptions
3x + RaiseHeldCatch fault-claim narrowed (no unconditional fault;
tag-1 may select; typed elimination HELD XU-D5); fixture + entry
(# #) -> void# spelling (former never parsed). Coordinator wiring:
3 Specs(1,1,[VOID],[LIFTED]) + isControlEffect + resultRepPoly arms;
counts 521/521; regen; s2b sets; spec_gen (# #)->VOID lane fix (trio
are the only unit-arg rows; zero effect on 518 existing rows).
GATES: check_primops PASS, s2b 9/9, A1 30/30, RaiseCheck 29/29.
DIFFERENTIAL (heavy held): 10-arm caught corpus native O0==O1
0e933df9; JVM O0==O1==native 10/10; uncaught exit=1 + identical
type-line/Show text (only progname prefix differs: jar name vs
argv[0], launcher artifact); 3/3 survival both levels. STAGED
SUBSET (no overclaim): catch#/seq/uncaught pinned; typed catch/
fromException NOT claimed (C7 owns design; AC4 not accepted).
OUTROOTs /tmp/raise-diff-own + /tmp/raise-jvm-own. Owed
environmentally: jstg2-validate + sandbox-exec.

## Reg-suite upkeep committed 2026-10-13 (69e33146)

Operator-ordered promotion: 10 entry sources (OffAddr/Prefetch/Raise
Slice+Entry+NativeMain + RaiseUncaughtMain) promoted hash-identical
(10/10 verified) to fixtures/<family>/; 3 cases wired (offaddr,
prefetch, raise; accepted, full java/native/febuild/diff legs with
correct subdir paths); --haskell modes added to all 3 Checks and
verified byte-identical on retained jars/corpora. Manifest upkeep:
widemul proven->accepted (same shape+passing evidence as accepted
peers) + wordarithmetic tag enabled (FAMILIES is filter vocabulary
only); mutvar-atomic families enabled + 23->26 leg/evidence update
(bound to repair 07f7aefd + Root PASS 2013725d). --list GREEN 18/18.
Narrow wiring proven (java pass, heavy skip, sandbox-disabled honestly
marked NOT acceptance-grade: nested sandbox-exec denied in this
shell — environmental, same class as jstg2 owe). Acceptance evidence
remains the bound direct runs (d6fc399f/d743fcef/0e933df9). No heavy
run, no pointless rerun. FLAG (pre-existing, out of scope, not fixed):
widemul heavy legs reference root-level {fixtures}/WideMul*.hs but
sources live in fixtures/widemul/ (would fail under --permit-heavy).

## catchSTM ACK + P8 dispatched; atomics pending 2026-10-13

catchSTM prep hash VERIFIED (49f9a877). Integrator verified all
load-bearing inferences (StmTxn parent/merge/finish+Outcome,
Fiber.currentTxn, AsyncUnwind cases, USER/STM_RETRY split,
enterNullaryAction, catchSTM refused). ACKED under BUILD (narrow,
native-pinned, differentially-falsifiable, no new mechanism):
CatchStmFrame + child-discard rollback + merge/conflict-rerun +
retry/async-handler-skip + parent-scoped handler via continuation
frame (ADR 0018); no RTS type test. P8 dispatched (accepted):
owns NEW CatchStmFrame + CatchStmCheck + fixtures/catchstm/*;
ka5 keeps StmFamily/Primops/Codegen/AsyncUnwind/table/differential.
ByteArray13 atomics prep HASH MISMATCH (computed 3f10d1c4 vs Root
3ecc976a): NOT consumed; Root to rebind. Atomics decision awaits
the required fresh bounded adversarial review (INV-RTS-004) in any
case — no writer until review + freeze. Luna-16 b05 READY queued.
Live writers: ka5-self + P8 = 2/6 (Luna-16/P6/P7 terminal).

## Hello stack-observability diagnosis 2026-10-13 (BUILD-frozen; no criteria change)

EXACT PATH (16 bindings, BFS over program.jar.building manifest refs from
Main.main; Linker.reach DFS semantics confirmed in
jvm/rts/src/ghcjvm/rts/Linker.java:366 — first refused popped fails link):
Main.main -> Main.main1 -> FD.stdout -> $wstdHandleFinalizer ->
ioe_finalizedHandle -> Exception.throw -> toExceptionWithBacktrace1 ->
Backtrace.collectExceptionAnnotation -> collectExceptionAnnotation1 ->
collectExceptionAnnotationMechanismRef ->
defaultCollectExceptionAnnotationMechanism ->
defaultCollectExceptionAnnotationMechanism1 ->
$fExceptionAnnotationBacktraces -> displayBacktraces ->
$wdisplayBacktraces -> Stack.Decode.$wdecodeStackWithIpe REFUSED
(refusal: use of refused unpackStackFrameWithIpe#0 <- lvl14#0 <-
primcall getStackFieldszh; link.err.log verbatim).

ARCHITECTURAL FACT: GHC.Internal.Exception.throw routes through
toExceptionWithBacktrace, so EVERY program linking throw (all --io
programs via IO error/finalizer paths) statically pulls the whole
stack-decoding family. Cold-path/DCE arguments do not apply: the linker
links all manifest-reachable bindings without elimination.

ROOT-CAUSE SET (Stack.Decode, 12 refused of 140 manifest bindings;
compile.log lines 590-601): 8 foreign primcalls — getStackFieldszh,
getStackInfoTableAddrzh, getStackClosurezh, getInfoTableAddrszh,
advanceStackFrameLocationzh, getLargeBitmapzh, getBCOLargeBitmapzh,
getRetFunLargeBitmapzh — plus 1 primop leaf: readWordOffAddr# (in
$wdecodeLargeBitmap#0; covered by C3's MM contract). The 8 primcalls
read native GHC stack memory + info tables + bitmaps, which do not
exist on the JVM; per INV-STACK-001/002 a conforming implementation
needs a JVM stack-observation carrier over the explicit Haskell stack
plus IPE metadata emission (RTS walker + compiler emission + metadata
format). This is a manifest-blocked BACKEND FAMILY, not a primop slice.

DECISION (frozen under BUILD): (1) stack-observability is recorded as a
manifest-blocked backend family with the exact membership above; (2)
Hello --io run stays BLOCKED on it — no waiver, no stub, no fallback
semantics invented here (displayException output is observable;
degraded-absence backtrace semantics would be a compatibility-claim
change = governor/ADR scope, explicitly NOT taken); (3) unblock
criteria, in order: (a) C3 MM contract implemented for the
readWordOffAddr# leaf, (b) governor/ADR stack-observation carrier
design (explicit-stack walker + IPE emission) covering the 8
primcalls, (c) differential-conformance criteria for backtrace output;
(4) this family sits on EVERY --io program's critical path, above
other backend families. Evidence retained: /tmp/atomic-hello-own/
compile.log, link.err.log, program.jar.building (+ extracted pjb/).
UNCHANGED: criteria, oracles. No push.

## P2b FPDECODE integrated 2026-10-13 (3 ops, 521->524; 8974106e+7b649f32+fd6d590e)

Author bytes 9cb89016 (branch agent/grok/0024-fpdecode) verified
byte-identical on all 8 paths (direct cherry-pick blocked by
pre-existing staged tree state; checkout+commit instead, trailered).
Result order verified against pinned primops.txt.pp:1273-1278
(sign, man_high, man_low, exp); FLOAT/DOUBLE long-slot lanes match
emitter lload use (EmitterSupport.loadFloat precedent).
Coordinator wiring: 3 Specs (decodeDouble_2Int# (1,4,[DOUBLE],
[INT,WORD,WORD,INT]); decodeDouble_Int64# (1,2,[DOUBLE],[INT64,INT]);
decodeFloat_Int# (1,2,[FLOAT],[INT,INT])) + implemented-names/specs.
tsv + regen (524 rows).
GATES: check_primops PASS (524 exact, byte-identical regen); s2b 9/9
via additive set extension (golden byte-exact; a mistaken --regen was
immediately reverted, doctrine additive-only); A1 30/30;
FpDecodeCheck family 278/278 + registered GREEN post-wiring.
DIFFERENTIAL (heavy token held): native O0=66986912 O1=2e493761
differ ONLY at indices 0/4 with stale-stack garbage (481040551416 vs
4311650864; 481040565953 vs 481040564425) — FPEXACT-001 native-defect
claim empirically confirmed, no tolerance invented. JVM O0==O1
e151b2aa 160/160 zero failures; JVM/native exact 158/160 + reviewed
pins 0->1, 4->-1; 3/3 survival both levels. OUTROOTs
/tmp/fpdecode-diff-own + /tmp/fpdecode-jvm-own (+ run_all.sh).
REG CASE (same batch): reg_cases/fpdecode.json accepted (double,
float) with undef [0,4]; FpDecodeCheck --haskell mode (in-process
link+run, pins asserted, exit 0 both levels, O0==O1); --list 19/19;
narrow direct=pass (compiler-test jar rebuilt; heavy skips, no second
heavy job). jstg2-validate + sandbox-exec owed environmentally
(suite-wide). No push.

## C7/D-STACK2 validated; atomics bound; JMM review + P8 queued 2026-10-13

C7 CONTRACT.md (416 lines, /tmp/ka5-c7-excroots/) read complete.
Verdict DESIGN/FREEZE OWED, NOT implementable on frozen interfaces;
implementation belongs to Goal 0026 AC4; freeze F0-F6 owed; designs
(A) conditional-recommended, (B) blocked, (C) rejected. No 0024
writer. D-STACK2 DESIGN-2.md (242 lines, /tmp/ka5-dstack/) read
complete: S0c + S1-S7 + gates G1/G2/G3 + Q-DSTACK-1..8 all
governor-answerable; writers NOT ready until governor answers.
Atomics prep rebound to Root-recomputed 3f10d1c4 (7686B, verified);
required fresh JMM adversarial review dispatched (RO) and DELIVERED
(/tmp/ka5-atomics-jmm/REPORT.md) — validation next, no decision yet.
Stale managed terminal (GHC-48099 probe, zero live state) stopped
per Root reconcile order. P8 catchSTM# DELIVERED (cbab993e, 13 new
owned files, branch agent/grok/0024-catchstm) — queued for
integration after P5/LunaArray/helpers/P7/P6/Luna16. Writers 0/6
active (P8 terminal, JMM RO terminal); integration continues
serially, one heavy at a time. No push.

## P5 CCS integrated 2026-10-13 (2 ops, 524->526; eed7cf0b+0c75f42e+7c1f309f+e5c47287)

Author bytes da6cec8c (branch agent/grok/0024-ccs) verified
byte-identical on all 12 paths (checkout+commit; cherry-pick blocked
by pre-existing staged tree state). Pinned types verified
(primops.txt.pp:3910-3922). Coordinator wiring: getCCSOf#
(2,2,[LIFTED,VOID],[VOID,ADDR]) + argRepPoly(.,0); clearCCS#
(2,2,[LIFTED,VOID],[VOID,LIFTED]) + isControlEffect +
Codegen.buildHandlers CcsFamily entry (alphabetical).
POLY CORRECTION (fail-closed gates bit): A1 derived
res_poly[1]=True for clearCCS# (bare `a` in pinned signature) vs C6
§5 no-poly line + Check pin. Ruled for the gate: repo's mechanical
bare-var rule is uniform (tagToEnum#/catch#/keepAlive# precedent with
plain `a`/`b` results; C6's own getCCSOf# ARG ruling agrees for the
identical bare `a`). resultRepPoly(clearCCS#,1)=true; handler guard
widened to any single non-void result (catch# precedent: no
result-rep guard); Check pins/plants corrected (poly pin, 3
result-lane plants flipped to admit, admitted() guard helper using
past-guard NPE/IAE as the admission signal with full emission
covered by execs). Honest documents always declare LIFTED (GHC
`a :: Type`); over-admission unreachable, same exposure as catch#.
GATES: check_primops PASS (526); s2b 9/9 (additive set + new
generate_ccs_coverage T/NT docs for SG3-7, golden byte-exact); A1
30/30; CcsOfCheck 13+24, CcsClearCheck 23+18 GREEN; emitrun 4/4.
DIFFERENTIAL (heavy token held): Of native `1` O0==O1 4355a46b, JVM
O0==O1==native (bottom never forced — hang would trip timeout);
Clear native `42` O0==O1 084c799c, JVM O0==O1==native; 2/2 survival
both levels. OUTROOTs /tmp/ccs-diff-own + /tmp/ccs-jvm-own.
REG CASE (same batch): reg_cases/ccs.json accepted (2 direct + 2
native + 4 febuild + 4 diff, undef null); both Checks gain --haskell
modes (explicit throws, exit 0 all 4 jars); FAMILIES +ccs; --list
20/20; narrow pass, heavy skips. jstg2-validate + sandbox-exec owed
environmentally (suite-wide). No push.

## JMM adversarial review VALIDATED 2026-10-13 (no writer; decision owed)

REPORT.md (238 lines, /tmp/ka5-atomics-jmm/) read complete. Input
integrity verified by reviewer (3f10d1c4 MATCH, 6 file hashes match,
Temurin 25 pin confirmed, 13 atomics absent from emitters/claims).
Verdicts: B1 NEEDS-DECISION (SC row writable for word/32/64 + 4 exact
questions: SC-vs-acqrel, atomic-vs-plain RACY classification, narrow
deferral, seed/N); B2 BLOCKED (split heap/direct + racy selector +
non-atomic transitions; BA-L6 fails by construction; attacks
A2.1-A2.5); B3 BLOCKED (bounds TOCTOU + realloc + mixed-width spec
gap + unproven alignment; B3-Q1/Q2/Q3); B4 BLOCKED (no short VH
CAS/RMW either rep, no pinned byte VH path; escapes E1 emulate/E2
FFM/E3 bounded-unsupported each need proof+ADR); helper API
NEEDS-DECISION (7 freeze questions). Prep's heap-led "possible
subset" REJECTED as framed (B2/B3 block even that; heap-only+pinned-
refusal needs likely-fatal bounded-unsupported ADR). Minimal litmus
BA-L1/L2/L3/L5/L6/L7/L8/L9 + BA-S1/S2/S3/S4 delivered with harness
discipline (hand-rolled, frozen seed, N>=1000, failing plants).
Cheapest honest scope: B1 row + B2 redesign/UB-confinement + B3
classifications first; narrow refused behind B4.
RULING: no atomics writer dispatched. B2/B3/B4 need design decisions
governor/ADR scope; B1 needs its 4 questions answered. Forwarded to
Root as the decision input; INV-RTS-004 review obligation satisfied,
decision explicitly NOT taken here. No push.

## F-N1-narrow RULED + Bulk/setAddrRange# contract frozen 2026-10-13

Small technical ruling (no ceremony; F-B1/F-E1/F-L1 already ruled):
setAddrRange# (T492, Hello 6) needs only the entry shape. RULED:
`public void Addr.setRange(long len, long byteValue)` (instance; dst
is the receiver, offset inside per C3 bulk note). NATIVE-only
(PURE/STATIC refuse, Addr.java:247-260 precedent); len<0 ->
IndexOutOfBounds (F-B1); token+len overflow-checked; base must be
in-span-or-end-exact even for len==0 (fail-closed, setRange mirror);
fill byte = low 8 bits (C unsigned-char conversion); FFM span faults
surface as IndexOutOfBounds (Addr.java:281-293 precedent); no
keepAlive fence (F-L1). Method descriptor frozen:
`ghcjvm/rts/Addr.setRange(JJ)V` (Addr Loader-allowlisted; no Loader
change). Spec (coordinator): setAddrRange# (4,1,[ADDR,INT,INT,VOID],
[VOID]); no poly; no control effect; parks false. Claim:
SetAddrRangeOp {false,false,false} in NEW bulk.json. Emitter (NEW
BulkFamily): aload+lload+lload+invokevirtual. Copy-row F-N1-broad +
F-O1/F-O2 + cross-owner rule stay owed (bulk6 prep incoming; not
duplicated here). RTS method implemented inline by coordinator with
the F-N2 batch (Addr.java collision otherwise); compiler slice is a
disjoint NEW-files-only writer (BulkFamily/bulk.json/BulkFillCheck/
fixtures/bulk/; family exec stubs mirror P6/P7 precedent for the
not-yet-integrated RTS entry; registered mode is the failing-first
red). No push.

## Q4-YES explicit recommendation + minmax4 transfer manifest 2026-10-13

Q4 is unanswered (correction 0cd0e21a: the conditional Governor YES
was a QUESTION). RECOMMENDATION (explicit, technical): YES — adopt
P1-P5 + JVM facet as the minmax target contract. Grounds: (1) vendor
explicitly unspecified for equal/NaN operands (txt.pp:1133-1148,
1315-1330); (2) native backends already disagree with each other
(x86-MINSD 2nd-operand vs ARM-FMIN -0/+0; ARM non-NaN vs JVM NaN) —
no single native behavior exists to match; (3) JVM Math.min/max is
IEEE 754-2019 minimum/maximum, a conformant selection; (4) P1/P4/P5
retain exact raw-bit comparisons (no tolerance); P2 predicate-only
is vendor-licensed observation, not laundering; P3 JVM-facet exact
in family mode, observation-only in Haskell mode; (5) no native
claim waived (all native observations + x86/ARM differences
retained). Precedent: FPEXACT-001 narrow target pin. Recording YES
(or an alternative explicit rule) is the governor's one-word
signature; selection policy stays unfrozen for dispatch until then
(genuine hold, preserved).
TRANSFER (prepped, launches on YES): source is the active 7-op
author WT `.muse/worktrees/subagent-v2-01a112d4-...-01a13301-ef0b-7712-b896-349e4a08fdc4`
@60b1346b (verified HEAD + hashes 20c24b9c/c1e07dba; no staged
diff): MinMaxDecodeFamily.java + MinMaxDecodeCheck.java (4 min/max
+ 3 decodes) + fixtures/minmax-decode/ + FpExactSlice.hs
(e7a8a841, matches /tmp oracle) + NativeMain. SPLIT RULE (P2b
already owns the 3 decodes in Double/FloatFamily): transfer ONLY
the min/max-4 emitters + claims + checks + fixtures; decode rows
stay P2b-owned (no duplicate claims/specs). Writer owns the
mechanical split + NEW-file placement; numeric author stays owner
through acceptance fixes; coordinator owns Spec/registration/
counts/differential. No push.

## D1 delay# validated + 6 answers recorded; writer dispatched 2026-10-13

D1 CONTRACT.md (92 lines) + OBSERVATIONS.md (141 lines) read
complete. Load-bearing cites verified in-tree: TimerService.arm
:108 + blockedOn :126; Scheduler.timers private :64 with NO getter;
Dispatcher BLOCK arm + RC-2 :111-116; RootSnapshot timer pairing
:694-700; touch# Spec shape; MVar blocking-stub + handler precedent.
Verdict IMPLEMENTABLE-AS-IS ACCEPTED with the exact freeze (3 new
files + new tests; Codegen-owned Handler, MVar precedent; refusing
emitter; claim {owned, !effect, parks}; 3 shared micro-edits mine).
Governor answers (small technical, recorded inline): (1) Main.runIo
idle pump OUT of slice; production lone-delay resume is a RECORDED
LIMITATION (EXIT_FAULT), follow-up noted for 0010-timers territory;
(2) YES ceiling+clamp+sat pending differentials (contradiction ->
explicit revision, INV-TEST-003); (3) YES delay# 0 = park-and-fire
(yield >=once); (4) YES public Scheduler.timers() getter (no
behavior change); (5) YES inherit timer ALWAYS_LIVE + pairing rule
(no snapshot change); (6) YES hot-spin acceptable until deferred
sleep-until-deadline (no sleep exists anywhere today; TimerService
touch deferred). delay# writer dispatched (isolated, NEW-files-only:
Delay.java + DelayFamily.java + delay.json + tests). No push.

## Q4-YES RECORDED inline 2026-10-13 (minmax target selection)

Authorized inline (Root: routine vendor-permitted selection, no
packet wait). DECISION: YES — adopt P1-P5 + JVM facet as the
minDouble#/maxDouble#/minFloat#/maxFloat# target contract.
Justification: (1) vendor explicitly permits either operand on
equal/NaN (verified primops.txt.pp:1133-1148, 1315-1330);
(2) native backends already disagree with each other (x86-MINSD
takes 2nd operand incl +0 over -0; ARM-FMIN returns -0/+0; ARM
returns non-NaN where JVM Math returns NaN) — no single native
behavior exists; (3) JVM Math.min/max is IEEE 754-2019
minimum/maximum, a conformant selection; (4) P1/P4/P5 retain exact
raw-bit comparisons (no tolerance); P2 self-inequality predicate is
vendor-licensed observation; P3 JVM-facet exact in family mode,
observation-only in Haskell mode; (5) no native claim waived (all
native observations + x86/ARM differences retained). Bindings:
/tmp/fpexact-oracle/FpExactSlice.hs P1-P5 header; C1 CONTRACT
Q4 P-predictions (all five CONFIRMED). Precedent: FPEXACT-001
narrow target pin. Transfer of the coded minmax4 (7-op author WT,
hashes verified 20c24b9c/c1e07dba) dispatched to the retained
numeric author as a mechanical 4-row split (decode rows stay
P2b-owned; no duplicate family/check/fixture). No push.

## Luna arrayview integrated 2026-10-13 (6 ops, 526->532; c7d154d0+50ce7bf7+9555750c+b5a5e753+eff5313b+bafdc6a3)

Author bytes 5b8bb705 (branch agent/grok/0024-root-luna-array-views)
verified byte-identical on all 5 paths. Pinned types verified
(txt.pp:1613-1614,1649-1650,1682-1683,1814-1815,1854-1855,1887-1888).
Coordinator wiring: cloneArray#/cloneSmallArray# (3,1) pure;
thawArray#/thawSmallArray# (4,2); unsafeThawArray#/
unsafeThawSmallArray# (2,2); carriers UNLIFTED; no poly (no bare-a
positions); no effect; ARRAY_FAMILY set untouched (R2 precedent).
Coordinator-owned ArrayViewExec.hs closed entry (6 arms,
realWorld# threading; Luna shipped none). Fix-forwards (author
preserved): NativeMain layout braces (GHC-58481); Exec imports.
GATES: check_primops PASS (532); s2b 9/9 additive; A1 30/30;
ArrayViewCheck 32+32 GREEN.
CODEGEN BUG (failing-first): pure-clone arms faulted `ENTER of
non-closure: HsArray` exit 4 — bindAndDispatch entered all ref-lane
poly/alg scrutinees. Fix: single UNLIFTED/ADDR binder skips enter;
LIFTED/BOXED authoritative; op fallback only under void binders
(Root/Luna scoped review 7787442c consumed; Admission
binder-vs-result consistency still owed). Adjacent positives: TL9
Q14/Q18 JVM legs pass (thunk forcing intact); s2b 42-fixture golden
green (no blast radius). TL9 native legs fail environmentally
(iconv -L missing, pre-existing, untouched).
DIFFERENTIAL (heavy token held): native arrayView (2,2,4,2,2,4)
O0==O1 debbf19c; JVM 6 arms O0==O1 0a7675f2 byte-equal values;
6/6 survival both levels. OUTROOTs /tmp/av-diff-own + /tmp/av-jvm-own.
REG CASE (same batch): reg_cases/arrayview.json accepted (direct +
registered + native + 2 febuild + 2 diff, undef null); --haskell
mode (native tuple parsed as oracle, reprinted byte-exact) is the
durable ENTER-fault regression; FAMILIES +array; --list 21/21;
narrow pass, heavy skips. jstg2-validate + sandbox-exec owed
environmentally. No push.

## D-STACK first-slice ADOPTED 2026-10-13 (report 6270377b; parallel walker/images)

Root/Luna decision review (9988B, hash verified, read complete)
ADOPTED as the working freeze. ADOPT corrections 1-6 (kind-only
mapping fails: exact Info identities; APPLY=RET_SMALL with real arg
bitmap, RET_FUN GC-only; MASK info-only; PROFILE!=ANN + no
fabricated STM/Profile fields; pool via pinned-ByteArray bridge, no
global strong snapshot map; Snapshot/Cursor tracer classification
owed before weak/reachability claims) and Q1-Q8 resolutions (frozen
(structAddr,structAddr+16) registry keyed by second; N=58 packed
small + large floor(n/64)+1 span; RET_BCO/RET_FUN checked faults
under tested never-emit; empty-registry tri-state; structured
source/provenance + std UTF-8+NUL CString; F-A2 separate;
lookupIPE real registry; whereFrom# off-path). REJECT: DESIGN/2
sequential S1-S7; fabricated native fields; blanket emptyIPE from
tick absence; G2 raw-frame parity (criterion stays display-output
backtrace; differences reported, never normalized).
FROZEN shared layout/carrier API (12 entries, exact descriptors +
cursor/layout semantics per report §API; in-chunk advance keeps
token; terminal/bottom rules; wrong-lane/offset faults; Stack-size
honestly labeled virtual chunk words). OWNERSHIP: Root/Luna
RESERVED walker+layout+smallbitmap (NEW StackDecodeCursor/Layout/
Walk/SmallBitmap + NEW Checks; entries getStackFields,
getStackClosure, getWord, getUnderflowFrameNextChunk,
advanceStackFrameLocation, getSmallBitmap) in isolated Root/Luna
WT. Coordinator dispatched the disjoint images writer (NEW
StackDecodeBitmapPool/Itbl + NEW Checks; entries getInfoTableAddrs,
getStackInfoTableAddr, getLargeBitmap; HSC size72/prov8/descriptor
prov+8/CString 0/16/24/32/40/48/56; pool rule per correction 5).
Coordinator keeps: StackDecode facade, Snapshot/tracer integration
(correction 6, before any weak/reachability claim),
Admission/Codegen/Loader, Spec/table/regen, Make, goal/ADR. IPE
producer/materializer + F-A2 stay disjoint later owners. No push.

## Atomic-word UNLOCK adopted 2026-10-13 (report 31e20fb2; ADR 0022)

Root capability repair (8428B, hash verified, read complete)
ADOPTED. Pinned-JDK correction accepted as FACT: byte[] int/long
stronger modes UNSUPPORTED on Temurin 25.0.3 (probe-confirmed;
prep/review inference retracted); FFM aligned long[] heap AND
direct int/long modes PASS (evidence retained
/tmp/root-atomic-word-capability/). DECISIONS (bounded, recorded in
ADR 0022 Proposed + GOAL-0011-MEMORDER rows): (1) canonical heap
storage = aligned long[] (checked ceil, exact slice, padding
inaccessible; direct base8 pad-then-slice); (2) Pin-monitor JMM row
(Pin encloses guard+bounds+selection+one VH op; plain paths guarded
too; explicit monitor-HB strengthening; INV-RTS-004 SC row);
(3) payload() snapshot semantics AUTHORIZED (all 6 in-repo callers
verified read-side tests/fixtures; no production caller; no shim);
(4) exact ten-entry seam frozen (ByteArray int-BYTE offsets +
ByteArrayOps Object/long lanes, descriptors per report);
(5) narrow8/16 + Nand HELD both reps (separate proof, not blockers);
native-pointer concurrent interop UNQUALIFIED, explicitly not UB;
ContentsCheck shrink->pin->grow replacement + detached-Addr
behavior preserved. B2/B3 attacks resolved per report (single-copy
+ Pin lifecycle; BA-L7 chronological). Runtime writer dispatched
(ByteArray.java + ByteArrayOps.java deltas + NEW
ByteArrayAtomicCheck + litmus BA-L1/2/3/5/6/8 + chronological BA-L7
fixed seed N>=1000 + ContentsCheck/MemCheck; disjoint from all
active writers). Compiler slice (ByteArrayFamily + bytearray.json +
Haskell fixture + differential) follows runtime delivery. No push.

## F-N2 helpers integrated + setRange inline 2026-10-13 (no count change; 900a5d8e+73b58c54+109b45d9)

Luna F-N2 bytes applied in order (3e4fd70a then 5c24352b, branch
agent/grok/0024-root-luna-addr-cells), final bytes verified
identical to 5c24352b: Addr.java + NativeSegment.java + NEW
AddrCellCheck.java (16/64/byte-offset-32 scalar cells, signed16/32/
raw64, LE-unaligned, checked scale/add, owner/profile/fullspan).
AddrCellCheck green. Inline F-N1-narrow entry (frozen contract,
B1 RTS mine per Root): Addr.setRange(JJ)V + NativeSegment.fill
(low-8-bit fill; NATIVE-only; negative/overrun/past-end IOOBE
before any write, overflow-safe; end-exact zero-len no-op; FFM
faults surface; no fence) with durable positives+negatives in
AddrCellCheck (fill/sub/low8/zero-len/overruns/preservation/
pure/static/closed). Probe 58/58. RTS helper batch only: no Specs,
claims, counts, or table changes (532 holds); P6/P7/Luna16/B1
consumers integrate against these entries. No push.

## D-STACK layout seam FROZEN 2026-10-13 (Root/Luna walker started)

Root/Luna walker implementation verified started in isolated
/Users/angerman/Projects/zw3rk/jvm-ghc-wt-0024-root-luna-dstack-walk,
branch agent/grok/0024-root-luna-dstack-walk @909e0d88 (this
coordinator's adoption commit): exactly the 5 reserved NEW files
(StackDecodeCursor/Layout/Walk/SmallBitmap + StackDecodeWalkCheck),
zero shared edits. Reservation respected.
PUBLIC LAYOUT SEAM (frozen inline to prevent image/walker offset
disagreement; forwarded to the images author before any layout
consumption): StackDecodeLayout.frame(Object token, long
headerOffset):FrameView; immutable nested FrameView with info():Info,
start():long, size():long, wordCount():int, refCount():int,
words():long[], refs():Object[], bitmapWords():long[] (defensive
copies); StackDecodeLayout.chunkWords(Object token):long. Frame =
header 1 + actual copied words + refs; STOP 1 / UNDERFLOW 2.
Native-type selection belongs to the image/coordinator adapter using
exact Info identities. getStackFields is ONLY the checked
zero-extended chunk virtual stack_size (Decode.hs:204-211) — no
type/id flag encoding. Six-entry caller tokens + result banks per
report 6270377b hold. Root internal helpers stay private; Root
compiles narrow-only vs immutable w3 parent jars or needed existing
source; Java stack/snapshot tests are NOT Hello/native
qualification. No push.

## Build note 2026-10-13 (frontier bindings S1/S2/S3; no criteria change)

Source: read-only frontier /tmp/ROOT-PRIMOP-READY-FRONTIER.md (07997a7e,
7,950 B) + Root OffAddr16 delivery b05e95f1 (12 Int16/Word16 names,
queued for integration; excluded from new assignments). No new approval
machinery; bindings only.

- S1-CARRIER (StablePtr3; Root/Luna reserved): StableTable.StablePtr is
  the ADDR-lane carrier; NEW StablePtrOps wrapper (make/deRef/equal,
  frontier descriptors); argRepPoly make arg0, resultRepPoly deRef
  result1 (levpoly); deref never enters payload (Cmm 2126-2141); Addr
  casts/native transport of StablePtr values refused at the boundary.
  F-S1/F-S2 holds REMAIN for Foreign.StablePtr free/casts.
- S2/S3-COPY-PROFILE (AddrCopy2 + ByteArrayAddrCopy3; Muse W5): NEW
  AddrCopyOps + ByteArrayAddrCopyOps (frontier descriptors); native
  dests required; STATIC source lawful incl NUL; PURE refused;
  closed/bounds refused; zero-len in-span-or-end-exact OK, past-end
  refused (B1 precedent); cross-owner lawful; both S2 rows
  overlap-correct (NonOverlapping overlap stays caller-contract,
  implementation defensively correct); S3 snapshots under Pin, no
  unlocked dest writes; native-pointer concurrency bypassing Pin
  UNQUALIFIED (ADR 0022 D5). F-N1-broad/F-O1/F-O2 holds REMAIN for
  other bulk.
- Rejected dispatches (standing): spark/par/getSpark/numSparks (needs
  frozen scheduler integration contract; pending() unsynchronized);
  addr2Int#/int2Addr# (toInt/fromInt refused); waitWrite# (no
  waitWritable entry); trace* (no runtime); Nand/narrow CAS (ADR 0022
  D5). W3-spark cancelled; W4 casts dropped; W2 respawned narrowed
  (offaddrwide 9 names, no Int16/Word16).

## Build note 2026-10-13 (facade ownership revision; no criteria change)

First-slice assigned StackDecode.java to Muse alone. Operator steer
permits revising where frozen helpers permit: all nine callee entries
are frozen in-tree (walker 9158eb51 + images 374b5c18), so the
mechanical NEW-only composition (StackDecodeFacade.java +
StackDecodeFacadeCheck.java) is delegated to writer ka6-w7-facade
under the frozen nine-entry contract. Coordinator keeps:
Snapshot/tracer integration, BCO/RET_FUN getter entries (#7/#8/#11
/#13), Admission/Codegen/Loader, Spec/table/regen, Make wiring,
goal/ADR adoption.

## Build note 2026-10-13 (16-agent workflow launch; batch plan)

Owner request: maximally concurrent primop workflow. MEASURED LIMIT:
root pool 8/8 (me + 7 children); 9 further spawns rejected
root_capacity_exhausted, retried as slots free (new command_ids).
Active writers 2/6 (me shared-files + ka7 compact NEW-only); Root 0.

Admitted now: ka7-wcomp-compact (writer, isolated) + read-only
r01-simd, r02-bco, r03-conc, r04-trace, r05-cont, r06-ipe.
Rejected-retry queue (priority): r11-p7r16review, r14-remainder,
r09-mathprep, r12-queueverify, r15-sparkbind, r13-helloroute,
r07-addrcas, r08-aslanes, r10-resurrect.

Current batch (sole shared-file owner: Muse): P6 ac178d1a (30) +
P7 07455ec9 (13) + Root16 b05e95f1 (12) -> 547->602, then X1/M1/P8/
staged-math38/W1-seam/W5-copy5/W6-atomic9/W7-facade. Batch checks:
per-slice author checks + compiled-Haskell/native differentials
under one-heavy lease; shared build/inventory/spec + broader gates
once per assembled batch; reuse exact-bound passed evidence.
Next integrated batch: queued55; Hello milestone after facade
integration + emission/tracer + startup-hello legs.

## R-TRACE-1 scope authorization + Etc trace trio freeze 2026-10-14

R-TRACE-1 (eventlog scope, reserved since 2026-10-13 C5): the operator
authorized BUILD on the user-event trio with real-semantics
requirements (enabled observability, native-defined disabled behavior,
bounded Addr/lifetime — no always-noop). The exact bounded-sink policy
below is the COORDINATOR's frozen choice under that authorization, not
an operator-selected policy. Goal 0024 implements the trio ONLY —
`traceEvent#` (715), `traceBinaryEvent#` (716), `traceMarker#` (717)
— against a bounded in-memory sink. No `.eventlog` file writer, no
stderr text mode, no DTrace, no scheduler/GC/system-event tracing, no
RTS flag plumbing in this slice. This freeze is the writer contract;
widening it needs a new ruling, not writer initiative.

Pinned native contract (GHC `2c2ebfa8`, immutable):
`rts/PrimOps.cmm:2562-2621` (`stg_traceEventzh`, `stg_traceBinaryEventzh`,
`stg_traceMarkerzh`; TRACING/DEBUG-way ccalls, out-of-line) and
`rts/Trace.c:815-865` (`traceUserMsg`, `traceUserBinaryMsg`,
`traceUserMarker`). Gate-before-read is native-defined: `if
(eventlog_enabled && TRACE_user)` guards the post; a disabled gate
never dereferences `msg` (no strlen, no fault, no output). Enabled
posts copy the payload (`EVENT_USER_MSG` NUL string, `EVENT_USER_MARKER`,
`EVENT_USER_BINARY_MSG` with explicit size). The stderr arm is
DEBUG-way-only and out of scope; we mirror the TRACING-way behavior.
Vendor doc rows `primops/vendor/primops.txt.pp:4009-4034`.

SINK (frozen coordinator choice; CORRECTED per trace source review):
one new RTS file owns storage + entries. Single payload cap
TRACE_BYTES_MAX = 65535 (mirrors EVENT_PAYLOAD_SIZE_MAX =
STG_WORD16_MAX, EventLogFormat.h:145). BINARY path mirrors native
exactly (EventLog.c:1069-1077): `len < 0 || len > 65535` rejects
BEFORE any read — no event, no Addr contact, rejection counted
(negative Int# IS huge size_t natively and hits the same check; there
is no native crash to be "equivalent" to — never claim
crash-equivalence). STRING path: bounded NUL scan to 65536 (one past
the cap); NUL at len <= 65535 emits, otherwise DROPS + counted (native
does unbounded strlen then drops oversize per EventLog.c:1046-1052;
our scan bound is the only target-defined part and is drop-equivalent).
In-cap reads from an unreadable Addr raise the Addr reader's existing
fault (fail-closed local doctrine; no crash-equivalence language).
Ring cap 4096 events; ring-full DROPS the newest + bumps the dropped
counter (target-defined: native flushes to disk instead; no disk in
this slice). Native errorBelch-to-stderr on oversize is replaced by the
rejection counter (deterministic observability; stderr text is a noted
difference, not silent). Records are `(seq, kind, cap, bytes)` with
monotonic `seq`, emitting `capId`, and a private `byte[]` COPY
(copy-on-emit severs guest lifetime; post-emit guest mutation must not
reach drained records). No wall-clock field (determinism). No
truncation bit (native drops; we mirror). `enabled` is a process-global
`volatile boolean`, default false (matches native no-`-l` default);
toggling is programmatic in this slice (flag plumbing is an explicit
followup, not silent). Disabled path: single volatile check, then
return state with zero Addr contact. Gate negatives (scoped): disabled
+ invalid Addr = no fault; enabled + invalid Addr + IN-CAP read =
fault; enabled + oversize binary (any Addr) = reject without read (no
Addr fault), no event, rejection counted. Dedicated sink lock (not
`RtsLock`); multi-carrier emit is race-safe; `drain()` returns and
clears under the lock; dropped/rejected counts drain separately.

PROFILE (frozen): pure and native profiles. Addr payload reads reuse
the profile's existing bounded readers; if no bounded NUL scanner
exists in-tree, the writer adds one inside the new sink file (no
shared-file changes, no new native code, no Loader/Admission edits).

ABI (frozen): three RTS entries, out-of-line primcall —
`traceEvent(Fiber, Addr)`, `traceBinaryEvent(Fiber, Addr, long)`,
`traceMarker(Fiber, Addr)` (Fiber supplies `capId`; `State#` threads
through codegen as usual). The ordinary emitter carries Fiber in slot 1
(Codegen MT_BLOCK bN(Fiber); ExceptionFamily.getMaskingState
cb.aload(1)); the family Check must exercise the instance/(Fiber) call
shape, never a static no-Fiber shape. VISIBILITY (Loader allowlist is
class-only): only the three primop facades are public; sink
config/enable/drain/counters stay private/package-private for trusted
Main/checks (same package) — the sink is never guest-controllable. The
writer's family file mirrors these shapes; coordinator owns
Admission/Codegen/Spec/regen/registration and all shared wiring.
Registered-mode red pre-wiring is the expected writer-terminal state.

OWNED NEW PATHS (exact writer allowlist, NEW-only):
`jvm/rts/src/ghcjvm/rts/TraceSink.java`,
`jvm/compiler/src/ghcjvm/compiler/EtcTraceFamily.java`,
`jvm/rts/test/ghcjvm/rts/TraceSinkCheck.java`,
`jvm/compiler/test/ghcjvm/compiler/EtcTraceCheck.java`,
`primops/families/etctrace.json`, `tests/primops/fixtures/etctrace/`,
`tests/primops/test_etctrace_emitrun.py`. Deny: every tracked file
(especially Primops/Admission/Codegen/Spec/regen/names/Makefile/Loader),
commits, pushes, network, new frameworks.

Writer acceptance: family mode GREEN (family Checks + emitrun, incl.
scoped gate negatives (disabled / in-cap / oversize trio),
lifetime-copy proof, oversize + ring-full drop counting, seq/cap/kind
determinism, a bounded 2-thread emit-count smoke); timeout 120,
`-Xmx1g`, `-Xverify:all`. Evidence in `/tmp/ka9-etctrace/` (family log,
registered-red log, files sha256, proof dir). Branch
`agent/grok/0024-etc-trace`, isolated worktree.

## Evidence 2026-10-14 (reviews rehashed; fork reported; etc-trio out)

ThreadId contract review `/tmp/ROOT-THREADID-CONTRACT-REVIEW.md`
(9813B, sha256 `229ec7e4…f0348e3c`) consumed: binds `7f0f692a →
51b515e7` + corrected `→ 6b1834e2`. H1 affinity split accepted as
corrected; startup "false everywhere" REMAINS OPEN (native-threaded
main is bound: RtsMain:74-77 → RtsAPI:563-564 → Schedule:2696-2705) —
startup binding must be explicit/profile-honest, no universal claim.
H2 (configured allocator/pre-publish/id lock/exhaustion), H3 (typed
holder edge + DONE-label-only + memo non-root), H4 (canonical factory,
owner validation, memo/lock + label release/acquire rows, scoped Ord,
status read modes, MVar-put status 1) OPEN and assigned to the
coordinator freeze (in progress). M1 (listThreads must not silently
drop all DONE; pinned Threads:884-915 + MarkWeak:260-263,404-436)
recorded for the fork-integration decision (enumerate retained DONE vs
explicit target-defined deviation). Six Haskell discriminators UNRUN;
review preserved verbatim at `oracle/0024/` (oracle preservation).
Confirmed: label ByteArray ref/length alias is pinned behavior
(ThreadLabels:24-61, no NUL); never snapshot via `ByteArray.payload()`.

Compact correction delta review
`/tmp/ROOT-COMPACT-CORRECTION-DELTA-REVIEW.md` (9857B, sha256
`58807d15…b2840d`) consumed. Correction makes REAL progress (acyclic
transitive copies, explicit-stack thunkSession; no longer
identity-only/WHNF-only — do not describe it so). Full 11 stay HOLD:
D1 sharing constructor cycles `<<loop>>`, D2 fake-C0
`CompactionFailed` (typed catches fault), D3 suspended-ApStack refusal
+ unbounded pump (INV-STACK-004), D4 OWNERS→region→copies immortal
cycle + missing HRP, D5 resize/Addr/import unchanged, D6 lifted
admission owed, D7 guest static provenance wrong. Coordinator seams
owned: constructor publication, static provenance, exception roots,
resume/fuel, Addr storage, serialization, HRP edges, lifted Admission.
No blanket-11 or narrowed completion. Compact rework waits on seams;
not dispatched. Binds correction delta 102621B `9603abba…` + original
`03b0a525…` (unchanged).

Fork writer REPORTED done (isolated worktree retained; base
`51b515e7`): 7 new-only files (ConcurrencyForkFamily, Check,
ThreadId, ThreadOps, family JSON, fixtures, emitrun test); family 116
green, registered red pre-wiring (expected), emitrun 2/2. Evidence
`/tmp/ka9-fork/`. Coordinator peeked (read-only) to freeze the
allocator contract: writer uses `newFiber` + post-publish `finishSpawn`
(H2 pattern — integration swaps to `forkConfigured`), a `Fiber.bound`
field that no longer exists (H1 rewrite to capabilityLocked/osBound at
integration), floorMod forkOn (negative-cpu native differential owed),
MVar-read→1 with 14 unimplementable ohne coordinator MVar signal
(recorded), listThreads DONE-exclusion (M1 decision at integration).
Integration after the freeze lands; no writer churn.

Etc trace trio writer spawned under the coordinator's own Muse
workflow (task label root-luna-etc-trace; ONE joint NEW-only vertical
per the freeze above; no Root/Luna actors started here — Root holds 0
writers, no duplicate). R-TRACE-1 scope BUILD-authorized; the exact
sink policy is the coordinator's frozen choice. Sink freeze CORRECTED
same-day per trace source review (EventLog.c:1046-1077,
EventLogFormat.h:145): binary oversize/negative drops before read
(never crash-equivalent), strings drop past 65535, single 65535 cap,
scoped fault negatives, Fiber-slot-1 check shape, class-only Loader
visibility rule. Root readers all complete, 0 writers, no heavy. Other
writer slots stay open pending coordinator staging (P8 Spec, spark
decisions, X1 staging); shared gates run once per assembled accepted
batch.

## Evidence 2026-10-14 (ThreadId freeze landed green; H1/Main covered)

Coordinator freeze for H2/H3/H4 + H1-startup honesty is implemented and
green. Files: new `jvm/rts/src/ghcjvm/rts/ThreadId.java` (O1 holder,
private ctor, `forFiber` canonical factory: volatile memo + RtsLock
double-check, foreign-memo fail-closed, owner rule, scoped Ord, pinned
Show); `Fiber.java` (memo/label narrowed to volatile ThreadId/ByteArray
+ H3/H4 classification rows; honest osBound doc, D-STARTUP-BIND cited);
`Scheduler.java` (shared `allocIdLocked` with MAX refusal, id under
guard at all 3 sites, frozen `forkConfigured` with validate-before +
single-release publish, `newRoot` explicit osBound); `Main.java` (H1
startup passes false + deviation comment); 9 test call sites;
`RootSnapshot.java` (FiberRoots.label by reference, memo never read,
U-THREADID resolved); `WeakTrace.java` (TraceCtx + typed holder edge:
live marked, DONE label-only, uncaptured aborts, keeps path intact);
`WeakSnapshotTaker.java` (production keeps stay empty, documented);
new `ThreadIdSeamCheck.java` (98 checks) + `rts-threadid-check` leaf.

Failing-first: /tmp id hammer vs pre-freeze jar reproduced dup ids
(16000 forks, 15995 unique, dups=5); the Check reported 38 compile
errors against the pre-freeze jar (missing API). Post-freeze: seam
98/98 PASS (timeout 120, -Xmx1g, -Xverify:all). Test-design trap found
and fixed during implementation: RUNNING children are STRONG, which
made holder-edge tests pass trivially — E-children now park
CONDITIONAL on private unreached MVars (E1-control/E3/E5 discriminate
only with the park; they fail-then-passed through the fix).

Neighbors green: WeakCheck 227 (exit 0), StartupCheck, StartupEventsCheck,
WeakSnapshotTakerCheck, SelfCheck, MainAttachCheck (all exit 0, zero
FAIL), rts-iface-check leaf MAKE_EXIT=0 (the 4 FAIL-grep hits are the
script's own offline-Nix STOPGAP notices, not test failures), new
rts-threadid-check leaf PASS. Trace shape `spawn <id> cap=<cap>`
unchanged (StartupCheck pins it).

H1 e2e (`test_h1_hello_io.py`): SKIPPED in this sandbox (jsonschema
missing; `nix develop` fetcher-blocked) — baseline-identical,
pre-existing environmental, not a regression. The Main delta (one
behavior-preserving arg + comment) is covered by the green build,
StartupCheck (incl. trace shape), and MainAttachCheck. Full `make
check`/`ready` deferred to batch assembly per operator (shared gates
once per assembled accepted batch); fork integration is next in the
batch after its M1/neg-cpu/signal triage.

## Evidence 2026-10-14 (trace review consumed; C1/C2/C3 resolved)

Final trace source review `/tmp/ROOT-TRACE-CONTRACT-REVIEW.md` (8960B,
sha256 `ea0cfcb7…e43193e3`) consumed (no full historical re-review).
Disposition: one confirmed false native claim (crash rationale —
already corrected and sent to the author before this review landed);
memory sink viable as target-defined; implementation absent (no
verdict); 8 acceptance cases ALL UNRUN (future oracles, not
qualification — native cases 2/3 need the coordinator heavy lease).
Review confirms: binary >65535/negative reject before Addr read;
Fiber-local-1 emitter shape with real-generated-block tests; Loader
class-only visibility rule; caps/counters are coordinator-frozen
target choices (no operator misattribution). No duplicate Root trace
writer exists; the coordinator's own author stays through fixes.

C1/C2/C3 coordinator resolutions (frozen, sent to the author):
C1 admitted emits may complete after disable (no quiescence claim;
latched interleaving test required). C2 seq counts admitted records
only, long (no wrap); drains individually atomic; drain transfers
byte[] ownership (no live-queued exposure, no peek); copy before lock;
ring-full validates first (invalid faults even when full) then drops
valid-newest + counts. C3 STATIC virtual-NUL terminates; enabled PURE
refused via existing profile refusal; NATIVE checked FFM; checked
base/length arithmetic (never wrapping token addition); scanner reads
at most 0..65535 (65536 non-NUL drops even if a terminator follows);
disabled performs zero validation (disabled + len=-1 + invalid Addr is
silent); close races fault safely without partial records; records
never retain Addr/owner. Strings exclude NUL from emitted bytes;
binaries preserve embedded NULs; zero-length emits (binary-0 touches
no Addr). Claim ceiling recorded: trio lowering + bounded memory
observations in named pure/native profiles only.

## Evidence 2026-10-14 (D1/D2/D3 landed; no criteria change)

Correction-delta review `/tmp/ROOT-THREADID-CORRECTION-DELTA-REVIEW.md`
(11374B, sha256 `01af8d63…7f8aa`) preserved verbatim at
`oracle/0024/` (README updated); ADR 0023 round-2 amendment records
the supersessions. Source: `RootSnapshot` freezes an administrative
exact-Fiber-owner list (non-semantic, never traced); `WeakTrace`
resolves holders/keys BY IDENTITY + frozen-id validation (D1),
expands holder edges iteratively onto the current deque (D2), and
resolves `ThreadId`-key liveness to semantic TSO retention with a
retention-dirty fixed-point extension (D3); `Weak.isHeapValue`
accepts `ThreadId` (native mkWeakThreadId parity). `ThreadIdSeamCheck`
grows 98 -> 124: E8a (foreign-holder abort, zero claims), E8b
(same-owner control), E8c (duplicate-id exact resolution),
E8d (mismatch abort), E9 (4096-chain on a 256 KiB Java stack),
E9b (cycle), E9c (unrooted control), E10a (STRONG holder-key alive),
E10b (CONDITIONAL death), E10c (timer-waker control), E10d
(retained-DONE pin), E10e (wait-edged key + unedged control), plus
H2 consumer/dequeue first-observation probe, race cardinality/join
hardening, and the H4 label-publication litmus.
(Committed `b78d719e`; Makefile/goal/Admission leaves carried
separately — see the decode unit below.)

## Evidence 2026-10-14 (Hello205 decode lowering green; no criteria change)

Coordinator-owned shared lowering for the 13
`GHC.Internal.Stack.Decode` primcalls is implemented and green.
`Codegen.emitStackDecode` (+9 `MT_DECODE_*` descriptors, dispatch
branch): per-label backstops mirroring Admission, WORD-literal
offset materialization, 9 facade reads under inline
`CloneFailedException` catches (fault+ireturn), 4 never-emit faults
with pinned per-label messages (`stack-decode never-emit: <label>
(BCO/RET_FUN out of scope)`), no capture block, tuple bank reads in
result order. `Loader` gains exactly `StackDecodeFacade`.
`Admission.stackDecodePrimcall` (+decodeUnary/decodeBinary) is the
admit side (committed in this unit). Never-emit wording is the
coordinator pick (planner unresolved #2 closed).

Tests: 20 fixtures (`fixtures/decode/`: 13 ok + literal-0 +
bad label/unit/arity/result/lane + aToWord), `CompilerAbiCheck`
DECODE rows (manifest-kind + class-bytes descriptor pins +
link per entry + no-aliasing pins), new `StackDecodeExecCheck`
(6 emitted-vs-facade differential legs on a real snapshot:
fields/word/closure/small-tuple/advance-3-tuple/never-fault),
s2b live-only allowlist +20 (golden untouched), `rts-decode-check`
Makefile leaf for the 4 RTS checks.

Results: CompilerAbiCheck 1828 ok exit 0 (timeout 120, -Xmx1g,
-Xverify:all); StackDecodeExecCheck 18/18; RTS Facade 3391 +
Walk 59 + Itbl 338 + BitmapPool 102 (frozen counts match);
s2b 9 tests OK. Same-205 relink (`/tmp/hello-keepalive1-docs.txt`,
205/205 docs present): compile exit 0 with ZERO Stack.Decode
primcall refusals (624 remaining refusals are all non-Decode:
other primcalls/primops/foreign); link moved past
`$wdecodeStackWithIpe`/`unpackStackFrameWithIpe#0` to the next
frontier surface: `GHC.Internal.Stack.Decode.$wunpackStackFrameTo`
(a lifted worker with a trailing void `reps:[]` arg, called from
an unknown/surplus application) — "zero-width argument in an
unknown/surplus application is not lowered (void arity, ADR
pending)". Link exit 3 on that surface, honestly recorded; the
void-arity surplus decision is the next Hello frontier item
(requires an ADR, out of the decode-lowering scope).

This commit also carries the Makefile leaves (`rts-contents-check`,
`rts-startup-check`, `rts-threadid-check` from earlier units) and
the goal evidence log appends, all coordinator-owned.

## Evidence 2026-10-14 (S6X void-arity Option A green; no criteria change)

Decision (coordinator, on the read-only void-arity planner report
`/tmp/voidarity-plan.txt`, 8931B): adopt narrow S3-partial Option A
for the `$wunpackStackFrameTo` surface — extend the S6 opt-in in
`genericApply` from exact `[REF, VOID]` to `[REF×(1..k), VOID]`
(k>=1, REF lanes only, exactly one trailing VOID). Precision
correction from the report: the worker itself is never called from
unknown/surplus position (its 3 calls are saturated known,
admitted); the refusal fires on 12 unknown applications of lifted
continuations *within* the body (`[R,R,V]` ×11, `[R,R,R,V]` ×1),
refusing the binding as a whole. Option C (unreachable) is dead:
the link log proves reachability from `Main.main`. Full S3 flip
deferred (no WORD lanes on this surface; keeps `mvE`/mixed pins
committed). The stale "ADR pending" refusal string is kept
byte-identical (pinned needles; no weakening); its staleness vs
accepted ADR 0018 is noted here, not reworded.

Emission: void frame deepest (void runs last), lane APPLY frames
rightmost-first via shared `pushApplyFrame`, head `applyRef`
immediate; exact `[R,V]` emits byte-identically. Tests:
`FMultiVoid` fixture (m2/m3 positives + w1/v1/rvv/v2 kept
negatives), 18 S6X rows (manifest + link + RUN legs that bottom
the void at a Pap and record positional saturation order),
s2b allowlist +1. Failing-first: pre-fix run refuses m2/m3 with
the exact production message (log `/tmp/decode205/abi-s6x-ff3.log`).
Post-fix: CompilerAbiCheck 1846 ok exit 0 (timeout 120, -Xmx1g,
-Xverify:all); s2b 9 OK. Same-205 relink: compile exit 0 with
ZERO `Stack.Decode` refusals (the `$wlookupIPE` import path in
the same body resolves cleanly); link advances past
`$wunpackStackFrameTo` to the next surface —
`GHC.Internal.InfoProv.Types.$wlookupIPE` refused as `foreign
operation lookupIPE` (IPE registry, held by design per the decode
plan). The planner's step-4 9.14 differential is recorded
open-but-unneeded: constructing the unknown `[R,R,V]` STG shape
from Haskell source is open-ended, while the S6X run legs pin
void-last + lane order directly against the RTS's own pinned
apply/frame/void machinery.

## Note 2026-10-14 (assembly batch A in flight; W5 matrix leased to Root)

Batch A: W1 runtime (String route + cleanup) + trace (A+B+M1) + W5
(H1+H2) adopted; 8 names registered 612->620 (Primops Specs,
inventory, generated regen, `check_primops` PASS); `--haskell`
drivers added to both W5 checks; reg_cases addrcopy /
bytearrayaddrcopy / etctrace + FAMILIES entries written; Loader
+3 rows. My `--no-sandbox` addrcopy differential passed (signal
only, superseded). Root runs the sandboxed acceptance matrix now
(3 families, provisioned 3.12 JSON closure); tree frozen for the
run. Nativemath 34 held out of tree pending Batch B (native
366-row corpus `c79f1bd6…` verified; Haskell differential files
adopted). F-A2 bridge writer delivered (77/77), then 2
consequential reader findings (lock/load order, static-map
cycles) sent to a FRESH author-lane adopter (completed-child
followup avoided per the W5 lesson). IPE writer held for the
corrected F-A2 API + my Info-policy wiring.

Matrix COMPLETE 2026-10-14 (Root, sandbox ON, no skips, no
source mutations, cleanup proven): addrcopy 7/7 PASS 9.807496s
caseSHA 91233a01…; bytearrayaddrcopy 7/7 PASS 10.312575s caseSHA
6e7fe372… (both bound, evidence filled in reg_cases, reused, not
rerun); etctrace direct 47 PASS / registered FAIL environmentally
(java.io.tmpdir outside sandbox; caseSHA ddea157c…). Fix committed
in this batch: `-Djava.io.tmpdir={work}` in reg_suite run_java
(single launch site; probe-verified the property lands in the
owned work dir; restrictions/expectations unchanged). Sandboxed
etctrace rerun COMPLETE (direct 47 + registered 31 PASS, 13
bindings unchanged per binding_comparison SHA 9ad00f9a…; case at
/tmp/root-etctrace-tmpfix-20261014-nativefam/out/etctrace/case.json).
F-A2 round-2 fresh lane delivered AP-D3 + 2 literal fixes
(verified in round-2 worktree; queued message had arrived after
round-1 finalized). Final F-A2 delta (c56fe2ff…) closes AP-D1/AP-D2,
stabilizes the IPE-facing API; round-3 micro-lane owns the bounded
remainder (tableOnlyHandoff claim correction to eventual-handoff
smoke + arena close/borrowed-storage in cycle tests). O1-sources
setup-text finding STALE: bound O1 run wrote Entry+Slice (2 docs),
identical to O0 — no fix needed.

F-A2 runtime bridge COMMITTED (Addr.readAddrOff + owner-scoped
volatile PointerCellTable + AddrPointerCheck 93/93 + RTS fixtures;
fixture .hs int8ToInt# + JVM-refusal header repaired by coordinator
after round-3 terminal, Haskell compile UNVERIFIED — heavy slot
held by Batch B). Compiler side HELD for the registration commit
with the native differential: AddrPointerFamily.java + compiler
fixtures + addrpointer.json (SG16-6/A1 requires declared families;
claiming 621 without the differential would overstate). IPE-facing
API stable per final delta c56fe2ff; IPE helper + lookupIPE next.

Batch B COMMITTED (NativeMath/W1 620->654): 34 foreign math
primops (16 Double + 16 Float unary + `**##` + powerFloat#; sqrt
pair pre-existing) over the frozen libm seam with Phase-G gate;
check_primops/A1-30/s2b-9 green. Native oracle reproduced
byte-exact in my tree (366 rows SHA c79f1bd6…, matches bound
corpus); FE O0/O1 all-34 survival; JVM/native differentials 366
exact rows each level, independently confirmed by Root (JSTG AST
survival receipt 23acb9fd…). Durable reg_suite case + per-leg
native-access runner seam follow in the cases commit.

Cases COMMITTED: runner `native_access` per-leg grant (default
deny; FAMILIES +nativemath); case nativemath (direct27 + native +
2xFEB + 2xDIFF, grant on direct+diffs) signal 6/6; Luna trace3
adopted (SHAs verified) + case etctrace-haskell (native + 2xFEB +
2xDIFF, no grant) signal 5/5. Diff legs are kind:java with
--haskell + summary match (checks assert inside; byte-compare
haskell-diff kind would fail by design). No eventlog qualification
claimed. Root granted sandboxed --case etctrace-haskell interval;
broader batch check (NativeMath/minmax/trace) after minmax lands.

Runner hardening COMMITTED (Root read-only repro): native_access
schema now exact-bool in load_case ("false"/1/null rejected;
absent/false deny, true grants); heavy java legs skip without
--permit-heavy (only the 4 new diff legs declare it); 7 schema
probes green; both cases re-signalled 6/6 + 5/5; no-permit run is
direct-pass + 5 skips, zero fails. Cases honestly
wired-unproven until sandboxed acceptance. Artifact naming
verified from runner ({case_dir}/*.program.jar +
*.native.out resolved in passing runs).

D5 two-name NAND ADOPTED (contract /tmp/ROOT-NAND-TWO-NEXT-CONTRACT.md
SHA224ab467; source prep only, not qualification): ONLY
fetchNandWordAddr# (3|2 [ADDR,WORD,VOID]->[VOID,WORD], w[0]) and
fetchNandIntArray# (4|2 [UNLIFTED,INT,INT,VOID]->[VOID,INT],
w[0]) as handler-owned non-parking resumable SC RMW. Frozen seam:
AtomicNandOps.addr/array single strong CX per entry, 3W/1R
RETURN_POINT (r[0] carrier, w[0] operand, w[1] index, w[2]
witness), fail=YIELD+retain, success=RETURN old witness once, no
contention FAULT/replay; emitter refuses entry; codegen_owned,
no parks; existing casWord seams, SC row, reselect storage per
attempt, never hold Pin/segment across YIELD. Luna implements
NEW-only (AtomicNandOps/Resume/Check, NandFamily, nand.json,
fixtures); coordinator owns Specs/registration/handler/Loader/
inventory/Make/memory-order row at integration. Retained holds:
narrow 8/16 CAS, other Addr/carrier ops, native-pointer interop,
mixed native/Pin UNQUALIFIED, Goal0013 blocked. Sequencing: Hello
IPE path first; NAND integration does not displace it.

Trace/Math matrix COMPLETE (sandbox ON): etctrace-haskell 5/5
PASS (caseSHA 2aa60532; ACCEPTED); math 5/5 functional PASS
(native c79f1bd6, JARs d71b0f75/57f69629, both 366 exact) with
direct failing ONLY on nested posix_spawn under deny-fork
(caseSHA 9887e076; comparisonSHA a5d931c5, 38 bindings
unchanged). Partition fix COMMITTED: --assert-denied (exit 0,
exact REFUSED/no-leak criteria) + --no-denied-spawn suite (26);
default combined 27 unchanged; case now 7 legs (direct26 +
denied + 5 functional), re-signalled 7/7. Sandboxed direct+denied
rerun owed; no native/FE/diff rerun needed.

Minmax4 INTEGRATED 654->658 (Q4-YES JVM facet): 4 emitters
extracted byte-identical from the 7-op author, decode rows
untouched (P2b-owned); Specs + inventory + regen + s2b names +
fixture allowlist; check_primops/A1-30/s2b-9 green. MinMaxCheck
92 edges clean; native corpus e182b863 (196 rows); O0/O1
differentials 68 exact + 24 frozen UNDEF each, zero mismatches.
Durable case minmax (direct + native + 2xFEB + 2xDIFF, exit-0
verdict on assert-inside checks) signal 6/6. Sandboxed
acceptance via broader batch check, owed.

IPE-META-001 FROZEN (Hello critical path; evidence: pinned
rev 2c2ebfa8 Types.hsc + rts/IPE.h + hello-closure-fd2 JSTG).
Native contract: `bool lookupIPE(StgInfoTable*, InfoProvEnt*)`;
ent = {info@0, prov@8} (72B); prov = 7 CStrings + u32 desc at
0/8/16/24/32/40/48/56 (64B). JSTG exact form: foreign ccall
safe static is_function label=lookupIPE args [ADDR,ADDR,VOID]
result [WORD8]. Downstream: 7× readAddrOffAddr# + 1×
readWord32OffAddr# + indexCharOffAddr# bytes (CString module);
whereFrom# unreachable from $wlookupIPE (getIPE1 only) — stays
HELD. Registry: IpeRegistry keyed by IPE-key owner identity
(token-16 NATIVE over StackDecodeItbl images, via
lookupImageByKey); storage-only entries (7 encodeCString bytes
+ desc); miss → return 0, out untouched. Materialization:
strings → readOnlyCString snapshots; 72B image into caller
outBuf; installPointerCells AFTER word writes (F-A2 release);
info field echoes input, NO cell (fail-closed on load).
Publication at link time before Main; entries immutable after.
Provenance honesty (target-defined): table_name/module/unit_id
from binder id; label/ty_desc/src_file/src_span EMPTY (JSTG
carries no srcspans; never fabricate paths); desc from
Info→native-tag map. readCharOff EXTENSION (shared, mine):
accept NATIVE read-only segments with identical NUL rule
(immutable-native ≡ static for pure indexing); MUTABLE native
still refused; indexchar checks updated. Admission feature
`ipe` for the EXACT form only; Codegen lowers to
IpeOps.lookupIPE (mine). F-A2 registration 658→659 required +
native differential owed (heavy, mine). Helper (NEW-only):
IpeRegistry/IpeOps/IpeCheck + fixtures; no shared edits.

FULL-CAMPAIGN (operator steering: all remaining primops, max
parallel; 658/762 names, 107 rows = 77 scalar + 30 SIMD
templates; NO compatibility claim from registration; Goal0013
stays outcome-tied). Readiness per section (R=implement now on
frozen seam, P=contract prep first, M=coordinator-owned):
Addr#21: R addr2Int#/int2Addr# + 5 offaddr Addr-target pointer
ops (F-A2 pattern); M readAddrOffAddr# reg + NAND1 integration;
P 5 CAS-Addr/exchange (D5) + 6 StablePtr-target (lifted-cell).
ByteArrays15: R 6 array Addr-target pointer ops (F-A2 pattern);
M NAND1 integration; P 2 casInt (D5) + 6 StablePtr-target.
Concurrency9: M fork#2/myThreadId# integration; P kill/label/
status/listThreads (M1+throwTo) + isCurrentThreadBound.
Continuations3 + Delay/wait2: P (delimited-control + event
designs). STMcatch1: M (blocked on coordinator Spec/unwind).
Sparks4: M (kernel delivered; audit+policy+integration).
Compact11: P (JVM-heap options). Bytecode7: P (BCO/closure/
inspection triage; addrToAny#/anyToAddr# need identity policy).
stackannot1/whereFrom1: P (profiling design; IPE extension after
lookupIPE). alloccounters2: P (accounting policy). SIMD30: P
(concrete catalog) then small disjoint slices.
Queues (≤6 writers incl Muse+Root, 1 heavy): Q1 Muse
(Main/Hello/IPE + ALL shared Spec/Codegen/Loader/ABI/inventory);
Q2 memory/pointer (L2a dispatched; L2b scoped for Root);
Q3/Q4/Q5 prep researchers (concurrency/compact/heapbytecode);
Q6 SIMD catalog researcher; D5 + lifted-cell researchers feed
Q2 next wave. Genuine deps: F-A2 reg → IPE link → Hello;
bridge design → StablePtr lane; SIMD catalog → slices; D5
review → narrow CAS; M1 → listThreads; NAND verdict →
integration; spark policy → integration. Owners/paths/waits:
Muse owns shared + F-A2/NAND/spark/fork integration;
ipe-helper (Ipe* NEW-only); L2a (OffAddrPointer* NEW-only);
researchers read-only; Root offered L2b (ByteArrayPointer*
NEW-only) + NAND-fix standby. Replenish on completion; never
fake/no-op ops.

IPE helper ADOPTED + F-A2 REGISTERED 658->659: IpeRegistry/
IpeOps/IpeCheck (115/115) implement the frozen lookup/
materialization (miss-untouched, install-after-write, info
unregistered); AddrPointerFamily + fixtures + JSON + Spec(3,2)
+ inventory + regen + s2b (names + AP allowlist);
check_primops/A1-30/s2b-9 green. Fixture ReadAddrOffAddr.hs now
self-sufficient: O0/O1 compile + run green, identical
fingerprints (scale + negative-index + distinctness) — type/run
proof CLOSED. Next (mine): readCharOff immutable-native ext +
indexchar updates, Admission `ipe`, Codegen lowering,
link-time publication, Hello205 relink. Wave-1 research FILED:
asStablePtr (lifted-cell brief), SIMD (756 concrete, ADR owed),
D5 (sub-word REFUTED; w32/emulation bounded), concurrency (M1+
scheduler brief), compact (options), heapbytecode (0 ready,
1 permanent-refuse, 7 design).

L2a INTEGRATED 659->666: 7 offaddr-pointer names on the frozen
F-A2 contract (5 Addr-target loads/stores incl. word8 views with
aligned-only/refuse discipline + 2 Addr<->Int coercions);
NEW family/ops/checks/fixtures/JSON + Specs + inventory + regen
+ s2b; check_primops/A1-30/s2b-9 green. OffAddrPointerCheck 88,
EmitCheck 246 + registered 7/7 (pre-reg failing mode now
passes). L2b (bytearray-carrier 6) still offered to Root.

F-A2-BA FROZEN (unblocks L2b): As-pointer cells over ByteArray
carriers reuse the carrier's pinned NativeSegment table
(`pin.nativeOwner` via the validated contents path; frozen
`installPointerCells`, same stale/unregistered/closed rules;
migration/close refuses). Carriers without a pinned segment
refuse As-loads (no fabricated addresses from managed bytes).
No new table kinds, no shared edits. (L2b offer converted:
dispatched in-house on idle pool capacity; Root keeps NAND-fix
standby + next ready slices: L-StablePtr/SIMD-1 after freezes.)

Failing-first (behavioral, /tmp/ff-probe scratch OUTROOT with the D1-D3
source edits mechanically inverted; new legs use no new API so they
compile pre-fix): 7 FAILs exactly as predicted — E8a no-abort with
wrong-fiber retention (D1's hazard), E8c inverted retention, E8d
wrong abort reason, E9 honest StackOverflowError, E10a-mk refusal,
E10b/E10e-unedged zero-death. Post-fix: seam 124/124 PASS
(timeout 120, -Xmx1g, -Xverify:all, exit 0; log
`/tmp/tidprobe/seam-d1d3.log` sha256 `f53ccfc6…32b22c`).
Neighbors green with round counts stable: WeakCheck 227 (rounds pins
intact), WeakSnapshotTakerCheck 6, StartupCheck 81,
StartupEventsCheck 28, SelfCheck 300, MainAttachCheck 29 (all exit 0,
zero FAIL; logs `/tmp/tidprobe/neighbor-*.log`). H1 e2e still
environment-skipped (unchanged). M1 + six Haskell discriminators stay
OPEN for fork integration; re-review scope is the D1-D3 delta only.

L2b INTEGRATED 666->672: 6 bytearray-carrier Addr-target pointer
ops on the frozen F-A2-BA contract (index/read/write element forms
over the validated immutable/mutable-contents path + aligned-only
Word8As views delegating to readAddrOff/8 with loud unaligned
refusal + raw-word stores that later stale-refuse honestly); NEW
family/ops/checks/fixtures/JSON + Specs + inventory + regen + s2b;
check_primops/A1-30/s2b-9 green. ByteArrayPointerCheck 127,
EmitCheck family 76 + refusals 123 + registered 6/6. Full
tests/primops discover triaged: remaining 36 failures + 7 errors
are all pre-existing-or-environmental (30 exec legs need the
missing jsonschema module, 2 guard mutants + 2 void_arg admission
failures reproduce at BASE 3f11daef with base jars, tmpdir-sibling
is sandbox-denied, rts_roots needs jsonschema) — none touch the
L2b slice. Wave-2 unblock drafts filed (SIMD ADR, lifted-cell
freeze, D5 narrow-CAS ADR) + spark-kernel audit ACCEPT (81/81 +
17/17 litmus, StmCheck 224 intact); coordinator decisions owed.

F-CAS32/64 SEAM (Root lane RESERVED; evidence: D5 brief
R-d5-narrow/200, /tmp/r-d5.md extract — 8/16 REFUTED per
MemoryLayout access-mode restrictions + VarHandleSegmentAsBytes/
AsShorts UOE, pinned Temurin 25.0.3; 32 capability-sound
decision-owed; 64 sound by shipped atomicCasWordAddr# reuse).
Names: atomicCasWord32Addr# (612, CasAddrOp_Word32) + 
atomicCasWord64Addr# (613, CasAddrOp_Word64), both (4,2,
[ADDR,WORD,WORD,VOID],[VOID,WORD]), refusing rows in place.
Entries (NEW-only, zero shared edits): RTS
NarrowAddrCasOps.casWord32(Addr,long,long)->long (low32 inputs
per writeWord32 low32 precedent, witness zero-extended) +
casWord64(Addr,long,long)->long (absolute-align check then
delegate frozen Addr.casWord); emitters MT (Addr,J,J)J, pure
lload/astore. Guards (NEW lane guard): NATIVE-only, open owner,
read-only REFUSED (fail-closed before FFM), span [t,t+4/8),
ABSOLUTE (base+token)&3/&7==0 else refuse (D5 gap 2 — stronger
than token-only; addExact overflow refuses), SINGLE strong CX,
exact observed witness, no retry, no YIELD, SC retained.
Mixed-width overlap UNQUALIFIED (GHC silent too). OUT: 8/16,
E1 emulation, pointer-CAS (Addr-typed held for cell-aware
design). Root owns NEW NarrowAddrCasOps/Family/Checks/fixtures/
narrowaddrcas.json + Haskell/native differential INPUTS
(fixtures + witness-on-loss/alignment/closed/readonly/span
edges); Muse retains Specs/registry/Loader/counts + runs the
heavy differential (Root 0 heavy). NAND 3a1e79e4 noted
delivered/Source-reviewed, queued for Muse integration +
23-row qualification after IPE wiring. L2b already DONE
283d8a1c (666->672), not in flight.

F-STAB FROZEN (unblocks L-StablePtr after coordinator seam;
decides brief R-asStablePtr/198 + draft liftedcell/208; brief
stale citation corrected: addr2Int#/int2Addr# EXIST since L2a
for words — carrier fabrication stays structurally impossible
since lifted loads consult only the lifted table). Option B
ADOPTED: separate source-owner-scoped volatile-published
lifted table mirroring F-A2 shape, never sharing its records
(F-A2 storage-only invariant + AP-D1/D2 closures stay valid
without re-audit; cross-kind confusion refuses structurally).
Table lives ON the pinned NativeSegment (same owner as F-A2),
NOT on the ByteArray wrapper: freeze/thaw share it (same
segment, no propagation); resize/shrink/copy with a non-empty
lifted table REFUSE fail-closed (never silently release
semantic roots or drop GHC-visible words; preserving-resize is
a later goal). Bytes untouched + documented (writeStablePtr*
writes no payload); setRange intersecting a registered cell
REFUSES; readInt64 over a lifted cell UNQUALIFIED. Stale:
load-time refusal via new StableTable.contains (coordinator
seam). Closed-then-reused owner refuses (F-A2 carryover).
mutableByteArrayContents aliasing UNQUALIFIED (D5 class).
Cell-carrier edges classified SEMANTIC-ROOT; 0027
reachability enumerates lifted tables (API owed to 0027 lane).
F-A1 need not gate (span check applies, alignment vacuous).
No free/cast smuggling (no such primops exist), no compact/
StableName/closure/interop scope. Seam split: coordinator owns
the volatile field + accessors + resize/copy/setRange guards +
contains() + Loader row; writer owns NEW StablePtrCells +
Family + Checks + fixtures + JSON on the frozen seam.
F-STAB follow-up (correction review 246c28c2): readAddrOff
cross-kind guard widened exact-key -> full-8B-range (unaligned
Word8As cells own their range; review triple in seam check);
Addr-side raw writes (7 plain + setRange + 8 atomics) +
AddrCopyOps both sides range-guarded like the ByteArray paths.
RETAINED LIMITATIONS (stage, not full compatibility):
Addr/FFM contents aliases, pin-holder ByteBuffers, payload()
backing, and pin/lifecycle races stay UNQUALIFIED mixed-view
(outside ByteArray/Addr control); cross-installer (F-A2 vs
lifted) TOCTOU stays D5-unqualified (loads still fail loud on
any overlap); 0027 enumeration/lifetime debt explicit.
Writer obligations: publish Map.copyOf/immutable maps,
serialize same-owner copy/merge/publish on the owner monitor,
mirror the range-overlap guard, check array logical length
(not just owner span) on the array side.

F-CAS32/64 WIRED 672->674 (tip 758ad009, 8 NEW SHA-verified):
exact WORD32/WORD64 Specs (4,2) per table rows 612/613 (Goal24
WORD shorthand was bank-only) + inventory + regen + s2b + 3
Loader rows (NarrowAddrCasOps + backfill OffAddrPointerOps/
ByteArrayPointerOps; AddrPointer needs none — Addr-only).
NarrowAddrCasCheck 32 + FamilyCheck 18 reproduced. FE/JSTG +
registered JVM diff OWED (native16 oracle PASS bound: stdout
SHA 9f25b80d, O1 STG survival 4+4, Root OUTROOT retained);
closes with the F-STAB guard-fix cherry-pick (Root authoring
2-file Ops+Check on seam 9738aed6: checkedLane lifted-guard +
intersect/partial/disjoint tests; 64 inherits via casWord).
CAS CLOSED 90b7c18d (SHAs 8f7c6a28/bd40d5dc verified): guard
calls in both lanes; 44/44 narrow reproduced; parent-failure
proven (new check + old helper FAILS word32-lifted-exact,
PARENT-FAIL.json retained by Root). O1 FE 4+4 survival +
JVM16 byte-exact vs native16 SHA 9f25b80d; O0 FE 4+4
survival + JVM16 byte-exact. No native rerun (oracle reused).

SIMD-S1 DECIDED (slice STRUCT dispatched; decides draft
simd/207 with corrections: true template span is 719-748, not
720-749; scalar D12 rows are 343/344/347; vector 730/731/732).
D1-O2 structural dispatch (no table churn; claim per
template/vec-type; concrete names qualify only with passing
differentials); D2 RESOLVED from pinned genprimopcode/Main.hs
(INTVECTUPLE = (# Int# xN #), concrete rule
init(base)++ELEM++X++LEN++#) so shuffle# JOINS slice-1 (5x30=
150); D3-O3 generic immutable VecCarrier (long[]/double[]
lanes, exact widening, VEC kind = single ref lane); D4 insert
const-index enforced at admission (coordinator predicate) +
OOB IndexOutOfBounds (scalar shape); D9-O1 scalar-model
differential (native vector uncompilable on oracle); D10 probe
is the writer entry gate (pack/unpack-64; STOP+report on
limit); D11-O2 scalarized baseline (no Vector API, no
autovectorization claims). Writer owns NEW VecCarrier/
VecStructOps/Family/Checks/fixtures/JSON + scalar-model
inputs; coordinator owns Specs/admission/registration/
concrete-name table/heavy run. Later slices (ARITH/INTDIV/
FMA/MINMAX/MEM halves) stay HELD on edge freezes + FFI seam.

HEAVY PERMIT granted Root: bounded pinned-native
NarrowAddrCasNativeMain compile/run 16 rows ONLY (no
frontend/module/full gate); coordinator runs no heavy
concurrently; result returns for CAS16 qualification (tip
758ad009; FE/registered + rep-verified Specs owned by
coordinator at integration).

IPE PRODUCTION WIRING (Muse Q1; UNCOMMITTED): Admission.ipeForeign
(EXACT form: ccall safe static is_function label=lookupIPE args
[ADDR,ADDR,VOID] result [WORD8]) + Codegen.emitIpe (lowers to
IpeOps.lookup; rejects dynamic/non-function/label/conv/safety/
arity/lane/result deviations) + Loader IpeOps dispatch row
(IpeOps already in RTS_ALLOWLIST) + 9 ipe-foreign fixtures
(compact sorted-keys, void# externals-matched without ord) +
CompilerAbiCheck IPE rows. CompilerAbiCheck green; s2b allowlist
extended (exact 9). Void-token lesson: void# resolves via
externals reps [] ONLY when the var key matches byte-exact
(extra ord breaks the lookup -> [lifted]).
HELLO205 RELINK (Muse Q1; OUTROOT /tmp/h205-relink1): 205 docs
compile exit 0 (5.1MB jar); $wlookupIPE admitted (no longer
refused), getIPE1 (whereFrom#) stays held + unreachable (freeze
prediction confirmed). Link iterated: stackFrames void-arity
($witerFrames [W,R,V] unknown) -> generalized S6 uniform rule
(any nonzero lanes + single trailing VOID; w1 [W,V] migrates
with word-lane run leg; v1/rvv/v2 negatives stand) -> 6 Handle
void-arity (known-oversat [R,R,V]/[R,R,R,V] seek/
flushWriteBuffer/newBuffer) -> generalized pushKnownOversatFrames
uniform rule ([LIFTED] gate kept; [V]/[R,V] byte-identical;
mvE [W,V] migrates with echo run leg; new rrvE [R,R,V]
admit/link/recorder leg; cs10 closed world extended; s2b
FVoidKeep link row migrated surgically, class bytes unchanged,
standalone import-missing reason verified identical to
puE/mvE). CompilerAbiCheck 2006 ok / 0 failed; s2b 9/9;
check_primops PASS (674). FFI FRONTIER (link RC=3): 23
reachable-refused = myThreadId# x1 ($wdo_operation, fork
integration owned-pending) + 22 foreign across 18 labels
(corrected; relink1 text said 14, see RELINK2-CORRECTION)
(iconv trio, FD dup/dup2/isatty/fdReady/unlockFile/
rtsSupportsBoundThreads x2/errno/ftruncate/read-write-lseek-
SEEK_CUR wrappers, __hscore_sizeof_stat x2/lflag x3/
sizeof_termios). No new FFI surface implemented (Root
schedules); $wlookupIPE reachable+admitted = IPE link proven.
E1 EVIDENCE PACKET FILED (read-only workflow
e1-narrow-cas-evidence COMPLETE, 1 agent, 37 tool calls):
D5 8/16 refutation re-confirmed (MemoryLayout spec + UOE
contract); pinned native = single MO_Cmpxchg W8/W16 full
barrier, casInt8 byte-offset / casInt16 16-bit-unit; E1
masking/witness-lane + heap-vs-pinned-Pin coverage still
decisions; 209 draft body unreadable to child (grant), owed
via coordinator read. Decision owed, no implementation.
STABLEPTR 211 STATUS: Root review 29957fe8 (18 NEW files, 3
MEDIUM all relayed); author fixes 1+2+3 fully specified by
211 handoff (verbatim hunks retained /tmp/211-handoff.md +
/tmp/211-fix3.md) but 211 successor has no work tools
(verified) -> coordinator does NOT touch 211 files; Root
runs the fresh isolated corrective writer (1 writer 0
heavy) and delivers a coherent Human commit for Main
integration. stab12 consumer coverage already authored by
211 (stableptrcell 12 ops); no separate consumer writer.
SIMD 210/212 DELIVERED NEW-only, review + shared seams owed
by coordinator (generator expansion, VEC seams, PolyAlt,
bounce test) after IPE/MEM.

MEM BYTEARRAY SEAM FROZEN (Muse Q1; UNCOMMITTED; adopts
/tmp/ROOT-SIMD-BYTEARRAY-MEMORY-SEAM.md SHA
2c75e692 verbatim): package-private ByteArray.snapshotBytes
(int,int) + writeBytes(int,byte[]) — Pin held once,
full-logical-span bounds before effects, mutate +
whole-span refuseIfLiftedIntersect before first byte change
(intersect-only; copy's any-cell restriction NOT imported),
load8Locked/store8Locked transfer, logical length only,
defensive input copy, frozen write refuses / frozen snapshot
allowed, monitor-exclusion only (no hardware vector-atomicity
claim). Focused ByteArrayVecMemSeamCheck 45/45 (heap+pinned
16/32/64 + unaligned roundtrips, overrun/negative/wrap/
capacity-vs-logical refusals with bytes-unchanged pins,
frozen rules, intersect/abut/disjoint + cell-intact,
freeze-alias, defensive copy; NO read-overlap value pin —
UNQUALIFIED carried). Neighbors green: IpeCheck 122,
StablePtrSeamCheck 33, ByteArrayPointerCheck 127,
OffAddrPointerCheck 88. Geometry adopted: normal
index/read/write<E>X<N>Array# scale whole-vector B
(16/32/64); As family scales scalar S (1/2/4/8), full span
N*elemBytes, vector-unaligned starts valid; ScalarFloat via
integer bytes only. Root VecByteArray NEW-only lane
UNBLOCKED (helper/family/check/fixtures); native Addr/FFI
half stays HELD on its own seam. Coordinator keeps
Specs/concrete expansion/Loader/shared + integration.
KnownOversatVoidCheck MIGRATED 130/130: known word-void ->
positive (tail+non-tail order legs); S6 wordvoid/extra3 ->
positives; new [W,R,V] positional sentinel leg (production
$witerFrames shape); stale pre-Q2 lone pin migrated (check
was red since 7cebe1ed); void-first/extra-VOID/known-local/
result-boundary negatives stand. Queue2VoidCheck 78/78.

ARITH-FP-EDGE-001 ADOPTED (Muse Q1, pre-qualification; implements
/tmp/ROOT-SIMD-ARITH-IMPLEMENTATION-REVIEW.md e3d84d1b fix 4):
non-NaN arithmetic outputs are exact raw bits (signed zero,
infinities, subnormals included); NaN outputs are
classification-only (payload/sign not promised); negation
claims no all-backend raw-bit NaN parity (pinned x86 XOR-sign
vs LLVM -0 documented difference; non-NaN negation exact).
Vector differential rule: the JVM driver classifies the ACTUAL
VecArithVector.entry result bits per element width; imported
scalar isNanEntry NEVER labels a vector output. No tolerances,
no silent normalization, no post-failure policy change. Raw
STORAGE exactness is separate from arithmetic observation.

ICONV-OWN-001 DECIDED (Muse Q1; reconciles the iconv ownership edge;
unblocks FFI-A/B except the held Iconv.hs end-to-end path): pinned
Iconv.hs builds 4 alloca cells via `with` (2 pointer + 2 count;
iconvRecode:177-182), init pokes compile to RAW writeAddrOffAddr#
(OffAddrPointerOps.writeAddrOff installs NO F-A2 metadata by
contract), so Haskell-created cells carry no pointee ownership and
readAddrOff refuses them (verified, not inferred). Decision:
(1) IconvOps.convert REQUIRES F-A2-registered pointer cells
(readAddrOff validates owner-open/span/staleness; absent/stale ->
LOUD refusal, no native call, errno untouched). (2) Trusted
registration: NEW same-package IconvOps.registerCells (validates
pointee Addrs NATIVE+open+offset-in-span, calls
Addr.installPointerCells; F-STAB disjointness enforced) for
RTS-constructed sessions + checks NOW. (3) Prologue pins both
pointee segments; retains cell owners (args) + pointee owners +
cd session in locals (hs_iconv is UNSAFE: no safe point, locals
suffice per INV-STACK-003). (4) FFM iconv(3) on validated state.
(5) Epilogue on ALL outcomes incl -1: DeviceErrno from native
errno; ALWAYS publish advanced pointer bits (raw word store) +
REINSTALL F-A2 entries same-owner/new-offset (span-validated
first; read-modify-install under cd-session lock; any order
fails closed); store updated counts; return native status word.
(6) cd = IconvOps-private HANDLE table (iconv_t + tocode/fromcode),
bounded by open/close; NOT an address registry. FORBIDDEN:
global raw-address registry, unbounded ofAddress/reinterpret,
Charset substitution, silent raw-store change, address-range
search. HELD (explicitly out of scope): trusted creation path
for Iconv.hs `with`-poked cells (future decision iff needed).
INFERENCE (falsifiable by the 205 run): Hello stdout never calls
iconv at runtime (DeviceLocale pins UTF-8 -> pure UTF8 codec).
FFI-A relay: direct send to the running lane is mechanically
impossible (subagent_send rejected invalid_input; no peer
session); correction ships as a bounded post-delivery delta
(campaign pattern); FD/errno/locale/poll/tty rows proceed.

HELLO205 RELINK2 (Muse Q1; OUTROOT /tmp/h205-relink2; post-SPC
b7aae7b3): same 205 docs compile exit 0 (5.2MB jar), refusals
463->457, delta exactly the 6 SPC OffAddr read/write admissions
(Storable $fStorableStablePtr1-4 + read/writeStablePtrOffPtr1),
zero new refusals. Link RC=3 at the same first refusal
(localeEncodingName/foreign localeEncoding). Reachable frontier
unchanged: myThreadId# x1 + 22 foreign (Root schedule; FFI-A/B
lane deliveries recovered from retained worktrees, review
queued). Committed test_stableptrcell_exec sandboxed-launch leg
awaits the host route: python3
tests/primops/test_stableptrcell_exec.py -v.

RELINK2-CORRECTION (Root metadata traversal
/tmp/ROOT-HELLO-RELINK2-REFUSAL-FRONTIER-20261014.json, bound to
/tmp/h205-relink2/program.jar SHA256
11f2ff2870c7a60ad4c5afbfddc8e983e6ce0f734e85c222f4f1dfbf5411b34d
+ Main.main; Muse-verified counts): 23 reachable refused bindings,
zero missing identities = 22 foreign sites across EIGHTEEN
distinct first-refusal labels + myThreadId# x1 ($wdo_operation).
Labels: localeEncoding, hs_iconv_open, hs_iconv,
rtsSupportsBoundThreads, read/write/lseek wrappers, errno,
SEEK_CUR, dup, dup2, fdReady, unlockFile, isatty, ftruncate,
sizeof_stat, lflag, sizeof_termios. No dynamic-execution claim.

HELLO STDOUT DIRECTION: DeviceWrite already sends final stdout
bytes through JDK FileChannel/FileDescriptor.out; remaining
Hello stdout work is exact lowerings/adapters around the pinned
GHC Handle/encoding paths, not device plumbing.

MEM SOURCEREADY COMPLETE (Root): family 5861b52d independent
22-file review /tmp/ROOT-VECBYTEARRAY-FAMILY-IMPLEMENTATION-
REVIEW.md SHA256
7c6f77d6b13e358ef0db37d18fbdf896ccdd81d6e5f7658e9a906dc4aa6ed1d8;
runtime 257d0363 review 900266cd closes the Check migration gap.
No consequential owned source defect. Adoption rule: current
Main Primops.class postdates the historical 5920/1610 stubs, so
no rerun claim on current Main; the real registered/Haskell path
runs at Main integration (Muse-owned).

STRUCT CORE150 SOUND (Root):
/tmp/ROOT-SIMD-STRUCT-ADAPTATION-DELTA-REVIEW.md SHA256
dcb7771ab2a57fd62d5674b99929f917ca52aea4f08dbc88f11a8452367a3225.
Five changed/twelve identical; frozen raw carrier, exact Kind,
descriptors correct. Bounded harness fixes owed at adoption:
lifted function binders, small-entry wide-op negative probes,
intended literal diagnostics/kind-count shapes, full raw corpus
at small widths. Handwritten BounceCode/stubs and constant ABI
assertions are NOT Codegen/Loader/Haskell proof: adoption adds
a real compiled inline64 consumer + vector-live-over-bounce
after shared wiring; widths/caps retained.

INTDIV-EDGE-001 FROZEN (Muse Q1; 48 quot/rem names per
/tmp/ROOT-SIMD-INTEGRAL-DIV-SEAM-20261014.md SHA256
6d73f8876784241f274562707d5ad8c87afdb88915aa581aecf48424d047fe0a):
existing JVM scalar policy adopted for vectors. Validation
order: exact-Kind/null carrier rejection first, then arithmetic.
ANY zero divisor lane -> synchronous ArithmeticException (scan
all divisor lanes first; throw before constructing/returning any
result). Signed width MIN/-1 wraps to MIN, rem 0 (lane-width
modular identity, not unbounded equality). Zero-divisor and
MIN/-1 rows are tagged target-defined (native C UB; AArch64
rejects; no native-vector differential). Output: fresh immutable
VecCarrier, exact Kind, VecCarrier.of canonicalization;
remainder sign follows dividend; q*y+r==x exact on defined rows.
Word64 via divideUnsigned/remainderUnsigned. Writer Check legs
pin: kind/null-first order, all-zero-lane scan, MIN/-1 per
width, unsigned high-bit/all-ones, q/r slot independence.

MINMAX-INT-001 FROZEN (Muse Q1; 48 integer min/max names):
ordinary per-lane ordering exact, no extra edge policy. Int
lanes signed, Word lanes unsigned (high-bit included),
lane-independent, canonical output via VecCarrier.of. Writer
Check legs pin signed extrema + unsigned high-bit/all-ones per
width.

FMA-EDGE-001 FROZEN (Muse Q1; 24 FMA names per
/tmp/ROOT-SIMD-FMA-MINMAX-SEAM-20261014.md SHA256
313144f68a477e0542318990caf96f2ed4fbcd9946ceef98dd0fea7fe3c2abe5):
genuine fused Math.fma float AND double per lane (no (x*y)+z,
no double intermediate for Float). Four pinned formulas: fmadd
x*y+z, fmsub x*y-z, fnmadd -x*y+z, fnmsub -x*y-z. Exact non-NaN
bits (signed zero included); NaN outputs classification-only
per adopted ARITH-FP-EDGE-001. No native-vector differential
claim. Writer Check legs pin all four formulas incl.
signed-zero rows + NaN classification.

MINMAX-FP-001 FROZEN (Muse Q1; 12 float/double min/max names):
explicit target rule (NOT silent Math.min/max inheritance, NOT
minnum, NOT x86-MINSS-operand behavior): either-operand-NaN ->
NaN (payload/sign classification-only per ARITH-FP-EDGE-001);
mixed +0/-0 -> -0 for min, +0 for max; otherwise exact
smaller/larger finite/infinite bits; ties select the shared
value. Rationale: coherent with scalar MinMaxFamily's stated
Math.min/max choice, single-call auditable; native backends
diverge (LLVM minnum vs x86 MINSS operand selection), so edge
rows are target-defined with exact comparison only on decided
rows. Writer Check legs pin NaN-dominance, mixed zeros,
infinities, ties per shape.

F-VEC-REF-001 DECLARED (Muse Q1): shared VEC REF classification
(one object ref per vector operand/result, Kind-validated) is
the frozen carrier contract for NEW-only family source; the
actual Jstg.isRef/strict no-ENTER fix lands at Main integration
(Muse-owned) and does not gate NEW-only work.

SPC-SANDBOX-PASS (Root; Muse-verified RESULT binding):
/Users/angerman/Projects/zw3rk/jvm-ghc/.cache/root-spc-
sandbox-20261014-upljgu2i/RESULT.json SHA256
a4e2f478deed9d69dc6eedd3d201c39e4217d7e432e13a727ba1c64bcc654f56.
status PASS, 38 runs (19 O0 + 19 O1), sandbox ON, pinned JDK25,
CPU1/-Xmx256m/120s per run, output cap 1MiB, 74.622s total,
all group cleanup proven, lease released. All four owned outputs
byte-exact native19 SHA256
ac5946e551035dd81c8788932431320bbf0f2ecace5d358bb4a26ed1b82d2c1a.
SCOPE: existing compiled StablePtr12 artifacts only. NOT
claimed: full persistent-test setup success, Nix packaging, new
native run, frontend source-artifact identity proof. Earlier SDK
denials and native evidence preserved unchanged.

TEST-SETUP-LIMIT (Root; applies to committed
test_stableptrcell_exec._ensure_toolchain): the frontend-clean +
binary-mtime-vs-commit-time check is a freshness heuristic, NOT
exact source/dependency/profile/tool-to-binary binding; never
call it identity qualification. The staged
scripts/frontend_reuse_check.py is DRAFT/unadopted: do not
silently adopt it or expand packaging repair. Direct producer
routes use already accepted exact bindings; unresolved
provenance stays explicit. (Muse checked: the committed test
text makes no identity claim; no edit owed.)

FMA-MEMO-CORRECTION (Root; Muse-verified): the FMA/minmax seam's
first source binding (pinned primops.txt.pp) was mistyped
8e3bd7b; corrected file /tmp/ROOT-SIMD-FMA-MINMAX-SEAM-20261014.md
SHA256 d6a0ee382ed0cf27defd45a7f3f0685d6103ff3adaf9aaca296d2644a5ca4d8d
carries exact 8ef00edb593dbc98139489c69d3f8f7d05286a3a7d2efcccaceb925911ace79a
(Muse re-hashed the pinned file: match). Original preserved at
...SEAM-20261014.original.md (SHA256 313144f6...e3c2abe5, as
cited by FMA-EDGE-001 above; binding left historical). Other ten
bindings match. No counts/formulas/policies changed; freezes
semantics-identical; running FMAMINMAX84 writer needs no rerun
(the file itself carries the Correction paragraph).

THREAD2 SLICE STATUS (Muse Q1; myThreadId# + threadStatus#; review
/tmp/ROOT-THREAD2-IMPLEMENTATION-SOURCE-REVIEW-20261014.md SHA256
1e833ba4920a820e83b4f696043ff64099044b62dc5e0406b6b0b2dd7f25a054):
ThreadFamily emitters (slot-1 fiber into ThreadId.forFiber; single
ThreadOps.status snapshot unpacked to 3 int lanes), Specs (1,2)
/(2,4), Loader ThreadId+ThreadOps rows, claims MyThreadIdOp/
ThreadStatusOp, implemented 686->688, fixtures thread/ (positive +
3 refusals), ThreadEmitCheck + ThreadOpsCheck, Haskell --io
differential (explicit NOINLINE Main.probeAction entry).
Evidence (pinned GHC 9.14 2c2ebfa8, temurin-25.0.3, timeout
120/-Xmx1g): ThreadOps 30 + ThreadEmit 35 green; e2e 2/2 green;
native O0=O1=JVM O0=JVM O1 byte `0,0,0` (both primops x2 in JSTG
both levels); ABI 2034 (+4 tablexSpec thread rows, 0 fail),
KOVC130, SPC343/141, s2b9, check_primops PASS. Relink3: compile
457->453 (4 admitted: myThreadId1, $wthreadStatus,
threadCapability1, getSystemEventManager1); $wdo_operation reason
moves myThreadId#->killThread# (structurally verified same body;
AsyncUnwind seam owed, not this slice); link still RC=3 at
localeEncodingName. O0---io entries: explicit NOINLINE actions
link at O0+O1 (the O0 breakage was main1-ord-specific; H1 stays
O1-only by its own shape).
Review closure: wake-race fallback sealed (BLOCKED+token->kind;
token-missing+resource->type fallback; both-missing->0 settled
direction; DONE-first precedence; BOUND_PARK/STABLE_PTR,
non-edge token, unknown resource stay LOUD tripwires); memo
choice (b) recorded (helper-call shape, volatile-load fast path,
H4 identity preserved, no perf claim); inline negatives use
LIFTED binders + intended arity/results/expects diagnostics;
fixture uses stable probeAction entry (no wrapper guessing).
HELD EXPLICIT: MVar-read reports 1 until the additive signal
(14 never early); FFI 10/11 unmapped (no producer); native main
triple (0,0,0); anonymous-detached reads 0 (wake-in-flight
boundary, NOT "every missing-token legacy wait refused"); 2-cap
park/wake/observe discriminating probe QUEUED (reviewer
suggested; single-cap runIo cannot observe the race).

FFI R3 COMPLETE (Muse workflow reconcile): lane A (base r2 SHAs
41bd3d30/aa669367 verified): ICONV-OWN-001 machine (registerCells,
all-outcomes epilogue, Session lock, close-exclusion) + Fd output
validation; IconvCheck 104 + PosixFdCheck 79 narrow-green,
independently re-run. Lane B (base 9b171314 verified): output
validation incl pokeLflag, ccAddr full verified span, x86 scope
note; 102 ok independently re-run. No pre-fix unsafe native
execution. Trees retained under .muse/worktrees (r3A
...-01a139e7-3f84, r3B ...-01a139e7-4dd8). DEFERRED (fresh
session, NOT in r3 scope): FFI-A finding 4 close/dup/dup2
mirror-publication race (one owned lifecycle serialization;
review /tmp/ROOT-HELLO-FFI-A-R2-IMPLEMENTATION-REVIEW.md SHA256
257608eadc126f128541dbf6b86043e9206e575b67f8b1100114068879947fae);
FFI-B sigprocmaskLegs save/restore guard + witness (review
/tmp/ROOT-HELLO-FFI-B-R2-IMPLEMENTATION-REVIEW.md SHA256
c8364a15e27f87eb1b9c8773772b0074f43c1e73a8c75db192b6104b4c76a687).
T1-T5/shared holds unchanged.

ARITH EDGE DELTA COMPLETE (retained owner, isolated): rotating
mixed FP raw edge cases at all 6 FP kinds per delta review
SHA256 9ada8891d2dc469284aa00c117030339dfa46d9300644f8215a67243132352f5;
widths kept, no native-vector claim. Tree retained
(...-01a139f5-5184). Adoption verification (narrow runs +
wiring) owed in the integration batch.
INTDIV48 + FMAMINMAX84 lanes DELIVERED (synth verified NEW-only,
48/48 + 24/24 + 60/60 names, edge legs per freezes); adoption
owed. FMA memo correction pointer recorded above. NATIVE MEM180
awaits the Muse Addr full-span freeze. STRUCT harness fixes +
Root NAND2 remain queued. NO new launches before restart
(operator freeze).

MEM180-BYTEARRAY ADOPTED (Muse integration 081aea28): Root runtime
257d0363 (Ops f4c32fab, Check 139a703a incl the 900266cd migration
fix) + family 5861b52d (22 files, manifest-verified, familyID
vecbytearray); reviews 7c6f77d6/c2722cfc/900266cd + seam memo
2c75e692 carried. Shared VEC wiring: isRef VEC (F-VEC-REF-001),
strict no-ENTER, vec feature, prim/alg-over-vector refusal, 180
concrete Specs, Loader rows, deterministic template expansion
(SG16-3 preserved), inventory 688->868 / rows 765->945.
Evidence (temurin-25.0.3+9): RTS 1449, Emit 5920/1610/180
registered (was exit1), reg narrow partial, native-scalar legs
pass, check_primops/baseline 14/s2b 9/compiler-test green.
vecbytearray.json canonical reformat e93ea55a (whitespace-only).
Hello has no vec reps: relink frontier unchanged. Open toolchain
blocker: febuild-O0/O1 fail, pinned GHC 9.14 AArch64 backend
panics (Invalid Reg W128) on all three worker modules; -fno-code
yields no JSTG. Downstream diffs skip. Operator call.
MEM-NATIVE-SPAN-001 Addr freeze also landed (066f36a9,
NativeSpanCheck 22/22). ByteArray span freeze confirmed already
committed (6ab16bcd); no duplicate landed.
FIX BATCH VERIFIED (coordinator re-runs): FFI-A IconvCheck 131/0
+ PosixFdCheck 97/0 (lane ...-bee7; IconvOps 7512b847, Check
5966eeac, FdCheck 4cd08a9f; A4 Ops/Table identical); FFI-B
posix-term 111/0 file-redirect (lane ...-da0c; Ops 1c33133c,
Check 617d4fbb; x86_64 runtime + piped-stdout instability stay
open per lane notes); ARITH VecArithCheck 837 + Format selftest
76 (lane ...-eee4; heavy GHC/febuild/diffs coordinator-owned,
not run). KillThread blocking correction verified (lane1 tree;
Ops 071552c4, Check 419e5a3a; 108 cases incl distinct-owner
ack/masked/dead-target legs; never-parks narrowed to
dead/self/sync-inline). Native-MEM180 harness correction
verified (EmitCheck 605d726c only; 997/refusals/RTS1422 green,
registered red by design). A4 kernel-ordering discrimination
follow-up dispatched (bee7 tree; must fail old-Ops+new-Table,
pass new-Ops+new-Table).
GATE NOTES: spec_gen.check was red at HEAD (ThreadId# SG16-5);
mapped ThreadId#->UNLIFTED per live Thread2 Specs. Baseline
mutant arms made stale-proof (dynamic unclaimed pick; the
Int8QuotRemOp assumption died at fcfa3643). Full discover still
carries pre-existing/environmental reds (exec status-3 via
frontend symlink/nix denial, stale admission-message
expectations, jsonschema/JAVA_HOME env) proven unrelated (VEC
appears in no other path; wiring diffs additive).
HELLO-FFI ROWS (Muse; branch agent/grok/0028-standalone-adopt):
localeEncoding row (6f3b28e1: exact ccall-unsafe-static
localeEncoding(void#)->addr to LocaleIconvOwner; new
FFIAdmissionCheck 25/25) + IconvOps adoption (1b003db6,
819 lines reviewed current bytes 53646ca7) + open/close rows
(0572e218: hs_iconv_open(addr,addr,void#)->int64 to
IconvOps.open, hs_iconv_close(int64,void#)->int32 to
IconvOps.close; FFIAdmissionCheck 55/55; test_runtime 315).
Relink RC=3 stop walked localeEncodingName -> iconvEncoding9
-> throwErrnoIfMinus1_ (__hscore_get_errno); frontier 22 ->
20 rows. OWNERS: Muse shared integration + Hello rows;
Root fork2 delivered 609d4dfe (0 writers, registration owed
to Muse). NEXT DEPENDENCY: errno row (trivial) then
hs_iconv convert, blocked on the call-site owner-capture
seam (F-A2 establishment; open/close deliberately seam-free).
HELLO-FFI ERRNO ROW (Muse; 80bccf53): exact ccall-unsafe
__hscore_get_errno(void#)->int32 (22 identical sites) to
DeviceErrno.get; FFIAdmissionCheck 70/70; test_runtime 316.
Relink stop: throwErrnoIfMinus1_ -> errnoToIOError on
base_strerror_r (newly surfaced beneath errno, no staged
fixture/leg yet); 20 -> 19 rows. NEXT: strerror row needs
fixture + runtime leg + s2b allowlist extension; exact
native-differential message parity is the design question
(GNU vs XSI strerror_r variants). Root killThread consumer
lane active (test-only, no overlap); fix-lane FMA/INTDIV
outputs retained for adoption with verification runs.
HELLO-FFI STRERROR ROW (Muse; 221c5eb7): exact ccall-safe
base_strerror_r(int32,addr,word64-lit 512,void#)->int32 to
row-specific SAFE request/completion (request parks on rooted
lane, worker binds checked XSI pair off-capability, INT32 via
scheduler handoff; no sync fast path). Seams: Kind.SAFE_STRERROR,
ThreadOps 10, snapshot ALWAYS_LIVE typed, Main foreign
rootdrive, runOne owner fault cleanup, RtsIface pin extended.
StrerrorCheck 72/72; FFIAdmissionCheck +19 section pins (8
mutation axes); ThreadOpsCheck +2; s2b 53 docs; test_runtime
317. Relink: 205 docs RC=0, refusal delta exactly -1; stop
errnoToIOError -> iconvEncoding6 (hs_iconv convert, known F-A2
seam); frontier 20 -> 19, nothing surfaced. NEXT: hs_iconv
convert owner-capture seam is the blocker; independent lanes
(thread-labels/STRUCT-MEM180/INTDIV-consumer) running, Root KT
adapter closing.
SAFE STRERROR LIFECYCLE (Muse; a8b65a74, 731b7105, 6e6f1824):
completion-window settle retention (typed settled request to
owner unlink; snapshotInflight interval regression), then
nonmutating cancel + Blocker.afterWake exact-token unlink at
owner wake (late async cancel through clearBlockForAsync keeps
LOST + request), then shutdown-message exact-token cleanup
(shut.* failing-first proven). StrerrorCheck 72 -> 80 -> 84 ->
87; SelfCheck 317/317; helper pins 4/4.
KT ADOPTION (Muse; 0bf43eb3): Root batch f40088d9 -> b75ff47b ->
0ca74ff6 + native 6693444a, 4 in-tree reproduced proofs.
LABELS ADOPTION (Muse; 88cd9284): labelThread/threadLabel/
isCurrentThreadBound rows + shared wiring + goldens.
STRERROR-HASKELL ADOPTION (Muse; 4b839768): Root fixture
6c8d9700 + consumer 780a7f24, 6 new paths exact bytes (Java
754fc67c/87c0cbe5, case 0a0594f4); O1 doc+JAR 8-row PASS carries
(no rerun; only newer RTS delta is off-path). Reg case
wired-unproven; O0 variable-length explicitly unclaimed. (First
attempt 0a0e8052 swept 2 staged frontend-reuse drafts; repaired
via soft-reset, drafts restored staged byte-identical.)
HELLO-FFI CONVERT ROW (Muse; 98044147): exact
hs_iconv(int64,addr x4,void#)->word64 (iconvEncoding6; corpus
Iconv b11a9011) to IconvOps.convert; FFIAdmissionCheck convert
section 19 pins. ABI 2491 -> 2506 (+15 net, stashed-rebuild
verified). s2b 9/9, runtime OK. Relink: BUILD RC=0, run RC=3
past convert to $wreadRawBufferPtr on rtsSupportsBoundThreads;
frontier 19 -> 18 (hs_iconv exactly -1), reachable +2 admitted,
0 missing, 0 surfaced. Link-time row only: convert execution at
runtime is decided by the run; unregistered cells refuse loudly
per ICONV-OWN-001; with-cell trusted creation stays HELD. Root
iconv-haskell producer fixtures (2 new paths) in prep; no
runtime/F-A2 decision change.
RETENTION NOTE (honest, inherited): ordinary Scheduler.shutdown
before native completion detaches bookkeeping while the queued/
current worker retains storage to actual return; pre-existing,
does not invalidate normal-return O1 qualification. Observed
same-shape edge (scoped out, reviewer to confirm):
applyBlockedIndefinitely cancels without afterWake.
LANES (5 active writers): Muse (Hello/shared integration);
FMA-edge fixtures (workflow, running); Root iconv-haskell
fixtures (2 new paths, 0 heavy); INTDIV retained author
(actual per-lane transport repair, redispatched); Fork2
mechanical adoption (10 new paths, verification by
integrator). Returned awaiting intake: NAND2 proof, spark-primop
4 names, F-A2 researcher report. NEXT: rtsSupportsBoundThreads
row; adopt ready batches with verification; no push.
INTEGRATION BURST (Muse; 5910e0d1, 0ab075b4, 5af4b99c,
ae5e6983, b13b7b7d): NAND2 22/22; fork#/forkOn# wired (874
names; ForkOpsCheck 57, ForkEmitCheck 12 + --haskell 5-row
O0/O1 native match; ForkOpsCheck byte-moved to compiler/test
per KT precedent) + spark seam staged (52 checks); INTDIV tag
fixtures staged (GHC 9.14 -Wall -Werror + TAG-DISCRIMINATES,
limits explicit); spark doc honesty; FMA-edge corpus staged
(33 OK, 1 skipped; packed names match accepted vecfmaminmax
direction). Iconv consumer first attempt: open(UTF-16LE,UTF-8)
returned -1 pre-worker (Root diagnosing binding/sandbox; F-A2
gap not yet reproduced).
ROSTER (6 writers, at ceiling): Muse (Hello/shared); Root
iconv consumer (0 heavy); INTDIV selected-scalar (vecintdiv
lineage); atomics-NAND legs (8 names, new files); offaddr-as
legs (9 names, new files); spark family prep (4 names, new
files). Next runnable: selected-scalar ABI; atomic/offaddr
ops+checks; SparkFamily+EmitCheck; then rtsSupportsBoundThreads
relink. Missing: 68 names (874/942 union). NEXT: adopt lane
outputs with verification; no push.
RETURNS (2): INTDIV expectEdgeLane (+44, pure addition, total
spine, documented preconditions); offaddr-as VecOffAddrOps +
663-line check (6 OffAddr SIMD legs mirror VecByteArrayOps,
delegate to Addr span-checked transfers; array-as trio
correctly deferred to existing ops). Both queued for
post-release verification (GHC typecheck + javac/run). Active:
Muse (bound-threads row source-done, build queued) + Root
iconv continuation (holds heavy) + atomics-NAND + spark-family
= 4 writers; INTDIV/offaddr authors retained for fixes.
ICONV-OWN-001 PRODUCER AMENDMENT (once; amends the raw-store-only
hold at ~3685, keeps the consumer strict): the actual O1 worker
reproduces "REFUSED: readAddrOffAddr# unregistered pointer cell
at 0" (Root charset-corrected run; open now passes, preflight
correctly refuses). The `with` poke path is real, so the HELD
trusted-creation decision is now taken: typed NATIVE Addr
stores at the producer (OffAddrPointerOps.writeAddrOff) retain
validated owner/offset/expectedBits; word-to-address recovery
and consumer registration stay forbidden. Contract (frozen):
validate target open/offset-in-[0,size]/checked base+offset
AND destination full-8B/writable/lifted BEFORE any byte
changes; prebuild the immutable per-cell table update; write
bytes then release-publish under source-owner serialization;
preserve unrelated PointerCell records VERBATIM (no
installMerged/installPointerCells rebuild: no failing on
closed neighbors, no reauthorizing stale ones); invalidate
partial overlaps; NULL-word zero rule; PURE-nonzero never
registers; STATIC refused; raw word stores/copies NEVER create
ownership. Existing unsynchronized native mutation/close races
stay explicit. Probes: retargeting, multiple cells, stale/
closed neighbor preservation, raw refusal, out-of-span and
nonmutating guards, actual frozen Iconv18. Seam owner: Root
isolated lane (NEW NativePointerStoreOps.java + NEW targeted
test; OffAddrPointerOps.java routing/docs ONLY; no
Addr/NativeSegment/Spec/Codegen/Loader/registration edits).
Existing raw-store-only test pins update at adoption (mine).
Consumer (convert requires registered cells, loud refusal,
errno untouched) UNCHANGED.
NARROW-CAS HOLD EVIDENCED (Root triage, no probe run): pinned
Temurin 25.0.3 src.zip confirms byte/short FFM VarHandle forms
have no CAX/CAS entries; long[] backing would not enable
them. The 8/16 + Addr-typed RMW hold (6 names) is a genuine
contract dependency, not an untested shortcut. NAND single-CX
legs (2 names) proceed on the frozen word lanes; multi-attempt
memory-order row stays coordinator-owned.
SPARK VERTICAL COMPLETE + PROOF LANES ADOPTED (Muse 453d55a5):
11 NEW files (spark/nand2/vecoffaddr Bridge+Check+reg_case).
Adoption corrections: 3x popR/Stop.frame(1,0) (checking roots
enforce result counts; lanes omitted it); vecoffaddr families
-> ['offaddr'] (schema); spark fixture (mkThunk 41#) (41/42
contradiction) + dummy Int# worker args (GHC-48099, staged
fixture never compiled). Native -O1 -threaded 6 rows
(6b29495f...), FE O0/O1 docs (5518af4f.../b7778041..., all 4
sites), doc PASS 6x2 + JAR PASS 6 exact. VecOffAddrEntry
-fno-code -Wall -Werror PASS (180 concrete names valid).
NAND/vecoffaddr JVM runs staged behind Main registration.
VecIntDivSelectCheck --jstg takes N docs (SELECT + EdgeVector).
TOOLCHAIN HYGIENE NOTE: FE captures ran under store
python3.14.6 + store jsonschema 4.26.0 (5-path PYTHONPATH),
NOT the pinned devShell python312: nix daemon socket is
unreachable from the Main sandbox (nix develop fails), so the
devShell cannot realize here. Pinned GHC oracle, pinned
ghc-jvm-frontend, and rebuilt in-tree jars did the real work;
python drove orchestration + jstg2 validation only. Re-run
under the real devShell when/where it realizes.
TYPED-POINTER PRODUCER ADOPTED (Muse 17b242b7, Root bytes
07470d29/de60db99/46bc9db6 exact: c326/cc5/b9e21b72/341c28dc/
24e43d36/b6412c05/06d77805): typed NATIVE stores register
owner/offset/expectedBits; raw/PURE/STATIC rules unchanged.
Legacy pins corrected per 0bd916c6 (typed roundtrip/retarget,
raw keeps stale-word pin, 4 refusal-message updates incl 2
value-refusal). In-tree: NativePointerStoreCheck 176,
OffAddrPointerCheck 89, AddrPointerCheck 93, IconvCheck 150/0,
SelfCheck 317/317, Iconv18 doc + JAR byte-exact vs frozen
native18 (26d74d7c...) from O1 d2f2bf8c....
NAND HOLD SPLIT (recorded): 4 byte/short-CAS names are a JDK
carrier limitation (no CAX/CAS in byte/short FFM VarHandles,
Temurin 25.0.3 src.zip); 2 Addr-typed RMW names are an
ownership/atomic-metadata contract hold. Not one cause.
INTDIV ROUTE (Root read-only triage, Main action): AArch64 NCG
rejects vector quot/rem before FE finishes; pinned GHC has all
24 names + exporter support. Smallest route is pinned LLVM21
(-fllvm): flake.nix gains one line (llvmPackages_21.llvm in
devShell packages, no lock change; Main cannot nix-eval here,
daemon unreachable). Root tests real INTDIV capture in next
granted heavy window; VecIntegral48 helper/emitter/spec
registration still owed by Main. O0 JVM/startup/Hello/full
persistent cases remain unqualified throughout.
FD-WAIT DECISION (waitRead#/waitWrite#, Hello critical path):
Exact Hello sites: waitRead#/$wreadRawBufferPtr + waitWrite#/
$wwriteRawBufferPtr, shape (Int#,void#)->() (WaitReadOp/
WaitWriteOp, State# only). NioWait (signal pipe) and
FdReadySafe/DevicePoll (carrier park, fiat-ready, EOF-blind)
are NOT valid shortcuts per read-only review.
Design: row-specific FdWaitOps service. ONE bounded
multiplexing daemon worker, finite native poll(2) slices OFF
capability (FFM, StrerrorOps dlsym pattern). Inline
timeout-0 poll fast path on capability (real observation, not
fiat): ready -> CONTINUE. Else Fiber.park + INTERRUPTIBLE
Blocker + new WaitEdge FD_READ/FD_WRITE -> ThreadOps
BLOCKED_ON_READ=3 (existing) + new BLOCKED_ON_WRITE=4.
Exact-token cancel: live waiter REMOVED (poll slices are
recallable), settled LOST, afterWake unlink, owner wake
messages. Capacity 64 concurrent waiters, loud REFUSED
beyond (Hello needs <=2). Lifecycle: capture PosixFdTable
incarnation at submit; worker NEVER holds lifecycleLock
during poll; recheck before readiness publication;
close/dup2 invalidation wakes with bad-fd IOError.
EOF/hangup (POLLIN/POLLHUP/POLLERR) is READY without
consuming bytes (poll never consumes). Spurious wakeups
allowed (level-triggered re-poll); missed wakeups forbidden.
RootSnapshot FD arms (typed pending/settled); Main
waitForeignRoot recognizes fd-lane pending alongside
strerror. Admitted boundary: any fd >= 0, poll validates.
OPEN: canonical bad-fd Haskell exception binding. GROUNDED
NEXT: bounded native probe (non-threaded oracle,
timeout-guarded waitRead# 9999#) observes hang vs IOError
(+message) BEFORE the Con binding is written; no invented
binding. Close-before-ready -> same bad-fd IOError
(documented; revisit on differential evidence). Tests:
FdWaitCheck with REAL FFM pipe() fds (empty/readable/EOF/
full->writable, independent waiters, closed/reused fd,
masking/cancel/race/shutdown) + Haskell O0/O1 fixtures under
the NON-THREADED oracle profile (threaded exercises a
different path) + Hello relink past both rows.
LLVM CLI CORRECTION (review): raw ghc-jvm-frontend takes
direct -fllvm among GHC FLAGS, not --ghc-opt=-fllvm. Root
granted next heavy window for ONE O1 normal-FE -fllvm
INTDIV capture (Select1fee/EdgeVectorc9ce, frozen FEebd31c5c,
fresh admission, owned outputs, stop-on-failure).
ALLOCATION 20261015 (4 writers, 1 heavy-granted-idle): Main =
Hello fd-wait service/emitter/wiring + integration (source-only
until Root releases); Root = ONE O1 -fllvm INTDIV capture
(granted, not started); fdwait-proof lane = fdwait fixtures +
Bridge/Check/case per e20ee1bb (implementing); fmaedge-proof
lane = vector-FMA-edge entry + consumer, staged-or-runnable
on LLVM outcome (implementing). HELD OPEN, not dispatched:
narrow CAS x4 (JDK carrier) + Addr-typed RMW x2 (contract);
NAND fixtures (delivered, no dup); minmax/FMA-scalar
qualification (heavy-mine); VecIntegral48 (needs LLVM
result); catchSTM frames (mine); compact/control0/BCO/
annotateStack/alloc-counters/anyToAddr/closure-inspect (need
representation decisions); listThreads (M1-excluded); Vec
arithmetic templates (producer-blocked); STRUCT/MEM180
(behind Main Addr freeze). NEXT MILESTONES: Root LLVM
outcome -> (a) Main fd-wait probe/bind/compile/FdWaitCheck/
Hello relink past wait rows, (b) lane adoptions, (c)
VecIntegral48 + FMA-edge qualification if route lands.
BAD-FD ORACLE (pinned 9.14 non-threaded -O1, /tmp/badfd-probe,
binaries ab9f99b5/3345fe3f, timeout-guarded): waitRead#/
waitWrite# on closed fd 0..23 RAISE catchable IOError
`awaitEvent: invalid argument (Bad file descriptor)` (RC=0);
fd <0 or >=1024 FATAL-belch + exit 1 (`out of range for
select (0--1024)`); closed fd 24..1023 HANGS (124). fd 0 at
EOF (/dev/null) RETURNS immediately (EOF is ready).
FD-WAIT CONTRACT DECIDED: raise the observed IOError shape
(location awaitEvent, InvalidArgument, EBADF) for EVERY
invalid/closed fd (poll POLLNVAL/EBADF, any value).
Deliberate loud divergence from native's hang (>=24) and
fatal belch (<0, >=1024): poll(2) has no FD_SETSIZE limit,
and hanging/killing the JVM for a bad fd is never
acceptable; Hello never exercises those regions. EOF-ready
matches native exactly.
SCOPE NOTE (ADR 0024, INTDIV capture route): AArch64 accepts
W128 / rejects W256-W512 unconditionally (even -fllvm), so the
24-kind module can never traverse the normal route here. The
exact frozen conservative-jstg-only candidate (ebd31c5c) is
adopted for ONE isolated O1 no-link/no-homeTH INTDIV 2-module
capture (docs/names/shapes/hashes/selectedEntry ABI); full48
stands, no 128-partition. Normal route/transparency tests
unchanged; per-lane JVM-vs-scalar differential still owed
(Main VecIntegral48). LLVM unnecessary for this capture.
INTDIV CAPTURE PASS (ADR 0024): FEebd31c5c --jstg-only -O1
-no-link 2 modules 0.667s/171.8MiB; validator PASS 2 docs;
48 names/24 shapes/worker reps/import hashes/selectedEntry
ABI checked. EdgeVector e2c2f1dc.../737013B, Select
5fb3ce86.../150831B, receipt 484f8392.... No JVM/native
transparency claim. VecIntegral48 integration + SelectCheck
sweep queued behind Hello fd-wait (first critical path).
ADR ERRATUM: LLVM21 output 0jq... IS realized (exact-lock
eval + binary hashes); packaging missing-data unqualified.
ROSTER 20261015 (3 live writers + 1 granted-heavy qualifier):
Main = fdReady unsafe+safe rows + intakes + CAS/annotateStack
decisions (heavy: held, nothing running); Root-posix-fdwrite =
PosixFdOps.write + NEW check (transferred, isolated);
fdready-proof lane (01a13e83-b2a5 follow-on 01a13f34-e5bb) =
5 NEW fdReady proof files. Research terminal (apstack: no
NEW-only mapping without shared AP_STACK decision; alloc:
needs real accounting semantics). Delivered-pending-intake:
fma84-follow, vecoffaddr-follow, fdwait-blocking-follow,
fdready-check (cd1d96ee, 131 checks). Queued: FMA/CAS/intake
adoptions, VecIntegral48, NAND26 run, prompttag/close/reserve
adoption, MaskFrame/catch-pop/spill fixes, listThreads/
compact/BCO decisions. Hello: c_read committed (f26119d6),
fdReady next, stdout milestone after.
ROSTER 20261015T13:57Z (supersedes above; tip 540c7356):
Active writers (3): Main=self (shared Spec/registration/Codegen/
carriers/inventory/manifests, Scheduler/iface, Hello relink, intake;
leases 0028-lane-*); B-fix (VecIntDivDenseSelect.hs pinned-9.14 parse
fix, seed 928e9d8b/deff4438); startup-bootstrap (NEW
NativeBootstrap.java + NativeBootstrapCheck.java; CLI/runIo wiring
stays Main). Delivered-pending-intake: D-OffAddr byte consumer (2
files, 18/18 structural, javac clean); safeIO v2 (NativeOpLease/
SafeIoOps/MessageSafeIoComplete/SafeIoCheck 123/123 in-lane).
Research (not writers): RO-narrowCAS, RO-threadcompact (contract
texts only). Retained-for-fixes: stat/A/B/C/D/safeIO authors.
Integrated: stat-fields a8821963 (31/31), ContinuationHaskellCheck
3c18657a (27 EXPECTED==retained native SHA 23f5d25f), MinMaxExact
lib 540c7356 (8064 summary). Carried: Root15/15 cf9b1976 unchanged;
catalog 930/990 (+48 INTDIV); general64 transport hold explicit.
Blocked: C .hs + committed FMA slice (60 vector min/max names
ungrounded in pinned GHC; scalar-only min/max exist; grounding
decision owed); INTDIV dense capture (producer route/scope);
Hello stdout (needs safeIO intake + native startup + relink).
Hello: SAFE read22/write20 bodies; next runnable = safeIO intake,
--profile native startup run, relink past safe read/write.
ROSTER-CORRECTION 20261015T14:06Z (tip 9a429bd3): the 60 vector
min/max names ARE grounded in pinned inventory — vendor
primops.txt.pp VecMinOp/VecMaxOp (lines 4316/4322,
vector=ALL_VECTOR_TYPES), compiler name table, and the tested
GHC.Prim interface (prim-min=1 via :browse) all carry them. The
earlier "absent/ungrounded" record (540c7356 message + ROSTER
13:57Z blocked line) is superseded: wrong tree was checked
(nix-store upstream source) with a concrete-name pattern that
misses base-name+vector-expansion entries. Actual defect was
fixture imports only: GHC.Exts does not re-export the new primops
(exts-min=0, exts-quot=1). Repaired: committed VecFmaMinMaxSlice.hs
+1 import (pinned -fno-code clean, 9a429bd3); lane-C .hs returned
to retained C-fix lane (0028-lane-cminmaxfix, seed 1cc14883) with
the proven fix list (import GHC.Prim + 8 lowercase converts; casts
already correct). C-hs HELD is now C-fix ACTIVE. B integrated
095e753f, D integrated 651b299d, startup 12/12 awaiting commit. No
pin/oracle change made; source-only 756 stays planning, not qual.
ROSTER 20261015T14:16Z (supersedes 13:57/14:06; tip 883d6f10):
Active writers (1): Main=self only. All lanes delivered+integrated:
stat a8821963 (31/31), A 3c18657a (27 native-gated), B+C-fix/D
095e753f/a27ccd7d/651b299d (pinned-clean, staged), C-java 540c7356,
startup d212df15 (12/12), safeIO a9eec2be (134/134, Root HIGH
confirmed-fixed). Integrator wiring done: Message permit,
Scheduler.applySafeIoComplete, RootSnapshot arm, close adopt
68e50c42+eb8770bb (f231320c) + lease hook 3b6cbda7 (close 5/5),
shutdown detach + foreign-root wait 883d6f10, --profile CLI
d2829ec9 (bogus=2, native+pure link reach admission). Research
delivered (complete, filed in workflow result): narrowCAS =
64-bit aligned volatile-only, no narrow atomics w/o ADR; BCO/
compact/listThreads have 3 owed decisions (M1 DONE-enumeration,
compact D1-D7 seams, BCO interpreter-vs-refuse). Assembled batch
green: 134+5+12+31+91+103+127+55+2690, check_primops PASS; carried
Root15 cf9b1976, catalog 930/990, general64 hold. Blocked/next:
(1) Hello past wrapper22 admission refusal (safe foreign-op
admission rows, mine); (2) ready numeric Spec/Codegen/Loader
registration batch FP/ARITH/STRUCT/OffAddr (mine); (3) dense/241/
8064 captures + producer route/scope (mine). No active authors to
retain; D/C/B/startup/safeIO authors on call for fixes.
ROSTER 20261015T14:36Z (tip b3a9b42a+rubbish; 6 writers incl self):
LAUNCHED workflow 0028-simd-five-writers (leases 0028-w1..w5,
started 14:34:15Z; all isolated, TOCTOU-free disjoint paths):
W1-intarith (vec integer arith/quotrem): VecArith*+vecarith/**+
vec-arith.json; primary seed 01a139f5; next runnable = reconciled
runnable slice vs current PrimopFamilySpi/CodegenCtx.
W2-fp (vec FP/FMA/minmax): VecFmaMinMax*+VecFma/MinMaxOps+
MinMaxDecode*+vecfmaminmax/**; primary 01a13f53-cede; reconcile
with integrated VecMinMaxExactCheck (no dup tables); next = same.
W3-structmem (struct+memory): VecStruct*+VecOffAddr*+OffAddrWord/
Wide*+addrcopy tests; primary 01a13cfa-b529; reconcile with
integrated D consumer; next = same.
W4-control (fork/kill/mask/threadobserve): ConcurrencyFork*+
KillThread*+CatchMask+ThreadObserve*; primary 01a13aec; shared
control adoption + collection hook are mine (stage as unresolved).
W5-cas (narrow CAS): NarrowByteArrayCas*+SubwordAddrCas*+
AddrPointerAtomic*+ByteArrayAtomicNarrow*; primary 01a13abc-599e;
NativeSegment/ByteArray seam is mine (stage as unresolved).
IMPLEMENTING (self): Hello past eventManager/enabled_capabilities
data-label refusal (per-scheduler cell semantics, no hardcoded
count); then native stdout run. Root b3a9b42a review: no
consequential defect, SafeIo134 carried. QUEUED (next refill):
FdWaitBlocking, ExcRootsSynthetic, scalar wordmul2/wordquotrem2/
intmayoflo/wordadd2/narrowpdep, Exp/Trig/Hyp; Compact+HOLD;
NativeProfiles tip SUPERSEDED by adopted NativeBootstrap (dup).
DELIVERED: all ABC/D/stat/startup/safeIO lanes integrated.
Deps: shared Spec/Codegen/ABI/carriers/inventory/manifests +
general64 transport + CAS seam + collection hook are mine; SIMD
lanes never block on Hello/fdReady. Catalog still 930/990 (+48
INTDIV); 756 source-only is planning, not qual. No push.

ROSTER 20261015T15:31:52Z (tip b4ef3517; 2 writers incl self):
DELIVERED: 0028-simd-five-writers 5/5 (complete, 14:56:38Z;
source-only, intake queued, NOT integrated). Refill R1/R2/R3
terminal complete=false: R1 marker-format deviation (confirm
authorized); R2 HELD (S5 byte-exact done, exhausted-pair RED
needs Fiber-vs-test owner decision); R3 HELD (4/4 RED: ops
never update pointerCells); R4 INTAKED 549d00d7 (17/17).
R5-catchstm DELIVERED 15:31:52Z (128+28 PASS, 91+/0-, SHAs
verified, 3 edited files clean-apply vs d39f4c4e; intake =
copy 12 + register CatchStmFamily + run owned checks).
ACTIVE: W5PTR pointer-CAS/exchange REPAIR (retained W5 author,
lease 0028-w5ptr-repair, owns AddrPointerAtomicOps/
NativePointerStoreOps/NativeSegment-pointer-internals/Addr-
readAddrOff+owned checks; these 4 runtime files frozen for
integrator until delivery/release; AddrPointerAtomic* is
source-only, absent from Main). SELF delivered 7 slices:
cell c59c454d (EC 9/9), eqAddr d2fe4da0 (12+6 exec),
hs_free 75f97575 (StablePtr 25/19), store legs+rows 8caec067
(18+17), pin 70b0d227 (SelfCheck 319), R4 intake 549d00d7,
termios lflag/poke/cc b4ef3517 (ABI 2772, +27). check_primops
930. Root15 cf9b1976 + native O0/O1 23f5d25f carried.
HELLO: compile exit 0 (205 docs, 384 refusals at compile,
event chain + lflag family now LINK-admitted); link-only
--profile native --io exit 3 at setCooked4/__hscore_icanon.
NEXT (self): 44-label __hscore census done -> constant-family
rows batch (legs: PosixTermOps.Layout consts; syscalls
open/fstat/stat separate) -> relink -> native stdout. QUEUED:
FdWaitBlocking, ExcRoots, scalar arith, Exp/Trig/Hyp,
Compact; W1-W5 SIMD intake batch; R5 intake; R2/R3 owner
decisions. Deps: Spec/Codegen/ABI/carriers/inventory/
manifests/general64/CAS-publication/collection-hook mine.
Catalog 930/990 integrated-names; 756 source-only planning;
qual = Root15 + owned checks only. No push.

ROSTER 20261015T16:00:36Z (tip d96b18e8; 5 writers incl self):
ACTIVE: self (Hello const rows/link; next sizeof slice + SIMD
intake). R5fix2 round-3 (retained R5; lease 0028-r5fix2-unwind;
full-ancestor validation + semantic-unwind restart; Scheduler/
Dispatcher/STM frozen to it). W2 FP acceptance (0028-w2-haskell;
post-delivery docs-fix QUEUED: checker e6bb6f86 must bind
expected bytes to pinned ModelMain f3e99483, keep 601-row
comparison, vector differential pending). W3 struct acceptance
(0028-w3-haskell; 248 rows + bounce). W5 narrow 56-row consumer
(0028-w5narrow-haskell; NO helper rebuild). RESEARCH (not a
writer): narrow envelope RO (proposal corrections recorded:
real padded envelope, cover-CX retry, pin-serialized ByteArray
casInt8/16 pair first after consumer; Addr mixed-width stays
open; D5 UNQUALIFIED, not UB).
DELIVERED: W5PTR INTAKED e77495e6 (4 files only, 45+96+litmus
green, review clean; pointer paths released). R5fix round-2
(159+224+45+28, 9.14 O0/O1 byte-identical to 9.8.4 rows)
SUPERSEDED by round-3 findings. Catalog 930 unchanged.
SELF: icanon slice d96b18e8 (legs+rows x5; Darwin values host-
probed, Linux glibc-2.42-pinned; PosixTerm 117, ABI 2793 +21).
HELLO: compile exit 0; link past $wsetCooked; now $wtcSetAttr/
sizeof_termios. NEXT: sizeof-family rows (termiosSize/
statStructSize/sigsetBytes legs exist; siginfo/bufsiz TBD) ->
relink -> native stdout; SIMD shared intake batch (W1 waits
registration/STRUCT/general64, not fixtures). QUEUED: o_*/f_*
consts, syscall rows, saved_termios lifetime. No push.

ROSTER 20261015T16:47:13Z (tip 4fb108b8; 1 writer: self;
all lanes delivered, intakes queued):
REGISTRATION DONE: ARITH114+FMAMINMAX84 wired (Primops Specs,
Loader, catalogs, generator branches, PIN 1191/1188, guards).
check_primops 1128 PASS byte-identical; table 14, guard 24,
s2b 9 (eqAddr golden updated for reviewed d2fe4da0 carrier
change; 32 reviewed fixture allowlist entries; tmpdir test
fixed to no-write sibling boundary); ABI 3205 (+396).
W1 registered-mode 3/3 RUNS; W2 consumers past refuse-gate.
PLANNING (concrete, operator-verified): 1128/1491 = 702
scalar + 426 SIMD registered; remaining 33 scalar + 330 SIMD
(STRUCT150+OffAddr180 source-delivered, adoption/qual
pending). 1191 raw rows incl 30 generic templates (1128/1188
would misstate). Pin 8ef00edb, tableTSV b7e1ca98. No compat
inference from counts.
COMPILED-LEG BLOCKERS (observed, not planned): pinned FE
9.14 AArch64 PANICS on vector Slice (getRegister CmmVec) =
native-vector hold confirmed; --jstg vector legs blocked.
GHC macOS native link blocked (libiconv/arch mix). W2 601-row
Entry module missing (author gap; probe 17-row parts exist).
Scalar-model legs stand (W1 64, W2 11/11 re-verified Main).
DELIVERED/QUEUED: R5R0SEED 264 (r0-seed fix; intake next;
update-restart HELD until intake+review; ancestor/lock/mask
carried). W3FIX (input-mode fix + 128/bounce accepts; intake
next). W5SPAN2 intaked 8ac3814f + review-clean (549);
contents HELD lifted. W5ARRAY ff24ac0c, W5PTR e77495e6,
R5-round3 2c31f329 (HELD on update path) carried.
HELLO: link past sizeof; frontier $wtcSetAttr/tcgetattr
WRAPPER op (new category; legs exist; slice scoped next).
ADOPTION (Goal24 decision, before dependent edits): select
64-bank target-profile/RTS ABI revision for general64 wide
unpack (ADR0012 permits profile-selected fixed bank cap;
exactly64 suffices for unpackX64). Rationale: smallest route
per fresh adversarial source review (no new spill channel);
Fiber/PAP/AsyncResume/Codegen/Admission/root derive from
cap/length; 65 refusal stays the profile bound, not permanent
64 refusal. Seam (mine, serialized): Abi.REGISTER_CAPACITY +
Abi.RTS_ABI, profiles/initial-profile.json register_capacity/
rts_abi; rebuild ALL consumers (inlined constants),
regenerate artifacts/manifests, relink; verify pins by
changed contract. Captured JSTG profiles lack RTS_ABI/cap:
Hello205 needs RECOMPILE/relink, never recapture; profile/
JSTG ABI IDs preserved. After seam freeze: W3/W1 disjoint
64-acceptance (tail/non-tail/yield/bounce, lane63 bits, 65
refusal, old-ABI link rejection, root/bitmap restore; all64
vs scalar oracle + bounded RSS). Full qual pending. No push.
SIMD-CAPTURE-SCOPE (Goal24 note, ADR0024 consequences; before
port): Main frontend exports JSTG only in-memory then codeGens;
CmmVec panic leaves NO full-vector capture. Narrow scope: port
the reviewed conservative --jstg-only route from
root-vector-producer@1d0507b544e9fba7f89d48bcb18fc4888ecd38b6
for the SIMD acceptance corpus ONLY (ARITH/FMA/MINMAX/STRUCT/
OffAddr + narrow-CAS fixtures). Preserve conservative LFInfo
behavior + existing refuse guards (effective link/TH/QQ/Cmm-lint/
incompatible modes) + user-staged reuse files; validate exact
pin/source/import closure. ADR0024 INTDIV exception NOT
inherited. No native-vector PASS claim.
NARROW-ADDR path (RO adversarial; decision owed by me before
runtime edits): canonical storage-only gate for ALL
participating guest atomics (32/64/word fetch/read/write,
typed pointer stores/CAS/exchange, new 8/16) + checked
aligned physical envelopes behind EXACT public logical views
(INV-RTS-004 ordering decision, explicit). ByteArray borrowed
owners get proven envelope+gate from trusted Pin (never infer/
extend raw segment or retain Pin backref); replacement/unpin
keeps old-owner detachment. Preserve typed pre-RMW table/old
witness/winner-only publication; numeric writes never invent
pointer ownership. JDK25 byte/short FFM CAS unavailable
(src.zip d7f596e1): no direct-byte escape. W5 owns helper/
acceptance after frozen accessor/gate contract; reuse
SubwordAddrCasOps in W5 tree. Raw/external native-sharing
limits explicit, not UB.
ROSTER live (3) + refill (3): SELF (shared ABI/profile/Spec/
Codegen/carriers/inventory/Hello chase; 64-seam + wrapper rows
in worktree, uncommitted). W1BANK64 (64-word tail/non-tail
fixtures/consumer; isolated W1 tree). W5SUBWORD (subword-Addr
acceptance, NEW narrow-subword-addr paths; W5 tree). REFILL:
W2 producer-port (frontend-owned paths, W2 tree; scope note
above). W3 trailing-VOID CAF regression ([WORD,REF,VOID] tail/
non-tail/yield + actual-HS fixture + invalid-order refusals;
W3 tree; no Admission/Codegen edits). R5 tcsetattr acceptance
(NEW test files only; R5 tree; leg/dispatch mine).
DELIVERED/staged: W2ENTRY (Entry+consumer; blocked on wiring),
W3BANK64 (roots/bounce/consumer; refuse until seam), R5WRAPPER
(tcgetattr fixtures+check 13/16; Ok blocked on my landed row;
intake next), W5NARROWFAM (family+consumer; intake next),
R5CONSUMER (intaked 328c4446; prepared/refusing). QUEUED:
producer capture + 64/128 target execution; my intakes +
narrow-Addr gate decision. No push.
ROSTER 2026-10-15T19:09Z (SELF + 5 writers; sole integrator; no push):
HELLO MILESTONE (mine): native --io stdout7 = b'Hello JVM!' 10B
(SHA ea775664), stderr 0B, exit 0, jar 6fe11cea; union pre-execution
link (main+flushStdHandles, one plan/fill) + Tarjan per-root DFS fix;
bytes identical pre/post fix; empty-stdout reproducer preserved.
LIVE: SELF (Hello union/flush/Linker/Main + shared 330/narrow Spec/
regen/inventory + batch commit next). W1timer (sched timer-pump/wakeup
closure; W1 tree). W2fpedge (FP edge SKIP + minmax gaps; W2 tree).
W3abirej (ABI64 version-gate acceptance; W3 tree). W5consol (narrow
consumer consolidation, no duplicate; W5 tree). R5port (prompttag
adc626f2+b25b7426 + continuation 9c799006+ec0d8ce4 control port;
R5 tree; catchreg fixes preempt).
ROSTER-CORRECTION 2026-10-15T19:30Z (SELF + 2 writers; the 19:09 row
mixed the old six-writer snapshot with refills): SELF (same). R5port
(control port; R5 tree; ACTIVE). W3resultcap (Admission result-bank
repair proposal; W3 tree; ACTIVE; my Admission frozen until return).
DELIVERED since 19:09: W1timer (pending triage), W2fpedge (pending
triage), W3abirej (pending triage), W5consol (gate folded; WT duplicate
delete sandbox-blocked for author AND me, stays untracked in W5 WT
only, never intaken), R5catchreg (pending apply: json+mirror+family
re-intake+dispatch prereqs).
NARROW-ADDR DECISION ADOPTED 2026-10-15T20:07Z (integrator; closes the
Word8/16 gate/envelope/JMM hold; INV-RTS-004): one storage-only gate
per physical allocation covers ALL participating guest atomics (8/16/
32/64 CAS, word atomic read/write/fetch/exchange, typed pointer
stores/CAS/exchange). Documented added monitor acquire/release
ordering; volatile VarHandles, full-barrier CAS, and existing pointer
publication retained. Pointer RMWs acquire the pre-RMW table, do one
raw RMW, publish only on a win, decode the old witness against that
original table inside the gate; numeric writes never invent pointer
ownership. Existing source-owner synchronization kept; lock order
Pin/source-owner monitor -> storage gate, never reverse, never a
target-owner monitor. Public logical extents stay exact; proven
aligned physical envelopes + identical allocation gate pass through
trusted ByteArray borrowing with no Pin/ByteArray backreference;
matching bases, sufficient cover, overflow-safe padding/allocation,
existing caps incl padding checked. Replacement/unpin gets fresh
allocation state; old Addr keeps old state/lifetime. Narrow CAS
checks logical 1/2-byte lane, alignment, full-cover lifted-cell
intersection; preserves neighbors/padding; gated participants use
volatile cover read + one compareAndExchange; unexpected cover loss
is excluded interference, never a false narrow mismatch. API freeze:
package-private AtomicStorage(envelope, dedicated gate),
NativeSegment.atomicStorage(),
borrowPinnedBuffer(ByteBuffer exactView, AtomicStorage storage).
W5-owned runtime set: NEW AtomicStorage.java + NativeSegment,
ByteArray, Addr, NarrowAddrCasOps, SubwordAddrCasOps,
NativePointerStoreOps, AddrPointerAtomicOps; compiler
NarrowAddrCasFamily extends Word8/16 names only, retaining
(Addr,long,long):long. UNQUALIFIED (not UB): raw/external writers,
setup-time table replacement races, target-close races, native/Pin
lifecycle sharing outside this contract. Verification: existing
exact-span/subword/Haskell consumers + new NativeAtomicStorageGateCheck
(overlapping participants + publication). Shared Spec/admission/Loader/
inventory stay integrator-owned; SubwordAddr registration stays HELD
until the gate lands green.
DELIVERED-INTAKEN: STRUCT150+OffAddr180+narrow4 = 1462/1491
committed-base 1128 +334; W1 VOID fixes+sched; W2 parsefix/reg/
jstgctl-port; W3 emitters/lanes/re-pins; W5 exactspan/chain/narrowreg;
R5 fileio/timer/catchreg-pending-apply; producer Main.hs port;
golden rts-0.4 stamp migration (56 link.json-only, classes identical).
NEXT: R5catchreg apply+regen (1463) resolving SG16-6 hold (staged-D
CatchStm revert was mine, loan-path freeing); W5consol; Hello union
discriminator; batch commit. HELD: Subword Word8/16 (gate/envelope);
listThreads M1; compact/BCO decisions; captures (leased window).
SUITE: 42 = 5 pre-existing base-verified (forktwo/effect/poly/voidx2)
+ 37 environmental (sandbox-exec/nix); check_primops 1462 PASS.
ROSTER 2026-10-15T20:37Z observed clock (SELF + 5 writers = 6
at ceiling; sole integrator; Root 0W0H; no push; supersedes the
20:40Z row whose stamp was future-dated). SELF (Hello production
chase + shared Spec/regen/inventory + intakes; narrow builds only
while the SIMD heavy window runs). ACTIVE-OLD (retained host,
parent failed, children live): W5gate (AtomicStorage gate/envelope,
lease 0028-w5gate, sub 01a14131-196a); R5confix (3 continuation
fixes, lease 0028-r5confix, sub 01a14139-6215). ACTIVE-MINE
(isolated, base 92367ec5): W4M1census (ADOPTED M1 census/
PassResult-evidence/STW-epoch/collection-caller; LOANED
Scheduler+WeakTrace staging; lease 0028-w4m1-census, sub
01a14146-4216) + annotstack (pinned row 713 NEW-only
frame/helper/family/tests; lease 0028-annotstack, sub 01a14146-4e63)
+ simdqual (delivered SIMD compiled-Haskell qual + owned
VecFma/MinMax fixes; holds the ONE supervised heavy lease;
lease 0028-simdqual, sub 01a14148-4ff1; Hello heavy waits for its
release). COMPLETED (separate; pending intake): W1 TopHandlerOps
(53 cases, done 20:26:37Z, sha 1cbafeef/167ab160) + W2simdedge
(edge tables 53+33, sha 45f2ca6b/d629f34f) + W3resultcap (Admission
hunks, delivered-pending-triage) + Root MainStartupCheck 1f41cc81.
HELD: Subword Word8/16 (W5 gate); compact/BCO; other captures.
M1 ADOPTED; annotation trace glue waits for M1 return.
ROSTER 2026-10-15T20:45Z observed (SELF + 4 writers = 5; ONE slot
held; sole integrator; Root 0W0H; no push). ACTIVE-MINE (isolated,
base 92367ec5): W4M1census (sub 01a14146-4216) + simdqual (ONE
heavy lease; sub 01a14148-4ff1; Hello heavy waits for release) +
r5corr (correction continuation; CatchFrame/MaskFrame/Fiber/
AsyncUnwind + discriminator checks; Codegen proposal staged to me;
lease 0028-r5corr, sub 01a1414f-2833) + w5corr (mismatch-CAX +
emitters 2->4 + tail-positive; lease 0028-w5corr, sub 01a1414f-328f).
Old host: ZERO active (W1/W2 intaken; W5gate/R5confix
delivered-correction-required). COMPLETED pending intake:
annotstack (c2e00e71, 9 NEW files, 57+32 claimed, unresolved none).
HELD: R5 22-file port registration (waits r5corr return); Subword
Word8/16 (w5corr); compact/BCO; other captures. SELF: Hello
rts_setMainThread row + wrapper selection (narrow now; heavy run
after simdqual release). One slot held: no proven-ready disjoint
slice; next refills ride M1/simdqual/r5corr returns.
ROSTER 2026-10-15T20:51Z observed (SELF + 3 = 4; TWO slots free;
heavy FREE). ACTIVE-MINE: r5corr (sub 01a1414f-2833) + w5corr (sub
01a1414f-328f) + annotcorr (geometry fix, NEW-files-only, lease
0028-annotcorr, sub 01a14154-51a5). CLOSED/INTAKEN: w4m1 (72+30
green, registered red by design; production STW hook -> my Weak.java
wiring) + simdqual (divergence-free, 0 fixes, 7 records intaken,
window released 20:50:39Z; vector transport platform-blocked
standing AArch64 limit). annotstack base: delivered-correction-
required (intake after annotcorr). SELF: setMainThread row LANDED
(Admission+Codegen+Loader+11/11 check); next = production wrapper
selection + Hello run (heavy now mine). R5 port registration waits
r5corr. Two slots held for return-driven refills.
ROSTER 2026-10-15T20:59Z observed (SELF + 2 = 3; FOUR slots held;
heavy FREE). ACTIVE-MINE: r5corr (sub 01a1414f-2833) + annotcorr (sub
01a14154-51a5). INTAKEN this session: W1 TopHandler (55/55) + W3resultcap (10/10 +
4/4) + Root MainStartupCheck (42/42) + W2 tables (53+33) + M1 census
(72+30, registered red by design) + simdqual records (divergence-free,
window released) + w5corr gate (201+127+55/18+549+56). SELF LANDED:
setMainThread (unlifted,Weak#) Admission+Codegen+Loader row with
13/13 wrapper check; real 205 recompile admits runMainIO1 past FIRST
refusal. PRODUCTION BOUNDARY: Main.main4 link now refuses runMainIO1
on stg_sig_install(2,-5,NULL)->int32 (pinned: SIGINT/SA_RESETHAND
install; needs signal-subsystem ADR, not a quiet leg). Raw Hello
re-verified byte-identical (ea775664, exit 0, stderr 0). QUEUED MINE:
M1 STW pass-service hook (Weak.java; BLOCK-boundary design, not a
5-line call) + Subword/ThreadObserve/Annotate registrations +
Spec/Loader/inventory + R5 port intake (waits r5corr) + annotstack
intake (waits annotcorr). Old host ZERO active. No push.
ROSTER 2026-10-15T21:01Z observed (SELF + 3 = 4; TWO slots free;
heavy HELD by simdprod). ACTIVE-MINE: r5corr (sub 01a1414f-2833) +
simdprod (producer/corpus/JVM qual; LOANED frontend/app/Main.hs;
holds ONE heavy lease post-Hello-release; sub 01a1415e-4ac8) +
m1hook (BLOCK-boundary pass-service caller + performGC + 4-program
consumer; LOANED Weak/WeakResume/Scheduler/WeakTrace hooks; Fiber
read-only frozen; sub 01a1415e-53d9). Old host CLOSED by operator
(all 4 terminals complete; idle shells only; nothing deleted).
INTAKEN: annotstack via annotcorr (98+58 dispatcher-green; legs
owed). SELF: hello-prod1 window CLOSED/RELEASED (no live procs);
narrow-only while simdprod heavy runs. QUEUED MINE: registrations
(Subword/ThreadObserve/Annotate) + R5 port intake (waits r5corr) +
signal ADR. No push.
SIGNAL-INSTALL ROUTE (RO source assessment, NOT implementation
qualification; reviewer /root/signal_install_route completed, no
edits/tests/builds): ADR0005:8 already accepts ordinary C ABI via
public pinned JDK FFM, so a hand-authored fixed POSIX helper alone
needs NO JNI/Unsafe/generated-code exception ADR. Pinned contract:
TopHandler128-141 calls unsafe stg_sig_install(SIGINT,STG_SIG_RST=-5,
NULL), SA_RESETHAND|SA_SIGINFO, empty mask, no SA_RESTART; prior
logical SPI returned; second SIGINT = OS default;
--install-signal-handlers=no does NOT gate this unconditional call.
Required shape (not yet built): minimal ordinary-C nonblocking pipe
handler (errno preserved, async-safe write only) -> regular-thread
owner ingress -> compiled GHC.Conc.Signal.runHandlers shared-CAF
handler table -> Haskell fork -> existing throwTo; signal-store
binding required; no production bridge exists now. NioWait.signal is
Java allocation/monitor, unsuitable in-handler; use Scheduler owner
ingress + managed StablePtr-store patterns. Lifetime/overflow and
quiescence-before-fd-close essential. Deliberate JVM signal
ownership: JDK25 SIGINT etc unchainable; -Xrs launch/profile
implications must be recorded. Native memory/code kept alive; no raw
GHC objects escape. Acceptance when built: full-production Hello
stdout; catch UserInterrupt + continue; masked pending delivery;
second-SIGINT default termination; SPI/mask/cleanup/reopen
regressions; no host signals. Sources: pinned
/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source rts/posix/
Signals.c374-462, Conc/Signal.hs42-83, JDK25 signal-chaining/-Xrs
docs. Hello technical dependency stays explicit; SIMD work proceeds
independently.
ROSTER 2026-10-15T21:07Z observed (SELF + 5 = 6 AT CEILING; heavy
HELD by simdprod). ACTIVE-MINE: r5corr (sub 01a1414f-2833) +
simdprod (heavy; sub 01a1415e-4ac8) + m1hook (sub 01a1415e-53d9) +
simdint (quot/rem consumers+fixtures; as-needed VecIntegral/VecArith;
lease 0028-simdint, sub 01a14164-46c6) + simdstruct (per-lane/bounce
consumers+fixtures; as-needed STRUCT/OffAddr; VecCarrier shared with
me; lease 0028-simdstruct, sub 01a14164-5011). Seeded from overlay
freeze 0028-overlay-freeze (182 paths, 979d580b4f96); retained
W1/W3 bytes verified identical to parent. Narrow fixes now; heavy
capture/export queued behind simdprod, waiting marked honestly. No
push.
PRIMOP-PREP PROPOSALS (Root RO dependency prep COMPLETE; PROPOSALS,
not adopted architecture/qualification; completed agents, not
writers; no new framework): (1) managed heap-address lane for
anyToAddr#/addrToAny# WITHOUT BCO: HeapAddrOps.fromValue/toValue,
private per-carrier anchor, no global registry/StablePtr/address
fabrication; address not an HRP edge (caller keeps alive); Main owns
Addr safeguards, writer owns NEW ops/family/checks/fixtures after API
freeze. (2) ONE Info/Linker semantic-kind seam for compact+heap
inspection: preserve manifest field_reps (Info.fieldIsClosure);
native-pointer/static-noCAF classification must not use JVM ref
count. (3) Compact seven graph/region ops: intrinsic owner/member
maps, typed HRP edges, no static OWNERS registry; typed explicit-stack
copy sessions; native compactResize accounting; NO constant16/logical
divergence; 4 block import/address ops stay separate (never claim
all11). (4) Heap view independent of BCO: getApStackVal# non-AP_STACK
is (#0,original#); AP_STACK flag1 = TOP-FIRST word offset;
unpackClosure#/closureSize# whole-bytes semantics; never force input;
logical image/pointer-token decision still needed. (5) BCO = separate
execution work (callable carrier + interpreter state + bitmap
semantics; pinned PUSH_G0/ENTER fixtures first). Sources:
ka7-r02-bco/contract.md; pinned Heap.c141, PrimOps.cmm2147/2208/2483,
ClosureMacros407, CNF367-440, Bytecodes.h26, Interpreter2506. Old
compact correction still binding. ADOPTED here: none of the five
yet; each needs interface freeze + writer slot when genuinely ready.
SIGNAL CONTRACT/RISKS (recorded, implementation in flight):
ADR0005:8 covers ordinary-C/public-FFM helper (no exception ADR).
Required: async-safe nonblocking self-pipe, errno preserved, prior
SPI, SA_RESETHAND|SA_SIGINFO/empty-mask/no-restart, second-SIGINT OS
default; DFL-restore is NOT the real-handler quiescence proof (stage
or prove); owner-ingress/runHandlers/throwTo + store binding +
row/leg = integrator; Make/Nix driver = integrator; C + FFM checks =
signalhelper (extended scope). Risks: quiescence-before-close proof;
overflow discipline; JDK25 unchainable/-Xrs launch implications;
real delivery only to bounded owned children at integration. Full
production Hello still owed; BoundSAFE/event-manager explicitly
unqualified.
ROSTER 2026-10-15T21:30Z observed (SELF + 4 = 5; ONE slot free;
heavy HELD by casevec). ACTIVE-MINE: signalhelper (sub 01a14169-1cdb,
C extension queued) + r5ufmask (sub 01a1416b-79e1) + m1budget (sub
01a14172-48ec) + casevec (Admission-guard loan; heavy sweep;
sub 01a14176-1bc6). INT consequence: m1budget WeakCheck 227-green
fix intaken; intdivcap captures intaken, consumers staged on the
casevec gap; simdprod pack gap SUPERSEDED by Root probe (parent
already supports pack/unpack; no duplication; FMA leg batched).
SELF: registration batch SOUND (Subword+Annotate+listThreads# SPECS,
handler table, Loader, inventory 1467 PASS, discriminators green);
committing one curated batch next. Admission.java FROZEN until
casevec returns. No push.
BOUND-TASK SEAM ADOPTED (Root signal_install_route RO review
COMPLETE; corrections adopted verbatim, implementation dispatched):
TWO-WAY task eligibility (bound main only its task; unbound children
NEVER main's attached task incl. YIELD/BLOCK; helper searches
eligible ready work without dropping/reordering or false idle);
epoch/phase transfer + helper-finally RELEASED ACK (native return
before bind revokes generation; carrier==null is not ACK; no waiting
under RtsLock/segment/task monitor); same typed request/token/lease
in task slot only (explicit BOUND vs POOL ownership;
SafeIoOps.workerDied must not fail bound work); capture native
result/errno outside cap/RTS locks AFTER errno unwind; keep
waitToken through OWNER arbitration, exactly one completion; SAFE
strerror stays non-interruptible (no global predicate expansion);
SafeIo exact typed park classifier before RootSnapshot797-803
(lane/fiber/direction/token + active-or-return-pending;
continuation ALWAYS_LIVE; no blanket bound-root shortcut); Strerror
span-only NativeOpLease blocks close through native return;
helper-failures terminal handback in finally; shared 100000-step
budget incl. helper steps. Writer owns NEW BoundTask/helper/test
files; integrator owns Main/Scheduler/SafeIo/RootSnapshot/Codegen/
carrier. Proof bar: pthread_equal/TLS equality, unsafe->SAFE->
unsafe, forkIO+GC, errno, mask matrix, leases, repeat main/flush,
common-worker negative, TLS isolation across yield/MVar,
return-before-bind, bound-READY-while-helper-owns-cap0. Root42
synthetic checks are NOT this proof.
BOUND REQUEST SEAM ADOPTED (Root focused source review; recorded
decision, no packet): BoundTask gains `public interface NativeRequest
{ OwnerKind owner(); Fiber fiber(); WaitEdge token(); NativeOpLease
lease(); boolean settled(); boolean trySettle(); }`, `Slot(
NativeRequest)` storing ONLY the request (deletes separate
owner/token/lease/settled fields; accessors delegate). Implement the
view DIRECTLY on existing concrete request objects, NOT new
per-slot wrappers; identity fixed before publication.
Settlement/validation under RtsLock; arbitration order RtsLock ->
task monitor; copy native metadata before dropping locks; never hold
across downcall. trySettle = only the persistent false->true winner
decision (no release/writes/messages/clearing inside). Validate
before publication; do NOT require lease still active at OWNER
arbitration (executor releases before post). Main adapters:
SafeIoOps.Request adds final OwnerKind + delegates (keeps
authoritative settled); StrerrorTask needs final edge + SAME lease +
OwnerKind (MOVE Waiter.settled onto task; waiter aliases only);
create edge BEFORE task/enqueue; BOUND->task slot, POOL->queue, no
dual routing; exact lane/waiter/direction + fd/span/storage
correspondence validated pre-publication; ALL paths use the SAME
settled field; result recording + winning settlement share RtsLock.
Regression bar: mismatched payload/token/lease refused; lane-then-
Slot and reverse yield one winner; NEW Slot on settled SAME request
loses; two-slot race one winner; postACK/revocation still allows
unsettled. Foreign-Slot-only tests do NOT prove these.
ROSTER 2026-10-15T23:07Z fresh-session recovery (SELF + 4 = 5 writers
+ 1 measurement; heavy HELD by oomdiag; no push): ALL old children
terminal, four accidental duplicates locally cancelled, retained
WTs/results intact, operator staging preserved. INTAKEN this turn:
fmareg (Codegen RETURN-fallback hunk + FmaRegMaterializeCheck),
boundspan (NativeOpLease acquireSpan + SpanCheck), signalcaf (third
winner slot in both stores + SignalSharedCaf + Check), boundfix2
(ALL four BoundTask*.java + both checks + completion record),
boundproof prep (4 fixtures + matrix/plan; capture/proof QUEUED),
llvmtrial records (2 files; W256+/struct/JVM QUEUED). SELF owns:
Loader VecFmaOps$FmaOp enum (done pre-dispatch), SafeIoOps.Request
typed adapter, signal CAF row + EventManagerStore leg, r5catchreg
apply, runMainIO/Hello, assembled-batch checks/commit. ACTIVE:
strerrorfix (drained-pin + construction + sync-gap correction, SAME
lineage; StrerrorOps loaned, NOT intaken), catchgeom (compiled catch
1W2REF geometry + isFrame x3 + handoff migration; frozen API in
lease; Codegen half stays integrator), fpedge (FP-edge SKIP closure
+ minmax-exact consumer gaps). MEASUREMENT (no source writes):
oomdiag (601 O0 --trace-phases + bounded JFR/GC/time profile at
FIXED -Xmx1g; no fix/retry/raise). QUEUED behind returns: r5port
triage (overlaps catchgeom loan), StrerrorTask typed adapter (behind
strerrorfix), FMA Loader-next after enum verify. Loans frozen until
return: StrerrorOps, CatchFrame, ExceptionFamily, ContinuationCapture,
AsyncUnwind, StmCatchOps, StackDecodeItbl, FP-edge/minmax legs.
BATCH2 2026-10-15T23:33Z (all six children returned, zero live): intaken
catchgeom 10 paths (compiled 1W2REF + isFrame x3 + R5 migration) + F1
r1-clear in integrator trampoline (geom 36 + unwind 85 + capture 32 +
handoff 27 + mask 59 green; neighbors Async 110, Stm 224, Itbl 338,
Continuation 6426 + 7 green), oomdiag 5 records (O0 localized to
Codegen.freeInto LinkedHashSet copying; heavy released, no fix), fpedge
3 files (pins 128/128; 8064-case consumer staged — no missing emission:
Primops 3086 + generic emit verified), safeioarb 17/17 (binding guards
+ unrelated-kind negative, failing-first proven), strerrorreq adapter
(StrerrorReq 67 + Strerror 87 + Span 38). Committed d1d204f8 (batch 1).
KNOWN PRE-EXISTING: ThrowToDeliveryCheck S1-VT re-force replay stack
overflow (ref 74 > 64 slots) fails identically WITHOUT the catchgeom
intake (bisect verified; catchgeom exonerated) and on the catchgeom
author's unmodified baseline (status9/effect0). Reproducer + 64-slot
acceptance preserved; dedicated fix dispatch next (ApStack/void-frame
replay, no cap increase, no oracle edits).
REFILL 2026-10-15T23:40Z (5 children + SELF = 6 TOTAL, cap reached; no
push): s1vtfix live (ApStack/ApplyFrame/Thunk/ThunkUpdate/AsyncUnwind
loaned). NEW: (A) freeexpr (NEW FreeExpr.collect + FreeExprCheck ONLY
per /tmp/ROOT-MUSE-FREEEXPR-EXACT contract; SELF owns freeExpr
adapter; AFTER-profile at fixed 1g when ready, no before-rerun, no
raise); (B) fpexec HOLDS the one heavy lease (same FP lineage;
8064 consumer + 601 path; existing Primops 3086 map, no O0 full
runs); (C) intdivsel (VecIntDivSelect vs retained 6720 selectors,
then native differential; heavy queued behind B); (D) heapclosure
(NEW HeapClosureOps/Family + checks + scalar fixture; ordinary
DataCons 1+max(1,packed), NO trailer, nullary 2, W8/A/W8 4,
stg_NO_FINALIZER pinned 1; partial only). ADOPTED (D seam, all
corrections): Info 4-arg constructor + exact manifest tags +
hasSemantic/fieldSemanticRep/fieldIsClosure
(lifted/unlifted/boxed; addr/numeric false; legacy incl. empty
unavailable); Linker retains exact strings; WeakTrace comment only,
carriers incl. Addr edge stay traced. HEAD names 1128 vs working
1467/1491 +339 kept distinct from qualification; two repair commits
added 0 names. SELF: runMainIO/Hello continues (signal row landed;
boundSAFE adapters next).
ROSTER2 2026-10-15T23:55Z (2 live + SELF + 3 refills = 6 TOTAL; no
push). TERMINAL-INTAKEN: s1vtfix (ApStack marker fix 7e5c8ee6 +
check e192e166, reviewed clean; ThrowTo 83 + bound 24 green),
freeexpr (helper d21516ef + check; 61/4500; adapter installed),
intdivsel (select consumer green, zero repairs), + batch1/2.
AWAITING-AFTER (not counted active): freeexpr AFTER-profile at
fixed 1g (retained before-profile stands; no rerun; needs FP
heavy release + exact built jar). ACTUAL IMPL (live): fpexec
(holds heavy; 23:54 real failure = constpool 65926>65535 on 16MB
doc; slicing directive sent, oracle rows unchanged), heapclosure
(seam consumed). NATIVE-LEASE-WAIT: intdivsel differential (JVM
green; behind FP). REFILLS (new): s1vtprobe (SAME S1VT lineage;
narrow marker boundary probes RootSnapshot/clone/bitmap/second
async + StackClone probe4 fixture/source investigation; NEW
files only, assertions preserved), intdivdense (SAME INT
lineage;DenseSelect O0/O1 + Dense.tsv bindings verified
present, STAGED comment stale), strucths (structcomp lineage;
VecStructHaskell + bridge repair/qual vs retained jstg, native
capture queued behind FP). KNOWN PRE-EXISTING (bound, not
re-bisected): StackClone probe4 (continuation-capture scope,
disjoint from ApStack fix), AR-6 names drift, U-APSTACK
WeakTrace refusal (project backlog). SELF: SafeIo + BOUND park
classifier arms landed (SafeIo 136, Bound 327); Info seam +
pins green; Hello boundSAFE wiring continues.
ROSTER3 2026-10-16T00:06Z (3 live + SELF + 1 correction = 5 TOTAL,
one slot headroom; no push). TERMINAL: intdivdense (zero-repair
green, bindings verified). LIVE IMPL: fpexec (heavy; slicing),
s1vtprobe, strucths. CORRECTION (new):
heapclosurefix (SAME author; 3 review findings: remove Ops75-79
name exception — legacy intrinsic REFUSES, same-name explicit
ordinary nullary 2; fixture actual post-force closureSize#
Triple 4/HCNothing 2/HCPair 3, drop UnboxedTypes, uncooked
natives; preserve projections; compile queued behind FP heavy;
no qual claims until real run). AWAITING: freeexpr AFTER
(fixed 1g, needs FP release + exact jar), intdivsel differential
(behind FP). SELF: BOUND ownership guard + negatives (fixing
test typos); Hello classifier done.
ROSTER4 2026-10-16T00:36Z (4 live + SELF = 5 TOTAL, one headroom;
heavy HELD by measurement; no push). HEAD 0f81ceb0 (batch4, 49 files)
after d2363cd8 closure fix (PromptTag/Frame + AnnotateStackFamily;
operator frontend_reuse staging preserved). LIVE IMPL:
queue6-casqual 01a14215 (W5 lineage; CAS family/RTS/litmus battery
repro + ghc fixtures + staged heavy sweep; Addr/AtomicStorage/
Primops/Codegen integrator-owned, overlay baseline sent); fp-regress
01a14217 (NEW 30-slice partition check + durable runner + staged
exports; 601 O1 carried, no rerun; overlay baseline sent);
compact-acct 01a1421f (NEW CompactBlockAccounting helper/check +
fixture from pinned CNF/BlockAlloc/Block; no existing-file edits).
LIVE MEASUREMENT (not impl writer): freeexpr-AB 01a14221 (heavy;
matched control-vs-adapted fixed-1g A/B on take2-verified seed:
HEAD + pack Primops/names + 8 families, 0-refusal preflight;
take1 CONFOUNDED by 84 pack refusals, take2 preflight FAIL by
8 missing families, both evidence intaken, no claim). TERMINAL
INTAKEN: fpexec (35 files; 8064 accounting verified, exec per
lease run), strucths (lane check 121x2 + msg fix), s1vtprobe
(29+13), heapclosurefix (104+26; fixture uncompiled, native
coordinator-leased). TERMINAL NO-WRITE: int-fullcov (dense/edge
carried, 9 ghc fixtures green, native staged), struct-unpack
(Entry import fix intaken, 3698 carried). SELF (source-only):
bound main-task startup (startBoundRoot + installMainTask guards,
18 cases green; attach/MainAttach/Bound331/SafeIo136 clean;
affinity/flush/runMainIO still partial); 339-name inventory
gap closed (control0/newPromptTag/prompt rows added, check
PASS 1470, regen byte-identical) but COMMIT WAITS queue6
return (CAS family loans frozen). QUEUED (heavy order):
heapclosure compile, CAS/INT/STRUCT native captures, slice
jstg exports. Superseded terminal: 0028-w5narrow-haskell
(BLOCKED-oracle delivery), 0028-w5addrptr, 0028-fpexec,
0028-intdivsel/dense, 0028-strucths, 0028-s1vtprobe,
0028-freeexpr-after/take2, 0028-int-fullcov,
0028-struct-unpack.
ROSTER5 2026-10-16T00:48Z (3 live + SELF = 4 TOTAL, two headroom;
heavy HELD by measurement; no push). HEAD 19936059: batch5 b9ded463
(FP partition 6/6 + runner + doc, Compact helper/check/fixtures),
inventory 17847729 (1470 names + gate closure: Primops/families/
names/specs/generated/PIN/generator + AtomicStorage/NativeSegment/
NarrowOps/SubwordOps; Addr.java gate wrap + AddrPointerAtomicOps
rework + campaign tests + spec_gen/S2B golden deliberately follow-up),
closure 19936059 (LaneCheck + 2 catalogs; scratch-HEAD verified 4
modules + check PASS + CAS56). Operator frontend_reuse staging intact
(2 files). LIVE IMPL: fp-runnerfix 01a14226 (SAME FP author; empty/
descending selection refusal, 1g/600s cap clamp + pinned route,
FFM flag + stderr; probes only, no rerun); queue4-offaddr 01a1422d
(W3 lineage; byte/lane acceptance: registration confirm, fno-code,
model cross-check, REAL repairs only, native capture staged; no
duplicate emitters). LIVE MEASUREMENT: freeexpr-AB 01a14221 (heavy;
matched A/B). TERMINAL: queue6-casqual GREEN no-repair (loans
released, battery exact-match, fixtures typecheck); fp-regress
(intaken, correction dispatched); compact-acct (intaken, constants
verified). SELF (source-only): bound-startup 18 green, still
partial (affinity/flush/runMainIO owed). NEXT SELF: s2b_golden
233 live_only reclassify (keep check_compiles) + 56 link.json
ABI0.4->0.3 substitution proof before accepting replacements
(bindings adf4aeeb/8678b8e2/bbc29641); mkApUpd0# NOT dispatched
(no BCO carrier, per prep). QUEUED (heavy order): heapclosure
compile, CAS/INT/STRUCT/OffAddr native captures, slice jstg
exports. Superseded terminal add: 0028-queue6-casqual,
0028-fp-regress, 0028-compact-acct.
ROSTER6 2026-10-16T00:53Z (2 live + SELF = 3 TOTAL, three headroom;
heavy HELD by measurement; no push). HEAD ab06ef62 (runnerfix 2-file
commit; operator staging intact after one more caught sweep). LIVE:
freeexpr-AB 01a14221 (heavy; matched A/B), queue4-offaddr 01a1422d
(byte/lane acceptance). TERMINAL INTAKEN: fp-runnerfix (26/26, exit-2
refusals + cap clamps verified). HELLO EMPIRICAL: H1 Main.main1 runs
end-to-end on this tree (frontend rc0, compile rc0, link rc0, run rc0,
stdout exact Hello JVM!; FFM warnings only, as in suite) WITH bound
main-task startup live -- jstg2 validation skipped locally (nix
unreachable from sandbox; suite still qualifies under nix). H3 REAL
GAP: main2 refused (runMainIO1 from ghc-internal not in program);
full-closure/multi-unit linking is the concrete dependency (Goal
0025 territory), not a Main/Scheduler defect. AFFINITY DECIDED-
DEFERRED: strict takeNext eligibility deadlocks the 1-cap bootstrap
(unbound flush/children starve on the sole bound carrier); one-way
protection is dead code with one driver; needs helper carriers/cap
migration first -- documented, not dropped. SELF (source-only):
bound-startup 18 green; commit needs hunk separation (mine: Scheduler
mainTask+install+javadoc, Main startBoundRoot+callsite; rest
pre-session). NEXT SELF: s2b 233 reclassify + 56-hash proof ON HOLD
per Root probe (0/56 proven, capture manifests later); Hello H3
blocked as above. QUEUED (heavy order): heapclosure compile,
CAS/INT/STRUCT/OffAddr captures, slice exports. Superseded terminal
add: 0028-fp-runnerfix.
ROSTER7 2026-10-16T01:01Z (4 live + SELF = 5 TOTAL, one headroom;
heavy HELD by heapclosure-compile; no push). HEAD 88f00dcf (batch-6
repaired: 9 files, corrected AB text -- FreeExpr did NOT eliminate
OOM, no speedup, freeInto involvement NOT disproven, BEFORE JFR
stands; operator staging intact). CORRECTIONS TO ROSTER6: (1) H3
diagnosis was wrong -- single-doc omission, not a gap; full 205
retained inputs exist and link rc0. (2) Affinity deferred was wrong
-- helper handoff is owed implementation (BoundTaskHelper/Park/
Eligibility reuse), not deferred. PRODUCTION 205 STATUS: compile
rc0 (197 per-binding refusals incl 2 expected primcalls, ZERO
Stack.Decode refusals -- lowering committed); link rc0; RAW
Main.main run rc0 native-profile exact 10B (pure correctly refuses
libc). TRUE production entry Main.main4 (runMainIO1 bridge) link/
run PENDING heapclosure heavy release (serialization; my 205
compile overlapped its window -- noted, not repeated). LIVE:
s2b-harness 01a14234 (test-only, independent); heapclosure-compile
01a14237 (heavy; native+JVM capture, no qual claim); campaign-qual
01a1423a (27 checks + bridges verdict sweep, test-only repairs);
decode-qual 01a1423a (NEW decode fixtures + exec check). TERMINAL
INTAKEN: freeexpr-AB (control TIMEOUT@600 vs adapted OOM@257,
0 refusals, arms verified; evidence 52), queue4-offaddr (byte
model 240/240, corpus committed). SELF: bound-startup source-only
(hunk separation owed); S2B 56-hash ON HOLD per probe. QUEUED
(heavy order): main4 link/run (mine, after release), slice
exports, offaddr sweep, CAS/INT/STRUCT captures. Superseded
terminal add: 0028-freeexpr-AB, 0028-queue4-offaddr.
AFFINITY-DESIGN 2026-10-16T01:05Z (frozen skeleton, implement next):
trigger in Main.waitForeignRoot (bound fiber BLOCKED on live BOUND
lane + task IDLE -> offer + spawn one daemon platform helper; never
in Fiber.park -- nested parks must not throw); helper runs Session
acquire/bind, steps HELPER-site takeNext (new site param; owner keeps
legacy path when IDLE) charging shared Budget (Main adopts Budget for
SR1, behavior-neutral swap first), stops on slot settle/budget/terminal,
finally-ACK; owner continues drain, applies wake on completion, joins
helper (timeout), consumes terminalCause + RELEASED. Open: helper stop
vs multiple outstanding parks (generation scope rule); owner/helper
capability-ownership split (no bind fight); flush routing (owner-direct
when IDLE vs bound second root); bound-fiber skip-ahead on IDLE owner
(order-pin risk in MainAttach). ADR owed at implementation (JMM).
ROSTER8 2026-10-16T01:25Z (3 live + SELF = 4 TOTAL, two headroom;
heavy FREE). LIVE: 0028-compactregion 01a1424e-1bc8 (NEW
CompactRegion/Ops/Family/checks/compact-region fixture; empty-region
slice only, 8 other compact ops refused); 0028-campaignfix
01a1424e-30e8 (SOLE Main.java loan, seed e9ad9029; waitForeignRoot:493
cancelled/settled-edge scan fix; W1SchedAccept --pump failing-first;
SELF Main.java FROZEN until return); 0028-primfloat-native
01a1424e-46f2 (retained 3 owned paths; prep + INT64_MIN pinned-source
analysis; native capture QUEUED, no execution until heavy grant).
TERMINAL INTAKEN/PENDING: queue5-controlcov (10 NEW files, 0 existing;
intake next), campaign-qual (19 pass + --pump regression -> fix task),
primfloat-encode (source-only -> native task). SELF: SigInstall row
(Admission/Codegen/NativeBootstrap ONLY during Main.java loan) then
production Main.main4 link/run under heavy; Main.java untouched until
campaignfix returns. QUEUED (heavy order): main4 (mine, next),
primfloat native, slice exports, CAS/INT/STRUCT captures. Stale text
corrected: full205 closure EXISTS (Main+204 docs, jar 5340617B, raw
10B run); Stack.Decode lowering FIXED (Codegen:216/1028/3835/3842);
affinity helper-handoff OWED (design frozen above), not deferred.
Superseded terminal add: 0028-queue5-controlcov, 0028-campaign-qual,
0028-primfloat-encode, 0028-heapclosure-compile, 0028-s2b-harness,
0028-decode-qual.
ROSTER9 2026-10-16T02:10Z (SELF ALONE live, 5 headroom; heavy MINE).
TERMINAL INTAKEN THIS WINDOW (all new agents via file-copy lineage):
0028-canceldrive-probe (Main-only fix: awaitForeignRoot release-guard
drain+re-step SR1-charged + hasPostedWake inbox-gated exclusion; --pump
7/7, --canceldrive 2/2; Main.java loan RETURNED, freeze lifted);
0028-compact-policyfix (u64 add/round/clamp normalize before helper,
zero-block sub-case refused [-4199,-104]/[-4119,-24]; Check 84,
FamilyCheck 45; native edge capture queued); 0028-heapclosure-
haskellcheck (2 NEW files; STAGED loud refusal, needs Entry JSTG
export window); 0028-primfloat-capture (86 lanes, sha c0b4e72a, MIN
rows ALL POSITIVE, wrap CONFIRMED) + 0028-primfloat-correction
(cAbs convert/scale/sign fix + cited comments; Check 80088);
0028-signalinstall (facade 21/21) + 0028-signalinstall-native
(selftest 26/26, native run queued). SELF: SigInstall row COMPLETE
(Admission exact + Codegen facade route (JJL)J AR-7-clean + Loader
facade-only + NativeBootstrap explicit signal pair + FFI 312/312 +
Bootstrap 23/23); HeapClosure registration wired (EmitCheck
registered 28). COUNTS: committed 1470/1491 inventory SEPARATE from
uncommitted: closureSize# registered (Primops+Codegen+Loader),
compact 3 ops UNREGISTERED (family/checks only,8 refused),
PrimFloat/Compact/Signal foreign helpers source-only. QUALIFIED
SUBSETS: signal pure-shape refusal (not native delivery),
PrimFloat oracle bytes (not JVM acceptance: 4 adapter rows OWED),
compact arithmetic (not native/graph). NEXT (heavy mine): build
libposixsignal per RO Clang recipe + PosixSignalNativeCheck, then
production Main.main4 native-profile link/run. Main startup
signal-selection call + affinity helper-handoff still owed post-loan.
Superseded terminal add: all 0028-canceldrive-probe, -compact-
policyfix, -heapclosure-haskellcheck, -primfloat-capture,
-primfloat-correction, -signalinstall, -signalinstall-native,
-compactregion, -campaignfix, -primfloat-native.
ROSTER10 2026-10-16T02:09Z (6 TOTAL live: SELF + 5 children; heavy MINE).
IMPLEMENTATION writers (5 incl SELF): SELF (shared Admission/Codegen/
Loader/Main/Scheduler/Abi/Fiber + FFI rows + exit control + 205);
0028-stackoverflow-report 01a1426b (StackOverflowReportOps+Check+
stackreport/ fixtures; mapping corrected to target-allocated +
scheduler prog prefix; next: delivery); 0028-errorbelch 01a14273
(ErrorBelchOps.errorBelch2(Fiber,2Addr)+Check+errorbelch/; %s-only +
NativeOpLease + prefix; next: delivery); 0028-heap-report 01a14274
(HeapOverflowReportOps.reportOverflow(Fiber)+Check+heapreport/;
Out-of-memory-double-LF + prefix + two-Xmx probe; next: delivery);
0028-bco-dialect 01a14276 (Bco/Ops/Family/checks/bco0; PUSH_G0/ENTER
two-op dialect, AP0 via blockWithFormal; native+JVM legs queued;
next: delivery, then MY WeakTrace/registration wiring). PREP (1, NOT
implementation): 0028-simd-sweepprep 01a14271 (turnkey OffAddr sweep
package, zero execution). QUEUED behind first return: exit-helper
(RuntimeExitOps on adopted control), compact-graph (B seam), heap-info
(C seam). SELF DONE since ROSTER9: reportStackOverflow (FFI 325/325)
+ errorBelch2 + reportHeapOverflow rows (Admission/Codegen/Loader/
fixtures/checks; FFI run in flight); Fiber.allocatedStackSlots
mapping; Scheduler.programName + Main wiring; libposixsignal built
(46bbb7c6) + PosixSignalNativeCheck 67/67; Main signal-selection
call; fresh205 compile rc0 (195 refusals, 0 signal/decode/runMainIO)
+ link DIAGNOSED (topHandler3/reportStackOverflow; 5-refusal set in
ROOT-HELLO205 doc, jar ac011ba0). COUNTS: committed 1470/1491
SEPARATE from working: closureSize# registered; compact3 UNREG;
belch/heap/overflow rows uncommitted; report-Ops/BCO pending.
NEXT: exit control adoption (Abi.EXIT_REQUEST + RuntimeExitControl +
Scheduler hook + Dispatcher/runOne + C-finalizer drain + Main
mapping/Re-entry) -> exit-helper dispatch -> 205 recompile+link.
Commits anchor on explicit local agent/grok branches when coherent,
no push. Failing repros preserved: link.log (topHandler3), 195-
refusal compile.log, native.txt c0b4e72a, capture logs.
ROSTER11 2026-10-16T02:24Z (5 TOTAL live: SELF + 4 children; heavy
LOANED to sweep-exec; 1 free slot). IMPLEMENTATION writers (4 incl
SELF): SELF (shared seams + exit control ADOPTED + report intake +
205 next); 0028-errorbelch 01a14273 (ErrorBelchOps+Check+errorbelch/,
live); 0028-bco-dialect 01a14276 (Bco/Ops/Family/checks/bco0, live);
0028-exit-helper 01a14282 (NEW RuntimeExitOps+Check+exit/ fixtures on
frozen Scheduler.exitRequest volatile + Request(value,fast,Kind) +
Abi.EXIT_REQUEST seam; CInt pre-narrow validation, overtake publish,
SIGNAL stays real kind; dispatched this window, live). QUAL
EXECUTOR (1, NOT implementation): 0028-sweep-exec 01a1427e (bounded
OffAddr native/JVM acceptance slice from delivered sweep package;
holds the single heavy lease; no second 205 until release).
TERMINAL-INTAKEN since ROSTER10: 0028-stackoverflow-report 01a1426b
(StackOverflowReportOps target-via-ThreadId.fiber +
allocatedStackBytes, fd2 line, +RTS omitted as documented gap;
StackOverflowReportCheck 34/34) and 0028-heap-report 01a14274
(HeapOverflowReportOps Out-of-memory-double-LF + scheduler prefix,
two-Xmx probe; HeapOverflowReportCheck 23/23) — owned NEW paths
only, verified contracts before copy. SELF DONE: exit control full
adoption (RuntimeExitControl Kind EXIT/SIGNAL + Scheduler
exitRequest volatile + Dispatcher/runOne EXIT_REQUEST pass-through
+ Main TERMINATED_EXIT fast/safe branch + drainCFinalizersOnce
takeover/overtake-aware + IoOutcome/0xff fallback + re-entry
overtake) with exit FFI rows (shutdownExit/Unsafe/Argc/SignalOk:
26 rows; FFI 377/377 rc0). QUEUED: compact-graph (B), heap-info
(C) — need MY seam adoption before consumer dispatch; 205
recompile+link+Main.main4 waits sweep-exec heavy release.
COUNTS: committed 1470/1491 SEPARATE from working exit/report
rows + Ops. ROSTER10 timing note: header reads 02:09Z in this
file, no 02:15Z future stamp present — no correction applied.
ROSTER12 2026-10-16T02:50Z (3 TOTAL live: SELF + 2 children; heavy
LOANED to simd-llvm; 3 free slots). MILESTONE: production Main.main4
RUNS native-profile rc0, exactly 10B "Hello JVM!" stdout, empty
stderr (jar 40ed60d2; compile rc0 188 refusals, down from 195; link
rc0 empty stderr; retained 205 docs). IMPLEMENTATION writers (2 incl
SELF): SELF (shared seams + exit/overtake fixes + intakes + 205);
0028-signal-terminal 01a14289 (NEW SignalTerminal.java +
Check + signalterm/ fixtures; exitBySignal reset/unblock/kill
order, Loader-UNLISTED, owned-child acceptance; dispatched, live).
QUAL EXECUTOR (1): 0028-simd-llvm-repair 01a1428b (LLVM-backend
OffAddr repair/probe on loaned sweep scripts; NCG W128 panic
preserved as backend blocker, no NCG repeat; holds heavy).
TERMINAL-INTAKEN since ROSTER11: 0028-errorbelch 01a14273
(ErrorBelchOps %s-only + leases + prefix; 70/70), 0028-bco-dialect
01a14276 (PUSH_G0/ENTER two-op; BcoCheck 385 + emit 43),
0028-exit-helper 01a14282 (RuntimeExitOps CInt/overtake/SIGNAL-kind;
51/51). SELF DONE: awaitForeignRoot overtake identity gate +
--exitovertake 2/2 (boundary + drain-abandon; pump 7 + canceldrive 2
regressions green); SIGNAL 255 reclassified loud UNSUPPORTED
stopgap (code + RuntimeExitControl docs; terminal route = active
signal-terminal writer); sweep ROOT 5-climb setup deltas intaken;
FFI 377/377. BATCH-8 commit: 77 explicit paths (exit control +
report/exit/signal rows + helpers + BCO + probes + sweep scripts +
roster); operator frontend_reuse staging preserved via --only;
S2B 56-hash replacements still HELD. QUEUED: compact-graph (B) +
heap-info (C) consumers after MY seam adoption (next source
refills); sweep NCG-BLOCKER/LLVM-PROBE owned by simd-llvm. COUNTS:
committed 1470/1491 SEPARATE from working batch-8 additions.
ROSTER13 2026-10-16T03:20Z (3 TOTAL live: SELF + 2 consumers; heavy
FREE). SEAMS ADOPTED (mine, verified): (B) Con.guestStatic +
compactOwner, CompactRegion.ResizeListener + notifyResized (outside
monitor; Ops.resize notifies), HeapClosureOps.constructorSizeWords
+ fieldOffsets (exact refusal texts preserved; HeapClosureSizeCheck
104 green), linkHolder/publish/derefLinkHolder adoption (no code
change); (C) Info.HeapInfo record + attach/getter +
constrNativeType (pinned Layout.hs:452-459 + ClosureTypes.h:27-34),
StackDecodeItbl.imageForConstructor (ptrs/nptrs/type/zero-tag,
canonical + reverse registry, no new roots), Linker attach +
guestStatic marking + binder-derived IPE publish (structured
unit/module/name; tyDesc/srcFile/srcSpan explicitly empty).
CORRECTION applied pre-dispatch: nonptr counts are PACKED WORDS
(size rule; 4xInt8 => 1 word, nullary => CONSTR_0_1); offsets
payload-relative (+8 header for raw bytes). SeamProbe 28/28
(scratch, uncommitted); 205 link rc0 empty stderr with attach+IPE
over all constructors; production run still rc0 10B.
CONSUMERS (dispatched, live): 0028-compact-graph 01a1429a (NEW
GraphStorage/CopySession/CopyResume/GraphOps/Check +
compact-graph/) and 0028-unpack-closure 01a1429b (NEW
UnpackClosureOps/Check + unpackclosure/; frozen header decision:
stable per-image ordinal, LE u64, target-defined; key stays the
Addr pair). SEED FINDING: both seeded at 2e7c581d WITHOUT the
uncommitted seams; compact-graph returned 133/133 against adapted
copies — batch-9 commits the seams first, then a correction turn
rebases the author onto the committed seam (no shim acceptance).
SIGNAL TERMINAL (intaken): SignalTerminal 482 lines +
SignalTerminalCheck 35/35 queued=0 (owned-child waitpid legs;
fixed child argv: -Xrs + -Dghcjvm.posi.lib propagation) +
signalterm/ fixture; reflective sibling seam simplified to direct
calls (sibling committed). Main outer-boundary wiring: SIGNAL
cleanup + unbind in runIo, sentinel + process-owned cell, outer
deliverSignalTerminal via exitBySignal; in-process mapping throws
on SIGNAL (fail-closed); --exitovertake 3/3 (routing probe:
null/wrong-kind/pure-refused legs, kill-free). RuntimeExitControl
docs updated (stopgap retired).
LLVM SIMD (terminal, intaken): NCG panic preserved
(NCG-BLOCKER.md); LLVM probe RED on a NEW superseding blocker —
GHC 9.14 STG->Cmm refuses W256+ on AArch64 backend-independently
(LLVM-PROBE.md; 0 rows both legs); repaired scripts (LLVM route +
enforced caps) intaken. W128 LLVM PASS stands as width boundary.
INVENTORY REFRESH: heapclosure.json claims ClosureSizeOp; names +
specs + regen => 1471 PASS (delta +1 EXPLICIT). PENDING DELTA
(not claimed): BCO2 (newBCO#/mkApUpd0# source committed, ZERO
Spec rows) + compact3 (source uncommitted, ZERO Spec rows).
BATCH-9: seams + signal terminal + boundary wiring + probes +
sweep evidence + inventory + roster (explicit paths, --only,
staging preserved, S2B held, no push). QUEUED: consumer seam-
rebase corrections; BCO2/compact3 Spec registration batch;
whereFrom# (C2) after IPE-consumer design.
ROSTER13b (batch-9 scope): 31 explicit paths; SignalTerminalCheck
+ signalterm/ EXCLUDED (loaned to 0028-signal-correction 01a142a5
for the 4 review findings: parent-kill move, fixture ALIVE
semantics, signal domain, settle race; product SignalTerminal.java
included to build Main; NO signal acceptance claimed until 9b).
ROSTER14 2026-10-16T04:50Z (1 TOTAL live: SELF alone, all 69
children terminal; heavy FREE). BATCH-11 COMMITTED 5294cf65 (12
modified + 17 new paths, --only, operator staging preserved, no
push): FIXTURE/OPT/MAIN_IS variants, --extra-module closure
extension (byte-identical, 203/203 hashes), exact main/:Main.main
entry + CAF refusal + LF tolerance, getProgArgv FFI rows,
SignalTerminal production selection (BASE-GAP-001 CLOSED),
signal-install 3-lane caller fix, E2E suite (O0 decoupled
expected failure), packaged-hello docs, bounded_jar_run.py,
license README self-row removed. E2E3 34 PASS + 1 O0-xfail
(335.582s): O1 10B, 9 argv vectors, exit7, Other.start 12B,
SIGTERM -15, native-pinned uncaught, twice/clean, negatives.
DELIVERABLE .build/dist/Hello.jar 13889235B SHA78bb3215
(README-only delta vs tested 8a5c6f84, re-smoked rc0/10B/empty).
UNIT: JarAsm 147, SignalBoundary 41/41 closed (tripwire -1 by
design), Bootstrap 23/23, SignalInstallNative 33/33, FFI ok;
carried NativeAssets 86, Reexec 74, ProgramArgv 54. NEXT:
primop registration batch (WhereFrom/Unpack/Compact/PrimFloat
sources intaken, Spec/Loader owed); O0 CAF semantic distinct.
ROSTER15 2026-10-16T04:55Z (3 writers + 1 RO: SELF task-1b Spec/
Codegen/Loader/inventory for 7 retained names + PrimFloat adapters;
0028-compact-remaining/70 01a14313-809f (8 remaining compact ops,
NEW CompactBlockOps + checks + compact-block/, owned loan
CompactRegionFamily additive entries); 0028-alloc-counters/71
01a14313-91d9 (2 setter primops, NEW Account-less Ops/Family +
checks + allocation-counter/ on frozen Fiber.allocCounter
1a0a788d); 0028-apstack-ro/72 01a14313-a1db (READ-ONLY contract
review, uncapped). HELD with concrete deps: O0 CAF writer (Root
RO prep running), anyToAddr writer (Root RO prep running),
ApStack writer (awaits /72 contract). Seeds: 0902bd96 sources,
1a0a788d Fiber seam. Inventory: primops/generated/table.jsonl +
primops/implemented-names.txt; 20 missing named. Stable Hello
78bb3215 preserved baseline. Heavy FREE. No push.
ROSTER16 2026-10-16T05:02Z (+1 writer: 0028-caf-entry/73 01a14314-55c6,
O0 CAF-root entry on frozen prep contract; owned loan Linker.java
additive CAF branch + NEW adapter + checks; Main/runIo/startup/
flush/shutdown untouched; O0 xfail removal is integrator's at
intake). Now 4 writers + 1 RO. Still HELD: anyToAddr writer
(adversarial RO review RUNNING on anchor contract, Goal24:4695
UNADOPTED), ApStack writer (awaits /72). Linker.java frozen for
integrator until /73 returns (task-1b needs Primops/Codegen/
Loader/inventory only). No push.
HEAPADDR-PROFILE (target-defined, adopted 2026-10-16T05:10Z from
adversarial RO contract; bounded JVM identity roundtrip ONLY, never
unrestricted native-heap-address compatibility): new Addr.Profile.
MANAGED, owner = private strong physical anchor (NON-semantic, no
StablePtr/registry), token = byte offset (0 at creation).
anyToAddr#: lifted input only (ctors/functions/PAP valid, no force/
no chase; Addr/vector/numeric refused), repeated casts of the same
object identity-equal. addrToAny#: zero-offset inverse only; rejects
null/PURE/STATIC/NATIVE/nonzero-offset/untrusted. eq = owner
identity + token; minus = same-owner token diff else REFUSE;
wordBits/numeric ops (rem/lt/le/gt/ge) REFUSE managed (no fake
native bits); plus keeps the anchor (never PURE-with-null fallback).
Stores/CAS refuse managed BEFORE mutation/native contact. ConN keeps
tracing the Addr lifetime edge; WeakTrace stops before the anchor
(anchor invisible to semantic tracing). Caller retains the original
semantic root; no weak resurrection via the anchor. Trusted native
producers, numeric observations, closure bytes, interior addresses
stay explicitly UNSUPPORTED. Integrator owns Addr/tracer/admission/
shared wiring; writer owns NEW HeapAddrOps/Family/tests.
APSTACK-VAL (adopted 2026-10-16T05:15Z from /72 review + Root read):
pinned miss (0,input-echo), offset ignored, no force. First slice is
NOT refusal-only: real (1,value) arm over a bounded flat guest
payload mapping defined against StackDecodeItbl/producers; broader
debugger/index-space semantics stay explicitly owed, JS refusal is
not a waiver. ROSTER17: +0028-apstack-val/74 01a1431a-5777 (same
lineage as /72; NEW Ops/Family/checks/fixtures only, no shared
edits). Now 5 writers (SELF task-1b + compact/70 + counters/71 +
caf/73 + apstack/74); /72 terminal. Heapaddr writer next (6th)
after integrator's Addr/tracer guards land. No push.
ROSTER18 2026-10-16T05:25Z (6/6 FULL: SELF task-1b + compact/70 +
counters/71 + caf/73 + apstack/74 + heapaddr/75 01a1431c-8727).
Guards committed ace9c938 (MANAGED profile, opaque Anchor,
identity eq, anchor-scoped minus, wordBits/store refusals, tracer
stop; AddrManagedGuardCheck 25/25). /75 brief: NEW HeapAddrOps
(fromValue/toValue exact descriptors) + Family + checks +
heap-addr/ fixtures on the frozen seams; Spec/Admission/Loader
integrator-owned. No further writer slots until a return. Heavy
FREE. No push.
ROSTER19 2026-10-16T05:16Z (4 writers: SELF + compact/70 + apstack/74
+ heapaddr/75; alloc/71 + caf/73 TERMINAL-INTAKEN in 6f04925d).
Intake: counters RTS65+fam46 green, registered red-first, fixtures
9.14 typecheck; CAF Linker additive + CafEntryOps + 45/45; guard
strict-REFUSED fix; --extra-opt + HELLO_BASE_OPT=O1 (O0-extras
mismatch diagnosed, log preserved); O0 xfail removed, O0 leg green
(jar 03e7551e rc0/10B/empty). Two writer slots free; next dispatches
await intake-driven needs (no forced fill). Task-1b wiring continues
(Spec/Codegen/Loader/inventory + PrimFloat/alloc foreign rows). No push.
ROSTER20 2026-10-16T05:36Z (5/6: SELF task-1b wiring + /70 compact-repair followup 01a14313-809f + /78 apstack-correction running 01a1432d-40df + /79 region-lifetime 01a14334-3468 + /80 reg-capsules 01a14335-8e88; /71/73/74/75/76/77 TERMINAL-INTAKEN). Intaken+verified this window: /75 heapaddr (Ops/Family/checks SAME vs WT75 except integrator !poly correction per bare-var ruling; heapaddr-registered 51, HeapAddrCheck 295, fixtures 9.14 clean) + /76 real counter fixtures (AllocationCounterCheck 71) + /77 caf-variants SAME + /70 block source (CompactBlockOps + MANAGED switch arm at intake, CompactRegionFamily SAME; block 75 + BlockCheck 217 green). Registered legs: bco 49, counters 50, apstackval 41, heapaddr 51, WhereFrom 45, Unpack 528, CafEntry 45, ApStackVal 374, all RC0 pipefail. Compact REGION check red (old 3-emitter check vs new 11-emitter Family; owned by /70 repair) + ROOT HIGH1/HIGH2/MED3/MED4 (H1/M3/M4 + check gap -> /70; H2 WeakTrace loan -> /79, integrator WeakTrace frozen). /80 wires 8 manifests + FAMILIES append. primops-check gate running. Commit held until /70 repair re-intake (compact wiring+source stay uncommitted-together). Heavy FREE. doc: qual host macOS26.2 arm64. No push.
ROSTER21 2026-10-16T05:41Z (5/6: SELF + /78 apstack-correction + /79 region-lifetime + /80 reg-capsules + /81 compact-repair-continuation 01a14337-0adb with /70 lineage; /70-followup successor BLOCKED by tool outage, nothing changed, does not count). Docs: qual host corrected to macOS26.5.2 arm64 (direct /usr/bin/sw_vers -productVersion in this env, was mistyped 26.2); O0 lines 30/182 made consistent with proven O0-program/O1-base scope (jar 03e7551e), e2e3 xfail retained historical. primops-check gate still running. Commit still held for /81 repair re-intake. Heavy FREE. No push.
ROSTER22 2026-10-16T05:52Z (3/6: SELF + /80 reg-capsules + /81 compact-repair; /78 /79 /82 TERMINAL-INTAKEN). /78 apstack correction: Ops observes isEntered (entered->miss), RTS 503 (was 374), registered 50 (was 41), RC0. /79 HIGH2: WeakTrace +79/-0 pure-additive (verified 0 deletions), lifetime 28/28 RC0; freeze held, HEAD==89a4752e so straight copy safe. /82 seed fix: 2 files +20/-8, 4/4 OK intaken. check_primops PASS (1491 exact, regen byte-identical). unittest leg: BCO lane fixed (spec_gen _CARRIER_HEADS += BCO -> UNLIFTED, mirrors Spec); rts_roots=jsonschema env (ROOT PYTHONPATH fix noted); JAVA_HOME set. Final clean assembled primops-check after builds settle (unit2 confounded by concurrent rebuilds). Commit held for /81. Heavy FREE. No push.
ROSTER23 2026-10-16T05:54Z (3/6: SELF + /81 compact-repair + /83 sched-prep 01a14344-075a; /80 TERMINAL-INTAKEN). /80 follow-through (mine): 8 manifests VALID; runner unsandboxed-diagnostic only (nested sandbox denied in this env): fixed alloc marker 65->71, wired apstackval RTS503+reg50 + heapaddr RTS295+reg51, WhereFrom stale unregistered->registered exact-match (emit 32/32, marker 31->32). wherefrom partial-PASS (HELD Haskell only); compactregion family FAIL owned by /81. FAMILIES extended with 6 pre-existing tags (addrpointeratomic/annotatestack/narrowbacas/subwordaddrcas/threadobserve/vecfmaminmax); discover 60/60 zero asides, schema assertions preserved. /83: W1SchedAccept Check+Bridge + scheduling-accept fixtures (frozen mine); 4 non-fd probes first, fd blockers in-owned-files-or-report. Commit held for /81. Heavy FREE. No push.
ROSTER24 2026-10-16T06:02Z (3/6: SELF + /83 sched-prep + /84 alloc-charge 01a1434c-f15f with /71->/76 lineage; /81 TERMINAL-INTAKEN: H1/M3/M4 + region-check gap closed, BlockCheck 257/BlockFam 75/RegionFam 45 RC0, full family sweep green). /84 owns NEW AllocationCharge Ops/Check + allocation-counter fixtures (frozen seam: Fiber.allocCounter + Ops API; Codegen callsite stays mine). Second refill held: compact export-usability/BCO-general needs a frozen contract first (dependency named, no forced fill). Docs: pipeline step3 CAF contradiction fixed (forced-under-update supported scope). PrimFloat 4-helper + counter-getter wiring prepped read-only (pinned signatures captured); edits after final gate lands. Final primops gate running (bounded precedents; O0 legs + wiring next, one heavy). No push.
ROSTER25 2026-10-16T06:12Z (4/6: SELF + /84 alloc-charge + /85 caf-fixture + /87 compact-MED12 01a14356-0dd4; /83 TERMINAL-INTAKEN, /81-followup + /86 terminal-outage). ROUTING: followup-resume path broken (successors admitted with only web_search/write_todos, 2 cases); fresh-spawn path healthy (/84//85//87 active; /86 worktree-create 30s timeout transient, immediate retry /87 admitted+active). DECISION: /87 live owns MED1/MED2 (CopySession loan extended, my copy clean+frozen) -> ROOT compact loan DECLINED for now (would duplicate); releases to ROOT only if /87 fails. /83: W1 Check+Bridge + Main.hs intaken (freeze held, exact scope), Main.hs 9.14 clean; narrow-build verify after spec7. Scheduling.jar recipe recorded (208-list + newMain, stdin-EOF 60B + RDY-stderr, no launcher change, parked-pipe separate). Spec7 (7 affected only, full log) running; with_suffix fixed (append, dot-collision note). No push.
ROSTER26 2026-10-16T06:22Z (2/6: SELF + /88 spec-fix; /84 /85 /87 TERMINAL-INTAKEN, all confirmed). /87 MED1/MED2: CopySession +4 owner-visit check, BlockOps self-word init; SHAs match ROOT bounds exactly (2a0fa5f9/08df2365/d4606665); BlockCheck 272 (nested-identity + A/B/C selfword probes green), ChargeCheck 117. /84: AllocationCharge NEW files intaken; fixtures MERGED 3-way (base/71 vs /76 vs /84, 5 conflicts resolved by hand: /76 real-observation core + /84 alloc-bracketing entries, projections dropped, ThreadId import unified); merged Entry+NativeMain 9.14 RC0; stale other-observation header corrected per pinned AllocationLimitHandler + nursery caveat. /85: caf O0 guards intaken (5 refs). Fixup/serialization stay explicitly unsupported. Next: float/getter/charging wiring (mine) -> commit -> O0 legs. No push.
ROSTER27 2026-10-16T06:38Z (3/6 committed: SELF + /90 s2b-coverage + Luna RESERVED size/startup lane; /88 /89 TERMINAL-INTAKEN). LUNA: 4 proposed paths all FREE, no owner conflicts (verified). Owned: StartupTimings.java + StartupTimingsCheck.java + test_jar_startup_timing.py + measure_jar_startup.py; later NEW metadata-pruner helper+tests only. Shared JarMain/Reexec/Main/Loader/Linker/JarAsm/AssembleExecutable/Makefile stay integrator-owned; hook protocol: Luna branches from 89a4752e, proposes isolated timing hunks, integrator cherry-picks preserving Loader WIP (mine, uncommitted) — never copy-overwrite. Step1 default-OFF timings incl reexec, COMMIT, reproducible bound baseline, then pruning via existing driver/suite, re-measure, propose DCE. Preserved: profile/full-export/roots/runMainIO/stack/CAF/validation/native lifetimes/licenses/BC fingerprint. Leased build/measure window queued (Root0heavy now). /88: 65/65 spec green intaken (mutant fixture, canonical, control0 exempt, BOXED pin, 10 stale poly arms corrected to pinned kinds, killThread switch, forktwo+spark canonical). /89: float emit 97/97 intaken (4 rows admit+lower proven on real export ce3f2f6f; 3-arg state-token shape corrected from live JSTG). Wiring intaken: float/getter/charging slice (PrimFloat 4 rows, 2 primcall getters, 3 charged bytearray emitters). plusAddr: -liconv link fixed, native binary runs RC0 manually (hellolollollolo), test-harness 71 pending (sandbox env). No push.
ROSTER28 2026-10-16T06:50Z (SELF + Luna RESERVED; /88 /89 /90 TERMINAL, /90 verdict BLOCKED-RETURN pending continuation fix). LUNA: helper+checks committed 73dac5ba in branch agent/grok/0028-luna-size-startup (isolated WT); hook hunks in prep, integrator merges preserving Loader WIP when delivered. RESERVED later: scripts/prune_executable_metadata.py + tests/e2e/test_executable_metadata_pruning.py; no pruning before instrumentation COMMIT + baseline. Reexec: checkpoint-before-exec, separate image records, no cross-image nanoTime subtraction; forwarding allowlisted caps/trace, no JAVA_TOOL_OPTIONS stderr. No heavy granted; measurement lane queued behind current functional runs. /90 intake: sg37 GREEN after Continuation/PromptTag wiring (mine); generated 5 changed (Control0/Prompt handler outcomes + S2bCatchT/NT class-byte drift under investigation); emitters red = my 7-family wiring delta; fixtures 7 pre-existing. Continuation brief: root-cause S2bCatch, regen Control0/Prompt rows, add 7 fixture rows + emitter additions mechanically, full S2B green. No push.
NOTE 2026-10-16T07:05Z plusAddr native-71 ROOT-CAUSED environmental: sandbox-exec fails `sandbox_apply: Operation not permitted` (nested sandbox, status 71, empty stdout) — reproduced directly with stderr. Product binary verified RC0 unsandboxed, exact bytes `hellolollollolo`. Verdict BLOCKED-SANDBOX, no product fix. Same class as 40 unit sandbox-EPERM legs. /91 s2b-correction spawned (retained /90 lineage, same 2 files, seed+SHA verify, mechanical regen only, full-file green). Roster SELF+/91+Luna(res)=3/6.
HEAVY 2026-10-16T07:10Z O0-4CASE claimed by SELF (othermain/echo/uncaught/exit7 via tests/e2e/test_caf_o0_variants.py). /91 S2B builds are temp-local probe builds (no shared .build mutation); Luna isolated worktree; no .build intake during run.
ROSTER29 2026-10-16T07:20Z (SELF + O0-heavy + Luna chain QUEUED; /88 /89 /90 /91 TERMINAL-INTAKEN). /91 S2B INTAKEN: test file byte-intact a83cee56 (0 edits); golden 48ebb02c->66786ba9: generated 6 regen (Control0/Prompt x4 wiring-change to ENTRY emits + CatchT/NT stale HEAD-catchgeom class-only, links unchanged), emitters +24 (20 new-family incl control0/prompt/newPromptTag/closureSize + 3 charged-bytearray wiring changes 641e->092f etc), fixtures +7 overflow/posix-signal + 2 H0Str stale (class identical 802481e2, link static->function batch-10/11 entry-record + entry.json a1649829; rts_abi 0.4 both sides, held-56 untouched). Unchanged proof: all other rows byte-identical, 0 removed. Full file 10/10 OK RC0 41.6s independently verified (/tmp/jarhello-pkg/s2b91-verify.log); SG3-7 green, 3 mutants bite, raw-sink green. LUNA chain final: 73dac5ba->39c815f6->74f5f099->b907ee85->a146619e->c0b548d6 (RSS fail-closed fix + 4 driver tests PASS); intake after O0, then heavy release to Luna own-BUILD_ROOT baseline. O0 3dots/4 running. No push.
HEAVY-RELEASE 2026-10-16T07:35Z O0-4CASE DONE: 4 tests/739.846s OK RC0 (othermain/echo/uncaught/exit7 at O0; LOG_ROOT /var/folders/pr/d_p9k5mj2ng95cw0z3b0ksy80000gn/T/jarhello-e2e-gyk06s87). Heavy FREE, next grant: Luna own-BUILD_ROOT baseline after hook intake.
LUNA-INTAKE 2026-10-16T07:45Z committed be14f265 "Add opt-in packaged startup timing and measurement" (neutral title/body, Goal-0005-Category: none, human author; 8 paths via --only; protected frontend_reuse staging intact; JarMain release behavior recorded preserved). Provenance (goal notes only): 73dac5ba->39c815f6->74f5f099->b907ee85->a146619e->c0b548d6. Checks: all 8 bytes == c0b548d6 tip; rts+rts-test RC0; StartupTimingsCheck RC0. Driver 4: author's clean-c0b548d6 4 PASS carried; my-tree reruns fail only environmentally (dirty-guard by design; clean worktree SIGKILLs via fail-closed RSS sampler because /bin/ps is sandbox-denied in this route — measure:93-104). No guard weakening. BASELINE LEASE GRANTED to Luna own-BUILD_ROOT now; heavy FREE. O0 4/4 OK carried. No push.
CLOSURE 2026-10-16T08:00Z committed 41137d0c (5 RTS helpers: TopHandlerOps ThreadObserveOps AnnotateStackFrame ContinuationOps PromptTagOps; neutral+trailer; protected staging intact) + f77bb572 (driver stop-after-rejection delta from 9ef22621, 2 files byte-OK). Closure proof: clean be14f265+5 -> make jar-hello OPT=O1 RC0 -> /tmp/closure-verify-hello/Hello.jar 13903416B SHA930c99bd833f5dc4... -> java -jar RC0 exact `Hello JVM!` stderr0. Bindings: docs /tmp/hello-keepalive1-docs.txt 205 rows SHA9cdb438a...; JDK Temurin25.0.3 /nix/store/jk6z18q3...; bcprov 82cf3a2a...; native darwin64/libposixsignal.dylib SHA6220bc66...; compiler/RTS sources == be14f265 + 5 files (byte-verified vs 41137d0c; worktree copies identical). Excluded: AllocationCharge/ApStackValOps/CompactBlockOps/HeapAddrOps (unreferenced-or-comment-only in committed tree, absent from working Hello) + AnnotateStackOps (unreferenced anywhere). Heavy FREE; Luna regrant ready (reuse this artifact after source-bind verify, or one own rebuild). No push.
TIME-CORRECTION: actual clock Fri Oct 16 07:34Z; ROSTER28/29 + CLOSURE notes stamped 06:50/07:20/08:00 are hand-entered and up to +26min future-dated. Use date -u/session recorded_at for rates, not note stamps.
R1 2026-10-16T07:4xZ(actual clock above) committed f1e6deb2: 20-primop/7-family registration, 54 paths (7 compiler M + 2 new; 4 RTS M + 4 new; 4 checks M + 10 new; primops inventory + 7 family JSON + forktwo/spark canonical; 5 primfloat fixtures). Proof in clean f77bb572+R1 tree: 4-module javac RC0, check_primops byte-identical(8)+PASS, 14/14 checks green. Excluded deliberately: s2b golden/test (held-56), reg_suite+14 manifests (R2, closed-list coupling), ByteArray/AddrPointerAtomicOps (CAS slice), AnnotateStackOps, spec_gen.py (downstream consumer), alloc-counter fixture mods (R2), all other slices. Claim: source flags only. No push.
LUNA-ARGV-BUG 07:4xZ: source-aligned build 71b97a69 OK 130.544s; OFF launch rc5 NativeAssets mkdir EPERM (default tmp) because Reexec forwards tmpdir/home only when trace non-blank. Luna owns failing-first no-trace execArgv regression + minimal fix (carry selected paths both modes; preserve grants/signal), then commits; integrator intakes shared Reexec. Heavy idle; next interval on request. No ON batch/pruning yet.
REEXEC-FIX 2026-10-16T07:5xZ(actual above) committed c39956a6 (Reexec + StartupTimingsCheck, byte==bd51f2c3; neutral+trailer; protected staging intact). Checks: rts+rts-test RC0, StartupTimingsCheck RC0, ReexecCheck 74/74 (with required --enable-native-access flag; flagless 73/74 is invocation error, not product). Heavy FREE; app runs unblocked (fix committed). R2 reg/manifests next disjoint slice when ownership verified ready.
R2 2026-10-16T07:52Z committed 2a87d3f7: reg_suite (untrimmed 14 tags; validation is manifest->list only, missing-manifest families cleanly select no cases) + 8 manifests (legs all resolve to tracked/R1 Check classes; fixtures none referenced). Proof: clean c39956a6+R2 tree, reg_suite --list RC0, 8 listed wired-unproven/HELD. Siblings excluded (legs reference untracked checks). Protected staging intact.
MIGRATION-HANDOFF 07:52Z: pane coordinator going idle per operator. HEAD 2a87d3f7a21ef04b62aa5f7bb259bbf18fdfedab branch agent/grok/0028-standalone-adopt. Staged preserved: scripts/frontend_reuse_check.py + tests/e2e/test_frontend_reuse_contract.py (operator). All family authors terminal-intaken (/88 spec /89 float-emit /90+91 s2b); Luna owns size/startup lane (owns StartupTimings+driver+pruner paths; shared-hook intake by integrator). Active: Luna heavy (OFF/ON baseline; JDK-path setup corrected, no Nix issue). Next ready: S2B golden commit incl held-56 ABI proof (needs manifest capture window); R3 sibling slices (CAS/atomics ByteArray+AddrPointerAtomicOps; spec_gen consumer; annotat/stack/term/catch slices) each curated separately; Root-route native delegation (8 families + plusAddr) post-baseline. Claims: R1/R2 source-only; Hello78bb baseline + O0 4/4 + S2B 10/10 carried; no differential qualification. Caps: 6 total incl integrator, 1 heavy (Luna). No push.
MUSE-TAKEOVER 2026-10-16T08:04Z (date -u actual): sole Muse integrator CLI-active; old pane SAFE-IDLE untouched, no dispatch through it. Verified HEAD 2a87d3f7a21ef04b62aa5f7bb259bbf18fdfedab branch agent/grok/0028-standalone-adopt; 443 dirty (28M+2A+413??); operator staging intact (frontend_reuse_check.py b9322623, test_frontend_reuse_contract.py 38b871c2; hash-object == index). Heavy FREE (Luna baseline complete; no ACTIVE heavy marker; ps denied in nested route, noted). Disk 410G avail/3.7T. Luna @ bd51f2c3 + ?? prune script (implementing, no heavy); slot + 6 paths reserved. ITERATE_FAST per operator: routine slices need no new goals/gates; invariants + oracle protection + exact-bound evidence + caps remain. No push.
LUNA-BASELINE-ACCEPTED (assembly-and-run-notes.txt): JAR 13903844B SHA2d53bb52c80a01585fca4b1c6e550b0ab16fa17802947f78e0dd8882cc52d4f4. OFF: exact 10B `Hello JVM!` rc0 stderr0 no-trace clean-group, 17.602s outer, 1040531456B sampled peak. ON 5/5: exact bytes + empty stderr + 2-image trace, mean 23.549s outer, 1015.5MiB peak. Phases ms (incl/excl): jar345/345 metadata1058/1058 link5534/2856 genclass2678/2678 rts181 run23 shutdown17. Image0 ~0.04s image1 ~7.9s; remainder unattributed; no cross-image subtraction; OFF-vs-ON not a speedup comparison. Prune hypothesis next; no speedup claim. (Recorded here; lode/ dir does not exist.)
LANE-ALLOC 08:04Z (6/6 FULL: SELF + 4 Muse writers + Luna reserved; no middle managers; per-child worktree isolation; branches agent/grok/0028-* from 2a87d3f7; seeds = parent dirty files verified by hash-object, read-only copy):
A sched-accept IMPLEMENTING: owns W1SchedAcceptCheck 9e022635 + Bridge 95bd1fc3 deltas + scheduling-accept/{Main.hs b8cf795f, README e128bcd9}; next runnable: repaired checks + capture recipe/bindings, bounded qual when heavy granted; blocked on integrator heavy window (Main capture; 204base+3O1extras+Main=208; exact 60B + RDY-stderr + rc0; HELLO_OPT=O1); Fiber/Scheduler mine; Timer/NIO proposals NOT adopted.
B cas-atomics IMPLEMENTING: owns loan ByteArray 6382450a + AddrPointerAtomicOps 3099ff47 CAS hunks + 37-file check/bridge/fixture/reg seed set; next runnable: curated coherent CAS/address-atomics source + actual compiled-Haskell checks; shared wiring mine; no duplicate arithmetic.
C control-stack IMPLEMENTING: owns loan AsyncCheck 46b6b869 mask hunk + continuations/README 63112b69 + AnnotateStackOps NEW 38b1464a + 66-file check/fixture/reg seed set (annotatereg/annotatestack, continuation/prompt/prompttag, catchmask/R5corr x3, SignalTerminalCheck+signalterm retained, threadobserve incl expected/transcripts, apstack-val/prompt-tag consumers); next runnable: curated coherent regressions with explicit stack/mask/exception/STM/observation behavior; no blanket control0-fixed-ABI claim; may split when slot frees.
E alloc-charge IMPLEMENTING: owns loan allocation-counter Entry.hs 6be6bbe4 + NativeMain.hs 80cb7b25 + NEW disjoint observation tests; next runnable: curated fixtures + constructor-charging observation via committed AllocationCharge/HeapClosureOps.constructorSizeWords; Codegen.allocate mine; broader native qual HELD (thunk/FUN/PAP headers, array/card formulas, compact debit unresolved); no global Java-ctor charging, no native-equivalence.
D spec-consumer+S2B INTEGRATOR-OWNED (not delegated): spec_gen.py 222 (lane_pins/vecstruct/vecoffaddr/carrier/pinned-kind) + test_spec_gen_a1 + test_primop_table + test_spec_baseline_guard + s2b_golden + test_spec_gen_s2b; WORKING hashes dc278736/780227b4 DIVERGE from /91 intake shorts 66786ba9/a83cee56 (worktree-blob SHAs, not objects) -> held-56 + unchanged-bindings proof owed before path-only commit; + frontend/app/Main.hs + packaged-hello docs/e2e + inventory/counts + Makefile/builddriver + Loader/Linker + goals/status.
QUEUED: vecfma/vecstruct/vecfmaedge (behind D); plusaddr/offaddr/datatag native legs (Root route: reg_suite 8 families --permit-heavy then test_plusaddr_exec.py, coordinate window, no duplicate suites); Timer/NIO migration (settlement owed: success-commit + poll contract, transport outside RtsLock, credit-under-lock, select-terminal-under/post-outside, exact-token/detach, dequeue-inside-park-after-validation); BCO-general/compact-export (frozen contract owed). Refused/held: compact fixup/serialization, >128b SIMD, Goal0013 not active/complete, 1491 flags!=compat (27 tmpl + 756 concrete SIMD separate).
CARRIED (no re-proof): Hello 78bb + O0 4/4 739.846s + S2B 10/10 41.603s + source-flag checks + bridge 38/7/2/3 where unchanged.
D3 2026-10-16T08:14Z committed fa5e900f (spec_gen 222 + a1 + primop-table + baseline-guard, 4 paths --only; operator staging intact b9322623/38b871c2; human author; trailer). Review: lane_pins fail-closed; vecstruct150+vecoffaddr180 exact-count expansion; carrier heads mirror Spec; pinned-kind poly mirrors /88; table counts strictly stronger (+330 + spots); A1 control0 single-row exemption mirrors accepted /88 scope; guard 24/24 kept; S2B test change is reclassification (233 live_only -> golden byte-exact, live_only=={StoreSignalOk}), no weakening found. Diagnostic (unsandboxed, formal qual via Root): s2b 10/10 32.228s + a1 30/30 12.767s + table 14/14 0.642s + guard 24/24 10.593s on working tree; narrow-build lock held/released cleanly; owned /tmp cleaned (995 restored). S2B golden+test HELD for lane-B intake (fresh 10/10 then path-only commit); held-56 row identity not recoverable from committed state (named gap) — full-golden 10/10 consistency proven instead. Workers 08:14Z all running isolated @2a87d3f7 (seed-copy phase: A 3dirty / B 0 / C 31 / E 2; branches pending). HEAD fa5e900f, 439 dirty. Heavy FREE. No push.
INTAKE-AEC 2026-10-16T08:3xZ: A/E/C terminal, all via coordinator copy-intake (isolated worktrees deny git admin writes, escalation refused; workers left dirty trees, no branches — same intake proof as before: hash verify + coordinator re-run). A committed a1533e53 (4 paths; seeds byte-identical; 9.14 typecheck RC0 re-run; 20/20 refs + 8/8 oracle lengths carried). E committed 64f71550 (4 paths; 2 one-line curation fixes failing-first -Wall RC1 -> RC0 x6 re-run; ConDeltaMain UNCOOKED + README honest scope; charging proposal hunks 1-4 as TEXT in lane-E report for integrator Codegen follow-up, never committed). C committed c62b0738 (68 paths --pathspec-from-file; 68/68 byte-identical; worker 17/17 typechecks + 15/15 JSON + strict javac RC0; coordinator re-ran reg JSON pair + entry RC0). Lane-F vec-struct DISPATCHED 01a143cb-0907 (21 seeds, spec_gen expansion committed-dependency met, oracle.out protected, files-only). Active: B + F + SELF + Luna = 4/6. HEAD c62b0738, 403 dirty. Heavy FREE. No push.
INTAKE-B-S2B 2026-10-16T08:24Z: B terminal via copy-intake. Findings: (1) G1 skip was MY prompt typo (37fb57a690d31 vs true 37fb57a6907d3) — parent seed intact, included from parent; all other prompt hashes worker-verified OK, F hashes machine-cut. (2) Worker ByteArray CAS-only reduction DECLINED: adopted class contract requires EVERY guest atomic to take the gate (cross-entrypoint coherence); retained full seed instead. Committed e4254b8b (39 paths; seeds 39/39; narrow javac RC0 417 classes re-run on seed version; typechecks + JSON + scripts + load_case 8/8/8 re-run). S2B fresh 10/10 29.527s on post-B tree (owned /tmp cleaned) then committed 7d215deb (1491/284/67; reclassification, no weakening; held-56 identity still named gap). Stack fa5e900f-a1533e53-64f71550-c62b0738-e4254b8b-7d215deb. Active: F + SELF + Luna = 3/6. HEAD 7d215deb, 379 dirty. Heavy FREE. No push.
INTAKE-F 2026-10-16T08:28Z: F terminal via copy-intake. 20/21 seeds byte-identical; 1 curation edit (VecFmaMinMaxHaskellCheck L91 stale ownership comment, verified single-line, hash af26353e). Oracle.out protected byte-identical (sha4764bbf3, 601 lines). Committed 07360673 (21 paths; model tests 17/33/53 OK + jstg2 6/6 clean + javac RC0 re-run; 9.14 entry typechecks RC0 x2 — stronger than worker's 9.8.4-expected-fail). All 5 Muse lanes delivered. REMAINING-TRIAGE (358 dirty): term-wrappers (3 Term*Check + SavedTermios, S2B-referenced), bank64 (W1/W3 checks + bridges + fixtures), signal-deliv scaffold, main/startup + w1voidcaf, HeapClosure (pairs with charging follow-up), NativeAtomicStorageGate (pairs with B gate), vecintdiv fixtures, compact-block + heap-addr fixtures, O0 e2e test (provenance), plusaddr/offaddr/datatag Root legs, frontend entry + packaged-hello docs (mine). Active: SELF + Luna = 2/6. HEAD 07360673, 358 dirty. Heavy FREE (W1 qual window next). No push.
W1QUAL 2026-10-16T08:29Z claimed+released by SELF: rts/compiler/compiler-test builds RC0 via build_fast driver; W1SchedAcceptCheck --selftest 38/38 RC0, --pump 7/7 RC0, --canceldrive 2/2 RC0, --exitovertake 3/3 RC0 (fault stderr lines are test stimulus). Carried bridge38/7/2/3 RE-PROVEN on HEAD 07360673, not merely carried. Logs /tmp/muse-w1qual-build.log + /tmp/muse-w1-{selftest,pump,canceldrive,exitovertake}.log. Corpus capture (Main + 208 docs + native oracle + differentials) is the NEXT heavy window, recipe staged. Heavy FREE. No push.
DEMO-DISPATCH 2026-10-16T09:0xZ: source-to-JAR early demo ADDED (operator task /tmp/jvm-ghc-cli-integration-20261016/source-to-jar-demo-task.txt); prior lanes preserved, no cancellation. Verified HEAD 07360673 branch agent/grok/0028-standalone-adopt; operator staging intact (b9322623/38b871c2); heavy FREE; Luna slot reserved (9335229a helper 17PASS ready; mixed-atomic 15b6ee8d ready). CLI+layout agreement (reversible, integrator-owned): prog jvm-unknown-java25-ghc, default Main.jar, -o/-O0/-O1/--timeout/--help/--version, one .hs module-Main + main::IO() else rc2, fresh pinned-GHC compile every run, validated bootlib cache only (no program substitution), recorded entry --require-entry, atomic OUT.building+rename, Java25-only, <prefix>/{bin,libexec/ghc-jvm,share/ghc-jvm} via GHC_JVM_HOME-or-prefix, make prepare + make install-demo PREFIX=.... Writers 5/6 (SELF + D + R + T + Luna; 1 slot free): D driver 01a143ed-45a3 (scripts/jvm_unknown_java25_ghc.py thin + tests/e2e/test_demo_cli.py); R resources 01a143ed-5b8f (scripts/demo_bootlib_index.py + tests/test_demo_bootlib_index.py [+install helper]); T acceptance 01a143ed-6ebe (tests/e2e/test_source_to_jar_demo.py + docs/demo-source-to-jar.md + fixtures/source-to-jar-demo/). SELF owns shared scripts/ghc_jvm.py executable op (main(argv)/executable_command seam) + Makefile/frontend/compiler/assembler/runtime + intakes. Inline 4-file draft superseded by isolated delivery (prior MSP failure was profile isolation OFF; CLI exec isolation ON). No push.
DEMO-HANDOFF 2026-10-16T09:35Z: delta-2 all 8 closed. D-fix 3677ae71 (delegate-once, 6/6); T-fix 5265e771 (pgrep-marker + positive control, owned-HOME leg06, PYTHONPATH/JAVA_HOME popped, staging check; 11/11 skip nested); shared 5c8a52bc (exact Java25 9/9, staging publish, recorded JDK, validator path+probe); Makefile ef380912 (DEMO_SNAPSHOT_FROM resume, REUSE frontend, shebang/jdk pins); sandbox seam d13a6c95 (env_extra HOME-only 3/3); Reexec caps cacfec2a (81/81). Snapshot cddc3679 inherited (no 204 revalidation); install /tmp/jvm-ghc-demo-install == HEAD cacfec2a (RTS fed28204). Narrow: 58 tests 47pass+11skip; minimal-env help/version rc0; recorded-path validator import ok. Heavy lease -> ROOT-WINDOW (no live Muse heavy). Handoff argv: /tmp/jvm-ghc-cli-integration-20261016/demo-heavy-handoff.txt (step1 leg01, step2 full 11, zero-skip bar). Screenshot BLOCKED (CUA denied); PTY transcript owed by Root. No push.
PRUNE-HOOK 2026-10-16T10:0xZ: committed 23382506 (PrePruneValidate Java entry mirrors packaged validation prefix exactly: strict checkEntryRecord, readJar map, Linker, linkRoot identity/declaring/1/[]/[lifted], VALIDATED sha attestation; ghc_jvm --prune-metadata opt-in default-off: validate original -> Luna helper sha-bound -> atomic publish; default full exports unchanged). Narrow only: javac clean to /tmp (no .build writes, no JVM run), driver 27/27. Measured qualification later. Install + T test file untouched during Root window.
T-SANDBOX-READY 2026-10-16T10:0xZ: author 01a14418-d767 terminal, delivery pre-reviewed clean (run_child java -jar branch via jvm_sandbox.profile(work=owned TMPDIR, readable=[jar file], jdk) + procgroup sandbox-exec; post-exit owned-dir leak inspection; RLIMIT_CPU absence disclosed; file-readable rule confirmed in rules() line 122). Intake+commit gated on Root 06 completion (parent test file frozen meanwhile).
ATTR-SCRUB 2026-10-16: standing-rule local correction, no push. Removed model credit from 477cf8dc (subject+body) and 23382506 (body, 2 mentions); all other messages/authors/trees byte-identical. Plumbing-only rewrite (commit-tree + update-ref; no rebase/checkout/stash); worktree+index verified identical (365 status lines incl. operator staging b9322623/38b871c2). SHA mapping old->new: 477cf8dc->b8f208fa, 0b0d3143->04b2f405, 5c8a52bc->53c0bcd1, 3677ae71->6c9fc544, ef380912->444643bc, 5265e771->6edc199d, d13a6c95->6c3a7c97, cacfec2a->b40106c0, 23382506->8a590dbe. All source/test evidence carries across (identical trees); no suite reruns for ID changes. Full mapping: /tmp/rw-mapping.txt.
ROOT06-FIXES 2026-10-16: 06 compile rc0 (fresh source OK; jar 04b68517); runtime rc5 = JDK ignores $TMPDIR (proven: java.io.tmpdir=system temp with TMPDIR=owned) so extraction missed owned dir. Committed on scrubbed chain: 4012c9a0 T-sandbox intake + 12-site retain_build (evidence survives cleanup); 1ba8b7b9 Reexec orOwnedTmpDir (-D wins, else owned TMPDIR, blank/relative/NUL->VM default) + 7 pins (88/88 expected); 9fd670c9 prune snapshot-once + JSON attestation + mutation check + driver --timings default-off (stdout contract intact) + attest tests 6/6. Narrow: javac clean to /tmp (no .build writes, no JVM runs), driver 24/24, T 11 skips. Install held immutable; rebuild/reinstall/remaining-suite handoff awaits Root PID-cleanup confirmation. No 204 revalidation (cddc3679 carries; RTS/driver changes do not touch library docs).
RETRY-READY 2026-10-16: PID cleanup confirmed; slot claimed, rebuilt, handed back. Wrapper --timings help e9f4b5ff (delegation verified); RTS d16c7590 (TMPDIR fix); ReexecCheck 88/88; resume-prepare + reinstall rc0 (index cddc3679 inherited, no 204 revalidation); install==HEAD. Retry argv: /tmp/jvm-ghc-cli-integration-20261016/demo-heavy-handoff-retry.txt (step0 --timings baseline, step1 full 11 zero-skip). Lease -> ROOT-WINDOW; integrator idle until Root reports.
ALLOC-DISPATCH 2026-10-16: Root baseline exec7522 sole heavy (install immutable). Disjoint: constructor-allocation charge in Codegen dispatched to isolated author 01a1443b-ddfb (allowlist Codegen.java + HeapClosureEmitCheck.java only; lane-E hunks /tmp/alloc-charge-proposal.txt; seams pre-verified; narrow checks only; no demo gating). Writers: SELF + alloc-child = 2 (+Root heavy, non-writer).
RECEIPT-DISPATCH 2026-10-16: RO-confirmed per-doc jstg2 independence => versioned validation-receipt slice dispatched to isolated author 01a14447-e45a (allowlist demo_bootlib_index.py + its tests only; pure-python narrow; no JVM/.build/network; driver consumption explicitly deferred). Doc reconciled ffc845e0 (delivered owners, qualified setup, real milestone evidence). Heavy FREE for Root short proof+outer13 window; integrator narrow-only meanwhile.
ALLOC-DONE 2026-10-16: author 01a1443b-ddfb terminal; intaken fc6aef78 (Codegen charge + emit pins, byte-identical copy). Verified: strict javac clean + HeapClosureEmitCheck 46/46 via /tmp-shadow run (no .build/install writes). Demo acceptance unaffected (no compiler rebuild into install).
FIXTURE-DONE 2026-10-16: stale cp/readable fixture fixed 9965fe10 (bcprov added, full equality kept); mocked case passes nested (deterministic); 16 outer passes carried; outer single-case confirm argv ready for Root window.
RECEIPT-207 2026-10-16: extras verified exact (b90ef29f/2a6d0348/c9a76d3d, .build==/tmp copies, O1+9.14+2.2-draft pins, case is Main); Makefile ee897a7c (207 pins+counts, resume receipt carry, install requires receipt). Child corrections sent (drop migrate; Nix-scope fix; glob fix; real install-shaped tests). Driver reuse wiring + full 207 build + install follow child delivery. Timestamps: clock-derived only from here (lease literals marked by Root preserved).
FULL11-HANDOFF 2026-10-16T11:25:31Z: 207 full prepare rc0 (one full jstg2; receipt minted fresh, no migrate); reuse FRESH(207) vs build AND installed relocated trees; reinstall rc0 (index a0b6d397, receipt shipped, install==HEAD); minimal-env version rc0. Lease released FREE. Handoff /tmp/jvm-ghc-cli-integration-20261016/demo-full11-handoff.txt (maintained controller, exit-0 bar: 11 tests, 0 skip, stable inputs, no OWED/BLOCKED). Install+suite+helpers frozen; integrator idle until Root reports.
FULL11-RUNNING 2026-10-16: Root ROOT-ACTIVE (admission 11:26:58Z, 0 Muse descendants). Case 01 PASS: fresh Main.hs -> installed compile -> ONLY jar copied -> sandboxed clean-env run, exact 11B/empty/rc0 (logs demo-e2e-wddi7z6w/DemoSourceToJar.test_01_fresh_hello_clean_env). Case 02 active. Full acceptance PENDING (no all-pass claim). Integrator: frozen inputs untouched (install/suite/3 helpers), no heavy, no JVM, idle-but-available; hostload 92.46 observed.
STABLE-PROOF 2026-10-16T11:49:38Z: pycache fix 80c23fb5 reinstalled (same 207 snapshot a0b6d397/receipt/RTS; driver==HEAD). Fresh compile rc0 (receipt FRESH 207, validator[receipt] 1.9s) + copied-jar run rc0 exact 11B/empty; install __pycache__ count 0 after. OBSERVED ONLY: compiler 93.6/assembly 22.6s vs baseline 29.8/11.6 (lease CPU4 now enforced on build JVMs; loaded host; no controlled comparison, no action). Lease FREE. Handoff demo-stable-proof-handoff.txt (Root manual demo next; no full-11 repeat).
FINAL-HANDOFF 2026-10-16T12:13:43Z: tools seam 2ddf4361 + probe fix 6548337d (NIX_CC/bin recorded/shipped/prepended; PHONY+auto-stage verified; focused 9/9 + driver suites green). Snapshot kept (a0b6d397, no revalidation). Install rebuilt ==HEAD. Minimal-PATH proof (install+JDK+usr/bin+bin only, no JAVA_HOME/PYTHONPATH): fresh compile rc0 (receipt FRESH 207; 1.1/0.3/35.8/6.1s) + copied-jar run rc0 11B/empty; install pycache 0. Original rc1 retained /tmp/demo-nocache-compile.log. Lease FREE. Handoff demo-final-handoff.txt (supersedes stable-proof handoff); Root final capture next.
FINAL-DONE 2026-10-16: Root final capture PASS (bare minimal-env compile rc0 + copied-jar run 11B/empty/rc0 + stable inputs + no residue; jar aff21248 == full-11 Hello jar; lease FREE). Staged out/source-to-jar-demo-20261016/ (jar/source/terminal/outcome/profile/bindings/SHA256SUMS, SHAs match, git-ignored, no binary commit). Doc c3ab07e1 records exact commands/owners/evidence + screenshot-blocked limit. Operator staging intact. No push. Demo deliverable complete: early-demo source-to-executable-JAR on JDK25 Darwin arm64.
DOC-FIX 2026-10-16: committed 6d9cfbec (prose only, no tests): setup docs now state full-207+receipt qualification (hash-only carry can never authorize skipping; install requires receipt), prepared-inputs reuse (no implied frontend rebuild), and automatic tools recording (no redundant call).
ITERFAST-DISPATCH 2026-10-16: heavy claimed (lane-1 sched qual). Writers 4/6: SELF + sched-qual 01a144be-394b (W1SchedAccept 208-exec assemble+probe/bridge qual, sole heavy; honest park-handshake scope) + prune-prep 01a144be-4ce0 (PrePruneValidate readiness + measurement recipe, NO JVM until window frees; Luna RO READY, helper untouched) + alloc-accept 01a144bf-1644 (runnable counter acceptance prep + concrete blocker, NO JVM/rebuild). Staging intact, no pushes.
TRANSFER-1319 2026-10-16: Loader slice done (99309a9f + lane-1 b0417492): exact-refusal failing-first, one-line Delay allowlist, rebuilt RTS, DelayEmit 31+12 / SelfCheck Delay+TimerService green (catch red-separate pre-existing), same-jar link-only rc0 + probeSched rc0 9B. Heavy -> ROOT-WINDOW for 5 remaining probes (frozen RTS/jar/install/suite). Handoff demo-live-continue.txt rewritten. Queued post-relaunch: prune-prep + Luna-test + alloc intakes. Lease history reconstructed after truncating write (marked, needs Root verify). Staging intact, no pushes. CLI expires ~13:23Z; session idle.
QUAL-1405 2026-10-16: outer sched+wakeup PASS (Root sandboxed): sched ff24/d999/db957 exact48B/empty/rc0 17.58s exec16859 (first wrapper Record.returncode bug preserved/fixed, single rerun); wakeup 6828111a/b825 exact10B RDY19.32s/feed/order/rc0 exec48969; sched native identical48B 1.976s. Pump read1 fix + pure regression 984498c6 (B-owned). threadDelay unlinkable (TimerManager/getMonotonicNSec refused, recorded gap) -> census (timer-census, notes-only) + timer-acceptance author (fresh, disjoint e2e) launched; helper author queued on Root RO clock-contract relay. SelfCheck catch case (SelfCheck.java:1297-1310) RESERVED for Root isolated author (unowned, clean, last touch 99309a9f unrelated legs); no runtime edits. Writers 3/6 active (SELF+census+timer-accept) + Root(+RO); heavy FREE. Leases/staging in state/leases/0028-demo-heavy.json + out/ (SHA-manifested). No push.
CLOCK-FROZEN 2026-10-16: Root adopts bounded Java25 getMonotonicNSec slice. Helper FROZEN: ghcjvm/rts/MonotonicClock.nowNanos()J, private ctor, private static final EPOCH=nanoTime(), return nanoTime()-EPOCH; JVM-wide origin (host metadata, not CAF); sync/no-park; raw64 one lane; elapsed<2^63ns; no abs/clamp/errno; fatal VM errors propagate. Route: flag rtsSupportsBoundThreads=0 (DO NOT FLIP) -> Conc/IO delay# arm at runtime; retained TM arm must still LINK (hence helper); TimerService/FdWaitOps domains stay separate. Admission/Codegen backstops: exact label/conv/safety/target/function/arity/state/result + WORD64; Loader allows ONLY MonotonicClock. Tests: monotonic/elapsed predicates, never absolutes (T23687 independent oracle); strict-next refusals (poll/setFd/ThreadStore/hscore/fcntl) reported honestly. Pinned refs reviewed: Clock.hsc31-45, GetTime.h16, GetTime.c146-164, System.java350-365. ADR0015D6 v6 row mechanism. Helper author launched (isolated, helper+pure tests); shared wiring integrator-owned in parallel. Writers 6/6; heavy FREE.
CLOCK-PROOF 2026-10-16: clock slice c716df51 + SelfCheck 33e43700 compiled and proven under MINE lease (claimed 14:37:44Z, released, no live jobs). Strict fast rebuild rc0 (rts/compiler/rts-test/compiler-test). MonotonicClockCheck 18/18 PASS with corrected elapsed(now,epoch) production seam (edge vectors exercise production) + behavioral DeviceErrno canary (sentinel/unchanged/restored); public seam still nowNanos-only. ClockAdmissionCheck ALL PASS: Ok admits/lowers ()J/links; Result + conv/safety/function/label/int-result/arity/literal mutations refuse with foreign-operation needle; data-label gate proven via ClockMonotonicDataLabel wrap fixture (valid clock call, outer case scrutinizes label, 'literal label is not supported' in manifest + link refusal); 2-arg prepend kept with explicit foreign-arity expectation (arity guard preempts by construction, Admission 1235-1244). SelfCheck 322 rc0; test_runtime.py maintenance 317->322 with exact 4-commit/5-check attribution (b3a9b42a/8caec067/b4ef3517/99309a9f) + 5 needed names (stronger, nothing removed); RuntimeSelfCheck gate PASS 10.0s. Spawn route outage persists (2x isolated-worktree 30s git timeout); correction done inline as integrator, lineage noted. tests/e2e/fixtures/source-to-jar-demo/clock/ + test_packaged_haskell_clock.py verified unowned and RESERVED for Root isolated Haskell clock-acceptance writer (source-prep compatible with released lease). Writers 1/6 (SELF); heavy FREE. No push.
CLOCK-INSTALL 2026-10-16: fresh prefix /tmp/jvm-ghc-clock-install-101a9e4e installed from 101a9e4e fast artifacts (no rebuild): prepare-demo-stage DEMO_SNAPSHOT_FROM=prune-prefix share (207 REUSE valid, receipt carried byte-exact) + install-demo rc0. FINDING: stage validator probe `env -i ... python3` resolves macOS system Python 3.9 (suffix .cpython-39) which cannot load the 3.12 rpds .so; reran with PYTHON=<absolute nix python3> override (make ?= variable, recorded here) -> green. Bindings: driver d214/helper c60 byte-equal; NEW RTS 15113864ee9db2b9 + compiler 97f464333ccde79e (clock slice); bcprov 82cf3a2a; frontend 830f1a5c; index a0b6d397; JDK temurin-25.0.3; NIX_CC clang-wrapper-21.1.8; wrapper --version rc0. Old prefixes intact. All jobs settled. Lease TRANSFERRED ROOT-WINDOW for maintained outer-sandbox clock Haskell test. No push.
CLOCK-V6.1 2026-10-16: source-only under ROOT-WINDOW. (1) RuntimeGlobalStore accessor freeze: +EVENT_IO/TIMER_IO slots, systemEventIOManagerThread()/systemTimerIOManagerThread() exact names; store-helper lane unblocked (facade + Check are writer-owned, not created here). (2) v6 docs-only correction, 3 lines: test field names actual ClockAdmissionCheck + marks packaged clock e2e OWED; errno_mapping rewritten to behavioral DeviceErrno canary (nanoTime is a host intrinsic); TM-arm note marks one-blocker-removed with arm-linking OWED. Carried v5 rows byte-identical; pin recomputed cbdaf4dc; v6 pin green in isolation, v3/v4 green. KNOWN PRE-EXISTING REDS deliberately untouched: v5 pin drift bf06->4b58 committed by b9f7d6aa without re-pin; normative-MD drift (GOAL-0011-MEMORDER digest, ADRs 0022-0024 unfrozen) on clean HEAD. No code-green repeat on docs-only change. No push.
CLOCK-QUAL 2026-10-16: Root matrix PASS, heavy FREE. 8923d4d6 (3 new clock files, author-retained) intaken path-only b89bf462 (blobs identical). Run1 cikoql2u: native O0/O1 + JVM O1 3/3 exit0 43.5989s stable RSS1085997056B; run2 l91ntu5t: JVM O0 1/1 exit0 40.8924s stable RSS1073807360B; exact clock:ok 9B/empty/0 each; scope NSec+Double brackets + 17ms bound on raw 20ms via entry/JarMain/runMainIO, no TM startup claim. First 8w01 LD failure preserved (wrapper-cleared Nix flags; wrapper-only sanitize_env fix). Staged out/clock-bound-20261016/ (Main+2 jars+2 natives+4 stdouts+3 outcomes+PROVENANCE, SHA-manifested). README/test-docstring/goal/v6-row statuses OWED->PASS (v6.2 docs-only, pin 061baaa1, v6 green isolated; no test logic touched, no repeats). Next: leased batch for store compile/sem tests + shared exact rows, then high-level threadDelay next refusal on a fresh install. No push.
STORE-ROWS 2026-10-16: shared IO-manager-thread rows proven under MINE lease (claimed 15:04:48Z). Admission ioManagerThreadStore matcher + dispatch, Codegen emitIOManagerThreadStore (Object lane, astore), Loader IOManagerThreadStore line; fixtures StoreEventIoOk/StoreTimerIoOk + FFIAdmissionCheck ioManagerThreadStore leg (admit+lower+link each, safe+bogus refusals). Strict rebuild rc0; IOManagerThreadStoreCheck 43/43; CompilerAbiCheck full 4031 oks rc0 (14 new); MonotonicClockCheck 18/18; ClockAdmissionCheck all pass; SelfCheck 322 + gate OK. Reserved for Root author: fixtures/io-manager-thread-store/ + test_packaged_io_manager_thread_store.py (verified unowned, no queued Muse author); native oracle must handle preinitialized RTS slots. Lease released FREE. No push.
TIMER-LINK 2026-10-16: threadDelay static closure LINKS on store install /tmp/jvm-ghc-store-install-713537d2 (713537d2; RTS e10afa5d, compiler 42a20345; driver d214/helper c60; 207 receipt exact). Maintained probe: compile rc0 Timer.jar 85f8a9d8 13998743B (Main + TimerManager closure in jar); run rc71 = nested sandbox_apply EPERM (53B stderr, 0 stdout, guest never executed) - admission failure, not runtime evidence. Bound jar (FFFF Main.hs exact) + compile/run logs staged out/timer-bound-20261016/ SHA-manifested. Status prose untouched pending actual runtime outcome. Lease TRANSFERRED ROOT-WINDOW for SAME-jar outer run (48B/empty/0); no recompile. No push.
TIMER-QUAL 2026-10-16: SAME-jar outer PASS exec8216 terminal0 (17.203s, exact48B/empty/0, stable bindings, reaped, peak1061863424B). Staged out/timer-bound-20261016/ (link-window jar/logs + outer outcome/stdout/stderr/bindings + PROVENANCE, SHA-manifested). Executed source ffffa808 pinned; comment-only status -> qualified flag-0/raw-delay route (NOT full TM startup) in Main.hs + TIMER_SRC mirror (verified exact) + README + test docstring; qualified bytes 170bd04a. Native leg separately owed (harness correction delegated next). No JVM rerun. Lease FREE. No push.
STORE-INTAKE 2026-10-16: store acceptance 42f20ddf intaken path-only f54e37cd (3 reserved paths, 431 lines, blobs identical; Main 774f4960; mirror exact; validators exist; all legs OWED). Timer native-leg fix intaken 449dba65 (execution-only -> jvm_sandbox.launch pattern, syntax+mirror verified, compile env unchanged, run owed). Heavy FREE for Root store matrix (native O0/O1 + JVM O1 vs prefix 713537d2, then O0). No push.
NULLADDR-ROWS 2026-10-16: RO-final static null-addr contract adopted and frozen: marker exactly {"null_addr":true}. Shared implementation (source-only, unproven): Admission.staticArg admits (DATA-label refusal kept); Codegen.staticDef emits marker only for actual null-addr + manifest dedicated branch; Linker NULL_ADDR flavor + parseStatic singleton/TRUE/exact-addr validation + buildStatic Addr.nullAddr materialization (1 REF/0 WORD, no successor); Reader exact-shape backstop (snapshot verified all null-addr are bare {l:null-addr}). Test paths NullAddrLiteralCheck + fixtures/nulladdr verified absent/reserved for Root author, not duplicated. Proof batch after author delivery (parentRED/new-positive/marker-negatives + full suite). No heavy claimed; timer native leg runs under Root. No push.
TIMER-NATIVE 2026-10-16: native leg PASS 1/1 exec53921 terminal0 (1.5437s, exact48B/empty/0, stable, peak157843456B, reaped). Ran 170bd04a source (NOT identical SHA to JVM ffffa808; comments-only delta, code inspected unchanged). Staged native binary/source/logs/outcome + PROVENANCE (23 timer lines manifested). Docs OWED->PASS (Main.hs + mirror exact, README, docstring; tree now 401e25cc comments-only). No green replay. Both timer legs qualified. No push.
NULLADDR-BUILD 2026-10-16: production build green under MINE lease (claimed 15:29:55Z). Real bug caught: manifest() pattern var m shadowed outer Map (renamed mark; 1-line, no semantic change). Nix route EPERM on fetcher lock (known packaging/admission issue, logs /tmp/null-build.log + /tmp/null-build2.log preserved; not repaired on critical path); qualified fast targets green: RTS a192b1e0 + compiler 3f7fd190, deterministic across runs. Artifacts carried into post-delivery targeted batch (no duplicate build if inputs unchanged). Lease released FREE. No push.
NULLADDR-69 2026-10-16: focused prototype GREEN under MINE lease (Xmx768m/APC4/Xverify:all): NullAddrLiteralCheck 69 checks passed RC=0 on carried a192b1e0/3f7fd190. Executed bytes: Check src 084f5aa8 (copy-chain fix), fixtures 3de7efb3/3456f36f/36bb6240/57779004/b6ecfe44/f3e77fc1 (LF-stripped), class 5fc7f5b4. Full stdout NOT retained (tail only) - rerun with log capture if author v2 differs. Delta stable in tree (7 files, +32/-10); test writes STOPPED pending author v2 byte-compare. Fresh install /tmp/jvm-ghc-null-install-c38b9b13 ready (a192/3f7f, receipt exact, wrapper rc0); transfer after boundary green.
NULLADDR-V2 2026-10-16: author correction 30c9dbd9 byte-identical to executed prototype on all 7 files (Check 084f5aa8 + 6 LF-stripped fixtures) -> 69 GREEN carried, no rerun for lineage. KNOWN LIMITATION (recorded once): Json.parse rejects even a terminal LF (V1.1 trailing-input); fixtures must end at `}`. No general JSON-compat claim; no critical-path parser redesign. Intake committed; window transfers for JVM-O1 replay with native2 carried. No push.
STORE-REPLAY-WINDOW 2026-10-16: lease TRANSFERRED ROOT-WINDOW for maintained store42 JVM-O1 replay on /tmp/jvm-ghc-null-install-c38b9b13 (null-marker production a192/3f7f; driver d214/helper c60; 207 receipt exact; wrapper rc0). Unit boundary green (69 carried on byte-identical v2). Native2 carried, source42 unchanged, no other suites. Prep lanes intaken: unpack dd2b7204 + wherefrom 3a0ae21c (both unverified, OWED). No push.
STORE-REPLAY-LIVE 2026-10-16: Root SAME-jar outer run live exec32253 ROOT-ACTIVE (outcome pending). Preflight failure on first controller preserved (ij1a3ovh, stopped pre-guest, wrapper fixed). Fixed compiler linked store42: JAR 309c9f5b 14006552B source774 - static nullPtr refusal gone at link. Bound prefix/helpers/42-source frozen. No push.
STORE-JVM-O1-PASS 2026-10-16: SAME-source outer replay PASS (exit 0, 18.216s, exact store:ok 9B/empty, stable, peak1045561344B, reaped). Jar 309c9f5b 14006552B source774 unchanged; static nullPtr links via frozen marker. Staged replay outcome/bins/bindings/jar + PROVENANCE (manifested). README/test statuses OWED->QUALIFIED (JVM O1 + native2; O0 held). No push.
STORE4-COMPLETE 2026-10-16: all 4 legs qualified (native O0/O1 carried ob923; JVM-O1 SAME-jar 309c9f5b 18.2s; JVM-O0 1/1 exec39742 87.6s peak1157201920B jar 50034e4a). All exact 9B/empty/0, stable, no skips; source774/test1d47 unchanged, no oracle tweaks. Staged O0 jar/bins/bindings/entry/outcome + PROVENANCE (manifested); original RED (Store-O1-blocked.jar + ob923 outcome) preserved. README/test/goal all-4 PASS; fixture/9B assertions untouched. No TM/teardown/compat claim; 2 foreign rows not primop additions. Heavy FREE. No push.
FAMILY-UNIT 2026-10-16: WhereFrom/Unpack unit batch green under MINE lease (test-tree rebuild only, production a192/3f7f untouched): WhereFromCheck 45, UnpackClosureCheck 528 cases, WhereFromEmitCheck 32, UnpackClosureEmitCheck 53, UnpackClosureFamilyCheck 17, all rc0. Haskell e2e legs (unpack dd2b7204, wherefrom 3a0ae21c) await outer qualification windows; no sandbox runs from integrator route. Lease FREE. No push.
COMPACT-UNPACK-4/4 2026-10-16: Root matrices PASS, heavy FREE. Compact eed194c7: native O0/O1 + JVM O1 3/3 mbetypw3 (36.338s, RSS1082621952B) + JVM O0 1/1 47fskv2s (37.383s, RSS1095155712B); unpack 2a994bab: native O0/O1 + JVM O1 3/3 1awtbf95 (43.785s, RSS1189019648B) + JVM O0 1/1 531es6gi (36.896s, RSS1101070336B). All exact 11B/10B markers/empty/0, stable, no skips; prefix c38 (RTS a192/compiler 3f7f, driver d214, frontend 830f1a5c, 207 receipt exact). Staged out/compact-bound-20261016/ + out/unpack-bound-20261016/ (2 jars + 2 natives + 8 bins + 2 outcomes + bindings + fact manifest + PROVENANCE each, SHA-manifested). Corrections intaken: unpack boxed-imports 2a994bab; wherefrom False 1191d8e6 + bcd cfc92ad8 + main layout d37ca327 (own-line alternative, body indent 4; forcing/predicates/13B unchanged). Compact comment/README prose: graph ops outside THIS acceptance (own compact-graph slice), not refused/unimplemented; READMEs QUALIFIED (290d2997). Compact-graph prep 7f95f084 intaken (8614B mirror-exact); RO corrections in flight with retained author (own-line + as-pattern forcing, stable-name DAG identity, pair-child membership, raw-alloc scope honesty, no import claim). Info/PAP/Thunk RO: skeleton freezable, 5 precise gaps, ADR needed before writers. Writers 2/6 (SELF + Root); heavy FREE. No push.
LONE-DELAY-3/3 2026-10-16: Root matrix PARTIAL PASS (ROOT-ACTIVE, self-admitted, no transfer needed): native O0/O1 + installed JVM O1 3/3 in 43.757s, exact 14B/empty/0, stable, no skips (/private/tmp/jvm-ghc-lone-delay-qual-20261016-1ppchm86/outcome.json). Explicit JVM O0 final leg admitted; release follows. Lone-delay paths + c38 prefix/helpers frozen; JVM O1 PASS already answers the pump question (idle pump delivers the lone wakeup) pending O0 + staging. WhereFrom matrix (post-layout-fix d37ca327) next useful serial window. No push.
MAKEFILE-PYTHON 2026-10-16: setup defect repaired in shared Makefile (1cea321d): prepare-demo-stage validator probe now resolves $(PYTHON) via command -v to absolute before the sanitized-PATH import check, refusing non-absolute; provenance still records selected $(PYTHON). Failing-first: basename python3 under env -i PATH=/usr/bin:/bin tracebacks importing Nix jsonschema (macOS 3.9); resolved /nix/store/.../bin/python3 imports jsonschema 4.26.0 on 3.12.14, proven with bound c38 VPP source. No frontend rebuild, no restage, no suite replay. Demo doc records truthful qualified-staging command + prepared-input prerequisite (no fresh-checkout-bootstrap claim). Runtime demo 11 greens + aff21248 carried unchanged. No push.
LONE-DELAY-4/4 2026-10-16: Root matrix PASS, heavy FREE. Native O0/O1 + JVM O1 3/3 1ppchm86 (43.757s, RSS1102479360B) + JVM O0 1/1 ypatq2mc (38.214s, RSS1223180288B). All exact 14B/empty/0, stable, no skips; source cccf681f @ bc196ccf, prefix c38. Staged out/lone-delay-bound-20261016/ (2 jars + 2 natives + 8 bins + 2 outcomes + bindings + fact manifest + PROVENANCE, SHA-manifested). README QUALIFIED. Verdict: PASS branch — sole-thread idle wakeup delivered, no pump fix owed; no timing/TM/bound-thread claim. Next serial window: WhereFrom matrix (layout fix d37ca327 in tree; native HIT separately OWED). Writers 3/6 (SELF + Root + cgraph correction author); heavy FREE. No push.
WHEREFROM-RED 2026-10-16: Root matrix exit 1, heavy FREE. Native O0/O1 2/2 PASS (exact 13B/empty/0, carried); installed JVM O1 compile/link rc 0, runtime rc 1 ErrorCall wherefrom:image-unstable (Main.hs:71, img1 /= img2 across two rawEntry snapshots of one evaluated probe), stdout 0/stderr 252B, 34.238s, stable, no skips, RSS1104347136B; source 3310255a @ d37ca327 unchanged, JAR eacd644f 14002138B. Staged full reproducer out/wherefrom-bound-20261016/ (RED jar/natives/bins/outcome/unittest/bindings/PROVENANCE, SHA-manifested). Predicates NOT weakened; no JVM O0/retry until Root RO diagnosis (WhereFromOps/IpeOps/IpeRegistry/NativeCString/HeapInfo vs native lifetime) ESTABLISHES per-query image behavior. Scope stays constructor-only default-off IPE; native HIT + public wrapper/non-Con separately OWED. No Hello regression claim. No push.
WHEREFROM-CONTRACT 2026-10-16: RO found pre-existing contract conflict behind image-unstable RED — DO NOT cache snapshots in runtime to satisfy fixture. IpeOps34-38 specifies fresh per-call CString copies; IpeCheck380-392 privacy-distinct-owners requires equal bytes with DISTINCT owners; IpeRegistry20-24 retains bytes/int only. Fixture img1==img2-on-HIT contradicts that contract; native default-off run may only MISS (prim docs promise initialized entry, not full-struct byte identity). Original RED/reproducer + privacy checks preserved; runtime/oracles unchanged. Fixture correction awaits fresh RO's exact contract + complete delta (routine BUILD once recorded). No push.
COMPACT-GRAPH-4/4 2026-10-16: Root matrix PASS, heavy FREE. Native O0/O1 + JVM O1 3/3 7a27wl27 (37.676s, RSS1110654976B) + JVM O0 1/1 rkjg_1a3 (33.449s, RSS1090633728B). All exact 17B/empty/0, stable, no skips; 23 predicates (child membership + stable-name identity); source 88b02023 @ 1c550f62, prefix c38. Staged out/compact-graph-bound-20261016/ (2 jars + 2 natives + 8 bins + 2 outcomes + bindings + fact manifest + PROVENANCE, SHA-manifested). README QUALIFIED + seven->six prose fix. No full compact/import/thunk/cycle claim. WhereFrom typed-semantic repair author ACTIVE (retained lineage, exact RO delta, disjoint paths); no-force carrier contract grounding in progress (integrator-owned). Writers 3/6 (SELF + Root + wherefrom-sem author); heavy FREE. No push.

## No-force carrier image/layout/ownership contract (ADOPTED 2026-10-16, goal-only; THUNK/PAP seam)

Smallest freezable extension past Con-only whereFrom/unpack. Verified against
pinned `rts-headers/.../ClosureTypes.h:40-52` (THUNK 15-20, PAP 25),
`rts/include/.../Closures.h:22-24` (`$A` pointers then `$B` non-pointers),
and the current `WhereFromOps`/`UnpackClosureOps`/`StackDecodeItbl`/
`Linker`/`Info`/`Thunk`/`Pap`/`IpeRegistry` sources (no new registries,
no entry/forcing/IND chase, explicit stacks, documented JMM ordering).

1. Scope: THUNK full (whereFrom + unpack) for DYNAMIC UNEVALUATED
   thunks only; PAP whereFrom-only; all else LOUDLY refused (named):
   CAF/static thunks (THUNK_STATIC semantics outstanding — pinned
   `Layout` selects 21 from `SMRep.isStatic`; never silently exposed
   as dynamic), BLACKHOLE and INDIRECTION states (no chase; native
   reports IND, a different closure), and all other carriers.
   Pinned no-force kept: `topDmd`/`NoEffect`, no `enter`/`publish`/
   `revertBlackhole`, `payload()` never read, straight-line handlers.
   Gate: `stateAcquire()` == UNEVALUATED (acquire) + non-caf +
   capture classification (§4); BH/IND refuse WITHOUT payload read,
   entry, or chase. Observation captures each `refs()`/`words()`
   array ONCE and copies (lengths from the copies; no TOCTOU);
   same-fiber program order covers visibility; `setEnv` is
   single-threaded pre-share construction (sole runtime caller is
   generated construction code), so concurrent cross-fiber `setEnv`
   is a construction-protocol violation outside the model; freeze
   (`ByteArray`/`HsArray`) is a type-state transition, NOT a JMM
   publication fence, and no cross-thread publication is claimed.
2. Image: canonical per `(Info, ptrs, nonptrs)` in the existing
   `ShapeKey`/`FORWARD`/`BY_OWNER` maps. New integrator-owned
   `StackDecodeItbl.imageForThunk/imageForPap` (kind-checked); struct
   u32s ptrs@0/nptrs@4/type@8/tag@12 with the tag slot 0 reserved for
   non-constructors; key at struct+16; races loser-discarded (existing
   rule). THUNK keyed per canonical code-site Info (bounded:
   `Code.info(label)` returns canonical descriptors). PAP uses ONE
   canonical shared image (mirrors native's single `stg_PAP_info`;
   PAP descriptors are per-value, so per-Info images would leak).
   PAP-vs-bare-FUN needs no distinction here: canonical image +
   generic entry + unpack refusal are lane-independent, so
   `Pap.ofFunction` wrappers and real PAPs observe identically
   (ofFunction-as-25 explicitly TARGET-DEFINED; native bare-FUN
   equivalence unclaimed); VOID-aware lane semantics is an
   explicit later concern.
3. nativeType: THUNK shape rule (15 baseline; 16-20 on exact
   1_0/0_1/2_0/1_1/0_2 match, else 15); PAP always 25.
4. Layout (unpack): capture reps are ERASED to LIFTED/INT at
   `Codegen:1340` and dropped at `Info:218-219`, and `isRef` buckets
   Addr#/vectors into refs — so `refs.length` is NOT a pointer count
   and the runtime CLASSIFIES, never assumes. POINTER slots = refs[]
   entries that are `instanceof Con/Pap/Thunk/MutVar/MVar/TVar/
   HsArray/ByteArray` ONLY, in slot order, into `Array#` (never
   forced); ANYTHING else (Addr, vectors, JDK values, descriptors,
   Weak, HsException, ThreadId, ApStack, RaiseClosure, null) fails
   the WHOLE observation with a named refusal (slot + class).
   Guest-pointer-ness is fail-closed positive; exact-rep threading
   is an explicit later slice. Scalar packing is REAL (pinned
   `TyCon:1866-1888`, `Bind:430-431`, `Layout:484-496`), so
   words[]-as-raw64 requires PROOF: compiler-recorded per-site bit
   (every captured WORD lane full machine-word width) via NEW
   `Info.thunkBlock(..., captureWordsFullWidth)` (integrator;
   default false everywhere else); gate admits word lanes ONLY IF
   (words.length==0) OR (proof true AND captured lengths == Info
   counts), else named REFUSE (unproven/narrow/drift). Zero-word
   refs-only is the runtime-only honest interim (no proof mechanism
   needed); words[] copied as-is with NO narrow-packing claim
   (real packing a later slice). Offsets payload-relative refs-first
   (constructor precedent, not source order): ref slot k -> 8k,
   word slot j -> 8*ptrs+8j; data index = 16+off. THUNK data
   array = [ordinal@0, 0-reserved@8, ptrs×8 ZERO bytes,
   ...nonptrs] (TWO header words: pinned `StgThunkHeader` =
   `StgHeader` + smp, `Closures.h:77-85`; reserved @8 explicitly 0,
   no smp counterpart); numeric base 16+8*ptrs; TOTAL
   8*(2+ptrs+nptrs) bytes asserted. Ptr-slot zeros are explicitly
   NON-ADDRESSES (target-defined padding, never interpreted);
   actual GC refs live ONLY in the returned copied HsArray.
   Constructor single-header path untouched. PAP unpack stays
   REFUSED named (fun is a descriptor, not a closure; native
   includes the fun pointer, so no honest mapping exists). Header
   ordinal: existing identity map.
5. HeapInfo: REUSED record; `constrTag` = -1 documents n/a for
   non-constructors (image tag slot stays 0). Origin (integrator):
   per-value final `caf` flag on Thunk (default false = dynamic),
   set only via NEW public `Thunk.cafThunk(Info[, long[],
   Object[]])` trusted factory (integrator), used at BOTH Codegen
   CAF emission sites (inline + `fillCafsShard`, which allocate
   first and win `putIfAbsent`) and at `Linker.cafCell`;
   BcoOps/MutVar/codegen dynamics keep plain constructors.
   Per-Info metadata always describes the dynamic interpretation,
   and CAF values refuse BEFORE consulting it. Empty env is not a
   discriminator.
   Attach (integrator): THUNK counts live in VALUES, not Info, so
   link-time attach is impossible: LAZY attach on first observation
   under a dedicated lock — validate FIRST (kind THUNK, non-null
   code, canonical self-lookup `info.code.info(info.label)==info`,
   trusted-Code mark, snapshot lengths == Info counts, width proof,
   classification), THEN allocate image + attach, so a first
   malformed value cannot choose a shape; EVERY later observation
   revalidates identically and REFUSES on drift. Trust: minimal
   additive package-private `Code.markTrusted()`, called by
   `Linker.instance` immediately after reflective construction; no
   new global registry, no class-name trust. Hand-built runtime
   Codes stay unmarked (their thunks refuse observation,
   fail-closed). Attach races resolve via lock + recheck
   (attach-once; never replaced). Only an Info that completed the
   attach-once discipline backs an image (repeats reuse; per-value
   descriptors never attach); images/HeapInfo hold addrs+ints only
   (no guest refs in globals); repeated-key-no-growth regressed.
   PAP canonical image + generic entry published lazily on first
   PAP whereFrom under the same lock (`IpeRegistry.publish` is
   idempotent for equal entries: race-safe).
6. IPE: `publishThunkPapIpe` (integrator). THUNK entries from
   descriptor identity: tableName/label = descriptor name.
   PAP entry uses FIXED generic tableName/label `"PAP"`/`"PAP"`
   (one immutable entry per shared image owner — `IpeRegistry`
   refuses differing publishes, so per-value descriptor names would
   conflict; no per-PAP provenance claim). tyDesc/unit/module/src
   empty (explicitly unknown, never invented); `closureDescU32` =
   nativeType. Constructor path unchanged; privacy-distinct-owners
   preserved.
7. Gates (integrator): `WhereFromOps`/`UnpackClosureOps` widen exactly
   per this contract; all existing refusals, miss-before-output order,
   and banks protocol kept. No admission row, handler shape, or
   `Primops.Spec` change.
8. Ownership: writer owns NEW `ThunkPapLayout.java` (pure layout facts:
   `isGuestPointer` classifier, counts, refs-first offsets, header
   words, `dataSizeBytes`/`numericBase`, `widthGateSatisfied`,
   native-type, tag-slot; no RTS state, no forcing) + NEW
   `WhereFromThunkPapCheck.java` + `UnpackThunkPapCheck.java`
   (full-behavior; documented RED until wiring lands; table-backed
   test Code stubs + package-private `Code.markTrusted()` — no prod
   test seam beyond the mark method itself). Required vectors:
   exact header offsets + zero slots + total size; Addr/vector
   classification/refusal; CAF vs dynamic-empty; U/BH/IND no-entry
   canary; bare-fun vs real/VOID PAP; two PAP descriptor names +
   first-lookup race; unregistered/unmarked/mismatch refusal with
   zero allocation; malformed-first-value no-choose; repeated-key
   no growth; independent snapshot ownership.
   Integrator owns image entries, lazy attach, publish, gate
   widening, `caf` flag + `cafThunk` factory + both Codegen CAF
   emission sites + `Linker.cafCell`, `Info.thunkBlock` proof bit +
   Codegen per-site proof computation, `Code.markTrusted()` +
   `Linker.instance` call (all existing files). Milestone: helper +
   checks delivered (pure legs green standalone); integrator wires
   in one leased batch -> checks green; then Haskell-level
   acceptance prep.
9. NOT claimed: source registration completion, PAP unpack, IND/
   BLACKHOLE observation, THUNK_STATIC header/extent, narrow-capture
   packing differential, Addr/vector placement, exact-rep threading,
   VOID lane semantics, ofFunction native FUN-equivalence, native
   differential arms (future), per-PAP provenance (generic shared
   entry), or cross-fiber construction races (protocol violation,
   outside the model).
WHEREFROM-TYPED-4/4 2026-10-16: Root matrix PASS, heavy FREE. Native O0/O1 + JVM O1 3/3 od0smqcs (35.686s, RSS1158840320B) + JVM O0 1/1 kk_d7eiu (29.794s, RSS1110736896B). All exact 13B/empty/0, stable, no skips; 7 typed-semantic predicates, zero pointer/padding compares; source 87ac1d1b @ f5ef2232, prefix c38. Staged out/wherefrom-bound-20261016/typed-4-4/ (2 jars + 2 natives + 8 bins + 2 outcomes + bindings + fact manifest + PROVENANCE, SHA-manifested); qr image-RED + fjvi type-RED (0.733s rigid-State#s failing-first, one-line RealWorld fix f5ef2232) preserved at parent dir. README QUALIFIED. Conditional scope does NOT prove native HIT (separate author23 HIT fixture active). Metadata wiring takes next heavy slot only when genuinely ready (thunkpap author still active). Writers 4/6 (SELF + Root + thunkpap + wherefrom-hit); heavy FREE. No push.
WHEREFROM-HIT-4/4 2026-10-16: Root matrix PASS, heavy FREE. Native O0/O1 (-finfo-table-map) + JVM O1 3/3 7f_vyqce (36.974s, RSS1096613888B) + JVM O0 1/1 k6cp3lit (37.340s, RSS1117323264B). All exact 17B/empty/0, stable, no skips; 7 HIT-required predicates (flags 1, 4 Just typed decodes, raw/wrapper equality); source 8f472fa5 @ 15e1f17e, prefix c38. Staged out/wherefrom-hit-bound-20261016/ (2 jars + 2 natives + 8 bins + 2 outcomes + bindings + fact manifest + PROVENANCE, SHA-manifested). README QUALIFIED. Closes named native/JVM constructor HIT + typed decode; public wrapper/non-Con/full-heap unearned. STM prep intaken 3a9cf858 (mirror 2069B, 52B marker, all legs OWED) — ready slice for next window unless metadata batch lands first. Writers 4/6 (SELF + Root + thunkpap + narrowcas; stm/hit authors terminal-retained); heavy FREE. No push.
CHECKPOINT 2026-10-16 (CLI cap ~17:26UTC; tip be573cc7; no heavy live): STM rollback fix intaken be573cc7 (mirror 2187B, src 27538120/test 500bedb3) — ready for Root ONE 4-case fail-fast job (nativeO0/O1+JVMO1+O0-opt-in), window transferred. In-flight: thunkpap-impl (helper+checks vs final contract §1-9 + 5 queued deltas; WT .../subagent-v2-...-01a14593-c53b-75c0-8ffe-45524e826914) and narrowcas-prep (owned copies+harness; WT .../subagent-v2-...-01a145a2-69f4-7013-b926-94f913a4d9ec) — intake on delivery, then (a) narrowcas window, (b) metadata wiring batch (heavy: images/attach/publish/gates/cafThunk/thunkBlock/markTrusted + Codegen CAF/proof sites) -> checks green -> Haskell acceptance prep. Qualified this round: compact/unpack/lone-delay/compact-graph/wherefrom-typed/wherefrom-HIT 4/4 each (out/*-bound-20261016, 216 SHA lines); wherefrom REDs preserved. Master f25bc266 (future Goals0029/0030 + BUILD policy doc-only) preserved for integration, NOT activated. Operator staging + user WIP intact; no push. Fresh session resumes from this goal tail + commits; no new framework.
STM-4/4 2026-10-16: Root ONE fail-fast job PASS (native O0/O1 + JVM O1 + O0-opt-in ordered), 4/4 ryg3ol8a, 60.192s, RSS1087700992B. All exact 52B/empty/0, stable, no skips; pristine-pre-read rollback asserted; source 27538120 @ be573cc7, prefix c38. Staged out/stm-bound-20261016/ (2 jars + 2 natives + 8 bins + outcome + unittest + bindings + fact manifest + PROVENANCE, SHA-manifested). README QUALIFIED. No contention/wakeup/catch/full-STM claim. Narrow-CAS prep intaken 556f737d (copies identical, 274B DERIVED-UNVERIFIED, all legs OWED) — ready slice for next window. Writers 3/6 (SELF + Root + thunkpap; stm/narrowcas/hit terminal-retained); heavy FREE. No push.
THUNKPAP-INTAKE 2026-10-16: helper + checks intaken ed1370cc (ThunkPapLayout 383 + WhereFrom 1160 + Unpack 910 lines; all 5 RO deltas + frozen seams cafThunk/thunkBlock/markTrusted targeted; integrator one-sentence JMM doc fix; Category:none trailer per hook). Behavior legs COMPILE-RED until wiring batch. NEXT: integrator wiring (heavy batch when admitted): Thunk.caf+cafThunk, Info.thunkBlock+proof, Code.markTrusted+Linker.instance call, StackDecodeItbl imageForThunk/imageForPap, lazy attach+publish+gate widening, Codegen CAF emit (2 sites) + per-site proof computation; then checks green + Haskell acceptance prep. No push.
CHECKPOINT2 2026-10-16 (CLI cap ~17:26:27Z; tip 59f087be; no heavy live): D/R/T demo lanes reconciled to docs/demo-source-to-jar.md + out/source-to-jar-demo-20261016 (D: scripts/jvm_unknown_java25_ghc.py + test_demo_cli.py 6/6; R: scripts/demo_bootlib_index.py + 12/12; T: test_source_to_jar_demo.py 11 legs + fixtures; shared ghc_jvm.py/Makefile/sandbox/Reexec integrator-owned; Luna retains pruning helper/tests/step3). Setup = prepared-tree prepare-demo-stage DEMO_SNAPSHOT_FROM=<accepted-snapshot> + install-demo PREFIX=<outside-checkout> (doc-recorded; absolute-Python probe fixed 1cea321d). Installed demo AVAILABLE at /tmp/jvm-ghc-null-install-c38b9b13 (current qual prefix; clock/store/prune prefixes also present; present-not-re-executed). Remaining behavior beyond policy-blocked screenshot (PTY terminal.log is the record): NONE — leg 06 outer-mechanism carried green, no re-qual needed, aff21248 stands. Narrow-CAS frozen for Root ONE fail-fast batch (owned copies + test + protected originals + c38/helpers); thunkpap intaken ed1370cc (wiring batch next when admitted). Writers 2/6 (SELF + Root; all authors terminal-retained). Operator staging + user WIP intact; master f25bc266 preserved-not-activated; no push.
NARROW-CAS-4/4 2026-10-16: Root ONE fail-fast job PASS (native O0/O1 first, then JVM O1 + O0-opt-in ordered), 4/4 r60bbdzw, 103.637s, RSS1158086656B. All exact 274B/empty/0, stable, no skips/incomplete; native legs confirmed the hand-derived constant byte-for-byte (promoted DERIVED-UNVERIFIED -> OBSERVED); sources cmp-identical owned+protected (df4d0363/60183f6e @ 556f737d), 12 retained artifacts, prefix c38. Staged out/narrow-cas-bound-20261016/ (both modules + 2 jars + 2 natives + 8 bins + outcome + unittest + bindings + fact manifest 78358bab + PROVENANCE, SHA-manifested). README QUALIFIED. No contention/ordering-stress/full-atomics claim. Writers 2/6 (SELF + Root; ALL authors terminal-retained); heavy FREE. No push.
FINAL-IDLE 2026-10-16 (CLI end before 17:26:27Z cap): all staged + committed, no heavy live, no in-flight authors, tree stable. Qualified this session: clock/timer/store/sched/wakeup (prior) + compact/unpack/lone-delay/compact-graph/wherefrom-typed/wherefrom-HIT/STM/narrow-CAS 4/4 each; wherefrom REDs preserved; D/R/T demo reconciled (screenshot policy-blocked, transcript stands). NEXT SESSION: integrator Thunk/PAP metadata wiring batch (contract §1-9 final in-goal; helper+checks intaken ed1370cc COMPILE-RED; worklist in THUNKPAP-INTAKE line) under fresh heavy admission, then checks green + Haskell acceptance prep; Luna pruning ownership + user WIP + master f25bc266 preserved. Resume from goal tail + tip. No push.
THUNKPAP-WIRING-START 2026-10-16: integrator wiring batch started (sole owner: Thunk/Info/Code/Linker/StackDecodeItbl/Ipe/gates/Codegen + source-word proof). Frozen seams confirmed vs checks: Thunk.cafThunk(Info[,long[],Object[]]), Info.thunkBlock(Code,int,String,wa,ra,ws,rs,proof), Code.markTrusted() instance; checks touch only these + primop entries + canonicalKey (imageFor/publish placement mine). Compat findings: CompilerAbiCheck THUNK fill 30B derived-bound needs re-proof on thunkBlock widening (bound stays FUNCTION-driven 33); UnpackClosureCheck thunk leg needle "non-constructor" must move to trust refusal (NeverEntered.info throws -> gate must catch-and-refuse, still RED-guarded); WhereFromCheck linkHolder leg stays REFUSED via trust gate. thunk-obs-prep worker dispatched (isolated WT, NEW test_packaged_haskell_thunk_observation.py + thunk-observation/ only, no heavy/recursion; author22 Java retained, paths verified absent/unowned). Writers 3/6 (SELF + Root + obs-prep). No push.
COMPACT-AUTOGROW-RO 2026-10-16: Root gap (executeBuild capacity REFUSED, no auto-grow unlike CNF allocateForCompact) under Root retained RO review (compact family + pinned alloc semantics, read-only, no writer). Reconciled: /70 compact-repair followup (01a14313-809f, BlockOps/MANAGED arm) + /81 continuation (01a14337-0adb, H1/M3/M4 + region gap, BlockCheck 257/Fam 75/45) both TERMINAL-INTAKEN retained; NO active writer on any Compact* file; my wiring files disjoint; obs-prep disjoint. Future auto-growth lane (if RO contract allows) goes to retained /81 lineage, isolated, after RO facts. Not blocking wiring/acceptance. No push.
COMPACT-AUTOGROW-DISPATCH 2026-10-16: /81-lineage compact writer dispatched (isolated WT, NEW test_packaged_haskell_compact_autogrow.py + compact-autogrow/ only, no heavy/recursion; paths verified absent/unowned; owns lane through fixes). Prep-only vs RO discriminators (Chain166 fits 499 usable, Chain167/200 need 8192, Wide frag 125->8192/126th->12288, native 104B/24B-derived); failing-first vs current REFUSED; native-first repro in Root window; family impl follows final RO contract. Disjoint from Thunk/PAP + obs-prep. Writers 4/6 (SELF + Root + obs-prep + compact-prep). No push.
CARRIER22-LOAN 2026-10-16: explicit ownership loan to retained thunkpap author22 lineage (fresh isolated writer, owns lane through fixes): ONLY jvm/rts/src/ghcjvm/rts/{Thunk.java,Info.java,Code.java} — additive caf flag + cafThunk(Info[,long[],Object[]]) preserving ctors; default-false captureWordsFullWidth + frozen thunkBlock(Code,int,String,wa,ra,ws,rs,boolean); package-private markTrusted + query, no registry. API agreed/targeted by its own checks (1160+910). DENIED: Linker/StackDecode/Ipe/gates/Codegen/Spec/manifests/oracles/checks/helper edits. Integrator reverted own Code.java hunk before loan; no concurrent edits to loaned3; retains Codegen proof/emission + CAF2sites, Linker.cafCell/trustcall, images/lazyattach/publish/gates, shared checks. Source-only worker, no heavy; one assembled focused batch after intake. Writers 5/6 (SELF + Root + obs-prep + compact-prep + carrier22). No push.
COMPACT-AUTOGROW-ADOPTED 2026-10-16 (decision, integrator-adopted; Root RO read-only finished, no edits/runs): storage-only per-group {allocatorWords,freeWordOffset} + nursery index; first cursor 13 words (104B), appended cursor 3 (24B). Placement ports Cmm25-33/CNF443-527 exactly: fast nursery fit; slow persists cursor, skips nurseries unable fit 7 words, preserves native retry; else later-group search free<252*512 && free+size<=groupCapacity; final append max(autoBlockW*8,roundUp(sizeW*8+24)) UNCLAMPED, autosize unchanged; reuse Accounting.autoAppend359-370 totals. Explicit resize still appends + changes autosize, nursery unchanged. Placement moves Build399 POSTORDER -> Visit after validation BEFORE children (Cmm242-267 parent-first). Real byte[] reserve outside monitors, revalidate + atomic commit; no storage->region lock inversion. Fix CompactRegion.append81-86 counters-before-publish (throwing work first, then nonthrowing stores under lock). Committed growth/cursors persist after later faults (no copy transaction); keep target rollback of unpublished members/owneredges/logical usedWords, physical holes distinguished; reserve failure leaves request unpublished, prior growth persists. Routine fullcapacity grows; real resource/overflow failures honest; NO raised caps. Pending refs session fields across resume; keep STEP_QUANTUM/MAX_TOTAL_STEPS/budgets; sync drain is not yield proof. Same copy caller-serialized; concurrent explicit resize keeps append semantics, no stale autosize overwrite. BlockOps graphwalk/import refusals unchanged. CompactGraphCheck421-436 old refusal: preserve parentRED/source, explicitly revise requested-behavior regression (behavior change, not weakening). Chain166/167/200 + Wide125/126 native-first probes discriminate. No push.
COMPACT-IMPL-DISPATCH 2026-10-16: /81-lineage impl worker dispatched (isolated WT, owns CompactGraphStorage/CompactCopySession/CompactRegion/CompactRegionOps + CompactGraphCheck421-436 revision + NEW Java checks only; Accounting/Resume excluded unless worker stops+reports coordinated need; denies compiler/Loader/Thunk/Spec/manifests/oracles/e2e paths). Source-only, no heavy/recursion; failing-first structured for coordinator verification (new checks runnable vs parent at intake; e2e failing-first via prep lane in Root window). Keeps lane through fixes. Writers 6/6 FULL (SELF + Root + obs-prep + compact-prep + carrier22 + compact-impl). One assembled focused batch after intakes. No push.
OBSPREP-INTAKE 2026-10-16: thunk-observation e2e intaken uncommitted (copies byte-identical d23afb68/6b74b9c3/ef3db837, 442/230/182 lines, py_compile OK): test_packaged_haskell_thunk_observation.py + thunk-observation/{Main.hs,README.md}. NOINLINE-opaque dynamic thunks (1,1)/(0,2) + CAF + PAP/fun-value legs; native-differential scoped to shared props, PAP target-defined. All legs OWED until wiring batch + Root matrix. Worker terminal-retained. No push.
COMPACT-PREP-INTAKE 2026-10-16: compact-autogrow e2e intaken uncommitted (copies byte-identical 6532d146/4de0c072/90145d46, 361/193/253 lines, py_compile OK): test + Main.hs (Chain/Wide own-line/as-pattern/NOINLINE/State#) + README (pinned rows, 20B marker). Chain166 fits/167+200 grow/Wide125-126 frag per RO discriminators. OWED until impl + Root native-first repro. Worker terminal-retained. No push.
RO-RUNTIME-FIXES 2026-10-16: HIGH publish-before-attach (IPE publish precedes volatile heapInfo release under THUNKPAP_LOCK; failed publish leaves no shortcut, retry reuses image) + MED trust-before-lookup (volatile isTrusted before virtual info(); catch narrowed to RuntimeException, Errors propagate) applied to StackDecodeItbl; old unpack thunk leg needle moves to "unmarked" with NeverEntered throw as zero-invocation tripwire; explicit counter-canary leg added to WhereFromCheck. Runtime files rebound for re-review; Codegen continues concurrently. No push.
PUBCHECK-NARROW-DISPATCH 2026-10-16: roster reconciled 4/6 active (SELF + Root + compact-impl + pubcheck; obs-prep/compact-prep/carrier22 terminal-retained). Kept integrator WhereFromCheck +98 (trust-order canary + publish-failure legs, forwardRetains seam consumed); removed unconsumed usesWeakOrdinals seam. Carrier22/3 lineage worker dispatched (isolated WT, ONLY NEW ThunkPapPublicationCheck.java, retention-lifetime coverage only, no prod/other-test edits, no new seams, source-only no heavy/recursion, RED/unverified until assembled). Integrator keeps needle updates, cache delta, Codegen. Fresh review bound: cache delta + new Codegen only. No push.
WFCHECK-FIXES 2026-10-16: wired trustOrderLeg + publishFailureLeg into WhereFromCheck main (were dead code); surrogate fixture rebuilt as explicit (char)0xD800 lone high surrogate (literal had normalized to valid U+10000). Both discriminate as ordered. No push.
RO-MED-PREVALIDATE 2026-10-16: name prevalidation (null + encodeCString) before image registration in attachThunkInfo; hostile retries register zero images; retry comment corrected (re-materialize, no reuse claim); surrogate leg relabeled malformed-metadata/zero-image rejection (not publish-order proof); bank canaries widened to whole-array snapshots in both legs. No push.
COMPACT-IMPL-INTAKE 2026-10-16: impl intaken uncommitted (byte-identical copies): CompactGraphStorage +236/-29 (allocateForCompact analog, 13/3 cursors, 7-word slow skip, 252*512 limit), CompactCopySession +30 (Visit pre-order placement), CompactRegion +35 (append publish-order fix), CompactGraphCheck 421-436 explicit revision (parent-RED chain300 reproducer preserved, growth + thunk-rollback + resize legs), NEW CompactAutoGrowCheck + CompactAutoGrowStructureCheck. Accounting/Resume untouched (no coordinated need). Worker terminal-retained. RED-unverified until assembled batch. No push.
PUBCHECK-INTAKE 2026-10-16: ThunkPapPublicationCheck.java intaken uncommitted (c4683335, 236 lines, 15 cases): release-Code/Info/guest clear legs + live-Info stability control via bounded GC pattern. Worker terminal-retained. RED-unverified until assembled batch. No push.
COMPACT-PREP-READY 2026-10-16: prep HOLDs byte-identical in owned WT ...01a145c6 and integrator tree (6532d146/4de0c072/90145d46; 4 test fns; py_compile OK). Root window (failfast nativeO0/O1 then current-prefix JVMO1, genuine capacity RED, no O0-JVM after RED) CLEARED to run from either location; helpers/driver exact-bound main/c38. Heavy ordering: Root window FIRST; integrator assembled batch claims lease only after Root release (no overlap, one heavy globally). No push.
COMPACT-PARENT-WINDOW 2026-10-16: Root39758 TERMINAL1 28.3s (ROOT-ACTIVE17:54:19Z -> FREE17:55:31Z). Native O0+O1 BOTH PASS exact20B/empty/0 (header/growth/frag expectations confirmed, evidence carries while source unchanged). Current-prefix JVM O1 COMPILE rc4 before runtime => NO capacity-RED claim. Blocker is real Codegen polymorphic-bottom return-geometry refusal ($wfit166Bits patError [lifted] vs caller [int,lifted,lifted,int,int]), not fixture error. Original source4de0c072/test6532d146 + predicates preserved, no case rewrite. Logs retained under /private/tmp/jvm-ghc-compact-autogrow-parent-qual-20261016-6qx9hfvk/. Holds released. Root RO-diagnoses bottom-call check under sole integrator Codegen ownership; no producer change. Integrator batch cleared under fresh admission. No push.
ASSEMBLED-BATCH-GREEN 2026-10-16 (MINE17:57:36Z -> FREE18:02:43Z, memfree37%/disk288G/0ownedJava): strict 4-tree rebuild rc0 after 2 mechanical -Werror fixes (serialVersionUID on ThunkGateRefusal; dropped unused try-segment in pubcheck intake, assertions unchanged). GREEN: WhereFromThunkPapCheck 456, UnpackThunkPapCheck 1121, ThunkPapPublicationCheck 15, WhereFromCheck 60 (2 new legs), UnpackClosureCheck 528, CompactGraphCheck 177, CompactAutoGrowCheck 193, CompactAutoGrowStructureCheck 290, CompactBlockCheck 274 (explicit growth revision mirroring 421-436), CompactBlockAccountingCheck, CompactRegionCheck 84, CompactRegionLifetimeCheck 28, CompilerAbiCheck 4031 (30B bound unchanged, zero churn), WhereFromEmitCheck 32, UnpackClosureEmitCheck 53, HeapClosureEmitCheck 46. Parent-RED proven: both new compact checks compile vs bc2f6a27 classes and RED (chain167 size; groupCount-absent diagnostic). Install c38 untouched. Parent worktree removed. No push.
TAIL-BOTTOM-ADOPTED 2026-10-16 (owner-resolved 2.2 extension, integrator-adopted from Root FINAL patError diagnosis; NOT a blanket skip, contract otherwise unchanged): a tail bare-app call that is EXACT-saturated to a resolved top-level FUNCTION whose defining closure carries dead_end:true, with present concrete result reps on BOTH sides, omits ONLY the impossible normal-return mismatch check (the call never returns; forged return already UNDEFINED per JSTG-V2 342-354, claim trusted PRESENT per defining snapshot 7f0b799e, native Base.hs426-434 throw->raise#). Preserved exactly: scrutinee/non-tail mismatch, args 3586-3592, under/oversaturation, capacities, ordinary Inconsistent, emptyAltsDeadEnd, explicit raise/unwind. Reader already gates dead_end to literal true + exact 2.2-draft; no Doc version/schema/producer change; no oracle edits. Spec 315-327 clarified to name this exception. Checks (NEW file, /81 lineage): unchanged compact 5-result context, throwing partial fn unboxed-tuple caught-outside + normal branch, missing-claim/mismatch/saturation/emptyalts/capacity negatives. Root native proof carries. No push.
TAIL-BOTTOM-WIRING 2026-10-16: integrator Admission fix applied (callResult gains tailCall; tail arm true / scrutinee arm false; exemption requires resolved FUNCTION + exact saturation + deadEnd + concrete both; ordinary Inconsistent text/behavior otherwise byte-identical) + spec 315-327 clarified. Test worker (/81 lineage, isolated WT, ONLY NEW DeadEndTailCallCheck.java, source-only no heavy/recursion) dispatched while integrator owns wiring. CompactBlockCheck adds-leg revision stands (numbers verified GREEN 274; for-loop masking concern closed by strict fail-fast rerun in next batch). Writers 3/6 (SELF + Root + tailbottom-test). No push.
PARENT-EVIDENCE-STAGED 2026-10-16: out/compact-autogrow-parent-20261016/ staged (20 files + manifest): Main.hs 4de0c072, test 6532d146, README 90145d46, outcome 03e943d8, bindings 87efc326 (verified), before/after, unittest log, native O0/O1 binaries (19103d1a/55433605) + exact20B/empty stdout/stderr, JVM-O1 compile command/env/stderr/stdout + JAR ABSENT marker (d3defaac), PROVENANCE.txt (native 2/2 PASS, JVM compile-blocked, NOT capacity RED). No rerun. Admission/spec/goal RO source-green, no findings. Next: tailbottom intake -> focused compiler qual + refreshed separate install -> bindings -> Root JVM-O1/O0 window (native2 inherited) -> thunk/PAP qual. Frontend 830f1a5c/207 docs unchanged. No push.
THUNK-RED-STAGED 2026-10-16: out/thunk-observation-native-red-20261016/ staged (15 files + manifest): Main.hs 6b74b9c3, test d23afb68, README ef3db837, outcome, bindings c1d8ac26 (verified), before/after, unittest log, native-O0 binary cb4a5220 + empty/174B stdout/stderr (desc-t1 ErrorCall Main.hs:131:32), compile/run command + status, PROVENANCE (observed failure, cause hypothesis, invariant stands). No rerun. No push.
TAILBOTTOM-INTAKE 2026-10-16: DeadEndTailCallCheck.java intaken uncommitted (81a70253, 422 lines, 16 cases; admitBind-driven JSTG shapes, exact-message negatives; worker noted goal/spec lines absent at its base, pinned from brief per case). Worker terminal-retained. obs-diag phase-1 running concurrently (source-only). Writers 4/6 (SELF + Root + obs-diag; tailbottom terminal). No push.
TAIL-E2E-DISPATCH 2026-10-16: tailbottom lineage retained for runtime-evidence e2e (isolated WT, ONLY NEW test_packaged_haskell_partial_tail_throw.py + partial-tail-throw/{Main.hs,README.md}, source-only no heavy/recursion; paths verified absent). Minimal NOINLINE partial worker, unboxed tuple, normal+empty inputs, caught-outside; unit check's tupleThrowerPositive explicitly NOT runtime evidence (LitE0, no handler/run) and not claimed as such. Compiler oracle unchanged. Writers 5/6 (SELF + Root + obs-diag + tail-e2e; tailbottom-test terminal). No push.
TAILBOTTOM-QUAL-INSTALL 2026-10-16 (MINE18:15:51Z -> FREE18:18:17Z): strict rebuild rc0; DeadEndTailCallCheck 16/16 + full set strict rc0 (RTS 12 + compiler 5, explicit per-check RCs, masking concern closed; no further repeats owed). Refreshed separate install /tmp/jvm-ghc-null-install-a7f0f161-wiring (rts 367e495cc8f88bb2, compiler a0eda0e95acada42, frontend 830f1a5c byte-identical-carried NOT rebuilt, bootlib receipt carried, driver smoke rc0, provenance amended with refresh record). c38 untouched. Root JVM-O1/O0 window (unchanged compact, native2 inherited) next, then thunk/PAP qual. tail-e2e + obs-diag source-only running. Writers 5/6 (SELF + Root + obs-diag + tail-e2e; tailbottom-test terminal). No push.
TAIL-E2E-INTAKE 2026-10-16: partial-tail-throw e2e intaken uncommitted (c76a1861/1f4d5228/45e26d06, 200/27/75 lines, py_compile OK): NOINLINE partial pair over unboxed tuple + tail-bottom caller + try/evaluate-outside; normal 41042 + catchable-empty legs. Geometry verified: exemption exercised via GHC-inserted patError bottom tails in the partial match (same shape as $wfit166Bits); caller scrutinee reps match so no scrutinee refusal. All legs OWED (refreshed install + Root window). Worker terminal-retained. Writers 4/6 (SELF + Root + obs-diag). No push.
COMMIT-SLICES 2026-10-16: 8 explicit-path commits on standing authorization (f77bdc91 wiring, ded23ad3 pubcheck, fae8acb1 compact, 5d8f1dfc tailbottom, 3135298f/3de9bcc7/2a4b7757 e2e preps, + this goal record): operator staging b9322623/38b871c2 preserved staged, unrelated WIP untouched, no push, no attribution. out/ evidence stays worktree-ignored per convention. No push.
OBS-DIAG-PHASE1 2026-10-16: obs lineage phase-1 delivered terminal (source-only, no edits): native O0 chain measured f1==1 + f2==1 (both whereFrom HIT) then d1 != 19 fired desc-t1 — entry exists, closure_desc differs; exact shape still hypothesis pending dump run. Phase 2 (coordinator dump under lease after JVM2 window, then same-lineage fixture correction) queued. Workers 3/6 (SELF + Root; all authors terminal). No push.
JVM2-RUNTIME-RED 2026-10-16: Root80774 TERMINAL1 47.5s (compile0: tail-bottom fix works; runtime1: empty stdout, ErrorCall a:fit166-size Main.hs158, expected 4096 unheld, actual size unprinted, cause unestablished; O0 NOT RUN). Stable inputs, no skips. Heavy FREE18:20:25Z. Original JAR/source/assertions/native2 preserved; no growth-qualified claim. Roster reconciled 2/6 active (SELF + Root; ALL authors terminal-retained). Compact-impl lineage reactivated for static diagnosis + owned-path fix; prep diagnostic fixture held until size proven needed; 4096/native oracle not weakened (Java 193/290 are not Haskell geometry). No push.
COMPACT-DIAG-DISPATCH 2026-10-16: /81 compact-impl lineage reactivated (isolated WT, owned Compact* 4 + owned checks only; static diagnosis via retained JAR javap + outcome + fixture; NO execution/builds; Codegen-handoff protocol if fix outside owned paths; 4096/native oracle untouchable). Prep diagnostic fixture held until size proven needed. Writers 3/6 (SELF + Root + compact-diag). Prefix/fixture/test/helpers held for Root. No push.
OBS-DUMP-MID 2026-10-16: lease MINE 18:22:15Z; retained Main.hs 6b74b9c3 in /tmp/obs-dump-20261016. Step0 flags all present. Step1 O0 STG: t2 local (mkT2 i w), t1 local (mkT1 i box-local t1_shared_sat) -- box NOT floated at O0 (measured; float hypothesis dead at O0). O1 STG: t1/t2 local but box INLINED into t1 body ($wmkBox; t1 free vars {i} only) -- O1 shape differs from O0 (measured). Step2 asm O0 headers: t2 type 20, t1 type 17, box type 15; mkT1(FUN) 14; caf 21. Root RO fact: pinned ClosureTypes.hs has THUNK15/THUNK_1_1=19/THUNK_0_2=20/THUNK_STATIC21/PAP25 -- mapping itself valid per source (t2=20 consistent; t1=17 vs expected 19 now the observed-shape question). No push.
COMPACT-JVM2-DIAGNOSIS 2026-10-16: fresh-runtime RED manifest sealed .../dike84yu/source-tool-profile-bindings.json SHA52c37739 (2 artifacts; stage later, not a run gate). Root RO supports End hypothesis (Codegen.allocate6654-6673 fresh C0 +2W; (166*3)+2=500 vs 499; pinned DataCon.hs324-329 nullary reuse) with coordinator-owned fix proposal: reuse existing constructor-kind statics / Linker.nullaryValue for admitted boxed nullary ConE/ConRhs, no allocation charge; handbuilt dynamic C0 unchanged; no new Info/registry. compact-diag steered to confirm-or-refute + STOP (no implementation). No push.
OBS-RESOLVED 2026-10-16: d1=17 MEASURED (debug print); d2==20 check PASSED (dbg2 died later at ptrs-t1 L135, so ptrs1/=1 i.e. 0). Root enum: 17=THUNK_0_1. Root cause (measured, all 3 levels agree): single-use box FOLATED-INTO t1's body (source sibling L117 -> STG-final nested t1_shared_sat inside t1) so t1 free vars = {i} = genuine (0,1); tag17/asm/runtime/unpack all consistent. Fixture (1,1)/19 was DERIVED-UNVERIFIED source-shape assumption. Fix per Root: retained author corrects fixture/claims directly (genuine (1,1) via outside use, OR narrow Haskell arm to measured (0,1)+(0,2) + label lost coverage; preserve RED; no IND; no oracle edits). Lease released FREE. compact-diag terminal-CONFIRMED (End hypothesis; no edits). Root compact RO complete: adopt Linker constructor-slot reuse. No push.
OBS-PHASE2-DISPATCH 2026-10-16: retained obs lineage reactivated (isolated WT, 3 prep files only, source-only no runs). Full measured context delivered (d1=17 printed, d2==20 + ptrs1==0 inferences, float-in mechanism, O1 same-shapes). Root-authorized smallest-runnable correction: genuine (1,1) via outside use OR narrow to measured (0,1)+(0,2) + label lost coverage; print-all diagnostic before predicates; RED immutable; no IND/oracle edits. Writers 3/6 (SELF + Root + obs-phase2; compact-diag terminal). No push.
TAILTHROW-PREQUAL f63b454a 2026-10-16: integrator-mechanical (tail-e2e author retained for qual follow-ups): import (+#) fix + PatternMatchFail narrowing (SomeException gone, 5 sites) + scrutinee wording in fixture/mirror/README; MIRROR-IDENTICAL, py-ok, semantics/41042/13B preserved, no passes claimed. Operator staging + unrelated WIP untouched. Lease FREE confirmed (released 18:27:41Z, before Root controller prep). No push.
OBS-PHASE2-INTAKEN 2026-10-16: option (a) correction intaken (retained obs lineage, 3 files only, no other WT diffs): trailing strict box/=42 guard after observation in shared+jvmAdmit + lazy print-all diag/deny on all failure arms; all 19/20/ptrs/size expectations kept; RED-UNVERIFIED. Verified: py-ok, MIRROR-IDENTICAL via import (14481B; naive-regex diff was escape artifact only), guard in-scope + sequenced, t1/t2 never forced, success bytes unchanged. Manifest ground truth for nullary seam: End con id exactly {entity,module,name,ns,unit} => K1==K2 (ConE key == worker-derived key, one carrier); statics 69 with ZERO constructor-kind (post-fix delta visible); static_defs has 0-arg End. reallyUnsafePtrEquality# IS implemented => canonical identity semantically observable (option B justified). Writers 2/6 (SELF + Root; obs-phase2 terminal). No push.
OBS-READY-FOR-NATIVE 2026-10-16: intaken 085c5991 (fixture 8f6a3474 / test 673f0973 / README 485e9986); mirror-verified via import. Root may run native-first batch on unchanged 367e/a0ed install; integrator claims nothing (nullary implementation is source-only until Root releases; no .build/prefix writes). Tail f2e83e84 staging deferred after implementation per Root. No push.
NULLARY-STATIC-REUSE-ADOPTED 2026-10-16 (integrator decision, Root RO constraints adopted; model reports not decisions): reuse existing Linker constructor slot for admitted boxed nullary ConE/ConRhs/tagToEnum; no new Info/registry/API/global map. (1) Codegen.allocate choke point: guard con!=null + repArity==0 + args empty + fieldReps non-null empty + unboxed==null => emit constructor-kind statics load keyed by conId.key() (== conKeyOfWorker rendering: manifest proves 5-field ids + canonical render => K1==K2, one carrier incl. worker-var path), no allocation, no charge. Malformed input falls through to existing path unchanged. staticVal arm unchanged. (2) Linker.buildStatic: 0-arg plans alias nullaryValue(conKey) (StaticPlan carries conKey from firstVisit; same conKey firstVisit validated); staticValues/slots/fill otherwise unchanged. Justified: reallyUnsafePtrEquality# implemented => identity observable; construction shape identical (Con.make(info,[],[]) === nullaryValue shape). (3) Linker.staticsSnapshot: include nullary.values() as linker-owned semantic roots; doc contract updated; WeakTrace strong-seeding (677-679) unchanged. Non-goals: no Admission change (constructor kind unconditional in plan); no manifest schema change; hand dynamic C0 unchanged (guestStatic false => copied+charged 2W). Checks: new NullaryStaticSlotCheck (linker-level identity/alias/cross-module/bit/roots legs); Chain166=4096 re-qual as no-charge/elision end-to-end proof; CompilerAbiCheck delta derived at run. Residual: none known. No push.
OBS-O1-RED 2026-10-16: corrected 085c5991 native O0 PASS 12B (guard pins O0: t1 genuine (1,1), first native green); native O1 runtime1 vector f1=1 d1=17 p1sz=0 f2=1 d2=20 p2sz=0 bx=42 (t1 still (0,1) at O1; guard insufficient there). JVM unrun (failfast). Heavy FREE 18:37:04Z. No 19-claim until measured. Plan: fresh O1 STG dump of corrected fixture (measured proof) + retained-author phase3 (more opacity vs per-opt scope, no blind loosening). Nullary source-complete unbuilt (Codegen arm + Linker alias/roots + NullaryStaticSlotCheck); batch next under same claim. No push.
NULLARY-BATCH-GREEN 2026-10-16: 04b4a06c committed (279+/9-, Goal-0005-Category none w/ reason). 24 suites TRUE rc0: new NullaryStaticSlotCheck 19 (incl 5 white-box slot legs after RO; stub-callback refused by loader allowlist as designed, reflection used, no prod seam), 22 adjacent (Unpack528/WhereFrom60/ThunkPap456+1121+15/Compact177+193+290+274+region84+28/HeapSize104/Self/WeakTaker/Weak227/XsFill8/ABI4031/HeapEmit46/BlockEmit114/BlockFam75/RegionFam45), MixedUnit 27 w/ fixtures. Earlier 23-"pass" INVALID (tail-rc bug); rerun clean. Parent-RED rc1 proven (nul entries). Install /tmp/jvm-ghc-null-install-04b4a06c-nullary rts d2208cf4/compiler 9bab343a + refresh record (recorded 18:47:38Z). Ready for compact JVM3 + tail-JVM requal (compiler changed). Lease FREE. obs-phase3 running (O1 STG proof + ByteArray route sent). Staging (tail f2e83e84/compact 52c37739/obs db690b7c) still deferred. No push.
STAGED-3-WINDOWS 2026-10-16: out/partial-tail-throw-qual-20261016 (21 files, ALL4 PASS f2e83e84), out/compact-autogrow-jvm2-red-20261016 (13 files, fit166 RED 52c37739), out/thunk-observation-corrected-o1-red-20261016 (18 files, O0-PASS/O1-RED db690b7c); all tree-copies cmp-identical to bound hashes. Commit + tail-README qualified-scope marking deferred until Root compact/tail window releases (held inputs untouched). obs-phase3 running disjoint. No push.
COMPACT-JVM3-GREEN 2026-10-16: Root45371 TERMINAL0 compact JVM O1/O0 BOTH PASS exact20B/empty/0 (71.52s, RSS 1130446848, stable, no skips) on nullary prefix d2208cf4/9bab343a; + carried native2 => 4/4 compact autogrow. All 18 boundary/fragmentation/member/len/sum predicates pass; End static reuse proven on actual Haskell geometry (Chain166 stays 4096). Prior patError-compile-RED + fit166-runtime-RED retained. Tail JVM2 LIVE same window (holds remain, no rerun). Staging after fact manifests. Extension qualification earned; new primop names 0. No push.
WINDOW-COMPLETE-BOOKKEEPING 2026-10-16: Root nullary window COMPLETE, FREE 18:53:48Z. Compact JVM O1/O0 PASS (71.52s) + native2 => 4/4 (binding 88b62429, staged out/compact-autogrow-jvm3-qual-20261016 15 files). Tail JVM O1/O0 PASS (71.34s, RSS 1150861312) + native2 => 4/4 (binding follows; staged on arrival). READMEs marked QUALIFIED 4/4 (tail + compact; obs untouched, phase3 owns). Two functional extensions qualified (compact auto-growth on real geometry; tail-bottom unwind incl. nullary requal); new primop names 0; no full-family claim; no more reruns on unchanged inputs. obs-phase3 running disjoint. No push.

## Scope revision 2026-10-19 (UNKNOWN EXACT VV lowering; no criteria change)

Adopt scoped UNKNOWN EXACT VV lowering under accepted ADR0018 §1 (the
count rule): a function-valued reference UNKNOWN target applied to
exactly TWO recognized zero-width actuals lowers in Codegen — push the
existing non-tail continuation first, reserve(0,1) with immediate
reserveFailed propagation, push ONE existing marker-only
ApplyFrame.voidFrame for V2, then call the existing
Queue2VoidApply.applyVoids(f,target,1) for V1 and return its status
immediately. The dispatcher applies V2 later through the pushed
marker; no Java loop, no two immediate apply calls. The existing
function-valued CAF admission mirror is included (THUNK static with
two zero-width actuals takes the same shape). Preserved: all mixed
negatives, >=3 all-VOID refusals, known-surplus exclusions,
non-reference refusals, the direct count-2 helper contract and its
fault-before-mutation tests, frame/carrier/op inventory (no new RTS
ABI), async/shutdown/CAF behavior. Rooting: reserve allocates/spills
synchronously with no semantic suspension; on failure the application
is cancelled with the saved continuation explicit; on success the
target/result ride f.r/f.next/PAP/marker frames before the dispatcher
safe point (no unique live Haskell state in Java locals). Native
FIRST tests/e2e/fixtures/void-apply/multi (47 for input 3) and its
oracle stay authoritative; only the previous compiler two-void
refusal expectation is narrowly revised for this added behavior.
Goal0013 stays blocked. Cross-reference: Goal29 applications.
UNCHANGED: criteria, oracles. No push/heavy gate.

## Inventory reconciliation + stale-note supersession (2026-10-20; SOURCE ONLY, UNRUN, no push)

Current-source registry inventory at this tip
(`primops/generated/table.jsonl` SHA
`f7a583e986d4ddf0218d44ddab17ab44ec8fe5809812f1d768b1c5f7afeff21d`):
1521 declaration rows, 1518 distinct external names, 1491
marked implemented. The 1491 split is 735 scalar (non-SIMD
sections) plus 756 concrete `SIMD Vectors` rows; the SIMD
section totals 786 because 30 further rows are generic
templates/already-scalar aliases left unmarked. Do not add
the 756 a second time, do not flip the 30 template flags, and
do not read 1491 as a qualification result.
`primops/implemented-names.txt` (SHA
`1567f0ef9b0bd6e75e90129499812fd5231d001e3cb6807ef93507e111b644c7`,
1491 lines, all distinct) is exactly the marked-true name set.
FP's audit groups the 756 concrete SIMD rows as MEM180,
INTDIV48, ARITH114, FMAMINMAX84, STRUCT150, OFFADDR180, with
compiler+RTS+Loader/claims source plus actual
VecIntegralFamily/Ops/Primops registrations present. The old
~4161 "helper/emitter/spec still owed" and queued-integration
notes are historical and STALE; they are superseded here, not
rewritten. These are source/registration counts only — not
compatibility or differential outcomes.

Qualification holds are unchanged and still owed: exact
UNKNOWN-VV producer lowering; actual Haskell and native+JVM
differentials plus the SelectCheck sweep; the AArch64 NCG
quot/rem carve-out stays an accepted isolated `--jstg-only`
exception, never a native differential PASS. `fdReady`
already carries FdWaitOps/Family code — no duplicate
implementation is dispatched. Retained ownership (checked-out
family WTs, Goal29 compiled SIMD) is delivered source awaiting
qualification, not active implementation. Narrow CAS8/16,
Addr typed atomics, BCO/compact, listThreads, catchSTM, and
inspection need concrete representation/owner/lifetime
controls, some owner-held; they are not declared blocked from
stale notes, and no new owner is invented here. Goal13 stays
inactive; no full-compatibility claim. Zero active
implementation writers: Muse is the doc/integration writer,
Root owns qualification prep/coordination, and reader research
is not implementation.

## DEFECTS ledger crosslinks (2026-10-21 triage, docs-only)

Ledger: `DEFECTS.md` appendix (immutable prefix = main untracked
report SHA `722a79ba…`, 107577 bytes). IDs owned here, all
`reported`, current checks pending: D-018 (mismatched alt
kinds), D-027 (non-hex payload), D-032 (quot/rem by zero),
D-038 (ctor vs field_reps), D-039 (undersat lane),
D-043 (collapsed case tags), D-044 (duplicate join labels),
D-046 (literal ranges). Note only: D-035 (owned by 0011). No
product change; no new acceptance requirements.

### Component-check closure (2026-11-02 guarded batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`)

Verified closed (see `DEFECTS.md` batch notes for exact counts and
implementation commits): D-027 (`ReaderHexRefusalCheck` 136 passed),
D-038 (`ConstructorLayoutAdmissionCheck` 85 passed), D-039
(`DeadEndTailCallCheck` 16 passed plus `MixedUnitCheck` 27),
D-043 and D-044 (fixed in the batch's own commit: `check_plan`
refusals plus 9 new `CollapsedCaseTagTests`/`DuplicateJoinLabelTests`
inside the 59-test `test_split.py`/`test_join_termination.py` run, OK),
D-018 (`CaseAlternativeAdmissionCheck` 81 checks passed; fixture
`profile.jstg_abi` now bumped with `version`, fix `c5c6abba0`),
D-046 (`LiteralAdmissionRangeCheck` ALL 104 passed; canonical fixture
key order, fix `c5c6abba0`).
Pending in this goal: D-032 (untouched by this batch). Product change
beyond the D-043/D-044 `check_plan` refusals: none in this goal (the
batch's `AssembleExecutable` raw-entry guard is D-034, owned by 0025);
no new acceptance requirements.

### Phase 10C closure (2026-11-02 guarded batch, `GHC_JVM_NATIVE_PLAN_LEASED=1`)

D-032 closed as pinned target-defined behavior, leaving zero
unreviewed defects in Goal 0024. Division-by-zero (`D5-01`, `R8-05`,
`CompilerAbiCheck.sizedQuotRemDiv0`) is recorded in
`primops/target_defined.json` (protected by `INV-TEST-001` /
`INV-TEST-003`); `PlanBridgeWordQuotRemCheck` (v1.13 Word quot/rem
bridge) passes 24 controls, rc 0 — see `DEFECTS.md` "Guarded defect
regression & closure batch (2026-11-02)". D-035
(`R8-01`..`R8-03`, `CompilerAbiCheck.arrayOutOfIntExact`) is recorded
on the same pin; it is owned by 0011, noted here only. Product change
in this goal: none (no emitter or RTS change for the bridge; the check
pins the gate/refusal behavior). No new acceptance requirements.
