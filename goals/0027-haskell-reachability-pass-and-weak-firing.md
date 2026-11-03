# Goal 0027 — Haskell Reachability Pass and Weak-Pointer Firing (Pulled Ahead of Goal 0011)

- **Status:** blocked
- **Mode:** RTS reachability implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0009 (complete); Goals 0023, 0024 (active — must complete first); Hello weak slice 1 per the HELLO-MKWEAK verdict (must land first); `docs/notes/HELLO-MKWEAK-DESIGN.md` REV2 (commit `899f38a6`, must land on master first); Goal 0001 reachability spike as design input (complete — input, not code); `spikes/deadlock/` as design input; the pinned native oracle via Goal 0020; ADR 0019 accepted after its R-1..R-10 delta review (OD-A event done at `aa637a42` — GR-5); the ADR 0015 v3-admission amendment as a separate prerequisite with its own ADR-event review (OF-R3 — GR-2)
- **Phase:** Phase D — semantic reachability (pulled ahead of Goal 0011)
- **Created:** 2026-10-01
- **Revised:** 2026-10-01 per verdict GOAL-0027-e1011a3e (ACCEPT-WITH-REVISIONS) and review GOAL-0027-e1011a3e-REVIEW (findings G-1..G-12); further revised 2026-10-01 per verdict GOAL0027-REVISIONS-87c56cbb (GR-1..GR-13, OF-R1..OF-R4) and verdict ADR-0019-aa637a42 (F-A..F-G), pre-result (goal still blocked, no result exists)

## Context

Hello-path work showed that `mkWeak#` must link and run, while weak-key
death, finalizer firing, and `deRefWeak#` → `Nothing` need the Haskell
reachability pass (HRP) that Goal 0012 owns — but Goal 0012 is blocked
behind Goal 0011. The operator Goal-home decision pulls the HRP plus weak
slices 2+ ahead of Goal 0011 as an explicit, separately committed goal
revision with acceptance criteria written BEFORE results.

Revision record (2026-10-01): draft `e1011a3e` received verdict
ACCEPT-WITH-REVISIONS with operator decisions OF-1..OF-5 (2026-10-01).
This revision applies G-1..G-4, G-6, G-7, G-9, G-10..G-12. G-5 (the 0012
narrowing and 0011 edge edits) is delivered as separate, reviewed goal
revisions in commits alongside this one, not folded in here. FLAG: the
verdict text skips G-8 (the review's JMM-row/OD-A finding) — this
revision adds no G-8-specific acceptance text beyond the OF-5 contract
ADR deliverable below, which carries the ADR 0013 row substance. The
governor, not a writer, resolves whether a further G-8 revision is owed.

GR revision record (2026-10-01, pre-result): the above revision predates
the ADR 0019 operator decisions and applies none of F-A..F-G. This
revision folds in GR-1..GR-13 per verdict GOAL0027-REVISIONS-87c56cbb:
GR-1 the Scheduler-into-Main first slice (F-E/OF-R4) with its own frozen
criteria; GR-2 the `performGC` ADR 0015 allowlist-row route (F-D) with
the v3-admission amendment as a separate OF-R3 prerequisite; GR-3 the
frozen automatic trigger and hard-cap-after-failed-pass refusal (F-A)
plus bounded-retry-then-loud-fault on the deadlock path (F-F); GR-4 the
sparks-weak / StableName-ADMIN_ONLY / registry-ADMIN_ONLY / in-flight /
no-`Just null` criteria (F-C, F-G, R-1, R-2, R-5); GR-5 the ADR 0019
citation (the OD-A event already happened at `aa637a42`; no second OD-A
is planned); GR-6 the OF-R1 every-type mechanical baseline at this
goal's step-1 freeze commit plus the interim-class rule; GR-7 defined
measures with governor-set pre-result numbers and the OF-R2 work cap
(no round cap); GR-8 named race interleavings; GR-9..GR-13 the LOW text
restorations (Cyclic, surface rows, non-vacuous 0011 rule, reference-model
deliverable).

Authority (read first, in order):

1. Operator Goal-home decision, HELLO-MKWEAK verdict (2026-10-01),
   quoted verbatim because `coord/` is not in version control (G-10):
   "PULL AHEAD NOW. The reachability pass ("HRP") and the weak-pointer
   slices 2+ (death detection, finalizer fibers, deRefWeak# → Nothing,
   FORK-7/8) are pulled ahead of Goal 0011 as an explicit, separately
   committed goal revision (draft the revision of Goal 0012's scope or
   a new goal per goals/TEMPLATE.md, citing this decision; acceptance
   criteria written BEFORE results). Spike prototype in spikes/ (Goal
   0001) is input, not code to copy blindly." The same verdict's
   Registry decision: "DROP the registry in slice 1. `Weak#` is a
   self-contained object; nothing global retains it (no leak). The
   registry arrives with the reachability pass."
2. Operator fork decisions (2026-10-01), quoted verbatim (G-10): "All
   ten drafter recommendations accepted: FORK-1 family together
   (mkWeak#, mkWeakNoFinalizer#, deRefWeak#, finalizeWeak#). FORK-2
   liveness decided by the RTS Haskell reachability pass only (no Java
   WeakReference; INV-HEAP-003). FORK-3 finalizers run on an RTS fiber
   via the scheduler (INV-RTS-001). FORK-4 unmasked (native-exact).
   FORK-5 no promptness promise (parity). FORK-6 finalizeWeak#
   native-exact minus the C step, with the registry invariant. FORK-7
   deRefWeak# reads the last-pass bit. FORK-8 force a reachability pass
   before declaring deadlock — staged, must not gate the first slice.
   FORK-9 no finalizers at exit. FORK-10 refuse addCFinalizerToWeak#
   until the FFI goal. D6's native expectation must be confirmed by
   oracle capture before pinning."
3. Operator scope decisions OF-1..OF-5 (2026-10-01), all five reviewer
   recommendations accepted: OF-1 — Goal 0027 owns the MVar
   BlockedIndefinitely check (incl. S-6 reachable ThreadId keeps its
   fiber; `spikes/deadlock/` is input); STM stays in 0012. OF-2 —
   Goal 0027 owns the weak-registry size bound (criterion + automatic
   pass trigger). OF-3 — D2 splits into D2a (finalizer signals an MVar;
   0027) and D2b (file-handle finalizer; the I/O goal), fixed in this
   revision before the criteria freeze. OF-4 — Goal 0027 owns routing
   `performGC`. OF-5 — one small contract ADR (root classes incl.
   StablePtr/StableTable, MutVar, HsArray, TVar; liveness inputs; pass
   triggers and bounds; pass placement under INV-STACK-003;
   memory-order rows); its review is the OD-A event review
   (review-state move + `review-*` tag in that batch); the ADR 0013 row
   goes in with it. GR-5 update: OF-5 is now ADR 0019 (draft `aa637a42`;
   the OD-A event review already passed there, so no second OD-A event
   is planned — 0027 activation waits for ADR 0019 accepted after its
   R-1..R-10 delta review instead). The memory-order rows live in
   ADR 0019 §5, with a one-line note pointer in ADR 0013 (F-B).
4. `docs/notes/HELLO-MKWEAK-DESIGN.md` REV2 at commit `899f38a6` —
   slice-1 scope and differentials D1..D8. Not on master at revision
   time; its landing is a prerequisite (G-10).
5. Goal 0001 reachability spike under `spikes/reachability/` and the
   deadlock spike under `spikes/deadlock/` (DEAD-001..008) — design
   inputs only, not code to copy blindly.
6. `docs/architecture/REACHABILITY-AND-GC.md` (incl. amendment A-09)
   and `docs/architecture/SELECTED-SEMANTICS.md` (S-4, S-6).
7. Verdict ADR-0019-aa637a42 (operator decisions F-A..F-G, 2026-10-01)
   and verdict GOAL0027-REVISIONS-87c56cbb (operator decisions
   OF-R1..OF-R4 with GR-1..GR-13, 2026-10-01). F-A: automatic pass
   trigger required; refusal only as a hard cap after a failed pass.
   F-B: one-line ADR 0013 pointer to the new Weak memory-order row.
   F-C: sparks are weak (native parity). F-D: `performGC` routes via
   an ADR 0015 allowlist row owned by Goal 0027 (keeps OF-4), folding
   the stale `jstg-2.1-draft` residual of
   `docs/adr/0015-allowlist-v3.json` in the same event. F-E/OF-R4:
   wiring the production `Scheduler` into `Main` is the FIRST slice
   of Goal 0027 (explicit prerequisite, own frozen criteria).
   F-F: pass abort on the deadlock path means bounded retry, then a
   loud fault. F-G: the StableName table is ADMIN_ONLY now (0027);
   cleanup stays in 0012. OF-R1: root classification covers EVERY RTS
   type (nested, static fields, compiler-generated `statics` arrays),
   enumerated mechanically at 0027's first freeze commit, no
   exclusions. OF-R2: work cap replaces any fixed-point round cap
   (native parity). OF-R3: the ADR 0015 amendment admitting allowlist
   v3 is a separate prerequisite with its own ADR-event review.

### Recommendation: a new goal, not an in-place Goal 0012 edit

This revision creates Goal 0027 rather than rewriting Goal 0012 in
place, because Goal 0012's remainder (stable-name cleanup, compact
serialization, CAF-liveness SRT, STM deadlock classification,
multi-capability stress, native-frame roots, host-GC qualification,
final support verdict) still genuinely depends on the Goal 0011 memory
substrate and later platform goals. One goal cannot honestly carry two
dependency sets. The pulled-ahead work gets its
own pre-result acceptance criteria, budget, and completion record;
Goal 0012 keeps its criteria for the remainder and gains a dependency
on this goal (separate reviewed revision alongside this one; 0012 stays
blocked until 0011 and 0027 complete).

### What moves ahead of Goal 0011 (this goal)

- Production trace descriptors and root publication for the runtime
  object baseline (GR-6, OF-R1): EVERY type (top-level, nested, and
  record types) declared under `jvm/rts/src` at 0027's step-1 freeze
  commit, with every instance AND static reference field classified,
  enumerated mechanically from the compiled classfiles at that
  commit — plus compiler-emitted module-class fields (`statics`,
  `imports`, `cons`, `infos`) — plus the fail-closed rule for
  unknown kinds (generated lambdas such as `Fiber.stmResumeBody`
  included). No exclusions: a type with no reference field is
  classified "leaf", not excluded. "79 files at `693ab7fb`" is a
  census note only, not the baseline. Expressly included:
  `StableTable` (StablePtr strong roots), `MutVar`, `HsArray`,
  `ByteArray`, `TVar`/`Stm`/`StmTxn`, `NativeSegment`, the CAF
  registry, closures, stacks, fibers/TSOs, MVars, capabilities,
  scheduler/wait structures, and `Weak#` records. Interim rule: a
  class landing from Goals 0010/0011 between this revision's
  integration and the step-1 freeze is classified by the governor at
  the freeze (the 0011 landing rule applies from this revision's
  integration, not from the schema freeze).
- The frozen root contract: S-6 reachable-`ThreadId` roots (a fiber
  whose `ThreadId` is reachable is not classified), the
  resource-to-waiter edge policy, StablePtr roots, and Goal 0026
  link-time RTS roots consumed when the 0026 root file exists (G-12.1:
  "root" here means semantic GC roots; the 0026 root file is a
  link-time input to that set, not a synonym). Administrative-only
  (GR-4): `Scheduler.registry` is ADMIN_ONLY (a key reachable only
  from a deadlocked fiber's stack dies, R-1); `StableTable.names` is
  ADMIN_ONLY (F-G); `AsyncHarness.all` is ADMIN_ONLY (R-2); sparks
  are weak — a key reachable only from a spark dies and the spark is
  pruned (F-C, native parity).
- Global capability safepoint with root publication and timeout/abort
  (no semantic transitions after an incomplete safepoint).
- HRP core: strong tracing plus the key-conditioned ephemeron fixed
  point (REACHABILITY-AND-GC amendment A-09), with Thunk-INDIRECTION
  key liveness (review F-8).
- The RTS-owned weak registry with generated edge classification
  (arrives with the pass, per the Registry decision), a frozen size
  bound, and an automatic pass trigger (OF-2).
- Death detection: single LIVE→DEAD state word claimed by CAS from
  either the pass or `finalizeWeak#`, exactly once across the race
  (review F-4); `deRefWeak#` reads the last-pass bit (FORK-7).
- Finalizer fibers: RTS fiber via the scheduler (FORK-3), starting
  unmasked (FORK-4), batch application through `Apply.applyVoid`,
  two-level exception policy with ignore default, no exit run
  (FORK-9 as corrected by F-10.1: Haskell finalizers never run at
  exit; C finalizers belong to the FFI goal).
- MVar blocked-indefinitely classification owned outright (OF-1):
  the MVar half of 0012's two deadlock criteria moves here verbatim
  (see Acceptance criteria); the pass computes it anyway. STM stays
  in 0012. The scheduler deadlock path forces a reachability pass
  and runs resulting finalizer fibers before declaring
  `BlockedIndefinitely` for MVar-blocked fibers (FORK-8 staged).
- `performMajorGC`/`performBlockingMajorGC` routing to the HRP
  trigger (OF-4 kept via F-D, GR-2): an ADR 0015 allowlist row owned
  by this goal — convention `ccall`, an explicit safety class, and a
  version bump — plus folding the stale `jstg-2.1-draft` residual of
  `docs/adr/0015-allowlist-v3.json` in the same event, with an OD-A
  review of that accepted-ADR change. The ADR 0015 amendment that
  makes v3 (or the bumped version) admissible is the separate OF-R3
  prerequisite with its own ADR-event review, not an in-goal step.
- HRP trigger policy, metrics, and bounded failure behavior.
- Differentials D2a/D4b/D5/D6/D8 flipped from slice-1
  expected-divergent to pinned (D6 only after its oracle-capture
  gate), and the slice-1 profile row updated accordingly. D2b
  (file-handle finalizer) is owned by the I/O goal, not this one
  (OF-3).

### What stays in Goal 0012 (still behind Goal 0011)

- Stable-name cleanup (needs Goal 0011 stable skeletons).
  Stable-pointer root integration moves to this goal (G-2); the 0012
  remainder keeps stable-*name* cleanup only.
- Logical compact graph copy/serialization/import.
- CAF liveness (SRT-based collection) and the registry-weakening turn.
- Multi-capability stress, FFI/native-frame and bound-thread roots
  (needs Goals 0010/0015), and host-GC interaction qualification.
- `BlockedIndefinitelyOnSTM` classification and STM reachable-resource
  negatives (needs Goal 0010 STM).
- Stable-name and other administrative retention (not the weak
  registry or finalizer queue — those move here per OF-2) and the
  exact-support / target-defined / failure verdict.

### Required surface table (G-4)

Each primop/`ccall`/library feature the D-programs and criteria use,
with its owner goal and delivering criterion. 0027 activates only when
every row is admitted or its pre-result fallback (frozen below) applies:

| Surface | Used by | Owner | Delivered by |
|---|---|---|---|
| `fork#` (`forkIO`) | FORK-8 shapes, race shapes, `throwTo`-during-finalizer differential | Goal 0024 concurrency family (AC 5) | 0024 AC 5 is read as covering `fork#`, `killThread#`, `delay#` (GR-10); if not admitted at 0027 activation, the affected D-programs are rewritten in the step-1 freeze commit to single-fiber shapes (pre-result, governor-owned) |
| `killThread#` | FORK-8 shapes | Goal 0024 concurrency family (AC 5) | same fallback as `fork#` |
| `delay#` (`threadDelay`) | D2a timing shape | Goal 0024 delay family (AC 5) | 0024 admission; if unadmitted, D2a uses the MVar-signal shape with a bounded poll loop instead (pre-result, governor-owned) |
| `myThreadId#` / `throwTo` | `throwTo`-during-finalizer differential (GR-10) | Goal 0024 concurrency family (AC 5) | 0024 admission; if unadmitted at 0027 activation, the differential is rewritten to a `killThread#`-only shape in the step-1 freeze commit (pre-result, governor-owned) |
| Timer / NIO blocking (`TimerService` / `NioWait`) | Externally-reachable negative: fibers blocked on a timer or NIO are not classified (GR-10) | Goal 0027 (this goal; NOT a 0010 dependency) | Compiled-program shape when admittable; else the frozen fallback: an RTS-level test with a registered external waker (pre-result, governor-owned) |
| `performMajorGC` / `performBlockingMajorGC` | D2a, D4b, D8, G-6 negative | Goal 0027 (OF-4 kept via F-D) | ADR 0015 allowlist row for `performMajorGC` / `performBlockingMajorGC` (convention `ccall`, explicit safety class, version bump), the `jstg-2.1-draft` residual fix, and their OD-A review — all owned by 0027 (GR-2); the v3-admission amendment is the separate OF-R3 prerequisite; no 0026 dependency |
| File open/read/drop without `hClose` | D2b only | The I/O goal (governor to home; NOT 0027) | D2b is not a 0027 criterion; 0027 neither owns nor waits for it |

### New dependency edges

- 0027 depends on: 0009 (complete); 0023 (scheduler wait/wake
  ownership — finalizer-fiber enqueue and the deadlock path cross
  that interface); 0024 (primop ABI / generated table — the HRP
  trigger and weak-primop specs cross that interface; concurrency and
  delay family admission per the surface table); Hello weak
  slice 1 (self-contained `Weak#`, four-primop admission, D3 + D4a +
  refusal-moves acceptance, expected-divergent row for
  D2a/D4b/D5/D6/D8); the HELLO-MKWEAK note REV2 (`899f38a6`) landed
  on master; 0001 spike and `spikes/deadlock/` as inputs; the pinned
  native oracle via Goal 0020; ADR 0019 accepted after its R-1..R-10
  delta review (GR-5); the ADR 0015 v3-admission amendment as a
  separate prerequisite with its own ADR-event review (OF-R3, GR-2).
  0027 does NOT depend on 0010 (D2b file I/O is homed to the I/O
  goal and 0027 does not wait for it) or 0011. On 0015: 0027 owns
  its `performGC` allowlist row plus the residual fix and their
  OD-A review, and waits only for the OF-R3 admission amendment, not
  for any broader 0015 work. No 0026 dependency: `performGC`
  routing is a 0027 deliverable, and the 0026 link-time root file is
  consumed opportunistically when present (absent file = no
  link-time roots).
- 0012 gains a dependency on 0027 and narrows to the remainder above
  (separate reviewed revision alongside this one; 0012 stays blocked
  until 0011 and 0027 complete). INDEX and the 0012 file agree on
  `0011, 0027` (the old INDEX-only `0023, 0024` now flow transitively
  through 0027).
- 0011 is unchanged except its non-goal pointer ("No final
  Weak#/HRP/finalizer semantics") is re-homed from 0012 to 0027 for
  HRP-core/weak-firing, plus the descriptor-landing rule (GR-6/GR-11:
  the rule applies from this revision's integration, not from the
  schema freeze; interim classes are classified by the governor at
  0027's step-1 freeze. 0011's criterion is vacuous until the schema
  freezes. No weakening — 0011 keeps preparing stable skeletons "for
  HRP integration", now against 0027's HRP).
- 0013 and later goals are unchanged (still via 0012).
- Hello track: slice 1 stays shape-only; its expected-divergent set
  (D2a/D4b/D5/D6/D8) is owned by this goal.

## Objective

Implement the HRP core and weak-pointer firing ahead of Goal 0011:
safepoint-paced semantic tracing with a key-conditioned ephemeron
fixed point, RTS-owned weak registry with a bounded size and automatic
trigger, exactly-once death transitions, scheduler-run unmasked
finalizer fibers, MVar blocked-indefinitely classification with S-6
roots, `performGC` routing to the pass trigger, and a measured trigger
policy — with the mkWeak differentials D2a/D4b/D5/D6/D8 pinned against
the native oracle and D1/D3/D4a/D7 held green.

## Hypotheses or required outcomes

- The traced baseline (GR-6, OF-R1) is EVERY type (top-level,
  nested, record) declared under `jvm/rts/src` at 0027's step-1
  freeze commit, enumerated mechanically from the compiled
  classfiles at that commit — not a hand list, not a file glob, and
  not pinned to `693ab7fb` ("79 files" is a census note only).
  Generated trace descriptors cover every instance and static
  reference field in it plus compiler-emitted module-class fields
  (`statics`, `imports`, `cons`, `infos`); unclassified fields fail
  the build; a type with no reference field is classified "leaf",
  never excluded. A pass meeting an object kind with no descriptor
  aborts with zero transitions (fail closed), never treats it as a
  leaf — generated lambdas included.
- The trace descriptor schema freezes before 0027 activates
  (governor-owned). The 0010/0011 landing rule (governor-owned)
  applies from this revision's integration: a new RTS class with a
  reference field lands with its descriptor or the build fails; a
  class landing before the schema freeze is classified by the
  governor at 0027's step-1 freeze (GR-6 interim rule).
- The safepoint publishes every capability state within bound or
  aborts with zero semantic transitions; the pass runs only after
  every fiber, including the caller, has bounced to the scheduler
  (G-6 — requires the GR-1 Scheduler-into-Main first slice; a pass
  gate on `Dispatcher.run` without a production scheduler is the
  vacuous gate R-3 rejects and does not satisfy this hypothesis).
- Key death is decided by the HRP only (FORK-2); no `java.lang.ref`
  in the decider path (INV-HEAP-003).
- Weak clearing and finalizer scheduling are exactly-once across
  pass/`finalizeWeak#` races (single CAS word, acquire reads).
- Finalizer fibers are RTS fibers via the scheduler, start unmasked,
  and follow the native two-level exception policy; they are
  scheduled after the pass, never run while tracing locks are held.
- MVar-blocked fibers not justified by a semantically reachable
  blocking resource receive `BlockedIndefinitelyOnMVar`, unless a
  `ThreadId` for the fiber is reachable (S-6); catchable
  continuations are preserved; DEAD-001..008 MVar rows match the
  oracle (OF-1).
- The weak registry stays bounded under allocation loops with no
  `performGC` (OF-2); an automatic trigger fires the pass.
- D6's native expectation stays HYPOTHESIS until the oracle capture
  gate passes (capture-before-pin; RTS config named per INV-COMP-003).

## Pre-execution reconciliation gate

1. Read `AGENTS.md`, accepted ADRs, architecture/operations/testing documents, this goal, prerequisite completion records, and relevant Git history.
2. Verify every prerequisite goal is complete in `state/goal-state.json` and its final commit/artifact hashes match its completion record; verify Hello weak slice 1 landed with its D3 + D4a + refusal-moves evidence; verify the HELLO-MKWEAK note REV2 (`899f38a6`) is on master.
3. Run `make doctor`, `make review-status`, `make resources`, `make check`, and `make ready` from a clean `master` checkout.
4. Complete the 50-commit review first if due.
5. Fill in and commit an interface/path/ownership map for existing relevant code before broad changes.
6. Freeze any oracle inputs, thresholds, seeds, expected outputs, profile/source manifests, and decision criteria that this goal uses. All numeric bounds in this revision are already frozen here (2026-10-01, pre-result, governor-set — GR-7); the step-1 freeze commit confirms them and applies only the pre-result fallbacks named in the surface table. Measures are defined from the native capture or the RESOURCE-BUDGETS caps, never from JVM runs; a native miss of a frozen bound fires the stop condition and the bound is not edited (GR-7).
7. Mark this goal `active` in a dedicated commit. Do not alter its acceptance criteria after implementation results are visible except through an explicit invalidating revision.

Do not proceed around a failed prerequisite, dirty oracle/profile input, unresolved critical/high finding, broken cleanup path, or resource hard-cap breach.

## Non-goals

- No Goal 0011 substrate (arrays, atomics, addresses, stable
  skeletons); this goal consumes the frozen master baseline plus
  descriptors for whatever exists at freeze. New 0011 classes land
  with descriptors per the governor-owned rule; they are traced, not
  re-owned, here.
- No stable-name cleanup, logical compact serialization, or CAF
  SRT-liveness; Goal 0012 remainder.
- No STM deadlock classification or STM reachable-resource negatives;
  Goal 0012 remainder (needs Goal 0010).
- No D2b file-handle finalizer; the I/O goal (governor to home).
- No native-frame/bound-thread roots, multi-capability stress, or
  host-GC timing claims; Goal 0012 remainder. This goal states and
  tests the single-carrier regime (ADR 0013 §1); the 0012
  protected-surface amendment permits that scoped claim.
- No promptness promise beyond native (FORK-5), no exit run of
  Haskell finalizers (FORK-9), no C finalizers (FORK-10 refused to
  the FFI goal).
- No host-collector hint in the decider; a hybrid hint is at most a
  later measured optimisation, never a silent semantic input. The
  frozen host-GC config runs prove the HRP-only decider; they are
  vacuous with respect to host-GC loss while the registry is strong
  (ADR 0003 HRP-007/008) and are not host-GC qualification (G-12.2).
- No final exact-support verdict; Goal 0012 remainder.

## Protected surfaces

- Goal 0001 decision criteria, spike artifacts, and reachability
  oracle (input; implementation slices cannot edit oracle data —
  INV-TEST-001).
- Trace descriptor schema and true/admin root classification are
  governor-owned.
- The ten decided forks (operator decision 2026-10-01, quoted
  verbatim in Context); changing any needs the operator, not a slice
  decision.
- D-differential expectations (D1, D2a, D3, D4a, D4b, D5, D6, D8),
  oracle captures, thresholds, seeds, and the D6 capture-before-pin
  gate (governor-owned; writers cannot edit).
- Slice-1 refusal/profile texts and the ADR 0013 / RTS-SEMANTICS §8
  memory-order table shape; the new rows (weak state word, registry,
  finalizer queue, mark state) live in ADR 0019 §5, with a one-line
  note pointer in ADR 0013 (F-B, GR-5).
- `docs/adr/0015-*` (GR-2): changed only by the reviewed 0027
  `performGC` allowlist row plus the `jstg-2.1-draft` residual fix
  and by the separate OF-R3 v3-admission amendment; nothing else in
  this goal edits the allowlist.
- The OF-1..OF-5 scope record in Context; re-homing any item needs
  the operator.
- Source/profile pins and the INV-COMP-003 profile rows.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Scheduler-into-Main first slice (F-E/OF-R4, GR-1 — lands before any pass work, with its own frozen criteria in Implementation sequence step 0).
- [ ] Production trace descriptor generator/validator covering the frozen every-type baseline (GR-6/OF-R1), with unclassified-field build failure and fail-closed abort on unknown kinds.
- [ ] Frozen root contract: enumerated root classes (incl. StablePtr/StableTable, MutVar, HsArray, TVar), S-6 ThreadId roots, waiter-edge policy, 0026 root-file consumption, and the ADMIN_ONLY classifications (`Scheduler.registry`, `StableTable.names`, `AsyncHarness.all`) plus sparks-weak (GR-4).
- [ ] Global semantic stop/root publication/timeout protocol implementation; pass placement after scheduler bounce (INV-STACK-003).
- [ ] HRP mark/fixed-point/transition implementation with bounded mark-set structures and the RTS-owned weak registry with size bound + frozen automatic trigger (F-A, GR-3).
- [ ] Weak/finalizer state machines: single-CAS LIVE→DEAD word, last-pass-bit reads, exactly-once pass/explicit racing, no `Just null` window (R-5, GR-4).
- [ ] Finalizer-fiber vehicle: scheduler enqueue, unmasked start, `Apply.applyVoid` batching, two-level exception policy.
- [ ] MVar blocked-indefinitely classification with S-6 roots and staged pass-before-deadlock coupling on the MVar deadlock path, with F-F bounded retry then loud fault (GR-3).
- [ ] `performMajorGC`/`performBlockingMajorGC` routing to the HRP trigger via the owned ADR 0015 allowlist row (convention `ccall`, safety class, version bump) plus the `jstg-2.1-draft` residual fix and their OD-A review (F-D, GR-2).
- [ ] Trigger policy, metrics (pause, edge-visit work, retention; fixed-point rounds recorded with no cap per OF-R2), diagnostic bundles, and bounded failure behavior.
- [ ] ADR 0019 accepted after its R-1..R-10 delta review (GR-5; the OD-A event already passed at `aa637a42`, so no second OD-A is planned): root classes, liveness inputs, pass triggers and bounds, pass placement, memory-order rows in ADR 0019 §5 with the ADR 0013 note pointer (F-B). 0027 activates only after acceptance.
- [ ] Independent bounded graph reference model and protected corpus (GR-13).
- [ ] D2a/D4b/D5/D6/D8 differential pins with native captures, updated profile row, and the D6 capture record.

## Implementation sequence

0. Wire the production `Scheduler` into `Main` FIRST (F-E/OF-R4, GR-1 — before any pass work), with its own frozen criteria: (a) every existing conformance/e2e program (`tests/conformance/` plus the `conformance/` harness corpus) runs unchanged under the scheduler-driven `Main`; (b) the entry fiber has a non-null `scheduler`; (c) `inAccelerator` is written on accelerator entry/exit, and `handshake` checks the running fiber, stops carriers, and has a happens-before edge (R-3); (d) a negative test where a fiber in the accelerator makes the handshake fail with zero transitions. This step gets its own review before step 2.
1. Reconcile all baseline runtime object fields/roots/wait structures from the frozen every-type mechanical enumeration (GR-6/OF-R1) and fail on unclassified references; confirm ADR 0019 accepted after its R-1..R-10 delta review (GR-5 — the OD-A event already passed at `aa637a42`; no second OD-A).
2. Freeze the production graph model, oracle cases, trigger policy, and resource thresholds before implementation (confirm the frozen numerics; apply surface-table fallbacks only).
3. Implement global safepoint/root publication with timeout/abort and zero transitions on abort; passes run only after scheduler bounce.
4. Implement strong tracing and the key-conditioned ephemeron fixed point against the independent model.
5. Implement the weak registry with bound + automatic trigger, atomic LIVE→DEAD transitions, and last-pass-bit reads.
6. Implement finalizer fibers, batch application, and the exception policy.
7. Implement MVar classification, staged pass-before-deadlock coupling, `performGC` routing, and the trigger/metrics layer.
8. Run differentials, race litmus, randomized graphs, and adversarial review; pin D2a/D4b/D5/D6/D8; hold D1/D3/D4a/D7 green. D6 pins here or the stop condition fires (no open-ended deferral).

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: the Scheduler-into-Main first slice (GR-1) FIRST, then trace descriptors/root publication/global safepoint/HRP core.
- Writer B: weak transitions/finalizer fibers/MVar classification/deadlock coupling/`performGC` allowlist-row routing after descriptors freeze.
- Oracle/reviewer: independent graph model, differential captures/pins (incl. DEAD MVar rows), and read-only concurrency/reachability review.
- Governor owns root classification (incl. interim-class classification at the step-1 freeze), trigger policy, the D6 capture gate, the descriptor schema, the surface-table fallbacks, and support statements.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

Frozen 2026-10-01 in this revision, BEFORE any Goal 0027
implementation work. Any post-result change requires an explicit,
separately committed revision with rationale (AGENTS.md; INV-TEST-003).

Frozen numerics (G-7/GR-7; ADR 0013 §5 pattern; governor-set
pre-result 2026-10-01): only the RSS percentages below come from
`docs/operations/RESOURCE-BUDGETS.md`; every other number here is a
governor-chosen pre-result bound, never measured from a JVM run.
Master seed `0x00060027`; each race litmus / randomized-graph run
uses `seed = master XOR (id << 16)` with N = 1,000 deterministic
iterations and zero forbidden outcomes; failing plants ship with
every litmus. D2a firing bound: 120 s wall-clock from key-drop to
observed MVar signal, both targets. Registry size (defined: ALL
entries, dead or alive, not yet removed) — registry loop:
N = 100,000 `mkWeak#`-and-drop iterations with no `performGC`,
registry size ≤ 4,096 at every observation. Frozen automatic trigger
(F-A, GR-3): a pass fires when registry size ≥ 2× the size after the
last pass, minimum 256 entries. Refusal (F-A, GR-3): loud, named exit
code 3, ONLY when a pass has failed and the hard cap (registry size
16,384) is reached — never a silent refusal, never before a failed
pass. Per-pass caps: wall-clock 30 s per attempt (exceeding aborts
the pass with zero transitions plus an incident); work cap
(OF-R2, GR-7): edge visits ≤ 4× the frozen live-edge count per pass,
where the frozen live-edge count is the edge count of the frozen
graph in each randomized case — there is NO fixed-point round cap
(native parity; rounds are recorded, not capped). Deadlock-path
abort (F-F, GR-3): an aborted pass on the deadlock path is retried
at most K = 3 times, each attempt within the per-attempt caps; then
the RTS exits with code 4 and a diagnostic bundle, and no
`BlockedIndefinitely` is delivered from an incomplete pass. Native
miss rule (GR-7): a native miss of any frozen bound fires the stop
condition; the bound is not edited. Stress peak-RSS ceiling: the
RESOURCE-BUDGETS host-memory percentages (soft 70%, stop 80%, hard
88%) with peak RSS recorded; no absolute host-specific claim.
Frozen host-GC config set: (a) provocation disabled, (b) default G1,
(c) ParallelGC, (d) SerialGC — vacuous with respect to host-GC loss
while the registry is strong (G-12.2).

- [ ] Every instance and static Java reference field of EVERY type (top-level, nested, record) under `jvm/rts/src` at 0027's step-1 freeze commit, enumerated mechanically from the compiled classfiles (GR-6/OF-R1; StablePtr/MutVar/HsArray/TVar included; module-class `statics`/`imports`/`cons`/`infos` included; no exclusions; reference-free types classified "leaf"), is classified and validated; interim 0010/0011 classes are classified by the governor at the freeze; deliberate unclassified fields fail the build/tests; a pass meeting an object kind with no descriptor aborts with zero transitions.
- [ ] Scheduler-into-Main first slice (F-E/OF-R4, GR-1): (a) every existing conformance/e2e program (`tests/conformance/` plus the `conformance/` harness corpus) runs unchanged under the scheduler-driven `Main`; (b) the entry fiber has a non-null `scheduler`; (c) `inAccelerator` is written on accelerator entry/exit, and `handshake` checks the running fiber, stops carriers, and has a happens-before edge; (d) a negative test where a fiber in the accelerator makes the handshake fail with zero transitions.
- [ ] Global semantic stop either publishes every capability state within bound or aborts with zero semantic transitions (proven by timeout-injection tests). The pass runs only after every fiber, including the caller, has bounced to the scheduler (BLOCK-resume per 0024); in-flight messages from foreign threads (`DeviceWorker`, `TimerService`, `NioWait` queues) are drained or traced as roots at the safepoint; finalizers are scheduled after the pass, never run while tracing locks are held (negative test).
- [ ] Java-local negative (G-6): a program holding a key live only across the `performMajorGC` call (post-call use, no other root) observes `Just` on the JVM exactly as on native.
- [ ] D4b: key dropped + bounded HRP/GC loop → `deRefWeak#` is `Nothing` on both native and JVM; a `performMajorGC`-driven variant proves the routing; D1/D3/D4a/D7 stay green (no slice-1 regression, G-9).
- [ ] A non-allowlisted `ccall` is still refused after the 0027 `performGC` row lands (negative, GR-2).
- [ ] Exactly-once: D8 set-complete on both targets; the pass-vs-`finalizeWeak#` race litmus yields exactly one winner across the frozen seed set (master `0x00060027`, N = 1,000, zero double-wins) AND across the three named interleavings under the deterministic scheduler (GR-8): (i) `finalizeWeak#` before the pass decides DEAD, (ii) `finalizeWeak#` after the pass decides DEAD but before the finalizer fiber runs, (iii) the reverse order — with the failing plant failing on at least one named interleaving (the seeded run is a supplement, not the whole proof); double-`finalizeWeak#` still returns single-shot; `deRefWeak#` racing `finalizeWeak#` returns `Just v` (v non-null) or `Nothing` — never `Just null` (R-5, GR-4).
- [ ] Finalizer fibers: D2a eventual firing on both targets within 120 s; fibers enter through the scheduler as RTS fibers and start unmasked (proven by a `throwTo`-during-finalizer differential matching native).
- [ ] D5 green on both targets: default handler completes normally; recording handler observes exactly one exception.
- [ ] FORK-8 staged: the MVar deadlock path forces an HRP and runs resulting finalizer fibers before declaring `BlockedIndefinitely`; fibers blocked on `TimerService`/`NioWait` are treated as externally reachable (negative, G-12.3).
- [ ] Deadlock-path abort (F-F, GR-3): an aborted pass on the deadlock path is retried at most K = 3 times, each attempt within the per-attempt caps; then the RTS exits with code 4 and a diagnostic bundle, and no `BlockedIndefinitely` is delivered from an incomplete pass (proven by a fault-injection negative test).
- [ ] MVar classification (OF-1, moved from 0012 — MVar half of a split; STM half stays in 0012 — GR-9): "Blocked fiber self-retaining MVar and mutual MVar cycles receive correct blocked-indefinitely behavior without losing catchable continuations" and "Externally reachable resources prevent false blocked-indefinitely delivery"; a reachable `ThreadId` keeps its fiber (S-6 arms A/B/C); DEAD-001..008 MVar rows match oracle expectations.
- [ ] Sparks are weak (F-C, GR-4): a key reachable only from a spark dies and the spark is pruned, matching the native capture (captured before pin, same rule as D6).
- [ ] `StableTable.names` is ADMIN_ONLY (F-G, GR-4): a key passed to `makeStableName#` still dies.
- [ ] `Scheduler.registry` is ADMIN_ONLY (R-1, GR-4): a key reachable only from a deadlocked fiber's stack dies and its finalizer runs; the order of weak death vs blocked-thread resurrection (R-8(c)) is pinned by an oracle D-capture before pin.
- [ ] In-flight values stay live (R-2, GR-4): a value in flight in `MessageHandOffComplete` (`MVar.postHandOff`) keeps its key alive and causes no false `BlockedIndefinitelyOnMVar`; `AsyncHarness.all` is ADMIN_ONLY.
- [ ] D6 captured and pinned before the completion record, with program, RTS config, seed, and observed outcome; if the oracle-capture gate has not passed by the differential step, the stop condition fires (deadline, no open-ended deferral). The INV-COMP-003 oracle RTS configuration is named for every D-program (D1, D2a, D3, D4a, D4b, D5, D6, D8), not only D6.
- [ ] Cyclic, chained, inactive-cycle, resurrection, and repeated-pass ephemeron cases (GR-9) match the oracle/reference model under all evaluation orders (A-09); key liveness follows Thunk INDIRECTION; (a) a dead key whose value alone reaches a second weak's key kills the second key in the same pass; (b) a static/CAF key never dies (G-11).
- [ ] Registry bound (OF-2, F-A, GR-3): the frozen 100,000-iteration `mkWeak#`-and-drop loop with no `performGC` keeps registry size (defined: ALL entries, dead or alive, not yet removed) ≤ 4,096 at every observation; the automatic trigger fires when registry size ≥ 2× the size after the last pass (minimum 256 entries); refusal is loud with named exit code 3 and happens ONLY when a pass has failed and the hard cap (registry size 16,384) is reached.
- [ ] Death is observable with no host-GC hint (HRP-only decider); the suite passes with host GC provocation disabled and across the frozen host-GC config set without timing-sensitive asserts.
- [ ] HRP pause, edge-visit work, and retention are measured against the per-pass caps (OF-R2: the work cap replaces any round cap; fixed-point rounds are recorded with no cap, native parity); hard resource limits and timeout incidents work; every bounded retry loop carries a wall-clock cap.
- [ ] The slice-1 profile row is updated to the landed behavior; no `java.lang.ref` appears in the decider path; no claim exceeds the recorded evidence or the single-carrier regime.
- [ ] No unresolved critical/high reachability, premature-clearing, leak, false-deadlock, finalizer, or safepoint finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] All Goal 0001 reachability cases (as oracle expectations, not copied code).
- [ ] D2a/D4b/D5/D6/D8 native-vs-JVM differentials with frozen programs, configs, seeds, and bounds; D1/D3/D4a/D7 no-regression runs.
- [ ] DEAD-001..008 MVar rows as oracle expectations.
- [ ] Scheduler-into-Main slice tests (GR-1): corpus runs unchanged, non-null entry scheduler, `inAccelerator`/`handshake` checks, in-accelerator handshake-failure negative.
- [ ] Double-finalize and pass-vs-explicit race litmus (failing plant included; frozen seeds; the three GR-8 named interleavings, plant failing on at least one).
- [ ] Independent/random graph reference model, including ephemeron order-independence (frozen seeds).
- [ ] Unclassified-field, unknown-kind fail-closed, and safepoint-timeout/abort negatives.
- [ ] Java-local-across-`performGC` negative; post-pass finalizer-scheduling negative; non-allowlisted-`ccall` refusal negative (GR-2).
- [ ] MVar deadlock-probe positives and reachable-resource negatives (incl. `TimerService`/`NioWait`, S-6 arms); deadlock-path fault-injection negative for F-F bounded retry then exit 4 (GR-3).
- [ ] GR-4 rows: sparks-weak death + prune; `makeStableName#`-key death; registry-ADMIN_ONLY death + finalizer + R-8(c) order; `postHandOff` in-flight liveness; no-`Just null` race outcomes.
- [ ] Registry-bound loop (100,000 iterations, registry size ≤ 4,096 at every observation; frozen trigger + hard-cap refusal checks).
- [ ] Host-GC-variation runs (provocation disabled + frozen config set).
- [ ] Pause/retention/resource stress within the frozen budgets.

For every discovered defect, add a failing-first regression where practical plus adjacent positive and negative/boundary coverage. Run narrow tests, then the full affected historical corpus, then `make check` and `make ready`.

## Resource budget

- Follow `docs/operations/RESOURCE-BUDGETS.md`.
- Maximum two write agents plus one read-only reviewer; use fewer when paths or heavy builds overlap.
- One heavy GHC/Nix/tests/native build at a time.
- One infrastructure retry per delegated slice; fresh context/worktree; retain both attempts.
- Record peak RSS, disk growth, process count, wall time, model usage when available, and artifact/log sizes.
- No unbounded fuzzing, stress, descendants, retries, or artifact retention.

## Escalation and stop conditions

- Any true semantic root in the frozen baseline remains unenumerable.
- Mandatory weak/deadlock cases diverge from the decided fork semantics.
- Tracing can transition state after an incomplete safepoint.
- Exactly-once cannot be proven across the pass/explicit race.
- Admin retention is structurally unbounded or correctness requires a physical custom heap not authorized by ADR.
- The D6 oracle capture contradicts the staged FORK-8 direction, or the D6 capture gate has not passed by the differential step (deadline).

After two failed implementation/diagnosis attempts on an architecture, JMM/concurrency, FFI, reachability, security, or oracle issue, stop edits and obtain a fresh read-only adversarial review. If the evidence requires a new architectural choice, create or amend an ADR and a remediation goal; leave dependent goals blocked.

## Commit plan

Prefer the following coherent sequence; split only when needed to keep commits buildable and reviewable:

1. Scheduler-into-Main first slice with its own review (GR-1) + interface map + frozen object/root/graph/trigger contract + confirmation of ADR 0019 accepted (GR-5; OD-A already done at `aa637a42`).
2. Add trace descriptors/root publication.
3. Add safepoint protocol with scheduler-bounce placement.
4. Add strong/fixed-point tracer.
5. Add weak registry (bound + trigger)/transitions.
6. Add finalizer fibers/exception policy.
7. Add MVar classification/deadlock coupling/`performGC` routing/trigger/metrics.
8. Differentials (D6 pins here or stop fires), review, completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** partial implementation slices landed on master; goal status in state/goal-state.json is blocked pending full release qualification campaign; in-scope slice: weak-finalizer fiber scheduling shared with the 0012 remainder (`927fbe68a`, Phase 20 `performGC` routing, HRP closure tracing, Weak finalizers, and 5 `weak-qual` checks)
- **Prerequisite commits/artifacts verified:** `927fbe68a`; artifacts `jvm/rts/src/ghcjvm/rts/WeakTrace.java`, `Weak.java`, `RootSnapshot.java`
- **Initial active-goal commit:** pending (status in state/goal-state.json is blocked)
- **Final commit:** pending (status in state/goal-state.json is blocked); Phase-26 reconciliation files uncommitted, commit owed after Fable review
- **Commits:** `927fbe68a` (Phase 20 `performGC` routing, HRP closure tracing, Weak finalizers, and 5 `weak-qual` checks)
- **Interfaces and protected paths reconciled:** INV-HEAP-001/002/003; weak-firing semantics owned by the RTS pass
- **Delegated runs, branches, budgets, and integration verdicts:** none; direct single-writer turn, no subagent branches
- **Independent reviewer and findings:** Fable review owed; working tree left ready and uncommitted
- **Exact commands and results:** `python3 scripts/generate_support_matrix.py --write` (no-op) + `--check` OK; `python3 scripts/build_release_manifest.py --write` + `--check` OK; `make support-matrix-check` (11 tests OK); `make release-manifest-check` (27 tests OK); `make goal-status-consistency-check` (12 tests OK); `python3 -m unittest tests.foundation.test_gate_covers_all_suites` (7 tests OK)
- **Positive/negative/regression/differential/stress tests:** release suite 27/27 OK; support-matrix suite 11/11 OK; weak/HRP qualification at delivery commit
- **Oracle/profile/source/artifact hashes:** ghc-src rev `2c2ebfa8a18a017f023d3681efc98e6731281abd`; release root_tree_sha256 `80b1b0f87d0a52f7d4fba67e2942b2cd21ca74bb2bcd14551c94156e57400087`; support-matrix + ledger bindings recomputed live
- **CPU/RSS/disk/process/model/log use:** no heavyweight job; targeted python/unittest and leaf make targets only
- **Infrastructure retries/incidents:** none
- **Defects and permanent regressions:** 48/48 D-001..D-048 checklist items marked [x] in DEFECTS.md (historical narrative notes marked SUPERSEDED); no new defects in this turn
- **Architecture/security/licensing decisions:** Apache-2.0 SPDX headers retained; credential scan clean; no new FFI/native surface
- **Target-defined/unsupported behavior introduced:** none in this turn
- **Remaining uncertainty:** HRP firing/finalizer scheduling edge work follows the 0023/0024-gated sequence
- **Detached clean-checkout result:** deferred: tree retained uncommitted for Fable review; rerun at commit time
- **Next permitted goal or remediation:** HRP edge work after the 0023/0024-gated sequence
