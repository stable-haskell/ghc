# Goal 0027 — Haskell Reachability Pass and Weak-Pointer Firing (Pulled Ahead of Goal 0011)

- **Status:** blocked
- **Mode:** RTS reachability implementation
- **Owner:** Moritz Angermann <moritz@zw3rk.com>
- **Target branch:** master
- **Depends on:** Goal 0009 (complete); Goals 0023, 0024 (active — must complete first); Hello weak slice 1 per the HELLO-MKWEAK verdict (must land first); `docs/notes/HELLO-MKWEAK-DESIGN.md` REV2 (commit `899f38a6`, must land on master first); Goal 0001 reachability spike as design input (complete — input, not code); `spikes/deadlock/` as design input; the pinned native oracle via Goal 0020
- **Phase:** Phase D — semantic reachability (pulled ahead of Goal 0011)
- **Created:** 2026-10-01
- **Revised:** 2026-10-01 per verdict GOAL-0027-e1011a3e (ACCEPT-WITH-REVISIONS) and review GOAL-0027-e1011a3e-REVIEW (findings G-1..G-12)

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
   goes in with it.
4. `docs/notes/HELLO-MKWEAK-DESIGN.md` REV2 at commit `899f38a6` —
   slice-1 scope and differentials D1..D8. Not on master at revision
   time; its landing is a prerequisite (G-10).
5. Goal 0001 reachability spike under `spikes/reachability/` and the
   deadlock spike under `spikes/deadlock/` (DEAD-001..008) — design
   inputs only, not code to copy blindly.
6. `docs/architecture/REACHABILITY-AND-GC.md` (incl. amendment A-09)
   and `docs/architecture/SELECTED-SEMANTICS.md` (S-4, S-6).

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
  object baseline that exists on master at the freeze commit: every
  production runtime class under `jvm/rts/src/ghcjvm/rts/` (79 files
  at `693ab7fb`, enumerated from code — see Hypotheses), expressly
  including `StableTable` (StablePtr strong roots), `MutVar`,
  `HsArray`, `ByteArray`, `TVar`/`Stm`/`StmTxn`, `NativeSegment`,
  the CAF registry, closures, stacks, fibers/TSOs, MVars,
  capabilities, scheduler/wait structures, and `Weak#` records (G-2).
- The frozen root contract: S-6 reachable-`ThreadId` roots (a fiber
  whose `ThreadId` is reachable is not classified), the
  resource-to-waiter edge policy, StablePtr roots, and Goal 0026
  link-time RTS roots consumed when the 0026 root file exists (G-12.1:
  "root" here means semantic GC roots; the 0026 root file is a
  link-time input to that set, not a synonym).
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
  trigger (OF-4): RTS-intrinsic `ccall` routing owned by this goal.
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
| `fork#` (`forkIO`) | FORK-8 shapes, race shapes, `throwTo`-during-finalizer differential | Goal 0024 concurrency family (AC 5) | 0024 admission; if unadmitted at 0027 activation, the affected D-programs are rewritten in the step-1 freeze commit to single-fiber shapes (pre-result, governor-owned) |
| `killThread#` | FORK-8 shapes | Goal 0024 concurrency family (AC 5) | same fallback as `fork#` |
| `delay#` (`threadDelay`) | D2a timing shape | Goal 0024 delay family (AC 5) | 0024 admission; if unadmitted, D2a uses the MVar-signal shape with a bounded poll loop instead (pre-result, governor-owned) |
| `performMajorGC` / `performBlockingMajorGC` | D2a, D4b, D8, G-6 negative | Goal 0027 (OF-4) | 0027 routing deliverable below; no 0026 dependency |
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
  native oracle via Goal 0020. 0027 does NOT depend on 0010 (D2b file
  I/O is homed to the I/O goal and 0027 does not wait for it), 0011,
  or 0015. No 0026 dependency: `performGC` routing is a 0027
  deliverable, and the 0026 link-time root file is consumed
  opportunistically when present (absent file = no link-time roots).
- 0012 gains a dependency on 0027 and narrows to the remainder above
  (separate reviewed revision alongside this one; 0012 stays blocked
  until 0011 and 0027 complete). INDEX and the 0012 file agree on
  `0011, 0027` (the old INDEX-only `0023, 0024` now flow transitively
  through 0027).
- 0011 is unchanged except its non-goal pointer ("No final
  Weak#/HRP/finalizer semantics") is re-homed from 0012 to 0027 for
  HRP-core/weak-firing, plus the descriptor-landing rule (separate
  reviewed revision alongside this one; no weakening — 0011 keeps
  preparing stable skeletons "for HRP integration", now against
  0027's HRP).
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

- The traced baseline is every production runtime class on master at
  the freeze commit (`693ab7fb`), enumerated from code
  (`ls jvm/rts/src/ghcjvm/rts/*.java`, 79 files), not a hand list;
  generated trace descriptors cover every runtime reference field in
  it; unclassified fields fail the build. A pass meeting an object
  kind with no descriptor aborts with zero transitions (fail closed),
  never treats it as a leaf (G-2).
- The trace descriptor schema freezes before 0027 activates
  (governor-owned); thereafter a new RTS class with a reference field
  in Goals 0010/0011 lands with its descriptor or the build fails
  (G-2; the 0010/0011 landing rule is governor-owned).
- The safepoint publishes every capability state within bound or
  aborts with zero semantic transitions; the pass runs only after
  every fiber, including the caller, has bounced to the scheduler
  (G-6).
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
6. Freeze any oracle inputs, thresholds, seeds, expected outputs, profile/source manifests, and decision criteria that this goal uses. All numeric bounds in this revision are already frozen here (2026-10-01, pre-result); the step-1 freeze commit confirms them and applies only the pre-result fallbacks named in the surface table. Bounds come from the native capture or the RESOURCE-BUDGETS caps, never from JVM runs (G-7).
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
  finalizer queue, mark state) land with the OF-5 contract ADR.
- The OF-1..OF-5 scope record in Context; re-homing any item needs
  the operator.
- Source/profile pins and the INV-COMP-003 profile rows.

The governor must add exact path allow/deny lists to every delegated task. Goal criteria, accepted ADRs, source/profile pins, protected oracle data, and final acceptance remain coordinator-owned unless this goal explicitly creates a separately reviewed change to them.

## Deliverables

- [ ] Production trace descriptor generator/validator covering the frozen runtime baseline, with unclassified-field build failure and fail-closed abort on unknown kinds.
- [ ] Frozen root contract: enumerated root classes (incl. StablePtr/StableTable, MutVar, HsArray, TVar), S-6 ThreadId roots, waiter-edge policy, 0026 root-file consumption.
- [ ] Global semantic stop/root publication/timeout protocol implementation; pass placement after scheduler bounce (INV-STACK-003).
- [ ] HRP mark/fixed-point/transition implementation with bounded mark-set structures and the RTS-owned weak registry with size bound + automatic trigger.
- [ ] Weak/finalizer state machines: single-CAS LIVE→DEAD word, last-pass-bit reads, exactly-once pass/explicit racing.
- [ ] Finalizer-fiber vehicle: scheduler enqueue, unmasked start, `Apply.applyVoid` batching, two-level exception policy.
- [ ] MVar blocked-indefinitely classification with S-6 roots and staged pass-before-deadlock coupling on the MVar deadlock path.
- [ ] `performMajorGC`/`performBlockingMajorGC` routing to the HRP trigger (RTS-intrinsic `ccall`, owned here).
- [ ] Trigger policy, metrics (pause, edge count, fixed-point rounds, retention), diagnostic bundles, and bounded failure behavior.
- [ ] One small contract ADR ("HRP production contract": root classes, liveness inputs, pass triggers and bounds, pass placement, memory-order rows incl. the ADR 0013 §3 rows for the weak state word, registry, finalizer queue, and mark state), reviewed once under OD-A (review-state move + `review-*` tag in the same batch) before activation (OF-5).
- [ ] D2a/D4b/D5/D6/D8 differential pins with native captures, updated profile row, and the D6 capture record.

## Implementation sequence

1. Reconcile all baseline runtime object fields/roots/wait structures from the frozen master listing and fail on unclassified references; land the OF-5 contract ADR and its OD-A review.
2. Freeze the production graph model, oracle cases, trigger policy, and resource thresholds before implementation (confirm the frozen numerics; apply surface-table fallbacks only).
3. Implement global safepoint/root publication with timeout/abort and zero transitions on abort; passes run only after scheduler bounce.
4. Implement strong tracing and the key-conditioned ephemeron fixed point against the independent model.
5. Implement the weak registry with bound + automatic trigger, atomic LIVE→DEAD transitions, and last-pass-bit reads.
6. Implement finalizer fibers, batch application, and the exception policy.
7. Implement MVar classification, staged pass-before-deadlock coupling, `performGC` routing, and the trigger/metrics layer.
8. Run differentials, race litmus, randomized graphs, and adversarial review; pin D2a/D4b/D5/D6/D8; hold D1/D3/D4a/D7 green. D6 pins here or the stop condition fires (no open-ended deferral).

At each step, keep the tree buildable, preserve failing reproducers, and commit a coherent milestone before starting a dependent step.

## Multi-agent decomposition

- Writer A: trace descriptors/root publication/global safepoint/HRP core.
- Writer B: weak transitions/finalizer fibers/MVar classification/deadlock coupling/`performGC` routing after descriptors freeze.
- Oracle/reviewer: independent graph model, differential captures/pins (incl. DEAD MVar rows), and read-only concurrency/reachability review.
- Governor owns root classification, trigger policy, the D6 capture gate, the descriptor schema, the surface-table fallbacks, and support statements.

Every delegated run uses a fresh context, isolated worktree/branch, non-overlapping lease, sanitized environment, hard budget, structured task/report schema, and independent governor review. Delegated agents may not merge, push, edit goal criteria, alter protected expected results, or spawn further agents.

## Acceptance criteria

Frozen 2026-10-01 in this revision, BEFORE any Goal 0027
implementation work. Any post-result change requires an explicit,
separately committed revision with rationale (AGENTS.md; INV-TEST-003).

Frozen numerics (G-7; ADR 0013 §5 pattern; bounds from native capture
or RESOURCE-BUDGETS, never from JVM runs): master seed `0x00060027`;
each race litmus / randomized-graph run uses
`seed = master XOR (id << 16)` with N = 1,000 deterministic iterations
and zero forbidden outcomes; failing plants ship with every litmus.
D2a firing bound: 120 s wall-clock from key-drop to observed MVar
signal, both targets. Registry loop: N = 100,000 `mkWeak#`-and-drop
iterations with no `performGC`, live registry entries ≤ 4,096 at
every observation. Per-pass caps: wall-clock 30 s per attempt
(exceeding aborts the pass with zero transitions plus an incident),
edge visits ≤ 4× the frozen live-edge count, fixed-point rounds ≤ 64.
Stress peak-RSS ceiling: the RESOURCE-BUDGETS host-memory percentages
(soft 70%, stop 80%, hard 88%) with peak RSS recorded; no absolute
host-specific claim. Frozen host-GC config set: (a) provocation
disabled, (b) default G1, (c) ParallelGC, (d) SerialGC — vacuous with
respect to host-GC loss while the registry is strong (G-12.2).

- [ ] Every runtime Java reference field in the frozen baseline (code-enumerated at `693ab7fb`, StablePtr/MutVar/HsArray/TVar included) is classified and validated; deliberate unclassified fields fail the build/tests; a pass meeting an object kind with no descriptor aborts with zero transitions.
- [ ] Global semantic stop either publishes every capability state within bound or aborts with zero semantic transitions (proven by timeout-injection tests). The pass runs only after every fiber, including the caller, has bounced to the scheduler (BLOCK-resume per 0024); in-flight messages from foreign threads (`DeviceWorker`, `TimerService`, `NioWait` queues) are drained or traced as roots at the safepoint; finalizers are scheduled after the pass, never run while tracing locks are held (negative test).
- [ ] Java-local negative (G-6): a program holding a key live only across the `performMajorGC` call (post-call use, no other root) observes `Just` on the JVM exactly as on native.
- [ ] D4b: key dropped + bounded HRP/GC loop → `deRefWeak#` is `Nothing` on both native and JVM; a `performMajorGC`-driven variant proves the routing; D1/D3/D4a/D7 stay green (no slice-1 regression, G-9).
- [ ] Exactly-once: D8 set-complete on both targets; the pass-vs-`finalizeWeak#` race litmus yields exactly one winner across the frozen seed set (master `0x00060027`, N = 1,000, zero double-wins); double-`finalizeWeak#` still returns single-shot.
- [ ] Finalizer fibers: D2a eventual firing on both targets within 120 s; fibers enter through the scheduler as RTS fibers and start unmasked (proven by a `throwTo`-during-finalizer differential matching native).
- [ ] D5 green on both targets: default handler completes normally; recording handler observes exactly one exception.
- [ ] FORK-8 staged: the MVar deadlock path forces an HRP and runs resulting finalizer fibers before declaring `BlockedIndefinitely`; fibers blocked on `TimerService`/`NioWait` are treated as externally reachable (negative, G-12.3).
- [ ] MVar classification (OF-1, moved verbatim from 0012): "Blocked fiber self-retaining MVar and mutual MVar cycles receive correct blocked-indefinitely behavior without losing catchable continuations" and "Externally reachable resources prevent false blocked-indefinitely delivery"; a reachable `ThreadId` keeps its fiber (S-6 arms A/B/C); DEAD-001..008 MVar rows match oracle expectations.
- [ ] D6 captured and pinned before the completion record, with program, RTS config, seed, and observed outcome; if the oracle-capture gate has not passed by the differential step, the stop condition fires (deadline, no open-ended deferral). The INV-COMP-003 oracle RTS configuration is named for every D-program (D1, D2a, D3, D4a, D4b, D5, D6, D8), not only D6.
- [ ] Chained, inactive-cycle, resurrection, and repeated-pass ephemeron cases match the oracle/reference model under all evaluation orders (A-09); key liveness follows Thunk INDIRECTION; (a) a dead key whose value alone reaches a second weak's key kills the second key in the same pass; (b) a static/CAF key never dies (G-11).
- [ ] Registry bound (OF-2): the frozen 100,000-iteration `mkWeak#`-and-drop loop with no `performGC` keeps live registry entries ≤ 4,096 at every observation; the automatic trigger fires (e.g. pass when the registry doubles since the last pass, or the governor-frozen equivalent).
- [ ] Death is observable with no host-GC hint (HRP-only decider); the suite passes with host GC provocation disabled and across the frozen host-GC config set without timing-sensitive asserts.
- [ ] HRP pause, edge count, fixed-point rounds, and retention are measured against the per-pass caps; hard resource limits and timeout incidents work; every bounded retry loop carries a wall-clock cap.
- [ ] The slice-1 profile row is updated to the landed behavior; no `java.lang.ref` appears in the decider path; no claim exceeds the recorded evidence or the single-carrier regime.
- [ ] No unresolved critical/high reachability, premature-clearing, leak, false-deadlock, finalizer, or safepoint finding.

A criterion is not satisfied by source presence or an agent assertion. Record exact executable evidence, artifact hashes, and test IDs. Do not waive a failed criterion merely to continue the roadmap.

## Test and evidence matrix

- [ ] All Goal 0001 reachability cases (as oracle expectations, not copied code).
- [ ] D2a/D4b/D5/D6/D8 native-vs-JVM differentials with frozen programs, configs, seeds, and bounds; D1/D3/D4a/D7 no-regression runs.
- [ ] DEAD-001..008 MVar rows as oracle expectations.
- [ ] Double-finalize and pass-vs-explicit race litmus (failing plant included; frozen seeds).
- [ ] Independent/random graph reference model, including ephemeron order-independence (frozen seeds).
- [ ] Unclassified-field, unknown-kind fail-closed, and safepoint-timeout/abort negatives.
- [ ] Java-local-across-`performGC` negative; post-pass finalizer-scheduling negative.
- [ ] MVar deadlock-probe positives and reachable-resource negatives (incl. `TimerService`/`NioWait`, S-6 arms).
- [ ] Registry-bound loop (100,000 iterations, ≤ 4,096 live entries).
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

1. Interface map + frozen object/root/graph/trigger contract + OF-5 contract ADR and its OD-A review.
2. Add trace descriptors/root publication.
3. Add safepoint protocol with scheduler-bounce placement.
4. Add strong/fixed-point tracer.
5. Add weak registry (bound + trigger)/transitions.
6. Add finalizer fibers/exception policy.
7. Add MVar classification/deadlock coupling/`performGC` routing/trigger/metrics.
8. Differentials (D6 pins here or stop fires), review, completion record.

Commit with `Moritz Angermann <moritz@zw3rk.com>` and no LLM/tool attribution. Do not push.

## Completion record

- **Outcome:** pending
- **Prerequisite commits/artifacts verified:** pending
- **Initial active-goal commit:** pending
- **Final commit:** pending
- **Commits:** pending
- **Interfaces and protected paths reconciled:** pending
- **Delegated runs, branches, budgets, and integration verdicts:** pending
- **Independent reviewer and findings:** pending
- **Exact commands and results:** pending
- **Positive/negative/regression/differential/stress tests:** pending
- **Oracle/profile/source/artifact hashes:** pending
- **CPU/RSS/disk/process/model/log use:** pending
- **Infrastructure retries/incidents:** pending
- **Defects and permanent regressions:** pending
- **Architecture/security/licensing decisions:** pending
- **Target-defined/unsupported behavior introduced:** pending
- **Remaining uncertainty:** pending
- **Detached clean-checkout result:** pending
- **Next permitted goal or remediation:** pending
