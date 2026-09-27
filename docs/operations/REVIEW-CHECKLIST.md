# Integration and adversarial review checklist

## Scope and provenance

- [ ] Active goal and exact base/integrated commits recorded.
- [ ] All changed paths are allowed and leases did not overlap.
- [ ] No goal/ADR/oracle/profile/threshold change was smuggled into an implementation slice.
- [ ] New dependencies have immutable source, hash, license, purpose, and lockfile changes.
- [ ] No generated binary/log/cache/secret/session/worktree artifact is committed.

## Spec-union

- [ ] Re-pin GOAL-0024 freeze and run test_normative_documents_frozen.
      `docs/architecture/GOAL-0024-COMPILER-ABI-FREEZE.md` must name the
      current `SPEC_ABI` and production row count, and
      `tests/foundation/test_normative_documents_frozen.py` must pin that
      text, in the same integrate batch as `primops/**`.

## Compiler/IR

- [ ] No Cmm/native RTS assumption entered JSTG.
- [ ] RuntimeRep, arity, tail position, symbols, trace descriptors, and safe points validate independently.
- [ ] Unknown required features fail closed.
- [ ] Deterministic output does not depend on paths, times, process IDs, hash iteration, or compiler uniques.
- [ ] Unsupported forms diagnose rather than approximate.

## Bytecode/JVM

- [ ] Every class verifies with all required tools.
- [ ] Method/class/constant-pool limits are handled before emission.
- [ ] Stack-map frames and exception edges are correct.
- [ ] No class-per-closure/metaspace leak introduced without measurement.
- [ ] CAF evaluation is not in `<clinit>`.
- [ ] No Unsafe/JNI/private JDK API or forbidden thread API appears without ADR.

## Stack/laziness/exceptions

- [ ] Every semantic continuation is explicit at safe points.
- [ ] Direct-call depth is bounded and force-bounces for inspection/delivery.
- [ ] Hidden-live-Java-local assertions/tests remain active.
- [ ] Thunk claim/update/black-hole waiter races are covered.
- [ ] Async/noDuplicate cases cannot replay effects or wedge black holes.
- [ ] Haskell logical overflow is independent of host overflow.

## Concurrency/JMM

- [ ] Every mutable field has documented access modes and happens-before rationale.
- [ ] Cancellation removes waiters/watches exactly once.
- [ ] `throwTo` rendezvous/masking/target-death cases are covered.
- [ ] Deterministic model and multi-capability stress both pass.
- [ ] No Java interruption/monitor behavior is accidentally promised as Haskell semantics.

## Reachability/GC

- [ ] True and administrative roots are distinct in code and tests.
- [ ] Every reference field has a trace classification.
- [ ] Cyclic/chained weak and blocked-resource cycles are tested.
- [ ] Incomplete global safepoint cannot transition weak/deadlock state.
- [ ] Finalizers are scheduled outside trace locks and exactly once per contract.
- [ ] Admin retention, pause, and mark-set metrics are bounded.

## FFI/native

- [ ] Library path/hash allowlist is enforced.
- [ ] Pointer/segment/callback owner and close state are explicit.
- [ ] Native-thread callbacks attach/detach and register roots.
- [ ] safe/unsafe/interruptible/bound-thread scheduler behavior is tested.
- [ ] Private RTS/Cmm/foreign-prim/assembly is classified, not hidden.
- [ ] Negative lifetime tests cannot crash outside the sandbox.

## Tests/oracle

- [ ] A defect has failing-first regression plus adjacent positive/negative coverage.
- [ ] Raw native/JVM outputs are retained before normalization.
- [ ] Normalizers cannot hide crash, timeout, duplicate effect, verifier failure, or semantic difference.
- [ ] Implementation and protected expected-result ownership are separated.
- [ ] Full affected historical corpus passes after narrow tests.
- [ ] Flakiness has a cause; retries do not substitute for diagnosis.

## Security/resources/cleanup

- [ ] Child environments are sanitized; no secret/auth path is exposed.
- [ ] Untrusted fields use argv execution, not shell interpolation.
- [ ] Generated programs have network/filesystem/process/resource bounds.
- [ ] No orphan process/thread/socket/selector/worktree/lock remains.
- [ ] CPU/RSS/disk/log/model use is recorded and within caps.
- [ ] Critical/high findings are resolved or goal remains incomplete.
