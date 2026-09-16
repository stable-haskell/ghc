# Groundwork 2/4 — INV-RTS-004 Memory-Ordering Plan for Goal 0006+

**Date:** 2026-09-16 · **Status:** research draft for governor/operator review (not a decision; INV-RTS-004 says ordering commitments are ADR material)
**Anchors:** `AGENTS.md:58` (INV-RTS-004: "Mutable closure state uses documented VarHandle/JMM ordering and litmus tests. Do not casually strengthen or weaken semantics without an ADR."), `docs/architecture/RTS-SEMANTICS.md:66-108`, `docs/adr/0012-dispatcher-execution-abi.md`, `docs/adr/0004-runtime-owned-scheduler.md`, `goals/0006-lazy-closures-paps-blackholes-cafs.md`.

**Headline:** Today every mutable RTS field is *implicitly* confined to the launcher thread, with exactly two documented exceptions — no memory-order statement exists for any field, and the memory-order table that `RTS-SEMANTICS.md:98-108` requires does not exist yet. Goal 0006 introduces the first mutable closure state; this document proposes (1) a confinement contract to record **now**, (2) the future mutation points and a proposed ordering table with weaken/strengthen consequences, (3) a litmus-harness design that satisfies the repo's dependency, budget, and controls policies with zero new dependencies, and (4) the exact points where an ADR becomes mandatory.

---

## A. Current mutable-state inventory

All FACT unless labeled. The whole runtime executes on one launcher thread: `jvm/rts/src/ghcjvm/rts/Main.java:37-121` links, builds one `Fiber`, and calls `Dispatcher.run(f)` inline (:104). No `Thread`, `synchronized`, `volatile`, `VarHandle`, or atomics anywhere under `jvm/` (grep: doc hits only). INFERENCE: all "confinement" is *implicit*, not contractual — the gap INV-RTS-004 asks to close before 0006.

### Fiber.java
| Field | Lines | Status |
|---|---|---|
| `public final long[] w`, `public final Object[] r` | :19, :21 | element-mutated by block code; public, plain; confinement implicit; live-extent rule documented per field-group in class javadoc :13-15; `takeR` read-and-clears :142-146 |
| `private long[] ws / Object[] rs` | :23-24 | replaced on growth in `reserve` :82-87 (`Arrays.copyOf`) |
| `private int wsp / rsp` | :25-26 | push/pop :96-129 |
| `private int rhw` | :32 | **the one documented field contract** (live-extent scanning invariant, javadoc :27-32; maintained :100-105, :108-114, :181-187) — documented as a *scanning* invariant, not a memory-order contract |
| `public Info next` | :35 | current-Info register; read `Dispatcher.java:20`, written :30 and `Main.java:101` |
| `public long fuel` / `private final long fuelReset` | :38-39 | decremented by generated backedges; reset by `resetFuel()` :160-162 from `Dispatcher.java:36` |
| `public long yields`, `public long framesPushed` | :41, :43 | javadoc labels them "a test observable" (:40, :42) — stated audience, no ordering statement |
| `private final int stackLimit`, `public final boolean checking` | :45, :47 | final |
| `private String fault` | :49 | written :151-154, :72-79; read :156-158 |

### Dispatcher.java
- Safe-point loop: "Between two blocks is the only semantic safe point of this ABI version" (:6-9), implemented :15-50. YIELD arm: "The scheduler of this version resumes the same fiber" (:33-38) — the no-op resumption is what makes single-thread confinement valid today.
- Unknown-status fault :45-47 — the reserved-status firewall (BLOCK=3, ENTER=1, RAISE=5 reach it until Goals 0008/0009).

### Code.java — the one documented this-escape
`:10-14`: the generated constructor publishes `this` into its own Info table; "the linker publishes them to a fiber only after the constructor returns, on the linking thread."
**Assessment (INFERENCE): sound but incomplete as a JMM argument.** It is a confinement argument plus a post-hoc publication claim without a named happens-before edge. What actually carries publication today: (1) `Info` fields are all final with an explicit safe-publication claim (`Info.java:8-9`; fields :12-31; `fieldReps` cloned :53) — final-field freeze (JLS 17.5) covers everything reachable through an `Info`; (2) `Linker.instance()` constructs the class and the same launcher thread then runs the dispatcher (`Linker.java:251-259`; `Main.java:77-104`) — same-thread program order; (3) generated `Code` subclasses have "no mutable state … outside their constructors" (ADR 0012 :234, tested), so constructor-set fields are final-shaped. **Gap to record now:** when Goal 0009 puts fibers on carrier threads, (2) disappears and publication must be re-derived (thread-start or handoff-queue edge).

### Con.java / Info.java — immutable by construction
`Con.java`: "Fields are final" (:7); `ConN` arrays cloned, never written after construction (:124-133). `Info.java`: all fields final (:12-31); the only class whose javadoc makes a JMM-style statement — the pattern to extend to 0006's closure classes.

### Linker.java / Loader.java / Stop.java
- Linker mutable state is private instance fields (:62-73: `manifests`, `bindings`, `constructors`, `constructorReps`, `reachable`, `plans`, `planning`, `instances`, `staticValues`, `building`, `nullary`) — implicitly confined; constructor-Info interning with two-description refusal :111-114; static values memoized :269-325; nullary interning :327-334 (today's only shared-immutable-identity mechanism — the natural precedent for a CAF cell registry); cyclic-static refusal :337-340 (the refusal Goal 0006 replaces).
- Loader: single `private final Map<String, byte[]> classes` made immutable via `Map.copyOf` (:47-52); on-demand definition refused :79-83; `load()` is not synchronized — concurrent first-load would race (harmless today; a hazard if 0009 ever loads lazily on capability threads — record in the table).
- Stop.java: `private static final Stop CODE` :13 — a *runtime* class; the `<clinit>` prohibition (INV-RTS-003) applies to generated classes only (`Loader.java:108-111`). One deliberate line in the table distinguishes this from Haskell-state-by-`<clinit>`.

### Confinement verdict
Every mutable field is implicitly launcher-thread-confined, with two documented exceptions (`Fiber.rhw` :27-32; `Code.java:10-14`). `RTS-SEMANTICS.md:98-108` (§8) requires "Every mutable field is listed in a generated memory-order table" — the table does not yet exist (requirement present at :100-108; plan mention `GHC-JVM-Architecture-and-Implementation-Plan.md:242`; no table in docs/).

## B. Future mutation points (0006 / 0008 / 0009)

Grounding: thunk state machine `GHC-JVM-Architecture-and-Implementation-Plan.md:249-262`; principles `RTS-SEMANTICS.md:69-77`; object model plan :232-235; ADR 0012 :187-190.

**Goal 0006** (sequential semantics; contention via deterministic harness — goal :43; deliverable "Memory-order table and deterministic race harness" :62; sequencing "Freeze closure kinds, state transitions, field mutability, and memory order before implementation" :67; acceptance "Acquire/release/CAS choices are documented and pass litmus/stress review" :95):

| Location (new) | Writer(s) → Reader(s) | Required invariant | Source |
|---|---|---|---|
| Thunk state cell (`UNEVALUATED` → `BLACKHOLE(owner)`) | entering fiber claims via CAS → every entering fiber | Single owner claim; exactly one body evaluation; sharing observable | RTS-SEMANTICS.md:70; plan :250; goal :89-90 |
| Thunk payload (result overwrites env slots) | owner, before publishing completion → claim winner, indirectees | Observed completion ⇒ fully-written payload: owner writes payload plain, then **release**-writes state; observers **acquire**-read state. Weakened ⇒ torn thunk | RTS-SEMANTICS.md:72-73 |
| Indirection cell (`BLACKHOLE` → `INDIRECTION(value)`; external-update path plan :251) | owner on success; external updater → entry paths short-cutting chains (plan :258-262) | Convergent, monotone forwarding; never un-indirect. Single reference cell updated by `getAndSet`/CAS makes convergence atomic; host GC "will not collapse indirection chains; entry paths may shortcut safely" (plan :262) | plan :249-262 |
| BH waiter structure ("waiter structure", plan :235) | waiters registering; owner draining → owner; scheduler later | Register-then-recheck (or CAS a WAITING flag) so owner-completing-between-check-and-registration still wakes; owner wakes "all relevant contenders exactly once" (:75); cancelled waiter "cannot later be woken" (§7 :96 shape — 0006 must pre-shape for it, goal :24) | RTS-SEMANTICS.md:71, 75, 96 |
| Owner-death recovery | scheduler/harness aborting owner → next contender | "Owner death cannot wedge a permanent black hole" (:77); revert gated on owner identity; 0008 :91: interruption at every thunk/update/BH transition leaves "no wedged waiter or lost/duplicated update" | plan :255; goal 0008 :91 |
| UPDATE frame on the explicit stack | entering/updating fibers → unwinder (0008) | "explicit update frame before interruptible work" (:74); ADR 0012 reserves UPDATE frames (:187-190); goal 0006 escalation :124: "never hide state in Java frames" | RTS-SEMANTICS.md:74; goal 0006 :124 |
| CAF cells in an RTS registry | first entry; failure/retry policy | RTS-owned, never `<clinit>` (INV-RTS-003; plan :266: Java `<clinit>` "may load descriptors but may not evaluate or permanently poison a CAF"); same claim/publish protocol; replaces the today-refused cyclic statics (`Linker.java:337-340`) | goal 0006 :25, :72 |
| PAP capture | applying fiber → entry/apply paths | "representation-aware capture and generic apply" (goal :23; RTS-SEMANTICS.md:29). INFERENCE: PAP payload immutable after construction ⇒ final fields + safe publication suffice — record as an explicit row, not implicit | goal 0006 :23 |
| Fiber fields from generated code | fiber's own carrier → same fiber | Thread-confined per fiber until migration (0009) | ADR 0012 §5 :129-139 |

**Where cross-thread interference begins:** Goal 0008 — first shared cross-fiber structure (pending async request queue, delivered only at semantic bounce; goal 0008 :23-26; RTS-SEMANTICS.md:79-83), under a deterministic sender/target harness (:26). Goal 0009 — real concurrent mutation: capability run/block queues, MVar cells, `throwTo` rendezvous, fiber migration ("Add multi-capability queues/migration and VarHandle/JMM ordering", goal 0009 :73), global safepoint handshake (:62, :96).

## C. Proposed ordering table

Per `RTS-SEMANTICS.md:100-108`: each row needs writers/readers, allowed races, VarHandle mode, happens-before requirement, litmus test — and "Use the weakest mode justified by evidence only after correctness. A stronger initial mode is acceptable when documented, but cannot accidentally become an observable promise without review."

### C.1 The confinement contract to record NOW (proposed text)

> *"All mutable state of `Fiber`, `Linker`, `Loader` instances, and `Dispatcher` is confined to the single thread executing `Dispatcher.run` (launcher thread, `Main.java:37-121`). All access is plain. No field may be read or written from another thread; any future cross-thread use (fiber migration, scheduler stack inspection, async request queues — Goals 0008/0009) requires re-derivation of each field's mode under INV-RTS-004, and an ADR if the mode changes an observable promise. `Info` and `Con` are immutable and safe-published by final-field freeze (`Info.java:8-9`, `Con.java:7`); the `Code` this-escape (`Code.java:10-14`) is valid only while publication happens before the consuming thread is started, and only while generated classes keep no mutable state outside constructors (ADR 0012 :234)."*

This records today's semantics without strengthening them — the documented baseline the 0006 table starts from.

### C.2 Ordering table (0006 rows; modes are INFERENCE with reasoning)

| Location | Access mode (proposed) | Invariant upheld | If weakened | If casually strengthened |
|---|---|---|---|---|
| Thunk claim (`UNEVALUATED`→`BLACKHOLE(owner)`) | `VarHandle.compareAndSet` (or `getAndSet` of owner-stamped token + verify) | Exactly one owner; one evaluation; sharing | plain check-then-set ⇒ double evaluation (visible in `noDuplicate#` semantics; goal 0008 :92) | volatile write on every thunk entry ⇒ cost + undocumented observable promise (:108); no semantic gain |
| Owner result publication | payload plain writes; state `setRelease(state, INDIRECTION/COMPLETED)` | Acquire observation of completion ⇒ full payload (:72-73) | `setOpaque`/plain ⇒ reader sees completion before payload (torn thunk; chain short-cut reads garbage) | volatile payload fields in Java source = public JMM promise a later optimization cannot weaken without an ADR |
| Observer entry | `getAcquire(state)` | Pairs with the release | plain read ⇒ tearing as above | `getVolatile` harmless but must be documented to keep the table truthful |
| External update / indirection forwarding | single-word `getAndSet`/CAS to `INDIRECTION(value)` | Atomic convergence of concurrent updates (plan :251, :254) | two racy fields ⇒ chain short-cut observes pre-update state | n/a beyond documentation |
| Waiter registration | registration store `setRelease` (owner drains the waiter queue with `getAcquire`); then `getAcquire(state)` recheck (register-then-recheck), or CAS a WAITING flag | Resilience to owner-completion race (:71): no lost wakeup | plain registration store ⇒ owner's drain may never see the waiter (lost wakeup) even with the recheck present; skip recheck ⇒ waiter sleeps forever on a completed BH (R-005, `docs/testing/RISK-REGISTER.md:9`) | Java monitor wait-notify makes monitor semantics load-bearing — forbidden as silent semantics (goal 0006 :51) |
| Owner completion drain | `setRelease(completed)`, wake each waiter exactly once | Wake-exactly-once (:75); no wake after cancellation (:96 shape) | drain before publication ⇒ woken waiter re-reads stale state; double drain ⇒ double wake | n/a |
| Owner-death revert | CAS `BLACKHOLE(ownerToken)` → `UNEVALUATED` (token-checked) | Owner death cannot wedge a permanent BH (:77; goal 0008 :91) | unconditional overwrite ⇒ a live owner's BH is stolen ⇒ double evaluation | revert via Java interruption instead of scheduler handshake violates INV-RTS-001 (`AGENTS.md:55`) — a design error, not a mode issue |
| CAF cell | identical protocol to thunk claim/publish; cell in RTS registry (not class static) | INV-RTS-003; one evaluation; failure/retry (goal 0006 :72) | `<clinit>`-backed CAF ⇒ sticky init poisoning (R-007, RISK-REGISTER :11) | n/a |
| PAP payload | final fields, constructed-then-published ("immutable; plain final" — explicit row) | Argument order/reps preserved (goal :91) | — | volatile "for safety" = undocumented promise |
| Fiber fields (w, r, ws, rs, wsp, rsp, rhw, next, fuel, yields, framesPushed, fault) | plain; confinement per C.1 | single-carrier execution | n/a | preemptive volatile at 0006 = exactly the casual strengthening INV-RTS-004 bans — and *insufficient* for 0009 migration anyway (needs handoff edges, not volatile fields) |
| Async request queue (0008) | producer CAS-enqueue; consumer drains at bounce; release/acquire pending flag | Delivery only at safe points (goal 0008 :23; RTS-SEMANTICS.md:81) | plain flag ⇒ lost request | Java interruption as delivery ⇒ violates goal 0008 :27, :89 and INV-RTS-001 |
| Capability queues, MVar cell, throwTo ack (0009) | CAS / acquire-release per object; full table due at 0009 (goal 0009 :73) | §7 scheduler-object records (:87-96); "no waiter remains registered after cancellation … no double wakeup" (goal 0009 :94) | — | — |

**Completeness notes (from verification):** (1) goal 0006 :22 also names **selector/function thunks** — selector-thunk shortening (first entrant overwrites the selector thunk's cell with the selected field/indirection) is a 0006 mutation with a different writer/reader pair (first entrant → later field selectors); it fits the indirection-forwarding protocol but deserves its own row (same release/acquire discipline) when the 0006 table is finalized. (2) The CAF registry map itself and the transition-event diagnostics buffer (goal :59) are additional new mutable RTS state and belong as rows in the E.2 table skeleton alongside Fiber/Linker/Loader/Info/Con.

## D. Litmus harness design

### D.1 Constraints (FACT, cited)
Nix-pinned deps only, hash-pinned, network-disabled normal tests, license checked before adding (`AGENTS.md:127-132`, rule 11 :29; flake.nix:54 (`jdk = pkgs.temurin-bin-25`), :91-105 (devShell: gnumake, python312, temurin-bin-25, plus GHC/cabal/autotools for the native side) — no JVM build tool (no Maven/Gradle); a jcstress build path would be a new build-system dependency, not just a package pin). Controls doctrine: "A check is trusted only after its control is seen failing" (`GOAL-0005-FREEZE.md:57` §4); rates carry N and a bound (§3 :51-55). "No unbounded fuzzing, stress, descendants, retries" (goal 0006 :120). Goal 0006 requires "Memory-order table and deterministic race harness" (:62), "deterministic black-hole contender races" (:106), "JMM litmus/stress subset" (:109), escalation "Memory-order behavior cannot be justified" (:126). Prior art: R-013 names "jcstress/litmus and code audit" (`RISK-REGISTER.md:17`); goal 0009 :109 says "Multi-capability stress/**jcstress-style** tests" (style, not the tool).

### D.2 Options
1. **Hand-rolled deterministic litmus harness** (in-repo Java + Python unittest driver): each litmus = small actor pair driven by the 0006 deterministic wait abstraction (:43), bounded seeded iterations, allowed/forbidden outcome sets, plus a plant per litmus. No new dependency, no network, license-clean, fits `make check` and freeze §4 directly.
2. **jcstress**: purpose-built, but a Maven-built external artifact — Nix pin + license record required (GPLv2-with-Classpath-exception vs repo Apache-2.0; test-only, likely compatible, but must be recorded — INFERENCE/HYPOTHESIS); its forked-JVM/millions-of-iterations model fights the no-unbounded-stress budget (:120) and the one-heavy-build rule.
3. **Deterministic model checker / interleaving explorer** over the thunk/BH state machine — matches goal 0009 :63 ("Deterministic scheduler/model checker or trace replay harness") as the later generalization; covers interleavings a live race may never exhibit; hand-rollable, no deps.

### D.3 Recommendation
**Option 1 now (Goal 0006), with Option 3 as the deterministic contender harness, and an explicit ADR if jcstress is ever adopted (at 0009).** Goal 0006's own wording asks for a *deterministic* race harness and a litmus subset, not jcstress; goal 0009 says "jcstress-**style**"; option 1 satisfies every policy with zero new pins. Outcomes checked as "forbidden outcome never observed in N seeded iterations; permitted outcomes enumerated", N and seeds frozen per freeze §3, each litmus shipped with a plant (freeze §4). If rare races exceed hand-rolled reach, jcstress adoption is an ADR-worthy decision (dependency + license record + budget amendment).

### D.4 Concrete litmus scenarios (each with a failing plant)
1. **L1 release-publish update**: owner writes payload (one word, one ref), `setRelease(state, INDIRECTION)`; contender `getAcquire(state)` reads and asserts payload consistency. Forbidden: completed observed with stale/null payload. Plant: `setRelease` → `setOpaque`; probabilistic control — bound N, record evidence (freeze §3).
2. **L2 single-owner CAS claim**: two contenders enter one thunk; assert evaluation count == 1 and both observe the same value (goal :89-90). Plant: CAS → check-then-set ⇒ double evaluation counted.
3. **L3 waiter registration vs owner completion**: harness interleaves contender-check → owner-completes-and-drains → contender-registers. Required: contender either re-reads completion (acquire) or is woken exactly once; never blocks. Plant: owner skips the drain, or contender skips the recheck ⇒ wedge; bounded harness wait converts to deterministic failure (R-005).
4. **L4 owner-death revert**: abort the owner at the BH transition (0008-shaped injection per goal 0008 :104); second contender enters. Required: BH reverts (or surfaces the exception, plan :255); never a permanent BH. Plant: remove the revert path ⇒ timeout detects the wedge.
5. **L5 CAF single evaluation, no `<clinit>`**: two contenders enter a CAF; assert one evaluation, RTS-registry state, shared value. Plants: (a) CAS → check-then-set ⇒ double evaluation; (b) planted `<clinit>`-backed CAF ⇒ static-check audit fails (goal :63), mirroring freeze §7.8's control style (:293-294).
6. *(Optional L6)* **Indirection forwarding convergence**: owner and external update race on one thunk; both `getAndSet` the same value; contender short-cuts and observes a converged value (plan :251, :259, :262). Plant: split value/state into two racy fields without the release/acquire pair ⇒ torn intermediate observable.

## E. Sequencing and ADR triggers

**Design now (literally 0006's commit 1 — goal :67, :134 "Freeze closure/state/memory-order contract"):**
1. The confinement contract (C.1) — documented baseline without strengthening.
2. The memory-order table skeleton for `Fiber`/`Linker`/`Loader`/`Info`/`Con` rows in the format `RTS-SEMANTICS.md:100-106` prescribes (goal deliverable :62).
3. The thunk/BH/indirection/CAF state machine + VarHandle order table (protected surface, goal :49).
4. The deterministic wait-abstraction interface (goal :43, :71) — designed so BH waiters are "prepared for later scheduler integration" (:24) and 0009's queues reuse it.
5. The litmus-harness decision (D.3) and plant list (D.4), frozen before implementation (freeze doctrine: "A result cannot choose the bar it is measured against", `GOAL-0005-FREEZE.md:8`).

**Build at 0006:** closure-derived mutable classes with frozen fields; thunk claim/update/indirection; PAP; CAF registry; minimum UPDATE-frame substrate (escalation :124); litmus harness + plants; deterministic contender harness; transition-event diagnostics (goal :59, :73).

**ADR becomes mandatory when (FACT triggers, INFERENCE mapping):**
1. Any mode change altering an observable promise — strengthening (volatile/synchronized where the table says acquire/release; monitor-based waits) or weakening (opaque/plain where acquire/release is documented). `RTS-SEMANTICS.md:108` reserves this to review; INV-RTS-004 names the ADR.
2. Adopting jcstress or any test dependency (new pin + license record; rule 7 adversarial review).
3. Cross-thread publication of fibers/Code (Goal 0009): fiber migration voids launcher-thread confinement and re-grounds the `Code.java` this-escape; the full memory-order ADR belongs at 0009's step 5, extending — not replacing — the 0006 table.
4. Owner-death recovery needing machinery beyond the minimum substrate (escalation :124 forces explicit frames or a dependency revision with Goal 0007).
5. Java interruption / Loom creeping into delivery or blocking semantics (INV-RTS-001; ADR 0004 bounds :8, :24-28 — automatic ADR).
