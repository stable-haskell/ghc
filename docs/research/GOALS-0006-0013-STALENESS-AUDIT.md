# Groundwork 3/4 — Staleness Audit of Blocked Goal Files 0006–0013

**Date:** 2026-09-16 · **Status:** research draft preparing an explicit, separately-committed refresh (AGENTS.md:101 discipline). This document proposes; it does not edit any goal file.
**Frame:** All eight goal files were created 2026-08-20 (last git touch of e.g. `goals/0006-*.md`: `3b26349e`) and are unedited since, while the tree gained ADRs 0010/0011/0012, the V2.7 interface amendment (`6509ac68`), the Java compiler as normative backend, and known open findings F2/F4.

## 0. The current-tree reference frame (what changed after the goals were written)

1. **FACT** — ADR 0010 (2026-09-14): frontend = GHC API driver on the Goal 0020 oracle's `ghc` library, exporting **JSTG v2** with bodies; "The JSTG v1 spec, validator and adapter stay frozen as Goal 0002 and 0003 records" (`docs/adr/0010-*.md:227-228`).
2. **FACT** — ADR 0011 (`docs/adr/0011-*.md:34-51`): one Java 25 program compiles JSTG v2 → classfiles; "The Goal 0004 Python backend is frozen. It gets no new features…" (item 5); "Python keeps three roles: the JSTG v2 validator, … the test and differential harness; and repository tooling. Python does not lower or emit code" (item 4). Naming: frozen backend `ghcjvm.p{profile}.{module}` (`backend/naming/names.py:16`) vs normative `hs/{unit}/{module}` (`Codegen.java:152-154`). Retirement still a pending proposal; `backend/` still gated in `make check` (`Makefile:106`).
3. **FACT** — ADR 0012: dispatcher ABI, two-lane `Fiber`, statuses CONTINUE/RETURN/YIELD/DONE/FAULT, "any other status as FAULT until the goal that implements it" (:80-82; `Abi.java` already defines `BLOCK=3` with no dispatcher handling — the placeholder is live); safe points (:129-139); segmentation/underflow/`StackOverflow` deferred to Goal 0007 (:141-149); "Goal 0006 owns static closures and CAFs" and "`Info` reserves kinds" (:162-166); live extent kept "exact for the reachability work of Goal 0012" (:196-198); register capacity fixed, overflow-to-stack undesigned (:223-225).
4. **FACT** — V2.7 interface hashes landed (`docs/spec/JSTG-V2.md:85-99`); profile pins `jstg-2.0-draft`, `rts_abi ghc-jvm-rts-0.2-draft`, `jdk-25`, `stable-ghc-9.14` @ `2c2ebfa8…`, `integration_route: ghc-api-stg-hook` (`profiles/initial-profile.json:3-15`).
5. **FACT** — F2 ("documents from different frontend runs can disagree on a cross-module call's representations undetected", `goals/0022-*.md:449-452`) and F4 ("register overflow in a join or continuation refuses the whole module", :453-454) remain open **in Goal 0022's record**, but Goal 0005's work has since closed the analogous defects in the shipped compiler: F2-analog "call-site representations across modules | closed | `ca65d7fa`; N10StaleDocument" and F4 "register overflow … | closed | `f6e6aba3`; N08 cases" (`oracle/0005/AC-STATUS.md:38-39`), plus the stale-constructor cross-module refusal (`60f0f6a4`) and interface-hash checks (`6509ac68`).
6. **FACT** — Gate known-inputs: Goal 0021's mode-1 flaky member makes `make check` "a sample from a gate that fails about one run in four" (`goals/0022-*.md:457-462`); Goal 0020 provenance tripwire (`goals/0020-*.md:277-279`).
7. **FACT** — ADR 0004 updated post-goal-creation: "ACCEPTED WITH BOUNDS; confirmed by Goal 0001 (2026-09-05)" (`docs/adr/0004-*.md:3`): carrier threads / RTS fibers / Loom only for isolated blocking helpers, never for `ThreadId`/masking/`throwTo`/interruptibility/scheduling/reachability (:8); S-6 falsification bounds: "a reachable `ThreadId` is a TRUE SEMANTIC ROOT … NECESSARY BUT NOT SUFFICIENT", asserted only at `-threaded, -N1, MIO, copying GC, -O0`, silent on `-N>1`, `mkWeakThreadId`, `StablePtr`, `threadStatus` (:20-29).
8. **FACT** — ADR 0003 is the reachability ADR ("CONFIRMED WITH BOUNDS by Goal 0001"; packed-guest-heap prohibition stands, `docs/adr/0003-*.md:3,14`); semantic roots include "runnable/current fibers and their explicit live state" (`REACHABILITY-AND-GC.md:28-29`).
9. **FACT** — Goal discipline: no goal 0006–0013 has started, so no criterion has observed results; refresh is still a deliberate, separately committed change (`AGENTS.md:101`).
10. **FACT** — All eight goals cite only `docs/operations/RESOURCE-BUDGETS.md` and existing `make` targets; no goal names the actual pins — a gap, not an error.

## 1. Per-goal audits

### Goal 0006 — Lazy Closures, PAPs, Black Holes, CAFs — stale: 6 — criteria: refresh-only
- **Vehicle unnamed (most consequential):** add implementation vehicle = `jvm/compiler` + `jvm/rts` per ADR 0011/0012 ("Goal 0006 owns static closures and CAFs"; reserved `Info` kinds); Python backend frozen, not a surface; naming `hs/{unit}/{module}`.
- Line 43: "contention can use deterministic harness/runtime wait abstraction" → now concretely the dispatcher's YIELD/BLOCK safe-point statuses (ADR 0012 §2/§5; `Abi.java:22` defines BLOCK=3, currently faulting).
- Line 25: CAF registry deliverable should cite ADR 0012 §1 + the inherited linker cycle refusal it replaces (`docs/adr/0012-*.md:160-164`).
- Line 124 (escalation): "unimplemented explicit frames" is stale — the Fiber explicit stack exists; the escalation narrows to "implement the minimum additional frame kind (UPDATE) on the existing Fiber explicit stack" (refinement, not weakening). The rewritten text must retain the original's "never hide state in Java frames" clause and the Goal-0007 dependency-revision alternative.
- Missing known inputs: F2/V2.7 (cross-module constructor descriptors = the skew-sensitive surface; detection landed per `oracle/0005/AC-STATUS.md:38-39,159`); F4 per-binding refusal to preserve; flaky gate; provenance tripwire. (Note: :25 is a *hypothesis* line; the CAF-registry deliverable is :60 — cite the deliverable when refreshing.) Also minor: :22/:72 leave "the profile" unnamed — now `profiles/initial-profile.json`.
- Line 115 (budget): add the pins this goal freezes against (`jdk-25`, `stable-ghc-9.14`, `jstg-2.0-draft`, `ghc-jvm-rts-0.2-draft`, `profiles/initial-profile.json:3-15`).

### Goal 0007 — Explicit Stack and Synchronous Exceptions — stale: 7 — criteria: refresh-only (+1 flagged wording refinement)
- Line 13 context: "Goal 0006 may use a minimal update frame" premise superseded — Goal 0022 already ships the explicit two-lane Fiber stack with configured limit and typed FAULT (ADR 0012 §2/§6). Reframe: this goal "adds segmentation/underflow frames, the remaining frame kinds, and turns the typed stack-limit FAULT into Haskell's `StackOverflow` — exactly the deferral ADR 0012 §6 records."
- Line 71 sequence item 3: "Migrate all existing continuation/update/apply paths off unique Java-frame state" is vacuous — no such Java-frame paths exist. Replace with "Extend the Fiber stack lanes and frame layout with the full frame inventory … and add segmentation/underflow (ADR 0012 §6)."
- Lines 21-23: add the two-lane layout constraint + constant-Java-depth invariant the new frames must preserve (ADR 0012 §3/§4); line 25 is the StackOverflow hypothesis.
- Line 93 criterion: "accelerator-depth exhaustion" wording now collides with ADR 0012's defined meaning of "accelerator" (direct-call); refine to "Java-stack-depth exhaustion" — **flagged as a criterion wording change requiring explicit rationale in the refresh commit**; semantics unchanged.
- Line 62 + ADR 0012 §6 bound: stack-limit default is frozen ("must not refuse any corpus program that native GHC runs with default RTS flags", :146-149; default 64,000,000 slots/lane, `profiles/initial-profile.json:19`).
- Missing known inputs: F4 is this goal's design obligation (register-overflow-to-stack design, ADR 0012 :225); flaky gate; provenance tripwire; protected oracle = Goal 0020-bound with tripwire.

### Goal 0008 — Asynchronous Exceptions — stale: 4 — criteria: refresh-only
- Lines 45/95: the "declared poll profile" now exists concretely — `poll_fuel: 65536` (`profiles/initial-profile.json:18`), backedge decrement + YIELD at zero (ADR 0012 :133-138); 0008 is co-owner of YIELD semantics ("Scheduling semantics stay with Goals 0008 and 0009", :138). Name these as frozen inputs.
- Line 27: no-Java-interruption rule is ADR 0004's (:10) — cite it.
- Line 43 non-goal: note the pre-0009 scheduler placeholder is literally "resumes the same fiber" (ADR 0012 §2) — the deterministic sender/target harness must not assume more.
- Missing known inputs: flaky gate (100+ case runs); provenance tripwire; F2/F4 as bounds on new generated forms.

### Goal 0009 — Scheduler, Capabilities, MVars, throwTo — stale: 5 — criteria: refresh-only
- Lines 13/45: name ADR 0004 accepted-with-bounds (carrier threads, RTS fibers, Loom restricted) instead of an unanchored rule.
- **Missing S-6 inheritance (most consequential):** the reachable-`ThreadId` semantic-root result and its explicit configuration bounds (ADR 0004 :20-29) must be stated as inherited constraints — they also feed Goal 0010's thread-identity tests and Goal 0012's root classification.
- Dispatcher handoff: Goal 0009 implements the reserved BLOCK status (`Abi.java:22`; no dispatch today; ADR 0012 :80-82, :189 "the scheduler uses YIELD and BLOCK at the same safe point") — add to hypotheses/deliverables.
- Line 17 (minor, same pattern as 0007:13): "runtime-owned fibers" as an 0009 objective reads as if the fiber substrate were new — Goal 0022 already ships the two-lane Fiber (ADR 0012 :226-227); 0009 *extends* it (migration, queues).
- Line 26: concretize the safepoint-handshake substrate as the dispatcher transfer safe point (ADR 0012 §5).

### Goal 0010 — STM, Sparks, Timers, NIO, Bound Threads — stale: 3 — criteria: refresh-only
- Lines 25/51/96: bound threads = ADR 0004's carrier decision; native-thread-identity claims inherit ADR 0004's explicit silences (`threadStatus` etc., :29); reachability-metadata shape = the trace-descriptor/edge-classification regime over kernel structures (ADR 0012 :196-198; `REACHABILITY-AND-GC.md:28-29`; Goal 0012 owns the descriptor schema).
- Missing known inputs: flaky gate; provenance tripwire.

### Goal 0011 — Primitive Memory, Arrays, Atomics, Addresses — stale: 4 — criteria: refresh-only
- Vehicle unnamed: add `jvm/compiler` (Primops lowering; unsupported-primop refusal `Primops.java:64`) + `jvm/rts` value shapes (ADR 0012 §7 "fixed family of field-shape classes", :152-155; `Con.java`) — extending that family is an ABI-visible decision reserved for later goals; frozen backend excluded.
- Representations: driven by JSTG v2 per-binding/argument/result PrimRep lists (ADR 0010 §3 :139-146; `jstg-2.0-draft`).
- Missing known inputs: F2/V2.7 (representation agreement for array-bearing modules); F4 (arity-heavy atomics vs 32/lane capacity, per-binding refusal); flaky gate (JMM litmus in `make check`); provenance tripwire.
- Line 52: add ADR 0011's `java.base`-only corollary (:40-42) as the compiler-side form of the no-Unsafe rule.

### Goal 0012 — Semantic Reachability, Weak Pointers, Finalizers, Deadlock — stale: 5 — criteria: refresh-only
- Line 13: "Goal 0001 selected or revised the reachability architecture" → **ADR 0003** ("CONFIRMED WITH BOUNDS by Goal 0001"), packed-heap prohibition standing (:3, :15-17).
- Lines 43/50: "Goal 0001 ADR" → "ADR 0003" (the disposition is recorded inside ADR 0003); keep the artifact pointer.
- **Root substrate (most consequential omission):** the descriptor sweep now has a concrete subject — the Fiber live extent (ADR 0012 :76-79, :196-198) and "runnable/current fibers and their explicit live state" as semantic roots (`REACHABILITY-AND-GC.md:28-29`); also, the kernel's linker already runs a reachability pass for link ordering (ADR 0012 :161-163) — Goal 0012 productionizes a pass the kernel depends on.
- ADR 0004 S-6 inheritance for thread-handle roots, with the pinned-oracle configuration bounds.

### Goal 0013 — Primop Completeness and Boot Libraries — stale: 6 — criteria: **1 explicit revision needed**
- Line 59 deliverable: "Runtime/backend implementations" is now wrong — replace with "Compiler (`jvm/compiler`, primop lowering in `Primops.java`) and runtime (`jvm/rts`) …; the Goal 0004 Python backend is frozen and receives nothing."
- **Line 94 criterion (FLAG: explicit revision with rationale required):** "Zero-width state and flattened products/sums preserve the JSTG/JVM ABI" was written when "JSTG" could only mean v1. Refine to: "…preserve the JSTG v2 and `ghc-jvm-rts` ABIs (V2 rules; ADR 0010 §3 representations)" — naming refinement, same strength; the refresh commit must quote the AGENTS.md:101 rule and carry the rationale.
- Line 91: concretize the inventory pin (`stable-ghc-9.14` @ `2c2ebfa8…`; `make native-ghc-provenance` tripwire; extractor precedent `Primops.java:27`).
- Line 23: add that the bootstrap runs under the Goal 0022 route and that GHC 9.14's `$trModule`/`$tc…` Typeable-on-`Addr#` bindings appear in every module (ADR 0012 :35-38) — known workload shape (and today's admission refuses `Addr#` string literals: the bootstrapper waits on 0006-adjacent support).
- Lines 126-129 escalation: add ADR 0011's no-third-party-dependency rule (:40-42).

## 2. Cross-cutting checks

- **Dependency edges verified consistent (FACT):** goal-file `Depends on`, `state/goal-state.json` `depends_on`, and `goals/INDEX.md` agree for 0006–0013 and downstream (0014/0015 → 0013; 0016 → 0013+0014+0015). No edge needs change. HYPOTHESIS for the operator: consider adding Goal 0022 as a *direct* dependency of 0006 (0006 extends the 0022 kernel's Info/frame ABI directly; today only transitive via 0005).
- **JSTG v1 exposure minimal (FACT):** none of the eight goals references v1 artifacts; the only JSTG mention is Goal 0013's line 94 criterion.
- **Prompt files adjacent (FACT):** `goal-prompts/0006…0013` were generated from the same 2026-08-20 text; the refresh must regenerate them in the same commits or the two will diverge silently.

## 3. Summary and recommended refresh order

| Goal | Stale | Criteria | Character |
|---|---|---|---|
| 0006 | 6 | refresh-only | vehicle, ADR-0012 scoping, known inputs |
| 0007 | 7 | refresh-only (+1 flagged wording) | superseded Java-frame premise; §6 deferrals; F4 design |
| 0008 | 4 | refresh-only | concrete poll profile; ADR 0004 citation |
| 0009 | 5 | refresh-only | ADR 0004 bounds + S-6; BLOCK handoff |
| 0010 | 3 | refresh-only | carrier/identity bounds; descriptor shape |
| 0011 | 4 | refresh-only | vehicle; v2 reps; F2/F4 |
| 0012 | 5 | refresh-only | ADR 0003 naming; live-extent substrate; S-6 |
| 0013 | 6 | **1 explicit revision** (line 94) | backend naming; v2/RTS ABI; pins |

**Refresh series (separately committed, per AGENTS.md:101; no weakening anywhere):**
1. Commit 1 — Goals 0006–0008: common "current frame" block (ADR 0010/0011/0012, V2.7, F2/F4 status incl. Goal 0005 closures, flaky gate, provenance tripwire, pins), then per-goal refresh in chain order.
2. Commit 2 — Goals 0009–0010: ADR 0004 bounds + S-6 inheritance, BLOCK handoff, carrier/identity bounds.
3. Commit 3 — Goals 0011–0012: vehicle + live-extent substrate + ADR 0003 naming.
4. Commit 4 — Goal 0013, including the flagged criterion-94 revision with quoted rationale.
5. Commit 5 — regenerate `goal-prompts/0006–0013`; optionally the 0006→0022 direct dependency edge (operator decision); `updated_at` bumps if convention treats refreshes as state updates (the `goal-status-consistency-check` compares statuses only, which do not change).

**Explicitly not proposed:** any change to thresholds, case counts, protected surfaces, non-goals, or escalation structure; any weakening of the frozen backend's status; any change to F2/F4's open status in Goal 0022's completion record (that record is an artifact and stays as written).
