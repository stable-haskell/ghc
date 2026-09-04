<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0001 — frozen experiment questions and decision criteria

Reconciliation gate item 6. Governor-owned. Written and committed **before any
implementation**, so that no criterion can be shaped by a result.

**Binding rule.** Once this file is committed as part of Goal 0001's activation,
a criterion may be changed only by an explicit invalidating revision that (a)
names the criterion, (b) states what was learned that invalidates it, and (c) is
committed as its own change with the reason visible. Editing a threshold after
seeing a measurement is prohibited, and a result obtained under a criterion that
was later edited is void, not merely re-graded.

**Why this exists.** Twice in Goal 0020 an intermittent process was declared
closed because one draw came back clean. A criterion invented after the fact
cannot detect that error, because it is fitted to the draw that was seen.

---

## 0. Rules that bind every experiment below

- **R1 — a null is a result.** Every experiment must be able to report "did not
  reproduce" and have that recorded as its outcome. An experiment that can only
  report success is not an experiment.
- **R2 — one draw is never proof of absence.** For any property of the form "X
  never happens", N non-occurrences BOUND the rate at roughly 3/N (rule of
  three, 95%); they never establish zero. Any claim of absence must state N and
  the resulting bound, or rest on a structural argument that makes X impossible
  by construction. A structural argument must name the mechanism.
- **R3 — source presence is not evidence.** Per the goal: "A criterion is not
  satisfied by source presence or an agent assertion." Every criterion below is
  discharged by a named executable test ID and an artifact hash.
- **R4 — leaks are not successes.** Per the goal, an ephemeron case that leaks
  is a failed gate, recorded as such, never reported as a pass.
- **R5 — performance never waives semantics.** No microbenchmark result may
  discharge a correctness criterion, and no correctness failure may be excused
  as a prototype artifact.
- **R6 — the oracle is read-only during evaluation.** The reviewer that compares
  against native GHC may not edit spike implementations.
- **R7 — negative control required.** Every new assertion must be shown to FAIL
  when the defect it guards is deliberately reintroduced, then restored. An
  assertion never observed failing is not yet a test.

---

## 1. Experiment questions, each falsifiable

For each: the question, the instrument, and the decision rule. The decision rule
is frozen now; where a numeric bound must come from the host toolchain, it is
marked PIN-FROM-INVENTORY and is filled from the interface/ownership map's
toolchain inventory BEFORE the first run of that experiment, never from a
result.

### E1 — Ephemeron semantics over host-object storage
- **Q.** Do cyclic key<->value and chained ephemeron cases reach the correct
  fixed point under the semantic-reachability pass, with administrative roots
  excluded?
- **Instrument.** Smallest controlled object graph plus an INDEPENDENT reference
  model. The reference model must be written without reference to the tracer's
  implementation; if one author writes both, that is a finding.
- **PASS.** Every mandatory case in `REACHABILITY-AND-GC.md` produces an
  executable outcome that matches the independent reference model, and admin
  roots are proven excluded by a case that fails if they are counted.
- **FAIL.** Any case leaks, or clears a value that must survive, or matches only
  because the reference model shares the tracer's bug.
- **INADMISSIBLE.** A weak-reference-only implementation offered as proof of
  ephemeron behaviour (the goal names this explicitly as a non-goal).

### E2 — Blocked-indefinitely detection
- **Q.** Are blocked-fiber self-retention and two-resource mutual cycles
  classified correctly WITHOUT destroying continuations still needed for
  exception delivery?
- **PASS.** Both classification correct AND a positive test proving the
  continuation survives and can still receive its exception.
- **FAIL.** Correct classification achieved by destroying the continuation.
  This is a fail, not a partial pass: the second half is the hard part.

### E3 — Semantic safe-point invariant
- **Q.** At every semantic trace/async point, are all live Haskell references
  present in explicit roots, with no Java-frame capture?
- **PASS.** Runtime assertions prove it at every such point, AND deliberately
  constructed hidden-live-local cases are REJECTED by those assertions.
- **FAIL.** Any hidden-local case passes undetected. A hidden-local test that
  the assertions do not catch is the falsification, not a gap in the test.

### E4 — Async interruption, black holes, noDuplicate#
- **Q.** Does async interruption during thunk evaluation recover correctly, and
  are `noDuplicate#`-protected observable effects never replayed?
- **PASS.** No replay of the protected effect relative to the native-GHC oracle,
  with exception injection attempted at EVERY state transition, not a sample.
- **FAIL.** Any replay, or any transition not covered by an injection attempt.
- **R2 applies.** "No replay observed" must state the number of injections and
  the resulting rate bound.

### E5 — Bounded direct-call acceleration
- **Q.** Does direct-call stress reach arbitrary source recursion without a JVM
  `StackOverflowError`, bouncing within the declared fuel bound?
- **PASS.** Arbitrary depth reached; every bounce within the declared bound;
  bounce occurs BEFORE host overflow and BEFORE semantic inspection/delivery.
- **Fuel bound.** PINNED 2026-09-04 from the host inventory, before any
  implementation exists. Pinned JDK: Temurin 25.0.3+9 LTS
  (`pkgs.temurin-bin-25`, flake.nix:54). Measured via
  `java -XX:+PrintFlagsFinal -version`: `ThreadStackSize = 2048` (KB, default),
  `StackShadowPages = 20`, `StackReservedPages = 1`.
  Derivation rule, frozen: the fuel bound must cause a bounce at or before
  usable_depth = (ThreadStackSize - (StackShadowPages + StackReservedPages)
  * page_size) / measured_frame_size, with a safety factor of at least 2. The
  measured frame size is an implementation fact to be recorded when the frame
  layout first exists; the RULE and its inputs are frozen here. Running the
  experiment with a bound chosen after observing an overflow is void under the
  binding rule above.
- **FAIL.** Any `StackOverflowError`, or any bounce after a semantic point.

### E6 — FFM downcall/upcall/callback/lifetime
- **Q.** Do downcalls, upcalls, foreign-thread callbacks, pinned memory, and
  root/lifetime registration behave correctly, INCLUDING the negative cases?
- **PASS.** The full matrix passes, and use-after-close and callback-after-close
  are REJECTED with the declared behaviour rather than crashing the VM.
- **FAIL.** Any negative case that produces a VM crash, silent success, or
  undefined behaviour.
- **Toolchain.** PINNED 2026-09-04: Temurin 25.0.3+9 LTS, pinned in
  flake.nix:54 as `pkgs.temurin-bin-25`, `JAVA_HOME` set at flake.nix:98.
  FFM is FINALIZED in this JDK (JEP 454, final since 22), confirmed by
  `--enable-native-access=ALL-UNNAMED` being accepted; no preview flag is
  required and none may be added silently. E6 is therefore NOT blocked.
  The native toolchain remains to be confirmed by the interface/ownership map.

### E7 — Deterministic classfile splitting
- **Q.** Do adversarially generated oversized methods/constant pools/classes
  split deterministically and pass the selected verifiers?
- **PASS.** Byte-identical outputs across repeated runs of the same input;
  all selected verifiers plus `java -Xverify:all` accept; no configured
  class/method/pool limit crossed.
- **Determinism claim.** R2 applies with force: this is the same class of claim
  that Goal 0020 got wrong twice. State N repeats and the bound, or give the
  structural argument for why the splitter cannot vary.
- **FAIL.** Any verifier rejection, any limit crossed, any run-to-run difference.

### E8 — Storage microbenchmark, bounded
- **Q.** How does host-object access/allocation compare to a minimal handle/slab
  prototype?
- **PASS/FAIL DOES NOT APPLY.** This experiment has NO pass criterion by
  construction. It informs fallback tradeoffs only. Recording a number is the
  deliverable.
- **Explicitly prohibited.** Selecting an architecture on this benchmark alone;
  using speed to waive any of E1-E7; running it before the correctness
  artifacts are frozen.

---

## 2. Inputs to be frozen at activation

- **Oracle corpus.** Native-GHC programs for weak/finalizer/deadlock/
  noDuplicate/async, with their EXACT toolchain flags preserved. The compiler is
  the Goal 0020 artifact: `bin/ghc` sha256
  `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483` at
  `/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14`,
  verified by `scripts/verify_native_ghc_provenance.py` (passing at activation).
- **Seeds.** Randomized reachability graphs use seeds recorded at activation. A
  seed may be ADDED (widening coverage) but never REMOVED or replaced after a
  result is seen.
- **Expected outputs.** Oracle-owned; a delegated writer may never edit them.
- **Thresholds.** Two numeric values, both pinned 2026-09-04 before any
  implementation:
  - E5 fuel bound: derivation rule and JDK stack inputs pinned above.
  - E7 repeat count: **N = 30**. Under R2 this bounds a run-to-run difference
    rate at roughly 3/30 = 10% (95%), which is deliberately WEAK. N is
    corroboration only: E7's determinism claim must rest primarily on the
    structural argument that the splitter cannot vary (canonical ordering, no
    iteration over unordered collections, no hashing of identity). If the
    structural argument cannot be made, E7 does not pass on N=30 alone, and
    raising N after seeing a difference is prohibited.

## 3. Continuation manifest

Goal 0001 emits a machine-readable pass/fail verdict per architecture
dependency. Frozen rules:

- A FAILED critical joint leaves dependent goals BLOCKED. The roadmap does not
  proceed around it.
- A criterion may not be waived to continue the roadmap.
- Goals 0002-0004 become ready ONLY for the architecture the manifest
  explicitly authorizes.
- An experiment reporting a null leaves its joint UNRESOLVED, which is distinct
  from PASS and from FAIL, and must be representable in the manifest.

---

## 4. What is NOT frozen here, and why — read before relying on section 2

Stating these explicitly, because a freeze with an unstated hole is worse than
no freeze: it invites the belief that everything was pinned.

### 4.1 Oracle expected outputs do not exist yet

`oracle/expected/0001/` is **absent**. `scripts/run_oracle_0001.py:19` already
points at `oracle/expected/0001/programs.json`, which is not there. The goal
forbade that capture until Goal 0020 completed; 0020 is now complete, so the
capture is unblocked but not done.

The native-GHC oracle corpus is a DELIVERABLE of this goal (implementation
sequence step 3), not a precondition of it. It therefore cannot be frozen at
activation. The binding rule instead is:

> The oracle corpus is frozen at the moment it is captured, with its exact
> toolchain flags recorded, and BEFORE any experiment compares against it. A
> corpus edited after a comparison has been run voids that comparison.

E4 (async/noDuplicate) and E2 (deadlock) depend on this corpus. Neither may
report PASS before the corpus exists and is frozen.

### 4.2 Native C toolchain is present but unpinned

`clang 21.1.8` resolves to
`/nix/store/fy71z4s85kl6114vz7ksp3m5z4fz275k-clang-wrapper-21.1.8/bin/clang`,
so it comes from the store, but it is NOT named in `flake.nix` or `nix/*.nix`;
it arrives implicitly via stdenv. Unlike `ghc-src` and the JDK, its identity is
not bound.

E6's native fixtures must either pin it explicitly or record the resolved store
path as the pin at first use. A native library built against an unpinned
compiler cannot support a reproducibility claim.

### 4.3 JMH is absent and unpinned

E8 has no pass criterion (section 1), so this blocks nothing. The goal allows
"JMH or equivalent"; no equivalent is pinned either. Whatever is chosen is
recorded at first use. E8 still may not produce a verdict.

### 4.4 The gate is weaker than it appears: `make doctor` does not check `java`

`scripts/doctor.py` does not look for `java`, so a missing JDK would NOT fail
`make doctor`. The pre-execution gate passing is therefore not evidence that the
JDK required by E6 and E7 is present. It was verified separately and by hand:
Temurin 25.0.3+9 LTS, pinned at `flake.nix:54`. Adding `java` to `doctor.py` is
a defect to fix, not a criterion to relax.

### 4.5 Leases are not machine-enforced

`state/leases.json` holds no leases, so the allow/deny lists in the
interface/ownership map are contract, not enforcement. Until they are
mechanically checked, path discipline for delegated writers rests on the task
prompt, which has already failed once in this project when a delegate reverted
files outside its scope.

---

## 5. CORRECTION 2026-09-04 — this document defers to the pre-existing contract

**This section supersedes any threshold, seed, or verdict vocabulary stated
above.**

`docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md` ("Goal 0001 experiment contract
(frozen)") and `docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md` already existed,
already frozen and governor-owned, when sections 1-4 above were written. They
were not consulted. That was an error: it created a second, partially
conflicting source of truth for exactly the values a freeze exists to fix.

The pre-existing contract WINS on every point of overlap. Specifically:

- **Direct-call fuel is 64.** Section 1's E5 marked it PIN-FROM-INVENTORY and
  invented a derivation rule from measured JDK stack parameters. That rule is
  WITHDRAWN. The measured JDK facts (Temurin 25.0.3+9 LTS, ThreadStackSize 2048,
  StackShadowPages 20, StackReservedPages 1) remain useful provenance and are
  retained as such, but they do not set the bound. 64 does.
- **Seeds are pinned already**: reachability random graphs 20260820, classfile
  adversarial 20260821, storage microbench 20260822. Section 2's "seeds recorded
  at activation" is withdrawn.
- **Other pinned thresholds** that sections 1-4 did not know about and must not
  contradict: HRP max fixed-point rounds 1024, HRP max chain length 64, HRP max
  objects 10000, random graphs 32, Java accelerator max frames 256, Haskell
  logical stack limit 10000, method code max 65535, constant pool max 65535,
  split block max bytes 8000, storage iterations 100000, storage wall seconds 120.
- **E7's N = 30 is withdrawn as a pinned threshold.** The contract sets no
  repeat count. N remains a quantity that must be REPORTED with its bound under
  R2, not a threshold this document may set.
- **Verdict vocabulary is the contract's five values**, per joint
  (reachability, deadlock, stack, ffi, classfile, storage): `PASS`,
  `PASS-WITH-BOUND`, `FAIL-IMPLEMENTATION`, `FAIL-ARCHITECTURE`, `UNRESOLVED`.
  Section 1's PASS/FAIL and section 3's "null" are withdrawn as a vocabulary. A
  null result is reported as `UNRESOLVED`, which the contract already defines as
  "evidence insufficient; dependents stay blocked" — the property section 3 was
  reaching for, already present.
- The contract's rule "A performance result cannot turn a semantic failure into
  PASS-WITH-BOUND" is stronger and more specific than section 0's R5. R5 stands
  as a general principle; the contract's sentence governs.

**What sections 0-4 still contribute**, being additive rather than conflicting:

- R1-R7, the method rules, in particular R2 (N draws bound a rate at ~3/N and
  never establish zero) and R7 (every assertion negative-controlled). These are
  the lessons Goal 0020 paid for and the contract does not state them.
- The per-experiment falsifiable questions E1-E8, which map onto the contract's
  joints rather than replacing them.
- §4's honest account of what is NOT frozen, which remains accurate and is not
  covered elsewhere: the corpus was captured on 2026-09-04 (now frozen, see
  `2026-09-04T190000Z-0001-oracle-corpus-capture/`); clang remains unpinned in
  flake.nix; JMH absent; `scripts/doctor.py` does not check for java;
  `state/leases.json` holds no leases.

**The mandatory cases live in the falsification matrix**, with IDs: HRP-001
through HRP-010 (reachability and weak pointers), DEAD-001 through DEAD-008
(blocked-indefinitely), and the STACK series. The captured oracle corpus already
carries HRP-001, HRP-002, HRP-003, STACK-001 and STACK-006, so the corpus and
the matrix use one shared vocabulary. Use those IDs; do not invent new ones.
