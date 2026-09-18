<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review — periodic `review-1271..af4fa09e`

| Field | Value |
|---|---|
| Role | Fresh read-only adversarial reviewer |
| Pin | `af4fa09e176e4f893741727da38d25b7c6efa01c` |
| Range | `review-1271..af4fa09e` (58 commits) |
| Worktree | `/private/tmp/periodic-review-af4fa09e/wt` (detached) |
| Method | `goal-prompts/roles/ADVERSARIAL_REVIEWER.goal`, `docs/operations/REVIEW-CHECKLIST.md` |
| Emphasis | Goal 0006 thunk/PAP/BH/CAF/UPDATE/APPLY/JMM/`<clinit>`; Goal 0005 freeze §14 Revisions 3–4 |
| Date | 2026-09-19 |

## Verdict

**Fit to tag as `review-*`: no.**

Unresolved **HIGH** findings on the Goal 0006 surfaces this range lands (BH waiter protocol under concurrent registration; missing APPLY frame vs documented/AC obligation; Admission/codegen force-before-apply lie; production CAF path unwired from `CafRegistry`/L5; corpus/`seq`·bottom gap; L5 plant(b) stub). No **CRITICAL** finding was confirmed against a semantic safe-point Java-frame hide or `<clinit>`-backed CAF evaluation on the production load path.

Governor decides acceptance. This report does not mark Goal 0006 (or 0005) accepted.

## Counts

| Severity | Count |
|---|---|
| CRITICAL | 0 |
| HIGH | 6 |
| MEDIUM | 4 |
| LOW | 2 |
| question | 2 |

Coverage-bounded: findings below are from reading the 58-commit inventory, the listed runtime/codegen/freeze diffs, ADR 0013 vs code, and the reproductions in §Reproductions. See **Not covered**.

## Fact / inference legend

- **Fact:** observed in tree, diff, or command output at the pin.
- **Inference:** causal or impact claim beyond the artifact.

---

## Findings

### H1 — BH waiter list lost under concurrent registration (HIGH)

| | |
|---|---|
| **Severity** | HIGH |
| **Criterion** | ADR 0013 §3 L3 (no lost wakeup); REVIEW-CHECKLIST “Thunk claim/update/black-hole waiter races”; INV-RTS-004 |
| **Location** | `jvm/rts/src/ghcjvm/rts/Thunk.java:192–232` (`parkWaiter` / `dropWaiter`: plain `WAITERS.get` + copy + `setRelease`, no CAS) |
| **Input** | Two threads both `enter` a BLACKHOLE thunk after claim; then `publish` |
| **Observable** | At least one fiber remains `blockedOn != null` after publish (lost wakeup) |
| **Smallest check** | Package-local harness calling `tryClaimForTest` + concurrent `enter` + `publish` (see §Reproductions) |
| **Reproduced** | **yes** — `still-blocked-after-publish=3/20000` (also 2/5000) |

**Fact:** `parkWaiter` builds a new `ArrayList` from a non-atomic read and `setRelease`s it; concurrent registers can overwrite each other so a parked waiter is absent from the list `publish` drains.

**Inference:** Single-threaded `Dispatcher.run` / LitmusCheck interleavings will not hit this; the VarHandle waiter protocol and ADR L3 nonetheless describe contending fibers. Defective under the concurrency model the types advertise.

---

### H2 — APPLY frames absent; oversaturation refused; docs claim codegen installs them (HIGH)

| | |
|---|---|
| **Severity** | HIGH |
| **Criterion** | Goal 0006 AC (PAP under/oversaturation); freeze §4 UPDATE/APPLY on explicit stack; ADR 0013 §4 APPLY frame; INV-STACK-002/003 |
| **Location** | `jvm/rts/src/ghcjvm/rts/Apply.java:11–12`; `Pap.java:15–16`; `Admission.java:51–52,642–644`; `Codegen.java:974–976,1063–1066`; no `*ApplyFrame*` type under `jvm/` |
| **Input** | Known call with `n > arity`, or surplus args after PAP saturation |
| **Observable** | Admission refusal, or codegen `Failure`; no APPLY frame kind exists (only `ThunkUpdate`) |
| **Smallest check** | `Class.forName("ghcjvm.rts.ApplyFrame")` → CNFE; `ls jvm/rts/src/ghcjvm/rts/` |
| **Reproduced** | **yes** — `ApplyFrame ABSENT`, `ThunkUpdate EXISTS` |

**Fact:** Comments state codegen pushes an APPLY frame for surplus args; Admission still refuses oversaturated known calls “until APPLY frames land”; no APPLY frame class is present.

**Inference:** Range is not ready to claim Goal 0006 apply completeness; tagging the range as reviewed without recording this as open HIGH would misrepresent stack obligation status.

---

### H3 — Admission admits apply of THUNK; codegen does not ENTER before apply (HIGH)

| | |
|---|---|
| **Severity** | HIGH |
| **Criterion** | INV-STACK / call-by-need entry; Admission contract comment; REVIEW-CHECKLIST stack/laziness |
| **Location** | `Admission.java:615–620` (“codegen forces thunks then applies”); `Codegen.java:951–953,1063–1077` (`genericApply` with no ENTER); `Apply.java:37–46` |
| **Input** | Local of kind THUNK applied to ≥1 arg (STG `f x` where `f` is updatable) |
| **Observable** | Runtime fault `apply of non-function: ghcjvm.rts.Thunk` (status FAULT) |
| **Smallest check** | `Apply.applyWord(fiber, thunk, 1L)` after building a THUNK Info |
| **Reproduced** | **yes** — `apply-of-thunk status=9 fault=apply of non-function: ghcjvm.rts.Thunk` |

**Fact:** Comment promises force-then-apply; `genericApply` loads the local and calls `Apply` directly; `Apply.asPap` rejects `Thunk`.

**Inference:** Case-of-thunk uses `enterThenCase` (safe for CAF/case corpus); App-of-thunk is a distinct, currently broken path if GHC emits it.

---

### H4 — Production CAF path does not use `CafRegistry`; L5 exercises dead registry only (HIGH)

| | |
|---|---|
| **Severity** | HIGH |
| **Criterion** | INV-RTS-003; ADR 0013 L5; Goal 0006 CAF registry deliverable |
| **Location** | `CafRegistry.java` (only production type); `Codegen.java:375–390` (CAF statics filled in module `<init>`); `LitmusCheck.java:316–388`; Grep: no `CafRegistry` use in `jvm/compiler` or `Linker`/`Main` |
| **Input** | Linked program with top-level CAF vs L5 harness |
| **Observable** | CAF cells live in module `statics[]` as `Thunk`; `CafRegistry.putIfAbsent` never called on the load path |
| **Smallest check** | `rg CafRegistry jvm/compiler jvm/rts/src` → only `CafRegistry.java` + Loader allowlist |
| **Reproduced** | **yes** (static); SelfCheck/Litmus L5 still pass against the unused registry |

**Fact:** Loader allowlists `CafRegistry`, but codegen/linker never register through it. L5 “CAF single eval” tests `putIfAbsent` on a hand-built registry.

**Inference:** L5 does not evidence the production CAF identity/sharing story; clinit avoidance on the real path is via instance constructor fill + Loader `<clinit>` reject (separate, weaker coupling).

---

### H5 — Goal 0006 corpus is 100× L01/L02 with zero `seq`/bottom programs (HIGH)

| | |
|---|---|
| **Severity** | HIGH |
| **Criterion** | Goal 0006 AC (“≥100 … including `seq`/bottom …”); freeze §7.1 |
| **Location** | `oracle/0006/corpus/` (100 dirs); CATEGORY counts 50 L01 + 50 L02; no `.hs` match for `seq`/`undefined`/`error` |
| **Input** | Corpus inventory at pin |
| **Observable** | Commit `47bde92c` lands 100 lazy/PAP programs; none classify `seq`/bottom |
| **Smallest check** | `find oracle/0006/corpus -name CATEGORY \| xargs cat \| sort \| uniq -c`; `rg -l 'seq\|undefined' oracle/0006/corpus --glob '*.hs'` |
| **Reproduced** | **yes** — categories 50/50; `seq`/`undefined` hits: NONE |

**Fact:** Freeze and goal text require `seq`/bottom where safely observable; corpus does not include them.

---

### H6 — ADR 0013 L5 plant (b) is a no-op; e2e still counts it as success (HIGH)

| | |
|---|---|
| **Criterion** | ADR 0013 §5: “Plants for L1–L5 ship with the harness and must be seen failing” |
| **Location** | `LitmusCheck.java:385–388`; `tests/e2e/test_litmus.py:19–42` (`EXPECTED_LINES = 11`, substring `L5 plant:`) |
| **Input** | `java … ghcjvm.rts.LitmusCheck` |
| **Observable** | `ok L5 plant(b): CAF evaluation is registry-owned (no <clinit> cell)` with no failing plant control |
| **Smallest check** | Run LitmusCheck; inspect plant (b) block |
| **Reproduced** | **yes** |

**Fact:** Plant (b) only prints `ok`; it never constructs a `<clinit>`-backed cell or asserts Loader rejection under the litmus driver. SelfCheck separately rejects planted `<clinit>` classes (good, but not this plant).

---

### M1 — Duplicate Goal 0005 §14 “Revision 4” blocks with conflicting floor prose (MEDIUM)

| | |
|---|---|
| **Criterion** | Freeze integrity; REVIEW-CHECKLIST no smuggled/incoherent oracle contract |
| **Location** | `docs/testing/GOAL-0005-FREEZE.md:500–525` and `:528–572` (same commit `b08a0671`) |
| **Input** | Read freeze §14 |
| **Observable** | First Revision 4 keeps “30's spirit via ≥29”; second revises floor to **26** (matches §7.3 header). Both claim to be the Revision 4 text. |
| **Smallest check** | `rg -n '^### Revision 4' docs/testing/GOAL-0005-FREEZE.md` |
| **Reproduced** | **yes** (documentary) |

**Fact:** N01/N02 removals and live negative count 29 match Revision 3–4 intent; §7.3 minima table sums to 26.

**Inference:** First duplicate block is an incomplete draft left in the protected freeze.

---

### M2 — L1 plant is same-thread sequential, not a concurrent stale-payload observation (MEDIUM)

| | |
|---|---|
| **Criterion** | ADR 0013 L1 plant must be seen failing under harness controls |
| **Location** | `LitmusCheck.java:89–104`; `Thunk.java:145–156` |
| **Input** | L1 plant loop |
| **Observable** | `plantHits == N` always (1000/1000): write state then read plain state+payload on one thread |
| **Smallest check** | LitmusCheck L1 plant line |
| **Reproduced** | **yes** |

**Fact:** Plant demonstrates the inverted write order API, not a concurrent observer seeing INDIRECTION with stale payload.

---

### M3 — Multi-argument unknown apply admitted, then hard-fails in codegen (MEDIUM)

| | |
|---|---|
| **Criterion** | Fail closed at admission; REVIEW-CHECKLIST unsupported forms diagnose |
| **Location** | `Admission.java:615–621` (no arity cap for FUN_VALUE/VALUE); `Codegen.java:1064–1066` |
| **Input** | Unknown/local function value applied to ≥2 args |
| **Observable** | `Failure("multi-argument unknown apply reached code generation")` |
| **Smallest check** | Code inspection (no dedicated unit test found) |
| **Reproduced** | no (static only) |

---

### M4 — Goal 0005 audit/instrument change after §14 Rev 4 is coherent, but Round A docstring still claims function-as-value is reported (MEDIUM)

| | |
|---|---|
| **Criterion** | INV-TEST-003 / freeze §14 same-commit-set; no silent oracle weaken |
| **Location** | `dc25d6f0` + `test_round_a_instruments.py:19–20` vs `:223–225` |
| **Input** | Diff of audit control after N02 move |
| **Observable** | Test correctly expects function-as-value **not** reported; module docstring line 20 still says “a program function passed as a value stays reported” |
| **Smallest check** | Read docstring vs `test_a_function_used_as_a_value_is_not_reported` |
| **Reproduced** | **yes** (doc/test skew) |

**Fact:** EXPECT/N02 removal and audit arm flip landed with freeze Revision 4 (`b08a0671`); not a silent weaken after a red gate.

---

### L1 — `CafRegistry.CELLS_VH` unused except `resetForTest` (LOW)

| | |
|---|---|
| **Location** | `CafRegistry.java:16–24,48–50` |
| **Observable** | Map field mutated via plain `ConcurrentHashMap` APIs; VarHandle only for test reset |
| **Reproduced** | yes (static) |

---

### L2 — First §14 Revision 4 “measured effect” table omits same-commit-set checklist present in the second (LOW)

Documentary incompleteness inside the duplicate block (M1).

---

### Q1 — Is single-carrier Goal 0006 allowed to defer fixing H1 until 0008/0009? (question)

ADR §1 confines Fiber/Dispatcher; Thunk waiter VarHandles are the explicit cross-fiber surface. Governor should record whether concurrent `parkWaiter` is in-scope for 0006 completion or an explicit deferred hazard with a failing plant under threads.

---

### Q2 — Does any Goal 0006 corpus program currently lower to App-of-THUNK (H3)? (question)

Not answered here: requires frontend JSTG dumps for L01/L02 (heavy; not run). Case-of-CAF paths dominate sampled sources (`N01*`, `L01Share01`).

---

## Positive observations (non-findings)

- **UPDATE on explicit stack:** `Thunk.beginEvaluation` / `ThunkUpdate` push frame on `Fiber` before body (`Thunk.java:168–185`, `ThunkUpdate.java`). Codegen does not hide update ownership only in Java locals for the ENTER path.
- **Loader rejects `<clinit>`:** `Loader.java:117–120`; SelfCheck plant passes.
- **CAF statics not class-init evaluation:** linker leaves null; module instance init fills `Thunk` (`Codegen.java:375–390`).
- **§14 Rev 3–4 corpus moves:** N01/N02 removed from `oracle/0005/corpus/`; present under `oracle/0006/`; live Goal 0005 negatives = 29; §7.3 floor text = 26.
- **SelfCheck + LitmusCheck correct paths:** run green at pin after `make jvm` (see §Reproductions).
- **Pap undersaturation/saturation unit checks:** SelfCheck ok.

---

## Reproductions (worktree only)

Environment: `nix develop` (Temurin 25). No GHC rebuild.

```text
make jvm
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.SelfCheck   # all ok
java -cp .build/jvm/rts:.build/jvm/rts-test ghcjvm.rts.LitmusCheck # 11 ok lines incl. stub plant(b)
```

Apply-of-thunk + missing APPLY frame (exit 0, fault printed):

```text
# ApplyThunkRepro in /tmp (package-default): apply-of-thunk status=9; ApplyFrame ABSENT
```

Concurrent waiter lost wakeup (package `ghcjvm.rts`, uses `tryClaimForTest`):

```text
# WaiterRace: concurrent-register still-blocked-after-publish=3/20000
```

Corpus gap:

```text
# CATEGORY: 50 L01, 50 L02; rg seq/undefined in oracle/0006/corpus/*.hs → NONE
```

---

## Goal 0005 completion-era scan (in range)

Commits from Goal 0005 COMPLETE (`ea5fd3f9`) through review-round instrumentation and §14 moves were inspected for lingering defects:

| Topic | Result |
|---|---|
| N01/N02 EXPECT removal vs admission | Coherent with freeze §14 Rev 3–4; not silent weaken |
| Duplicate Revision 4 | **M1** |
| Round A docstring vs test after Rev 4 | **M4** |
| Declared floors / counted 26 | Tests (`test_counted_corpus.py`, §7.3 header) align with 26; live N programs = 29 |
| Stale-interface / N10 / sandbox / order instruments | Not re-executed (see Not covered); no additional CRITICAL spotted in diff reading |

---

## Not covered

- Full `make check` / `make ready` / `make doctor`
- `make goal0005-tests`, `make goal0006-tests`, differential corpus JVM vs native runs
- Frontend rebuild / JSTG dumps proving App-of-THUNK frequency (Q2)
- Verifier sweep of all generated corpus classfiles
- Multi-capability scheduler, async/`throwTo`, indirection L6
- Resource/RSS budgets, process cleanup under corpus runners
- Dependency/license/source-pin audit beyond noting MANIFEST re-pins
- Adversarial re-review of every Goal 0005 review-round commit body beyond freeze/oracle touch points
- jcstress or real JMM stress beyond the 20k-thread waiter microbench
- Whether H1 can appear under a single-threaded deterministic interleaver that only mutates one waiter list

---

## Commit inventory (58)

```
af4fa09e Re-pin handoff hashes after goal0006-tests Makefile wiring.
3ebcbc7b Wire goal0006-tests into the check gate.
47bde92c Expand Goal 0006 differential corpus to 100 lazy/PAP programs.
dc25d6f0 Stop expecting function-as-value audit hits after §14 Revision 4.
b08a0671 Move Goal 0005 N02 PAP corpus to Goal 0006 under freeze §14 Revision 4.
518e5280 Admit and codegen function values, PAPs, and generic apply.
ffa6984a Teach PAP saturation to install args and add Apply.
5ab14409 Re-pin Goal 0005 freeze digest after §7.8 audit alignment.
2b7d1ab7 Align freeze §7.8 with admitted thunks under Revision 3.
d5a51f7d Stop auditing admitted thunks after Goal 0005 §14 Revision 3.
ce3164ff Adjust Goal 0005 audit and Goal 0022 e2e for admitted thunks.
5bfee639 Move Goal 0005 N01 thunk/CAF corpus to Goal 0006 under freeze §14 Revision 3.
9bf5cea3 Admit and codegen top-level CAFs and let-bound updatable thunks.
c24722da Give thunks free-variable env slots and link CAF statics as null.
87d05af0 Allowlist Thunk/Pap for generated code and ENTER PAPs (Goal 0006).
f0b19d49 Add ADR 0013 litmus L1–L5 harness (Goal 0006).
03594b52 Add CAF registry ownership without class init (Goal 0006).
75b906a5 Add PAP capture with under- and saturation (Goal 0006).
ca1d101b Park black-hole waiters and wake them on thunk publish.
cacfe9d1 Add thunk claim/update/enter on the dispatcher (Goal 0006).
c57a339d Activate Goal 0006.
56281a6e Accept ADR 0013 (operator D1): Status accepted and litmus seeds/N frozen.
84d4803f Propose ADR 0013 and freeze Goal 0006's interface map and bar.
3f66d620 Record Goal 0006 reconciliation gate evidence at ea5fd3f9.
ea5fd3f9 Goal 0005 COMPLETE. Goal 0006 is ready, not active.
… (Goal 0005 completion-era / review-round / N10 / sandbox / interface-hash commits through 60f0f6a4)
```

Full `git log review-1271..HEAD --oneline` was taken at review start (58 lines).

---

## Recommendation to governor

Do **not** place `review-*` on `af4fa09e` until HIGH items are resolved or explicitly waived with evidence:

1. CAS (or equivalent) waiter registration + concurrent plant for L3 (**H1**).
2. APPLY frame on `Fiber` + Admission/codegen oversat path, or freeze/AC amendment that defers oversat without claiming APPLY exists (**H2**).
3. ENTER-before-apply for THUNK (and Admission/codegen agreement) (**H3**).
4. Wire `CafRegistry` into the load path or retarget L5 to production statics + a real `<clinit>` plant (**H4**, **H6**).
5. Add `seq`/bottom corpus cases or narrow freeze/AC wording in an explicit revision (**H5**).
6. Deduplicate freeze Revision 4 prose (**M1**).

End of report.
