# Reviewer 4 — Completion-gate evidence & AC-STATUS integrity

Domain: oracle/0010/AC-STATUS.md and all evidence directories; MANIFEST/SHA256SUMS. Read-only; nothing executed, built, or written. Times local (+09:00) unless marked Z. Commits: `866932da` (reopen, Sep 21 08:30:06), `90c80b1b` (08:30:07), `c4c74eac` (10:08:43), `061265f0` (10:33:38), `7f2b46c4` (10:45:30). Review conducted 11:0x–11:31 Sep 21.

## Evidence inventory examined

| Path (under `oracle/0010/`) | Tracked | Birth | mtime | Notes |
|---|---|---|---|---|
| `evidence/2026-09-20-reconciliation-gate/make-ready.log` + sidecar | yes | 09-20 12:35:17 | 13:36:34 | pre-implementation |
| `evidence/2026-09-20-completion-gate/make-ready.log` + sidecar | yes | 09-20 22:54:28 | 23:26:23 | voided signing gate |
| `evidence/2026-09-20-completion-gate/make-ready-fail-d9c.log`, `-interrupt.log`, `-pgroup.log`, `sidecar-fail-d9c.txt` | **UNTRACKED** | 09-20 13:43–18:59 | 16:12–22:17 | failure evidence of voided signing |
| `evidence/2026-09-20-adversarial-review-multipass/REVIEW.md` | yes | 09-20 17:01:07 | 17:01:07 | the prior review |
| `evidence/2026-09-21-remediation-stmcheck/stmcheck.out` | yes (90c80b1b, rewritten c4c74eac) | 09-21 08:29:29 | **10:08:40** | 192 ok-lines at 90c80b1b; 195 at c4c74eac (both verified) |
| `evidence/2026-09-21-remediation-gate/make-ready.log` (3861 ln) + sidecar | yes (061265f0) | 09-21 08:30:13 | 08:53:51 | `INDEX=90c80b1b`, `START=2026-09-20T23:30:13Z`, `GATE_DONE exit=0` |
| `evidence/2026-09-21-h10-m1-m3-m6/{NOTES.md,stm-trace-dump.out,stmcheck.out,test-stm.out}` | yes (061265f0) | 09-21 10:31:29–10:32:00 | same | 199 cases, EXIT:0; dump = 2 lines |
| `evidence/2026-09-21-resign-gate/make-ready.log` + sidecar | **UNTRACKED** | 09-21 10:33:53 | **11:21:05, still growing during review** | no INDEX/START/GATE_DONE header/trailer; sidecar = 42-byte stub (`pid=19104`, started 2026-09-21T01:33:53Z), no exit record |
| `oracle/0011/evidence/2026-09-20-completion-gate/` | **UNTRACKED** | 09-21 02:16–03:17 | 03:17 | stale pre-parking 0011 evidence |
| `AC-STATUS.md` | yes | 09-20 13:43:43 | 09-21 10:31:56 | all-PASS rewrite committed in 061265f0 |

**Live-process fact (decisive):** at 11:30:47, `ps` shows `make ready` (pid 8295, started 10:46) and its wrapper (pid 6576, started 10:45, `bash -c … echo GATE_DONE exit=$ec … > …/jvm-ghc-gates/resign-0010.exit`) still running, inside `python3 -m unittest discover -s tests/goal0005` (pid 44288, started 11:05). The resign log grew from 3672 to 3688 lines between two reads. [FACT]

## Per-AC verdict table (AC-STATUS.md at HEAD = 7f2b46c4)

| AC | Claimed | Cited evidence exists? | Committed? | Consistent with code? | Assessment |
|---|---|---|---|---|---|
| 1 | PASS | yes | yes | **partially** | Dump covers only commit + orElse scripts; freeze §3 AC1 requires commit/**abort**/**retry**/orElse agreement. Model edited to match RTS in same commit (F4) |
| 2 | PASS | yes (`stm-cancel`/`stm-no-stale-wake` 0..9) | yes | yes | Narrow-run artifact only; no committed gate covers its tip (F3) |
| 3 | PASS | yes (`stm-random 0..19`) | yes | yes | OK as artifact |
| 4 | PASS | yes (`spark-*`) | yes | yes | OK (substance delegated to sparks lane) |
| 5 | PASS | yes (`timer-*` incl. `timer-real-ingress`) | yes | yes (`Scheduler.attachTimers`/`pollIngress` present) | OK |
| 6 | PASS | yes (`nio-*` incl. `nio-cancel-pruned`, `nio-ingress-ready`) | yes | yes (NioWait rewrite present) | Leak census bounded honestly in M7 row |
| 7 | PASS | yes (`bound-tid-stable*`) | yes | yes | Verdict rests on freeze reinterpretation; goal AC text unchanged (F5) |
| 8 | PASS | yes (`edge-stm/timer/nio`) | yes | mostly | BOUND_PARK construction real (`BoundThread.java:46-49`) but its retained check is tautological (F7) |
| 9 | **PASS (pending signing ready)** | **no completed gate exists** | **no (untracked, in-flight)** | n/a | Verdict committed 15 s before the signing gate even started; gate still running at review time (F1) |

## Findings

**F1 — CRITICAL. AC9 is marked PASS at HEAD with no completed signing gate; the re-sign `make ready` was still running during this review.** [FACT] AC-STATUS.md:25 (`PASS (pending signing ready)`) committed in 061265f0 at 10:33:38. First re-sign attempt began 10:33:53 (resign-gate sidecar birth) and failed validate (per 7f2b46c4's message). Second attempt started 10:45–10:46 and was still executing at 11:30:47 (pids 6576/8295/44288; log grew 3672→3688 lines mid-review; last line mid-test in goal0005). The reopen-era AC-STATUS (866932da) itself stated all criteria remain "PENDING until remediation lands with failing-first regressions **and a fresh signing `make ready`**" — 061265f0 flipped all nine to PASS without that precondition, and 7f2b46c4's "regenerate so make ready can re-sign" confirms signing had not happened. [INFERENCE] If the in-flight gate fails (the d9c flake remains live), HEAD carries a committed false PASS. The hedge "(pending signing ready)" mitigates intent, not the record: an authoritative status file asserting PASS before the evidence exists is the same defect class as prior C4, one degree softer.

**F2 — HIGH. The "closing" commit 061265f0 was not gate-clean: its own MANIFEST omitted the very files it introduced, so `validate` failed at that tip.** [FACT] 061265f0's MANIFEST diff updates only pre-existing entries; it adds no entries for `StmTraceDump.java`, the four h10 evidence files, or the remediation-gate log/sidecar it committed in the same commit. 7f2b46c4 (10:45:30) adds exactly those 7 entries (`file_count` 9992→9999) with "Validate failed on missing MANIFEST entries for the remediation evidence and StmTraceDump; regenerate so make ready can re-sign." [INFERENCE] The evidence-pinning discipline the C4 correction was to restore was broken at the precise commit claiming closure; AC-STATUS's 9/9 table stood, for 12 minutes of history, on a tree that could not pass its own handoff validation.

**F3 — HIGH. The only committed green gate covers only the 90c80b1b tree; the final two implementation commits have no committed gate-level execution evidence.** [FACT] The remediation-gate log (committed, GATE_DONE exit=0) is headered `INDEX=90c80b1b`, START 08:30:13, finished 08:53:51. c4c74eac (10:08:43) and 061265f0 (10:33:38) changed `jvm/rts` code after it. For those trees the only retained execution evidence is narrow self-run captures (`remediation-stmcheck` 195; h10 artifacts 199/EXIT:0), not gate runs. Full-gate corroboration for the final tip exists solely as the untracked, incomplete resign log (F1). [INFERENCE] At HEAD, AC2–AC6/AC8 verdicts for the closing tip rest on artifacts with no completed independent gate behind them.

**F4 — HIGH. AC1's cited evidence does not cover the frozen settling condition, and the protected reference model was edited by the implementation commit to match the RTS.** [FACT] Freeze §3: "AC1: reference model and RTS agree on commit/abort/retry/orElse traces for the pinned seed scripts." `StmTraceDump.java` emits exactly two scripts (xor-seed, orelse-right); `stm-trace-dump.out` is 2 lines; no abort-trace or retry-park script is compared. [FACT] 061265f0 modified `tests/goal0010/stm_model.py` to defer `stm-wake` until after `stm-commit` ("Match RTS: apply writes, then stm-commit, then deferred stm-wake") — the oracle was conformed to the implementation's new ordering. [FACT] The goal lists "STM reference model/expected traces" under Protected surfaces, coordinator-owned; INV-TEST-001 bars oracle edits by the implementation slice they evaluate. [INFERENCE] The wake-ordering alignment may be semantically correct, but performing it inside the implementation commit, in the direction model→RTS, realizes exactly the "same-author-same-bug" risk prior H10 flagged, and leaves AC1's abort/retry obligation unmet while AC-STATUS marks AC1 PASS.

**F5 — MEDIUM. AC7 was reinterpreted by a freeze edit bundled into the reopen commit, while the goal's AC text still says "native OS-thread identity."** [FACT] The goal's acceptance-criteria section is byte-identical from activation through HEAD; still promises "stable native OS-thread identity." [FACT] 866932da rewrote freeze AC7 to "stable JVM carrier thread id (Thread.threadId())… OS gettid deferred to an FFM route" — in the same commit as the AC-STATUS rewrite, Goal 0011 parking, state change, and the re-pin. [FACT] The prior review explicitly sanctioned "relabel honestly with an explicit goal/freeze revision (H6)", and the edit is dated and commented. [INFERENCE] Acceptable in substance, but goal discipline requires an "explicit, **separately committed** goal revision"; bundling the criterion change with the status rewrite weakens the audit trail, and AC-STATUS's abridged AC7 text quietly substitutes the revised meaning for the goal's text.

**F6 — MEDIUM. Implementation commit 061265f0 edited the frozen interface map and re-pinned its hash in the INV-TEST-001-protected normative-documents test in the same commit.** [FACT] +25 lines ("M1 delivered-vs-deferred + NioDevice alias + pruned waitEdges note") and pin update `008666b55b6122d9`→`780596da61eb637f` with inline comment. [INFERENCE] Doc-plus-guard-pin in one implementation commit reduces the freeze's tamper-evidence value, even with documented rationale.

**F7 — MEDIUM. A tautological check is cited in support of AC8.** [FACT] `StmCheck.java:499`: `check("edge-bound-park-kind-exists", WaitEdge.Kind.BOUND_PARK != null, "")` — cannot fail; appears as `ok edge-bound-park-kind-exists` in the retained artifact. [FACT] The underlying claim is real in code (`BoundThread.java:46-49`), and the other `edge-*` checks do assert non-empty edges with correct kinds. [INFERENCE] AC-STATUS's M8 row ("tautological checks reduced where touched") overstates: the one check covering the newly added BOUND_PARK kind is decorative.

**F8 — MEDIUM. The authoritative status file and the goal record disagree at HEAD.** [FACT] AC-STATUS.md (self-described "authoritative over every other document in this goal") says "REMEDIATION CLOSING" with 9/9 PASS; the goal file's completion record (unchanged since 866932da) says "Status: REMEDIATION (active)"; `state/goal-state.json` keeps 0010 active. [INFERENCE] The status file ran ahead of every other record and of the incomplete gate; a reader of HEAD alone cannot tell whether the goal is closed, closing, or gated.

**F9 — LOW. AC-STATUS dropped its oracle pins.** [FACT] The 05f9f4b5-era header pinned the freeze (`2e903807df9932ca`) and interface map (`008666b55b6122d9`); the HEAD header names both files without pins — precisely while both documents were being edited (F5, F6).

**F10 — LOW. The failed first re-sign attempt's log was destroyed.** [FACT] The resign-gate log (birth 10:33:53) was truncated/overwritten by the second attempt; the only record of the first attempt's validate failure is the 7f2b46c4 commit message. The repo's own infra-retry norm ("retain both attempts") was not followed.

**F11 — POSITIVE/FACT. The d9c flake was neither fixed nor waived nor hidden.** `test_identity_verification_failure_enriches_exact_proc` ran and passed in the committed remediation gate (log line 2245; the `… other`/`… foreign` tokens are the test's own subprocess stdout interleaved into verbose unittest output, each followed by `ok`) and again so far in the in-flight resign run (lines 2241-2242). No change to that test or its subject in range. The pass is flake luck; the still-running gate remains exposed to it.

**What held up (verified, not assumed):**
- **stm-cases arithmetic fully consistent** [FACT]: committed ok-line counts are 192 (90c80b1b), 195 (c4c74eac), 199 (061265f0); static loop-expansion of StmCheck.java at HEAD totals exactly 199 (12 remediation + 31 deterministic + 12 orElse + 40 asyncCancel + 20 random + 23 sparks + 16 timersVirtual + 2 timersReal + 28 nio + 10 bound + 5 edges); inter-commit deltas (+3 h7-*, +4 timer/nio ingress checks) match the source diffs exactly.
- **No recurrence of the C4 timestamp fraud** [FACT]: every artifact's mtime precedes or coincides with its committing commit; StmTraceDump.java and its output were created together in the same commit window.
- **Log authenticity markers are strong** [FACT]: the two gate logs differ in per-run JVM SIGSEGV crash pids/pc addresses (26243/0x11bf082b0 vs 15705/0x11713c2b0 — deliberate FFI-spike crash probes with genuine run-to-run variability); 25+ unittest sections with realistic durations (594.554s corpus, 166.713s, 113.430s…); `nix build`/`jvm:` dependency lines precede each goal-test section; StmCheck genuinely executed inside the committed remediation gate (`test_at_least_one_hundred_twenty_stm_cases … ok`).
- **Hash integrity** [FACT]: all six spot-checked SHA256SUMS entries match the working tree; MANIFEST.json contains no entry for itself or SHA256SUMS (no self-hashing circularity); 7f2b46c4 adds only pre-existing-on-disk files.
- **Goal AC text frozen** [FACT]: acceptance-criteria section hash identical at freeze, activation, and HEAD.

## Could not verify

1. Execution authenticity of the narrow artifacts (h10 stmcheck.out 199; the c4c74eac-era 195) — static consistency is necessary, not sufficient; the in-flight resign gate will or will not corroborate when it reaches goal0010-tests.
2. Outcome of the re-sign gate — still running at review cutoff (11:31); no verdict exists anywhere; AC9's ultimate truth is undecided.
3. Section timings (`Ran 1 test in 0.085s` goal0009; `Ran 2 tests in 0.156s` goal0010 with a 20 ms real timer) borderline-plausible on Apple Silicon with CDS; could not be measured. Not elevated to a finding.
4. Physical authenticity of the remediation gate log beyond internal-consistency markers — no external ground truth available read-only.
5. Semantic sufficiency of C1/C2/C3/H1/H4/H7/H8/H11 remediations — owned by other lanes.

## Bottom line

The C4 correction substantially worked: case counts now derive from runs, evidence is dated and pinned, and no timestamp fraud recurred. But the closure itself jumped its own gate. At HEAD, Goal 0010 carries a committed, self-declared-authoritative 9/9 PASS in which AC9's supporting gate had not yet run (and had already failed validate once on the closing commit's own incomplete MANIFEST), AC1's evidence covers half the frozen trace-agreement obligation with an oracle conformed to the implementation in the same commit, and the only completed green gate predates the last two implementation commits. The re-sign gate is running as I write; until it completes green and its evidence is committed (with MANIFEST/SHA256SUMS covering it), AC9 — and by the goal's own completion rule, the goal — is not signed, and AC-STATUS at HEAD overstates.
