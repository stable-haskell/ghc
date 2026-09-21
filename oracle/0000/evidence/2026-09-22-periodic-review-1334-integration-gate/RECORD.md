<!-- SPDX-License-Identifier: Apache-2.0 -->
# Periodic review record — review-1334

Range integrated: `review-1334` (`46ff952e`) .. `9cc9b323`.
This commit records the review. The closing tag sits on this commit.
Goal status files are unchanged.

## Nine-area source review

Read-only review at `4b33af2d`, filed under `docs/research/review-2026-09-21/`.
The verified ledger is `oracle/0000/evidence/2026-09-21-periodic-review-1334/LEDGER.md`.
That ledger describes the tree before the infra repairs below. It is not rewritten here.

1. Compiler / codegen (`01-compiler-codegen.md`). Sound for the corpus it was built against. CG-1 was CRITICAL: a recursive escaping closure emitted an unverifiable class and the compiler still exited 0.
2. Admission / primops (`02-admission-primops.md`). The 240 arithmetic primops agree with GHC on arity and result count. The rest of the primop surface is absent. Edge policy is early.
3. RTS evaluation core (`03-rts-core.md`). The ADR 0012 dispatcher kernel holds. The ADR 0013 black-hole protocol does not: RC-1 and RC-2 are CRITICAL.
4. RTS concurrency (`04-rts-concurrency.md`). Scheduler, MVar, STM, timers, and NIO are a hand-driven Java harness. Nothing there is reachable from compiled Haskell. CC-1, CC-2, and CC-3 are CRITICAL.
5. Memory / Goal 0011 (`05-rts-memory-goal0011.md`). Prototype. The six new classes are unreachable from the compiler (MM-1). AC-STATUS records PASS for criteria the artifacts do not implement (MM-2). The review says Goal 0011 must not be signed.
6. Frontend / JSTG (`06-frontend-jstg.md`). Spec, validator, and consumer agree on the canonical-JSON contract. The highest defect there is FE-1 (MEDIUM): `--jstg-no-hook` is ignored when `--jstg-out` is also set.
7. Pipeline and test integrity (`07-pipeline-test-integrity.md`). Goals 0005–0007 have a real native differential. Goals 0008–0011 have no `corpus/` and no `expected/` (TI-1). Acceptance counts are loops in Java harnesses.
8. Build and supervision (`08-infra.md`). IN-1, IN-2, and IN-3 were HIGH. The repairs below close those three on master. IN-4 through IN-21 are not part of this integration.
9. Roadmap (`09-roadmap-parallelism.md`). Research, not a decision. It records that Goal 0010 was re-signed at `9060cffe` after an adversarial review had already found critical defects.

## Repaired and integrated

Fast-forward of `agent/grok/review-1334-infra3` onto master: `7a0f5491` → `9cc9b323`. No merge commit.

- **IN-1.** `make clean` discovers Nix GC roots from `gcroots/auto` and will not delete a rooted path (`9e11c06b`, `5bf52983`, `341a0eb2`, `9cc9b323`). `protect-gcroots` is phony (`567125ad`).
- **IN-2.** Spike gates run under a timeout, a process group, and a sanitized environment, and they keep `CC` and `CXX` (`323fab22`, `51df19f6`). Frozen `spikes/*/results` were not rewritten.
- **IN-3.** `procgroup.run` bounds the post-kill drain (`5549d6de`).
- **Procgroup truncation.** A capture over the byte cap raises `CaptureTruncatedError` instead of clipping (`4fa99362`, `158cfcdd`).
- **CG-1.** Recursive escaping PAPs are allocated over shared final env arrays, then sealed after the last env store (`d9039f90`, `b54c83fd`, `4e307c49`, `99a4dd45`). The ADR 0013 change is a proposal only: `docs/research/0013-amendment-proposal-pap-recursive-group-release-fence.md`. It is not an accepted ADR.
- **Two new guard tests.** `tests/foundation/test_java_test_classes_are_gated.py` requires a whole token on a check-reachable recipe, and a name that appears only in that file is not gated (`ea6ac820`, `597a4141`). `tests/goal0000/test_pap_unsafe_sharing_env.py` runs `PapUnsafeSharingEnvTest` from `goal0000-tests` (`024c5bce`). The CG-1 differential fixture is `tests/goal0000/test_cg1_rec_mut_capture.py`.

## Not repaired

RTS concurrency findings stay off master.

- `agent/grok/0010-repair2` at `c28383c075ec` is frozen. Do not integrate.
- `agent/grok/0010-repair3` at `27fe23bf7cfe` is frozen. Do not integrate.
- `agent/grok/0010-wait-protocol-design` at `dd1d3865990f` is not integrated. No protocol option is chosen.
- `agent/grok/operator-briefs-2026-09-21` at `8bb8dcee0170` holds D1 through D10. Not integrated. Feature work stays stopped: Goals 0010 and 0011 are held, and Goal 0012 stays blocked until the operator decides D1, D2, and D3.
- RC-2 and the primop ABI are an options note only: `oracle/0000/evidence/2026-09-21-review-1334-repair-design/RC2-AND-PRIMOP-ABI.md` (`1ff1cce7`). No code change for either.
- Open LOW items, not fixed here: I4-5, I4-6, I4-7, I5-3, I5-4, I5-5, I5-6, I5-7. Text is in the design worktree's `RESUME-STATE.md` (uncommitted there). I5-6's original I4-1 transcripts still carry the dirty-tree line; a clean recapture is in `oracle/0000/evidence/2026-09-21-review-1334-infra3-i5-6/`.

## Five infra verdicts

| Review | Verdict |
|---|---|
| `oracle/0000/evidence/2026-09-21-periodic-review-1334/infra-branch-independent-review/REVIEW.md` | DO-NOT-INTEGRATE as a branch |
| `…/infra2-branch-independent-review/REVIEW.md` | DO-NOT-INTEGRATE as a unit |
| `…/infra2-delta-independent-review/REVIEW.md` | DO-NOT-INTEGRATE (the CG-1 commit blocked; later commits were follow-ups) |
| `…/infra3-final-independent-review/REVIEW.md` | INTEGRATE-WITH-FOLLOW-UPS; I4-1 had to land first |
| `…/infra3-confirm-independent-review/REVIEW.md` | INTEGRATE-WITH-FOLLOW-UPS; nothing blocked |

## Goal 0010 and Goal 0011

Goal 0010's signing at `9060cffe` stands contradicted by open CRITICAL findings (CC-1, CC-2, CC-3, CC-14, and the ledger). Goal 0011 is not signed. Neither goal's status was changed. That decision is operator brief D1.

## Gate

`spikes-build-check` on `9cc9b323`, 2026-09-21T15:31:07Z–15:33:08Z, exit 0. All six passed against a 1200s timeout: classfile 3.1s, deadlock 1.2s, ffi 20.5s, reachability 53.2s, stack 3.7s, storage 34.0s. Log: `spikes-build-check.log`.

The first `check-report` failed two tests because `TMPDIR` pointed into this directory. See `NOTES.md` and `check-report-attempt1-tmpdir-in-tree.log`. Nothing was committed from that attempt.

The rerun used the default `TMPDIR` (`/var/folders/…`), 2026-09-21T16:10:44Z–16:34:29Z, exit 0. **28/28 passed, 0 failed.** Summary: `check-report.log`. Per-target logs: `check-report-targets/`. Wall times are file birth-to-mtime, taken when the temp directory was moved, before it was copied here.

| Target | Tests | Wall (s) |
|---|---:|---:|
| validate | — | 5.345 |
| source-verify | — | 0.193 |
| adapter-tests | 347 | 19.065 |
| backend-tests | 262 | 128.422 |
| foundation-tests | 212 | 87.730 |
| corpus-phase-check | — | 0.356 |
| progress-report-check | 3 | 0.113 |
| supervisor-launch-check | 6 | 0.051 |
| nix-realization-evaluate-check | 21 | 0.055 |
| d9c-attribution-probe-check | 579 | 52.032 |
| phase0-ac6-check-unsoundness-check | 13 | 3.426 |
| host-link-serial-jobs-check | 32 | 0.075 |
| no-live-authorized-check | 3 | 0.184 |
| goal-status-consistency-check | 10 | 0.176 |
| manifest-inputs-check | 4 | 0.121 |
| no-tracked-build-artifacts-check | 6 | 0.080 |
| supervise-realization-check | 19 | 0.057 |
| native-ghc-recipe | 637 | 10.493 |
| jstg2-tests | 64 | 15.660 |
| goal0000-tests | 7 | 11.451 |
| goal0005-tests | 201 | 663.067 |
| goal0006-tests | 2 | 150.620 |
| goal0007-tests | 2 | 121.215 |
| goal0008-tests | 3 | 5.897 |
| goal0009-tests | 1 | 5.977 |
| goal0010-tests | 2 | 5.612 |
| goal0011-tests | 1 | 7.975 |
| e2e | 56 | 124.777 |

`make ready` is the next step, after the closing tag, because `review-status` stays red until that tag exists.
