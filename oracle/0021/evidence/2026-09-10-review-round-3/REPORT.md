<!-- SPDX-License-Identifier: Apache-2.0 -->
# Adversarial review round 3 — no HIGH in this goal's own repairs

Independent read-only review, pin `42a1e204`. Goal 0021's repair commits are
`d6135653..1f5fa35b`. After `1f5fa35b` the pin also carries N2 (lease release)
and extra foundation tests in Goal 0021 territory, plus out-of-scope
`backend/**` and `spikes/ffi` leftovers that this round does not grade.

## Sources

| source | result |
|---|---|
| Grok adversarial pass | completed; no HIGH in the repairs |
| Copilot Luna (`gpt-5.6-luna`) | completed; raw transcript `copilot-luna.md` |
| Claude Opus | **skipped** — weekly limit, resets 2026-09-12 03:00 Asia/Seoul |
| Codex GPT sol | **skipped** — usage limit until 2026-09-15 10:24 |
| Qwen 3.8-max | **skipped** — token-plan weekly quota exhausted, reset 2026-09-16 01:20 UTC |
| DeepSeek-pro | **unusable** — emitted tool-call XML instead of a review |

Rounds 1–2 used Fable. Fable/Opus could not run. Copilot Luna is the
independent model that returned a structured review.

## Copilot F1 — disputed, not HIGH

Copilot reported one HIGH: AC9 is not evidenced at `42a1e204` because the
recorded `make ready` is at `bea7d042`.

Verified against source:

* `git diff --stat bea7d042..42a1e204 -- scripts tests/foundation` is
  `scripts/run_agent.py` (N2, 5 lines) plus four test files. **Not**
  `scripts/agent_env.py`, **not** `scripts/agent_supervisor.py`, **not**
  `scripts/build_native_ghc.sh`.
* None of `REQUIRED_RUNNER_PATHS` changed. The digest guard
  `test_pinned_runner_digests_track_the_tree` is green at this pin.
* Round 2 H-A was a ledger row claiming PASS while `make ready` was
  **deterministically red**. Copilot did not show the gate red here.
* AC9's own sentence is that a green-gate row is valid only against a gate
  run at **that row's** pin. The row still names the `bea7d042` run. It does
  not claim `42a1e204`.

The observation that AC9 was not re-run at `42a1e204` is true. It is a
declared bound, not a HIGH in the repairs. Recorded below.

## Hunt list (Grok, against source; controls re-run at this pin)

1. **R01.** `process_group_members` uses `maxsplit=2` and treats missing
   state as live. Census and signal happen before `proc.poll()`. An
   unverifiable census sets `group_cleanup_proven=False` and does not
   signal. `run_agent` consumes the proof via `least_successful(...,
   "infrastructure-failure")`. Leader-exit control green.
2. **R02.** No `KEEP_PREFIXES`. `NIX_CONFIG` is not in `KEEP_NIX_EXACT`.
   Deny patterns still run first. Control green.
3. **R03.** Unknown reported status returns `"failed"`, not `derived`.
   Rank is bound to the schema enum. Zero-exit failed child stays failed.
   N2: that run releases the lease as `rejected`.
4. **R04.** Embedded loop in `build_native_ghc.sh` still checks the
   deadline first, uses `os.read`, keeps M1a drain and M1b EOF-spin.
   Wall-cap tests still extract `python3 - <<'PY'`. Silent-child control
   green. The R04 extraction to `deadline_supervise.py` was **dropped**
   on rebase so these controls would not go blind.
5. **R08.** `network_compliant` cleared unconditionally. Default-report
   path covered. Control green.
6. **R05.** `DeadlockPass`: `markOnly`, joint wait+`activateWeaksAgainst`
   loop, then `clearInactiveAgainst` on the final set. Unchanged since
   round 2.
7. **R15.** Erasing reference-return that consumed a CLOSURE returns
   UNRESOLVED. Unchanged since round 2.
8. **H-A process.** Foundation-tests carry the pinned-digest guard.
   Green at this pin.
9. **N2.** `release(run_id, "completed" if status == "completed" else
   "rejected")`. Exception path already `rejected`.
10. **AC9.** Evidence remains `bea7d042`. See Copilot F1 above.

Controls (this pin, `python3 -m unittest … -v`): 7/7 OK in 16.292s.
Log: `controls.log`. Exit: `controls.exit` (`0`).

## Findings

No unresolved critical or high finding in this goal's own repairs.

### F1 — severity: medium — confidence: high — Copilot HIGH, regraded
- File: `oracle/0021/AC-STATUS.md:19`
- Title: AC9 evidence stays at `bea7d042`, not this review pin
- Problem: `42a1e204` adds N2 and tests after the last `make ready`. The
  old `ready.exit=0` does not recertify AC9 at this pin. Digest-pinned
  runner files are unchanged, and the gate was not shown red.
- Fix: none required for AC11. A later completion commit that claims AC9
  at a new pin must run `make ready` at that pin.
- Tests: `test_pinned_runner_digests_track_the_tree` green; `git diff`
  `bea7d042..42a1e204` as above.

## Out of scope at this pin

`backend/**` (R06/R09/R17) and `spikes/ffi` nested `attachBound` (R16)
landed on `master` in the same fast-forward. Goal 0021 forbids
`backend/**`. They are not this goal's repairs and were not graded here.

## State

    pin                             42a1e204
    digest-pinned runner files      unchanged vs bea7d042
    foundation 0021 controls        7/7 OK
    Copilot HIGH                    disputed; regraded medium
    AC11                            no HIGH in this goal's own repairs
