<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0001 activation — guard generalisation

`ac6: false`. Records a gate-relaxing decision, its census, its reviews, and its
negative controls. Supersedes the final section of
`2026-09-04T120000Z-0001-activation-freeze-and-map/README.md`, which stated that
item 7 was blocked, that only TWO tests blocked it, and that "No such change is
made here." All three statements were true when written and are now superseded.

## Decision and authority

The operator explicitly approved changing the guards that prevented Goal 0001
from being activated, and approved using Opus 5 as reviewer because Fable 5.1
was rate-limited (HTTP 429).

## Why the guards were wrong, verified not assumed

Goal 0020's document lists "Do not capture `oracle/expected/0001/` or activate
Goal 0001" inside **Goal 0020's own** pre-execution gate (`:62`), repeats it in
its non-goals (`:69-70`), and instructs at `:117` "Complete this goal and mark
Goal 0001 `ready` without activating it." Goal 0001's own text (`:174`) says the
capture and activation "remain forbidden **until 0020 completes**" — an explicit
expiry. Goal 0020 is complete (`75c6720`). `oracle/0001/contract.json` positively
REQUIRES the capture: `oracle.expected_dir = "oracle/expected/0001"`, coordinator
owned.

No ADR, INV- invariant, schema, or AGENTS.md rule forbids activation. The guards
encoded a completion-moment constraint as an eternal one.

## Census — 26 sites, not 15

The first census found 15 by grepping the literal string `expected/0001`. It
MISSED 11 that build the path from a module variable (`EXPECTED = ROOT /
"oracle/expected"`, then `EXPECTED / "0001"`). Ten of those are provenance
modules listed in `native-ghc-recipe`, a `make check` prerequisite, so the
change as first written would have left `make check` going red the instant the
corpus was created — achieving nothing it was made for. Found by the Opus
review, by resolving path variables instead of grepping a literal.

Final: **26 guarded, 0 bare**, verified by a comment-excluding scan.

## One site is NOT the mechanical guard

`tests/foundation/test_0001_contract.py::test_contaminated_pre_freeze_capture_is_not_expected`
looks like the other 25, but its subject is that the contaminated pre-freeze run
must never BECOME the expected corpus. The mechanical "skip once 0001 is active"
guard would have switched that protection off at exactly the moment the defect
it names first becomes possible. It instead keeps checking after capture, in a
stronger form: the corpus may exist, but may never hash-equal the contaminated
run at `2026-08-20T101122Z-pre-freeze-contaminated-run/programs.json`.

## Two further generalisations, and one invariant relocated

- The `if status in ("ready","active") … else assertEqual("blocked")` chain sent
  `complete` and `failed-gate` into the `else` and failed. Goal 0001 is a
  declared hard gate, so `failed-gate` is live and `complete` is intended: the
  chain would have gone red the day Goal 0001 finished, re-creating one status
  later the exact loop this change ends. Replaced with the invariant itself —
  `blocked` is the only status permitted while 0020 is incomplete.
- `assertIsNone(state["active_goal"])` was the ONLY dependency-order gate in the
  repo. Generalising it in place would have left nothing checking that a goal is
  not activated ahead of its dependencies (e.g. Goal 0005, which depends on
  0001). The invariant moved to `scripts/validate_handoff.py`, where it guards
  the whole graph: `active_goal` must name the active goal, and an active goal's
  dependencies must all be complete. Strictly stronger than what it replaced.
- `tests/provenance/test_review_346_window_reassessment_050000Z.py` is a tamper
  guard on `test_optp_out_stable.py`. It fired correctly on this authorized
  change and its anchor was advanced in the same commit, which is the
  maintenance procedure its own comment prescribes.

## Negative controls

Each verified by reading back the state file before running.

| control | expected | observed |
|---|---|---|
| 0001 `ready`, 0020 complete | OK | OK |
| 0001 `active`, 0020 complete, records present | OK | OK |
| 0001 `complete`, 0020 complete | OK | OK |
| 0001 `active` while 0020 INCOMPLETE | FAILED | FAILED (2) |
| 0001 `active`, activation record absent | FAILED | FAILED (2) |
| corpus present while 0001 `ready` | FAILED | FAILED (2) |
| same corpus once 0001 `active` | OK | OK |

The `0001 = complete` control was added because the Opus review observed it
would have caught the `complete`/`failed-gate` defect, and its absence is why
that defect survived the first pass.

## Reviews

- Fable 5.1: UNAVAILABLE (rate limit).
- Opus 5: **BLOCK** on the first attempt, with F1 (11 missed sites) and F2
  (`complete` fails) as blocking. Both fixed above, plus F3 (dependency-order
  gate relocated), F5 (two-commit split), F6 (`updated_at`), F7 (superseded
  comment marked, misleading test name corrected).

## Carried forward

- `scripts/agent_leases.py` lists `oracle/expected/` in `PROTECTED_PREFIXES`, so
  a leased write subagent CANNOT capture the corpus. This is correct by design —
  `oracle/0001/contract.json` marks it coordinator-owned — and means the capture
  is a coordinator action, not a delegation.
- `scripts/run_oracle_0001.py` refuses `--write-expected` on a dirty tree.
- `scripts/doctor.py` still does not check for `java`.
