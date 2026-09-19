<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0007 — acceptance status

**This file is authoritative** over every other document in this goal. Freeze:
`docs/testing/GOAL-0007-FREEZE.md` (pin `0ff59cbee749e41c`). Interface map:
`docs/architecture/GOAL-0007-INTERFACE-MAP.md` (pin `bc0d17daa830e23a`).
Activated at `12eeb84d`.

**The goal is complete**: every criterion below is met at the signing pin
`5d139ba4` (tree `7e1f8d2217aa5d8a8c67d634886820b53fdbcd72`). The green gate
is `oracle/0007/evidence/2026-09-19-completion-gate/make-ready.log`
(`GATE_DONE exit=0`). The commit carrying the completion record is the child
of that pin and does not itself re-run the gate.

## Criteria

| AC | criterion (abridged) | verdict | what settles it |
|---|---|---|---|
| 1 | Every sequential continuation uses an explicit frame or a proven leaf | **met** within the declared bound | Return Infos, `<update>`, `<apply/w\|r>`, `<catch>`, `<mask>`, `<underflow>`, `<profile>`, `<capture>` are `Code` with `RETURN_POINT` Infos. SelfCheck lists each shape. Non-tail oversaturated local known calls remain fail-closed (Goal 0006 bound). |
| 2 | Deep recursion does not depend on JVM stack depth | **met** by inheritance | Goal 0005 stack suite stays in `make check` / `make ready`. Fuel bounce and explicit frames unchanged. Ready log: Goal 0005 corpus `Ran 201 tests in 1061.521s`, `OK`. |
| 3 | Logical overflow raises `stackOverflow`; catch observes it | **met** | `Fiber.reserve` raises `HsException.STACK_OVERFLOW`; generated callers return `reserveFailed()` → `RAISE`. SelfCheck: catch observes `stackOverflow`, uncaught keeps the stack-limit message, and `disableLimitForTest` is the unit-only negative control required by the freeze. |
| 4 | Sync exceptions unwind every frame kind; mask/update restore | **met** | Dispatcher `RAISE` path. SelfCheck: catch (clears `raised`), mask restore, update revert, apply pop-without-apply, underflow restore, RAISE-through-underflow after spill. |
| 5 | Stack capture is deterministic from explicit frames | **met** | `StackCapture.format` / `Fiber.stackSummary`. SelfCheck: two walks identical. |
| 6 | Root verifier rejects planted unique-live Java local / stale register | **met** | Existing live-extent SelfCheck plants. |
| 7 | Goal 0006 tests remain green | **met** | Ready log: `goal0006-tests` `Ran 2 tests in 258.208s`, `OK`. |
| 8 | ≥ 80 stack/exception differential cases | **met** | 80 programs under `oracle/0007/corpus/`. Ready log: `test_at_least_eighty_programs` ok, `test_every_program_matches_expected_at_both_levels` ok, `Ran 2 tests in 105.678s`. Native `goal0007_expected.py --check` all `same` under `oracle/0007/evidence/2026-09-19-corpus-gate/`. |
| 9 | No unresolved critical/high finding | **met** | Adversarial review of the pre-repair tip found CRITICAL codegen returning `FAULT` on failed `reserve` (not `RAISE`), plus catch/`raised` and uncaught-summary gaps. Repairs landed in `9e02ec9b` / `5d139ba4`. Ready log at the signing pin: `commits since review: 11`, `review gate not yet due` (tag `review-1334`). SelfCheck `EXPECTED_CHECKS = 55` green in e2e (`Ran 56 tests in 76.089s`, `OK`). |

## Gate

`make ready` at `5d139ba4`, non-login `nix develop --offline --command bash -c`,
log cited above. Ends `ready: scaffold gates and spike gates passed` and
`GATE_DONE exit=0`. Resources at the end of that log: 32.0 GiB physical,
508.9 GiB filesystem free.

## Declared bounds

- JSTG v2 is not amended; catch/raise are RTS-only (no Haskell `catch` in the differential corpus).
- Oversized single `reserve` may grow one segment past `INITIAL_STACK` while still respecting the profile limit.
- Async delivery is Goal 0008.
