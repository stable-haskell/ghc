<!-- SPDX-License-Identifier: Apache-2.0 -->
# Goal 0001 pre-activation — frozen criteria and interface/ownership map

Discharges Goal 0001's pre-execution reconciliation gate, items 5 and 6.
Item 7 (activation) is BLOCKED by two foundation guard tests; see the final
section. Goal 0001 remains `ready`, not `active`, at this commit.
`ac6: false` — this package records activation inputs, not a reproducibility
bind.

## Contents

- `FREEZE-CRITERIA.md` — governor-owned. Eight falsifiable experiment questions
  (E1-E8) with pass/fail rules fixed BEFORE any implementation exists, the
  binding rule for changing a criterion, and section 4 stating exactly what is
  NOT frozen and why.
- `INTERFACE-OWNERSHIP-MAP.md` — path/ownership contract: per-writer allow and
  deny lists, protected surfaces as concrete paths, the production-module
  boundary, the toolchain inventory, and 12 gaps with file:line references.

## Gate items discharged

| item | state |
|---|---|
| 1 read AGENTS.md, ADRs, goal, prerequisites, history | done |
| 2 prerequisites complete and hashes match | done, recomputed not trusted |
| 3 doctor / review-status / resources / check / ready | all exit 0 |
| 4 complete the 50-commit review if due | done, tag review-646 on ab28f3c |
| 5 interface/path/ownership map committed | this package |
| 6 freeze inputs, thresholds, seeds, criteria | this package, with §4 caveats |
| 7 mark goal active in a dedicated commit | **BLOCKED**, see below |

Item 2 was verified by recomputation, not by reading the record: live
`bin/ghc` hashes to `4239868a66604cbcc4ee3d7e080fbd3a26d6a2afa0a864873ee7911d4e6cb483`,
matching `artifacts/native-ghc/manifest.json`, and
`scripts/verify_native_ghc_provenance.py` passes with its fail-closed subtree
SRI checks.

## Thresholds pinned before implementation

- **E5 fuel bound** — derivation rule frozen against measured JDK stack
  parameters: Temurin 25.0.3+9 LTS (`flake.nix:54`), `ThreadStackSize = 2048`,
  `StackShadowPages = 20`, `StackReservedPages = 1`.
- **E7 repeat count N = 30**, recorded as deliberately WEAK: it bounds a
  difference rate at only ~3/30 under the rule of three. E7 must rest primarily
  on the structural argument that the splitter cannot vary. Raising N after
  observing a difference is prohibited.

## Honest gaps, carried into the goal rather than hidden

1. `oracle/expected/0001/` is ABSENT. The oracle corpus is a deliverable of this
   goal, not a precondition, so it cannot be frozen at activation. It is frozen
   at capture, before any comparison uses it. E2 and E4 may not report PASS
   before then.
2. The native C compiler (`clang 21.1.8`) is present from the store but UNPINNED
   in `flake.nix`. E6 must pin it or record the resolved store path at first use.
3. JMH is ABSENT and unpinned. E8 has no pass criterion, so this blocks nothing.
4. `scripts/doctor.py` does not check for `java`, so a green `make doctor` is
   NOT evidence that the JDK required by E6/E7 exists. It was verified by hand.
   Fixing doctor.py is a defect to close, not a criterion to relax.
5. `state/leases.json` holds no leases, so the allow/deny lists are contract,
   not enforcement.

## Method commitments carried from Goal 0020

- A null is a result and must be representable in the continuation manifest,
  distinct from PASS and FAIL.
- N non-occurrences BOUND a rate at roughly 3/N; they never establish zero.
  Twice in Goal 0020 an intermittent process was declared closed on one clean
  draw. Every absence claim must state N and its bound, or name the mechanism
  that makes the event impossible by construction.
- Source presence and agent assertion are not evidence; criteria are discharged
  by named test IDs and artifact hashes.
- Every new assertion is negative-controlled: shown to FAIL when the defect is
  reintroduced, then restored.

## Item 7 is blocked, and the block is correct

Marking Goal 0001 `active` makes `make check` FAIL (exit 2, `foundation-tests`).
Two guard tests forbid it:

- `tests/foundation/test_goal_graph.py:31` — `assertNotEqual(g1["status"], "active")`
- `tests/foundation/test_0001_contract.py:159` — the same, and additionally
  `assertFalse((ROOT / "oracle/expected/0001/programs.json").is_file())`

Both were deliberately generalised on 2026-09-03. The reasoning is preserved in
the source: the earlier assertions pinned `blocked` as a snapshot, which could
not distinguish a legitimate transition (0020 completes, its acceptance criteria
require 0001 -> ready) from a premature one, so they were replaced with the
invariant they were protecting: 0001 may only be `ready` once 0020 is complete,
"and may never be active".

That guard is doing its job. It is recorded here rather than worked around.

Two consequences, both real:

1. Activation requires changing those two tests. Under project rules a test
   change needs explicit operator approval, and no test may be weakened to let
   work proceed. No such change is made here.
2. `test_0001_contract.py:157` also pins `oracle/expected/0001/programs.json` as
   ABSENT. So capturing the native-GHC oracle corpus — the critical path
   identified in `FREEZE-CRITERIA.md` §4.1, and the prerequisite for E2 and E4 —
   trips the same test. The corpus and the activation are gated together.

The narrow question for the operator is whether these guards should be
generalised once more, from "0001 may never be active" to "0001 may become
active only when 0020 is complete AND this freeze and map are committed",
preserving the premature-transition protection while permitting the transition
the guard was designed to allow. That is a strictly weaker assertion than the
one standing today, which is exactly why it is not made unilaterally.
