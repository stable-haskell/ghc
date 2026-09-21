<!-- SPDX-License-Identifier: Apache-2.0 -->
# ADR 0014 — Parallel module work (wave plan)

- **Status:** accepted (operator decision D9, 2026-09-22)
- **Date:** 2026-09-22
- **Deciders:** Moritz Angermann
- **Decisions record:** `docs/research/OPERATOR-DECISIONS-2026-09-22.md` (D9)
- **Supersedes concurrency defaults in:** `AGENTS.md` §Multi-agent policy,
  `GROK_HANDOFF.md` concurrency bullets,
  `docs/operations/MULTI-AGENT-ORCHESTRATION.md` §2

## Context

The 50-commit review of `review-1334` and the wait/wake design showed that Goals
0008–0011 cannot be completed honestly under a single-writer, single-active-goal
cadence without either signing against open CRITICAL findings or serialising years
of work. Operator decision D9 authorises a full wave plan through Goal 0015.

## Decision

1. **Writer concurrency.** Up to **six** write-capable subagents may run at once,
   each in its own worktree and branch `agent/grok/<wp-id>-<slug>`, on
   **file-disjoint** work packages. Read-only subagents are **not** capped by the
   writer limit. Up to **three** read-only pre-review subagents may inspect a tip
   before it is reported READY.

2. **Several goals may be active at once.** `state/goal-state.json` carries an
   `active_goals` array. `make goal-next` continues to report a single preferred
   next goal for humans; the wave plan's `work_packages` graph drives parallel WP
   selection (`make wp-next` when present — owned by W0.3; until then
   `python3 scripts/wp_next.py`).

3. **Replace** these concurrency defaults:
   - `AGENTS.md` / orchestration: the prior “maximum two write agents” default;
   - `GROK_HANDOFF.md`: the prior rule “Never parallelize goals with a dependency
     relationship”
   with **"never parallelise across an unfrozen interface."** Dependent goals may
   proceed in parallel once the shared SPI/ABI documents and owners are frozen.
   An active goal whose dependency is also active must record that dependency in
   `parallel_with` (and an `interface_freeze_ref`) in `state/goal-state.json`.

4. **Two-tier gate.** Module gates (`check-<module>` / WP module gates) are light
   and may run in parallel. The full gate (`make spikes-build-check`,
   `make check-report`, `make ready` as required by the wave plan) runs
   **one at a time** machine-wide, behind a gate lease, never with `TMPDIR` or
   scratch inside the tree under test.

5. **Per-module manifests and review clocks.** Per-module `MANIFEST` entries and
   module review clocks (50 commits per module; tree-wide review every 200
   commits, at every interface freeze, and at every accepted-ADR change) are
   required. Plan at 45 and 180. One lease file per run under `state/leases/`.

6. **WP branches never commit `MANIFEST.json` or `SHA256SUMS`** until per-module
   manifests exist; the governor refreshes hashes in the integration commit.

7. **Single-owner files.** Exactly one WP at a time may hold each of: `Fiber.java`,
   `Dispatcher.java`, `Abi.java`, `Info.java`, `Codegen.java`'s ABI core,
   `Primops.java`'s `Spec`, the JSTG spec and schema, `Makefile`, and everything
   under `goals/`, `state/`, `docs/adr/`.

## Consequences

- `AGENTS.md`, `GROK_HANDOFF.md`, and `MULTI-AGENT-ORCHESTRATION.md` are amended
  to match this ADR. This ADR is the operator approval those documents required;
  the decisions document is `docs/research/OPERATOR-DECISIONS-2026-09-22.md`.
- Frozen branches named in the wave plan remain unintegrated.
- Integration remains linear history, one slice at a time, only on an exact-tip
  INTEGRATE verdict from the operator-side review protocol.

## Rejected alternatives

- Keeping the two-writer default through Goal 0015 (too slow for honest completion).
- Parallelising across unfrozen Fiber/ABI surfaces (repeat of repair2/repair3).
- Treating “any active may depend on any active” without an interface freeze
  (rejected; validate requires `parallel_with` + `interface_freeze_ref`).

## Operator note (2026-09-23) — parallel periodic review waiver

**Authority:** `jvm-ghc-gates/coord/verdicts/OPERATOR-DECISION-REVIEW-IN-PARALLEL-2026-09-23.md`
(facts cross-checked in `coord/reviews/AUDIT-2026-09-23-VERIFY-GOVERNANCE.md`).

**Facts at decision:** master had 154 commits since `review-1421`;
`scripts/review_status.py` still enforced the pre-ADR tree-wide 50-commit stop, so
`make ready` could not pass. Under this ADR’s numeric clocks the tree-wide count
(154 < 200) and per-module code clocks were not exceeded, but a tree-wide review
was still due by event (this ADR accepted/amended; W0.7 / W0.8 interface freezes)
with no intervening `review-*` tag.

**Decision:** feature work continues; the overdue periodic review runs **in
parallel** on a snapshot (`894aa6e5` or the tip at the waiver commit). This is an
explicit, bounded waiver of `AGENTS.md` rule 5’s “feature work stops” and of this
ADR’s **event-triggered** review stop only. Machine record:
`state/review-stop-waiver.json`.

**Scope / expiry:** the waiver expires when the next `review-*` tag after
`review-1421` is created. Numeric stops (50/module, 200 tree-wide) remain in
force. No Wave 2 starts before that tag. External audit
`scratchpad/adversarial_codebase_audit_2026_09_23.md` is **UNTRUSTED** input;
only operator-confirmed findings become remediation WPs.
