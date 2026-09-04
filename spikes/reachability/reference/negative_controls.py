#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""R7 evidence: every assertion, shown FAILING against its defect.

"Every new assertion must be shown to FAIL when the defect it guards is
deliberately reintroduced, then restored.  An assertion never observed failing
is not yet a test."

Each row below names a check, the defect it is supposed to catch, and the
falsifier text from the matrix (or the invariant) that the defect embodies.
Running this module prints one line per control and exits non-zero if any
control did NOT fail -- that is, if an assertion turned out to be inert.

Restoration is structural rather than manual: the defect lives only in the
``Runner`` passed to the check, so nothing in ``model.py`` is ever edited and
there is nothing to forget to put back.  ``test_reference_model.py`` runs the
same checks with ``Runner()`` and would fail if the honest path had drifted.
"""
from __future__ import annotations

import sys
from dataclasses import dataclass, replace

from invariants import ALL_CHECKS
from model import FinalizerPolicy, Mode
from runner import Runner

HONEST = Runner(policy=FinalizerPolicy.WITH_VALUE)
LITERAL = Runner(policy=FinalizerPolicy.LITERAL_PSEUDOCODE)


@dataclass(frozen=True)
class Control:
    check: str
    defect: Runner
    embodies: str

    @property
    def label(self) -> str:
        return ",".join(self.defect.defects()) or "NO DEFECT"


CONTROLS: tuple[Control, ...] = (
    Control(
        "HRP-001",
        replace(HONEST, ignore_weak_clause=True),
        "value clears or finalizes: the conditional relation is not honoured, "
        "which is the weak-reference-only implementation the criteria call "
        "INADMISSIBLE",
    ),
    Control(
        "HRP-002",
        replace(HONEST, seed_admin_roots=True),
        "cycle remains permanently active: administrative roots seeded into the "
        "semantic mark set",
    ),
    Control(
        "HRP-002",
        replace(HONEST, strongify_weaks=True),
        "cycle remains permanently active: weak key/value fields traced as "
        "ordinary strong edges",
    ),
    Control(
        "HRP-003",
        replace(HONEST, one_round_only=True),
        "one-pass algorithm misses v2",
    ),
    Control(
        "HRP-004",
        replace(HONEST, seed_admin_roots=True),
        "Java strong admin refs make it active",
    ),
    Control(
        "HRP-004",
        replace(HONEST, strongify_weaks=True),
        "Java strong admin refs make it active, via the weak record itself "
        "being an ordinary strong holder",
    ),
    Control(
        "HRP-005",
        replace(HONEST, carry_marks=True),
        "stale mark: the previous pass's mark set survives into the next pass",
    ),
    Control(
        "HRP-005",
        replace(HONEST, forget_cleared=True),
        "repeated finalization: clearing is not terminal",
    ),
    Control(
        "HRP-006",
        replace(HONEST, ignore_weak_clause=True),
        "tracer cannot represent the phase ordering: no conditional activation "
        "at all, so a live weak's finalizer is never activated",
    ),
    Control(
        "HRP-007",
        replace(HONEST, host_gc_sees_admin=False),
        "key/value becomes unavailable before the semantic decision",
    ),
    Control(
        "HRP-008",
        replace(HONEST, host_gc_sees_admin=False),
        "host GC timing changes the fixed semantic outcome",
    ),
    Control(
        "HRP-009",
        replace(HONEST, max_rounds=10**6),
        "unbounded: the round budget no longer fires, so an over-long chain "
        "returns instead of failing loudly",
    ),
    Control(
        "HRP-009",
        replace(HONEST, ignore_weak_clause=True),
        "wrong activation on a long chain",
    ),
    Control(
        "HRP-010",
        replace(HONEST, skip_validation=True),
        "tracer silently ignores the unclassified field",
    ),
    Control(
        "order-independence",
        replace(HONEST, one_round_only=True),
        "an algorithm that stops before the fixed point is order-dependent",
    ),
    Control(
        "admin-roots-excluded",
        replace(HONEST, seed_admin_roots=True),
        "if admin roots are already seeded, seeding them again changes nothing "
        "and the exclusion is untested",
    ),
    Control(
        "host-gc-invariance",
        replace(HONEST, host_gc_sees_admin=False),
        "a collector blind to administrative references changes the decision",
    ),
    Control(
        "inert-classes",
        replace(HONEST, trace_admin_edges=True),
        "administrative-only edges followed during the semantic mark phase",
    ),
    Control(
        "corpus-pinned",
        replace(HONEST, corpus_seed=20260821),
        "a seed other than the pinned 20260820",
    ),
    Control(
        "round-budget",
        replace(HONEST, max_rounds=10**6),
        "the pinned round budget removed",
    ),
    Control(
        "literal-non-confluence",
        replace(LITERAL, ignore_weak_clause=True),
        "with no conditional activation at all there is nothing to be "
        "order-dependent about, so the finding would have no instance",
    ),
)


def run() -> int:
    width = max(len(c.check) for c in CONTROLS)
    failures = 0
    for control in CONTROLS:
        assert control.defect.defects(), f"{control.check}: control has no defect"
        violations = ALL_CHECKS[control.check](control.defect)
        detected = bool(violations)
        status = "FAILED-AS-REQUIRED" if detected else "INERT-ASSERTION"
        if not detected:
            failures += 1
        first = violations[0] if violations else "check passed despite the defect"
        print(f"{status:<19} {control.check:<{width}}  defect={control.label}")
        print(f"{'':<19} {'':<{width}}  embodies: {control.embodies}")
        print(f"{'':<19} {'':<{width}}  observed: {first}")
    print()
    print(f"{len(CONTROLS)} controls, {len(CONTROLS) - failures} failed as required.")
    if failures:
        print(f"{failures} assertion(s) are inert and are not yet tests.")
    return 1 if failures else 0


if __name__ == "__main__":
    sys.exit(run())
