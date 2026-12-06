#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Prove supervisor timeline enforces the hard 105/75/180 split (non-live)."""
from __future__ import annotations

from dataclasses import dataclass

from d9c_supervision_timeline import D9cSupervisionTimeline


@dataclass(frozen=True)
class HardSplitProof:
    enforced: bool
    status: str
    work_seconds: float
    cleanup_seconds: float
    wall_seconds: float
    final_evidence_reserve_seconds: float


# Note [B3 hard-split single pass]: the proof reads six timeline fields once
# into locals-free arithmetic (O(1), no walks); the conjunction order matches
# the historical check so the enforced/not-enforced boundary is unchanged.
def prove_hard_105_75_180_split(
    timeline: D9cSupervisionTimeline,
    *,
    expected_work: float = 105.0,
    expected_cleanup: float = 75.0,
    expected_wall: float = 180.0,
    expected_final_reserve: float = 2.0,
) -> HardSplitProof:
    """Return enforced only when timeline boundaries match the contract split."""
    work = timeline.work_end - timeline.t0
    wall = timeline.hard_end - timeline.t0
    cleanup = timeline.client_cleanup_cap - timeline.work_end
    final_reserve = timeline.hard_end - timeline.p0_03_reserve_end
    if (
        work == expected_work
        and cleanup == expected_cleanup
        and wall == expected_wall
        and final_reserve == expected_final_reserve
        and timeline.client_cleanup_cap == timeline.hard_end
        and work + cleanup == wall
    ):
        return HardSplitProof(
            enforced=True,
            status="hard_105_75_180_enforced",
            work_seconds=work,
            cleanup_seconds=cleanup,
            wall_seconds=wall,
            final_evidence_reserve_seconds=final_reserve,
        )
    return HardSplitProof(
        enforced=False,
        status="hard_105_75_180_not_enforced",
        work_seconds=work,
        cleanup_seconds=cleanup,
        wall_seconds=wall,
        final_evidence_reserve_seconds=final_reserve,
    )
