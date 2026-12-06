#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Monotonic supervision timeline anchored at t0 before owned-client Popen."""
from __future__ import annotations

from dataclasses import dataclass
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from d9c_supervision_contract import D9cSupervisionDeadlines


# Note [B3 timeline single pass]: every boundary derives from the single t0
# anchor with O(1) arithmetic; no per-entry walks or repeated conversions.
@dataclass(frozen=True)
class D9cSupervisionTimeline:
    """Hard 105 work / 75 cleanup / 180 wall split from single launch anchor t0.

    final_evidence_reserve (default 2s) ends at p0_03_reserve_end before hard_end.
    """

    t0: float
    work_end: float
    term_cap: float
    client_cleanup_cap: float
    p0_03_reserve_end: float
    hard_end: float

    @classmethod
    def from_t0(cls, t0: float) -> D9cSupervisionTimeline:
        return cls.from_supervision_deadlines(
            t0,
            normal_work_deadline_seconds=105,
            cleanup_reserve_seconds=75,
            wall_seconds=180,
            final_evidence_reserve_seconds=2.0,
        )

    @classmethod
    def from_supervision_deadlines(
        cls,
        t0: float,
        *,
        normal_work_deadline_seconds: int,
        cleanup_reserve_seconds: int,
        wall_seconds: int,
        final_evidence_reserve_seconds: float,
    ) -> D9cSupervisionTimeline:
        normal = float(normal_work_deadline_seconds)
        cleanup = float(cleanup_reserve_seconds)
        wall = float(wall_seconds)
        final_reserve = float(final_evidence_reserve_seconds)
        hard_end = t0 + wall
        work_end = t0 + normal
        return cls(
            t0=t0,
            work_end=work_end,
            term_cap=work_end + 5.0,
            client_cleanup_cap=work_end + cleanup,
            p0_03_reserve_end=hard_end - final_reserve,
            hard_end=hard_end,
        )

    @classmethod
    def from_d9c_supervision_deadlines(
        cls,
        t0: float,
        deadlines: D9cSupervisionDeadlines,
    ) -> D9cSupervisionTimeline:
        return cls.from_supervision_deadlines(
            t0,
            normal_work_deadline_seconds=deadlines.normal_work_deadline_seconds,
            cleanup_reserve_seconds=deadlines.cleanup_reserve_seconds,
            wall_seconds=deadlines.wall_seconds,
            final_evidence_reserve_seconds=deadlines.final_evidence_reserve_seconds,
        )

    def term_deadline_for_entry(self, entry_monotonic: float) -> float:
        return min(entry_monotonic + 5.0, self.term_cap, self.p0_03_reserve_end)

    def client_cleanup_deadline_for_entry(self, entry_monotonic: float) -> float:
        # Operational slice remains 15s per entry, capped by full cleanup reserve
        # and the final-evidence reserve boundary.
        return min(
            entry_monotonic + 15.0,
            self.client_cleanup_cap,
            self.p0_03_reserve_end,
        )
