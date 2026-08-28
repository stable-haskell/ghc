#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Monotonic supervision timeline anchored at t0 before owned-client Popen."""
from __future__ import annotations

from dataclasses import dataclass
from typing import TYPE_CHECKING

if TYPE_CHECKING:
    from d9c_supervision_contract import D9cSupervisionDeadlines


@dataclass(frozen=True)
class D9cSupervisionTimeline:
    """105/110/120/178/180 split from single launch anchor t0."""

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
            wall_seconds=180,
            final_evidence_reserve_seconds=2.0,
        )

    @classmethod
    def from_supervision_deadlines(
        cls,
        t0: float,
        *,
        normal_work_deadline_seconds: int,
        wall_seconds: int,
        final_evidence_reserve_seconds: float,
    ) -> D9cSupervisionTimeline:
        normal = float(normal_work_deadline_seconds)
        wall = float(wall_seconds)
        final_reserve = float(final_evidence_reserve_seconds)
        return cls(
            t0=t0,
            work_end=t0 + normal,
            term_cap=t0 + normal + 5.0,
            client_cleanup_cap=t0 + normal + 15.0,
            p0_03_reserve_end=t0 + wall - final_reserve,
            hard_end=t0 + wall,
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
            wall_seconds=deadlines.wall_seconds,
            final_evidence_reserve_seconds=deadlines.final_evidence_reserve_seconds,
        )

    def term_deadline_for_entry(self, entry_monotonic: float) -> float:
        return min(entry_monotonic + 5.0, self.term_cap)

    def client_cleanup_deadline_for_entry(self, entry_monotonic: float) -> float:
        return min(entry_monotonic + 15.0, self.client_cleanup_cap)
