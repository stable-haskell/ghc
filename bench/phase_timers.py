# SPDX-License-Identifier: Apache-2.0
"""Per-phase wall timers behind a default-off flag.

Enable with ``GHCJVM_BENCH_PHASES=1``. When unset or any other value, every
``phase`` context is a no-op: no samples, no I/O, no side effects beyond the
wrapped body. Production drivers must not set this flag.
"""
from __future__ import annotations

import os
import time
from contextlib import contextmanager
from dataclasses import dataclass, field
from typing import Iterator, Mapping

#: Exact enablement token. Any other value (including empty / unset) is off.
PHASES_ENV = "GHCJVM_BENCH_PHASES"
PHASES_ON = "1"


def phases_enabled(env: Mapping[str, str] | None = None) -> bool:
    """True only when the phases flag is the exact string ``1``."""
    source = os.environ if env is None else env
    return source.get(PHASES_ENV) == PHASES_ON


@dataclass
class PhaseSample:
    name: str
    start_ns: int
    end_ns: int

    @property
    def wall_ns(self) -> int:
        return self.end_ns - self.start_ns

    def as_dict(self) -> dict[str, int | str]:
        return {
            "name": self.name,
            "start_ns": self.start_ns,
            "end_ns": self.end_ns,
            "wall_ns": self.wall_ns,
        }


@dataclass
class PhaseTimer:
    """Collects phase samples when enabled; otherwise records nothing."""

    enabled: bool = field(default_factory=phases_enabled)
    samples: list[PhaseSample] = field(default_factory=list)

    @contextmanager
    def phase(self, name: str) -> Iterator[None]:
        if not self.enabled:
            yield
            return
        start = time.perf_counter_ns()
        try:
            yield
        finally:
            end = time.perf_counter_ns()
            self.samples.append(PhaseSample(name=name, start_ns=start, end_ns=end))

    def raw_phases(self) -> list[dict[str, int | str]]:
        return [s.as_dict() for s in self.samples]
