# SPDX-License-Identifier: Apache-2.0
"""Automatic JFR diagnostic reruns and hot-method extraction (Section 15).

JFR runs are diagnostic reruns excluded from headline timing. Profiling
never covers the whole corpus: only cells whose unprofiled warm ratio
exceeds the configured threshold are enqueued.
"""
from __future__ import annotations

import csv
import json
import re
import subprocess
from dataclasses import dataclass, field
from pathlib import Path

DEFAULT_JFR_THRESHOLD = 5.0
JFR_EVENTS = (
    "jdk.ExecutionSample",
    "jdk.NativeMethodSample",
    "jdk.Compilation",
    "jdk.Deoptimization",
)

HOT_METHOD_RE = re.compile(
    r"^(?P<class>[A-Za-z0-9_/$.-]+)\.(?P<method>[A-Za-z0-9_$<>]+)"
    r"(?P<desc>\(.*\))?\s+(?P<samples>\d+)\s*$"
)


def should_trigger_jfr(
    ratio: float | None,
    ci_lo: float | None,
    ci_hi: float | None,
    *,
    threshold: float = DEFAULT_JFR_THRESHOLD,
    use_interval: bool = False,
) -> bool:
    """Decide whether a cell earns a diagnostic JFR rerun.

    Default rule keys on the point estimate (ratio > threshold). When
    use_interval is set, the lower confidence bound must clear the threshold,
    so statistically uncertain cells stay unprofiled unless explicitly asked.
    """
    if ratio is None:
        return False
    if use_interval:
        if ci_lo is None:
            return False
        return ci_lo > threshold
    return ratio > threshold


def jfr_launch_argv(
    *,
    java: str,
    settings: Path,
    recording_path: Path,
    maxsize_mb: int = 128,
) -> list[str]:
    """Bounded JFR recording flags for a diagnostic single-image launch."""
    return [
        java,
        f"-XX:StartFlightRecording=name=bench,"
        f"settings={settings},"
        f"filename={recording_path},"
        f"dumponexit=true,maxsize={maxsize_mb}m",
    ]


@dataclass
class HotMethod:
    class_name: str
    method: str
    descriptor: str = ""
    samples: int = 0
    compiled_state: str = ""


def parse_jfr_hot_methods(jfr_json: dict) -> list[HotMethod]:
    """Extract hot methods from `jfr print --json` output.

    Reports class/method/descriptor, sample counts, and compiled state where
    the recorder observed it. Sampling identifies candidates, not exact
    per-call cost; several generated blocks may share one JVM method, so no
    exact Haskell-function attribution is claimed here.
    """
    methods: list[HotMethod] = []
    for event in jfr_json.get("events", []):
        stack = event.get("stackTrace", {})
        frames = stack.get("frames", []) if isinstance(stack, dict) else []
        for frame in frames:
            method = frame.get("method", {})
            methods.append(
                HotMethod(
                    class_name=str(method.get("class", "")),
                    method=str(method.get("name", "")),
                    descriptor=str(method.get("descriptor", "")),
                    samples=1,
                    compiled_state=str(frame.get("compilation", "")),
                )
            )
    # Aggregate identical (class, method, descriptor) observations.
    aggregated: dict[tuple[str, str, str], HotMethod] = {}
    for hot in methods:
        key = (hot.class_name, hot.method, hot.descriptor)
        if key in aggregated:
            aggregated[key].samples += 1
        else:
            aggregated[key] = hot
    ranked = sorted(
        aggregated.values(), key=lambda h: h.samples, reverse=True
    )
    return ranked


def write_hot_lists(
    out_dir: Path,
    hot_methods: list[HotMethod],
    *,
    total_samples: int | None = None,
) -> dict[str, Path]:
    """Write hot-methods.csv plus empty compilation/allocation/GC summaries.

    Returns the paths written. Shares are computed against total_samples when
    given; otherwise shares are omitted rather than invented.
    """
    out_dir.mkdir(parents=True, exist_ok=True)
    csv_path = out_dir / "hot-methods.csv"
    with csv_path.open("w", newline="", encoding="utf-8") as fh:
        writer = csv.writer(fh)
        writer.writerow(
            ["class", "method", "descriptor", "samples", "share", "compiled_state"]
        )
        for hot in hot_methods:
            share = (
                f"{hot.samples / total_samples:.4f}"
                if total_samples
                else ""
            )
            writer.writerow(
                [
                    hot.class_name,
                    hot.method,
                    hot.descriptor,
                    hot.samples,
                    share,
                    hot.compiled_state,
                ]
            )
    summaries = {}
    for name in (
        "compilation-summary.json",
        "allocation-summary.json",
        "gc-summary.json",
    ):
        path = out_dir / name
        path.write_text("{}\n", encoding="utf-8")
        summaries[name] = path
    summaries["hot-methods.csv"] = csv_path
    return summaries
