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


def _method_key(frame: dict) -> tuple[str, str, str, str]:
    method = frame.get("method", {}) if isinstance(frame, dict) else {}
    return (
        str(method.get("class", "")),
        str(method.get("name", "")),
        str(method.get("descriptor", "")),
        str(frame.get("compilation", "")) if isinstance(frame, dict) else "",
    )


def jfr_sample_attribution(jfr_json: dict) -> tuple[
    dict[tuple[str, str, str, str], int],
    dict[tuple[str, str, str, str], int],
    int,
]:
    """Attribute ExecutionSample stacks to self vs inclusive counts.

    self_samples counts the frame at stack index 0 (the sampled top frame);
    inclusive_samples counts each distinct method once per sample stack.
    Returns (self_counts, inclusive_counts, total_samples). Non-sample event
    types (Compilation, Deoptimization, GC, allocation) are skipped here and
    summarized by write_hot_lists from their own event payloads.
    """
    self_counts: dict[tuple[str, str, str, str], int] = {}
    inclusive_counts: dict[tuple[str, str, str, str], int] = {}
    total = 0
    for event in jfr_json.get("events", []):
        if not isinstance(event, dict):
            continue
        if event.get("type", "jdk.ExecutionSample") not in (
            "jdk.ExecutionSample",
            "jdk.NativeMethodSample",
        ):
            continue
        stack = event.get("stackTrace", {})
        frames = stack.get("frames", []) if isinstance(stack, dict) else []
        if not frames:
            continue
        total += 1
        top = _method_key(frames[0])
        self_counts[top] = self_counts.get(top, 0) + 1
        seen: set[tuple[str, str, str, str]] = set()
        for frame in frames:
            key = _method_key(frame)
            if key not in seen:
                seen.add(key)
                inclusive_counts[key] = inclusive_counts.get(key, 0) + 1
    return self_counts, inclusive_counts, total


def parse_jfr_hot_methods(jfr_json: dict) -> list[HotMethod]:
    """Extract hot methods from `jfr print --json` output.

    Reports class/method/descriptor, sample counts, and compiled state where
    the recorder observed it. Sampling identifies candidates, not exact
    per-call cost; several generated blocks may share one JVM method, so no
    exact Haskell-function attribution is claimed here.
    """
    self_counts, _, _ = jfr_sample_attribution(jfr_json)
    aggregated: dict[tuple[str, str, str], HotMethod] = {}
    for (cls, name, desc, compiled), count in self_counts.items():
        key = (cls, name, desc)
        if key in aggregated:
            aggregated[key].samples += count
        else:
            aggregated[key] = HotMethod(
                class_name=cls,
                method=name,
                descriptor=desc,
                samples=count,
                compiled_state=compiled,
            )
    ranked = sorted(
        aggregated.values(), key=lambda h: h.samples, reverse=True
    )
    return ranked


def write_hot_lists(
    out_dir: Path,
    hot_methods: list[HotMethod],
    *,
    total_samples: int | None = None,
    jfr_json: dict | None = None,
) -> dict[str, Path]:
    """Write hot-methods.csv plus compilation/allocation/GC summaries.

    Self/inclusive attribution comes from parsed JFR sample stacks (frame at
    index 0 is self; every distinct method per stack is inclusive).
    Compilation, allocation, and GC summaries aggregate their own JFR event
    payloads; unknown payload shapes yield explicit zero counts, never "{}".
    Returns the paths written. Shares are computed against total_samples when
    given; otherwise shares are omitted rather than invented.
    """
    out_dir.mkdir(parents=True, exist_ok=True)
    if jfr_json is not None:
        self_counts, inclusive_counts, parsed_total = jfr_sample_attribution(
            jfr_json
        )
        if total_samples is None:
            total_samples = parsed_total or None
    else:
        self_counts, inclusive_counts = {}, {}
    csv_path = out_dir / "hot-methods.csv"
    with csv_path.open("w", newline="", encoding="utf-8") as fh:
        writer = csv.writer(fh)
        writer.writerow(
            [
                "class", "method", "descriptor", "self_samples",
                "inclusive_samples", "share", "compiled_state",
            ]
        )
        for hot in hot_methods:
            key = (
                hot.class_name, hot.method, hot.descriptor,
                hot.compiled_state,
            )
            inclusive = inclusive_counts.get(key, hot.samples)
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
                    inclusive,
                    share,
                    hot.compiled_state,
                ]
            )
    summaries = {}
    summaries["compilation-summary.json"] = _write_json(
        out_dir / "compilation-summary.json",
        _summarize_compilation(jfr_json),
    )
    summaries["allocation-summary.json"] = _write_json(
        out_dir / "allocation-summary.json",
        _summarize_allocation(jfr_json),
    )
    summaries["gc-summary.json"] = _write_json(
        out_dir / "gc-summary.json", _summarize_gc(jfr_json)
    )
    summaries["hot-methods.csv"] = csv_path
    return summaries


def _write_json(path: Path, payload: dict) -> Path:
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return path


def _summarize_compilation(jfr_json: dict | None) -> dict:
    """Aggregate jdk.Compilation events by method and compiler phase."""
    summary: dict = {
        "events": 0,
        "methods": {},
        "deoptimizations": 0,
    }
    if not jfr_json:
        return summary
    for event in jfr_json.get("events", []):
        if not isinstance(event, dict):
            continue
        etype = event.get("type", "")
        if etype == "jdk.Deoptimization":
            summary["deoptimizations"] += 1
        if etype != "jdk.Compilation":
            continue
        summary["events"] += 1
        method = event.get("method", {})
        key = "{}.{}{}".format(
            method.get("class", ""), method.get("name", ""),
            method.get("descriptor", ""),
        )
        entry = summary["methods"].setdefault(
            key, {"samples": 0, "compile_phases": {}}
        )
        entry["samples"] += 1
        phase = str(event.get("compilePhase", event.get("phase", "unknown")))
        entry["compile_phases"][phase] = (
            entry["compile_phases"].get(phase, 0) + 1
        )
    return summary


def _summarize_allocation(jfr_json: dict | None) -> dict:
    """Aggregate JDK allocation-sample events by class."""
    summary: dict = {
        "events": 0,
        "allocated_bytes": 0,
        "classes": {},
    }
    if not jfr_json:
        return summary
    for event in jfr_json.get("events", []):
        if not isinstance(event, dict):
            continue
        if event.get("type", "") not in (
            "jdk.ObjectAllocationInNewTLAB",
            "jdk.ObjectAllocationOutsideTLAB",
            "jdk.ObjectAllocationSample",
        ):
            continue
        summary["events"] += 1
        obj_class = event.get("objectClass", event.get("class", "unknown"))
        if isinstance(obj_class, dict):
            obj_class = obj_class.get("name", "unknown")
        entry = summary["classes"].setdefault(
            str(obj_class), {"samples": 0, "bytes": 0}
        )
        entry["samples"] += 1
        try:
            weight = int(
                event.get("allocationSize",
                          event.get("tlabSize", event.get("weight", 0)))
            )
        except (TypeError, ValueError):
            weight = 0
        entry["bytes"] += weight
        summary["allocated_bytes"] += weight
    return summary


def _summarize_gc(jfr_json: dict | None) -> dict:
    """Aggregate JDK GC events into counts and pause totals."""
    summary: dict = {
        "events": 0,
        "total_pause_ms": 0.0,
        "collectors": {},
    }
    if not jfr_json:
        return summary
    for event in jfr_json.get("events", []):
        if not isinstance(event, dict):
            continue
        if event.get("type", "") not in (
            "jdk.GarbageCollection",
            "jdk.GCHeapSummary",
            "jdk.YoungGarbageCollection",
            "jdk.OldGarbageCollection",
        ):
            continue
        summary["events"] += 1
        name = str(event.get("collector", event.get("name", event["type"])))
        entry = summary["collectors"].setdefault(
            name, {"events": 0, "pause_ms": 0.0}
        )
        entry["events"] += 1
        try:
            pause = float(event.get("duration", event.get("pause", 0)) or 0)
        except (TypeError, ValueError):
            pause = 0.0
        entry["pause_ms"] += pause
        summary["total_pause_ms"] += pause
    return summary
