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


def _iter_events(jfr_json: object) -> list[dict]:
    """Event list for both payload shapes (defensive: never raises).

    Accepts the legacy flat unit-test shape (``{"events": [...]}``) and
    real JDK 25 ``jfr print --json`` output
    (``{"recording": {"events": [...]}}``). Malformed payloads yield [].
    """
    if not isinstance(jfr_json, dict):
        return []
    recording = jfr_json.get("recording")
    if isinstance(recording, dict):
        events = recording.get("events")
        if isinstance(events, list):
            return [e for e in events if isinstance(e, dict)]
    events = jfr_json.get("events")
    if isinstance(events, list):
        return [e for e in events if isinstance(e, dict)]
    return []


def _event_field(event: dict, name: str, default=None):
    """Field value whether top-level (legacy) or under values (JDK 25)."""
    if name in event:
        return event[name]
    values = event.get("values")
    if isinstance(values, dict):
        return values.get(name, default)
    return default


def _method_class_name(method: object) -> str:
    """Class name for flat (``class``) or JDK 25 (``type.name``) shapes."""
    if not isinstance(method, dict):
        return ""
    cls = method.get("class", "")
    if cls:
        return str(cls)
    nested = method.get("type")
    if isinstance(nested, dict):
        return str(nested.get("name", ""))
    return ""


_ISO_DURATION_RE = re.compile(
    r"^PT(?:(?P<hours>[0-9.]+)H)?(?:(?P<minutes>[0-9.]+)M)?"
    r"(?:(?P<seconds>[0-9.]+)S)?$"
)


def _parse_duration_ms(value: object) -> float:
    """Duration to milliseconds: numeric (legacy, already ms) or ISO-8601.

    JDK 25 ``jfr print --json`` renders durations as ISO-8601 strings such
    as ``"PT0.0125S"`` (seconds); legacy unit-test payloads carry plain
    numbers in milliseconds. Unparseable values yield 0.0, never raise.
    """
    if isinstance(value, bool):
        return 0.0
    if isinstance(value, (int, float)):
        return float(value) if value else 0.0
    if isinstance(value, str):
        text = value.strip()
        if not text:
            return 0.0
        try:
            return float(text)
        except ValueError:
            pass
        match = _ISO_DURATION_RE.match(text)
        if match:
            try:
                seconds = (
                    float(match.group("hours") or 0) * 3600.0
                    + float(match.group("minutes") or 0) * 60.0
                    + float(match.group("seconds") or 0)
                )
            except ValueError:
                return 0.0
            return seconds * 1000.0
    return 0.0


def _method_key(frame: dict) -> tuple[str, str, str, str]:
    method = frame.get("method", {}) if isinstance(frame, dict) else {}
    if not isinstance(method, dict):
        method = {}
    compilation = ""
    if isinstance(frame, dict):
        compilation = frame.get("compilation", frame.get("type", ""))
    return (
        _method_class_name(method),
        str(method.get("name", "")),
        str(method.get("descriptor", "")),
        str(compilation or ""),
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
    for event in _iter_events(jfr_json):
        if _event_field(event, "type", "jdk.ExecutionSample") not in (
            "jdk.ExecutionSample",
            "jdk.NativeMethodSample",
        ):
            continue
        stack = _event_field(event, "stackTrace", {})
        raw_frames = (
            stack.get("frames", []) if isinstance(stack, dict) else []
        )
        frames = (
            [f for f in raw_frames if isinstance(f, dict)]
            if isinstance(raw_frames, list)
            else []
        )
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
    for event in _iter_events(jfr_json):
        etype = _event_field(event, "type", "")
        if etype == "jdk.Deoptimization":
            summary["deoptimizations"] += 1
        if etype != "jdk.Compilation":
            continue
        summary["events"] += 1
        method = _event_field(event, "method", {})
        if not isinstance(method, dict):
            method = {}
        key = "{}.{}{}".format(
            _method_class_name(method), method.get("name", ""),
            method.get("descriptor", ""),
        )
        entry = summary["methods"].setdefault(
            key, {"samples": 0, "compile_phases": {}}
        )
        entry["samples"] += 1
        phase = _event_field(
            event, "compilePhase", _event_field(event, "phase", "unknown")
        )
        phase = str(phase)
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
    for event in _iter_events(jfr_json):
        if _event_field(event, "type", "") not in (
            "jdk.ObjectAllocationInNewTLAB",
            "jdk.ObjectAllocationOutsideTLAB",
            "jdk.ObjectAllocationSample",
        ):
            continue
        summary["events"] += 1
        obj_class = _event_field(
            event, "objectClass",
            _event_field(event, "class", "unknown"),
        )
        if isinstance(obj_class, dict):
            obj_class = obj_class.get("name", "unknown")
        entry = summary["classes"].setdefault(
            str(obj_class), {"samples": 0, "bytes": 0}
        )
        entry["samples"] += 1
        try:
            weight = int(
                _event_field(
                    event, "allocationSize",
                    _event_field(
                        event, "tlabSize",
                        _event_field(event, "weight", 0),
                    ),
                )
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
    for event in _iter_events(jfr_json):
        if _event_field(event, "type", "") not in (
            "jdk.GarbageCollection",
            "jdk.GCHeapSummary",
            "jdk.YoungGarbageCollection",
            "jdk.OldGarbageCollection",
        ):
            continue
        summary["events"] += 1
        name = str(
            _event_field(
                event, "collector",
                _event_field(
                    event, "name",
                    _event_field(event, "type", "unknown"),
                ),
            )
        )
        entry = summary["collectors"].setdefault(
            name, {"events": 0, "pause_ms": 0.0}
        )
        entry["events"] += 1
        pause = _parse_duration_ms(
            _event_field(
                event, "duration", _event_field(event, "pause", 0)
            )
        )
        entry["pause_ms"] += pause
        summary["total_pause_ms"] += pause
    return summary
