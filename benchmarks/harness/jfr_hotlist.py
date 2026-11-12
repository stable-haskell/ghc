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
    delay_s: float | None = None,
) -> list[str]:
    """Bounded JFR recording flags for a diagnostic single-image launch.

    ``delay_s`` optionally defers the recording start (steady-state
    ``delay=``) so whole-process startup/classloading can be skipped in
    diagnostic reruns only. ``None``/non-positive means no delay.
    HotSpot ``-XX:StartFlightRecording`` only accepts integer nanotime
    quantities (``ms``/``ns``/``s``), so the delay is emitted as whole
    milliseconds (``delay=<N>ms``); sub-millisecond delays round to no
    delay rather than emitting a rejected decimal quantity.
    """
    flags = (
        f"-XX:StartFlightRecording=name=bench,"
        f"settings={settings},"
        f"filename={recording_path},"
        f"dumponexit=true,maxsize={maxsize_mb}m"
    )
    if delay_s is not None and delay_s > 0:
        delay_ms = int(round(delay_s * 1000))
        if delay_ms >= 1:
            flags += f",delay={max(1, delay_ms)}ms"
    return [java, flags]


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


def _method_base_key(frame: dict) -> tuple[str, str, str]:
    """Method identity without execution state: (class, method, descriptor)."""
    cls, name, desc, _ = _method_key(frame)
    return (cls, name, desc)


# Compilation-tier ranking for dominant-state selection (higher = more
# compiled). Unknown non-empty states rank above "" but below interpreted
# so a real observation always beats a missing one; ties break
# lexicographically (larger wins) for full determinism.
_INTERPRETED_STATES = {"interpreted"}
_C1_STATES = {"c1"}
_C2_STATES = {"c2"}


def _compiled_state_rank(state: str) -> int:
    if not state:
        return 0
    text = state.strip()
    lowered = text.lower()
    if lowered in _INTERPRETED_STATES:
        return 1
    if lowered in _C1_STATES:
        return 2
    if lowered in _C2_STATES:
        return 3
    if lowered == "jit compiled":
        return 4
    return 2


def _dominant_compiled_state(counts: dict[str, int]) -> str:
    """Dominant execution state by self samples.

    ``counts`` maps compiled_state -> self samples. Higher compilation
    tier wins; ties break toward the lexicographically larger state so
    the choice is deterministic across runs and JDKs.
    """
    best: str | None = None
    best_key: tuple[int, str] | None = None
    for state, count in counts.items():
        key = (_compiled_state_rank(state), state)
        if best is None or (count, key) > (counts[best], best_key):  # type: ignore[arg-type]
            best = state
            best_key = key
    return best or ""


def _inclusive_by_method_key(jfr_json: dict | None) -> dict[
    tuple[str, str, str], int
]:
    """Inclusive samples keyed by method identity (no execution state).

    Each distinct (class, method, descriptor) counts once per sample
    stack, so recursive frames are never double-counted and
    inclusive >= self always holds after aggregation.
    """
    inclusive: dict[tuple[str, str, str], int] = {}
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
        seen: set[tuple[str, str, str]] = set()
        for frame in frames:
            key = _method_base_key(frame)
            if key not in seen:
                seen.add(key)
                inclusive[key] = inclusive.get(key, 0) + 1
    return inclusive


_CLASSLOAD_NOISE_PREFIXES = (
    "jdk.internal.loader.",
    "java.util.zip.",
)


def _is_classload_noise(class_name: str) -> bool:
    """Whole-process startup/classload noise for the guest-only view."""
    normalized = class_name.replace("/", ".")
    return normalized.startswith(_CLASSLOAD_NOISE_PREFIXES)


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
    samples_by_state: dict[tuple[str, str, str], dict[str, int]] = {}
    for (cls, name, desc, compiled), count in self_counts.items():
        key = (cls, name, desc)
        states = samples_by_state.setdefault(key, {})
        states[compiled] = states.get(compiled, 0) + count
    aggregated: dict[tuple[str, str, str], HotMethod] = {}
    for (cls, name, desc), states in samples_by_state.items():
        aggregated[(cls, name, desc)] = HotMethod(
            class_name=cls,
            method=name,
            descriptor=desc,
            samples=sum(states.values()),
            compiled_state=_dominant_compiled_state(states),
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
    index 0 is self; every distinct method identity per stack is inclusive,
    keyed by (class, method, descriptor) so recursive frames count once and
    inclusive >= self holds after cross-state aggregation; the reported
    compiled_state is the dominant state by self samples). Also writes the
    filtered guest-hot-methods.csv view alongside the complete file.
    Compilation, allocation, and GC summaries aggregate their own JFR event
    payloads; unknown payload shapes yield explicit zero counts, never "{}".
    Returns the paths written. Shares are computed against total_samples when
    given; otherwise shares are omitted rather than invented.
    """
    out_dir.mkdir(parents=True, exist_ok=True)
    if jfr_json is not None:
        _, _, parsed_total = jfr_sample_attribution(jfr_json)
        inclusive_by_base = _inclusive_by_method_key(jfr_json)
        if total_samples is None:
            total_samples = parsed_total or None
    else:
        inclusive_by_base = {}
    rows: list[list[object]] = []
    for hot in hot_methods:
        base = (hot.class_name, hot.method, hot.descriptor)
        inclusive = inclusive_by_base.get(base, hot.samples)
        # Aggregation across execution states must never report
        # inclusive < self for the same method identity.
        inclusive = max(inclusive, hot.samples)
        share = (
            f"{hot.samples / total_samples:.4f}"
            if total_samples
            else ""
        )
        rows.append(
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
    header = [
        "class", "method", "descriptor", "self_samples",
        "inclusive_samples", "share", "compiled_state",
    ]
    csv_path = out_dir / "hot-methods.csv"
    with csv_path.open("w", newline="", encoding="utf-8") as fh:
        writer = csv.writer(fh)
        writer.writerow(header)
        writer.writerows(rows)
    # Guest/steady-state view: hot-methods.csv stays complete and honest;
    # guest-hot-methods.csv filters whole-process startup/classload noise
    # (jdk.internal.loader.*, java.util.zip.*) that overwhelms short
    # kernels, without hiding anything from the complete file.
    guest_path = out_dir / "guest-hot-methods.csv"
    with guest_path.open("w", newline="", encoding="utf-8") as fh:
        writer = csv.writer(fh)
        writer.writerow(header)
        writer.writerows(
            row for row in rows if not _is_classload_noise(str(row[0]))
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
    summaries["guest-hot-methods.csv"] = guest_path
    return summaries


def _write_json(path: Path, payload: dict) -> Path:
    path.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")
    return path


def _compilation_method_key(method: object) -> str:
    if not isinstance(method, dict):
        method = {}
    return "{}.{}{}".format(
        _method_class_name(method), method.get("name", ""),
        method.get("descriptor", ""),
    )


def _first_field(event: dict, names: list[str], default=None):
    for name in names:
        value = _event_field(event, name, None)
        if value is not None:
            return value
    return default


def _is_truthy(value: object) -> bool:
    if isinstance(value, bool):
        return value
    if isinstance(value, (int, float)):
        return bool(value)
    if isinstance(value, str):
        return value.strip().lower() in ("true", "1", "yes", "osr")
    return False


def _method_has_content(method: object) -> bool:
    """Whether a compilation method payload names a real method.

    ``jdk.CompilationFailure`` often carries no ``method`` field at all;
    an empty or absent payload must fall back to compileId correlation
    or ``"<unknown>"`` rather than a blank key.
    """
    if isinstance(method, str):
        return bool(method.strip())
    if isinstance(method, dict):
        for name in ("class", "name", "descriptor", "type"):
            value = method.get(name)
            if isinstance(value, dict):
                if value.get("name"):
                    return True
            elif value:
                return True
    return False


def _compile_id_of(event: dict):
    """compileId for OpenJDK 25 compilation correlation, if present."""
    value = _first_field(
        event, ["compileId", "compileID", "compile_id"], None
    )
    if value is None or isinstance(value, bool):
        return None
    if isinstance(value, (int, float, str)):
        return value
    return None


def _is_explicit_failure(value: object) -> bool:
    """Explicit falsey compilation-success flag (bool or false-like)."""
    if value is None or _is_truthy(value):
        return False
    return (
        isinstance(value, bool)
        or str(value).strip().lower() in ("false", "0", "no", "failed")
    )


def _summarize_compilation(jfr_json: dict | None) -> dict:
    """Aggregate jdk.Compilation events by method and compiler phase.

    Backward-compatible keys (``events``, ``methods`` with ``samples``
    and ``compile_phases``, ``deoptimizations``) keep their exact shape.
    Enrichment retains compilation level/tier, compiler (c1/c2/...),
    OSR, succeeded/failure (``jdk.CompilationFailure``), and
    ``jdk.Deoptimization`` counts/methods when present. OpenJDK 25
    correlation: ``jdk.Compilation`` carries ``compileId`` plus
    ``method`` (and the historical ``"succeded"`` success spelling),
    while ``jdk.CompilationFailure`` carries ``compileId`` plus
    ``failureMessage`` and often no ``method`` at all, so failures are
    attributed via a compileId -> method map without double-counting a
    compileId already failed via ``jdk.Compilation``.
    """
    summary: dict = {
        "events": 0,
        "compilations": 0,
        "methods": {},
        "deoptimizations": 0,
        "deoptimization_methods": {},
        "deoptimization_reasons": {},
        "failures": 0,
        "failure_methods": {},
        "failure_reasons": {},
        "compilers": {},
        "levels": {},
        "osr_compilations": 0,
    }
    if not jfr_json:
        return summary
    events = _iter_events(jfr_json)
    # Pass 1 (order-independent): correlate compileId -> method key from
    # any compilation event carrying both, and note compileIds whose
    # jdk.Compilation already reports an explicit failure.
    compile_id_to_method: dict = {}
    failed_compile_ids: set = set()
    for event in events:
        etype = _event_field(event, "type", "")
        if etype not in (
            "jdk.Compilation", "jdk.CompilationFailure",
            "jdk.CompileFailure",
        ):
            continue
        cid = _compile_id_of(event)
        if cid is not None and _method_has_content(
            _event_field(event, "method", None)
        ):
            compile_id_to_method.setdefault(
                cid,
                _compilation_method_key(
                    _event_field(event, "method", None),
                ),
            )
        if etype == "jdk.Compilation" and _is_explicit_failure(
            _first_field(
                event,
                ["succeeded", "succeded", "success", "successful"],
                None,
            )
        ):
            if cid is not None:
                failed_compile_ids.add(cid)
    for event in events:
        etype = _event_field(event, "type", "")
        if etype == "jdk.Deoptimization":
            summary["deoptimizations"] += 1
            method = _event_field(event, "method", {})
            dkey = _compilation_method_key(method)
            summary["deoptimization_methods"][dkey] = (
                summary["deoptimization_methods"].get(dkey, 0) + 1
            )
            reason = _first_field(
                event, ["reason", "deoptReason", "action", "trapReason"],
                "unknown",
            )
            reason = str(reason)
            summary["deoptimization_reasons"][reason] = (
                summary["deoptimization_reasons"].get(reason, 0) + 1
            )
            continue
        if etype in ("jdk.CompilationFailure", "jdk.CompileFailure"):
            cid = _compile_id_of(event)
            method = _event_field(event, "method", None)
            if _method_has_content(method):
                fkey = _compilation_method_key(method)
            elif cid is not None and cid in compile_id_to_method:
                fkey = compile_id_to_method[cid]
            else:
                fkey = "<unknown>"
            reason = _first_field(
                event,
                ["failureMessage", "failureReason", "reason", "message"],
                "unknown",
            )
            reason = str(reason)
            summary["failure_reasons"][reason] = (
                summary["failure_reasons"].get(reason, 0) + 1
            )
            if cid is not None and cid in failed_compile_ids:
                # Already counted via the correlated jdk.Compilation
                # failure flag; do not double-count the same compileId.
                continue
            summary["failures"] += 1
            summary["failure_methods"][fkey] = (
                summary["failure_methods"].get(fkey, 0) + 1
            )
            entry = summary["methods"].setdefault(
                fkey,
                {
                    "samples": 0, "compile_phases": {},
                    "compilers": {}, "levels": {}, "osr": 0,
                    "failures": 0,
                },
            )
            entry["failures"] = entry.get("failures", 0) + 1
            continue
        if etype != "jdk.Compilation":
            continue
        succeeded = _first_field(
            event,
            ["succeeded", "succeded", "success", "successful"],
            None,
        )
        if _is_explicit_failure(succeeded):
            # Explicit failure flag on a Compilation event (OpenJDK
            # spells this field "succeded").
            summary["failures"] += 1
            method = _event_field(event, "method", {})
            fkey = _compilation_method_key(method)
            summary["failure_methods"][fkey] = (
                summary["failure_methods"].get(fkey, 0) + 1
            )
            entry = summary["methods"].setdefault(
                fkey,
                {
                    "samples": 0, "compile_phases": {},
                    "compilers": {}, "levels": {}, "osr": 0,
                    "failures": 0,
                },
            )
            entry["failures"] = entry.get("failures", 0) + 1
        summary["events"] += 1
        summary["compilations"] += 1
        method = _event_field(event, "method", {})
        if not isinstance(method, dict):
            method = {}
        key = _compilation_method_key(method)
        entry = summary["methods"].setdefault(
            key,
            {
                "samples": 0, "compile_phases": {},
                "compilers": {}, "levels": {}, "osr": 0, "failures": 0,
            },
        )
        for legacy in ("compile_phases", "compilers", "levels"):
            entry.setdefault(legacy, {})
        entry.setdefault("osr", 0)
        entry.setdefault("failures", 0)
        entry["samples"] += 1
        phase = _event_field(
            event, "compilePhase", _event_field(event, "phase", "unknown")
        )
        phase = str(phase)
        entry["compile_phases"][phase] = (
            entry["compile_phases"].get(phase, 0) + 1
        )
        compiler = _first_field(
            event,
            ["compiler", "compilerName", "compileCompiler", "c1", "c2"],
            None,
        )
        # A bare compilePhase of "c1"/"c2" also names the compiler.
        if compiler is None and str(phase).strip().lower() in ("c1", "c2"):
            compiler = str(phase).strip().lower()
        if compiler is not None:
            compiler = str(compiler)
            entry["compilers"][compiler] = (
                entry["compilers"].get(compiler, 0) + 1
            )
            summary["compilers"][compiler] = (
                summary["compilers"].get(compiler, 0) + 1
            )
        level = _first_field(
            event, ["compileLevel", "level", "tier", "compLevel"], None
        )
        if level is not None:
            level = str(level)
            entry["levels"][level] = entry["levels"].get(level, 0) + 1
            summary["levels"][level] = summary["levels"].get(level, 0) + 1
        osr = _first_field(event, ["isOsr", "isOSR", "osr"], None)
        if osr is not None and _is_truthy(osr):
            entry["osr"] += 1
            summary["osr_compilations"] += 1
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
