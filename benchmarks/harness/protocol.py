# SPDX-License-Identifier: Apache-2.0
"""Cold-e2e / phase-split / warm-jit protocol helpers (Sections 3, 4, 6, 14).

Pure functions over supervisor observations and startup-trace records so the
unit tests exercise the accounting without launching processes.
"""
from __future__ import annotations

import hashlib
import json
from dataclasses import dataclass, field
from pathlib import Path

# Fixed phase names emitted by StartupTimings (Section 4).
PHASE_NAMES = (
    "jar_read",
    "metadata_parse",
    "reachability_linking",
    "generated_class_load_init",
    "rts_init",
    "haskell_run_main_io",
    "shutdown",
)

# Aggregate defined in Section 4 (exclusive intervals only).
LINK_PHASES = (
    "jar_read",
    "metadata_parse",
    "reachability_linking",
    "generated_class_load_init",
)

SAMPLE_SCHEMA = "ghcjvm-native-jvm-sample-v1"

# Fields that must match for --compare to be meaningful (Section 7).
BASELINE_COMPAT_KEYS = (
    "benchmark",
    "variant",
    "mode",
    "runtime",
    "opt_level",
    "input_manifest_sha256",
    "artifact_packaging",
    "compiler",
    "jdk_version",
    "platform",
    "cell_key",
)


def ns_from_sec_nsec(sec: int, nsec: int) -> int:
    """Convert a (seconds, nanoseconds) pair to whole nanoseconds."""
    return int(sec) * 1_000_000_000 + int(nsec)


def ns_to_ms(ns: int | float) -> float:
    """Convert nanoseconds to milliseconds (float)."""
    return float(ns) / 1_000_000.0


@dataclass
class OracleResult:
    stdout_equal: bool
    exit_equal: bool

    @property
    def measurement_eligible(self) -> bool:
        return self.stdout_equal and self.exit_equal


def check_oracle(
    native_stdout: bytes,
    native_exit: int | None,
    candidate_stdout: bytes,
    candidate_exit: int | None,
) -> OracleResult:
    """Byte-exact differential oracle gate (Section 14).

    No whitespace normalization, no line sorting, no stderr folding.
    Any mismatch marks the sample measurement-ineligible.
    """
    return OracleResult(
        stdout_equal=candidate_stdout == native_stdout,
        exit_equal=candidate_exit == native_exit,
    )


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def mxbean_or_none(value) -> int | None:
    """Unsupported MXBean counters are null, never zero (Section 5).

    The JDK reports -1 for undefined cumulative counters; pass None through.
    """
    if value is None:
        return None
    try:
        ivalue = int(value)
    except (TypeError, ValueError):
        return None
    if ivalue < 0:
        return None
    return ivalue


@dataclass
class MetricsCheck:
    ok: bool
    reason: str = ""
    samples: int = 0


def check_metrics_file(path: Path, expected_samples: int) -> MetricsCheck:
    """Detect missing or truncated sidecar metrics (warm-jit protocol).

    The driver writes one ``sample ...`` line per measured iteration after
    the timed region; fewer lines means a truncated or missing record.
    """
    try:
        text = path.read_text(encoding="utf-8")
    except FileNotFoundError:
        return MetricsCheck(ok=False, reason="missing")
    except OSError as exc:
        return MetricsCheck(ok=False, reason=f"unreadable: {exc}")
    lines = [ln for ln in text.splitlines() if ln.startswith("sample ")]
    if len(lines) < expected_samples:
        return MetricsCheck(
            ok=False,
            reason=f"truncated: {len(lines)}/{expected_samples} samples",
            samples=len(lines),
        )
    return MetricsCheck(ok=True, samples=len(lines))


@dataclass
class PhaseSpan:
    name: str
    inclusive_ns: int | None
    exclusive_ns: int | None
    image_id: str = ""


def exclusive_from_nested(
    spans: list[tuple[str, int, int, list[str]]],
) -> dict[str, int]:
    """Compute exclusive intervals from nested spans.

    Each entry is ``(name, start_ns, end_ns, children_names)`` where children
    are strictly nested inside the parent. Exclusive time subtracts the
    inclusive time of direct children once, so nested
    ``generated_class_load_init`` inside ``reachability_linking`` is never
    double-counted. Raises ValueError on negative durations or bad nesting.
    """
    by_name = {name: (start, end) for name, start, end, _ in spans}
    exclusive: dict[str, int] = {}
    for name, start, end, children in spans:
        if end < start:
            raise ValueError(f"negative duration for phase {name}")
        child_total = 0
        for child in children:
            if child not in by_name:
                raise ValueError(f"unknown child phase {child} of {name}")
            cstart, cend = by_name[child]
            if cstart < start or cend > end:
                raise ValueError(f"child phase {child} not nested in {name}")
            child_total += cend - cstart
        excl = (end - start) - child_total
        if excl < 0:
            raise ValueError(f"negative exclusive interval for phase {name}")
        exclusive[name] = excl
    return exclusive


def parse_startup_trace(path: Path) -> list[dict]:
    """Parse a StartupTimings JSONL trace into per-image records.

    Returns [] when the file is absent (flag-off runs have no trace); raises
    ValueError on malformed JSONL so missing trace data is never read as
    zero cost.
    """
    try:
        text = path.read_text(encoding="utf-8")
    except FileNotFoundError:
        return []
    records = []
    for lineno, line in enumerate(text.splitlines(), start=1):
        if not line.strip():
            continue
        try:
            records.append(json.loads(line))
        except json.JSONDecodeError as exc:
            raise ValueError(f"{path}:{lineno}: malformed trace line: {exc}")
    return records


def aggregate_phase_images(records: list[dict]) -> dict[str, int | None]:
    """Sum phase durations across re-exec images without double counting.

    Each image contributes its own exclusive intervals; durations (not raw
    timestamps from different images) are summed. ``t_vm_boot`` stays an
    upper bound when entries carry different clock domains. Returns the
    reported field mapping of Section 4 plus the link aggregate.
    """
    totals: dict[str, int] = {name: 0 for name in PHASE_NAMES}
    images = 0
    boot_upper_bound: int | None = None
    for record in records:
        images += 1
        for phase in record.get("phases", []):
            name = phase.get("name")
            if name not in totals:
                continue
            excl = phase.get("exclusive_ns")
            if excl is None:
                continue
            totals[name] += int(excl)
        bound = record.get("t_vm_boot_upper_bound_ns")
        if bound is not None:
            boot_upper_bound = int(bound) + (boot_upper_bound or 0)
    link = sum(totals[name] for name in LINK_PHASES)
    result: dict[str, int | None] = {
        "images": images,
        "t_jar_read_and_link": link,
        "t_vm_boot_ns": None,
        "t_vm_boot_upper_bound_ns": boot_upper_bound,
    }
    for name in PHASE_NAMES:
        result[name] = totals[name]
    return result


def check_baseline_compatible(candidate: dict, baseline: dict) -> list[str]:
    """List configuration mismatches that invalidate a --compare campaign.

    Returns [] when compatible. Any entry rejects the comparison instead of
    rescaling across different configurations (Section 7).
    """
    mismatches = []
    for key in BASELINE_COMPAT_KEYS:
        if candidate.get(key) != baseline.get(key):
            mismatches.append(
                f"{key}: candidate={candidate.get(key)!r} "
                f"baseline={baseline.get(key)!r}"
            )
    return mismatches


def new_sample(
    *,
    benchmark: str,
    variant: str,
    mode: str,
    runtime: str,
    block: int,
    fork: int,
    input_manifest_sha256: str,
    artifact_sha256: str,
    wall_ns: int | None,
    outcome_kind: str,
    oracle: OracleResult,
    campaign: str = "",
    cell_key: str | None = None,
    opt_level: str | None = None,
    artifact_packaging: str | None = None,
    compiler: str | None = None,
    jdk_version: str | None = None,
    platform: str | None = None,
    argv: list[str] | None = None,
    host: str | None = None,
    clock: str | None = None,
) -> dict:
    """Build a schema-conformant raw sample record (Section 13)."""
    return {
        "schema": SAMPLE_SCHEMA,
        "benchmark": benchmark,
        "variant": variant,
        "mode": mode,
        "runtime": runtime,
        "campaign": campaign,
        "cell_key": cell_key,
        "opt_level": opt_level,
        "artifact_packaging": artifact_packaging,
        "compiler": compiler,
        "jdk_version": jdk_version,
        "platform": platform,
        "argv": list(argv) if argv is not None else None,
        "host": host,
        "clock": clock,
        "block": block,
        "fork": fork,
        "iteration": None,
        "input_manifest_sha256": input_manifest_sha256,
        "artifact_sha256": artifact_sha256,
        "warmup": False,
        "wall_ns": wall_ns,
        "outcome": {"kind": outcome_kind},
        "oracle": {
            "stdout_equal": oracle.stdout_equal,
            "exit_equal": oracle.exit_equal,
        },
        "measurement_eligible": oracle.measurement_eligible,
    }


def validate_sample(record: dict) -> list[str]:
    """Structural validation for a raw sample record."""
    errors = []
    if record.get("schema") != SAMPLE_SCHEMA:
        errors.append(f"schema: expected {SAMPLE_SCHEMA}")
    for key in (
        "benchmark",
        "mode",
        "runtime",
        "input_manifest_sha256",
        "artifact_sha256",
        "outcome",
        "oracle",
        "measurement_eligible",
    ):
        if key not in record:
            errors.append(f"missing: {key}")
    wall = record.get("wall_ns")
    if wall is not None and (not isinstance(wall, int) or wall < 0):
        errors.append("wall_ns: must be a nonnegative integer or null")
    oracle = record.get("oracle", {})
    eligible = record.get("measurement_eligible")
    if isinstance(oracle, dict) and isinstance(eligible, bool):
        expect = bool(oracle.get("stdout_equal") and oracle.get("exit_equal"))
        if eligible and not expect:
            errors.append("measurement_eligible: true despite oracle mismatch")
    return errors
