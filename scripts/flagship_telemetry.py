#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Real build telemetry sampler for flagship app/variant builds (Lane 56).

Stdlib-only helper imported by ``scripts/run_flagship_apps_matrix.py``.
``sample_build`` launches one build command in its own process session
(``start_new_session=True``) with a bounded wall timeout and whole-group
``SIGKILL`` plus reap on expiry, and samples the aggregateRSS/CPU of the
process group every ``sample_interval`` seconds (default ``0.25``) via
``ps -o pid=,pgid=,rss=,pcpu=``.

Every number returned was observed from a real child process tree; nothing
is synthesized. When a toolchain has not been executed, callers must use
``empty_telemetry`` (``samples == []``) and display an honest
``PENDING`` / ``NOT YET RUN`` state instead of inventing values
(``INV-TEST-002``).

Note [Telemetry process-group sampling]:
  The child is a session/group leader, so ``os.getpgid(child.pid)`` is the
  group id to aggregate. Each tick runs ``ps`` once and sums ``rss``
  (KiB on both Linux and macOS) and ``%cpu`` over rows whose ``pgid``
  matches. Short-lived grandchildren that exit between ticks are missed;
  that under-counts rather than invents, which is the honest direction.
  ``ps`` uses ``key=`` (trailing ``=``) to suppress headers on both
  platforms. A failing ``ps`` tick is skipped, never fatal: wall time,
  exit code, and logs are still recorded.
"""

from __future__ import annotations

import math
import os
import re
import signal
import subprocess
import time

#: Default sampling cadence (seconds) and hard sample cap. 2400 samples
#: at 0.25s cover a 600s build; hitting the cap stops appending (and sets
#: ``truncated``) but the build itself keeps running to its timeout.
SAMPLE_INTERVAL = 0.25
MAX_SAMPLES = 2400

#: Substrings (upper-cased) that disqualify an env var from reaching a
#: build child. Ambient credentials never reach a subprocess.
_SECRET_ENV_SUBSTRINGS = ("TOKEN", "SECRET", "CREDENTIAL", "PASSWORD",
                          "PRIVATE", "KEY", "AUTH")

# Note [B3 Python Tooling Perf]: the per-variable seven-substring scan is
# one precompiled alternation probe. All literals are plain ``[A-Z]+``,
# so ``_SECRET_ENV_RE.search(k.upper())`` is true exactly when
# ``any(s in k.upper() ...)`` was; verdicts are byte-identical while the
# scrub drops from O(7) substring probes to one regex scan per variable.
_SECRET_ENV_RE = re.compile("|".join(_SECRET_ENV_SUBSTRINGS))


def sanitized_env(extra: dict[str, str] | None = None) -> dict[str, str]:
    """Credential-stripped child environment (deterministic builds)."""
    env = {k: v for k, v in os.environ.items()
           if not _SECRET_ENV_RE.search(k.upper())}
    env["LC_ALL"] = "C"
    env["TZ"] = "UTC"
    if extra:
        env.update(extra)
    return env


def _sample_group(pgid: int) -> tuple[float, float] | None:
    """Return ``(rss_mb, cpu_pct)`` aggregated over one process group.

    ``None`` means the ``ps`` tick itself failed (skip, do not fabricate).
    """
    try:
        proc = subprocess.run(
            ["ps", "-A", "-o", "pid=,pgid=,rss=,pcpu="],
            capture_output=True, text=True, timeout=15,
            env={"PATH": os.environ.get("PATH", "/usr/bin:/bin"),
                 "LC_ALL": "C"})
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    rss_kb = 0.0
    cpu = 0.0
    for line in proc.stdout.splitlines():
        parts = line.split()
        if len(parts) != 4:
            continue
        try:
            row_pgid = int(parts[1])
            row_rss = float(parts[2])
            row_cpu = float(parts[3])
        except ValueError:
            continue
        if row_pgid != pgid:
            continue
        if not (math.isfinite(row_rss) and math.isfinite(row_cpu)):
            continue
        rss_kb += max(row_rss, 0.0)
        cpu += max(row_cpu, 0.0)
    return (rss_kb / 1024.0, cpu)


def empty_telemetry(reason: str = "not-yet-run") -> dict:
    """Honest zero record for a build that has not been executed.

    ``samples == []`` and all peaks ``None``; renderers must show
    ``PENDING`` / ``NOT YET RUN`` for these (never zeros-as-data).
    """
    return {
        "wall_seconds": None,
        "peak_rss_mb": None,
        "avg_cpu_pct": None,
        "peak_cpu_pct": None,
        "samples": [],
        "truncated": False,
        "reason": reason,
    }


def sample_build(argv: list[str], *, cwd: str | None = None,
                 timeout: float = 600.0,
                 sample_interval: float = SAMPLE_INTERVAL,
                 max_samples: int = MAX_SAMPLES,
                 extra_env: dict[str, str] | None = None,
                 stdin_bytes: bytes = b"") -> dict:
    """Run ``argv`` sampled; return the observed telemetry record.

    The record carries ``command``, ``exit_code`` (``None`` on timeout),
    ``timed_out``, ``wall_seconds``, ``peak_rss_mb``, ``avg_cpu_pct``,
    ``peak_cpu_pct``, ``samples`` (``{"t", "rss_mb", "cpu_pct"}``),
    ``truncated``, ``stdout`` and ``stderr`` (decoded with replacement).
    On timeout the whole process group is SIGKILLed and reaped before
    return; no orphan is left behind.
    """
    interval = max(float(sample_interval), 0.01)
    cap = max(int(max_samples), 1)
    cmd = [str(a) for a in argv]
    proc = subprocess.Popen(
        cmd,
        stdin=subprocess.PIPE if stdin_bytes else None,
        stdout=subprocess.PIPE, stderr=subprocess.PIPE,
        cwd=cwd or os.getcwd(), env=sanitized_env(extra_env),
        start_new_session=True)
    try:
        pgid = os.getpgid(proc.pid)
    except OSError:
        pgid = proc.pid
    samples: list[dict] = []
    peak_rss = 0.0
    peak_cpu = 0.0
    cpu_sum = 0.0
    cpu_count = 0
    truncated = False
    t0 = time.monotonic()
    timed_out = False
    try:
        while True:
            rc = proc.poll()
            now = time.monotonic()
            elapsed = now - t0
            if rc is not None:
                break
            if elapsed >= timeout:
                timed_out = True
                try:
                    os.killpg(pgid, signal.SIGKILL)
                except (ProcessLookupError, PermissionError, OSError):
                    pass
                break
            if len(samples) < cap:
                tick = _sample_group(pgid)
                if tick is not None:
                    rss_mb, cpu_pct = tick
                    samples.append({"t": round(elapsed, 3),
                                    "rss_mb": round(rss_mb, 3),
                                    "cpu_pct": round(cpu_pct, 3)})
                    peak_rss = max(peak_rss, rss_mb)
                    peak_cpu = max(peak_cpu, cpu_pct)
                    cpu_sum += cpu_pct
                    cpu_count += 1
            else:
                truncated = True
            deadline = t0 + min(elapsed + interval, timeout)
            while True:
                if proc.poll() is not None:
                    break
                remaining = deadline - time.monotonic()
                if remaining <= 0:
                    break
                time.sleep(min(remaining, interval))
        try:
            out, err = proc.communicate(timeout=30)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(pgid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError, OSError):
                pass
            out, err = proc.communicate()
            timed_out = True
    finally:
        if proc.poll() is None:
            try:
                os.killpg(pgid, signal.SIGKILL)
            except (ProcessLookupError, PermissionError, OSError):
                pass
            try:
                proc.wait(timeout=30)
            except (OSError, subprocess.TimeoutExpired):
                pass
        for stream in (proc.stdout, proc.stderr, proc.stdin):
            try:
                if stream is not None:
                    stream.close()
            except OSError:
                pass
    wall = time.monotonic() - t0
    return {
        "command": cmd,
        "exit_code": proc.returncode,
        "timed_out": timed_out,
        "wall_seconds": round(wall, 3),
        "peak_rss_mb": round(peak_rss, 3),
        "avg_cpu_pct": round(cpu_sum / cpu_count, 3) if cpu_count else 0.0,
        "peak_cpu_pct": round(peak_cpu, 3),
        "samples": samples,
        "truncated": truncated,
        "stdout": (out or b"").decode("utf-8", "replace"),
        "stderr": (err or b"").decode("utf-8", "replace"),
    }


def _is_finite_number(value: object, *, allow_none: bool = False) -> bool:
    if value is None:
        return allow_none
    return (isinstance(value, (int, float))
            and not isinstance(value, bool)
            and math.isfinite(float(value)))


def validate_telemetry(rec: object) -> list[str]:
    """Fail-closed validation of a telemetry record; [] means it holds.

    Rejects missing keys, non-finite or negative samples, negative peaks,
    and unsorted timestamps. Anything rejected must render as an
    explicitly failed/pending state, never as silently dropped data.
    """
    problems: list[str] = []
    if not isinstance(rec, dict):
        return ["telemetry record is not an object"]
    for key in ("wall_seconds", "peak_rss_mb", "avg_cpu_pct",
                "peak_cpu_pct", "samples"):
        if key not in rec:
            problems.append(f"telemetry: missing key {key}")
    if problems:
        return problems
    for key in ("wall_seconds", "peak_rss_mb", "avg_cpu_pct",
                "peak_cpu_pct"):
        value = rec.get(key)
        if value is None:
            problems.append(f"telemetry: {key} is None (not yet run?)")
        elif not _is_finite_number(value) or float(value) < 0:
            problems.append(f"telemetry: {key}={value!r} not finite/non-negative")
    samples = rec.get("samples")
    if not isinstance(samples, list):
        return problems + ["telemetry: samples is not a list"]
    last_t = -math.inf
    for idx, sample in enumerate(samples):
        if not isinstance(sample, dict):
            problems.append(f"telemetry: sample[{idx}] is not an object")
            continue
        for key in ("t", "rss_mb", "cpu_pct"):
            if key not in sample:
                problems.append(
                    f"telemetry: sample[{idx}] missing key {key}")
        t = sample.get("t")
        rss = sample.get("rss_mb")
        cpu = sample.get("cpu_pct")
        if not _is_finite_number(t) or float(t) < 0:  # type: ignore[arg-type]
            problems.append(
                f"telemetry: sample[{idx}].t={t!r} not finite/non-negative")
        elif float(t) < last_t:  # type: ignore[arg-type]
            problems.append(f"telemetry: sample[{idx}].t goes backwards")
        else:
            last_t = float(t)  # type: ignore[arg-type]
        for key, value in (("rss_mb", rss), ("cpu_pct", cpu)):
            if not _is_finite_number(value) or float(value) < 0:  # type: ignore[arg-type]
                problems.append(
                    f"telemetry: sample[{idx}].{key}={value!r} "
                    "not finite/non-negative")
    return problems


def stat_product(path: str, kind: str) -> dict:
    """Stat one build product; missing files stay missing (never stubbed)."""
    import hashlib
    from pathlib import Path
    target = Path(path)
    try:
        digest = hashlib.sha256()
        size = 0
        with open(target, "rb") as fh:
            for chunk in iter(lambda: fh.read(65536), b""):
                digest.update(chunk)
                size += len(chunk)
    except OSError:
        return {"path": path, "kind": kind, "present": False,
                "size_bytes": None, "sha_full": "",
                "verifier": "not built locally"}
    full = digest.hexdigest()
    return {"path": path, "kind": kind, "present": True,
            "size_bytes": size, "size_human": _human_size(size),
            "sha_prefix": full[:12], "sha_full": full,
            "verifier": "present on disk, SHA-256 pinned"}


def _human_size(n: int) -> str:
    size = float(n)
    for unit in ("B", "KiB", "MiB", "GiB"):
        if size < 1024 or unit == "GiB":
            return f"{size:.1f} {unit}" if unit != "B" else f"{n} B"
        size /= 1024.0
    return f"{n} B"


if __name__ == "__main__":
    raise SystemExit("import flagship_telemetry; no CLI (see sample_build)")
