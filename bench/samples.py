# SPDX-License-Identifier: Apache-2.0
"""Raw sample construction, schema path, and JSONL persistence."""
from __future__ import annotations

import hashlib
import json
import os
import platform
import re
import subprocess
import uuid
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Mapping

BENCH_ROOT = Path(__file__).resolve().parent
REPO_ROOT = BENCH_ROOT.parent
SCHEMA_PATH = BENCH_ROOT / "schema" / "raw-sample.schema.json"
PROBE_SRC = BENCH_ROOT / "probe" / "BenchProbe.java"
SCHEMA_VERSION = 2

# Default measurement envelope (matches spikes/storage host-config spirit).
DEFAULT_JVM_FLAGS: tuple[str, ...] = ("-Xms1g", "-Xmx1g")
DEFAULT_WARMUP_POLICY = "none-measurement-only"
DEFAULT_GC_NAME = "ergonomic"


def _java_bin(java_home: str | None = None) -> str:
    home = java_home if java_home is not None else os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / "java")
    return "java"


def java_version_lines(java_home: str | None = None) -> list[str]:
    """All non-empty lines of ``java -version`` (stderr)."""
    proc = subprocess.run(
        [_java_bin(java_home), "-version"],
        capture_output=True,
        text=True,
        check=False,
    )
    text = (proc.stderr or proc.stdout or "").strip()
    return [ln for ln in text.splitlines() if ln.strip()]


def java_version_line(java_home: str | None = None) -> str:
    """First line of ``java -version`` (which prints to stderr)."""
    lines = java_version_lines(java_home)
    return lines[0] if lines else ""


def _sysctl_str(name: str) -> str:
    try:
        proc = subprocess.run(
            ["sysctl", "-n", name],
            capture_output=True,
            text=True,
            check=False,
        )
    except OSError:
        return ""
    if proc.returncode != 0:
        return ""
    return (proc.stdout or "").strip()


def _sysctl_int(name: str) -> int:
    raw = _sysctl_str(name)
    try:
        return int(raw)
    except ValueError:
        return 0


def host_info() -> dict[str, Any]:
    """Host block at least as informative as spikes/storage/results/host-config.txt."""
    os_build = _sysctl_str("kern.osversion") or platform.version()
    return {
        "os_name": platform.system(),
        "os_release": platform.release(),
        "os_build": os_build,
        "machine": platform.machine(),
        "cpu_brand": _sysctl_str("machdep.cpu.brand_string") or platform.processor() or "",
        "hw_ncpu": _sysctl_int("hw.ncpu") or (os.cpu_count() or 0),
        "hw_physicalcpu": _sysctl_int("hw.physicalcpu") or (os.cpu_count() or 0),
        "hw_memsize_bytes": _sysctl_int("hw.memsize"),
        "cpu_clock_hz": _sysctl_int("hw.cpufrequency") or _sysctl_int("hw.tbfrequency"),
    }


def _parse_heap_bytes(flags: list[str], which: str) -> int:
    """Parse -Xms/-Xmx like 1g / 512m / 1024k / bare bytes."""
    prefix = "-Xms" if which == "initial" else "-Xmx"
    for flag in flags:
        if not flag.startswith(prefix):
            continue
        body = flag[len(prefix) :].strip().lower()
        m = re.fullmatch(r"(\d+)([kmgt]?)", body)
        if not m:
            continue
        n = int(m.group(1))
        unit = m.group(2)
        mul = {"": 1, "k": 1024, "m": 1024**2, "g": 1024**3, "t": 1024**4}[unit]
        return n * mul
    return 0


def jvm_info(
    java_home: str | None = None,
    *,
    jvm_flags: list[str] | None = None,
    gc_name: str | None = None,
    warmup_policy: str | None = None,
) -> dict[str, Any]:
    home = java_home if java_home is not None else os.environ.get("JAVA_HOME", "")
    flags = list(jvm_flags) if jvm_flags is not None else list(DEFAULT_JVM_FLAGS)
    lines = java_version_lines(java_home)
    vm_line = ""
    for ln in lines:
        if "Server VM" in ln or "Client VM" in ln or "OpenJDK 64-Bit" in ln:
            vm_line = ln
            break
    if not vm_line and len(lines) >= 3:
        vm_line = lines[2]
    elif not vm_line and lines:
        vm_line = lines[-1]
    return {
        "java_home": home,
        "java_version_lines": lines or [""],
        "java_vm_line": vm_line,
        "jvm_flags": flags,
        "gc_name": gc_name if gc_name is not None else DEFAULT_GC_NAME,
        "heap_initial_bytes": _parse_heap_bytes(flags, "initial"),
        "heap_max_bytes": _parse_heap_bytes(flags, "max"),
        "warmup_policy": warmup_policy
        if warmup_policy is not None
        else DEFAULT_WARMUP_POLICY,
    }


def git_tip(*, repo_root: Path | None = None) -> str:
    root = repo_root if repo_root is not None else REPO_ROOT
    proc = subprocess.run(
        ["git", "-C", str(root), "rev-parse", "HEAD"],
        capture_output=True,
        text=True,
        check=False,
    )
    tip = (proc.stdout or "").strip()
    return tip if proc.returncode == 0 and tip else "UNKNOWN"


def program_hash(*, probe_src: Path | None = None) -> str:
    path = probe_src if probe_src is not None else PROBE_SRC
    return hashlib.sha256(path.read_bytes()).hexdigest()


def provenance_info(*, repo_root: Path | None = None) -> dict[str, str]:
    return {
        "git_tip": git_tip(repo_root=repo_root),
        "program_hash": program_hash(),
    }


def new_sample(
    *,
    kind: str,
    phases_enabled: bool,
    argv: list[str],
    raw: Mapping[str, Any],
    notes: str | None = None,
    java_home: str | None = None,
    jvm_flags: list[str] | None = None,
) -> dict[str, Any]:
    sample: dict[str, Any] = {
        "schema_version": SCHEMA_VERSION,
        "sample_id": str(uuid.uuid4()),
        "kind": kind,
        "recorded_at_utc": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "phases_enabled": phases_enabled,
        "host": host_info(),
        "jvm": jvm_info(java_home, jvm_flags=jvm_flags),
        "provenance": provenance_info(),
        "argv": list(argv),
        "raw": dict(raw),
    }
    if notes is not None:
        sample["notes"] = notes
    return sample


def load_schema() -> dict[str, Any]:
    return json.loads(SCHEMA_PATH.read_text(encoding="utf-8"))


def validate_sample(sample: Mapping[str, Any]) -> list[str]:
    """Lightweight structural check matching the committed schema required keys.

    Avoids a jsonschema dependency; the gate and harness share this checker.
    """
    errors: list[str] = []
    schema = load_schema()
    required = schema.get("required", [])
    for key in required:
        if key not in sample:
            errors.append(f"missing required field: {key}")
    if sample.get("schema_version") != SCHEMA_VERSION:
        errors.append(
            f"schema_version want {SCHEMA_VERSION} got {sample.get('schema_version')!r}"
        )
    kind = sample.get("kind")
    allowed = schema.get("properties", {}).get("kind", {}).get("enum", [])
    if kind not in allowed:
        errors.append(f"kind {kind!r} not in {allowed}")
    if not isinstance(sample.get("phases_enabled"), bool):
        errors.append("phases_enabled must be a boolean")
    if not isinstance(sample.get("argv"), list):
        errors.append("argv must be a list")
    if not isinstance(sample.get("raw"), dict):
        errors.append("raw must be an object")

    host_req = schema["properties"]["host"]["required"]
    host = sample.get("host")
    if not isinstance(host, dict):
        errors.append("host must be an object")
    else:
        for k in host_req:
            if k not in host:
                errors.append(f"host missing {k}")

    jvm_req = schema["properties"]["jvm"]["required"]
    jvm = sample.get("jvm")
    if not isinstance(jvm, dict):
        errors.append("jvm must be an object")
    else:
        for k in jvm_req:
            if k not in jvm:
                errors.append(f"jvm missing {k}")
        lines = jvm.get("java_version_lines")
        if not isinstance(lines, list) or not lines:
            errors.append("jvm.java_version_lines must be a non-empty list")

    prov = sample.get("provenance")
    if not isinstance(prov, dict):
        errors.append("provenance must be an object")
    else:
        if not prov.get("git_tip"):
            errors.append("provenance missing git_tip")
        ph = prov.get("program_hash")
        if not isinstance(ph, str) or len(ph) != 64:
            errors.append("provenance.program_hash must be 64 hex chars")
    return errors


def write_sample(path: Path, sample: Mapping[str, Any]) -> None:
    """Append one JSON object as a JSONL line. Parent dirs must already exist."""
    errors = validate_sample(sample)
    if errors:
        raise ValueError("invalid sample: " + "; ".join(errors))
    with path.open("a", encoding="utf-8") as fh:
        fh.write(json.dumps(sample, sort_keys=True) + "\n")


def require_out_dir(path: Path, *, repo_root: Path) -> Path:
    """Refuse writing samples inside the git worktree.

    TMPDIR / an explicit --out outside the tree keeps raw samples out of the
    repository index by construction.
    """
    out = path.resolve()
    root = repo_root.resolve()
    try:
        out.relative_to(root)
    except ValueError:
        out.mkdir(parents=True, exist_ok=True)
        return out
    raise ValueError(
        f"refusing sample output under the worktree ({out}); "
        "pass --out to a directory outside the repository (e.g. $TMPDIR)"
    )
