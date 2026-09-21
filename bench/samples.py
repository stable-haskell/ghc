# SPDX-License-Identifier: Apache-2.0
"""Raw sample construction, schema path, and JSONL persistence."""
from __future__ import annotations

import json
import os
import platform
import subprocess
import uuid
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Mapping

BENCH_ROOT = Path(__file__).resolve().parent
SCHEMA_PATH = BENCH_ROOT / "schema" / "raw-sample.schema.json"
SCHEMA_VERSION = 1


def _java_bin(java_home: str | None = None) -> str:
    home = java_home if java_home is not None else os.environ.get("JAVA_HOME")
    if home:
        return str(Path(home) / "bin" / "java")
    return "java"


def java_version_line(java_home: str | None = None) -> str:
    """First line of ``java -version`` (which prints to stderr)."""
    proc = subprocess.run(
        [_java_bin(java_home), "-version"],
        capture_output=True,
        text=True,
        check=False,
    )
    text = (proc.stderr or proc.stdout or "").strip()
    return text.splitlines()[0] if text else ""


def host_info() -> dict[str, str]:
    return {
        "os_name": platform.system(),
        "os_release": platform.release(),
        "machine": platform.machine(),
    }


def jvm_info(java_home: str | None = None) -> dict[str, str]:
    home = java_home if java_home is not None else os.environ.get("JAVA_HOME", "")
    return {
        "java_home": home,
        "java_version_line": java_version_line(java_home),
    }


def new_sample(
    *,
    kind: str,
    phases_enabled: bool,
    argv: list[str],
    raw: Mapping[str, Any],
    notes: str | None = None,
    java_home: str | None = None,
) -> dict[str, Any]:
    sample: dict[str, Any] = {
        "schema_version": SCHEMA_VERSION,
        "sample_id": str(uuid.uuid4()),
        "kind": kind,
        "recorded_at_utc": datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "phases_enabled": phases_enabled,
        "host": host_info(),
        "jvm": jvm_info(java_home),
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
    host = sample.get("host")
    if not isinstance(host, dict) or any(
        k not in host for k in ("os_name", "os_release", "machine")
    ):
        errors.append("host missing os_name/os_release/machine")
    jvm = sample.get("jvm")
    if not isinstance(jvm, dict) or any(
        k not in jvm for k in ("java_home", "java_version_line")
    ):
        errors.append("jvm missing java_home/java_version_line")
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
