#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Path lease bookkeeping. Overlapping active write leases fail closed."""
from __future__ import annotations

import json
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

ROOT = Path(__file__).resolve().parents[1]


def leases_path() -> Path:
    import os

    override = os.environ.get("GHC_JVM_LEASES")
    if override:
        return Path(override)
    return ROOT / "state/leases.json"


LEASES_PATH = leases_path()


def now_iso() -> str:
    return datetime.now(timezone.utc).replace(microsecond=0).isoformat()


def load_leases(path: Path | None = None) -> dict[str, Any]:
    path = path or leases_path()
    data = json.loads(path.read_text(encoding="utf-8"))
    if data.get("schema_version") != 1 or "leases" not in data:
        raise ValueError("invalid leases document")
    return data


def save_leases(data: dict[str, Any], path: Path | None = None) -> None:
    path = path or leases_path()
    path.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")


def normalize_path(p: str) -> str:
    p = p.replace("\\", "/").lstrip("./")
    if p in ("", ".", "/"):
        raise ValueError(f"lease path too broad: {p!r}")
    return p.rstrip("/") + "/"


def paths_overlap(a: str, b: str) -> bool:
    na, nb = normalize_path(a), normalize_path(b)
    return na.startswith(nb) or nb.startswith(na)


def allow_sets_overlap(left: list[str], right: list[str]) -> bool:
    for a in left:
        for b in right:
            if paths_overlap(a, b):
                return True
    return False


def path_in_prefixes(rel: str, prefixes: list[str]) -> bool:
    rel_n = rel.replace("\\", "/").lstrip("./")
    if rel_n.endswith("/"):
        check = rel_n
    else:
        check = rel_n
    for raw in prefixes:
        prefix = normalize_path(raw)
        if check == prefix.rstrip("/") or (check + "/").startswith(prefix) or check.startswith(prefix):
            return True
    return False


class LeaseError(RuntimeError):
    pass


def acquire(
    run_id: str,
    goal_id: str,
    branch: str,
    worktree: str,
    allow_paths: list[str],
    deny_paths: list[str],
    expires_at: str,
    path: Path | None = None,
) -> dict[str, Any]:
    path = path or leases_path()
    data = load_leases(path)
    allow_n = [normalize_path(p) for p in allow_paths]
    for lease in data["leases"]:
        if lease.get("status") != "active":
            continue
        if allow_sets_overlap(allow_n, lease.get("allow_paths", [])):
            raise LeaseError(
                f"overlapping active lease {lease.get('run_id')} vs {run_id}"
            )
    rec = {
        "run_id": run_id,
        "goal_id": goal_id,
        "branch": branch,
        "worktree": worktree,
        "allow_paths": allow_n,
        "deny_paths": [normalize_path(p) for p in deny_paths],
        "started_at": now_iso(),
        "expires_at": expires_at,
        "status": "active",
    }
    data["leases"].append(rec)
    save_leases(data, path)
    return rec


def release(run_id: str, status: str, path: Path | None = None) -> None:
    path = path or leases_path()
    if status not in ("completed", "rejected", "expired"):
        raise ValueError(status)
    data = load_leases(path)
    found = False
    for lease in data["leases"]:
        if lease.get("run_id") == run_id and lease.get("status") == "active":
            lease["status"] = status
            found = True
    if not found:
        raise LeaseError(f"no active lease {run_id}")
    save_leases(data, path)
