#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Path lease bookkeeping. Overlapping active write leases fail closed."""
from __future__ import annotations

import json
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

try:
    import fcntl
except ImportError:  # pragma: no cover
    fcntl = None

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


def _locked_read_write(path: Path, mutator):
    path.parent.mkdir(parents=True, exist_ok=True)
    if not path.is_file():
        path.write_text(json.dumps({"schema_version": 1, "leases": []}) + "\n", encoding="utf-8")
    with path.open("r+", encoding="utf-8") as handle:
        if fcntl is not None:
            fcntl.flock(handle.fileno(), fcntl.LOCK_EX)
        data = json.loads(handle.read() or '{"schema_version":1,"leases":[]}')
        if data.get("schema_version") != 1 or "leases" not in data:
            raise ValueError("invalid leases document")
        result = mutator(data)
        handle.seek(0)
        handle.truncate()
        handle.write(json.dumps(data, indent=2) + "\n")
        handle.flush()
        return result


def load_leases(path: Path | None = None) -> dict[str, Any]:
    path = path or leases_path()
    data = json.loads(path.read_text(encoding="utf-8"))
    if data.get("schema_version") != 1 or "leases" not in data:
        raise ValueError("invalid leases document")
    return data


def save_leases(data: dict[str, Any], path: Path | None = None) -> None:
    path = path or leases_path()
    path.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")


def _strip_rel_prefix(p: str) -> str:
    """Strip a leading "./" or "/" PREFIX, not a character set.

    2026-09-06 periodic review. This was `p.lstrip("./")`, and lstrip takes a
    SET of characters: ".gitignore" became "gitignore" and "/etc/passwd" became
    "etc/passwd". The corruption is already committed in state/leases.json,
    lease 0001-spikes-in-root-gate, which records "gitignore/".

    The first repair of this did not apply -- it targeted `p.lstrip("./")`
    while both call sites read `.replace("\\", "/").lstrip("./")` -- and the
    commit claimed the fix regardless. Found by grepping for the CLASS, which
    also turned up the second site.
    """
    while p.startswith("./"):
        p = p[2:]
    return p.lstrip("/")


def normalize_path(p: str) -> str:
    p = _strip_rel_prefix(p.replace("\\", "/"))
    if p in ("", ".", "/"):
        raise ValueError(f"lease path too broad: {p!r}")
    return p.rstrip("/") + "/"


def paths_overlap(a: str, b: str) -> bool:
    na, nb = normalize_path(a), normalize_path(b)
    return na.startswith(nb) or nb.startswith(na)


def allow_sets_overlap(left: list[str], right: list[str]) -> bool:
    """True when any normalized allow-path overlaps.

    Each side is normalized once (instead of once per pair), exact matches
    resolve through a set, and prefix checks run over deduplicated sorted
    lists with deterministic order. Pure boolean result, unchanged.
    """
    left_n = [normalize_path(p) for p in left]
    right_n = [normalize_path(p) for p in right]
    right_set = set(right_n)
    for a in left_n:
        if a in right_set:
            return True
    for a in sorted(set(left_n)):
        for b in sorted(set(right_n)):
            if a == b:
                continue
            if a.startswith(b) or b.startswith(a):
                return True
    return False


def path_in_prefixes(rel: str, prefixes: list[str]) -> bool:
    rel_n = _strip_rel_prefix(rel.replace("\\", "/"))
    # Both arms of a trailing-slash branch used to assign the same value here.
    # Harmless, but it is the "value compared to itself" shape, sitting in the
    # function that decides what a delegated agent may write.
    check = rel_n
    for raw in prefixes:
        prefix = normalize_path(raw)
        if check == prefix.rstrip("/") or (check + "/").startswith(prefix) or check.startswith(prefix):
            return True
    return False


class LeaseError(RuntimeError):
    pass


def _per_goal_protected() -> tuple[str, ...]:
    """Evidence and freeze surfaces for EVERY goal, derived not listed.

    2026-09-06 periodic review H3. review-696 added the Goal 0002 surfaces by
    hand with the rationale that a freeze "exists precisely so implementation
    results cannot be tuned to satisfy them, which only holds if the
    implementer cannot edit them". Goal 0003 then created the identical
    surfaces and nobody added them, so a delegated agent on the ACTIVE goal
    could write the freeze that sets its own bar and its own review evidence.
    The fix for a class is not a third hand-written pair.
    """
    import json
    state = Path(__file__).resolve().parents[1] / "state" / "goal-state.json"
    try:
        ids = [g["id"] for g in json.loads(
            state.read_text(encoding="utf-8"))["goals"]]
    except (OSError, ValueError, KeyError, TypeError) as exc:
        # FAIL-CLOSED: unreadable state must not silently drop protection.
        raise LeaseError(
            f"cannot derive protected surfaces from {state}: {exc}") from exc
    out: list[str] = []
    for gid in ids:
        out.append(f"oracle/{gid}/evidence/")
        out.append(f"docs/testing/GOAL-{gid}-FREEZE.md")
    return tuple(out)


PROTECTED_PREFIXES = (
    "goals/",
    "docs/adr/",
    # AC10 round 14, HIGH 2. docs/policy/JSTG-VERSION-POLICY.md opens
    # "Normative for Goal 0003", is this goal's compatibility-policy
    # deliverable, and is what AC8 is measured against -- and a delegated
    # agent could be leased write access to it. docs/spec/ and docs/adr/
    # were protected; the third normative directory was not.
    "docs/policy/",
    # AC10 round 15, MEDIUM. docs/architecture/ holds the interface maps
    # a goal's agents read before touching code -- GOAL-0004-INTERFACE-MAP
    # told them where wall time goes and was wrong for four commits. It
    # was in neither the frozen set nor here.
    "docs/architecture/",
    "oracle/expected/",
    "oracle/protected/",
    "oracle/0001/contract.json",
    "oracle/0001/src/",
    "oracle/0001/evidence/",
    "docs/testing/GOAL-0001-FALSIFICATION-MATRIX.md",
    "docs/testing/GOAL-0001-EXPERIMENT-CONTRACT.md",
    # 2026-09-05 review-696 finding 12. goals/0002-...:48-50 declares the Goal
    # 0002 oracle surface protected, but nothing enforced it: a leased agent
    # could still write the frozen corpus or the freeze itself. The freeze and
    # the corpus manifest exist precisely so implementation results cannot be
    # tuned to satisfy them, which only holds if the implementer cannot edit
    # them.
    "oracle/0002/corpus/",
    # W1.1 DO-NOT-INTEGRATE H1-12 / Goal 0023 INV-TEST-001. The wait/wake
    # reference model is the oracle every Goal 0023 slice is judged by; a
    # W1.2..W1.8 lease must not be able to rewrite it. Digest guard:
    # tests/foundation/test_wait_wake_model_protected.py.
    "oracle/0010/model/",
    # AC10 round 16, M1. The observed dumps (both dump phases) are fixtures
    # two normative documents call read-only. A lease prefix is not a
    # content gate — tests/foundation/test_corpus_observed_frozen.py is —
    # but a delegate must still not be granted write access to them.
    "patches/ghc/corpus/",
    "state/goal-state.json",
    "sources/manifest.json",
    "profiles/initial-profile.json",
    "artifacts/native-ghc/",
    "AGENTS.md",
    # The normative spec a validator is measured against is governor-owned.
    "docs/spec/",
    # SPEC-GEN D12 (SG4-2). The Spec baseline inventory is the D1 freeze
    # surface: a family WP must not be grantable write access to it, or the
    # guard in tests/primops/test_spec_baseline_guard.py is advisory only.
    # Its hash is pinned in the freeze test, re-pinned only at review tags.
    "primops/baseline/",
) + _per_goal_protected()


# Note [Single-pass lease admission]: protected prefixes are normalized once
# at import, so per-allow-path admission does one normalization plus set /
# prefix probes instead of re-normalizing every protected prefix per pair.
_NORMALIZED_PROTECTED: tuple[str, ...] = tuple(
    normalize_path(p) for p in PROTECTED_PREFIXES
)
_NORMALIZED_PROTECTED_SET = frozenset(_NORMALIZED_PROTECTED)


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
    allow_n = [normalize_path(p) for p in allow_paths]
    # See Note [Single-pass lease admission]: normalize each candidate once
    # and probe the pre-normalized protected set; messages and check order
    # (protected first, then per-prefix overlap in declaration order) match.
    for raw, norm in zip(allow_paths, allow_n):
        if norm in _NORMALIZED_PROTECTED_SET or any(
            norm.startswith(p) or p.startswith(norm)
            for p in _NORMALIZED_PROTECTED
        ):
            if path_in_prefixes(raw, list(PROTECTED_PREFIXES)):
                raise LeaseError(f"allow path {raw!r} is protected")
        for prot, prot_n in zip(PROTECTED_PREFIXES, _NORMALIZED_PROTECTED):
            if norm.startswith(prot_n) or prot_n.startswith(norm):
                raise LeaseError(f"allow path {raw!r} overlaps protected {prot!r}")
    deny_n = [normalize_path(p) for p in deny_paths] + list(_NORMALIZED_PROTECTED)
    rec = {
        "run_id": run_id,
        "goal_id": goal_id,
        "branch": branch,
        "worktree": worktree,
        "allow_paths": allow_n,
        "deny_paths": deny_n,
        "started_at": now_iso(),
        "expires_at": expires_at,
        "status": "active",
    }

    def mutator(data: dict[str, Any]) -> dict[str, Any]:
        now = now_iso()
        for lease in data["leases"]:
            if lease.get("status") == "active" and lease.get("expires_at") and lease["expires_at"] < now:
                lease["status"] = "expired"
        for lease in data["leases"]:
            if lease.get("status") != "active":
                continue
            if allow_sets_overlap(allow_n, lease.get("allow_paths", [])):
                raise LeaseError(
                    f"overlapping active lease {lease.get('run_id')} vs {run_id}"
                )
        data["leases"].append(rec)
        return rec

    return _locked_read_write(path, mutator)


def release(run_id: str, status: str, path: Path | None = None) -> None:
    path = path or leases_path()
    if status not in ("completed", "rejected", "expired"):
        raise ValueError(status)

    def mutator(data: dict[str, Any]) -> None:
        found = False
        for lease in data["leases"]:
            if lease.get("run_id") == run_id and lease.get("status") == "active":
                lease["status"] = status
                found = True
        if not found:
            raise LeaseError(f"no active lease {run_id}")

    _locked_read_write(path, mutator)
