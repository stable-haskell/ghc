#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Closed-loop job root-cause analysis (Lane 85).

Stdlib-only RCA for builder jobs (``remote_queue`` + ``buildqueue``).
The key insight is false-green detection: a job can exit ``rc=0`` while
its log contains masked failure signatures (e.g. a benchmark harness
that swallows per-check failures with ``|| echo FAIL_OR_MISSING``).
:func:`analyze_log_text` scans the log for those signatures even when
``rc == 0`` and reports ``masked_failure=True`` with severity ``warn``.

Results are persisted as JSON under::

    /tmp/jvm-ghc-events/builders/rca/<job_id>.json

(atomic writes, strictly validated ``job_id``) and served live by
``cockpit_server.queue_log_response`` under the ``"rca"`` key.
"""

from __future__ import annotations

import json
import os
import re
import tempfile
from pathlib import Path

RCA_DIR_ENV = "JVM_GHC_BUILDER_RCA_DIR"
DEFAULT_RCA_DIR = "/tmp/jvm-ghc-events/builders/rca"
# Canonical storage dir (overridable per call via ``rca_dir=...``).
RCA_DIR = DEFAULT_RCA_DIR

_JOB_ID_RE = re.compile(r"^[A-Za-z0-9._-]{1,80}$")

# Note [False-green masked-failure signatures]: these substrings prove a
# real failure happened even when the process exit code is 0 (the harness
# swallowed it, e.g. ``... || echo FAIL_OR_MISSING``). Keep the list
# narrow: every entry must be near-unambiguous evidence of failure, never
# of success.
MASKED_SIGNATURES = (
    "FAIL_OR_MISSING",
    "ClassNotFoundException",
    "NoClassDefFoundError",
    "BUILD FAILED",
    "FAILED (failures=",
    "FAILED (errors=",
    "Exception in thread",
)

_OOM_RE = re.compile(r"OutOfMemoryError|heap exhausted|out of memory",
                     re.IGNORECASE)
_CLI_RE = re.compile(r"unrecognized arguments|required:|usage:", re.IGNORECASE)
_BUILD_RE = re.compile(
    r"javac|ghc.*error|ClassNotFoundException|error: cannot find symbol",
    re.IGNORECASE)
_INFRA_RE = re.compile(
    r"Permission denied|No such file|Connection refused|ssh:|nix:",
    re.IGNORECASE)
_TEST_RE = re.compile(r"\bFAIL\b|AssertionError|FAILED", re.IGNORECASE)
_CHECK_NAME_RE = re.compile(r"[A-Za-z0-9_]+(?:Check|Test)\b")

# Category -> actionable prevention hint shown in the cockpit banner.
PREVENTION = {
    "masked-test-failure":
        "Use set -o pipefail / accumulate exit codes instead of "
        "swallowing failures with || echo FAIL_OR_MISSING",
    "timeout":
        "Raise --timeout-s or shard the job; check for hangs/deadlocks",
    "oom-resource":
        "Raise the memory limit or shard the workload; check for leaks",
    "cli-contract":
        "Fix the CLI invocation (flags changed or required args missing)",
    "build-compile":
        "Fix the compile error; verify classpath/dependencies first",
    "infra-env":
        "Fix the environment (paths, permissions, nix/host provisioning)",
    "test-failure":
        "Triage the failing test, then re-run the exact seed/flags",
    "unknown":
        "Inspect the full log tail for the first erroring command",
    "clean":
        "No action needed",
}


def rca_dir(rca_dir: str | Path | None = None) -> str:
    """RCA storage dir (explicit > env > default)."""
    if rca_dir is not None:
        return str(rca_dir)
    return os.environ.get(RCA_DIR_ENV, DEFAULT_RCA_DIR)


def valid_job_id(job_id: str) -> bool:
    """Strict job-id validation (fail closed on traversal/empties)."""
    return bool(job_id) and bool(_JOB_ID_RE.match(str(job_id)))


# Note [B3 single-pass signature/head scan]: ``analyze_log_text`` used to
# split the log twice -- once in ``_signature_lines`` for masked-failure
# hits and once more for the ``head`` fallback summary line. The scan below
# records both in one pass (the head is the first stripped non-empty line,
# truncated exactly as before). ``_example_checks`` keeps its ordered,
# duplicate-free output but tests membership against a ``seen`` set
# instead of scanning the (limit-capped) ``names`` list per candidate.
def _signature_lines(log_text: str) -> tuple[list[str], str]:
    """Signature hits (order kept) plus the first non-empty line (head)."""
    hits: list[str] = []
    head = ""
    for line in str(log_text or "").splitlines():
        stripped = line.strip()
        if not stripped:
            continue
        if head == "":
            head = stripped[:200]
        if any(sig in line for sig in MASKED_SIGNATURES):
            hits.append(stripped[:500])
    return hits, head


def _example_checks(signatures: list[str], limit: int = 3) -> list[str]:
    """Pluck ``*Check``/``*Test`` names out of signature lines."""
    names: list[str] = []
    seen: set[str] = set()
    for line in signatures:
        for name in _CHECK_NAME_RE.findall(line):
            if name not in seen:
                seen.add(name)
                names.append(name)
            if len(names) >= limit:
                return names
    return names


def analyze_log_text(job_id: str, rc: int | None, log_text: str,
                     cmd: str = "") -> dict:
    """Classify one finished job log (never raises).

    False-green detection: when ``rc == 0`` but the log carries masked
    failure signatures, the result is ``severity="warn"`` with
    ``masked_failure=True``. A clean ``rc == 0`` log returns
    ``severity="ok"`` / ``category="clean"``. Non-zero ``rc`` values
    classify into ``timeout`` / ``oom-resource`` / ``cli-contract`` /
    ``build-compile`` / ``infra-env`` / ``test-failure`` / ``unknown``.
    """
    text = str(log_text or "")
    sigs, head = _signature_lines(text)
    fail_count = len(sigs)
    try:
        rc_val: int | None = None if rc is None else int(rc)
    except (TypeError, ValueError):
        rc_val = None
    base: dict = {
        "ok": True,
        "id": str(job_id),
        "rc": rc_val,
        "cmd": str(cmd or ""),
    }
    if (rc_val is None or rc_val == 0) and fail_count > 0:
        examples = _example_checks(sigs)
        eg = (", " + ", ".join(examples)) if examples else ""
        return {
            **base,
            "severity": "warn",
            "masked_failure": True,
            "category": "masked-test-failure",
            "fail_count": fail_count,
            "summary": (
                f"{fail_count} masked failures found in log despite "
                f"rc=0 (e.g., {', '.join(examples)})" if examples
                else f"{fail_count} masked failures found in log "
                     "despite rc=0" + eg),
            "prevention": PREVENTION["masked-test-failure"],
            "signatures": sigs[:5],
        }
    if rc_val == 0 or rc_val is None:
        # Masked-failure case already returned above, so no signatures here.
        return {
            **base,
            "severity": "ok",
            "masked_failure": False,
            "category": "clean",
            "fail_count": 0,
            "summary": "clean run: rc=0 with no failure signatures",
            "prevention": PREVENTION["clean"],
            "signatures": [],
        }
    if rc_val == 124:
        category = "timeout"
    elif rc_val == 137 or _OOM_RE.search(text):
        category = "oom-resource"
    elif _CLI_RE.search(text):
        category = "cli-contract"
    elif _BUILD_RE.search(text):
        category = "build-compile"
    elif _INFRA_RE.search(text):
        category = "infra-env"
    elif _TEST_RE.search(text) or fail_count > 0:
        category = "test-failure"
    else:
        category = "unknown"
    first = (sigs[0] if sigs else "")
    summary_sig = first or head or f"rc={rc_val}"
    return {
        **base,
        "severity": "error" if category != "unknown" else "fail",
        "masked_failure": False,
        "category": category,
        "fail_count": fail_count,
        "summary": f"{category}: rc={rc_val} :: {summary_sig}"[:500],
        "prevention": PREVENTION[category],
        "signatures": sigs[:5] if sigs else ([head] if head else []),
    }


_default_rca_dir = rca_dir


def save_rca(job_id: str, rca: dict,
             rca_dir: str | Path | None = None) -> Path | None:
    """Atomically persist an RCA dict (never raises; None on refusal)."""
    jid = str(job_id or "")
    if not valid_job_id(jid) or not isinstance(rca, dict):
        return None
    try:
        ddir = (Path(rca_dir) if rca_dir is not None
                else Path(_default_rca_dir()))
        ddir.mkdir(parents=True, exist_ok=True)
        dest = ddir / f"{jid}.json"
        blob = json.dumps(rca, indent=2, sort_keys=True) + "\n"
        fd, tmp = tempfile.mkstemp(dir=str(ddir), prefix=".rca-",
                                   suffix=".tmp")
        try:
            with os.fdopen(fd, "w", encoding="utf-8") as fh:
                fh.write(blob)
            os.replace(tmp, dest)
        except BaseException:
            try:
                os.unlink(tmp)
            except OSError:
                pass
            raise
        return dest
    except (OSError, ValueError, TypeError):
        return None


def load_rca(job_id: str,
             rca_dir: str | Path | None = None) -> dict | None:
    """Load a saved RCA dict (None when missing/invalid; never raises)."""
    jid = str(job_id or "")
    if not valid_job_id(jid):
        return None
    if rca_dir is None:
        base = Path(_default_rca_dir())
    else:
        base = Path(rca_dir)
    try:
        raw = (base / f"{jid}.json").read_text(encoding="utf-8")
        data = json.loads(raw)
    except (OSError, ValueError):
        return None
    return data if isinstance(data, dict) else None
