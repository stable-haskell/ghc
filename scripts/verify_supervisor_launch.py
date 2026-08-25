#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Verify standing-auth supervisor parentage, heartbeat, and wire footers."""
from __future__ import annotations

import argparse
import json
import re
import subprocess
import sys
import time
from pathlib import Path

LAUNCH_VERIFICATION_KEYS = frozenset(
    {
        "ok",
        "supervisor_pid",
        "supervisor_comm",
        "nix_child_pid",
        "nix_ppid",
        "heartbeat_seen",
        "wrapper_bytes",
        "stderr_bytes",
        "min_wait_s",
        "reason",
        "mode",
    }
)

DONE_FOOTER_RE = re.compile(r"\bdone exit=")
HEARTBEAT_RE = re.compile(r"\bheartbeat ")
CHILD_STARTED_RE = re.compile(r"\bchild_started ")


def _ps_field(pid: int, field: str) -> str | None:
    try:
        out = subprocess.check_output(
            ["ps", "-p", str(pid), "-o", field + "="],
            stderr=subprocess.DEVNULL,
            text=True,
        ).strip()
    except subprocess.CalledProcessError:
        return None
    return out or None


def _read_text(path: Path) -> str:
    if not path.is_file():
        return ""
    return path.read_text(encoding="utf-8")


def _log_has_heartbeat(text: str) -> bool:
    return bool(HEARTBEAT_RE.search(text))


def _log_has_done_footer(text: str) -> bool:
    return bool(DONE_FOOTER_RE.search(text))


def _log_has_child_started(text: str) -> bool:
    return bool(CHILD_STARTED_RE.search(text))


def audit_launch_verification_record(
    record: dict,
    *,
    wrap_text: str,
    stdout_text: str,
    mode: str = "launch",
) -> tuple[bool, str | None]:
    """Fail closed on schema drift, hand-promotion, or log/record mismatch."""
    extra = set(record) - LAUNCH_VERIFICATION_KEYS
    if extra:
        return False, "forbidden_keys:" + ",".join(sorted(extra))
    if record.get("ok") is True:
        if "note" in record:
            return False, "hand_promoted_note"
        combined = wrap_text + "\n" + stdout_text
        if not _log_has_child_started(combined):
            return False, "missing_child_started"
        if not _log_has_heartbeat(combined):
            return False, "no_heartbeat_in_logs"
        if record.get("heartbeat_seen") is not True:
            return False, "heartbeat_seen_false_while_ok"
        wrap_bytes = len(wrap_text.encode("utf-8"))
        if wrap_bytes < 500 and not _log_has_heartbeat(wrap_text):
            return False, "wrapper_too_short_for_heartbeat"
        if mode == "complete" and not _log_has_done_footer(combined):
            return False, "missing_done_footer"
    if record.get("ok") is True and record.get("reason"):
        return False, "ok_true_with_reason"
    return True, None


def assess_launch_evidence(
    ev: Path,
    *,
    mode: str = "launch",
    min_wait_s: float = 60.0,
    supervisor_pid: int | None = None,
) -> dict:
    """Assess evidence dir for a valid supervised launch (live or post-mortem logs)."""
    wrap = ev / "wrapper.log"
    stdout = ev / "supervise.stdout"
    pid_file = ev / "supervise.pid"
    err_log = ev / "nix-build.stderr.log"
    wrap_text = _read_text(wrap)
    stdout_text = _read_text(stdout)
    combined = wrap_text + "\n" + stdout_text
    wrap_bytes = wrap.stat().st_size if wrap.is_file() else 0
    err_bytes = err_log.stat().st_size if err_log.is_file() else 0
    heartbeat = _log_has_heartbeat(combined)
    done_footer = _log_has_done_footer(combined)
    child_started = _log_has_child_started(combined)

    sup_pid = supervisor_pid
    if sup_pid is None and pid_file.is_file():
        try:
            sup_pid = int(pid_file.read_text(encoding="utf-8").strip())
        except ValueError:
            sup_pid = None

    sup_comm: str | None = None
    nix_pid: int | None = None
    nix_ppid: int | None = None
    if sup_pid is not None and min_wait_s > 0:
        deadline = time.monotonic() + min_wait_s
        while time.monotonic() < deadline:
            time.sleep(5)
    if sup_pid is not None:
        sup_comm = _ps_field(sup_pid, "comm")
        if sup_comm is not None:
            try:
                nix_lines = subprocess.check_output(
                    ["pgrep", "-P", str(sup_pid), "-lf", "nix"],
                    text=True,
                    stderr=subprocess.DEVNULL,
                ).strip()
            except subprocess.CalledProcessError:
                nix_lines = ""
            if nix_lines:
                nix_pid = int(nix_lines.splitlines()[0].split()[0])
                nix_ppid = int(_ps_field(nix_pid, "ppid") or "0") or None

    ok = (
        sup_pid is not None
        and sup_comm is not None
        and nix_pid is not None
        and nix_ppid == sup_pid
        and child_started
        and heartbeat
        and (wrap_bytes > 600 or err_bytes > 0)
    )
    if mode == "complete":
        ok = ok and done_footer

    result: dict = {
        "ok": ok,
        "supervisor_pid": sup_pid,
        "supervisor_comm": sup_comm,
        "nix_child_pid": nix_pid,
        "nix_ppid": nix_ppid,
        "heartbeat_seen": heartbeat,
        "wrapper_bytes": wrap_bytes,
        "stderr_bytes": err_bytes,
        "min_wait_s": min_wait_s,
        "mode": mode,
    }
    if not ok:
        if sup_comm is None:
            result["reason"] = "supervisor_not_alive"
        elif nix_ppid != sup_pid:
            result["reason"] = "nix_not_child_of_supervisor"
        elif not heartbeat:
            result["reason"] = "no_heartbeat"
        elif mode == "complete" and not done_footer:
            result["reason"] = "missing_done_footer"
        elif not child_started:
            result["reason"] = "missing_child_started"
        else:
            result["reason"] = "verification_failed"
    return result


def audit_launch_verification_file(ev: Path, *, mode: str = "launch") -> dict:
    """Audit committed launch-verification.json against on-disk evidence."""
    path = ev / "launch-verification.json"
    wrap_text = _read_text(ev / "wrapper.log")
    stdout_text = _read_text(ev / "supervise.stdout")
    if not path.is_file():
        return {"ok": False, "reason": "missing_launch_verification_json"}
    try:
        record = json.loads(path.read_text(encoding="utf-8"))
    except json.JSONDecodeError:
        return {"ok": False, "reason": "invalid_json"}
    if not isinstance(record, dict):
        return {"ok": False, "reason": "not_object"}
    audit_ok, audit_reason = audit_launch_verification_record(
        record,
        wrap_text=wrap_text,
        stdout_text=stdout_text,
        mode=mode,
    )
    if not audit_ok:
        return {"ok": False, "reason": audit_reason or "audit_failed"}
    if record.get("ok") is not True:
        return {"ok": False, "reason": record.get("reason", "record_ok_false")}
    return {"ok": True, "reason": None}


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("evidence_dir", type=Path, nargs="?", default=None)
    parser.add_argument("--min-wait", type=float, default=60.0)
    parser.add_argument("--output", type=Path, default=None)
    parser.add_argument(
        "--mode",
        choices=("launch", "complete"),
        default="launch",
        help="launch: supervisor+heartbeat; complete: also requires done footer",
    )
    parser.add_argument(
        "--audit-only",
        action="store_true",
        help="Audit existing launch-verification.json; do not live-check pids",
    )
    args = parser.parse_args()
    if args.evidence_dir is None:
        parser.error("evidence_dir required")
    ev = args.evidence_dir.resolve()

    if args.audit_only:
        result = audit_launch_verification_file(ev, mode=args.mode)
        _emit(result, args.output)
        return 0 if result.get("ok") else 1

    result = assess_launch_evidence(ev, mode=args.mode, min_wait_s=args.min_wait_s)
    _emit(result, args.output)
    return 0 if result.get("ok") else 1


def _emit(result: dict, output: Path | None) -> None:
    text = json.dumps(result, indent=2) + "\n"
    if output:
        output.write_text(text, encoding="utf-8")
    print(text, end="")


if __name__ == "__main__":
    raise SystemExit(main())
