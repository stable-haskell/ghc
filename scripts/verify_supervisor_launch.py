#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Verify standing-auth supervisor parentage and heartbeat after launch."""
from __future__ import annotations

import argparse
import json
import subprocess
import sys
import time
from pathlib import Path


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


def main() -> int:
    parser = argparse.ArgumentParser()
    parser.add_argument("evidence_dir", type=Path)
    parser.add_argument("--min-wait", type=float, default=60.0)
    parser.add_argument("--output", type=Path, default=None)
    args = parser.parse_args()
    ev = args.evidence_dir.resolve()
    wrap = ev / "wrapper.log"
    stdout = ev / "supervise.stdout"
    pid_file = ev / "supervise.pid"
    if not pid_file.is_file():
        print("missing supervise.pid", file=sys.stderr)
        return 2
    sup_pid = int(pid_file.read_text(encoding="utf-8").strip())
    deadline = time.monotonic() + args.min_wait
    while time.monotonic() < deadline:
        time.sleep(5)
    sup_comm = _ps_field(sup_pid, "comm")
    if sup_comm is None:
        result = {"ok": False, "reason": "supervisor_not_alive", "supervisor_pid": sup_pid}
        _emit(result, args.output)
        return 1
    nix_lines = subprocess.check_output(
        ["pgrep", "-P", str(sup_pid), "-lf", "nix"],
        text=True,
        stderr=subprocess.DEVNULL,
    ).strip()
    nix_pid = None
    if nix_lines:
        nix_pid = int(nix_lines.splitlines()[0].split()[0])
    nix_ppid = int(_ps_field(nix_pid, "ppid") or "0") if nix_pid else None
    wrap_text = wrap.read_text(encoding="utf-8") if wrap.is_file() else ""
    stdout_text = stdout.read_text(encoding="utf-8") if stdout.is_file() else ""
    heartbeat = "heartbeat" in wrap_text or "heartbeat" in stdout_text
    wrap_bytes = wrap.stat().st_size if wrap.is_file() else 0
    err_bytes = (ev / "nix-build.stderr.log").stat().st_size if (ev / "nix-build.stderr.log").is_file() else 0
    ok = (
        sup_comm is not None
        and nix_pid is not None
        and nix_ppid == sup_pid
        and heartbeat
        and (wrap_bytes > 600 or err_bytes > 0)
    )
    result = {
        "ok": ok,
        "supervisor_pid": sup_pid,
        "supervisor_comm": sup_comm,
        "nix_child_pid": nix_pid,
        "nix_ppid": nix_ppid,
        "heartbeat_seen": heartbeat,
        "wrapper_bytes": wrap_bytes,
        "stderr_bytes": err_bytes,
        "min_wait_s": args.min_wait,
    }
    if not ok:
        if nix_ppid != sup_pid:
            result["reason"] = "nix_not_child_of_supervisor"
        elif not heartbeat:
            result["reason"] = "no_heartbeat"
        else:
            result["reason"] = "verification_failed"
    _emit(result, args.output)
    return 0 if ok else 1


def _emit(result: dict, output: Path | None) -> None:
    text = json.dumps(result, indent=2) + "\n"
    if output:
        output.write_text(text, encoding="utf-8")
    print(text, end="")


if __name__ == "__main__":
    raise SystemExit(main())
