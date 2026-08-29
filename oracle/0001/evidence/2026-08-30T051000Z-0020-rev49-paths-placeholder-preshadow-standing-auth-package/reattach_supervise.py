#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reattach supervision to an orphaned nix client after parent supervisor death."""
from __future__ import annotations

import os
import signal
import sys
import time
from pathlib import Path

EV = Path(__file__).resolve().parent
ROOT = EV.parents[4]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import terminate_process_group, wait_process_group_gone  # noqa: E402

WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
ERR = EV / "nix-build.stderr.log"
LOG = EV / "nix-build.log"
PID_FILE = EV / "supervise.pid"
OUT_LINK = ROOT / ".cache/native-ghc-standing-auth-rev49-paths-placeholder-preshadow"
WALL = 14400
NO_OUTPUT = 3600
CHILD = int(sys.argv[1]) if len(sys.argv) > 1 else 0


def _alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
        return True
    except OSError:
        return False


def _log_bytes() -> int:
    n = 0
    for p in (LOG, ERR):
        try:
            if p.is_file():
                n += p.stat().st_size
        except OSError:
            pass
    return n


def main() -> int:
    if CHILD <= 0 or not _alive(CHILD):
        print(f"reattach refused: child {CHILD}", file=sys.stderr)
        return 2
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    started = time.monotonic()
    last_bytes = _log_bytes()
    last_output = started
    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    line = (
        f"{ts} reattach_supervisor pid={os.getpid()} orphan_child={CHILD} "
        f"wall={WALL}s no_output={NO_OUTPUT}s\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(line)
        tf.write(line)

    stop_reason = None
    exit_code = None
    while _alive(CHILD):
        time.sleep(5)
        now = time.monotonic()
        nbytes = _log_bytes()
        if nbytes > last_bytes:
            last_bytes = nbytes
            last_output = now
        if now - started > WALL:
            stop_reason = "timeout"
            terminate_process_group(CHILD)
            wait_process_group_gone(CHILD)
            break
        if now - last_output > NO_OUTPUT:
            stop_reason = "no-output"
            terminate_process_group(CHILD)
            wait_process_group_gone(CHILD)
            break
        if int(now - started) % 60 < 5:
            beat = (
                f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} heartbeat "
                f"wall={int(now - started)}s log_bytes={nbytes} "
                f"supervisor_pid={os.getpid()} child_pid={CHILD} reattach=1\n"
            )
            with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
                wf.write(beat)
                tf.write(beat)

    if exit_code is None:
        # Best-effort: wait and read wait status if zombie reaped by us
        try:
            pid, status = os.waitpid(CHILD, os.WNOHANG)
            if pid == CHILD:
                exit_code = os.waitstatus_to_exitcode(status) if hasattr(os, "waitstatus_to_exitcode") else (status >> 8)
        except ChildProcessError:
            exit_code = None
        if exit_code is None and stop_reason is None:
            stop_reason = "child-exited"
            # Infer from nix out link / log
            if (OUT_LINK.exists() or OUT_LINK.is_symlink()) and "error:" not in ERR.read_text(encoding="utf-8", errors="replace")[-2000:]:
                exit_code = 0
            elif "error: Cannot build" in ERR.read_text(encoding="utf-8", errors="replace")[-4000:]:
                exit_code = 1
            else:
                exit_code = 1 if stop_reason else 0

    out_target = ""
    if OUT_LINK.exists() or OUT_LINK.is_symlink():
        try:
            out_target = str(OUT_LINK.resolve())
        except OSError:
            out_target = str(OUT_LINK)
    wall = time.monotonic() - started
    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    footer = (
        f"{ts} done exit={exit_code} stop={stop_reason} "
        f"wall={wall:.1f}s log_bytes={_log_bytes()} "
        f"child_pid={CHILD} supervisor_pid={os.getpid()} out={out_target} reattach=1\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(footer)
        tf.write(footer)
    return exit_code if isinstance(exit_code, int) else 1


if __name__ == "__main__":
    raise SystemExit(main())
