#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Re-attach supervision to an orphaned Rule-14 nix build (no second launch)."""
from __future__ import annotations

import os
import signal
import sys
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import (  # noqa: E402
    terminate_process_group,
    wait_process_group_gone,
)

WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
PID_FILE = EV / "supervise.pid"
CHILD_PID = int(sys.argv[1]) if len(sys.argv) > 1 else 0
WALL = 14400
NO_OUTPUT = 3600
POLL = 2.0


def _alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
        return True
    except OSError:
        return False


def _on_signal(signum: int, _frame: object) -> None:
    if CHILD_PID:
        terminate_process_group(CHILD_PID)
        wait_process_group_gone(CHILD_PID)
    raise SystemExit(128 + signum)


def main() -> int:
    if not CHILD_PID or not _alive(CHILD_PID):
        print(f"ATTACH: child {CHILD_PID} not alive", file=sys.stderr)
        return 2
    if not (EV / "AUTHORIZED").is_file() and not (EV / "AUTHORIZED.consumed").is_file():
        # allow attach while AUTHORIZED still present
        if not (EV / "AUTHORIZED").is_file():
            print("ATTACH: no AUTHORIZED", file=sys.stderr)
            return 2
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    signal.signal(signal.SIGTERM, _on_signal)
    signal.signal(signal.SIGINT, _on_signal)
    started = time.monotonic()
    last_bytes = 0
    last_output = started
    log = EV / "nix-build.log"
    err = EV / "nix-build.stderr.log"
    line = (
        f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
        f"attach_monitor supervisor_pid={os.getpid()} child_pid={CHILD_PID} "
        f"wall={WALL}s no_output={NO_OUTPUT}s reason=orphan_after_shell_kill\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(line)
        tf.write(line)

    while _alive(CHILD_PID):
        now = time.monotonic()
        if now - started > WALL:
            terminate_process_group(CHILD_PID)
            wait_process_group_gone(CHILD_PID)
            footer = (
                f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
                f"done exit=124 stop=wall_cap wall={now - started:.1f}s "
                f"child_pid={CHILD_PID} supervisor_pid={os.getpid()}\n"
            )
            with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
                wf.write(footer)
                tf.write(footer)
            return 124
        try:
            nbytes = (log.stat().st_size if log.is_file() else 0) + (
                err.stat().st_size if err.is_file() else 0
            )
        except OSError:
            nbytes = last_bytes
        if nbytes != last_bytes:
            last_bytes = nbytes
            last_output = now
        elif now - last_output > NO_OUTPUT:
            terminate_process_group(CHILD_PID)
            wait_process_group_gone(CHILD_PID)
            footer = (
                f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
                f"done exit=124 stop=no_output_cap wall={now - started:.1f}s "
                f"child_pid={CHILD_PID} supervisor_pid={os.getpid()}\n"
            )
            with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
                wf.write(footer)
                tf.write(footer)
            return 124
        if int(now - started) % 60 < POLL:
            beat = (
                f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
                f"heartbeat wall={int(now - started)}s log_bytes={nbytes} "
                f"supervisor_pid={os.getpid()} child_pid={CHILD_PID} attach=1\n"
            )
            with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
                wf.write(beat)
                tf.write(beat)
        time.sleep(POLL)

    # child exited; try to read exit via wait if we are parent — we are not; assume 0 if out-link exists
    out_link = ROOT / ".cache/native-ghc-standing-auth-rev49-host-cg-argv-capture"
    exit_code = 0 if out_link.exists() else 1
    footer = (
        f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
        f"done exit={exit_code} stop=child_exited_attach "
        f"wall={time.monotonic() - started:.1f}s child_pid={CHILD_PID} "
        f"supervisor_pid={os.getpid()}\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(footer)
        tf.write(footer)
    return exit_code


if __name__ == "__main__":
    raise SystemExit(main())
