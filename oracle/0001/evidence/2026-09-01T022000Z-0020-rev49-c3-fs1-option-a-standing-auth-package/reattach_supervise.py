#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reattach Rule-14 caps to an orphaned nix-build child (infra recovery).

Does not start a new attempt. Monitors an existing child PGID with the same
wall / no-output caps and writes wrapper footer when the child exits.
"""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import time
from datetime import datetime, timezone
from pathlib import Path

EV = Path(__file__).resolve().parent
WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
PID_FILE = EV / "supervise.pid"
ERR = EV / "nix-build.stderr.log"
LOG = EV / "nix-build.log"
OUT_LINK = Path(__file__).resolve().parents[4] / (
    ".cache/native-ghc-standing-auth-rev49-c3-fs1-option-a-first-realization"
)
WALL = 14400
NO_OUTPUT = 3600
STARTED_UTC = "2026-08-31T18:04:16Z"
EXPECTED_OUT = (
    "/nix/store/mvc4kpfz739hfk4n5jzyklgbzrc1p3q6-ghc-jvm-native-oracle-9.14"
)
HEARTBEAT_EVERY = 30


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


def _already_elapsed_wall() -> int:
    try:
        started_dt = datetime.strptime(STARTED_UTC, "%Y-%m-%dT%H:%M:%SZ").replace(
            tzinfo=timezone.utc
        )
        return max(0, int((datetime.now(timezone.utc) - started_dt).total_seconds()))
    except Exception:
        return 0


def _terminate_pg(pid: int) -> None:
    try:
        os.killpg(pid, signal.SIGTERM)
    except OSError:
        try:
            os.kill(pid, signal.SIGTERM)
        except OSError:
            pass
    time.sleep(2)
    try:
        os.killpg(pid, signal.SIGKILL)
    except OSError:
        try:
            os.kill(pid, signal.SIGKILL)
        except OSError:
            pass


def main() -> int:
    if len(sys.argv) != 2:
        print("usage: reattach_supervise.py <child_pgid>", file=sys.stderr)
        return 2
    child = int(sys.argv[1])
    if not _alive(child):
        print(f"REV49-C3-FS1-reattach: child {child} not alive", file=sys.stderr)
        return 1
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    line = (
        f"{ts} reattach supervisor_pid={os.getpid()} child_pid={child} "
        f"wall={WALL}s no_output={NO_OUTPUT}s started={STARTED_UTC} "
        f"(infra recovery; not a new attempt)\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(line)
        tf.write(line)

    last_bytes = _log_bytes()
    last_output_mono = time.monotonic()
    last_hb = 0.0
    stop_reason = "completed"
    exit_code = 0

    while _alive(child):
        elapsed = _already_elapsed_wall()
        if elapsed >= WALL:
            stop_reason = "wall_timeout"
            _terminate_pg(child)
            exit_code = 124
            break
        nbytes = _log_bytes()
        now = time.monotonic()
        if nbytes > last_bytes:
            last_bytes = nbytes
            last_output_mono = now
        elif (now - last_output_mono) >= NO_OUTPUT:
            stop_reason = "no_output_timeout"
            _terminate_pg(child)
            exit_code = 125
            break
        if now - last_hb >= HEARTBEAT_EVERY:
            last_hb = now
            beat = (
                f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
                f"reattach-heartbeat wall={elapsed}s log_bytes={nbytes} "
                f"supervisor_pid={os.getpid()} child_pid={child}\n"
            )
            with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open(
                "a", encoding="utf-8"
            ) as tf:
                wf.write(beat)
                tf.write(beat)
        time.sleep(5)

    # Wait briefly for descendants
    deadline = time.time() + 30
    while time.time() < deadline and _alive(child):
        time.sleep(1)

    out_target = ""
    if OUT_LINK.exists() or OUT_LINK.is_symlink():
        try:
            out_target = str(OUT_LINK.resolve())
        except OSError:
            out_target = str(OUT_LINK)
    if Path(EXPECTED_OUT).exists() and not out_target:
        out_target = EXPECTED_OUT
    # Prefer wait status if still reaped somehow; else treat as 0 if out exists
    if stop_reason == "completed":
        if Path(EXPECTED_OUT).exists() or (
            out_target and EXPECTED_OUT in out_target
        ):
            exit_code = 0
        else:
            # Child exited without expected out — try to infer from nix
            exit_code = 1
            stop_reason = "child_exited"

    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    footer = (
        f"{ts} done exit={exit_code} stop={stop_reason} "
        f"wall={_already_elapsed_wall()}s log_bytes={_log_bytes()} "
        f"child_pid={child} supervisor_pid={os.getpid()} out={out_target} "
        f"reattach=true\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(footer)
        tf.write(footer)
    return exit_code


if __name__ == "__main__":
    raise SystemExit(main())
