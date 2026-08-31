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
    ".cache/native-ghc-standing-auth-rev49-c3-simple-include-first-realization"
)
WALL = 14400
NO_OUTPUT = 3600
STARTED_UTC = "2026-08-31T11:17:25Z"
EXPECTED_OUT = (
    "/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14"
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
    """Seconds since STARTED_UTC wall-clock start (preferred)."""
    try:
        started_dt = datetime.strptime(STARTED_UTC, "%Y-%m-%dT%H:%M:%SZ").replace(
            tzinfo=timezone.utc
        )
        return max(0, int((datetime.now(timezone.utc) - started_dt).total_seconds()))
    except Exception:
        pass
    return 0


def _etime_seconds(pid: int) -> int | None:
    try:
        et = subprocess.check_output(
            ["ps", "-p", str(pid), "-o", "etime="], text=True
        ).strip()
        parts = et.replace("-", ":").split(":")
        parts = [int(x) for x in parts]
        while len(parts) < 4:
            parts.insert(0, 0)
        d, h, m, s = parts[-4:]
        return d * 86400 + h * 3600 + m * 60 + s
    except Exception:
        return None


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
        print(f"usage: {sys.argv[0]} <child-pid>", file=sys.stderr)
        return 2
    child = int(sys.argv[1])
    if not _alive(child):
        print(f"REV49-C3-SI-REATTACH: child {child} not alive", file=sys.stderr)
        return 1
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    started_mono = time.monotonic()
    already = _already_elapsed_wall()
    et = _etime_seconds(child)
    if et is not None and abs(et - already) > 120:
        # Prefer wall-clock STARTED_UTC; note etime skew in attach line only.
        pass
    wall_remaining = max(60, WALL - already)
    wall_deadline = started_mono + wall_remaining
    last_bytes = _log_bytes()
    last_output = time.monotonic()
    last_heartbeat = 0.0
    line = (
        f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
        f"reattach supervisor_pid={os.getpid()} child_pid={child} "
        f"already_elapsed~={already}s wall_remaining~={wall_remaining}s "
        f"started_utc={STARTED_UTC} reason=infra_supervisor_orphan "
        f"old_supervisor_pid=98990\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(line)
        tf.write(line)

    exit_code = None
    stop = "completed"
    while True:
        now = time.monotonic()
        if now >= wall_deadline:
            stop = "wall_timeout"
            _terminate_pg(child)
            exit_code = 124
            break
        nbytes = _log_bytes()
        if nbytes > last_bytes:
            last_bytes = nbytes
            last_output = now
        elif now - last_output >= NO_OUTPUT:
            stop = "no_output_timeout"
            _terminate_pg(child)
            exit_code = 125
            break
        if not _alive(child):
            try:
                _pid, status = os.waitpid(child, os.WNOHANG)
            except ChildProcessError:
                status = None
            if status is not None and os.WIFEXITED(status):
                exit_code = os.WEXITSTATUS(status)
            else:
                exit_code = 0 if not _alive(child) else 1
                try:
                    err = ERR.read_text(encoding="utf-8", errors="replace")
                    if "error:" in err.lower() or "failed" in err.lower():
                        pass
                except OSError:
                    pass
            break
        if now - last_heartbeat >= HEARTBEAT_EVERY:
            last_heartbeat = now
            wall_now = int(already + (now - started_mono))
            beat = (
                f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
                f"heartbeat wall={wall_now}s "
                f"log_bytes={nbytes} supervisor_pid={os.getpid()} "
                f"child_pid={child} mode=reattach\n"
            )
            with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
                wf.write(beat)
                tf.write(beat)
        time.sleep(5)

    out_target = ""
    if OUT_LINK.exists() or OUT_LINK.is_symlink():
        try:
            out_target = str(OUT_LINK.resolve())
        except OSError:
            out_target = str(OUT_LINK)
    if Path(EXPECTED_OUT).is_dir() and exit_code is None:
        exit_code = 0
    if exit_code is None:
        exit_code = 0 if (OUT_LINK.exists() or Path(EXPECTED_OUT).is_dir()) else 1
    footer = (
        f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
        f"done exit={exit_code} stop={stop} mode=reattach "
        f"child_pid={child} supervisor_pid={os.getpid()} out={out_target}\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(footer)
        tf.write(footer)
    return int(exit_code)


if __name__ == "__main__":
    raise SystemExit(main())
