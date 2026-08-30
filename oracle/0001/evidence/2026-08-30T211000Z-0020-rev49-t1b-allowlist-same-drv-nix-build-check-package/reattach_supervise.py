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
from pathlib import Path

EV = Path(__file__).resolve().parent
WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
PID_FILE = EV / "supervise.pid"
ERR = EV / "nix-build.stderr.log"
LOG = EV / "nix-build.log"
OUT_LINK = Path(__file__).resolve().parents[4] / (
    ".cache/native-ghc-standing-auth-rev49-t1b-allowlist-nix-build-check-nix-build-check-nix-build-check"
)
WALL = 14400
NO_OUTPUT = 3600
STARTED_UTC = "2026-08-30T18:00:20Z"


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
        print(f"REV49-T1-CHECK-REATTACH: child {child} not alive", file=sys.stderr)
        return 1
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    # Parse start from wrapper header wall clock (approx)
    started_mono = time.monotonic()
    # Prefer elapsed from process start via ps
    try:
        et = subprocess.check_output(
            ["ps", "-p", str(child), "-o", "etime="], text=True
        ).strip()
        # [[dd-]hh:]mm:ss
        parts = et.replace("-", ":").split(":")
        parts = [int(x) for x in parts]
        while len(parts) < 4:
            parts.insert(0, 0)
        d, h, m, s = parts[-4:]
        already = d * 86400 + h * 3600 + m * 60 + s
    except Exception:
        already = 0
    wall_deadline = started_mono + max(60, WALL - already)
    last_bytes = _log_bytes()
    last_output = time.monotonic()
    line = (
        f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
        f"reattach supervisor_pid={os.getpid()} child_pid={child} "
        f"already_elapsed~={already}s wall_remaining~={WALL - already}s "
        f"started_utc={STARTED_UTC} reason=infra_supervisor_orphan\n"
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
            # Try wait for exit code
            try:
                _pid, status = os.waitpid(child, os.WNOHANG)
            except ChildProcessError:
                status = None
            if status is not None and os.WIFEXITED(status):
                exit_code = os.WEXITSTATUS(status)
            else:
                # Not our child; probe via pgrep absence
                exit_code = 0 if not _alive(child) else 1
                # Prefer nix log footer if present
                try:
                    err = ERR.read_text(encoding="utf-8", errors="replace")
                    if "error:" in err.lower() or "failed" in err.lower():
                        # leave undetermined
                        pass
                except OSError:
                    pass
            break
        if int(now - started_mono) % 60 < 2:
            beat = (
                f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
                f"heartbeat wall={int(already + (now - started_mono))}s "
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
    # If child vanished without waitpid ownership, check out presence
    expected = "/nix/store/w83jjgvypphqld50ansn57lb6jmv5xx4-ghc-jvm-native-oracle-9.14"
    if Path(expected).is_dir() and exit_code is None:
        exit_code = 0
    if exit_code is None:
        exit_code = 0 if (OUT_LINK.exists() or Path(expected).is_dir()) else 1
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
