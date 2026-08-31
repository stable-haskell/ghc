#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reattach Rule-14 caps to an orphaned same-drv --check nix-build child.

Does not start a new attempt. Monitors existing child PGID with the original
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
    ".cache/native-ghc-standing-auth-rev49-c3-simple-include-nix-build-check"
)
WALL = 14400
NO_OUTPUT = 3600
STARTED_UTC = "2026-08-31T12:27:03Z"
BASELINE_OUT = (
    "/nix/store/6i4sqadhsr8vp0w68kw8asaxqbmrw863-ghc-jvm-native-oracle-9.14"
)
OLD_SUPERVISOR_PID = 45919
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


def _infer_exit_code(out_target: str) -> int:
    """Best-effort exit when waitpid is unavailable (orphan reattach)."""
    text = ""
    for p in (ERR, LOG):
        try:
            if p.is_file():
                text += p.read_text(encoding="utf-8", errors="replace")
        except OSError:
            pass
    low = text.lower()
    if (
        "may not be deterministic" in low
        or "output differs" in low
        or "outputs differ" in low
        or "check failed" in low
    ):
        return 1
    if out_target and out_target != BASELINE_OUT and "/nix/store/" in out_target:
        # Check scratch distinct from baseline usually means mismatch preserve.
        if not out_target.startswith(BASELINE_OUT):
            return 1
    if "error:" in low and "warning:" not in low.split("error:", 1)[0][-20:]:
        # Conservative: bare error: in combined log often failure.
        if "error: interrupted" not in low:
            return 1
    # Successful --check typically leaves baseline; no differ markers.
    if Path(BASELINE_OUT).is_dir():
        return 0
    return 1


def main() -> int:
    if len(sys.argv) != 2:
        print(f"usage: {sys.argv[0]} <child-pid>", file=sys.stderr)
        return 2
    child = int(sys.argv[1])
    if not _alive(child):
        print(f"REV49-C3-SI-CHECK-REATTACH: child {child} not alive", file=sys.stderr)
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
        f"old_supervisor_pid={OLD_SUPERVISOR_PID} mode=same_drv_check "
        f"nix_build_count=1\n"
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
            elif status is not None and os.WIFSIGNALED(status):
                exit_code = 128 + os.WTERMSIG(status)
            else:
                exit_code = None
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
    if exit_code is None:
        exit_code = _infer_exit_code(out_target)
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
