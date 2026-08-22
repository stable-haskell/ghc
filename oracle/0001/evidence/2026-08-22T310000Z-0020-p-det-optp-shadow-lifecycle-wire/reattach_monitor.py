#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reattach monitor for orphaned nix build after supervise death.

Watches a specific nix client PID. Wall clock is absolute from the original
start (2026-08-22T02:40:01Z) + WALL. Enforces wall/no_output via killpg like
supervise_nix_build.py.

Launcher (default): parent Popen's a detached child with start_new_session=True
and REATTACH_MONITOR_DAEMON=1, writes child pid to reattach_monitor.pid, exits.
Daemon child runs the watch loop.

no-output: nix-build.log mtime AND size unchanged for NO_OUTPUT seconds is
insufficient alone after supervise death (stdout pipe has no reader, so the
log tee is frozen). Builder sandbox process activity for BUILD_HINT also
counts as output and resets the silent timer.
"""
from __future__ import annotations

import json
import os
import signal
import subprocess
import sys
import time
from datetime import datetime, timezone
from pathlib import Path
from typing import Optional, Union

EV = Path(__file__).resolve().parent
LOG = EV / "nix-build.log"
WRAP = EV / "wrapper.log"
MEAS = EV / "measurements.json"
PID_FILE = EV / "reattach_monitor.pid"
STDOUT_FILE = EV / "reattach_monitor.stdout"
SCRIPT = Path(__file__).resolve()

NIX_PID = 79147
STARTED = datetime(2026, 8, 22, 2, 40, 1, tzinfo=timezone.utc)
WALL = 14400
NO_OUTPUT = 1200
BUILD_HINT = "nix-79149-2115800269"
HEARTBEAT = 60
DAEMON_ENV = "REATTACH_MONITOR_DAEMON"


def utc_now() -> datetime:
    return datetime.now(timezone.utc)


def ts() -> str:
    return utc_now().strftime("%Y-%m-%dT%H:%M:%SZ")


def wrap(msg: str) -> None:
    with WRAP.open("a", encoding="utf-8") as f:
        f.write(f"{ts()} {msg}\n")
        f.flush()


def alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
        return True
    except (ProcessLookupError, PermissionError, OSError):
        return False


def cmdline_of(pid: int) -> str:
    try:
        return subprocess.check_output(
            ["ps", "-p", str(pid), "-o", "command="], text=True
        ).strip()
    except (subprocess.CalledProcessError, OSError):
        return ""


def existing_live_monitor() -> Optional[int]:
    try:
        raw = PID_FILE.read_text(encoding="utf-8").strip()
        pid = int(raw)
    except (OSError, ValueError):
        return None
    if not alive(pid):
        return None
    cmd = cmdline_of(pid)
    if "reattach_monitor" in cmd:
        return pid
    return None


def log_stat():
    try:
        st = LOG.stat()
        return st.st_size, st.st_mtime
    except OSError:
        return 0, 0.0


def builder_active() -> bool:
    """True if any process references the builder sandbox path.

    macOS pgrep -af often prints PIDs only; fall back to ps cmdline scan.
    """
    try:
        out = subprocess.check_output(["pgrep", "-af", BUILD_HINT], text=True)
        for line in out.splitlines():
            line = line.strip()
            if not line or "pgrep" in line or "reattach_monitor" in line:
                continue
            if BUILD_HINT in line:
                return True
            # PID-only line from pgrep: confirm via ps
            try:
                pid = int(line.split(None, 1)[0])
            except (ValueError, IndexError):
                continue
            cmd = cmdline_of(pid)
            if BUILD_HINT in cmd and "reattach_monitor" not in cmd:
                return True
    except (subprocess.CalledProcessError, FileNotFoundError, OSError):
        pass
    try:
        out = subprocess.check_output(["ps", "-axo", "pid=,command="], text=True)
        for line in out.splitlines():
            if BUILD_HINT in line and "reattach_monitor" not in line:
                return True
    except (subprocess.CalledProcessError, OSError):
        pass
    return False


def rss_bytes(pid: int) -> int:
    total = 0
    try:
        out = subprocess.check_output(
            ["ps", "-o", "pid=,rss=", "-g", str(pid)], text=True
        )
        for line in out.splitlines():
            parts = line.split()
            if len(parts) == 2:
                try:
                    total += int(parts[1]) * 1024
                except ValueError:
                    pass
    except (subprocess.CalledProcessError, OSError):
        pass
    try:
        out = subprocess.check_output(["pgrep", "-af", BUILD_HINT], text=True)
        seen = set()
        for line in out.splitlines():
            if BUILD_HINT not in line or "pgrep" in line:
                continue
            try:
                bpid = int(line.split(None, 1)[0])
            except (ValueError, IndexError):
                continue
            if bpid in seen:
                continue
            seen.add(bpid)
            try:
                rss = subprocess.check_output(
                    ["ps", "-o", "rss=", "-p", str(bpid)], text=True
                ).strip()
                if rss:
                    total += int(rss) * 1024
            except (subprocess.CalledProcessError, ValueError, OSError):
                pass
    except (subprocess.CalledProcessError, FileNotFoundError, OSError):
        pass
    return total


def killpg(pid: int) -> None:
    for sig in (signal.SIGTERM, signal.SIGKILL):
        try:
            os.killpg(pid, sig)
        except (ProcessLookupError, PermissionError, OSError):
            try:
                os.kill(pid, sig)
            except (ProcessLookupError, PermissionError, OSError):
                pass
        time.sleep(1)


def wait_exit(pid: int, timeout: float = 30.0) -> Optional[int]:
    deadline = time.monotonic() + timeout
    while time.monotonic() < deadline:
        if not alive(pid):
            return None
        time.sleep(0.5)
    return None


def write_measurements(
    *,
    exit_or_stop: Union[int, str, None],
    wall_s: float,
    peak_rss_bytes: int,
    log_bytes: int,
    stop_reason: str,
    finished: str,
) -> None:
    payload = {
        "nix_pid": NIX_PID,
        "exit_or_stop": exit_or_stop,
        "wall_s": round(wall_s, 1),
        "peak_rss_bytes": peak_rss_bytes,
        "log_bytes": log_bytes,
        "stop_reason": stop_reason,
        "started": STARTED.strftime("%Y-%m-%dT%H:%M:%SZ"),
        "finished": finished,
    }
    MEAS.write_text(json.dumps(payload, indent=2) + "\n", encoding="utf-8")


def launch_daemon() -> int:
    """Parent: spawn detached child and exit. Returns 0 on success."""
    existing = existing_live_monitor()
    if existing is not None:
        print(
            f"reattach_monitor: already running pid={existing}; refuse second instance",
            file=sys.stderr,
        )
        return 2

    env = os.environ.copy()
    env[DAEMON_ENV] = "1"
    stdout_f = STDOUT_FILE.open("a", encoding="utf-8")
    proc = subprocess.Popen(
        [sys.executable, "-u", str(SCRIPT)],
        cwd=str(EV),
        env=env,
        stdin=subprocess.DEVNULL,
        stdout=stdout_f,
        stderr=subprocess.STDOUT,
        start_new_session=True,
        close_fds=True,
    )
    stdout_f.close()
    PID_FILE.write_text(str(proc.pid) + "\n", encoding="utf-8")
    # Brief settle so child reaches main before parent disappears
    time.sleep(0.5)
    if not alive(proc.pid):
        print(
            f"reattach_monitor: daemon pid={proc.pid} died immediately",
            file=sys.stderr,
        )
        return 1
    print(proc.pid)
    return 0


def main() -> int:
    # Daemon may rewrite pid (same as parent wrote) for clarity.
    PID_FILE.write_text(str(os.getpid()) + "\n", encoding="utf-8")
    try:
        os.chdir(str(EV))
    except OSError:
        pass

    deadline = STARTED.timestamp() + WALL
    last_size, last_mtime = log_stat()
    last_out = time.monotonic()
    last_beat = 0.0
    peak_rss = 0
    stop_reason = "exit"
    exit_or_stop: Union[int, str, None] = None

    wrap(
        f"reattach_monitor start nix_pid={NIX_PID} wall_deadline="
        f"{datetime.fromtimestamp(deadline, tz=timezone.utc).strftime('%Y-%m-%dT%H:%M:%SZ')} "
        f"no_output={NO_OUTPUT}s build_hint={BUILD_HINT} daemon_pid={os.getpid()}"
    )

    if not alive(NIX_PID):
        size, _ = log_stat()
        finished = ts()
        write_measurements(
            exit_or_stop="already_dead",
            wall_s=utc_now().timestamp() - STARTED.timestamp(),
            peak_rss_bytes=0,
            log_bytes=size,
            stop_reason="already_dead",
            finished=finished,
        )
        wrap(f"reattach_monitor done stop=already_dead nix_pid={NIX_PID}")
        return 1

    try:
        while True:
            now_m = time.monotonic()
            now_wall = utc_now().timestamp()
            size, mtime = log_stat()
            if size != last_size or mtime != last_mtime:
                last_size, last_mtime = size, mtime
                last_out = now_m
            if builder_active():
                last_out = now_m

            peak_rss = max(peak_rss, rss_bytes(NIX_PID))

            if not alive(NIX_PID):
                stop_reason = "exit"
                exit_or_stop = "exited"
                break

            if now_wall > deadline:
                stop_reason = "wall"
                exit_or_stop = "wall"
                wrap(f"reattach_monitor killpg reason=wall nix_pid={NIX_PID}")
                killpg(NIX_PID)
                wait_exit(NIX_PID)
                break

            silent = now_m - last_out
            if silent > NO_OUTPUT:
                stop_reason = "no_output"
                exit_or_stop = "no_output"
                wrap(
                    f"reattach_monitor killpg reason=no_output silent={int(silent)}s "
                    f"nix_pid={NIX_PID}"
                )
                killpg(NIX_PID)
                wait_exit(NIX_PID)
                break

            if now_m - last_beat >= HEARTBEAT:
                wall_s = now_wall - STARTED.timestamp()
                wrap(
                    f"heartbeat wall={int(wall_s)}s silent={int(silent)}s "
                    f"log_bytes={size} rss={peak_rss} builder_active={int(builder_active())} "
                    f"peak_rss={peak_rss}"
                )
                last_beat = now_m

            time.sleep(2.0)
    finally:
        size, _ = log_stat()
        peak_rss = max(peak_rss, rss_bytes(NIX_PID))
        finished = ts()
        wall_s = utc_now().timestamp() - STARTED.timestamp()
        write_measurements(
            exit_or_stop=exit_or_stop if exit_or_stop is not None else stop_reason,
            wall_s=wall_s,
            peak_rss_bytes=peak_rss,
            log_bytes=size,
            stop_reason=stop_reason,
            finished=finished,
        )
        wrap(
            f"reattach_monitor done stop={stop_reason} exit_or_stop={exit_or_stop} "
            f"wall={wall_s:.1f}s peak_rss={peak_rss} log_bytes={size}"
        )

    return 0 if stop_reason == "exit" else 124


if __name__ == "__main__":
    if os.environ.get(DAEMON_ENV) != "1":
        raise SystemExit(launch_daemon())
    raise SystemExit(main())
