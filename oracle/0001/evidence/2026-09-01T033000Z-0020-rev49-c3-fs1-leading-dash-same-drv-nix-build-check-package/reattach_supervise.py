#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reattach caps to orphaned nix-build --check child (infra recovery; not a new attempt)."""
from __future__ import annotations

import json
import os
import signal
import sys
import time
from datetime import datetime, timezone
from pathlib import Path

EV = Path(__file__).resolve().parent
ROOT = Path(__file__).resolve().parents[4]
WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
PID_FILE = EV / "supervise.pid"
OUTCOME = EV / "outcome.json"
ERR = EV / "nix-build.stderr.log"
LOG = EV / "nix-build.log"
OUT_LINK = ROOT / (
    ".cache/native-ghc-standing-auth-rev49-c3-fs1-leading-dash-same-drv-check"
)
BASELINE = Path("/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14")
WALL = 14400
NO_OUTPUT = 3600
STARTED_UTC = "2026-08-31T21:23:55Z"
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


def _elapsed() -> int:
    try:
        started = datetime.strptime(STARTED_UTC, "%Y-%m-%dT%H:%M:%SZ").replace(
            tzinfo=timezone.utc
        )
        return max(0, int((datetime.now(timezone.utc) - started).total_seconds()))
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
        print(f"reattach: child {child} not alive", file=sys.stderr)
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
    last_out = time.monotonic()
    last_hb = 0.0
    stop_reason = "completed"
    exit_code: int | None = None
    while _alive(child):
        if _elapsed() >= WALL:
            stop_reason = "wall_timeout"
            _terminate_pg(child)
            exit_code = 124
            break
        nbytes = _log_bytes()
        now = time.monotonic()
        if nbytes > last_bytes:
            last_bytes = nbytes
            last_out = now
        elif (now - last_out) >= NO_OUTPUT:
            stop_reason = "no_output_timeout"
            _terminate_pg(child)
            exit_code = 125
            break
        if now - last_hb >= HEARTBEAT_EVERY:
            last_hb = now
            beat = (
                f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
                f"reattach-heartbeat wall={_elapsed()}s log_bytes={nbytes} "
                f"supervisor_pid={os.getpid()} child_pid={child}\n"
            )
            with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open(
                "a", encoding="utf-8"
            ) as tf:
                wf.write(beat)
                tf.write(beat)
        time.sleep(5)
    deadline = time.time() + 30
    while time.time() < deadline and _alive(child):
        time.sleep(1)
    if exit_code is None:
        # Unknown nix exit after orphan — inspect logs
        err = ERR.read_text(errors="replace") if ERR.is_file() else ""
        if "produced different result" in err.lower() or "differ from the previously" in err.lower():
            exit_code = 1
            stop_reason = "child_exited"
            verdict = "MISMATCH"
        elif "error: Cannot build" in err or "builder failed" in err:
            exit_code = 1
            stop_reason = "child_exited"
            verdict = "CHECK_FAILED"
        else:
            # Prefer not to claim MATCH without known exit 0
            exit_code = 1
            stop_reason = "child_exited"
            verdict = "CHECK_FAILED"
    else:
        verdict = "CHECK_ABORTED"
    check_out = ""
    if OUT_LINK.exists() or OUT_LINK.is_symlink():
        try:
            check_out = str(OUT_LINK.resolve())
        except OSError:
            check_out = str(OUT_LINK)
    # If we have exit from timeout path already set verdict
    if stop_reason in ("wall_timeout", "no_output_timeout"):
        verdict = "CHECK_ABORTED"
    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    footer = (
        f"{ts} done exit={exit_code} stop={stop_reason} verdict={verdict} "
        f"wall={_elapsed()}s log_bytes={_log_bytes()} child_pid={child} "
        f"supervisor_pid={os.getpid()} check_out={check_out} reattach=true ac6=false\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(footer)
        tf.write(footer)
    OUTCOME.write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "same-drv-check-outcome",
                "not_an_oracle": True,
                "completed_at_utc": ts,
                "verdict": verdict,
                "match": verdict == "MATCH",
                "mismatch": verdict == "MISMATCH",
                "nix_exit": exit_code,
                "stop_reason": stop_reason,
                "check_out_link": check_out,
                "baseline_out": str(BASELINE),
                "reattach": True,
                "ac6": False,
                "match_does_not_authorize_ac6": True,
                "child_pid": child,
                "supervisor_pid": os.getpid(),
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    return exit_code if exit_code is not None else 1


if __name__ == "__main__":
    raise SystemExit(main())
