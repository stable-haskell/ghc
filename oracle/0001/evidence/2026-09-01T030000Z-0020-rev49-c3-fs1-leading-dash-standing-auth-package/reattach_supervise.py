#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reattach Rule-14 caps to an orphaned nix-build child (infra recovery).

Does not start a new attempt. Strict success criteria match supervise_nix_build.py:
nix exit inferred only after child dies; require out-link, path-info, bin/ghc.
Never treat Path(expected_out).exists() alone as success.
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

EV = Path(__file__).resolve().parent
ROOT = Path(__file__).resolve().parents[4]
WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
PID_FILE = EV / "supervise.pid"
OUTCOME = EV / "outcome.json"
ERR = EV / "nix-build.stderr.log"
LOG = EV / "nix-build.log"
OUT_LINK = ROOT / (
    ".cache/native-ghc-standing-auth-rev49-c3-fs1-leading-dash-first-realization"
)
WALL = 14400
NO_OUTPUT = 3600
STARTED_UTC = "2026-08-31T20:11:56Z"
EXPECTED_OUT = (
    "/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14"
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


def evaluate_success(nix_exit: int | None, stop_reason: str | None) -> dict:
    out_link_exists = OUT_LINK.exists() or OUT_LINK.is_symlink()
    out_target = ""
    if out_link_exists:
        try:
            out_target = str(OUT_LINK.resolve())
        except OSError:
            out_target = str(OUT_LINK)
    expected = Path(EXPECTED_OUT)
    path_exists = expected.exists()
    ghc = expected / "bin" / "ghc"
    ghc_ok = ghc.is_file() or ghc.is_symlink()
    path_info_ok = False
    path_info_stderr = ""
    if path_exists:
        try:
            proc = subprocess.run(
                ["nix", "path-info", "--store", "local", EXPECTED_OUT],
                capture_output=True,
                text=True,
                timeout=60,
            )
            path_info_ok = proc.returncode == 0 and EXPECTED_OUT in (proc.stdout or "")
            if not path_info_ok:
                path_info_stderr = (proc.stderr or proc.stdout or "")[:500]
        except Exception as exc:  # noqa: BLE001
            path_info_stderr = repr(exc)
    link_ok = out_link_exists and (
        out_target == EXPECTED_OUT or out_target.rstrip("/") == EXPECTED_OUT
    )
    nix_ok = nix_exit == 0 and (stop_reason in (None, "completed", "child_exited") or stop_reason == "")
    # For reattach, child_exited without known nix code: only success if full validity
    if stop_reason == "child_exited" and nix_exit is None:
        nix_ok = False
    incomplete_residue = path_exists and not (ghc_ok and path_info_ok and link_ok)
    # If child exited cleanly unknown code, allow success ONLY via full store validity
    # AND we never saw a failure footer — still require link+path-info+ghc AND treat
    # unknown nix exit as failure unless path-info proves a complete valid out AND
    # we can confirm nix didn't fail. Policy: unknown exit => not success.
    success = bool(nix_ok and link_ok and path_info_ok and ghc_ok)
    return {
        "success": success,
        "nix_exit": nix_exit,
        "stop_reason": stop_reason,
        "nix_ok": nix_ok,
        "out_link_exists": out_link_exists,
        "out_link_target": out_target,
        "out_link_ok": link_ok,
        "expected_out_exists": path_exists,
        "path_info_ok": path_info_ok,
        "path_info_stderr": path_info_stderr,
        "bin_ghc_ok": ghc_ok,
        "incomplete_residue": incomplete_residue,
        "expected_out_existence_alone_insufficient": True,
        "valid_realization": success,
        "reattach": True,
    }


def main() -> int:
    if len(sys.argv) != 2:
        print("usage: reattach_supervise.py <child_pgid>", file=sys.stderr)
        return 2
    child = int(sys.argv[1])
    if not _alive(child):
        print(f"REV49-C3-FS1-LEAD-reattach: child {child} not alive", file=sys.stderr)
        return 1
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    line = (
        f"{ts} reattach supervisor_pid={os.getpid()} child_pid={child} "
        f"wall={WALL}s no_output={NO_OUTPUT}s started={STARTED_UTC} "
        f"(infra recovery; not a new attempt; strict success criteria)\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(line)
        tf.write(line)

    last_bytes = _log_bytes()
    last_output_mono = time.monotonic()
    last_hb = 0.0
    stop_reason = "completed"
    nix_exit: int | None = 0

    while _alive(child):
        elapsed = _already_elapsed_wall()
        if elapsed >= WALL:
            stop_reason = "wall_timeout"
            _terminate_pg(child)
            nix_exit = 124
            break
        nbytes = _log_bytes()
        now = time.monotonic()
        if nbytes > last_bytes:
            last_bytes = nbytes
            last_output_mono = now
        elif (now - last_output_mono) >= NO_OUTPUT:
            stop_reason = "no_output_timeout"
            _terminate_pg(child)
            nix_exit = 125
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

    deadline = time.time() + 30
    while time.time() < deadline and _alive(child):
        time.sleep(1)

    if stop_reason == "completed":
        # Child died without our timeout — nix exit unknown to reattach.
        # Do NOT assume 0 from residue. Mark unknown; evaluate_success fails.
        stop_reason = "child_exited"
        nix_exit = None
        # Heuristic: if stderr contains "error: Cannot build", force failure class
        try:
            err = ERR.read_text(errors="replace") if ERR.is_file() else ""
            if "error: Cannot build" in err or "builder failed" in err:
                nix_exit = 1
        except OSError:
            pass

    verdict = evaluate_success(nix_exit, stop_reason)
    report_exit = 0 if verdict["success"] else (nix_exit if isinstance(nix_exit, int) and nix_exit != 0 else 1)
    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    footer = (
        f"{ts} done exit={report_exit} nix_exit={nix_exit} stop={stop_reason} "
        f"success={verdict['success']} wall={_already_elapsed_wall()}s "
        f"log_bytes={_log_bytes()} child_pid={child} supervisor_pid={os.getpid()} "
        f"out={verdict['out_link_target']} path_info_ok={verdict['path_info_ok']} "
        f"bin_ghc_ok={verdict['bin_ghc_ok']} incomplete_residue={verdict['incomplete_residue']} "
        f"reattach=true\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(footer)
        tf.write(footer)
    OUTCOME.write_text(
        json.dumps(
            {
                "schema_version": 1,
                "kind": "first-realization-outcome",
                "not_an_oracle": True,
                "completed_at_utc": ts,
                "child_pid": child,
                "supervisor_pid": os.getpid(),
                **verdict,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    return report_exit


if __name__ == "__main__":
    raise SystemExit(main())
