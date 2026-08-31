#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervise C3 FS1 leading-dash first realization (durable; strict success).

Success requires ALL of:
  - supervised nix exit_code == 0 and stop_reason is None/"completed"
  - out-link exists and resolves to EXPECTED_OUT
  - ``nix path-info`` succeeds for EXPECTED_OUT
  - EXPECTED_OUT/bin/ghc exists
Mere Path(EXPECTED_OUT).exists() is NOT success (incomplete residue).
"""
from __future__ import annotations

import json
import os
import signal
import subprocess
import sys
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import (  # noqa: E402
    run_supervised,
    terminate_process_group,
    wait_process_group_gone,
)

LOG = EV / "nix-build.log"
WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
PID_FILE = EV / "supervise.pid"
OUTCOME = EV / "outcome.json"
CHILD_META = EV / "child-pgid.json"
GATE = EV / "AUTHORIZED"
DRV = "/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv"
EXPECTED_OUT = "/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14"
OUT_LINK = ROOT / (
    ".cache/native-ghc-standing-auth-rev49-c3-fs1-leading-dash-first-realization"
)
WALL = 14400
NO_OUTPUT = 3600
MAX_NPROC = 256
MAX_LOG_BYTES = 2 * 1024 * 1024 * 1024
POLL_SECONDS = 0.2
ARGV = [
    "nix",
    "build",
    ".#native-ghc",
    "-L",
    "--max-jobs",
    "1",
    "--cores",
    "4",
    "--option",
    "substitute",
    "false",
    "--out-link",
    str(OUT_LINK),
]

_STRIP_ENV_KEYS = frozenset({
    "ANTHROPIC_API_KEY", "OPENAI_API_KEY", "SSH_AUTH_SOCK", "SSH_AGENT_PID",
    "GITHUB_TOKEN", "GH_TOKEN", "NPM_TOKEN", "NIX_CONFIG",
})


def _sanitized_env() -> dict[str, str]:
    env = dict(os.environ)
    for k in list(env):
        if k in _STRIP_ENV_KEYS:
            env.pop(k, None)
            continue
        if k.startswith(("AWS_", "AZURE_", "CURSOR_", "GROK_")) and "NIX" not in k:
            env.pop(k, None)
            continue
        if "API_KEY" in k or "SECRET" in k or "TOKEN" in k or "PASSWORD" in k:
            if k not in {"USER", "LOGNAME"}:
                env.pop(k, None)
    env["NIX_BUILD_CORES"] = "4"
    return env


def evaluate_success(nix_exit: int | None, stop_reason: str | None) -> dict:
    """Strict success: never treat incomplete store residue as success."""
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
    nix_ok = nix_exit == 0 and (stop_reason in (None, "completed") or stop_reason == "")
    # Incomplete residue: path exists but missing ghc / path-info / out-link
    incomplete_residue = path_exists and not (ghc_ok and path_info_ok and link_ok)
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
    }


_child_pid: int | None = None


def _on_signal(signum: int, _frame: object) -> None:
    global _child_pid
    if _child_pid is not None:
        terminate_process_group(_child_pid)
        wait_process_group_gone(_child_pid)
    raise SystemExit(128 + signum)


def _heartbeat_loop(wrap, tee, log_path, err_path, started, stop):
    while not stop.wait(60):
        now = time.monotonic()
        try:
            log_bytes = (log_path.stat().st_size if log_path.is_file() else 0) + (
                err_path.stat().st_size if err_path.is_file() else 0
            )
        except OSError:
            log_bytes = 0
        ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
        beat = (
            f"{ts} heartbeat wall={int(now - started)}s "
            f"log_bytes={log_bytes} supervisor_pid={os.getpid()} child_pid={_child_pid}\n"
        )
        with wrap.open("a", encoding="utf-8") as wf, tee.open("a", encoding="utf-8") as tf:
            wf.write(beat)
            tf.write(beat)


def _daemonize() -> None:
    """Double-fork so Cursor/shell teardown cannot kill the supervisor."""
    if os.environ.get("REV49_C3_ALREADY_DAEMON") == "1":
        return
    if os.fork() > 0:
        time.sleep(0.3)
        raise SystemExit(0)
    os.setsid()
    if os.fork() > 0:
        raise SystemExit(0)
    os.environ["REV49_C3_ALREADY_DAEMON"] = "1"
    os.chdir(str(ROOT))
    # Keep logs on wrapper/supervise paths written by main; detach stdio to nohup file if present
    logf = EV / "supervise-daemon.out"
    fd = os.open(str(logf), os.O_WRONLY | os.O_CREAT | os.O_APPEND, 0o644)
    os.dup2(fd, 1)
    os.dup2(fd, 2)
    os.close(fd)
    try:
        os.close(0)
    except OSError:
        pass


def main() -> int:
    global _child_pid
    # Gate must be present before daemonize (consumed after child_started).
    if not GATE.is_file():
        print("REV49-C3-FS1-LEAD: supervise refused (no AUTHORIZED)", file=sys.stderr)
        return 2
    if "--daemonize" in sys.argv:
        _daemonize()
    if "--rebuild" in ARGV or "--check" in ARGV:
        print("REV49-C3-FS1-LEAD: refuse --rebuild/--check", file=sys.stderr)
        return 2
    if not Path(DRV).is_file():
        print(f"REV49-C3-FS1-LEAD: drv missing {DRV}", file=sys.stderr)
        return 2
    # Refuse only a *valid* prior realization — incomplete residue is OK to overwrite attempt
    prior = evaluate_success(0, "completed")
    if prior["success"]:
        print(f"REV49-C3-FS1-LEAD: expected out already validly realized {EXPECTED_OUT}", file=sys.stderr)
        return 2
    EV.mkdir(parents=True, exist_ok=True)
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    signal.signal(signal.SIGTERM, _on_signal)
    signal.signal(signal.SIGINT, _on_signal)
    started = time.monotonic()
    started_utc = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    header = (
        f"{started_utc} "
        f"rev49-c3-fs1-leading-dash-first "
        f"supervisor_pid={os.getpid()} wall={WALL}s no_output={NO_OUTPUT}s "
        f"drv=lpz9ppiv locus=C3_fs1_leading_dash_rebase head=f940e27 "
        f"network=offline_substitute_false durable=true "
        f"argv={' '.join(ARGV)}\n"
    )
    WRAP.write_text(header, encoding="utf-8")
    STDOUT.write_text(header, encoding="utf-8")
    err_log = EV / "nix-build.stderr.log"
    stop_hb = threading.Event()
    hb = threading.Thread(
        target=_heartbeat_loop,
        args=(WRAP, STDOUT, LOG, err_log, started, stop_hb),
        daemon=True,
    )
    hb.start()

    def _record_child(pid: int) -> None:
        global _child_pid
        _child_pid = pid
        ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
        line = f"{ts} child_started pid={pid} pgid={pid}\n"
        with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
            wf.write(line)
            tf.write(line)
        CHILD_META.write_text(
            json.dumps(
                {
                    "schema_version": 1,
                    "not_an_oracle": True,
                    "kind": "first-realization-child-pgid",
                    "child_pid": pid,
                    "child_pgid": pid,
                    "supervisor_pid": os.getpid(),
                    "started_utc": started_utc,
                    "reattach_policy": "never_second_nix_attempt; reattach_supervise.py <pgid> only",
                    "drv": DRV,
                    "expected_out": EXPECTED_OUT,
                },
                indent=2,
            )
            + "\n",
            encoding="utf-8",
        )

    try:
        result = run_supervised(
            argv=ARGV,
            cwd=str(ROOT),
            env=_sanitized_env(),
            stdout_path=LOG,
            stderr_path=err_log,
            wall_seconds=WALL,
            no_output_seconds=NO_OUTPUT,
            max_processes=MAX_NPROC,
            max_log_bytes=MAX_LOG_BYTES,
            poll_seconds=POLL_SECONDS,
            on_child_started=_record_child,
        )
    finally:
        stop_hb.set()
        hb.join(timeout=2)
        if _child_pid is not None:
            wait_process_group_gone(_child_pid, timeout=5)

    verdict = evaluate_success(result.exit_code, result.stop_reason)
    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    report_exit = 0 if verdict["success"] else (result.exit_code if result.exit_code not in (None, 0) else 1)
    footer = (
        f"{ts} done exit={report_exit} nix_exit={result.exit_code} "
        f"stop={result.stop_reason} success={verdict['success']} "
        f"wall={result.wall_seconds:.1f}s log_bytes={result.log_bytes} "
        f"peak_nproc={result.max_processes} child_pid={result.child_pid} "
        f"supervisor_pid={os.getpid()} out={verdict['out_link_target']} "
        f"path_info_ok={verdict['path_info_ok']} bin_ghc_ok={verdict['bin_ghc_ok']} "
        f"incomplete_residue={verdict['incomplete_residue']}\n"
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
                "wall_seconds": result.wall_seconds,
                "child_pid": result.child_pid,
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
