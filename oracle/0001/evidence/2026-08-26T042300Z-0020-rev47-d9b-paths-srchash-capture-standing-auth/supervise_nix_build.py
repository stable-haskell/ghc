#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervise D9b paths-srchash capture instrumented realization (042300Z).

Standing-operator-authorized (AGENTS.md rule 14 + explicit D9b launch).
Instrumented native-ghc-d9b-capture only. NOT wire 20. NOT check-rebuild retry.
NOT native-ghc semantic fix. No --rebuild.
"""
from __future__ import annotations

import os
import signal
import sys
import threading
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
PRIOR = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T035000Z-0020-rev47-d9b-paths-srchash-capture-design-adversarial-review"
)
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import (
    run_supervised,
    terminate_process_group,
    wait_process_group_gone,
)

LOG = EV / "nix-build.log"
WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
PID_FILE = EV / "supervise.pid"
GATE = EV / "AUTHORIZED"
OUT_LINK = ROOT / ".cache/native-ghc-standing-auth-rev47-d9b-capture"
DRV = "/nix/store/c6x86xrqcx6f5sdcdcwyzcmk8phsy82i-ghc-jvm-native-oracle-9.14.drv"
WALL = 14400
NO_OUTPUT = 3600
MAX_NPROC = 24
MAX_LOG_BYTES = 2 * 1024 * 1024 * 1024
POLL_SECONDS = 0.2
ARGV = [
    "nix-build",
    DRV,
    "--max-jobs",
    "1",
    "--cores",
    "4",
    "--option",
    "substitute",
    "false",
    "-o",
    str(OUT_LINK),
]

_STRIP_ENV_KEYS = frozenset(
    {
        "ANTHROPIC_API_KEY",
        "OPENAI_API_KEY",
        "SSH_AUTH_SOCK",
        "SSH_AGENT_PID",
        "GITHUB_TOKEN",
        "GH_TOKEN",
        "NPM_TOKEN",
        "NIX_CONFIG",
    }
)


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


_child_pid: int | None = None


def _on_signal(signum: int, _frame: object) -> None:
    global _child_pid
    if _child_pid is not None:
        terminate_process_group(_child_pid)
        wait_process_group_gone(_child_pid)
    raise SystemExit(128 + signum)


def _heartbeat_loop(wrap, tee, log_path, err_path, started, stop):
    last_output = started
    last_log_bytes = 0
    while not stop.wait(60):
        now = time.monotonic()
        try:
            log_bytes = (log_path.stat().st_size if log_path.is_file() else 0) + (
                err_path.stat().st_size if err_path.is_file() else 0
            )
        except OSError:
            log_bytes = 0
        if log_bytes > last_log_bytes:
            last_output = now
            last_log_bytes = log_bytes
        ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
        beat = (
            f"{ts} heartbeat wall={int(now - started)}s "
            f"silent_since_output={int(now - last_output)}s "
            f"log_bytes={log_bytes} supervisor_pid={os.getpid()} child_pid={_child_pid}\n"
        )
        with wrap.open("a", encoding="utf-8") as wf, tee.open("a", encoding="utf-8") as tf:
            wf.write(beat)
            tf.write(beat)


def main() -> int:
    global _child_pid
    if not GATE.is_file():
        print(
            "D9B-CAPTURE: supervise refused (no AUTHORIZED)",
            file=sys.stderr,
        )
        return 2
    EV.mkdir(parents=True, exist_ok=True)
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    signal.signal(signal.SIGTERM, _on_signal)
    signal.signal(signal.SIGINT, _on_signal)
    started = time.monotonic()
    header = (
        f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
        f"rev47-d9b-paths-srchash-capture-standing-auth "
        f"supervisor_pid={os.getpid()} wall={WALL}s no_output={NO_OUTPUT}s "
        f"prior_evidence={PRIOR.name} parent_commit=496fb0e integration=87b01a6 "
        f"helper=799e680d label=d9b_instrumented_realization not_wire_20=true "
        f"not_check_rebuild=true not_semantic_fix=true pathsSrcHashCaptureBuild=true "
        f"launch=foreground_cursor_task network=offline_substitute_false "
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

    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    footer = (
        f"{ts} done exit={result.exit_code} stop={result.stop_reason} "
        f"wall={result.wall_seconds:.1f}s log_bytes={result.log_bytes} "
        f"peak_nproc={result.max_processes} child_pid={result.child_pid} "
        f"supervisor_pid={os.getpid()}\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(footer)
        tf.write(footer)
    return result.exit_code if result.exit_code is not None else 1


if __name__ == "__main__":
    raise SystemExit(main())
