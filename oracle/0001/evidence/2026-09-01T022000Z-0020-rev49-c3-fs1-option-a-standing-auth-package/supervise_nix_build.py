#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervise C3 FS1 option-(a) first realization (durable; no --rebuild/--check)."""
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
    run_supervised,
    terminate_process_group,
    wait_process_group_gone,
)

LOG = EV / "nix-build.log"
WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
PID_FILE = EV / "supervise.pid"
GATE = EV / "AUTHORIZED"
DRV = "/nix/store/4hy3njfyiqsi882nn0rw0acf3l81gna6-ghc-jvm-native-oracle-9.14.drv"
OUT_LINK = ROOT / ".cache/native-ghc-standing-auth-rev49-c3-fs1-option-a-first-realization"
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


def main() -> int:
    global _child_pid
    if not GATE.is_file():
        print("REV49-C3-FS1: supervise refused (no AUTHORIZED)", file=sys.stderr)
        return 2
    if "--rebuild" in ARGV or "--check" in ARGV:
        print("REV49-C3-FS1: refuse --rebuild/--check", file=sys.stderr)
        return 2
    if not Path(DRV).is_file():
        print(f"REV49-C3-FS1: drv missing {DRV}", file=sys.stderr)
        return 2
    expected = Path("/nix/store/mvc4kpfz739hfk4n5jzyklgbzrc1p3q6-ghc-jvm-native-oracle-9.14")
    if expected.exists():
        print(f"REV49-C3-FS1: expected out already present {expected}", file=sys.stderr)
        return 2
    EV.mkdir(parents=True, exist_ok=True)
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    signal.signal(signal.SIGTERM, _on_signal)
    signal.signal(signal.SIGINT, _on_signal)
    started = time.monotonic()
    header = (
        f"{time.strftime('%Y-%m-%dT%H:%M:%SZ', time.gmtime())} "
        f"rev49-c3-fs1-option-a-first "
        f"supervisor_pid={os.getpid()} wall={WALL}s no_output={NO_OUTPUT}s "
        f"drv=4hy3njfy locus=C3_fs1_source_argv_option_a head=ebb506b "
        f"network=offline_substitute_false "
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
    out_target = ""
    if OUT_LINK.exists() or OUT_LINK.is_symlink():
        try:
            out_target = str(OUT_LINK.resolve())
        except OSError:
            out_target = str(OUT_LINK)
    footer = (
        f"{ts} done exit={result.exit_code} stop={result.stop_reason} "
        f"wall={result.wall_seconds:.1f}s log_bytes={result.log_bytes} "
        f"peak_nproc={result.max_processes} child_pid={result.child_pid} "
        f"supervisor_pid={os.getpid()} out={out_target}\n"
    )
    with WRAP.open("a", encoding="utf-8") as wf, STDOUT.open("a", encoding="utf-8") as tf:
        wf.write(footer)
        tf.write(footer)
    return result.exit_code if result.exit_code is not None else 1


if __name__ == "__main__":
    raise SystemExit(main())
