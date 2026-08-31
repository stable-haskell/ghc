#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervise C3 FS1 leading-dash same-drv nix-build --check (durable; no --rebuild).

Classification (strict):
  - exit 0 → MATCH (does NOT authorize AC6)
  - non-zero with check-mismatch signatures → MISMATCH (preserve scratch)
  - other non-zero → CHECK_FAILED / BUILD_FAILED
"""
from __future__ import annotations

import json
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
OUTCOME = EV / "outcome.json"
CHILD_META = EV / "child-pgid.json"
GATE = EV / "AUTHORIZED"
BASELINE = Path("/nix/store/6zcyg977wp2g2rqlvni597wsssl3s0i9-ghc-jvm-native-oracle-9.14")
DRV = "/nix/store/lpz9ppivz7af4k0gc0rvmw6awmsmjisn-ghc-jvm-native-oracle-9.14.drv"
OUT_LINK = ROOT / (
    ".cache/native-ghc-standing-auth-rev49-c3-fs1-leading-dash-same-drv-check"
)
WALL = 14400
NO_OUTPUT = 3600
MAX_NPROC = 256
MAX_LOG_BYTES = 2 * 1024 * 1024 * 1024
POLL_SECONDS = 0.2
ARGV = [
    "nix-build",
    DRV,
    "--check",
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

_STRIP_ENV_KEYS = frozenset({
    "ANTHROPIC_API_KEY", "OPENAI_API_KEY", "SSH_AUTH_SOCK", "SSH_AGENT_PID",
    "GITHUB_TOKEN", "GH_TOKEN", "NPM_TOKEN", "NIX_CONFIG",
})

_MISMATCH_MARKERS = (
    "error: some outputs of",
    "differ from the previously built ones",
    "check mismatch",
    "output path",
    "differs from",
    "hash mismatch",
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


def classify(exit_code: int | None, stop_reason: str | None, err_text: str, out_text: str) -> dict:
    combined = (err_text or "") + "\n" + (out_text or "")
    lower = combined.lower()
    mismatch_hit = any(m.lower() in lower for m in _MISMATCH_MARKERS) or (
        "error: check of the following" in lower
        or "were not identical" in lower
        or "derivation.*produced different result" in lower
    )
    # Also classic nix-build --check phrasing
    if "produced different result" in lower or "outputs differ" in lower:
        mismatch_hit = True
    if exit_code == 0 and (stop_reason in (None, "completed") or stop_reason == ""):
        verdict = "MATCH"
    elif mismatch_hit:
        verdict = "MISMATCH"
    elif stop_reason in ("wall_timeout", "timeout", "no-output", "no_output_timeout"):
        verdict = "CHECK_ABORTED"
    elif exit_code not in (None, 0):
        verdict = "CHECK_FAILED"
    else:
        verdict = "CHECK_FAILED"
    check_out = ""
    if OUT_LINK.exists() or OUT_LINK.is_symlink():
        try:
            check_out = str(OUT_LINK.resolve())
        except OSError:
            check_out = str(OUT_LINK)
    return {
        "verdict": verdict,
        "match": verdict == "MATCH",
        "mismatch": verdict == "MISMATCH",
        "nix_exit": exit_code,
        "stop_reason": stop_reason,
        "check_out_link": check_out,
        "baseline_out": str(BASELINE),
        "baseline_exists": BASELINE.is_dir(),
        "ac6": False,
        "match_does_not_authorize_ac6": True,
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
            f"log_bytes={log_bytes} supervisor_pid={os.getpid()} child_pid={_child_pid} "
            f"baseline_exists={BASELINE.is_dir()}\n"
        )
        with wrap.open("a", encoding="utf-8") as wf, tee.open("a", encoding="utf-8") as tf:
            wf.write(beat)
            tf.write(beat)


def _daemonize() -> None:
    if os.environ.get("REV49_C3_CHECK_ALREADY_DAEMON") == "1":
        return
    if os.fork() > 0:
        time.sleep(0.3)
        raise SystemExit(0)
    os.setsid()
    if os.fork() > 0:
        raise SystemExit(0)
    os.environ["REV49_C3_CHECK_ALREADY_DAEMON"] = "1"
    os.chdir(str(ROOT))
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
    if not GATE.is_file():
        print("REV49-C3-FS1-LEAD-CHECK: supervise refused (no AUTHORIZED)", file=sys.stderr)
        return 2
    if "--daemonize" in sys.argv:
        _daemonize()
    if "--rebuild" in ARGV:
        print("REV49-C3-FS1-LEAD-CHECK: refuse --rebuild", file=sys.stderr)
        return 2
    if "--check" not in ARGV:
        print("REV49-C3-FS1-LEAD-CHECK: --check required", file=sys.stderr)
        return 2
    if not BASELINE.is_dir() or not (BASELINE / "bin" / "ghc").exists():
        print("REV49-C3-FS1-LEAD-CHECK: baseline out missing/invalid; refuse", file=sys.stderr)
        return 2
    if not Path(DRV).is_file():
        print(f"REV49-C3-FS1-LEAD-CHECK: drv missing {DRV}", file=sys.stderr)
        return 2
    EV.mkdir(parents=True, exist_ok=True)
    PID_FILE.write_text(str(os.getpid()), encoding="utf-8")
    signal.signal(signal.SIGTERM, _on_signal)
    signal.signal(signal.SIGINT, _on_signal)
    started = time.monotonic()
    started_utc = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    header = (
        f"{started_utc} "
        f"rev49-c3-fs1-leading-dash-same-drv-nix-build-check "
        f"supervisor_pid={os.getpid()} wall={WALL}s no_output={NO_OUTPUT}s "
        f"drv=lpz9ppiv baseline=6zcyg977 head=f940e27 review=032000Z "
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
                    "kind": "same-drv-check-child-pgid",
                    "child_pid": pid,
                    "child_pgid": pid,
                    "supervisor_pid": os.getpid(),
                    "started_utc": started_utc,
                    "drv": DRV,
                    "baseline_out": str(BASELINE),
                    "reattach_policy": "never_second_attempt; reattach only",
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

    err_text = err_log.read_text(errors="replace") if err_log.is_file() else ""
    out_text = LOG.read_text(errors="replace") if LOG.is_file() else ""
    verdict = classify(result.exit_code, result.stop_reason, err_text, out_text)
    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    footer = (
        f"{ts} done exit={result.exit_code} stop={result.stop_reason} "
        f"verdict={verdict['verdict']} wall={result.wall_seconds:.1f}s "
        f"log_bytes={result.log_bytes} peak_nproc={result.max_processes} "
        f"child_pid={result.child_pid} supervisor_pid={os.getpid()} "
        f"check_out={verdict['check_out_link']} "
        f"baseline_exists={BASELINE.is_dir()} ac6=false\n"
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
                "wall_seconds": result.wall_seconds,
                "child_pid": result.child_pid,
                "supervisor_pid": os.getpid(),
                "drv": DRV,
                **verdict,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )
    return result.exit_code if result.exit_code is not None else 1


if __name__ == "__main__":
    raise SystemExit(main())
