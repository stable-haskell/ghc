#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Silent-on-success / high-context-on-failure command wrapper (Lane 109).

Wraps any build/test command: captures stdout+stderr to a full log file,
emits only a minimal ``.`` liveness heartbeat while running, stays silent
on success (one summary line), and emits a structured high-context failure
packet on non-zero exit.

Usage::

    quiet_runner.py [--heartbeat-secs 10] [--no-heartbeat]
                    [--show-warnings] [--tail-lines 80]
                    [--log-dir DIR] [--label NAME] -- <cmd> [args ...]

Exit status: the wrapped command's exit code (``2`` for wrapper misuse,
``127`` when the command cannot be spawned). The single success summary
goes to stdout; heartbeat dots and the failure packet go to stderr so a
successful run keeps stdout to exactly one line.
"""

from __future__ import annotations

import argparse
import itertools
import os
import re
import shlex
import subprocess
import sys
import threading
import time
from collections import deque
from pathlib import Path

DEFAULT_HEARTBEAT_SECS = 10.0
DEFAULT_TAIL_LINES = 80
DEFAULT_LOG_DIR = "/tmp/jvm-ghc-events/quiet-logs"
LOG_DIR_ENV = "JVM_GHC_QUIET_LOGS"
# Hard byte ceiling per stream tail inside the failure packet so a chatty
# failing command can never flood logs/context/memory.
MAX_TAIL_BYTES = 65536

# Note [B3 quiet-runner hoisted scans]: WARNING_RE, _SECRET_RE,
# _SANITIZE_RE, and _ENV_EXACT_SET are compiled/built once at import so the
# per-line warning scan, per-key env allowlist check, and label sanitizer are
# all O(1) per item with no repeated re.compile or tuple membership rescan.
WARNING_RE = re.compile(r"(?i)\b(warning|error|exception|traceback|failed?)\b")

# Env allowlist for the failure packet. Secret-like keys are never shown.
_ENV_EXACT = ("PATH", "JAVA_HOME", "CI", "TMPDIR", "HOME", "LANG")
_ENV_EXACT_SET = frozenset(_ENV_EXACT)
_ENV_PREFIXES = ("JVM_GHC_", "GHC_", "JAVA_", "GITHUB_", "RUNNER_")
_SECRET_RE = re.compile(r"(?i)(secret|token|passwd|password|auth|cookie|key)")
_SANITIZE_RE = re.compile(r"[^A-Za-z0-9._-]+")


def _default_log_dir() -> str:
    return os.environ.get(LOG_DIR_ENV, DEFAULT_LOG_DIR)


def build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(
        description="Silent-on-success command wrapper with "
                    "high-context failure packets.")
    p.add_argument("--heartbeat-secs", type=float,
                   default=DEFAULT_HEARTBEAT_SECS,
                   help="liveness '.' interval in seconds "
                        f"(default {DEFAULT_HEARTBEAT_SECS})")
    p.add_argument("--no-heartbeat", action="store_true",
                   help="suppress the periodic '.' liveness output")
    p.add_argument("--show-warnings", action="store_true",
                   help="on success, also print captured warning/error lines")
    p.add_argument("--tail-lines", type=int, default=DEFAULT_TAIL_LINES,
                   help="per-stream tail lines in the failure packet "
                        f"(default {DEFAULT_TAIL_LINES})")
    p.add_argument("--log-dir", default=None,
                   help=f"full-log directory (default ${LOG_DIR_ENV} or "
                        f"{DEFAULT_LOG_DIR})")
    p.add_argument("--label", default=None,
                   help="short run label used in summaries and log names")
    p.add_argument("command", nargs=argparse.REMAINDER,
                   help="command to run (prefix with -- to separate)")
    return p


def _fail_usage(msg: str) -> int:
    print(f"quiet_runner: {msg}", file=sys.stderr)
    return 2


def _sanitize_label(label: str) -> str:
    return _SANITIZE_RE.sub("_", label)[:60] or "run"


def relevant_env() -> dict[str, str]:
    """Allowlisted, secret-scrubbed, value-truncated environment subset."""
    # Note [B3 quiet-runner env single pass]: one os.environ scan; exact-name
    # membership is O(1) via _ENV_EXACT_SET and prefix matching stays a single
    # C-level tuple startswith per key.
    out: dict[str, str] = {}
    for key, val in os.environ.items():
        if _SECRET_RE.search(key):
            continue
        if key in _ENV_EXACT_SET or key.startswith(_ENV_PREFIXES):
            out[key] = val[:300]
    return out


def _tail_text(lines: deque[str], max_lines: int) -> str:
    buf = "".join(list(lines)[-max(0, max_lines):])
    if len(buf.encode("utf-8", "replace")) > MAX_TAIL_BYTES:
        raw = buf.encode("utf-8", "replace")[-MAX_TAIL_BYTES:]
        buf = raw.decode("utf-8", "replace")
    return buf


def _pump(stream, store: deque[str], fh, lock: threading.Lock) -> None:
    try:
        for line in iter(stream.readline, ""):
            store.append(line)
            with lock:
                fh.write(line)
    except (OSError, ValueError):
        pass
    finally:
        try:
            stream.close()
        except (OSError, ValueError):
            pass


def run_quiet(cmd: list[str], *, label: str, heartbeat_secs: float,
              no_heartbeat: bool, show_warnings: bool, tail_lines: int,
              log_dir: str,
              out: object = sys.stdout,
              err: object = sys.stderr) -> int:
    """Execute *cmd* quietly; return its exit code. Testable entry point."""
    disp_label = label or " ".join(cmd[:2]) or "run"
    start = time.monotonic()
    cwd = os.getcwd()
    Path(log_dir).mkdir(parents=True, exist_ok=True)
    stamp = time.strftime("%Y%m%d-%H%M%S")
    log_path = str(Path(log_dir) /
                   f"{stamp}-{_sanitize_label(disp_label)}-{os.getpid()}.log")
    try:
        proc = subprocess.Popen(
            cmd, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, errors="replace", bufsize=1)
    except (OSError, ValueError) as exc:
        elapsed = time.monotonic() - start
        print(f"quiet-runner: FAIL [{disp_label}]", file=err)
        print(f"  command: {shlex.join(cmd)}", file=err)
        print(f"  cwd: {cwd}", file=err)
        print(f"  exit: 127 (spawn failed: {exc})", file=err)
        print(f"  elapsed: {elapsed:.1f}s", file=err)
        return 127
    assert proc.stdout is not None and proc.stderr is not None
    out_lines: deque[str] = deque()
    err_lines: deque[str] = deque()
    lock = threading.Lock()
    try:
        fh = open(log_path, "w", encoding="utf-8", errors="replace")
    except OSError:
        fh = None
    stop = threading.Event()

    def heartbeat() -> None:
        while not stop.wait(heartbeat_secs):
            try:
                print(".", end="", file=err, flush=True)
            except (OSError, ValueError):
                return

    hb: threading.Thread | None = None
    if not no_heartbeat and heartbeat_secs > 0:
        hb = threading.Thread(target=heartbeat, daemon=True)
        hb.start()
    if fh is not None:
        t_out = threading.Thread(target=_pump,
                                 args=(proc.stdout, out_lines, fh, lock),
                                 daemon=True)
        t_err = threading.Thread(target=_pump,
                                 args=(proc.stderr, err_lines, fh, lock),
                                 daemon=True)
        t_out.start()
        t_err.start()
        rc = proc.wait()
        t_out.join()
        t_err.join()
        try:
            fh.close()
        except OSError:
            pass
    else:  # log file unwritable: bounded in-memory capture still applies
        try:
            _, _ = proc.communicate()
        except (OSError, ValueError):
            pass
        rc = proc.returncode if proc.returncode is not None else 127
    stop.set()
    if hb is not None:
        hb.join()
    elapsed = time.monotonic() - start
    if rc == 0:
        warned: list[str] = []
        if show_warnings:
            # Note [B3 quiet-runner warning scan]: chain both deques in one
            # pass (stderr then stdout, as before) instead of building a
            # concatenated list copy; the pump threads already joined above.
            for line in itertools.chain(err_lines, out_lines):
                if WARNING_RE.search(line):
                    warned.append(line)
            warned = warned[-max(0, tail_lines):]
            for line in warned:
                try:
                    out.write(line if line.endswith("\n") else line + "\n")
                except (OSError, ValueError):
                    pass
        extra = f" warnings={len(warned)}" if show_warnings else ""
        print(f"quiet-runner: ok [{disp_label}] exit=0 "
              f"elapsed={elapsed:.1f}s{extra}", file=out, flush=True)
        return 0
    print(f"quiet-runner: FAIL [{disp_label}]", file=err)
    print(f"  command: {shlex.join(cmd)}", file=err)
    print(f"  cwd: {cwd}", file=err)
    print(f"  exit: {rc}", file=err)
    print(f"  elapsed: {elapsed:.1f}s", file=err)
    # Note [B3 quiet-runner env snapshot]: relevant_env() is O(environ) per
    # call, so snapshot once and reuse for both the sort and the values;
    # calling it per key would rescan the environment for every key (O(N^2)).
    env_snapshot = relevant_env()
    for key in sorted(env_snapshot):
        print(f"  env: {key}={env_snapshot[key]}", file=err)
    print(f"  log: {log_path}", file=err)
    print(f"  --- stdout (last {tail_lines} lines) ---", file=err)
    try:
        err.write(_tail_text(out_lines, tail_lines))
        if out_lines:
            err.write("\n" if not str(out_lines[-1]).endswith("\n") else "")
    except (OSError, ValueError, IndexError):
        pass
    print(f"  --- stderr (last {tail_lines} lines) ---", file=err)
    try:
        err.write(_tail_text(err_lines, tail_lines))
        if err_lines:
            err.write("\n" if not str(err_lines[-1]).endswith("\n") else "")
    except (OSError, ValueError, IndexError):
        pass
    try:
        err.flush()
    except (OSError, ValueError):
        pass
    return rc


def main(argv: list[str] | None = None) -> int:
    args = build_parser().parse_args(argv)
    cmd = list(args.command)
    if cmd and cmd[0] == "--":
        cmd = cmd[1:]
    if not cmd:
        return _fail_usage("refusing empty command; "
                           "usage: quiet_runner.py [opts] -- <cmd> [args ...]")
    if not (args.heartbeat_secs > 0):
        return _fail_usage(f"invalid --heartbeat-secs "
                           f"{args.heartbeat_secs!r}; want a positive number")
    if args.tail_lines < 0:
        return _fail_usage(f"invalid --tail-lines {args.tail_lines!r}; "
                           "want >= 0")
    return run_quiet(
        cmd,
        label=args.label or " ".join(cmd[:2]),
        heartbeat_secs=float(args.heartbeat_secs),
        no_heartbeat=bool(args.no_heartbeat),
        show_warnings=bool(args.show_warnings),
        tail_lines=int(args.tail_lines),
        log_dir=args.log_dir or _default_log_dir())


if __name__ == "__main__":
    raise SystemExit(main())
