#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Serial wall-capped make check/ready harness with numeric terminal markers.

Rejects the defective ``rg -n`` + ``cut -d: -f2`` pattern that produced literal
``check_exit=CHECK_EXIT`` / ``ready_exit=READY_EXIT`` sidecars. Exit codes are
taken from the child process returncode and written as decimal digits only.
"""
from __future__ import annotations

import argparse
import datetime as dt
import os
import re
import signal
import subprocess
import sys
import time
from pathlib import Path

EXIT_LINE_RE = re.compile(r"^(CHECK_EXIT|READY_EXIT|EXIT):(\d+)$")
MARKER_RE = re.compile(
    r"^TERMINAL_MARKER (check_exit|ready_exit|exit)=(\d+) "
    r"log=(.+) utc=(\d{8}T\d{6}Z)$"
)
# Precompiled once: the former per-call `re.search` for the literal-token
# defect probe (never accept CHECK_EXIT / READY_EXIT as exit values).
_LITERAL_EXIT_TOKEN_RE = re.compile(r"=(CHECK_EXIT|READY_EXIT|EXIT)\b")


class SerialGateHarnessError(ValueError):
    pass


def utc_stamp() -> str:
    return dt.datetime.now(dt.timezone.utc).strftime("%Y%m%dT%H%M%SZ")


def exit_line_key(gate: str) -> str:
    if gate == "check":
        return "CHECK_EXIT"
    if gate == "ready":
        return "READY_EXIT"
    if gate == "exit":
        return "EXIT"
    raise SerialGateHarnessError(f"unsupported gate {gate!r}")


def status_line_prefix(gate: str) -> str | None:
    if gate == "check":
        return "CHECK"
    if gate == "ready":
        return "READY"
    return None


def parse_numeric_exit_lines(text: str, key: str) -> list[int]:
    """Return every ``{key}:<digits>`` line value for *key* (e.g. CHECK_EXIT)."""
    values: list[int] = []
    for line in text.splitlines():
        match = EXIT_LINE_RE.match(line.rstrip("\n"))
        if match is None:
            continue
        if match.group(1) != key:
            continue
        values.append(int(match.group(2)))
    return values


def parse_terminal_marker(text: str) -> tuple[str, int, str, str]:
    # One-pass non-empty-line count: identical error text, no throwaway list.
    kept = 0
    single = ""
    for ln in text.splitlines():
        if ln.strip():
            kept += 1
            single = ln
    if kept != 1:
        raise SerialGateHarnessError(
            f"marker must contain exactly one non-empty line, got {kept}"
        )
    match = MARKER_RE.match(single)
    if match is None:
        raise SerialGateHarnessError(
            "marker must be TERMINAL_MARKER <kind>_exit=<digits> log=... utc=..."
        )
    kind, exit_s, log_path, stamp = match.groups()
    return kind, int(exit_s), log_path, stamp


def format_terminal_marker(
    *,
    gate: str,
    exit_code: int,
    log_path: Path,
    stamp: str,
) -> str:
    if not isinstance(exit_code, int) or exit_code < 0:
        raise SerialGateHarnessError("exit_code must be a non-negative int")
    kind = {"check": "check_exit", "ready": "ready_exit", "exit": "exit"}[gate]
    return f"TERMINAL_MARKER {kind}={exit_code} log={log_path} utc={stamp}"


def assert_log_and_marker_numeric(
    *,
    gate: str,
    log_text: str,
    marker_text: str,
    expected_exit: int | None = None,
) -> int:
    """Require exactly one numeric exit line and one matching marker exit."""
    key = exit_line_key(gate)
    exits = parse_numeric_exit_lines(log_text, key)
    if len(exits) != 1:
        raise SerialGateHarnessError(
            f"log must contain exactly one {key}:<digits> line, "
            f"got {len(exits)}: {exits!r}"
        )
    kind, marker_exit, _log, _utc = parse_terminal_marker(marker_text)
    expected_kind = {
        "check": "check_exit",
        "ready": "ready_exit",
        "exit": "exit",
    }[gate]
    if kind != expected_kind:
        raise SerialGateHarnessError(
            f"marker kind {kind!r} does not match gate {gate!r}"
        )
    if marker_exit != exits[0]:
        raise SerialGateHarnessError(
            f"marker exit={marker_exit} does not match log {key}:{exits[0]}"
        )
    if expected_exit is not None and marker_exit != expected_exit:
        raise SerialGateHarnessError(
            f"expected exit {expected_exit}, got {marker_exit}"
        )
    # Literal-token defect: never accept CHECK_EXIT / READY_EXIT as exit values.
    if _LITERAL_EXIT_TOKEN_RE.search(marker_text):
        raise SerialGateHarnessError(
            "marker embeds literal EXIT token instead of numeric exit"
        )
    return marker_exit


def run_wall_capped(
    argv: list[str],
    *,
    cwd: Path,
    wall_seconds: int,
    env: dict[str, str] | None = None,
) -> tuple[int, bytes]:
    """Run *argv* under a wall cap; return (exit_code, combined stdout/stderr)."""
    if wall_seconds <= 0:
        raise SerialGateHarnessError("wall_seconds must be positive")
    started = time.monotonic()
    proc = subprocess.Popen(
        argv,
        cwd=str(cwd),
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        env=env,
        start_new_session=True,
    )
    assert proc.stdout is not None
    chunks: list[bytes] = []
    timed_out = False
    try:
        while True:
            if time.monotonic() - started >= wall_seconds:
                timed_out = True
                break
            line = proc.stdout.readline()
            if line:
                chunks.append(line)
                continue
            if proc.poll() is not None:
                rest = proc.stdout.read()
                if rest:
                    chunks.append(rest)
                break
            time.sleep(0.05)
    finally:
        if timed_out and proc.poll() is None:
            try:
                os.killpg(proc.pid, signal.SIGTERM)
            except ProcessLookupError:
                pass
            try:
                proc.wait(timeout=15)
            except subprocess.TimeoutExpired:
                try:
                    os.killpg(proc.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                proc.wait(timeout=15)
        if proc.stdout is not None and not proc.stdout.closed:
            proc.stdout.close()
    code = proc.returncode
    if timed_out:
        chunks.append(
            f"\nHARNESS_WALL_TIMEOUT wall_seconds={wall_seconds}\n".encode("utf-8")
        )
        if code is None or code == 0:
            code = 124
    if code is None:
        code = 1
    return int(code), b"".join(chunks)


def write_gate_capture(
    *,
    gate: str,
    argv: list[str],
    log_path: Path,
    marker_path: Path,
    cwd: Path,
    wall_seconds: int,
    stamp: str | None = None,
    append_status_line: bool = True,
) -> int:
    """Run *argv*, write log + numeric marker; return child exit code."""
    if log_path.exists() or marker_path.exists():
        raise SerialGateHarnessError(
            f"refusing to overwrite existing paths: {log_path} / {marker_path}"
        )
    stamp = stamp or utc_stamp()
    log_path = log_path.resolve()
    marker_path = marker_path.resolve()
    key = exit_line_key(gate)
    exit_code, output = run_wall_capped(
        argv, cwd=cwd, wall_seconds=wall_seconds
    )
    body = output
    if not body.endswith(b"\n") and body:
        body += b"\n"
    body += f"{key}:{exit_code}\n".encode("utf-8")
    status = status_line_prefix(gate)
    if append_status_line and status is not None:
        body += f"{status}:{exit_code}\n".encode("utf-8")
    log_path.write_bytes(body)
    marker = format_terminal_marker(
        gate=gate,
        exit_code=exit_code,
        log_path=log_path,
        stamp=stamp,
    )
    marker_path.write_text(marker + "\n", encoding="utf-8")
    assert_log_and_marker_numeric(
        gate=gate,
        log_text=log_path.read_text(encoding="utf-8", errors="replace"),
        marker_text=marker_path.read_text(encoding="utf-8"),
        expected_exit=exit_code,
    )
    return exit_code


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--gate",
        choices=("check", "ready", "exit"),
        required=True,
        help="Marker/log prefix family (check→CHECK_EXIT, ready→READY_EXIT)",
    )
    parser.add_argument("--log", type=Path, required=True)
    parser.add_argument("--marker", type=Path, required=True)
    parser.add_argument("--cwd", type=Path, default=Path.cwd())
    parser.add_argument("--wall-seconds", type=int, required=True)
    parser.add_argument(
        "--stamp",
        default=None,
        help="UTC stamp YYYYMMDDTHHMMSSZ (default: now)",
    )
    parser.add_argument(
        "--no-status-line",
        action="store_true",
        help="Do not append CHECK:N / READY:N after EXIT line",
    )
    parser.add_argument("cmd", nargs=argparse.REMAINDER, help="Command after --")
    args = parser.parse_args(argv)
    cmd = list(args.cmd)
    if cmd and cmd[0] == "--":
        cmd = cmd[1:]
    if not cmd:
        parser.error("command is required after --")
    try:
        code = write_gate_capture(
            gate=args.gate,
            argv=cmd,
            log_path=args.log.resolve(),
            marker_path=args.marker.resolve(),
            cwd=args.cwd.resolve(),
            wall_seconds=args.wall_seconds,
            stamp=args.stamp,
            append_status_line=not args.no_status_line,
        )
    except SerialGateHarnessError as exc:
        print(f"serial-gate-harness: {exc}", file=sys.stderr)
        return 2
    return code


if __name__ == "__main__":
    raise SystemExit(main())
