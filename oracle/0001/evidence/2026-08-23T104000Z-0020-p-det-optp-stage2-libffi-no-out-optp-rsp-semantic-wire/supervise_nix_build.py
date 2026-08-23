#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Supervise libffi no_out_optp rsp semantic wire. Wall 14400s; no-output 1200s."""
from __future__ import annotations

import os
import signal
import subprocess
import sys
import time
from pathlib import Path

ROOT = Path(__file__).resolve().parents[4]
EV = Path(__file__).resolve().parent
LOG = EV / "nix-build.log"
WRAP = EV / "wrapper.log"
STDOUT = EV / "supervise.stdout"
GATE = EV / "AUTHORIZED"
OUT_LINK = ROOT / ".cache/native-ghc-pdet-optp-libffi-no-out-optp-rsp-semantic-wire"
WALL = 14400
NO_OUTPUT = 1200
MAX_NPROC = 24
MAX_LOG_BYTES = 2 * 1024 * 1024 * 1024
ARGV = [
    "nix",
    "build",
    ".#native-ghc",
    "-L",
    "--max-jobs",
    "1",
    "--cores",
    "4",
    "--offline",
    "--out-link",
    str(OUT_LINK),
]


def rss_and_nproc(pid: int) -> tuple[int, int]:
    rss = 0
    nproc = 0
    try:
        out = subprocess.check_output(
            ["ps", "-o", "pid=,rss=", "-g", str(os.getpgid(pid))], text=True
        )
    except (subprocess.CalledProcessError, ProcessLookupError, OSError):
        return 0, 0
    for line in out.splitlines():
        parts = line.split()
        if len(parts) != 2:
            continue
        nproc += 1
        try:
            rss += int(parts[1]) * 1024
        except ValueError:
            pass
    return rss, nproc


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


def main() -> int:
    if not GATE.is_file():
        print(
            "LIBFFI-NO-OUT-OPTP-RSP-SEMANTIC-WIRE: supervise refused (no AUTHORIZED)",
            file=sys.stderr,
        )
        return 2
    EV.mkdir(parents=True, exist_ok=True)
    start = time.monotonic()
    started = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
    with LOG.open("wb") as log, WRAP.open("w", encoding="utf-8") as wrap, STDOUT.open(
        "w", encoding="utf-8"
    ) as tee:
        proc = subprocess.Popen(
            ARGV,
            cwd=str(ROOT),
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            start_new_session=True,
        )
        assert proc.stdout is not None
        header = (
            f"{started} started pid={proc.pid} pgid={proc.pid} wall={WALL}s "
            f"no_output={NO_OUTPUT}s max_nproc={MAX_NPROC} max_log_bytes={MAX_LOG_BYTES} "
            f"network=offline argv={' '.join(ARGV)}\n"
        )
        wrap.write(header)
        tee.write(header)
        wrap.flush()
        tee.flush()
        last_out = start
        last_beat = start
        peak_rss = 0
        peak_nproc = 0
        log_bytes = 0
        stop = None
        try:
            while True:
                line = proc.stdout.readline()
                now = time.monotonic()
                if line:
                    sys.stdout.buffer.write(line)
                    sys.stdout.buffer.flush()
                    log.write(line)
                    log.flush()
                    text = line.decode("utf-8", errors="replace")
                    tee.write(text)
                    tee.flush()
                    log_bytes += len(line)
                    last_out = now
                    if log_bytes > MAX_LOG_BYTES:
                        stop = "log_cap"
                        killpg(proc.pid)
                        break
                elif proc.poll() is not None:
                    break
                silent = now - last_out
                if now - start > WALL:
                    stop = "wall"
                    killpg(proc.pid)
                    break
                if silent > NO_OUTPUT:
                    stop = "no_output"
                    killpg(proc.pid)
                    break
                if now - last_beat >= 60:
                    rss, nproc = rss_and_nproc(proc.pid)
                    peak_rss = max(peak_rss, rss)
                    peak_nproc = max(peak_nproc, nproc)
                    ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
                    beat = (
                        f"{ts} heartbeat wall={int(now - start)}s silent={int(silent)}s "
                        f"log_bytes={log_bytes} rss={rss} nproc={nproc} peak_rss={peak_rss} "
                        f"peak_nproc={peak_nproc}\n"
                    )
                    wrap.write(beat)
                    tee.write(beat)
                    wrap.flush()
                    tee.flush()
                    if nproc > MAX_NPROC:
                        stop = "process_cap"
                        killpg(proc.pid)
                        break
                    last_beat = now
                if not line:
                    time.sleep(0.2)
        finally:
            if proc.poll() is None:
                killpg(proc.pid)
        rc = proc.wait()
        wall = time.monotonic() - start
        rss, nproc = rss_and_nproc(proc.pid)
        peak_rss = max(peak_rss, rss)
        peak_nproc = max(peak_nproc, nproc)
        ts = time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime())
        footer = (
            f"{ts} done exit={rc} stop={stop} wall={wall:.1f}s peak_rss={peak_rss} "
            f"peak_nproc={peak_nproc}\n"
        )
        wrap.write(footer)
        tee.write(footer)
        wrap.flush()
        tee.flush()
        print(
            f"supervise: exit={rc} stop={stop} wall={wall:.1f}s log_bytes={log_bytes} "
            f"peak_rss={peak_rss} peak_nproc={peak_nproc}",
            flush=True,
        )
        return rc if stop is None else 124


if __name__ == "__main__":
    raise SystemExit(main())
