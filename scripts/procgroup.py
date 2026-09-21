# SPDX-License-Identifier: Apache-2.0
"""Run a command with a wall-clock timeout that ends its whole process group.

`subprocess.run(timeout=...)` kills only the direct child. A timed-out
frontend or `ghc --make` leaves its `clang` and assembler grandchildren
running (periodic review at c6d5c74d, finding L6). `run` starts the child in
a new session and, on timeout, kills that session's process group before
raising `subprocess.TimeoutExpired`, as `subprocess.run` does.

Post-kill drain is bounded (IN-3): a ``setsid`` grandchild that still holds the
pipe cannot hang the caller forever, and captured output is capped.
"""
from __future__ import annotations

import os
import signal
import subprocess

# Seconds allowed for the post-kill drain. Distinct from the caller's timeout.
CLEANUP_TIMEOUT = 2.0
# Bytes retained per stream after a timeout (SECURITY-AND-SUPPLY-CHAIN §5).
MAX_CAPTURE_BYTES = 16 * 1024 * 1024


def _clip(data, *, text: bool):
    if data is None:
        return None
    if isinstance(data, bytes):
        chunk = data if len(data) <= MAX_CAPTURE_BYTES else data[:MAX_CAPTURE_BYTES]
        return chunk.decode("utf-8", errors="replace") if text else chunk
    if not text:
        raw = data.encode("utf-8", errors="replace")
        if len(raw) <= MAX_CAPTURE_BYTES:
            return raw
        return raw[:MAX_CAPTURE_BYTES]
    if len(data.encode("utf-8", errors="replace")) <= MAX_CAPTURE_BYTES:
        return data
    raw = data.encode("utf-8", errors="replace")[:MAX_CAPTURE_BYTES]
    return raw.decode("utf-8", errors="replace")


def run(argv, *, timeout, cwd=None, env=None, text=True, capture_output=True):
    """Like `subprocess.run(argv, capture_output=..., text=..., timeout=...)`."""
    pipe = subprocess.PIPE if capture_output else None
    with subprocess.Popen(
        argv, cwd=cwd, env=env, text=text, stdout=pipe, stderr=pipe, start_new_session=True
    ) as proc:
        try:
            out, err = proc.communicate(timeout=timeout)
        except subprocess.TimeoutExpired as exc:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            out = exc.output
            err = exc.stderr
            try:
                drained_out, drained_err = proc.communicate(timeout=CLEANUP_TIMEOUT)
                if drained_out is not None:
                    out = drained_out
                if drained_err is not None:
                    err = drained_err
            except subprocess.TimeoutExpired as cleanup:
                for stream in (proc.stdout, proc.stderr):
                    if stream is not None:
                        try:
                            stream.close()
                        except OSError:
                            pass
                try:
                    proc.wait(timeout=CLEANUP_TIMEOUT)
                except subprocess.TimeoutExpired:
                    pass
                if cleanup.stdout is not None:
                    out = cleanup.stdout
                if cleanup.stderr is not None:
                    err = cleanup.stderr
            raise subprocess.TimeoutExpired(
                exc.cmd,
                exc.timeout,
                output=_clip(out, text=text),
                stderr=_clip(err, text=text),
            ) from None
        return subprocess.CompletedProcess(
            argv, proc.returncode, _clip(out, text=text), _clip(err, text=text)
        )
