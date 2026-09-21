# SPDX-License-Identifier: Apache-2.0
"""Run a command with a wall-clock timeout that ends its whole process group.

`subprocess.run(timeout=...)` kills only the direct child. A timed-out
frontend or `ghc --make` leaves its `clang` and assembler grandchildren
running (periodic review at c6d5c74d, finding L6). `run` starts the child in
a new session and, on timeout, kills that session's process group before
raising `subprocess.TimeoutExpired`, as `subprocess.run` does.

Post-kill drain is bounded (IN-3): a ``setsid`` grandchild that still holds the
pipe cannot hang the caller forever.

Capture integrity (IF-4): output larger than ``MAX_CAPTURE_BYTES`` raises
``CaptureTruncatedError`` on every path (success and timeout). Silent clipping
is prohibited — truncated streams must not compare equal in differentials.
``communicate()`` still buffers the full pipe in memory; the byte cap is an
integrity check, not a hard memory bound.
"""
from __future__ import annotations

import os
import signal
import subprocess

# Seconds allowed for the post-kill drain. Distinct from the caller's timeout.
CLEANUP_TIMEOUT = 2.0
# Maximum accepted captured bytes per stream (integrity check; IF-4).
MAX_CAPTURE_BYTES = 16 * 1024 * 1024


class CaptureTruncatedError(RuntimeError):
    """Raised when a captured stream exceeds ``MAX_CAPTURE_BYTES`` (IF-4)."""

    def __init__(self, stream: str, size: int, limit: int = MAX_CAPTURE_BYTES):
        self.stream = stream
        self.size = size
        self.limit = limit
        super().__init__(
            f"procgroup capture truncated: {stream} has {size} bytes "
            f"(limit {limit}); refusing silent clip"
        )


def _size(data) -> int:
    if data is None:
        return 0
    if isinstance(data, bytes):
        return len(data)
    return len(data.encode("utf-8", errors="replace"))


def _accept(data, *, text: bool, stream: str):
    """Return decoded/raw data or raise ``CaptureTruncatedError`` (never clip)."""
    if data is None:
        return None
    n = _size(data)
    if n > MAX_CAPTURE_BYTES:
        raise CaptureTruncatedError(stream, n)
    if isinstance(data, bytes):
        return data.decode("utf-8", errors="replace") if text else data
    if not text:
        return data.encode("utf-8", errors="replace")
    return data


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
            # Integrity check before packaging TimeoutExpired (IF-4).
            out_ok = _accept(out, text=text, stream="stdout")
            err_ok = _accept(err, text=text, stream="stderr")
            raise subprocess.TimeoutExpired(
                exc.cmd,
                exc.timeout,
                output=out_ok,
                stderr=err_ok,
            ) from None
        return subprocess.CompletedProcess(
            argv,
            proc.returncode,
            _accept(out, text=text, stream="stdout"),
            _accept(err, text=text, stream="stderr"),
        )
