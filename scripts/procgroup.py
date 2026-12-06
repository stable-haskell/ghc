# SPDX-License-Identifier: Apache-2.0
"""Run a command with a wall-clock timeout that ends its whole process group.

`subprocess.run(timeout=...)` kills only the direct child. A timed-out
frontend or `ghc --make` leaves its `clang` and assembler grandchildren
running (periodic review at c6d5c74d, finding L6). `run` starts the child in
a new session and, on timeout, kills that session's process group before
raising `subprocess.TimeoutExpired`, as `subprocess.run` does.

Post-kill drain is bounded (IN-3 / I2-10): a ``setsid`` grandchild that still
holds the pipe cannot hang the caller forever. The direct child is also
reaped with a bounded ``wait``; an unreaped child raises
``ProcessGroupNotReapedError`` rather than blocking in ``Popen.__exit__``.

Capture integrity (IF-4): output larger than ``MAX_CAPTURE_BYTES`` raises
``CaptureTruncatedError`` on every path (success and timeout). Silent clipping
is prohibited — truncated streams must not compare equal in differentials.
``communicate()`` still buffers the full pipe in memory; the byte cap is an
integrity check, not a hard memory bound. When a timeout drain also overflows
the cap, ``CaptureTruncatedError.timed_out`` is set (I2-11).
"""
from __future__ import annotations

import os
import selectors
import signal
import subprocess
import time

# Seconds allowed for the post-kill drain. Distinct from the caller's timeout.
CLEANUP_TIMEOUT = 2.0
# Maximum accepted captured bytes per stream (integrity check; IF-4).
MAX_CAPTURE_BYTES = 16 * 1024 * 1024

# Note [B3 procgroup single pass]: captured chunks are appended to one
# bytearray per stream (amortized O(N), never s += ...); _STREAM_NAMES is a
# single tuple so every open/pump/close sweep iterates the same object.
_STREAM_NAMES = ("stdout", "stderr")


class CaptureTruncatedError(RuntimeError):
    """Raised when a captured stream exceeds ``MAX_CAPTURE_BYTES`` (IF-4)."""

    def __init__(
        self,
        stream: str,
        size: int,
        limit: int = MAX_CAPTURE_BYTES,
        *,
        timed_out: bool = False,
    ):
        self.stream = stream
        self.size = size
        self.limit = limit
        self.timed_out = timed_out
        extra = "; command also timed out" if timed_out else ""
        super().__init__(
            f"procgroup capture truncated: {stream} has {size} bytes "
            f"(limit {limit}){extra}; refusing silent clip"
        )


class ProcessGroupNotReapedError(RuntimeError):
    """Raised when the direct child cannot be reaped within ``CLEANUP_TIMEOUT``."""

    def __init__(self, pid: int):
        self.pid = pid
        super().__init__(
            f"procgroup: direct child pid {pid} not reaped within "
            f"{CLEANUP_TIMEOUT}s after killpg"
        )


def _size(data) -> int:
    """Captured size in bytes. Text mode counts UTF-8 bytes, not characters."""
    if data is None:
        return 0
    if isinstance(data, (bytes, bytearray)):
        return len(data)
    # A character is at least one byte. Skip the encode once the character
    # count already exceeds the cap; otherwise the byte length is what the
    # cap and the error message both name (I3-7).
    if len(data) > MAX_CAPTURE_BYTES:
        return len(data)
    return len(data.encode("utf-8"))


def _accept(data, *, text: bool, stream: str, timed_out: bool = False):
    """Return decoded/raw data or raise ``CaptureTruncatedError`` (never clip)."""
    if data is None:
        return None
    n = _size(data)
    if n > MAX_CAPTURE_BYTES:
        raise CaptureTruncatedError(stream, n, timed_out=timed_out)
    if isinstance(data, bytes):
        return data.decode("utf-8", errors="replace") if text else data
    if not text:
        return data.encode("utf-8", errors="replace")
    return data


def _bounded_wait(proc: subprocess.Popen) -> None:
    try:
        proc.wait(timeout=CLEANUP_TIMEOUT)
    except subprocess.TimeoutExpired as e:
        raise ProcessGroupNotReapedError(proc.pid) from e


def _run_observed(argv, *, timeout, cwd, env, text, output_callback):
    """Observe raw chunks without a reader thread or changing capture semantics.

    The synchronous callback must not block. Its elapsed time counts toward
    the command deadline when it returns. A callback failure kills the owned
    group, drains without further callbacks, reaps, then raises that failure.
    """
    selector = selectors.DefaultSelector()
    try:
        proc = subprocess.Popen(
            argv, cwd=cwd, env=env, text=text, stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, start_new_session=True
        )
    except BaseException:
        selector.close()
        raise
    captured = {"stdout": bytearray(), "stderr": bytearray()}
    deadline = None if timeout is None else time.monotonic() + timeout
    callback_failure = None

    def remaining(until):
        if until is None:
            return None
        left = until - time.monotonic()
        if left <= 0:
            raise subprocess.TimeoutExpired(argv, timeout)
        return left

    def pump(until, callback):
        nonlocal callback_failure
        while selector.get_map():
            left = remaining(until)
            for key, _ in selector.select(.1 if left is None else min(.1, left)):
                try:
                    chunk = os.read(key.fd, 65536)
                except BlockingIOError:
                    continue
                if not chunk:
                    selector.unregister(key.fileobj)
                    continue
                captured[key.data].extend(chunk)
                if callback is not None:
                    try:
                        callback(key.data, chunk)
                    except BaseException as error:
                        callback_failure = error
                        raise

    def kill_group():
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass

    def accepted(name, *, timed_out=False, translated=True):
        raw = bytes(captured[name])
        if text and translated:
            # Match Popen's completed text communicate, including its chosen
            # encoding/errors and universal-newline conversion. An incomplete
            # timeout drain instead has raw TimeoutExpired bytes, as before.
            raw = raw.decode(proc.encoding, proc.errors or "strict").replace("\r\n", "\n").replace("\r", "\n")
        return _accept(raw, text=text, stream=name, timed_out=timed_out)

    try:
        for name in _STREAM_NAMES:
            stream = getattr(proc, name)
            os.set_blocking(stream.fileno(), False)
            selector.register(stream, selectors.EVENT_READ, name)
        try:
            pump(deadline, output_callback)
            proc.wait(timeout=remaining(deadline))
        except BaseException as error:
            kill_group()
            drained = False
            try:
                pump(time.monotonic() + CLEANUP_TIMEOUT, None)
                drained = True
            except (subprocess.TimeoutExpired, OSError):
                # An escaped pipe holder must not make cleanup unbounded.
                pass
            _bounded_wait(proc)
            if callback_failure is not None:
                raise callback_failure
            if isinstance(error, subprocess.TimeoutExpired):
                raise subprocess.TimeoutExpired(
                    argv, timeout,
                    output=accepted("stdout", timed_out=True, translated=drained),
                    stderr=accepted("stderr", timed_out=True, translated=drained),
                ) from None
            raise

        return subprocess.CompletedProcess(argv, proc.returncode,
                                           accepted("stdout"), accepted("stderr"))
    finally:
        try:
            if proc.poll() is None:
                kill_group()
                _bounded_wait(proc)
        finally:
            try:
                selector.close()
            finally:
                for stream in (proc.stdout, proc.stderr):
                    if stream is not None:
                        try:
                            stream.close()
                        except OSError:
                            pass


def run(argv, *, timeout, cwd=None, env=None, text=True, capture_output=True,
        output_callback=None, input=None):
    """Like subprocess.run; optionally observe (stream_name, raw_bytes).

    Only nonempty actual child chunks are observed, before decoding. Callback
    order within each stream is preserved; cross-stream order is unspecified.
    Capture remains exact and bounded by the existing integrity checks. The
    capture-only default below is unchanged.

    ``input`` (bytes when ``text`` is False, str when True) is fed on the
    child's stdin exactly as ``subprocess.run`` does; ``None`` (default)
    inherits stdin as before. Timeouts still kill the whole process group.
    """
    if output_callback is not None:
        if not callable(output_callback):
            raise TypeError("output_callback must be callable")
        if not capture_output:
            raise ValueError("output_callback requires capture_output=True")
        if input is not None:
            raise ValueError("output_callback does not support input")
        return _run_observed(argv, timeout=timeout, cwd=cwd, env=env, text=text,
                             output_callback=output_callback)
    pipe = subprocess.PIPE if capture_output else None
    proc = subprocess.Popen(
        argv, cwd=cwd, env=env, text=text, stdout=pipe, stderr=pipe,
        stdin=subprocess.PIPE if input is not None else None,
        start_new_session=True
    )
    try:
        try:
            out, err = proc.communicate(input, timeout=timeout)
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
                    _bounded_wait(proc)
                except ProcessGroupNotReapedError:
                    pass
                if cleanup.stdout is not None:
                    out = cleanup.stdout
                if cleanup.stderr is not None:
                    err = cleanup.stderr
            out_ok = _accept(out, text=text, stream="stdout", timed_out=True)
            err_ok = _accept(err, text=text, stream="stderr", timed_out=True)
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
    finally:
        for stream in (proc.stdout, proc.stderr):
            if stream is not None:
                try:
                    stream.close()
                except OSError:
                    pass
        if proc.poll() is None:
            try:
                _bounded_wait(proc)
            except ProcessGroupNotReapedError:
                # Best-effort: do not hang the caller (I2-10).
                pass
