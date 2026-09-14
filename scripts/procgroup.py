# SPDX-License-Identifier: Apache-2.0
"""Run a command with a wall-clock timeout that ends its whole process group.

`subprocess.run(timeout=...)` kills only the direct child. A timed-out
frontend or `ghc --make` leaves its `clang` and assembler grandchildren
running (periodic review at c6d5c74d, finding L6). `run` starts the child in
a new session and, on timeout, kills that session's process group before
raising `subprocess.TimeoutExpired`, as `subprocess.run` does.
"""
from __future__ import annotations

import os
import signal
import subprocess


def run(argv, *, timeout, cwd=None, env=None, text=True, capture_output=True):
    """Like `subprocess.run(argv, capture_output=..., text=..., timeout=...)`."""
    pipe = subprocess.PIPE if capture_output else None
    with subprocess.Popen(argv, cwd=cwd, env=env, text=text, stdout=pipe, stderr=pipe,
                          start_new_session=True) as proc:
        try:
            out, err = proc.communicate(timeout=timeout)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except ProcessLookupError:
                pass
            proc.communicate()
            raise
        return subprocess.CompletedProcess(argv, proc.returncode, out, err)
