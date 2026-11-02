#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Shared process-wide recursion-limit guard (D-012).

``jstg2.validate``, ``lowering.lower``, ``split.plan``, and ``emit.emit``
each walk deeply nested documents and raise the interpreter's recursion
limit while they run. The limit is one integer for the whole process, so
overlapping or nested calls must not restore it while another raised
caller is still active: A saves 1000 and raises; B saves the raised
value; A finishing must not restore 1000 while B is still walking, and
B finishing must not leave the raised value behind.

One ``threading.Lock`` serializes the mutation; an active-caller
refcount/stack decides when the original baseline is restored. The limit
only ever moves up while at least one caller is active, and the entry
baseline is restored exactly when the last active caller exits.
"""
from __future__ import annotations

import contextlib
import sys
import threading
from collections.abc import Iterator

_LOCK = threading.Lock()
_active: list[int] = []
_baseline: int | None = None


@contextlib.contextmanager
def raised_recursion(needed: int) -> Iterator[None]:
    """Raise the process recursion limit to at least ``needed``.

    The entry baseline is captured once by the outermost caller and
    restored when the last active caller exits. Nested or overlapping
    callers only ever raise further; they never lower the limit while
    another caller is still inside.
    """
    global _baseline
    with _LOCK:
        if not _active:
            _baseline = sys.getrecursionlimit()
            sys.setrecursionlimit(max(_baseline, needed))
        elif needed > sys.getrecursionlimit():
            sys.setrecursionlimit(needed)
        _active.append(sys.getrecursionlimit())
    try:
        yield
    finally:
        with _LOCK:
            _active.pop()
            if not _active:
                assert _baseline is not None
                sys.setrecursionlimit(_baseline)
                _baseline = None
