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

The ``[lock, active_list, baseline]`` triple lives on
``sys.__dict__`` under ``"_ghc_jvm_recursion_state"`` so
``jstg2.validate``, ``recursion_guard``, and ``backend.recursion_guard``
share the single process-wide lock and active-caller stack with no
cross-package import and no ``sys.path`` mutation (installed ``jstg2``
ships without ``backend/``).
"""
from __future__ import annotations

import contextlib
import sys
import threading
from collections.abc import Iterator


def _recursion_state():
    """Process-wide recursion-guard state, shared without imports."""
    return sys.__dict__.setdefault(
        "_ghc_jvm_recursion_state", [threading.Lock(), [], None]
    )


@contextlib.contextmanager
def raised_recursion(needed: int) -> Iterator[None]:
    """Raise the process recursion limit to at least ``needed``.

    The entry baseline is captured once by the outermost caller and
    restored when the last active caller exits. Nested or overlapping
    callers only ever raise further; they never lower the limit while
    another caller is still inside.
    """
    state = _recursion_state()
    lock, active = state[0], state[1]
    with lock:
        if not active:
            if state[2] is None:
                state[2] = sys.getrecursionlimit()
            sys.setrecursionlimit(max(state[2], needed))
        elif needed > sys.getrecursionlimit():
            sys.setrecursionlimit(needed)
        active.append(sys.getrecursionlimit())
    try:
        yield
    finally:
        with lock:
            active.pop()
            if not active:
                baseline = state[2]
                try:
                    sys.setrecursionlimit(baseline)
                except RecursionError:
                    # A caller exiting from a frame deeper than the
                    # baseline allows: keep the current (minimum
                    # needed) depth instead of crashing the restore,
                    # and keep state[2] so the next outermost exit
                    # restores the true baseline.
                    pass
                else:
                    state[2] = None
