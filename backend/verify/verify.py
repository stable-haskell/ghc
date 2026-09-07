#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Verification is a loader precondition, not a test assertion.

AC3: a generated class is verified before qualification. The kernel
path is ``Loader.define``: it runs the Class-File verifier and an
explicit StackMapTable presence check (major >= 50, branched code)
*before* ``defineClass``. An unverified class is a typed
``Loader.Unverified``, not a crash, and Launch never invokes it.

Diagnostics name the JSTG identity via ``naming.names.parse_qualified``
(AC5). The loader carries a bound inverse of that function so the
refusal line still names the identity when Java is the face.

Uncovered (GOAL-0004-FREEZE.md §2):

* Classes loaded by the parent classloader (Bank, I, D, the JDK).
* Native methods and invokedynamic linkage.
* Reimplementing the bytecode type checker — we call
  ``ClassFile.verify`` and name stack-map absence; we do not restage
  the verifier.
* Classfile major < 50, where StackMapTable is not required.
* Splitting / sharding (later step).
"""
from __future__ import annotations

from naming.names import Refusal, parse_qualified


def identity_of(binary: str, member: str) -> str:
    """JSTG identity for a generated class+member, or '' if not generated."""
    try:
        return parse_qualified(f"{binary}.{member}").identity
    except Refusal:
        return ""
