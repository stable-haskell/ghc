#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Nix realization path-info probes for Goal 0020 supervisors.

047-as-run hardcoded ``nix path-info --store local EXPECTED_OUT``. On
multi-user Nix that argv can fail (big-lock Permission denied) while
default-store ``nix path-info EXPECTED_OUT`` succeeds. Raw 047
outcome.json is INVALID as recorded (path_info_ok=false).

``legacy_path_info_ok`` is the 047-as-run probe (characterization).
``path_info_ok`` is the bounded probe: ok if either local or default
store path-info succeeds.
"""
from __future__ import annotations

from typing import Any, Callable

Run = Callable[..., Any]


def _ok_from_proc(proc: Any, expected_out: str) -> bool:
    stdout = getattr(proc, "stdout", None) or ""
    return int(getattr(proc, "returncode", 1)) == 0 and expected_out in stdout


def _stderr(proc: Any) -> str:
    return str(getattr(proc, "stderr", None) or getattr(proc, "stdout", None) or "")[:500]


def legacy_path_info_ok(expected_out: str, *, run: Run) -> tuple[bool, str]:
    """047-as-run: exclusive ``nix path-info --store local``."""
    proc = run(
        ["nix", "path-info", "--store", "local", expected_out],
        capture_output=True,
        text=True,
        timeout=60,
    )
    ok = _ok_from_proc(proc, expected_out)
    return ok, ("" if ok else _stderr(proc))


def path_info_ok(expected_out: str, *, run: Run) -> tuple[bool, str]:
    """Ok if --store local OR default-store path-info succeeds."""
    local_ok, local_err = legacy_path_info_ok(expected_out, run=run)
    if local_ok:
        return True, ""
    proc = run(
        ["nix", "path-info", expected_out],
        capture_output=True,
        text=True,
        timeout=60,
    )
    if _ok_from_proc(proc, expected_out):
        return True, ""
    return False, local_err or _stderr(proc)
