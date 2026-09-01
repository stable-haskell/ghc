#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Reusable Nix realization path-info probes for Goal 0020.

047-as-run hardcoded ``nix path-info --store local EXPECTED_OUT``. On
multi-user Nix that argv can fail (big-lock Permission denied) while
default-store ``nix path-info EXPECTED_OUT`` succeeds. Raw 047
outcome.json is INVALID as recorded (path_info_ok=false).

``legacy_path_info_ok`` is the 047-as-run exclusive ``--store local``
characterization. Production ``path_info_ok`` calls exactly
``['nix', 'path-info', expected_out]`` (configured/default store). It
does not probe ``--store local`` and does not fall back.

Do not import this module from raw 047 supervisor scripts.
"""
from __future__ import annotations

from typing import Any, Callable

Run = Callable[..., Any]


def _stderr(proc: Any) -> str:
    return str(getattr(proc, "stderr", None) or getattr(proc, "stdout", None) or "")[:500]


def _exact_line_present(stdout: str, expected_out: str) -> bool:
    for raw in (stdout or "").splitlines():
        if raw.strip() == expected_out:
            return True
    return False


def legacy_path_info_ok(expected_out: str, *, run: Run) -> tuple[bool, str]:
    """047-as-run: exclusive ``nix path-info --store local``."""
    proc = run(
        ["nix", "path-info", "--store", "local", expected_out],
        capture_output=True,
        text=True,
        timeout=60,
    )
    stdout = getattr(proc, "stdout", None) or ""
    ok = int(getattr(proc, "returncode", 1)) == 0 and expected_out in stdout
    return ok, ("" if ok else _stderr(proc))


def path_info_ok(expected_out: str, *, run: Run) -> tuple[bool, str]:
    """Configured/default store only: ``['nix', 'path-info', expected_out]``."""
    try:
        proc = run(
            ["nix", "path-info", expected_out],
            capture_output=True,
            text=True,
            timeout=60,
        )
    except Exception as exc:  # noqa: BLE001
        return False, repr(exc)[:500]
    stdout = getattr(proc, "stdout", None) or ""
    ok = int(getattr(proc, "returncode", 1)) == 0 and _exact_line_present(
        stdout, expected_out
    )
    return ok, ("" if ok else _stderr(proc))
