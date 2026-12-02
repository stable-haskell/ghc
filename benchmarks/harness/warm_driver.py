# SPDX-License-Identifier: Apache-2.0
"""Warm-jit per-fork budget arithmetic for sentinel-class benchmark cells.

Pure helpers stating one campaign law in a single place (Sections 3, 16):
one warm-jit fork runs ``warmup + iterations`` kernel evaluations inside a
single supervised process, so the whole fork dies -- no metrics file, every
fork ineligible, the cell ``unresolved`` -- when that product exceeds the
fork timeout. A cell whose immutable setup dominates its kernel (T22671's
~20 s decimal rendering of 2^(2^20)) must therefore hoist the setup into
``prepare`` and keep only a bounded fold on the timed path. The campaign
wrapper and the ``sentinel-t22671`` regression triad share these helpers so
the budget claim is never restated ad hoc.

Every function is total over hostile input: impossible budgets answer
``(False, reason)`` and impossible counts raise ``ValueError`` naming the
offending field. No input ever yields a fabricated ``True``.
"""

from __future__ import annotations

import math


def total_kernel_evals(warmup: int, iterations: int) -> int:
    """Kernel evaluations inside one warm-jit fork: warmup plus measured.

    Mirrors the driver: warmup iterations run the kernel and discard the
    results, then ``iterations`` measured iterations run it again. Raises
    ``ValueError`` on any non-integer, boolean, or negative count, and when
    ``iterations`` is zero (the harness refuses ``--iterations 0``).
    """
    for name, value in (("warmup", warmup), ("iterations", iterations)):
        if isinstance(value, bool) or not isinstance(value, int):
            raise ValueError(
                f"warm_driver: {name} must be an int, got {value!r}"
            )
        if value < 0:
            raise ValueError(
                f"warm_driver: {name} must be >= 0, got {value}"
            )
    if iterations == 0:
        raise ValueError("warm_driver: iterations must be > 0")
    return warmup + iterations


def fork_fits_budget(
    per_iter_s: float,
    warmup: int,
    iterations: int,
    timeout_s: float,
    *,
    margin: float = 2.0,
) -> tuple[bool, str]:
    """Whether one fork's timed work fits the supervised fork timeout.

    Requires ``total_kernel_evals(warmup, iterations) * per_iter_s * margin
    <= timeout_s``. Any non-finite or negative cost, any impossible count,
    any non-positive timeout, or any margin below 1 answers ``(False,
    reason)`` instead of raising, so campaign wrappers can record the
    refusal without exception plumbing.
    """
    if (
        isinstance(per_iter_s, bool)
        or not isinstance(per_iter_s, (int, float))
        or not math.isfinite(per_iter_s)
        or per_iter_s < 0
    ):
        return False, (
            f"per-iteration cost {per_iter_s!r} is not a finite "
            "nonnegative number of seconds"
        )
    try:
        total = total_kernel_evals(warmup, iterations)
    except ValueError as exc:
        return False, str(exc)
    if (
        isinstance(timeout_s, bool)
        or not isinstance(timeout_s, (int, float))
        or not math.isfinite(timeout_s)
        or timeout_s <= 0
    ):
        return False, (
            f"fork timeout {timeout_s!r} is not a finite positive "
            "number of seconds"
        )
    if (
        isinstance(margin, bool)
        or not isinstance(margin, (int, float))
        or not math.isfinite(margin)
        or margin < 1
    ):
        return False, f"margin {margin!r} is not a finite number >= 1"
    work_s = total * float(per_iter_s)
    budgeted_s = work_s * float(margin)
    if budgeted_s <= float(timeout_s):
        return (
            True,
            f"{total} evals x {float(per_iter_s):g} s = {work_s:g} s "
            f"fits in {float(timeout_s):g} s at margin {float(margin):g}x",
        )
    return (
        False,
        f"{total} evals x {float(per_iter_s):g} s = {work_s:g} s "
        f"exceeds {float(timeout_s):g} s at margin {float(margin):g}x",
    )
