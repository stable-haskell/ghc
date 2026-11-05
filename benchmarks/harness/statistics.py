# SPDX-License-Identifier: Apache-2.0
"""Paired-block statistics: log-mean ratios, block bootstrap CIs (Section 7)."""
from __future__ import annotations

import math
import random


def fork_statistic(latencies: list[float]) -> float:
    """Fork statistic: mean latency of the N fixed measured iterations.

    In-process iterations are correlated subsamples; the fork (fresh process
    or restarted daemon session) is the independent unit.
    """
    if not latencies:
        raise ValueError("fork_statistic: empty latency series")
    return math.fsum(latencies) / len(latencies)


def paired_ratios(
    jvm_fork_stats: list[float], native_fork_stats: list[float]
) -> list[float]:
    """Per-block ratios r_b = JVM fork statistic / native fork statistic."""
    if len(jvm_fork_stats) != len(native_fork_stats) or not jvm_fork_stats:
        raise ValueError("paired_ratios: need equal nonempty block lists")
    ratios = []
    for jvm, native in zip(jvm_fork_stats, native_fork_stats):
        if native <= 0 or jvm < 0:
            raise ValueError("paired_ratios: nonpositive fork statistic")
        ratios.append(jvm / native)
    return ratios


def log_mean_ratio(ratios: list[float]) -> float:
    """Paired-block log-mean geometric ratio: exp(mean(log(r_b)))."""
    if not ratios:
        raise ValueError("log_mean_ratio: empty ratio list")
    for r in ratios:
        if r <= 0:
            raise ValueError("log_mean_ratio: nonpositive ratio")
    return math.exp(math.fsum(math.log(r) for r in ratios) / len(ratios))


def block_bootstrap_ci(
    ratios: list[float],
    *,
    seed: int,
    resamples: int = 10_000,
    confidence: float = 0.95,
) -> tuple[float, float]:
    """Paired block bootstrap CI: resample whole blocks, preserving pairing.

    Returns (lo, hi) quantiles of the resampled log-mean ratios. Raises
    ValueError for empty input; a single block yields a degenerate interval.
    """
    if not ratios:
        raise ValueError("block_bootstrap_ci: empty ratio list")
    if resamples <= 0:
        raise ValueError("block_bootstrap_ci: resamples must be positive")
    if not 0.0 < confidence < 1.0:
        raise ValueError("block_bootstrap_ci: confidence must be in (0, 1)")
    rng = random.Random(seed)
    n = len(ratios)
    stats = []
    for _ in range(resamples):
        draw = [ratios[rng.randrange(n)] for _ in range(n)]
        stats.append(log_mean_ratio(draw))
    stats.sort()
    alpha = 1.0 - confidence
    lo_idx = min(resamples - 1, int(math.floor((alpha / 2) * resamples)))
    hi_idx = min(resamples - 1, int(math.ceil((1 - alpha / 2) * resamples)) - 1)
    # Guard the index arithmetic: hi must cover the upper quantile.
    hi_idx = max(lo_idx, hi_idx)
    return (stats[lo_idx], stats[hi_idx])


def classify_compare(
    ci_lo: float, ci_hi: float, *, threshold: float = 0.05
) -> str:
    """5% default materiality classification for candidate/baseline.

    regression:   lower CI bound of candidate/baseline > 1 + threshold
    improvement:  upper CI bound < 1 - threshold
    otherwise:    inconclusive or below material threshold.
    """
    if ci_lo > 1.0 + threshold:
        return "regression"
    if ci_hi < 1.0 - threshold:
        return "improvement"
    return "inconclusive"


def drop_censored_blocks(
    blocks: list[dict],
) -> tuple[list[dict], int]:
    """Separate right-censored (timeout) blocks from complete ones.

    A timeout is a right-censored observation, never a completed run at the
    timeout duration. Returns (complete_blocks, censored_count); any required
    failed sample prevents an unconditional performance claim for the cell.
    """
    complete = [b for b in blocks if not b.get("censored", False)]
    return complete, len(blocks) - len(complete)
