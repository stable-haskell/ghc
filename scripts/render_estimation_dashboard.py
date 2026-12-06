#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Estimation-model and loss-over-time dashboard (Lane 45).

Reads ``docs/reports/estimate-calibration.json`` and renders two
deterministic, zero-LLM, fully offline artifacts:

- ``docs/reports/estimation-dashboard.html`` (self-contained, inline CSS/SVG/JS)
- ``docs/reports/estimation-dashboard.json`` (machine-readable snapshot)

Model and metrics (walk-forward, zero lookahead): all valid completed
records are sorted chronologically (file order breaks same-day ties). At
each step ``t`` the raw prediction is ``raw_pred = est_min`` and the
calibrated prediction is ``cal_pred = est_min * mult`` where ``mult`` is
the median ``actual/est`` ratio over strictly prior records in the same
resource class (fewer than 3 priors falls back to ``1.0``), clamped to
``[0.35, 3.0]``. Per-sample and cumulative / rolling-8 losses are tracked
for both series: absolute error (MAE), squared error (RMSE), symmetric
log-ratio ``|ln(actual/pred)|``, and the within-25% hit rate.

Only the Python standard library is used. Malformed records (missing or
non-numeric fields, unknown resource classes, non-positive ``est_min``
or ``actual_min``) are skipped fail-closed, never raising.

Usage::

    python3 scripts/render_estimation_dashboard.py
    python3 scripts/render_estimation_dashboard.py --check
    python3 scripts/render_estimation_dashboard.py --audit-breakdown --check
"""

from __future__ import annotations

import argparse
import datetime
import html
import json
import math
import re
from pathlib import Path

try:
    from scripts.dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )

REPO = Path(__file__).resolve().parents[1]

CALIB_REL = Path("docs/reports/estimate-calibration.json")
HTML_REL = Path("docs/reports/estimation-dashboard.html")
JSON_REL = Path("docs/reports/estimation-dashboard.json")
MD_REL = Path("docs/reports/ESTIMATION-DASHBOARD.md")

SCHEMA_VERSION = 1
RESOURCE_CLASSES = ("L", "M", "H", "X")
MIN_PRIORS = 3
MULT_LO = 0.35
MULT_HI = 3.0
ROLL_WINDOW = 8
# Note [Guarded per-class calibration (Lane 93)]: a per-class multiplier
# ``mult != 1.0`` is applied ONLY when BOTH (a) the class has at least
# ``GUARDED_MIN_SAMPLES`` samples AND (b) the walk-forward calibrated class
# MAE is no worse than the raw class MAE (``cal_mae <= raw_mae``).
# Otherwise the class falls back to ``mult == 1.0`` with
# ``guarded_fallback: True`` plus a human-readable ``guard_reason``. This
# is the ONE shared rule (mirrored verbatim in
# ``scripts/render_project_dashboard.py``): it stops thin, noisy classes
# (e.g. class X: 11 mostly-fast-probe samples, min_ratio 0.14x) from
# halving heavy-build projections. ``MIN_PRIORS`` (3) stays as the
# walk-forward prior minimum inside trusted classes.
GUARDED_MIN_SAMPLES = 15

# Emoji / pictograph guard: fail --check when any of these appear in output.
_EMOJI_RE = re.compile(
    "["
    "\U0001F000-\U0001FAFF"
    "\u2600-\u27BF"
    "\u2B00-\u2BFF"
    "\uFE0F"
    "\u200D"
    "]"
)
_EXTERNAL_TAG_RE = re.compile(
    r"<(?:link[^>]+href|script[^>]+src)\s*=\s*[\"']https?://", re.IGNORECASE
)


def _load_json(path: Path) -> dict | list | None:
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None


def _esc(text: object) -> str:
    return html.escape(str(text), quote=True)


def _num(value: object) -> float | None:
    if isinstance(value, bool):
        return None
    try:
        number = float(value)
    except (TypeError, ValueError):
        return None
    if not math.isfinite(number):
        return None
    return number


def _median(values: list[float]) -> float | None:
    if not values:
        return None
    ordered = sorted(values)
    mid = len(ordered) // 2
    if len(ordered) % 2:
        return float(ordered[mid])
    return (ordered[mid - 1] + ordered[mid]) / 2.0


def _clamp_mult(mult: float | None) -> float:
    try:
        value = float(mult)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return 1.0
    if not math.isfinite(value):
        return 1.0
    return max(MULT_LO, min(MULT_HI, value))


def _parse_sort_epoch(value: object) -> int | None:
    """Chronological sort key: full timestamps as epoch, date-only as UTC midnight."""
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)):
        number = _num(value)
        return int(number) if number is not None else None
    if not isinstance(value, str) or not value.strip():
        return None
    text = value.strip()
    if "T" in text:
        iso = text.replace("Z", "+00:00").replace("z", "+00:00")
        try:
            dt = datetime.datetime.fromisoformat(iso)
        except ValueError:
            return None
        if dt.tzinfo is None:
            dt = dt.replace(tzinfo=datetime.timezone.utc)
        try:
            return int(dt.timestamp())
        except (OverflowError, OSError, ValueError):
            return None
    try:
        day = datetime.datetime.strptime(text[:10], "%Y-%m-%d")
    except ValueError:
        return None
    try:
        return int(day.replace(tzinfo=datetime.timezone.utc).timestamp())
    except (OverflowError, OSError, ValueError):
        return None


# Note [Walk-forward calibration]: at step t only records 1..t-1 in the
# SAME resource class inform the multiplier (zero lookahead). With fewer
# than MIN_PRIORS priors the multiplier is exactly 1.0 (raw == calibrated);
# otherwise it is the median prior actual/est ratio clamped to
# [MULT_LO, MULT_HI]. Priors update only AFTER the current sample scores.
# Classes in ``disabled_classes`` (See Note [Guarded per-class calibration
# (Lane 93)]) always score 1.0 so untrusted classes never bend predictions.
def _percentile(values: list[float], pct: float) -> float | None:
    """Deterministic percentile (linear interpolation, never raises)."""
    if not values:
        return None
    try:
        frac = float(pct)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return None
    if not math.isfinite(frac):
        return None
    ordered = sorted(values)
    if len(ordered) == 1:
        return float(ordered[0])
    frac = max(0.0, min(100.0, frac))
    rank = frac / 100.0 * (len(ordered) - 1)
    lo = int(math.floor(rank))
    hi = int(math.ceil(rank))
    if lo == hi:
        return float(ordered[lo])
    return float(ordered[lo] + (ordered[hi] - ordered[lo]) * (rank - lo))


def guarded_class_decision(samples: int, raw_mae: float | None,
                           cal_mae: float | None) -> tuple[bool, str]:
    """Apply the shared Lane 93 guard (See Note [Guarded per-class
    calibration (Lane 93)]): return ``(fallback, reason)`` where
    ``fallback`` is True when the class must stay at ``mult == 1.0``."""
    try:
        n = int(samples)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return (True, "unreadable sample count; staying at 1.0x")
    if n < GUARDED_MIN_SAMPLES:
        return (True, f"only {n} samples (<{GUARDED_MIN_SAMPLES}); "
                      "needs more history before trusting a multiplier")
    if raw_mae is None or cal_mae is None:
        return (True, "missing MAE; cannot prove calibration helps")
    try:
        raw = float(raw_mae)  # type: ignore[arg-type]
        cal = float(cal_mae)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return (True, "non-numeric MAE; cannot prove calibration helps")
    if not math.isfinite(raw) or not math.isfinite(cal):
        return (True, "non-finite MAE; cannot prove calibration helps")
    if cal <= raw:
        return (False, "")
    return (True, f"cal_mae {cal:.1f}m > raw_mae {raw:.1f}m "
                  "(calibration hurts); staying at 1.0x")


def decide_guarded_fallback(rows: list[dict]) -> dict[str, dict]:
    """Decide the Lane 93 guard per class from UNGUARDED walk-forward rows.

    Returns ``{class: {"guarded_fallback": bool, "guard_reason": str,
    "unguarded_mult": float}}`` where ``unguarded_mult`` is the clamped
    full-history median (kept for transparent tooltips even when guarded).
    """
    # Note [B3 single-pass class bucketing]: the old code filtered
    # ``rows`` once per resource class (O(C*N)) plus two more ``sum``
    # passes per class. One fold buckets rows in order, so every
    # per-class list, ratio order, and aggregate is identical.
    by_class: dict[str, list[dict]] = {c: [] for c in RESOURCE_CLASSES}
    for _r in rows:
        _c = _r.get("resource_class")
        # ``isinstance`` first: the old ``==`` comparison tolerated
        # unhashable class values, and so must the bucket lookup.
        if isinstance(_c, str) and _c in by_class:
            by_class[_c].append(_r)
    decisions: dict[str, dict] = {}
    for c in RESOURCE_CLASSES:
        sub = by_class[c]
        n = len(sub)
        if not sub:
            decisions[c] = {"guarded_fallback": True,
                            "guard_reason": "no samples; staying at 1.0x",
                            "unguarded_mult": 1.0}
            continue
        ratios = [r["actual_min"] / r["est_min"] for r in sub]
        unguarded = (_clamp_mult(_median(ratios))
                     if n >= MIN_PRIORS else 1.0)
        raw_mae = sum(r["raw_abs"] for r in sub) / n
        cal_mae = sum(r["cal_abs"] for r in sub) / n
        fallback, reason = guarded_class_decision(n, raw_mae, cal_mae)
        decisions[c] = {"guarded_fallback": fallback,
                        "guard_reason": reason,
                        "unguarded_mult": unguarded}
    return decisions
def collect_samples(records: object) -> list[dict]:
    """Filter valid records and sort chronologically (file order ties)."""
    if not isinstance(records, list):
        return []
    valid: list[dict] = []
    for idx, rec in enumerate(records):
        if not isinstance(rec, dict):
            continue
        est = _num(rec.get("est_min"))
        actual = _num(rec.get("actual_min"))
        if est is None or actual is None or est <= 0 or actual <= 0:
            continue
        rclass = rec.get("resource_class")
        if rclass not in RESOURCE_CLASSES:
            continue
        epoch = _parse_sort_epoch(rec.get("completed_at"))
        if epoch is None:
            continue
        slice_id = rec.get("slice_id")
        track_id = rec.get("track_id")
        if not isinstance(slice_id, str) or not slice_id:
            continue
        if not isinstance(track_id, str) or not track_id:
            continue
        raw_ts = rec.get("completed_at")
        date = str(raw_ts).strip()[:10] if isinstance(raw_ts, str) else ""
        valid.append({
            "file_idx": idx, "epoch": epoch, "date": date,
            "slice_id": slice_id, "track_id": track_id,
            "resource_class": rclass, "est_min": float(est),
            "actual_min": float(actual),
        })
    valid.sort(key=lambda s: (s["epoch"], s["file_idx"]))
    return valid


def walk_forward(samples: list[dict],
                 disabled_classes: object = None) -> list[dict]:
    """Score every sample with raw and walk-forward calibrated predictions.

    ``disabled_classes`` (a set of resource classes, default empty) forces
    ``mult == 1.0`` for untrusted classes (See Note [Guarded per-class
    calibration (Lane 93)]); omit it for the legacy unguarded pass used to
    DECIDE the guard.
    """
    try:
        disabled = set(disabled_classes or ())  # type: ignore[arg-type]
    except TypeError:
        disabled = set()
    priors: dict[str, list[float]] = {c: [] for c in RESOURCE_CLASSES}
    rows: list[dict] = []
    cum = {"raw_abs": 0.0, "cal_abs": 0.0, "raw_sq": 0.0, "cal_sq": 0.0,
           "raw_ll": 0.0, "cal_ll": 0.0, "raw_hit": 0, "cal_hit": 0}
    for step, s in enumerate(samples, start=1):
        rclass = s["resource_class"]
        est, actual = s["est_min"], s["actual_min"]
        prior = priors[rclass]
        if rclass in disabled:
            mult = 1.0
        else:
            mult = (_clamp_mult(_median(prior))
                    if len(prior) >= MIN_PRIORS else 1.0)
        raw_pred = est
        cal_pred = est * mult
        raw_abs = abs(actual - raw_pred)
        cal_abs = abs(actual - cal_pred)
        raw_sq = (actual - raw_pred) ** 2
        cal_sq = (actual - cal_pred) ** 2
        raw_ll = abs(math.log(actual / raw_pred))
        cal_ll = abs(math.log(actual / cal_pred))
        raw_hit = 1 if 0.75 <= actual / raw_pred <= 1.25 else 0
        cal_hit = 1 if 0.75 <= actual / cal_pred <= 1.25 else 0
        cum["raw_abs"] += raw_abs
        cum["cal_abs"] += cal_abs
        cum["raw_sq"] += raw_sq
        cum["cal_sq"] += cal_sq
        cum["raw_ll"] += raw_ll
        cum["cal_ll"] += cal_ll
        cum["raw_hit"] += raw_hit
        cum["cal_hit"] += cal_hit
        window = rows[-ROLL_WINDOW + 1:] if ROLL_WINDOW > 1 else []
        roll_raw = [r["raw_abs"] for r in window] + [raw_abs]
        roll_cal = [r["cal_abs"] for r in window] + [cal_abs]
        rows.append({
            "idx": step, "date": s["date"], "slice_id": s["slice_id"],
            "track_id": s["track_id"], "resource_class": rclass,
            "est_min": est, "mult": mult, "guarded": rclass in disabled,
            "cal_pred": cal_pred,
            "actual_min": actual, "ratio": actual / est,
            "raw_abs": raw_abs, "cal_abs": cal_abs,
            "raw_ll": raw_ll, "cal_ll": cal_ll,
            "raw_hit": raw_hit, "cal_hit": cal_hit,
            "cum_raw_mae": cum["raw_abs"] / step,
            "cum_cal_mae": cum["cal_abs"] / step,
            "cum_raw_rmse": math.sqrt(cum["raw_sq"] / step),
            "cum_cal_rmse": math.sqrt(cum["cal_sq"] / step),
            "cum_raw_ll": cum["raw_ll"] / step,
            "cum_cal_ll": cum["cal_ll"] / step,
            "cum_raw_hit": cum["raw_hit"] / step,
            "cum_cal_hit": cum["cal_hit"] / step,
            "roll_raw_mae": sum(roll_raw) / len(roll_raw),
            "roll_cal_mae": sum(roll_cal) / len(roll_cal),
        })
        # The current sample becomes a prior only for strictly later steps.
        priors[rclass].append(actual / est)
    return rows


def _r_squared(actuals: list[float], preds: list[float]) -> float | None:
    """Coefficient of determination ``1 - SS_res / SS_tot`` (never raises).

    Returns ``None`` when undefined: empty input or zero variance
    (``SS_tot == 0``) fails closed instead of dividing by zero.
    """
    try:
        n = len(actuals)
        if not n or len(preds) != n:
            return None
        mean = sum(actuals) / n
        ss_tot = sum((a - mean) ** 2 for a in actuals)
        if not math.isfinite(ss_tot) or ss_tot == 0:
            return None
        ss_res = sum((a - p) ** 2 for a, p in zip(actuals, preds))
        if not math.isfinite(ss_res):
            return None
        return 1.0 - ss_res / ss_tot
    except (TypeError, ValueError, ZeroDivisionError):
        return None


def summarize(rows: list[dict], guard_info: dict | None = None) -> dict:
    """Headline KPIs plus per-class calibration summary.

    ``guard_info`` is the ``decide_guarded_fallback`` map from the
    UNGUARDED pass (``build`` always passes it); classes flagged
    ``guarded_fallback`` report ``mult == 1.0`` with the reason attached.
    Omit it for the legacy unguarded summary used by small-sample unit
    probes.
    """
    n = len(rows)
    if not n:
        per = {c: {"samples": 0, "mult": 1.0, "raw_mae": None,
                   "cal_mae": None, "mean_bias": None,
                   "min_ratio": None, "max_ratio": None,
                   "guarded_fallback": True,
                   "guard_reason": "no samples; staying at 1.0x",
                   "unguarded_mult": 1.0}
               for c in RESOURCE_CLASSES}
        return {"samples": 0, "raw_mae": None, "cal_mae": None,
                "mae_improve_pct": None, "raw_ll": None, "cal_ll": None,
                "raw_rmse": None, "cal_rmse": None,
                "raw_hit": None, "cal_hit": None,
                "r2_raw": None, "r2_cal": None,
                "roll20_raw_med_ll": None, "roll20_cal_med_ll": None,
                "p50_ratio": None, "p80_ratio": None,
                "per_class": per,
                "date_from": "", "date_to": ""}
    last = rows[-1]
    raw_mae, cal_mae = last["cum_raw_mae"], last["cum_cal_mae"]
    info = guard_info or {}
    # Note [B3 single-pass summary bucketing]: the companion fix to
    # ``decide_guarded_fallback`` — rows are bucketed in order once, so
    # the per-class list, ratio order, and every ``sum``/``min``/``max``
    # traversal below is identical with no rescans.
    sum_by_class: dict[str, list[dict]] = {c: [] for c in RESOURCE_CLASSES}
    for _r in rows:
        _c = _r["resource_class"]
        if isinstance(_c, str) and _c in sum_by_class:
            sum_by_class[_c].append(_r)
    per: dict[str, dict] = {}
    for c in RESOURCE_CLASSES:
        sub = sum_by_class[c]
        if not sub:
            per[c] = {"samples": 0, "mult": 1.0, "raw_mae": None,
                      "cal_mae": None, "mean_bias": None,
                      "min_ratio": None, "max_ratio": None,
                      "guarded_fallback": True,
                      "guard_reason": "no samples; staying at 1.0x",
                      "unguarded_mult": 1.0}
            continue
        ratios = [r["actual_min"] / r["est_min"] for r in sub]
        med = _median(ratios)
        legacy_mult = _clamp_mult(med) if len(sub) >= MIN_PRIORS else 1.0
        entry = info.get(c) or {}
        fallback = bool(entry.get("guarded_fallback", False))
        reason = str(entry.get("guard_reason") or "")
        unguarded = entry.get("unguarded_mult", legacy_mult)
        try:
            unguarded = float(unguarded)  # type: ignore[arg-type]
        except (TypeError, ValueError):
            unguarded = legacy_mult
        if not math.isfinite(unguarded):
            unguarded = legacy_mult
        per[c] = {
            "samples": len(sub),
            "mult": 1.0 if fallback else legacy_mult,
            "raw_mae": sum(r["raw_abs"] for r in sub) / len(sub),
            "cal_mae": sum(r["cal_abs"] for r in sub) / len(sub),
            "mean_bias": sum(r["actual_min"] - r["cal_pred"]
                             for r in sub) / len(sub),
            "min_ratio": min(ratios),
            "max_ratio": max(ratios),
            "guarded_fallback": fallback,
            "guard_reason": reason,
            "unguarded_mult": unguarded,
        }
    # Note [Estimation R-squared and rolling-20 median (Lane 87)]: R-squared
    # is ``1 - SS_res / SS_tot`` over actuals (``None`` on zero variance);
    # the rolling-20 median ``|ln(actual/pred)|`` is outlier-resistant
    # where cumulative means retain early outliers.
    actuals = [r["actual_min"] for r in rows]
    all_ratios = [r["actual_min"] / r["est_min"] for r in rows]
    tail = rows[max(0, n - 20):]
    return {
        "samples": n,
        "raw_mae": raw_mae, "cal_mae": cal_mae,
        "mae_improve_pct": ((100.0 * (raw_mae - cal_mae) / raw_mae)
                            if raw_mae > 0 else 0.0),
        "raw_ll": last["cum_raw_ll"], "cal_ll": last["cum_cal_ll"],
        "raw_rmse": last["cum_raw_rmse"], "cal_rmse": last["cum_cal_rmse"],
        "raw_hit": last["cum_raw_hit"], "cal_hit": last["cum_cal_hit"],
        "r2_raw": _r_squared(actuals, [r["est_min"] for r in rows]),
        "r2_cal": _r_squared(actuals, [r["cal_pred"] for r in rows]),
        "roll20_raw_med_ll": _median([r["raw_ll"] for r in tail]),
        "roll20_cal_med_ll": _median([r["cal_ll"] for r in tail]),
        "p50_ratio": _median(all_ratios),
        "p80_ratio": _percentile(all_ratios, 80.0),
        "per_class": per,
        "date_from": rows[0]["date"], "date_to": rows[-1]["date"],
    }


# Note [Loss chart geometry]: one shared SVG holds all four metric
# pairs as <g data-m="..."> layers; the client-side switcher toggles
# visibility so the file stays dependency-free. Every layer maps sample
# 1..N onto the plot width and scales y to its own pair max (min 0), so
# raw-dashed vs calibrated-solid stay comparable per metric.
_METRICS = (
    ("cum_mae", "Cumulative MAE (min)"),
    ("roll_mae", "Rolling-8 MAE (min)"),
    ("cum_ll", "Mean Log-Ratio Loss"),
    ("cum_rmse", "Cumulative RMSE (min)"),
)
_SERIES_OF = {
    "cum_mae": ("cum_raw_mae", "cum_cal_mae"),
    "roll_mae": ("roll_raw_mae", "roll_cal_mae"),
    "cum_ll": ("cum_raw_ll", "cum_cal_ll"),
    "cum_rmse": ("cum_raw_rmse", "cum_cal_rmse"),
}
_CLASS_COLORS = {"L": "#0d9488", "M": "#2563eb", "H": "#d97706",
                 "X": "#dc2626"}


def _loss_svg(rows: list[dict]) -> tuple[str, dict]:
    """Dual-series loss-over-time SVG plus per-sample tooltip payload."""
    w, h, pad_l, pad_t, pad_b = 940, 300, 64, 14, 30
    pw, ph = w - pad_l - 14, h - pad_t - pad_b
    n = len(rows)
    layers: list[str] = []
    fmt = (lambda v: f"{v:.3f}")
    for key, label in _METRICS:
        raw_k, cal_k = _SERIES_OF[key]
        ymax = max([r[raw_k] for r in rows] + [r[cal_k] for r in rows]
                   + [1e-9])
        def xy(i: int, v: float) -> tuple[float, float]:
            x = pad_l + (i / max(n - 1, 1)) * pw if n > 1 else pad_l
            return x, pad_t + ph - (v / ymax) * ph
        pts_raw = " ".join(f"{xy(i, r[raw_k])[0]:.1f},"
                           f"{xy(i, r[raw_k])[1]:.1f}"
                           for i, r in enumerate(rows))
        pts_cal = " ".join(f"{xy(i, r[cal_k])[0]:.1f},"
                           f"{xy(i, r[cal_k])[1]:.1f}"
                           for i, r in enumerate(rows))
        vis = "" if key == "cum_mae" else ' style="display:none"'
        layers.append(
            f'<g data-m="{key}"{vis} role="img" aria-label="{_esc(label)}">'
            f'<polyline points="{pts_raw}" fill="none" stroke="#94a3b8" '
            'stroke-width="1.6" stroke-dasharray="6 3"/>'
            f'<polyline points="{pts_cal}" fill="none" stroke="#0d9488" '
            'stroke-width="2"/>'
            f'<text x="{pad_l - 8}" y="{pad_t + 10}" text-anchor="end" '
            f'class="ax">{fmt(ymax)}</text>'
            f'<text x="{pad_l - 8}" y="{pad_t + ph:.0f}" text-anchor="end" '
            'class="ax">0</text>'
            "</g>")
    axis = (
        f'<text x="{pad_l}" y="{h - 8}" class="ax">1</text>'
        f'<text x="{pad_l + pw}" y="{h - 8}" class="ax" '
        f'text-anchor="end">{n}</text>'
        f'<line x1="{pad_l}" y1="{pad_t}" x2="{pad_l}" y2="{pad_t + ph}" '
        'class="grid"/>'
        f'<line x1="{pad_l}" y1="{pad_t + ph}" x2="{pad_l + pw}" '
        f'y2="{pad_t + ph}" class="grid"/>')
    dots = ""
    if rows:
        dots = "".join(
            f'<circle class="loss-dot" data-i="{r["idx"]}" '
            f'cx="{pad_l + (r["idx"] - 1) / max(n - 1, 1) * pw:.1f}" '
            f'cy="{pad_t + ph / 2:.1f}" r="7" tabindex="0" '
            f'aria-label="sample {r["idx"]} {_esc(r["slice_id"])}"/>'
            for r in rows)
    svg = (
        f'<svg id="loss-svg" viewBox="0 0 {w} {h}" width="100%" '
        f'style="max-width:{w}px;display:block" role="img" '
        'aria-label="estimation loss over time">'
        f"{axis}{''.join(layers)}"
        f'<rect id="loss-hit" x="{pad_l}" y="{pad_t}" width="{pw}" '
        f'height="{ph}" fill="transparent"/>'
        f"{dots}</svg>")
    payload = [{"idx": r["idx"], "date": r["date"],
                "slice_id": r["slice_id"], "track_id": r["track_id"],
                "rclass": r["resource_class"], "est": round(r["est_min"], 2),
                "cal": round(r["cal_pred"], 2),
                "actual": round(r["actual_min"], 2)}
               for r in rows]
    series = {key: {"raw": [r[raw_k] for r in rows],
                    "cal": [r[cal_k] for r in rows]}
              for key, (raw_k, cal_k) in _SERIES_OF.items()}
    return svg, {"samples": payload, "series": series}


def _scatter_svg(rows: list[dict]) -> str:
    """Predicted-vs-actual parity scatter with y=x diagonal and 25% band."""
    w, h, pad_l, pad_t, pad_b = 560, 380, 56, 14, 44
    pw, ph = w - pad_l - 14, h - pad_t - pad_b
    vmax = max([r["est_min"] for r in rows]
               + [r["cal_pred"] for r in rows]
               + [r["actual_min"] for r in rows] + [1.0]) * 1.06
    def xy(pred: float, actual: float) -> tuple[float, float]:
        return (pad_l + pred / vmax * pw, pad_t + ph - actual / vmax * ph)
    x0, y0 = xy(0, 0)
    x1, y1 = xy(vmax, vmax)
    lo0x, lo0y = xy(0, 0)
    lo1x, lo1y = xy(vmax, 0.75 * vmax)
    hi1x, hi1y = xy(vmax, 1.25 * vmax)
    parts = [
        f'<svg viewBox="0 0 {w} {h}" width="100%" '
        f'style="max-width:{w}px;display:block" role="img" '
        'aria-label="predicted versus actual parity scatter">',
        f'<line x1="{x0:.1f}" y1="{y0:.1f}" x2="{x1:.1f}" y2="{y1:.1f}" '
        'stroke="#64748b" stroke-width="1.4"/>',
        f'<line x1="{lo0x:.1f}" y1="{lo0y:.1f}" x2="{lo1x:.1f}" '
        f'y2="{lo1y:.1f}" stroke="#94a3b8" stroke-width="1" '
        'stroke-dasharray="4 3"/>',
        f'<line x1="{lo0x:.1f}" y1="{lo0y:.1f}" x2="{hi1x:.1f}" '
        f'y2="{hi1y:.1f}" stroke="#94a3b8" stroke-width="1" '
        'stroke-dasharray="4 3"/>',
        f'<text x="{x1:.1f}" y="{y1 - 6:.1f}" class="ax">y = x</text>',
    ]
    # Note [B3 single-pass scatter layers]: the old code walked ``rows``
    # twice (raw layer, then calibrated layer). One pass appends to two
    # builders that are concatenated in the same order, so the SVG keeps
    # every raw circle before every calibrated circle, byte for byte.
    raw_circles: list[str] = []
    cal_circles: list[str] = []
    for r in rows:
        rx, ry = xy(r["est_min"], r["actual_min"])
        raw_circles.append(
            f'<circle cx="{rx:.1f}" cy="{ry:.1f}" r="3.2" '
            'fill="#94a3b8" fill-opacity="0.45">'
            f"<title>{_esc(r['slice_id'])}: est {r['est_min']:.0f}m, "
            f"actual {r['actual_min']:.0f}m</title></circle>")
        cx, cy = xy(r["cal_pred"], r["actual_min"])
        cal_label = f"{r['cal_pred']:.1f}"
        cal_circles.append(
            f'<circle cx="{cx:.1f}" cy="{cy:.1f}" r="4" '
            f'fill="{_CLASS_COLORS[r["resource_class"]]}" '
            'stroke="#ffffff" stroke-width="0.8">'
            f"<title>{_esc(r['slice_id'])} [{_esc(r['track_id'])}]: "
            f"cal {_esc(cal_label)}m, actual "
            f"{r['actual_min']:.0f}m</title></circle>")
    parts.extend(raw_circles)
    parts.extend(cal_circles)
    for frac, label in ((0.0, "0"), (0.5, f"{vmax / 2:.0f}"),
                        (1.0, f"{vmax:.0f}")):
        gx = pad_l + frac * pw
        gy = pad_t + ph - frac * ph
        parts.append(
            f'<line x1="{gx:.1f}" y1="{pad_t}" x2="{gx:.1f}" '
            f'y2="{pad_t + ph}" class="grid"/>'
            f'<line x1="{pad_l}" y1="{gy:.1f}" x2="{pad_l + pw}" '
            f'y2="{gy:.1f}" class="grid"/>'
            f'<text x="{gx:.1f}" y="{pad_t + ph + 16}" class="ax" '
            f'text-anchor="middle">{label}</text>'
            f'<text x="{pad_l - 8}" y="{gy + 4:.1f}" class="ax" '
            f'text-anchor="end">{label}</text>')
    parts.append(
        f'<text x="{pad_l + pw / 2:.0f}" y="{h - 4}" class="ax" '
        'text-anchor="middle">predicted minutes (raw faded, '
        "calibrated solid)</text>")
    parts.append("</svg>")
    return "".join(parts)


CSS = """:root {
  --bg-page: #f8fafc;
  --bg-surface: #ffffff;
  --bg-subtle: #f1f5f9;
  --bg-hover: #f8fafc;
  --border-hairline: #e2e8f0;
  --border-strong: #cbd5e1;
  --text-primary: #0f172a;
  --text-secondary: #475569;
  --text-muted: #64748b;
  --accent-engine: #0d9488;
  --accent-prod: #2563eb;
  --shadow-card: 0 1px 2px rgba(15, 23, 42, 0.04);
}
[data-theme="dark"] {
  --bg-page: #0b1120;
  --bg-surface: #111827;
  --bg-subtle: #0f172a;
  --bg-hover: #1e293b;
  --border-hairline: #1f2937;
  --border-strong: #334155;
  --text-primary: #f1f5f9;
  --text-secondary: #cbd5e1;
  --text-muted: #94a3b8;
  --accent-engine: #14b8a6;
  --accent-prod: #3b82f6;
  --shadow-card: none;
}
* { box-sizing: border-box; }
body { margin: 0; background: var(--bg-page); color: var(--text-primary);
  font-family: system-ui, -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif;
  font-size: 14px; line-height: 1.45; }
.mono, .k-val, td.num { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
.shell { max-width: 1440px; margin: 0 auto; padding: 20px 24px 36px; box-sizing: border-box; }
header.topbar { display: flex; justify-content: space-between; align-items: flex-end; gap: 16px;
  border-bottom: 1px solid var(--border-hairline); padding-bottom: 14px; margin-bottom: 18px; flex-wrap: wrap; }
header.topbar h1 { font-size: 22px; font-weight: 700; letter-spacing: -0.015em; margin: 0 0 4px; }
header.topbar .sub { color: var(--text-muted); font-size: 13px; margin: 2px 0 0; }
header.topbar .meta { color: var(--text-muted); font-size: 13px; margin: 4px 0 0;
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
.nav { display: flex; gap: 8px; align-items: center; flex-wrap: wrap; flex: 1 1 auto; }
.nav a, .nav button { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; padding: 5px 12px; font-size: 12px;
  text-decoration: none; cursor: pointer; font-family: inherit; }
.nav a:hover, .nav button:hover { background: var(--bg-hover); color: var(--text-primary); }
.nav .theme-toggle { margin-left: auto; display: inline-flex; align-items: center;
  justify-content: center; width: 30px; height: 28px; padding: 0; }
.ico-sun { display: none; } [data-theme="dark"] .ico-sun { display: block; }
[data-theme="dark"] .ico-moon { display: none; }
section h2 { font-size: 13px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.05em;
  color: var(--text-secondary); margin: 26px 0 10px; display: flex; justify-content: space-between;
  align-items: baseline; gap: 12px; }
section h2 .side { font-weight: 400; text-transform: none; letter-spacing: 0; font-size: 12px;
  color: var(--text-muted); }
.kpi-grid { display: grid; grid-template-columns: repeat(3, minmax(0, 1fr)); gap: 12px; }
@media (max-width: 960px) { .kpi-grid { grid-template-columns: repeat(2, 1fr); } }
.card { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 14px 16px; box-shadow: var(--shadow-card); }
.k-label { font-size: 11px; font-weight: 600; text-transform: uppercase; letter-spacing: 0.04em;
  color: var(--text-muted); margin-bottom: 6px; }
.k-val { font-size: 24px; font-weight: 700; line-height: 1.15; font-variant-numeric: tabular-nums; }
.k-sub { font-size: 12px; color: var(--text-secondary); margin-top: 4px; font-variant-numeric: tabular-nums; }
table { border-collapse: collapse; width: 100%; font-size: 12.5px; }
th { font-size: 11px; text-transform: uppercase; letter-spacing: 0.04em; color: var(--text-muted);
  text-align: left; padding: 6px 8px; border-bottom: 1px solid var(--border-strong); }
td { padding: 6px 8px; border-bottom: 1px solid var(--border-hairline); vertical-align: top; }
td.num, th.num { text-align: right; font-variant-numeric: tabular-nums; }
tr:last-child td { border-bottom: 0; }
.controls { display: flex; gap: 8px; align-items: center; flex-wrap: wrap; margin-bottom: 10px; }
.controls button { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; padding: 4px 12px; font-size: 12px;
  cursor: pointer; font-family: inherit; font-variant-numeric: tabular-nums; }
.controls button.on { background: var(--text-primary); color: var(--bg-surface);
  border-color: var(--text-primary); }
.legend { margin-left: auto; font-size: 12px; color: var(--text-muted); display: flex; gap: 12px; }
.sw { display: inline-block; width: 10px; height: 10px; border-radius: 2px; margin-right: 5px;
  vertical-align: baseline; }
.ax { font-size: 11px; fill: var(--text-muted); font-variant-numeric: tabular-nums; }
.grid { stroke: var(--border-hairline); stroke-width: 1; }
.loss-dot { fill: transparent; }
.loss-dot:focus { fill: var(--accent-engine); fill-opacity: 0.25; outline: none; }
#loss-tip { position: fixed; display: none; z-index: 50; max-width: 420px;
  background: var(--bg-surface); color: var(--text-primary);
  border: 1px solid var(--border-strong); border-radius: 8px; padding: 10px 12px;
  box-shadow: 0 8px 24px rgba(15, 23, 42, 0.18); font-size: 12px; pointer-events: none; }
#loss-tip .ct-meta { display: flex; gap: 8px; align-items: center; flex-wrap: wrap;
  color: var(--text-muted); font-size: 11px; margin: 6px 0;
  font-variant-numeric: tabular-nums; }
#loss-tip .ct-subj { font-weight: 650; }
#loss-tip .mono { font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-variant-numeric: tabular-nums; }
footer { margin-top: 26px; color: var(--text-muted); font-size: 12px; }
"""

JS = """var root=document.documentElement;
function theme(){var s=null;try{s=localStorage.getItem('ghc_jvm_theme')}catch(e){}
if(!s){s=(window.matchMedia&&matchMedia('(prefers-color-scheme: dark)').matches)?'dark':'light'}
root.setAttribute('data-theme',s==='dark'?'dark':'light')}
function toggle(){var d=root.getAttribute('data-theme')==='dark'?'light':'dark';
root.setAttribute('data-theme',d);try{localStorage.setItem('ghc_jvm_theme',d)}catch(e){}}
theme();
var cur='cum_mae';
function setM(m){cur=m;
document.querySelectorAll('#loss-svg g[data-m]').forEach(function(g){
g.style.display=g.getAttribute('data-m')===m?'':'none'});
document.querySelectorAll('.metric-toggle button').forEach(function(b){
var on=b.getAttribute('data-m')===m;b.classList.toggle('on',on);
b.setAttribute('aria-pressed',on?'true':'false')})}
document.querySelectorAll('.metric-toggle button').forEach(function(b){
b.addEventListener('click',function(){setM(b.getAttribute('data-m'))})});
var tip=document.getElementById('loss-tip'),hit=document.getElementById('loss-hit');
function esc(s){return String(s==null?'':s).replace(/[&<>"]/g,function(c){return c==='&'?'&amp;':c==='<'?'&lt;':c==='>'?'&gt;':'&quot;'})}
function place(x,y){if(!tip)return;tip.style.display='block';var r=tip.getBoundingClientRect(),W=document.documentElement.clientWidth,H=document.documentElement.clientHeight;tip.style.left=Math.max(8,Math.min(x+12,W-r.width-8))+'px';tip.style.top=Math.max(8,Math.min(y+12,H-r.height-8))+'px'}
function hideTip(){if(tip)tip.style.display='none'}
function showSample(i,x,y){var s=(window.EST_DATA&&EST_DATA.samples[i])||null;if(!s){hideTip();return}var rw=EST_DATA.series[cur].raw[i],cw=EST_DATA.series[cur].cal[i];tip.innerHTML='<div class="ct-subj">'+esc(s.slice_id)+'</div><div>'+esc(s.track_id)+' ['+esc(s.rclass)+']</div><div class="ct-meta"><span class="mono">'+esc(s.date)+'</span><span>est '+esc(s.est)+'m</span><span>cal '+esc(s.cal)+'m</span><span>actual '+esc(s.actual)+'m</span></div><div class="mono">raw '+rw.toFixed(3)+' vs cal '+cw.toFixed(3)+' (delta '+(rw-cw).toFixed(3)+')</div>';place(x,y)}
function idxAt(e){var svg=document.getElementById('loss-svg');if(!svg||!window.EST_DATA)return -1;var r=svg.getBoundingClientRect();var px=(e.clientX-r.left)/r.width*940;var n=EST_DATA.samples.length;var f=(px-64)/862*(n-1);var i=Math.round(f);return (i>=0&&i<n)?i:-1}
if(hit){hit.addEventListener('mousemove',function(e){var i=idxAt(e);if(i<0){hideTip();return}showSample(i,e.clientX,e.clientY)});hit.addEventListener('mouseleave',hideTip)}
document.querySelectorAll('.loss-dot').forEach(function(d){d.addEventListener('mouseenter',function(e){showSample(+d.getAttribute('data-i')-1,e.clientX,e.clientY)});d.addEventListener('mousemove',function(e){showSample(+d.getAttribute('data-i')-1,e.clientX,e.clientY)});d.addEventListener('mouseleave',hideTip);d.addEventListener('focus',function(){var b=d.getBoundingClientRect();showSample(+d.getAttribute('data-i')-1,b.left,b.bottom)});d.addEventListener('blur',hideTip)});setM('cum_mae');"""


def _f(value: object, digits: int = 2) -> str:
    try:
        number = float(value)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return "n/a"
    if not math.isfinite(number):
        return "n/a"
    return f"{number:.{digits}f}"


def render_kpi_strip(summary: dict) -> str:
    n = summary["samples"]
    if not n:
        return ('<div class="kpi-grid"><div class="card"><div class="k-label">'
                "Total Samples</div>"
                '<div class="k-val">0</div>'
                '<div class="k-sub">no valid calibration records</div>'
                "</div></div>")
    mults = " &middot; ".join(
        (f"{c} {_f(summary['per_class'][c]['mult'])}x"
         + (" (guarded)" if summary['per_class'][c].get("guarded_fallback")
            else ""))
        for c in RESOURCE_CLASSES)
    cards = [
        ("Total Samples", f"{n}",
         f"{_esc(summary['date_from'])} to {_esc(summary['date_to'])}"),
        ("MAE Raw vs Calibrated",
         f"{_f(summary['raw_mae'], 1)}m vs {_f(summary['cal_mae'], 1)}m",
         f"{_f(summary['mae_improve_pct'], 1)}% lower with walk-forward"),
        ("Mean Log-Ratio Loss",
         f"{_f(summary['raw_ll'], 3)} vs {_f(summary['cal_ll'], 3)}",
         "scale-invariant symmetric loss"),
        ("RMSE Raw vs Calibrated",
         f"{_f(summary['raw_rmse'], 1)}m vs {_f(summary['cal_rmse'], 1)}m",
         "cumulative root-mean-square error"),
        ("Within-25% Hit Rate",
         f"{_f(100.0 * summary['raw_hit'], 1)}% vs "
         f"{_f(100.0 * summary['cal_hit'], 1)}%",
         "fraction with 0.75 &lt;= actual/pred &lt;= 1.25"),
        ("R² Raw vs Calibrated",
         f"{_f(summary['r2_raw'])} vs {_f(summary['r2_cal'])}",
         "1 − SS_res/SS_tot over actuals, target → 1.0"),
        ("Rolling-20 Median |log-ratio|",
         f"{_f(summary['roll20_raw_med_ll'], 3)} vs "
         f"{_f(summary['roll20_cal_med_ll'], 3)}",
         "outlier-resistant median |ln(actual/pred)|, last ≤20 samples"),
        ("Current Per-Class Multipliers (Guarded)", mults,
         "trusted median actual/est; guarded classes stay 1.0x"),
    ]
    return ('<div class="kpi-grid">' + "".join(
        f'<div class="card"><div class="k-label">{_esc(label)}</div>'
        f'<div class="k-val">{value}</div>'
        f'<div class="k-sub">{sub}</div></div>'
        for label, value, sub in cards) + "</div>")


def render_guard_note(summary: dict) -> str:
    """Human-readable Lane 93 guard note (empty when nothing is guarded)."""
    guarded = [(c, summary["per_class"][c]) for c in RESOURCE_CLASSES
               if summary["per_class"][c].get("guarded_fallback")]
    if not guarded:
        return ("<p class=\"k-sub\">Guarded calibration (Lane 93): every "
                "class meets the 15-sample / cal-improves bar; all "
                "multipliers are trusted.</p>")
    bits = []
    for c, pc in guarded:
        bits.append(
            f"{c} 1.00x guarded ({_esc(pc.get('guard_reason') or '')}; "
            f"unguarded median would be {_f(pc.get('unguarded_mult'))}x)")
    return ("<p class=\"k-sub\" title=\"A guarded class keeps mult = 1.0 "
            "until it has 15+ samples AND its calibrated MAE beats raw MAE.\">"
            "Guarded calibration (Lane 93): "
            + "; ".join(bits) + ".</p>")


def render_class_table(summary: dict) -> str:
    rows = []
    for c in RESOURCE_CLASSES:
        pc = summary["per_class"][c]
        if pc.get("guarded_fallback"):
            tip = (f"Guarded fallback (Lane 93): {pc.get('guard_reason')}; "
                   f"unguarded median would be "
                   f"{_f(pc.get('unguarded_mult'))}x; using 1.00x")
            mult_cell = (f"<td class=\"num\" title=\"{_esc(tip)}\">"
                         f"{_f(pc['mult'])} (guarded)</td>")
        else:
            mult_cell = f"<td class=\"num\">{_f(pc['mult'])}</td>"
        rows.append(
            f"<tr><td><span class=\"mono\">{c}</span></td>"
            f"<td class=\"num\">{int(pc['samples'])}</td>"
            f"{mult_cell}"
            f"<td class=\"num\">{_f(pc['raw_mae'], 1)}</td>"
            f"<td class=\"num\">{_f(pc['cal_mae'], 1)}</td>"
            f"<td class=\"num\">{_f(pc['mean_bias'], 1)}</td>"
            f"<td class=\"num\">{_f(pc['min_ratio'])} / "
            f"{_f(pc['max_ratio'])}</td></tr>")
    return (
        "<table><thead><tr><th>Class</th><th class=\"num\">N</th>"
        "<th class=\"num\">Multiplier</th><th class=\"num\">Raw MAE (m)</th>"
        "<th class=\"num\">Cal MAE (m)</th>"
        "<th class=\"num\">Mean Bias actual-cal (m)</th>"
        "<th class=\"num\">Min / Max Ratio</th></tr></thead><tbody>"
        + "".join(rows) + "</tbody></table>"
        + render_guard_note(summary))


def render_ledger(rows: list[dict]) -> str:
    body = []
    for r in rows:
        body.append(
            f"<tr><td class=\"num\">{r['idx']}</td>"
            f"<td class=\"mono\">{_esc(r['date'])}</td>"
            f"<td class=\"mono\">{_esc(r['slice_id'])}</td>"
            f"<td>{_esc(r['track_id'])}</td>"
            f"<td class=\"mono\">{_esc(r['resource_class'])}</td>"
            f"<td class=\"num\">{r['est_min']:.0f}</td>"
            f"<td class=\"num\">{r['cal_pred']:.1f}</td>"
            f"<td class=\"num\">{r['actual_min']:.0f}</td>"
            f"<td class=\"num\">{r['actual_min'] / r['est_min']:.2f}</td>"
            f"<td class=\"num\">{r['raw_abs']:.1f}</td>"
            f"<td class=\"num\">{r['cal_abs']:.1f}</td>"
            f"<td class=\"num\">{r['cal_ll']:.3f}</td></tr>")
    return (
        "<table><thead><tr><th class=\"num\">#</th><th>Date</th>"
        "<th>Slice</th><th>Track</th><th>Class</th>"
        "<th class=\"num\">Est (m)</th><th class=\"num\">Cal Est (m)</th>"
        "<th class=\"num\">Actual (m)</th><th class=\"num\">Ratio</th>"
        "<th class=\"num\">Raw Abs Err</th><th class=\"num\">Cal Abs Err</th>"
        "<th class=\"num\">Log-Loss (cal)</th></tr></thead><tbody>"
        + ("".join(body) if body else
           '<tr><td colspan="12" class="k-sub">No valid samples.</td></tr>')
        + "</tbody></table>")


def render_html(generated: str, rows: list[dict], summary: dict,
                data: dict) -> str:
    loss_svg, _ = _loss_svg(rows)
    data_json = json.dumps(data, sort_keys=True).replace("</", "<\\/")
    metric_btns = "".join(
        f'<button data-m="{key}" class="{"on" if key == "cum_mae" else ""}" '
        f'aria-pressed="{"true" if key == "cum_mae" else "false"}">'
        f"{_esc(label)}</button>" for key, label in _METRICS)
    class_dots = "".join(
        f'<span><span class="sw" style="background:{_CLASS_COLORS[c]}">'
        f"</span>{c}</span>" for c in RESOURCE_CLASSES)
    topbar = (
        "<header class=\"topbar cockpit-header\"><div>"
        "<h1>Estimation Model and Loss Over Time</h1>"
        "<p class=\"sub\">Walk-forward calibration of planning estimates "
        "against completed work</p>"
        f"<p class=\"meta\">Generated {_esc(generated)} &middot; "
        f"{summary['samples']} samples</p></div></header>")
    return (
        "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
        "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
        "<title>Estimation Model and Loss Over Time</title>\n<style>\n" + CSS
        + "\n" + _chrome_css()
        + "\n</style>\n</head>\n<body>\n<script>try{var s=null;try{s=localStorage.getItem("
        "'ghc_jvm_theme')}catch(e){}if(s){document.documentElement.setAttribute("
        "'data-theme',s)}}catch(e){}try{if(location.protocol!=='file:')document.documentElement.setAttribute('data-live','1')}catch(e){}</script>\n"
        + _render_cockpit_nav("estimation") + "\n"
        f'<div class="shell cockpit-page">{topbar}'
        '<section><h2>Key Metrics <span class="side">walk-forward, zero '
        "lookahead; multipliers need 3+ same-class priors</span></h2>"
        f"{render_kpi_strip(summary)}</section>"
        '<section><h2>Estimation Loss Over Time <span class="side">raw '
        "dashed vs walk-forward calibrated solid</span></h2>"
        '<div class="card">'
        "<p class=\"k-sub\">Error/loss curves — lower → 0 is better; "
        "cumulative averages retain early outliers.</p>"
        '<div class="controls metric-toggle">'
        f"{metric_btns}"
        '<span class="legend"><span><span class="sw" '
        'style="background:#94a3b8"></span>Raw (est)</span><span>'
        '<span class="sw" style="background:#0d9488"></span>'
        "Calibrated</span></span></div>"
        f"{loss_svg}"
        '<div id="loss-tip" role="tooltip"></div></div></section>'
        '<section><h2>Predicted vs Actual Parity <span class="side">'
        "raw faded, calibrated solid by class, y = x with 25% band</span></h2>"
        '<div class="card"><div class="controls">'
        f'<span class="legend">{class_dots}</span></div>'
        f"{_scatter_svg(rows)}</div></section>"
        '<section><h2>Per-Class Calibration Summary <span class="side">'
        "guarded multiplier: 15+ samples and cal MAE beats raw MAE, "
        "else 1.0x</span></h2>"
        f'<div class="card">{render_class_table(summary)}</div></section>'
        '<section><h2>Chronological Sample Ledger <span class="side">'
        "walk-forward order; file order breaks same-day ties</span></h2>"
        f'<div class="card">{render_ledger(rows)}</div></section>'
        "<footer>Deterministic zero-LLM render of estimate-calibration.json. "
        'Sibling view: <a href="project-dashboard.html">project-dashboard.html'
        "</a>.</footer></div>\n"
        f"<script>window.EST_DATA={data_json};\n" + JS + "\n</script>\n"
        "<script>\n" + _theme_toggle_js() + "\n</script>\n"
        "<script>\n" + _redact_toggle_js() + "\n</script>\n"
        "<script>\n" + _live_client_js() + "\n</script>\n"
        "<script>\n" + _annotate_client_js() + "\n</script>\n"
        "</body>\n</html>\n")


def render_snapshot(generated: str, rows: list[dict], summary: dict,
                    total_records: int) -> dict:
    return {
        "schema_version": SCHEMA_VERSION,
        "generated_utc": generated,
        "source": {"file": str(CALIB_REL),
                   "total_records": total_records,
                   "valid_samples": len(rows)},
        "summary": {
            "samples": summary["samples"],
            "raw_mae": summary["raw_mae"],
            "cal_mae": summary["cal_mae"],
            "mae_improve_pct": summary["mae_improve_pct"],
            "raw_ll": summary["raw_ll"],
            "cal_ll": summary["cal_ll"],
            "raw_rmse": summary["raw_rmse"],
            "cal_rmse": summary["cal_rmse"],
            "raw_hit": summary["raw_hit"],
            "cal_hit": summary["cal_hit"],
            "r2_raw": summary.get("r2_raw"),
            "r2_cal": summary.get("r2_cal"),
            "roll20_raw_med_ll": summary.get("roll20_raw_med_ll"),
            "roll20_cal_med_ll": summary.get("roll20_cal_med_ll"),
            "p50_ratio": summary.get("p50_ratio"),
            "p80_ratio": summary.get("p80_ratio"),
            "date_from": summary["date_from"],
            "date_to": summary["date_to"],
            "per_class": summary["per_class"],
        },
        "rows": [
            {
                "idx": r["idx"], "date": r["date"],
                "slice_id": r["slice_id"], "track_id": r["track_id"],
                "resource_class": r["resource_class"],
                "est_min": r["est_min"], "mult": r["mult"],
                "guarded": bool(r.get("guarded", False)),
                "cal_pred": r["cal_pred"], "actual_min": r["actual_min"],
                "ratio": r["ratio"], "raw_abs": r["raw_abs"],
                "cal_abs": r["cal_abs"], "raw_ll": r["raw_ll"],
                "cal_ll": r["cal_ll"], "raw_hit": r["raw_hit"],
                "cal_hit": r["cal_hit"], "cum_raw_mae": r["cum_raw_mae"],
                "cum_cal_mae": r["cum_cal_mae"],
                "cum_raw_rmse": r["cum_raw_rmse"],
                "cum_cal_rmse": r["cum_cal_rmse"],
                "cum_raw_ll": r["cum_raw_ll"],
                "cum_cal_ll": r["cum_cal_ll"],
                "cum_raw_hit": r["cum_raw_hit"],
                "cum_cal_hit": r["cum_cal_hit"],
                "roll_raw_mae": r["roll_raw_mae"],
                "roll_cal_mae": r["roll_cal_mae"],
            }
            for r in rows
        ],
    }


def audit_rows(rows: list[dict], summary: dict) -> list[str]:
    """Audit walk-forward consistency: zero lookahead, exact running math.

    Replays the calibration rule (multiplier from strictly prior same-class
    ratios, clamped) and the running/rolling aggregates, and cross-checks
    the per-class summary. Returns a list of problems (empty when clean).
    """
    problems: list[str] = []
    priors: dict[str, list[float]] = {c: [] for c in RESOURCE_CLASSES}
    # Note [B3 hoisted per-class guard map]: the old code rebuilt this
    # view from ``summary`` for every ledger row. It is loop-invariant,
    # so one build serves the whole audit with identical lookups.
    per_map = ((summary.get("per_class") or {})
               if isinstance(summary, dict) else {})
    # Note [B3 single-pass audit bucketing]: the tail per-class check
    # filtered ``rows`` once per class; rows are bucketed here in order
    # so the tail loop reuses the same per-class lists with no rescan.
    audit_by_class: dict[str, list[dict]] = {
        c: [] for c in RESOURCE_CLASSES}
    cum = {"raw_abs": 0.0, "cal_abs": 0.0, "raw_sq": 0.0, "cal_sq": 0.0,
           "raw_ll": 0.0, "cal_ll": 0.0, "raw_hit": 0, "cal_hit": 0}
    for pos, r in enumerate(rows, start=1):
        if r.get("idx") != pos:
            problems.append(f"row {pos}: idx is {r.get('idx')!r}")
        rclass = r.get("resource_class")
        if rclass not in RESOURCE_CLASSES:
            problems.append(f"row {pos}: unknown class {rclass!r}")
            continue
        # Every classed row joins its audit bucket here (before the
        # numeric `continue`s below) so the tail check sees exactly the
        # rows the old per-class filter would have collected. The key is
        # resolved to the canonical member so exotic equality-only
        # values (which passed the ``in`` test above) stay bucketable.
        bucket_key = (rclass if isinstance(rclass, str)
                      else next(c for c in RESOURCE_CLASSES if c == rclass))
        audit_by_class[bucket_key].append(r)
        try:
            est = float(r["est_min"])
            actual = float(r["actual_min"])
            mult = float(r["mult"])
            cal = float(r["cal_pred"])
        except (TypeError, ValueError, KeyError):
            problems.append(f"row {pos}: non-numeric estimate fields")
            continue
        if not all(math.isfinite(v)
                   for v in (est, actual, mult, cal)) or est <= 0:
            problems.append(f"row {pos}: non-finite/non-positive estimate")
            continue
        guarded_here = bool((per_map.get(rclass) or {})
                            .get("guarded_fallback", False))
        if guarded_here:
            want_mult = 1.0
        else:
            want_mult = (_clamp_mult(_median(priors[rclass]))
                         if len(priors[rclass]) >= MIN_PRIORS else 1.0)
        if not math.isclose(mult, want_mult, rel_tol=1e-9, abs_tol=1e-12):
            problems.append(
                f"row {pos} ({r.get('slice_id')}): mult {mult} != "
                f"prior-only {want_mult}")
        if not math.isclose(cal, est * want_mult,
                            rel_tol=1e-9, abs_tol=1e-12):
            problems.append(f"row {pos}: cal_pred != est * mult")
        raw_abs = abs(actual - est)
        cal_abs = abs(actual - cal)
        cum["raw_abs"] += raw_abs
        cum["cal_abs"] += cal_abs
        cum["raw_sq"] += (actual - est) ** 2
        cum["cal_sq"] += (actual - cal) ** 2
        try:
            raw_ll = abs(math.log(actual / est))
            cal_ll = abs(math.log(actual / cal))
        except (ValueError, ZeroDivisionError):
            problems.append(f"row {pos}: log of non-positive ratio")
            continue
        cum["raw_ll"] += raw_ll
        cum["cal_ll"] += cal_ll
        cum["raw_hit"] += 1 if 0.75 <= actual / est <= 1.25 else 0
        cum["cal_hit"] += 1 if 0.75 <= actual / cal <= 1.25 else 0
        window = rows[max(0, pos - ROLL_WINDOW):pos]
        for key, want in (
                ("cum_raw_mae", cum["raw_abs"] / pos),
                ("cum_cal_mae", cum["cal_abs"] / pos),
                ("cum_raw_rmse", math.sqrt(cum["raw_sq"] / pos)),
                ("cum_cal_rmse", math.sqrt(cum["cal_sq"] / pos)),
                ("cum_raw_ll", cum["raw_ll"] / pos),
                ("cum_cal_ll", cum["cal_ll"] / pos),
                ("cum_raw_hit", cum["raw_hit"] / pos),
                ("cum_cal_hit", cum["cal_hit"] / pos),
                ("roll_raw_mae", sum(w["raw_abs"] for w in window)
                 / len(window)),
                ("roll_cal_mae", sum(w["cal_abs"] for w in window)
                 / len(window))):
            try:
                got = float(r[key])
            except (TypeError, ValueError, KeyError):
                problems.append(f"row {pos}: missing aggregate {key}")
                continue
            if not math.isclose(got, want, rel_tol=1e-9, abs_tol=1e-12):
                problems.append(f"row {pos}: {key}={got} != {want}")
        priors[rclass].append(actual / est)
    per = (summary.get("per_class") or {}) if isinstance(summary, dict) else {}
    counted = sum(int((per.get(c) or {}).get("samples") or 0)
                  for c in RESOURCE_CLASSES)
    if counted != len(rows):
        problems.append(
            f"per-class samples sum to {counted}, ledger has {len(rows)}")
    for c in RESOURCE_CLASSES:
        entry = per.get(c) or {}
        sub = audit_by_class[c]
        if not sub:
            continue
        ratios = [r["actual_min"] / r["est_min"] for r in sub
                  if isinstance(r.get("actual_min"), (int, float))
                  and isinstance(r.get("est_min"), (int, float))]
        if not ratios:
            continue
        legacy = (_clamp_mult(_median(ratios))
                  if len(sub) >= MIN_PRIORS else 1.0)
        want = 1.0 if entry.get("guarded_fallback") else legacy
        try:
            got = float(entry.get("mult"))
        except (TypeError, ValueError):
            problems.append(f"per-class {c}: non-numeric mult")
            continue
        if not math.isclose(got, want, rel_tol=1e-9, abs_tol=1e-12):
            problems.append(f"per-class {c}: mult {got} != guarded {want}")
        if entry.get("guarded_fallback") and not entry.get("guard_reason"):
            problems.append(f"per-class {c}: guarded fallback without reason")
    return problems


def render_md(generated: str, summary: dict) -> str:
    """Human-readable markdown summary (ESTIMATION-DASHBOARD.md)."""
    lines = ["# Estimation Model and Loss Over Time",
             "",
             f"Generated {generated}; walk-forward, zero lookahead.",
             ""]
    lines.append(f"- Samples: {summary['samples']} "
                 f"({summary['date_from']} to {summary['date_to']})")
    lines.append(f"- MAE raw vs calibrated: {_f(summary['raw_mae'], 1)}m "
                 f"vs {_f(summary['cal_mae'], 1)}m "
                 f"({_f(summary['mae_improve_pct'], 1)}% delta)")
    lines.append(f"- R2 raw vs calibrated: {_f(summary['r2_raw'])} "
                 f"vs {_f(summary['r2_cal'])}")
    lines.append(f"- Rolling-20 median |log-ratio| raw vs calibrated: "
                 f"{_f(summary['roll20_raw_med_ll'], 3)} vs "
                 f"{_f(summary['roll20_cal_med_ll'], 3)}")
    lines.append(f"- Overall actual/est P50 / P80: "
                 f"{_f(summary.get('p50_ratio'))} / "
                 f"{_f(summary.get('p80_ratio'))}")
    lines.append("")
    lines.append("## Per-class guarded multipliers (Lane 93)")
    lines.append("")
    lines.append("| Class | N | Mult | Raw MAE | Cal MAE | Guarded | Reason |")
    lines.append("| --- | ---: | ---: | ---: | ---: | --- | --- |")
    for c in RESOURCE_CLASSES:
        pc = summary["per_class"][c]
        lines.append(
            f"| {c} | {int(pc['samples'] or 0)} | {_f(pc['mult'])} | "
            f"{_f(pc['raw_mae'], 1)} | {_f(pc['cal_mae'], 1)} | "
            f"{'yes' if pc.get('guarded_fallback') else 'no'} | "
            f"{pc.get('guard_reason') or 'trusted'} |")
    lines.append("")
    lines.append("Guard rule: a class multiplier != 1.0x applies only with "
                 "15+ samples AND calibrated MAE <= raw MAE; otherwise "
                 "mult = 1.0x (guarded fallback).")
    lines.append("")
    return "\n".join(lines)


def check_outputs(html_text: str, snapshot: dict) -> list[str]:
    problems = []
    for name, text in (("HTML", html_text),
                       ("JSON", json.dumps(snapshot, sort_keys=True))):
        if _EMOJI_RE.search(text):
            problems.append(f"{name}: emoji/pictograph character detected")
    if _EXTERNAL_TAG_RE.search(html_text):
        problems.append("HTML: external <link>/<script> URL detected")
    if "backdrop-filter" in html_text:
        problems.append("HTML: backdrop-filter is banned")
    for token in ("linear-gradient", "radial-gradient", "conic-gradient"):
        if token in html_text:
            problems.append(f"HTML: {token} gradient is banned")
    return problems


# Note [Two-pass guarded build]: the first (unguarded) walk-forward pass
# measures whether calibration actually helps each class; the second pass
# re-scores with untrusted classes disabled (mult == 1.0 throughout), so
# headline MAE / R-squared / log-loss reflect the SHIPPED guarded model.
def build(repo: Path, calib_rel: Path = CALIB_REL
          ) -> tuple[str, list[dict], dict, dict, dict, int]:
    data = _load_json(repo / calib_rel)
    records = data.get("records") if isinstance(data, dict) else None
    total = len(records) if isinstance(records, list) else 0
    samples = collect_samples(records)
    unguarded_rows = walk_forward(samples)
    guard_info = decide_guarded_fallback(unguarded_rows)
    disabled = {c for c, d in guard_info.items()
                if d.get("guarded_fallback")}
    rows = (walk_forward(samples, disabled_classes=disabled)
            if disabled else unguarded_rows)
    summary = summarize(rows, guard_info=guard_info)
    generated = datetime.datetime.now(datetime.timezone.utc).replace(
        second=0, microsecond=0).strftime("%Y-%m-%d %H:%M UTC")
    _loss, payload = _loss_svg(rows)
    snapshot = render_snapshot(generated, rows, summary, total)
    return generated, rows, summary, payload, snapshot, total


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Render estimation dashboard")
    ap.add_argument("--repo-root", default=".")
    ap.add_argument("--calib-json", default=str(CALIB_REL))
    ap.add_argument("--out-html", default=str(HTML_REL))
    ap.add_argument("--out-json", default=str(JSON_REL))
    ap.add_argument("--out-md", default=str(MD_REL))
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--audit-breakdown", action="store_true")
    ap.add_argument("--sync-queue", action="store_true",
                    help="ingest fresh completed remote-queue jobs into "
                    "estimate-calibration.json before rendering (fail-closed; "
                    "skipped under --check to keep it deterministic)")
    ap.add_argument("--queue-file", default=None,
                    help="override remote queue JSON path for --sync-queue "
                    "(tests use a fixture here)")
    args = ap.parse_args(argv)

    repo = Path(args.repo_root).resolve()
    if args.sync_queue and not args.check:
        # Lightweight, non-blocking, fail-closed: a missing/corrupt queue or
        # a failed ingest only prints a warning, never breaks the render.
        try:
            from scripts.ingest_calibration_samples import (
                sync_queue_into_calibration as _sync_q,
            )
        except ImportError:  # pragma: no cover - direct scripts/ execution
            try:
                from ingest_calibration_samples import (  # type: ignore
                    sync_queue_into_calibration as _sync_q,
                )
            except ImportError:
                _sync_q = None  # type: ignore[assignment]
        if _sync_q is None:
            print("sync-queue: helper unavailable; rendering without ingest")
        else:
            try:
                added = _sync_q(repo, queue_path=args.queue_file)
                print(f"sync-queue: ingested {added} new sample(s)")
            except Exception as exc:  # fail closed: stale data still renders
                print(f"sync-queue: ingest failed ({exc}); "
                      "rendering without ingest")
    elif args.sync_queue and args.check:
        print("sync-queue: skipped under --check (determinism)")
    generated, rows, summary, payload, snapshot, _total = build(repo)
    html_text = render_html(generated, rows, summary, payload)
    md_text = render_md(generated, summary)
    problems = check_outputs(html_text, snapshot)
    if args.audit_breakdown:
        problems += audit_rows(rows, summary)
    # Determinism: identical inputs must render byte-identical artifacts.
    if render_html(generated, rows, summary, payload) != html_text:
        problems.append("render is not deterministic")
    if render_md(generated, summary) != md_text:
        problems.append("markdown render is not deterministic")

    if args.check:
        if problems:
            print("estimation-dashboard --check FAILED:")
            for prob in problems:
                print(f"- {prob}")
            return 1
        print(f"estimation-dashboard --check OK ({summary['samples']} samples)")
        return 0
    if problems:
        print("estimation-dashboard FAILED:")
        for prob in problems:
            print(f"- {prob}")
        return 1
    (repo / args.out_html).write_text(html_text, encoding="utf-8")
    (repo / args.out_json).write_text(
        json.dumps(snapshot, indent=2, sort_keys=True) + "\n",
        encoding="utf-8")
    (repo / args.out_md).write_text(md_text, encoding="utf-8")
    print(f"wrote {args.out_html}, {args.out_json}, {args.out_md}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
