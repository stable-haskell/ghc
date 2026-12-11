#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""NoFib multi-speed (fast/norm/slow) input-size/time scaling visualizations.

Reads ``docs/reports/nofib-scaling-multibackend.json`` (produced by the
``native-hs/driver/`` Haskell harness plus the JVM
``fast``/``norm``/``slow`` NoFib summaries from ``perf-history.json``)
and renders:

- ONE unified ``fast -> norm -> slow`` geomean-ratio SVG (log10 ratio
  vs Native, one color-coded polyline per runtime/backend with
  continuous ``N/M`` opacity weighting), plus a single compact
  per-program grouped-ratio view toggled inline in the same card,
- GFM ``fast`` / ``norm`` / ``slow`` tables for ``PERF-DASHBOARD.md``.

Legacy stratified per-tier SVGs (``render_tier_svg``) and the
twelve-panel small-multiples grid (``render_scaling_grid_svg``) are
kept as backward-compatible helpers but are no longer embedded in the
dashboard section.

Visual identity mirrors ``scripts/perf_dashboard.py`` (read-only
dependency): the same Okabe-Ito-inspired backend colors, system-ui type,
``#e5e7eb`` gridlines, and ``data-backend`` / ``data-family`` hooks so
the dashboard's existing ``.backend-filters`` pills toggle these charts
with zero extra wiring. An additional ``data-backend-family`` attribute
is emitted on every series group for forward compatibility.

No third-party or CDN dependencies: the metric toggle is self-contained
vanilla JS flipping ``<g data-metric=...>`` visibility.

The ``--build`` entry point (see :func:`build_nofib_scaling_dataset`)
is RETIRED under INV-TEST-004 (Lane 100) and fails closed: it used to
deterministically assemble ``docs/reports/nofib-scaling-multibackend.json``
from ``NofibScalingRunner`` cells plus ``docs/reports/perf-history.json``
(JVM Temurin/GraalVM) and the CLR / WasmGC / LLVM single-point summaries
by multiplying native means with projected ratios.
"""

from __future__ import annotations

import json
import math
from collections.abc import Iterable
from pathlib import Path
from xml.sax.saxutils import escape as xml_escape

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_SCALING_JSON = ROOT / "docs" / "reports" / "nofib-scaling-multibackend.json"

SPEEDS = ("fast", "norm", "slow")

# Display series in backend-legend order. Colors are synced read-only
# with BACKENDS in scripts/perf_dashboard.py (Temurin/GraalVM keep their
# historical dashboard colors; Native is the #6b7280/#e5e7eb baseline).
SERIES = (
    ("native", "Native (ghc -O2)", "#6b7280", "native"),
    ("jvm_temurin", "JVM \u00b7 Temurin 25", "#0f766e", "jvm"),
    ("jvm_graalvm", "JVM \u00b7 GraalVM 25", "#7c3aed", "jvm"),
    ("clr", "CLR \u00b7 CoreCLR 10", "#0072b2", "clr"),
    ("wasmgc", "WasmGC \u00b7 Wasmtime 47", "#cc79a7", "wasm"),
    ("llvm", "LLVM \u00b7 Phase B", "#009e73", "llvm"),
)
SERIES_KEYS = tuple(key for key, _label, _color, _family in SERIES)
SERIES_INFO = {key: {"label": label, "color": color, "family": family}
               for key, label, color, family in SERIES}

# Historical dashboard series keys -> canonical variant keys
# (``scripts/compiler_variants.py`` / COMPILER-VARIANTS.md). The
# series keys stay for rendering/back-compat; provenance and new
# consumers must use the canonical spelling.
CANONICAL_SERIES_VARIANTS = {
    "native": "stock",
    "jvm_temurin": "temurin-jar",
    "jvm_graalvm": "graal-jar",
    "clr": "ghc-ng-clr",
    "wasmgc": "ghc-ng-wasmgc",
    "llvm": "ghc-ng-llvm",
}


def canonical_variant_for_series(series_key: str) -> str:
    """Canonical variant key for a series key; raises on unknown keys."""
    try:
        canonical = CANONICAL_SERIES_VARIANTS[series_key]
    except KeyError:
        raise ValueError(
            f"unknown series key {series_key!r}: want one of "
            f"{', '.join(sorted(CANONICAL_SERIES_VARIANTS))}") from None
    import compiler_variants as _cv  # scripts dir is on sys.path
    if canonical not in _cv.VARIANT_BY_KEY:
        raise ValueError(f"series key {series_key!r} maps to non-canonical "
                         f"variant {canonical!r}")
    return canonical


def timing_class_for_cell(cell: dict) -> str:
    """``warm`` only when the cell notes explicitly say warm; else unspecified.

    Warm-vs-cold must never be assumed: a cell without an explicit
    warm marker (harness warmup / warm mean) reports ``unspecified``
    so renderers cannot silently present cold timings as warm.
    """
    notes = str(cell.get("notes") or "").lower()
    if "warm" in notes:
        return "warm"
    if "cold" in notes:
        return "cold"
    return "unspecified"

VALID_METHODS = frozenset({
    "native-measured",
    "perf-history",
    "single-point-ratio-projection",
    "geomean-ratio-projection",
    "unmeasured",
})


def _is_good(value: object) -> bool:
    """True for a finite positive number (guards every SVG coordinate)."""
    return (isinstance(value, (int, float))
            and not isinstance(value, bool)
            and math.isfinite(value)
            and value > 0)


def stdout_to_bytes(value: object) -> bytes | None:
    """Exact stdout bytes for parity checks; None when unverifiable.

    ``bytes``/``bytearray`` pass through verbatim and ``str`` encodes
    as UTF-8 (the JSON carrier form); every other type is refused
    rather than coerced, so a numeric or structured ``stdout`` can
    never silently compare equal to real program output.
    """
    if isinstance(value, (bytes, bytearray)):
        return bytes(value)
    if isinstance(value, str):
        return value.encode("utf-8")
    return None


def _canary_errors(cells: object) -> tuple[list[str], set[tuple[str, str, str]]]:
    """Parity + replay errors over loaded ``cells`` (never raises).

    Parity: every present non-native cell's stdout must be
    byte-exactly the native cell's stdout at the same speed; a
    missing native cell or missing/unconvertible stdout on either
    side is unverifiable and therefore an error. Replay: a backend
    (native included) whose stdout is identical across >=2 distinct
    ``input_size`` speeds is serving cached/prebaked output for
    distinct inputs. Returns ``(errors, replay_keys)`` where a
    replay key is ``(program, speed, backend)``.
    """
    errors: list[str] = []
    replay_keys: set[tuple[str, str, str]] = set()
    if not isinstance(cells, dict):
        return ["canary: cells is not a mapping"], replay_keys
    for program, speeds in cells.items():
        if not isinstance(speeds, dict):
            errors.append(f"canary parity: {program}: speeds not a mapping")
            continue
        by_backend: dict[str, list[tuple[object, bytes, str]]] = {}
        for speed, entry in speeds.items():
            if not isinstance(entry, dict):
                errors.append(f"canary parity: {program} {speed}: "
                              "entry not a mapping")
                continue
            native = entry.get("native")
            native_out = (stdout_to_bytes(native.get("stdout"))
                          if isinstance(native, dict) else None)
            for backend, cell in entry.items():
                if not isinstance(cell, dict):
                    continue
                out = stdout_to_bytes(cell.get("stdout"))
                if out is not None:
                    by_backend.setdefault(str(backend), []).append(
                        (cell.get("input_size"), out, str(speed)))
                if str(backend) == "native":
                    continue
                if native_out is None or out is None:
                    errors.append(
                        f"canary parity unverifiable: {program} {speed} "
                        f"{backend}: missing native/backend stdout")
                elif out != native_out:
                    errors.append(
                        f"canary parity: {program} {speed} {backend}: "
                        "stdout differs byte-exactly from native")
        for backend, rows in by_backend.items():
            sizes = {size for size, _out, _s in rows
                     if isinstance(size, (int, float))
                     and not isinstance(size, bool)}
            if len(sizes) >= 2 and len({out for _s, out, _sp in rows}) == 1:
                errors.append(
                    f"canary replay: {program} {backend}: identical "
                    "stdout across distinct input sizes (cached output)")
                for _size, _out, speed in rows:
                    replay_keys.add((str(program), speed, backend))
    return errors, replay_keys


def scaling_canary_errors(cells: dict) -> list[str]:
    """All INV-TEST-004 canary errors for loaded scaling ``cells``."""
    return _canary_errors(cells)[0]


def verify_scaling_canary(cells: dict) -> bool:
    """True only with >=1 non-native cell and zero canary errors.

    Requires byte-exact native/JVM stdout parity at every present
    speed and no identical-stdout replay across distinct input
    sizes; empty or malformed input fails closed to False.
    """
    errors, _keys = _canary_errors(cells)
    if errors or not isinstance(cells, dict):
        return False
    has_jvm = any(
        isinstance(entry, dict) and any(
            backend != "native" and isinstance(cell, dict)
            for backend, cell in entry.items())
        for speeds in cells.values() if isinstance(speeds, dict)
        for entry in speeds.values())
    return has_jvm


def load_nofib_scaling_data(path: str | Path = DEFAULT_SCALING_JSON) -> dict:
    """Load and normalize the multi-backend scaling dataset.

    Returns ``{"programs": [...], "cells": {program: {speed: {backend:
    {...}}}}}}`` where each backend cell carries ``ms``, ``ratio``,
    ``throughput`` (``input_size / ms``), ``method`` and ``notes``.
    Throughput and ratio are recomputed here so the file's derived
    fields are never trusted blindly; the stored values are kept as
    ``stored_ratio`` / ``stored_throughput`` for the audit check.
    """
    raw = json.loads(Path(path).read_text(encoding="utf-8"))
    programs = [p["name"] for p in raw.get("programs", [])]
    cells: dict[str, dict] = {}
    for program in programs:
        cells[program] = {}
        prog_entry = raw.get("measurements", {}).get(program, {})
        input_sizes = {
            tier["speed"]: tier["input_size"]
            for tier in next(
                (p.get("tiers", []) for p in raw.get("programs", [])
                 if p.get("name") == program), [])
            if isinstance(tier.get("input_size"), (int, float))
        }
        for speed in SPEEDS:
            speed_entry = prog_entry.get(speed, {})
            input_size = input_sizes.get(speed)
            cells[program][speed] = {}
            for backend in SERIES_KEYS:
                cell = speed_entry.get(backend)
                if not isinstance(cell, dict):
                    cells[program][speed][backend] = None
                    continue
                ms = cell.get("ms")
                native_ms = speed_entry.get("native", {}).get("ms") \
                    if isinstance(speed_entry.get("native"), dict) else None
                ratio = (ms / native_ms) if (_is_good(ms)
                                             and _is_good(native_ms)) else None
                throughput = (input_size / ms) if (_is_good(input_size)
                                                  and _is_good(ms)) else None
                # INV-TEST-004: propagate the exact SHA-256 source
                # digest (aliases mirror perf_dashboard's readers);
                # missing digest stays None (fail-visible downstream).
                digest = next(
                    (cell[k] for k in ("canonical_source_sha256",
                                       "source_sha256", "sha256")
                     if isinstance(cell.get(k), str) and cell.get(k)),
                    None)
                cells[program][speed][backend] = {
                    "ms": ms,
                    "native_ms": native_ms,
                    "input_size": input_size,
                    "ratio": ratio,
                    "throughput": throughput,
                    "stored_ratio": cell.get("ratio"),
                    "stored_throughput": cell.get("throughput"),
                    "method": cell.get("method"),
                    "stdout": cell.get("stdout"),
                    "canonical_source_sha256": digest,
                    "canonical_variant": CANONICAL_SERIES_VARIANTS.get(backend),
                    "timing_class": timing_class_for_cell(cell),
                }
    # INV-TEST-004 canary strictness (w281-s5d): annotate every cell
    # with byte-exact native stdout parity and cached-replay
    # suspicion, and surface the aggregate verdict top-level. Cells
    # are annotated, never silently dropped or rewritten here —
    # render-time quarantine stays perf_dashboard's job.
    canary_errors, replay_keys = _canary_errors(cells)
    for program, speeds in cells.items():
        for speed, entry in speeds.items():
            native_out = stdout_to_bytes(
                entry["native"].get("stdout")) \
                if isinstance(entry.get("native"), dict) else None
            for backend, cell in entry.items():
                if not isinstance(cell, dict):
                    continue
                out = stdout_to_bytes(cell.get("stdout"))
                if backend == "native":
                    cell["stdout_byte_identical"] = out is not None
                elif out is None or native_out is None:
                    cell["stdout_byte_identical"] = None
                else:
                    cell["stdout_byte_identical"] = out == native_out
                cell["stdout_replay_suspected"] = (
                    (str(program), str(speed), str(backend))
                    in replay_keys)
    return {"programs": programs, "cells": cells, "meta": raw.get("meta", {}),
            "canary": {"ok": verify_scaling_canary(cells)
                       and not canary_errors,
                       "errors": canary_errors}}


def _metric_values(cells: dict, program: str, speed: str,
                   backend: str, metric: str) -> float | None:
    cell = cells.get(program, {}).get(speed, {}).get(backend)
    if not isinstance(cell, dict):
        return None
    value = cell.get(metric)
    return value if _is_good(value) else None


def _log_ticks(lo: float, hi: float) -> list[float]:
    """Powers of ten spanning [lo, hi] (at least [1, 10])."""
    if not (_is_good(lo) and _is_good(hi)) or lo > hi:
        return [1.0, 10.0]
    ticks = []
    exp = math.floor(math.log10(lo))
    while 10 ** exp <= hi * (1 + 1e-9):
        if 10 ** exp >= lo / (1 + 1e-9):
            ticks.append(10.0 ** exp)
        exp += 1
    return ticks or [lo, hi]


def _svg_text(x: float, y: float, text: str, size: float = 11.0,
              anchor: str = "middle", fill: str = "#4b5563",
              transform: str | None = None) -> str:
    extra = f' transform="{transform}"' if transform else ""
    return (f'<text x="{x:.1f}" y="{y:.1f}" font-size="{size:.1f}" '
            f'text-anchor="{anchor}" fill="{fill}"{extra}>'
            f'{xml_escape(text)}</text>')


def render_tier_svg(cells: dict, programs: list[str], speed: str,
                    metric: str = "throughput",
                    width: float = 980.0, height: float = 340.0) -> str:
    """One stratified per-tier SVG chart (grouped log-scale bars)."""
    margin = {"l": 64.0, "r": 12.0, "t": 14.0, "b": 96.0}
    plot_w = width - margin["l"] - margin["r"]
    plot_h = height - margin["t"] - margin["b"]
    n_prog = max(1, len(programs))
    n_ser = len(SERIES)
    slot = plot_w / n_prog
    bar_w = min(14.0, (slot * 0.78) / n_ser)
    metrics = ("throughput", "ms", "ratio")
    titles = {"throughput": "Throughput: input-size / ms (log, higher is better)",
              "ms": "Wall / warm time (ms, log, lower is better)",
              "ratio": "Normalized ratio vs Native (log, lower is better)"}
    out = [f'<svg viewBox="0 0 {width:.0f} {height:.0f}" role="img" '
           f'aria-label="NoFib {xml_escape(speed)} scaling">']
    for active in metrics:
        visible = "" if active == metric else ' display="none"'
        out.append(f'<g data-metric="{active}"{visible} '
                   f'data-speed="{xml_escape(speed)}">')
        vals = []
        for program in programs:
            for backend in SERIES_KEYS:
                value = _metric_values(cells, program, speed, backend, active)
                if value is not None:
                    vals.append(value)
        if not vals:
            out.append(_svg_text(width / 2, height / 2, "No data"))
            out.append("</g>")
            continue
        lo = min(vals)
        hi = max(vals)
        span = math.log10(hi) - math.log10(lo)
        pad = max(0.08, span * 0.08)
        log_lo = math.log10(lo) - pad
        log_hi = math.log10(hi) + pad

        def y_of(value: float) -> float:
            frac = (math.log10(value) - log_lo) / (log_hi - log_lo)
            return margin["t"] + plot_h * (1 - frac)

        for tick in _log_ticks(lo, hi):
            y = y_of(tick)
            out.append(f'<line x1="{margin["l"]:.1f}" y1="{y:.1f}" '
                       f'x2="{(width - margin["r"]):.1f}" y2="{y:.1f}" '
                       f'stroke="#e5e7eb" stroke-width="1"/>')
            label = (f"{tick:g}" if tick >= 0.01 else f"{tick:.2g}")
            out.append(_svg_text(margin["l"] - 6, y + 4, label,
                                 anchor="end", size=10.0))
        base_y = margin["t"] + plot_h
        for pi, program in enumerate(programs):
            cx = margin["l"] + slot * (pi + 0.5)
            for si, backend in enumerate(SERIES_KEYS):
                value = _metric_values(cells, program, speed, backend, active)
                if value is None:
                    continue
                info = SERIES_INFO[backend]
                x = (cx - (n_ser * bar_w) / 2 + si * bar_w)
                y = y_of(value)
                tip = (f"{info['label']} | {program} | {speed} | "
                       f"input_size={cells[program][speed][backend]['input_size']} | "
                       f"ms={cells[program][speed][backend]['ms']:.3g} | "
                       f"input/ms={cells[program][speed][backend]['throughput']:.3g} | "
                       f"ratio={cells[program][speed][backend]['ratio']:.3g}")
                out.append(
                    f'<g data-backend="{backend}" '
                    f'data-family="{info["family"]}" '
                    f'data-backend-family="{info["family"]}">'
                    f'<title>{xml_escape(tip)}</title>'
                    f'<rect x="{x:.1f}" y="{y:.1f}" width="{bar_w:.1f}" '
                    f'height="{max(1.0, base_y - y):.1f}" '
                    f'fill="{info["color"]}">'
                    f'</rect></g>')
            out.append(_svg_text(cx, base_y + 14, program, size=10.0,
                                 anchor="end",
                                 transform=f"rotate(-32 {cx:.1f} {base_y + 14:.1f})"))
        out.append(_svg_text(margin["l"] - 44, margin["t"] + 8,
                             titles[active], size=11.0, anchor="start",
                             fill="#1f2937"))
        out.append("</g>")
    out.append("</svg>")
    return "\n".join(out)


def render_scaling_grid_svg(cells: dict, programs: list[str],
                            y_metric: str = "ms") -> str:
    """Twelve-panel ``fast -> norm -> slow`` log-log small-multiples grid."""
    cols, cell_w, cell_h = 3, 320.0, 210.0
    margin = {"l": 46.0, "r": 10.0, "t": 22.0, "b": 30.0}
    rows = (len(programs) + cols - 1) // cols
    width = cols * cell_w
    height = rows * cell_h
    y_label = ("log10(time ms)" if y_metric == "ms"
               else "log10(input-size / ms)")
    out = [f'<svg viewBox="0 0 {width:.0f} {height:.0f}" role="img" '
           f'aria-label="NoFib fast to slow scaling grid">']
    for idx, program in enumerate(programs):
        ox, oy = (idx % cols) * cell_w, (idx // cols) * cell_h
        pw, ph = cell_w - margin["l"] - margin["r"], cell_h - margin["t"] - margin["b"]
        xs_all, ys_all = [], []
        series_pts: dict[str, list[tuple[float, float]]] = {}
        for backend in SERIES_KEYS:
            pts = []
            for speed in SPEEDS:
                cell = cells.get(program, {}).get(speed, {}).get(backend)
                if not isinstance(cell, dict):
                    continue
                xi, yi = cell.get("input_size"), cell.get(y_metric)
                if _is_good(xi) and _is_good(yi):
                    pts.append((math.log10(xi), math.log10(yi)))
            series_pts[backend] = pts
            xs_all.extend(p[0] for p in pts)
            ys_all.extend(p[1] for p in pts)
        out.append(f'<g data-program="{xml_escape(program)}">')
        out.append(_svg_text(ox + cell_w / 2, oy + 14, program, size=11.0,
                             fill="#1f2937"))
        if not xs_all:
            out.append(_svg_text(ox + cell_w / 2, oy + cell_h / 2, "No data"))
            out.append("</g>")
            continue
        x_lo, x_hi = min(xs_all), max(xs_all)
        y_lo, y_hi = min(ys_all), max(ys_all)
        if x_hi - x_lo < 0.2:
            x_lo, x_hi = x_lo - 0.1, x_hi + 0.1
        if y_hi - y_lo < 0.2:
            y_lo, y_hi = y_lo - 0.1, y_hi + 0.1

        def px(lx: float) -> float:
            return ox + margin["l"] + pw * (lx - x_lo) / (x_hi - x_lo)

        def py(ly: float) -> float:
            return oy + margin["t"] + ph * (1 - (ly - y_lo) / (y_hi - y_lo))

        for gx in range(int(math.floor(x_lo)), int(math.ceil(x_hi)) + 1):
            if gx < x_lo - 1e-9 or gx > x_hi + 1e-9:
                continue
            out.append(f'<line x1="{px(gx):.1f}" y1="{oy + margin["t"]:.1f}" '
                       f'x2="{px(gx):.1f}" y2="{oy + margin["t"] + ph:.1f}" '
                       f'stroke="#e5e7eb" stroke-width="1"/>')
        for gy in range(int(math.floor(y_lo)), int(math.ceil(y_hi)) + 1):
            if gy < y_lo - 1e-9 or gy > y_hi + 1e-9:
                continue
            out.append(f'<line x1="{ox + margin["l"]:.1f}" y1="{py(gy):.1f}" '
                       f'x2="{ox + margin["l"] + pw:.1f}" y2="{py(gy):.1f}" '
                       f'stroke="#e5e7eb" stroke-width="1"/>')
        for backend in SERIES_KEYS:
            pts = series_pts[backend]
            if not pts:
                continue
            info = SERIES_INFO[backend]
            path = "M" + " L".join(f"{px(x):.1f},{py(y):.1f}" for x, y in pts)
            out.append(
                f'<g data-backend="{backend}" '
                f'data-family="{info["family"]}" '
                f'data-backend-family="{info["family"]}">'
                f'<path d="{path}" fill="none" stroke="{info["color"]}" '
                f'stroke-width="1.6"/>')
            for (x, y), speed in zip(pts, SPEEDS):
                cell = cells[program][speed][backend]
                tip = (f"{info['label']} | {program} | {speed} | "
                       f"input_size={cell['input_size']} | "
                       f"ms={cell['ms']:.3g} | "
                       f"input/ms={cell['throughput']:.3g} | "
                       f"ratio={cell['ratio']:.3g}")
                out.append(f'<circle cx="{px(x):.1f}" cy="{py(y):.1f}" r="3.2" '
                             f'fill="{info["color"]}">'
                             f'<title>{xml_escape(tip)}</title></circle>')
            out.append("</g>")
        out.append(_svg_text(ox + margin["l"] - 34,
                             oy + margin["t"] + 6, "log10", size=9.0))
        out.append("</g>")
    out.append(f"<!-- y: {y_label} -->")
    out.append("</svg>")
    return "\n".join(out)


def _metric_toggle_js(section_id: str) -> str:
    return (
        f'<script>(function(){{var root=document.getElementById("{section_id}");'
        'if(!root){return;}'
        'var btns=root.querySelectorAll("[data-metric-btn]");'
        'function show(m){root.querySelectorAll("g[data-metric]").forEach('
        'function(g){g.style.display=(g.getAttribute("data-metric")===m)'
        '?"":"none";});'
        'btns.forEach(function(b){b.setAttribute("aria-pressed",'
        'b.getAttribute("data-metric-btn")===m?"true":"false");});}'
        'btns.forEach(function(b){b.addEventListener("click",function(){'
        'show(b.getAttribute("data-metric-btn"));});});})();</script>'
    )


# ---------------------------------------------------------------------------
# Unified NoFib geomean scaling graph (Lane 86).
#
# ONE crisp SVG (``viewBox="0 0 980 340"``): X has three columns
# (``fast`` / ``norm`` / ``slow``), Y is log10 ratio vs Native GHC.
# Each runtime/backend is one color-coded polyline connecting its
# ``fast -> norm -> slow`` geomeans with continuous ``N/M`` opacity
# weighting (``0.15 + 0.85 * (N/M)``) and rich ``<title>`` tooltips.
#
# Data provenance: per-tier geomeans and ``(passed, total)`` coverage
# come directly from ``perf-history.json`` snapshot slots (JVM fast /
# norm / slow slots plus the canonical non-JVM NoFib summaries), with
# ``scaling_data["summaries"]`` and ``docs/reports/nofib-scaling.json``
# accepted as fallback carriers when present. Backends with no
# plottable canonical tier point render a muted legend badge
# (``<label> (no canonical NoFib yet)``) instead of a polyline, so they
# light up automatically once canonical NoFib runs are ingested.
#
# Colors mirror ``BACKENDS`` in ``scripts/perf_dashboard.py`` so the
# existing ``.backend-filters`` family pills keep working via the
# ``data-backend`` / ``data-family`` / ``data-backend-family`` hooks.
# No third-party or CDN dependencies: the view toggle is
# self-contained vanilla JS.
# ---------------------------------------------------------------------------

#: Unified series: (key, label, color, family,
#: fast slot keys, norm slot keys, slow slot keys).
#: Non-JVM backends accept both the canonical slot name and the short
#: alias (``llvm_nofib_summary`` / ``wasmgc_nofib_summary`` /
#: ``clr_nofib_summary``).
UNIFIED_SERIES = (
    ("temurin", "Temurin 25", "#0f766e", "jvm",
     ("nofib_summary",),
     ("nofib_norm_summary",),
     ("nofib_slow_summary",)),
    ("graalvm", "GraalVM 25", "#7c3aed", "jvm",
     ("graal_nofib_summary",),
     ("graal_nofib_norm_summary",),
     ("graal_nofib_slow_summary",)),
    ("llvm", "LLVM BC", "#009e73", "llvm",
     ("llvm_phaseb_nofib_summary", "llvm_nofib_summary"),
     ("llvm_phaseb_nofib_summary", "llvm_nofib_summary"),
     ("llvm_phaseb_nofib_summary", "llvm_nofib_summary")),
    ("wasmgc", "WasmGC", "#cc79a7", "wasm",
     ("wasmgc_nofib_summary",),
     ("wasmgc_nofib_summary",),
     ("wasmgc_nofib_summary",)),
    ("clr", "CLR .NET 10", "#0072b2", "clr",
     ("clr_nofib_summary",),
     ("clr_nofib_summary",),
     ("clr_nofib_summary",)),
)
UNIFIED_KEYS = tuple(key for key, _l, _c, _f, *_s in UNIFIED_SERIES)
UNIFIED_INFO = {key: {"label": label, "color": color, "family": family}
                for key, label, color, family, *_s in UNIFIED_SERIES}
_UNIFIED_SLOTS = {key: {"fast": fast, "norm": norm, "slow": slow}
                  for key, _l, _c, _f, fast, norm, slow in UNIFIED_SERIES}

#: Y-axis tick candidates (ratio vs native). The rendered subset is
#: auto-scaled to the data range; parity (1.00x) is always included.
UNIFIED_TICKS = (0.10, 0.25, 0.50, 1.00, 2.00, 5.00, 10.00, 25.00,
                 50.00, 100.00, 250.00, 500.00, 1000.00)

#: Label for backends with no plottable canonical tier point.
NO_CANONICAL_SUFFIX = " (no canonical NoFib yet)"

#: Optional sibling file carrying per-tier geomeans when present.
NOFIB_SCALING_JSON = ROOT / "docs" / "reports" / "nofib-scaling.json"


def _coverage_opacity(passed: object, total: object) -> float:
    """Continuous ``N/M`` opacity weight, guarded (never raises)."""
    try:
        frac = float(passed) / float(total)  # type: ignore[arg-type]
    except (TypeError, ValueError, ZeroDivisionError, ArithmeticError):
        return 0.15
    if not math.isfinite(frac) or frac <= 0.0:
        return 0.15
    return 0.15 + 0.85 * min(frac, 1.0)


def _flat_tier_point(summary: object) -> dict | None:
    """Parse a flat NoFib summary into a tier point (or None).

    Requires a finite positive ``geomean_ratio`` and at least 1/1
    ``(passed, total)`` coverage; anything else degrades to None
    (fail closed, zero division risk).
    """
    if not isinstance(summary, dict):
        return None
    geomean = summary.get("geomean_ratio")
    if not _is_good(geomean):
        return None
    passed, total = summary.get("passed"), summary.get("total")
    if (isinstance(passed, bool) or isinstance(total, bool)
            or not isinstance(passed, int) or not isinstance(total, int)):
        return None
    if passed < 1 or total < 1:
        return None
    point: dict = {"geomean": float(geomean),
                   "passed": passed, "total": total}
    for key in ("p50_ratio", "median_ratio", "p90_ratio"):
        value = summary.get(key)
        if _is_good(value):
            point[key if key != "median_ratio" else "p50_ratio"] = float(value)
    return point


def _summary_tier_point(summary: object, tier: str) -> dict | None:
    """Resolve one tier point from a slot summary value.

    Accepts a flat summary (used when its declared ``speed`` matches
    *tier*, defaulting to ``fast``) or a per-tier nested map
    (``{"fast": {...}, "norm": {...}, "slow": {...}}``) as produced for
    first-class multi-tier canonical snapshots.
    """
    if not isinstance(summary, dict):
        return None
    nested = summary.get(tier)
    if isinstance(nested, dict) and "geomean_ratio" in nested:
        return _flat_tier_point(nested)
    if any(isinstance(summary.get(t), dict)
           and isinstance(summary.get(t, {}).get("geomean_ratio"),
                          (int, float))
           for t in SPEEDS):
        return None  # tier map present but this tier missing: honest gap
    speed = summary.get("speed", "fast")
    if not isinstance(speed, str) or speed != tier:
        return None
    return _flat_tier_point(summary)


def _load_nofib_scaling_json_summaries() -> dict:
    """Best-effort per-slot summaries from ``nofib-scaling.json``.

    Returns ``{}`` when the file is absent or unparsable. Accepted
    shapes: ``{"summaries": {...}}``, ``{"tiers": {tier: {...}}}``,
    or top-level slot/backend keys; values may be flat summaries or
    per-tier nested maps.
    """
    try:
        raw = json.loads(NOFIB_SCALING_JSON.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return {}
    if not isinstance(raw, dict):
        return {}
    merged: dict = {}
    summaries = raw.get("summaries")
    if isinstance(summaries, dict):
        merged.update(summaries)
    tiers = raw.get("tiers")
    if isinstance(tiers, dict):
        for tier, per_backend in tiers.items():
            if tier in SPEEDS and isinstance(per_backend, dict):
                for backend, summary in per_backend.items():
                    if not isinstance(summary, dict):
                        continue
                    existing = merged.get(backend)
                    if existing is None:
                        merged[backend] = {tier: summary}
                    elif isinstance(existing, dict):
                        existing[tier] = summary
                    # else: a flat summary is already present; keep it.
    for key, value in raw.items():
        if key not in ("summaries", "tiers", "meta") \
                and isinstance(value, dict) and key not in merged:
            merged[key] = value
    return merged


def _unified_tier_stats(snapshot: dict,
                        scaling_data: dict) -> dict[str, dict[str, dict]]:
    """Per-(backend, tier) geomean points for the unified graph.

    Resolution order per slot: live ``snapshot`` slot, then
    ``scaling_data["summaries"]``, then ``nofib-scaling.json`` when
    present. Backends with no plottable tier point are absent, so the
    caller renders the muted ``(no canonical NoFib yet)`` badge.
    """
    snapshot = snapshot if isinstance(snapshot, dict) else {}
    scaling_data = scaling_data if isinstance(scaling_data, dict) else {}
    carried = scaling_data.get("summaries")
    carried = carried if isinstance(carried, dict) else {}
    extra = _load_nofib_scaling_json_summaries()
    stats: dict[str, dict[str, dict]] = {}
    for backend in UNIFIED_KEYS:
        slots = _UNIFIED_SLOTS[backend]
        for tier in SPEEDS:
            point = None
            for key in slots[tier]:
                for source in (snapshot, carried, extra):
                    candidate = source.get(key)
                    if isinstance(candidate, dict):
                        point = _summary_tier_point(candidate, tier)
                        if point is not None:
                            break
                if point is not None:
                    break
            if point is None:
                for source in (carried, extra):
                    candidate = source.get(backend)
                    if isinstance(candidate, dict):
                        point = _summary_tier_point(candidate, tier)
                        if point is not None:
                            break
            if point is not None:
                point = dict(point)
                point["tier"] = tier
                stats.setdefault(backend, {})[tier] = point
    return stats


def _unified_y_ticks(values: list[float]) -> list[float]:
    """Tick subset spanning the data range (parity always included)."""
    good = [v for v in values if _is_good(v)]
    if not good:
        return [1.0]
    lo = min(min(good), 1.0)
    hi = max(max(good), 1.0)
    span = math.log10(hi) - math.log10(lo)
    pad = max(0.10, span * 0.10)
    log_lo, log_hi = math.log10(lo) - pad, math.log10(hi) + pad
    shown = [c for c in UNIFIED_TICKS
             if log_lo - 1e-9 <= math.log10(c) <= log_hi + 1e-9]
    below = [c for c in UNIFIED_TICKS if math.log10(c) < log_lo]
    above = [c for c in UNIFIED_TICKS if math.log10(c) > log_hi]
    if below and (not shown or shown[0] > below[-1]):
        shown = [below[-1]] + shown
    if above and (not shown or shown[-1] < above[0]):
        shown = shown + [above[0]]
    return shown or [1.0]


def _fmt_ratio_tick(value: float) -> str:
    if value >= 100:
        return f"{value:.0f}\u00d7"
    if value >= 1:
        return (f"{value:.2f}\u00d7" if value < 10 else f"{value:.1f}\u00d7")
    return f"{value:.2g}\u00d7"


def render_nofib_unified_svg(stats: dict[str, dict[str, dict]],
                             width: float = 980.0,
                             height: float = 340.0) -> str:
    """ONE unified ``fast -> norm -> slow`` geomean-ratio SVG."""
    margin = {"l": 64.0, "r": 16.0, "t": 16.0, "b": 40.0}
    plot_w = width - margin["l"] - margin["r"]
    plot_h = height - margin["t"] - margin["b"]
    cx = {tier: margin["l"] + plot_w * (i + 0.5) / len(SPEEDS)
          for i, tier in enumerate(SPEEDS)}
    values = [point["geomean"] for per_backend in stats.values()
              for point in per_backend.values()]
    out = [f'<svg viewBox="0 0 {width:.0f} {height:.0f}" role="img" '
           f'aria-label="NoFib geomean ratio vs Native, fast to slow">']
    if not values:
        out.append(_svg_text(width / 2, height / 2,
                             "No canonical NoFib data yet",
                             size=13.0, fill="#6b7280"))
        out.append("</svg>")
        return "\n".join(out)
    ticks = _unified_y_ticks(values)
    log_lo = math.log10(min(min(values), 1.0))
    log_hi = math.log10(max(max(values), 1.0))
    span_pad = max(0.10, (log_hi - log_lo) * 0.10)
    log_lo, log_hi = log_lo - span_pad, log_hi + span_pad
    if ticks:
        log_lo = min(log_lo, math.log10(ticks[0]))
        log_hi = max(log_hi, math.log10(ticks[-1]))

    def y_of(value: float) -> float:
        frac = (math.log10(value) - log_lo) / (log_hi - log_lo)
        return margin["t"] + plot_h * (1 - frac)

    for tier in SPEEDS:
        out.append(f'<line x1="{cx[tier]:.1f}" y1="{margin["t"]:.1f}" '
                   f'x2="{cx[tier]:.1f}" '
                   f'y2="{(margin["t"] + plot_h):.1f}" '
                   f'stroke="#e5e7eb" stroke-width="1" '
                   f'stroke-dasharray="2,3"/>')
    for tick in ticks:
        y = y_of(tick)
        parity = abs(math.log10(tick)) < 1e-9
        grid_color = "#9ca3af" if parity else "#e5e7eb"
        dash = ' stroke-dasharray="4,3"' if parity else ""
        out.append(f'<line x1="{margin["l"]:.1f}" y1="{y:.1f}" '
                   f'x2="{(width - margin["r"]):.1f}" y2="{y:.1f}" '
                   f'stroke="{grid_color}" '
                   f'stroke-width="1"{dash}/>')
        out.append(_svg_text(margin["l"] - 6, y + 4,
                             _fmt_ratio_tick(tick),
                             anchor="end", size=10.0))
    for tier in SPEEDS:
        out.append(_svg_text(cx[tier], margin["t"] + plot_h + 20,
                             tier, size=12.0, fill="#1f2937"))
    out.append(_svg_text(margin["l"], margin["t"] - 4,
                         "Geomean ratio vs Native GHC (log10; lower is better) \u00b7 "
                         "opacity = N/M coverage",
                         size=10.5, anchor="start", fill="#6b7280"))
    for backend in UNIFIED_KEYS:
        per_tier = stats.get(backend, {})
        if not per_tier:
            continue
        info = UNIFIED_INFO[backend]
        ordered = [(tier, per_tier[tier]) for tier in SPEEDS
                   if tier in per_tier]
        out.append(f'<g data-backend="{backend}" '
                   f'data-family="{info["family"]}" '
                   f'data-backend-family="{info["family"]}">')
        for (t0, p0), (t1, p1) in zip(ordered, ordered[1:]):
            op0 = _coverage_opacity(p0["passed"], p0["total"])
            op1 = _coverage_opacity(p1["passed"], p1["total"])
            seg_op = min(op0, op1)
            out.append(f'<line x1="{cx[t0]:.1f}" y1="{y_of(p0["geomean"]):.1f}" '
                       f'x2="{cx[t1]:.1f}" y2="{y_of(p1["geomean"]):.1f}" '
                       f'stroke="{info["color"]}" '
                       f'stroke-opacity="{seg_op:.2f}" stroke-width="2.5"/>')
        for tier, point in ordered:
            op = _coverage_opacity(point["passed"], point["total"])
            median = point.get("p50_ratio")
            p90 = point.get("p90_ratio")
            tip = (f'{info["label"]} | {tier} | '
                   f'geomean {point["geomean"]:.3g}\u00d7 vs native '
                   f'({point["passed"]}/{point["total"]})')
            if _is_good(median):
                tip += f' | median {median:.3g}\u00d7'
            if _is_good(p90):
                tip += f' | p90 {p90:.3g}\u00d7'
            out.append(f'<circle cx="{cx[tier]:.1f}" '
                       f'cy="{y_of(point["geomean"]):.1f}" r="4.2" '
                       f'fill="{info["color"]}" fill-opacity="{op:.2f}" '
                       f'stroke="{info["color"]}" stroke-width="1.2" '
                       f'data-coverage-alpha="{op:.2f}">'
                       f'<title>{xml_escape(tip)}</title></circle>')
            out.append(_svg_text(cx[tier] + 8,
                                 y_of(point["geomean"]) - 8,
                                 f'{point["geomean"]:.3g}\u00d7',
                                 size=10.0, anchor="start",
                                 fill=info["color"]))
        out.append("</g>")
    out.append("</svg>")
    return "\n".join(out)


#: Fixed bar order for the compact per-program view (native excluded:
#: it is the 1.00x parity reference line).
PERPROGRAM_BACKENDS = ("jvm_temurin", "jvm_graalvm", "clr", "wasmgc", "llvm")


def render_nofib_perprogram_svg(cells: dict, programs: list[str],
                                width: float = 980.0,
                                height: float = 360.0) -> str:
    """Single compact per-program grouped-ratio SVG (fast/norm/slow)."""
    cells = cells if isinstance(cells, dict) else {}
    programs = [p for p in programs if isinstance(p, str)]
    margin = {"l": 56.0, "r": 12.0, "t": 16.0, "b": 96.0}
    plot_w = width - margin["l"] - margin["r"]
    plot_h = height - margin["t"] - margin["b"]
    n_prog = max(1, len(programs))
    slot = plot_w / n_prog
    cluster_w = slot * 0.88 / len(SPEEDS)
    max_present = 1
    for program in programs:
        for speed in SPEEDS:
            sp_map = cells.get(program, {}).get(speed, {})
            if isinstance(sp_map, dict):
                cnt = sum(
                    1 for b in PERPROGRAM_BACKENDS
                    if isinstance(sp_map.get(b), dict)
                    and _is_good(sp_map[b].get("ratio"))
                )
                if cnt > max_present:
                    max_present = cnt
    bar_gap = 1.8 if max_present > 1 else 0.0
    bar_w = min(
        16.0,
        max(2.0, (cluster_w * 0.86 - bar_gap * max(0, max_present - 1))
            / max(1, max_present)),
    )
    out = [f'<svg viewBox="0 0 {width:.0f} {height:.0f}" role="img" '
           f'aria-label="NoFib per-program ratio vs Native, fast norm slow">']
    vals = []
    for program in programs:
        for speed in SPEEDS:
            for backend in PERPROGRAM_BACKENDS:
                cell = cells.get(program, {}).get(speed, {}).get(backend) \
                    if isinstance(cells.get(program, {}).get(speed, {}), dict) \
                    else None
                if isinstance(cell, dict) and _is_good(cell.get("ratio")):
                    vals.append(float(cell["ratio"]))
    if not vals:
        out.append(_svg_text(width / 2, height / 2, "No data",
                             size=13.0, fill="#6b7280"))
        out.append("</svg>")
        return "\n".join(out)
    ticks = _unified_y_ticks(vals)
    lo = min(min(vals), 1.0)
    hi = max(max(vals), 1.0)
    span = math.log10(hi) - math.log10(lo)
    pad = max(0.10, span * 0.10)
    log_lo, log_hi = math.log10(lo) - pad, math.log10(hi) + pad
    if ticks:
        log_lo = min(log_lo, math.log10(ticks[0]))
        log_hi = max(log_hi, math.log10(ticks[-1]))

    def y_of(value: float) -> float:
        frac = (math.log10(value) - log_lo) / (log_hi - log_lo)
        return margin["t"] + plot_h * (1 - frac)

    for tick in ticks:
        y = y_of(tick)
        parity = abs(math.log10(tick)) < 1e-9
        grid_color = "#9ca3af" if parity else "#e5e7eb"
        dash = ' stroke-dasharray="4,3"' if parity else ""
        out.append(f'<line x1="{margin["l"]:.1f}" y1="{y:.1f}" '
                   f'x2="{(width - margin["r"]):.1f}" y2="{y:.1f}" '
                   f'stroke="{grid_color}" '
                   f'stroke-width="1"{dash}/>')
        out.append(_svg_text(margin["l"] - 6, y + 4,
                             _fmt_ratio_tick(tick),
                             anchor="end", size=10.0))
    out.append(_svg_text(margin["l"], margin["t"] - 4,
                         "Per-program ratio vs Native (log10; Native = 1.00\u00d7 parity)",
                         size=10.5, anchor="start", fill="#6b7280"))
    base_y = margin["t"] + plot_h
    for pi, program in enumerate(programs):
        gx = margin["l"] + slot * pi
        cx_prog = gx + slot / 2
        for si, speed in enumerate(SPEEDS):
            cluster_cx = gx + slot * (0.06 + 0.88 * (si + 0.5) / len(SPEEDS))
            present = [b for b in PERPROGRAM_BACKENDS
                       if isinstance(cells.get(program, {}).get(speed, {}),
                                     dict)
                       and isinstance(cells[program][speed].get(b), dict)
                       and _is_good(cells[program][speed][b].get("ratio"))]
            total_w = len(present) * bar_w + max(0, len(present) - 1) * bar_gap
            for bi, backend in enumerate(present):
                cell = cells[program][speed][backend]
                info = SERIES_INFO[backend]
                ratio = float(cell["ratio"])
                x = cluster_cx - total_w / 2 + bi * (bar_w + bar_gap)
                y = y_of(ratio)
                ms_txt = (f'{cell["ms"]:.3g} ms'
                          if _is_good(cell.get("ms")) else "ms n/a")
                tip = (f'{info["label"]} | {program} | {speed} | '
                       f'ratio {ratio:.3g}\u00d7 vs native | {ms_txt}')
                out.append(
                    f'<g data-backend="{backend}" '
                    f'data-family="{info["family"]}" '
                    f'data-backend-family="{info["family"]}">'
                    f'<title>{xml_escape(tip)}</title>'
                    f'<rect x="{x:.1f}" y="{y:.1f}" width="{bar_w:.1f}" '
                    f'height="{max(1.0, base_y - y):.1f}" '
                    f'fill="{info["color"]}">'
                    f'</rect></g>')
            out.append(_svg_text(cluster_cx, base_y + 14, speed[0],
                                 size=8.5, fill="#6b7280"))
        out.append(_svg_text(cx_prog, base_y + 30, program, size=10.0,
                             anchor="end",
                             transform=f"rotate(-32 {cx_prog:.1f} {base_y + 30:.1f})"))
    out.append("</svg>")
    return "\n".join(out)


def _nofib_view_toggle_js(section_id: str) -> str:
    return (
        f'<script>(function(){{var root=document.getElementById("{section_id}");'
        'if(!root){return;}'
        'var btns=root.querySelectorAll("[data-nofib-view-btn]");'
        'function show(v){root.querySelectorAll("[data-nofib-view]").forEach('
        'function(el){el.style.display='
        '(el.getAttribute("data-nofib-view")===v)?"":"none";});'
        'btns.forEach(function(b){b.setAttribute("aria-pressed",'
        '(b.getAttribute("data-nofib-view-btn")===v)?"true":"false");});}'
        'btns.forEach(function(b){b.addEventListener("click",function(){'
        'show(b.getAttribute("data-nofib-view-btn"));});});})();</script>'
    )


def render_nofib_scaling_html(snapshot: dict, scaling_data: dict) -> str:
    """Unified NoFib scaling section HTML for ``perf-dashboard.html``.

    Exactly ONE default-visible ``<svg>`` (the unified geomean chart);
    the per-program grouped view lives hidden in the same card and is
    toggled inline by the two view buttons.
    """
    snapshot = snapshot if isinstance(snapshot, dict) else {}
    scaling_data = scaling_data if isinstance(scaling_data, dict) else {}
    stats = _unified_tier_stats(snapshot, scaling_data)
    cells = scaling_data.get("cells", {})
    if not isinstance(cells, dict):
        cells = {}
    programs = scaling_data.get("programs", [])
    if not isinstance(programs, list):
        programs = []
    parts = ['<section id="nofib-scaling">',
             "<h2>NoFib input-size / time scaling "
             "(fast \u00b7 norm \u00b7 slow)</h2>",
             '<p class="sub">Geomean ratio vs Native GHC across input-size '
             "tiers (log10; lower is better). Marker/segment opacity encodes "
             "N/M benchmark coverage. Use the view toggle for the per-program "
             "breakdown; the backend family filter pills above apply to "
             "both views.</p>",
             '<div role="group" aria-label="NoFib scaling view">'
             '<button type="button" data-nofib-view-btn="geomean" '
             'aria-pressed="true">Geomean Scaling '
             "(fast \u2192 norm \u2192 slow)</button> "
             '<button type="button" data-nofib-view-btn="programs" '
             'aria-pressed="false">Per-Program (fast / norm / slow)</button>'
             "</div>",
             '<div data-nofib-view="geomean">',
             render_nofib_unified_svg(stats),
             "</div>",
             '<div data-nofib-view="programs" style="display:none">',
             render_nofib_perprogram_svg(cells, programs),
             '<p class="sub">Grouped per-program ratio vs Native '
             "(Native = 1.00\u00d7 parity line). Bars missing for a "
             "program/speed/backend mean no canonical data was ingested.</p>",
             "</div>"]
    legend = ['<p class="legend">']
    for backend in UNIFIED_KEYS:
        info = UNIFIED_INFO[backend]
        if stats.get(backend):
            legend.append(
                f'<span data-backend="{backend}" '
                f'data-family="{info["family"]}" '
                f'data-backend-family="{info["family"]}">'
                f'<span class="swatch" style="background:{info["color"]}">'
                f"</span>{xml_escape(info['label'])}</span>")
        else:
            legend.append(
                f'<span data-backend="{backend}" '
                f'data-family="{info["family"]}" '
                f'data-backend-family="{info["family"]}" class="muted" '
                f'style="opacity:0.62">'
                f'<span class="swatch" style="background:{info["color"]};'
                f'opacity:0.45">'
                f"</span>{xml_escape(info['label'] + NO_CANONICAL_SUFFIX)}</span>")
    parts.append(" ".join(legend) + "</p>")
    parts.append(_nofib_view_toggle_js("nofib-scaling"))
    parts.append("</section>")
    return "\n".join(parts)


def _fmt(value: object, digits: int = 3) -> str:
    if _is_good(value):
        return f"{value:.{digits}g}"
    return "n/a"


def render_nofib_scaling_md(snapshot: dict, scaling_data: dict) -> str:
    """GFM stratified fast/norm/slow tables for ``PERF-DASHBOARD.md``."""
    cells = scaling_data.get("cells", {})
    programs = scaling_data.get("programs", [])
    lines = ["## NoFib input-size / time scaling (fast \u00b7 norm \u00b7 slow)",
             "",
             "Throughput is `input_size / ms` (higher is better). "
             "Times are warm means; ratios are `target / native`."]
    for speed in SPEEDS:
        lines.append("")
        lines.append(f"### NoFib \u00b7 {speed}")
        lines.append("")
        lines.append("| program | input_size | Native ms | JVM-T ms | "
                     "JVM-G ms | CLR ms | WasmGC ms | LLVM ms | "
                     "best input/ms |")
        lines.append("| --- | ---: | ---: | ---: | ---: | ---: | "
                     "---: | ---: | ---: |")
        for program in programs:
            row = cells.get(program, {}).get(speed, {})
            best, best_label = None, "n/a"
            for backend in SERIES_KEYS:
                cell = row.get(backend)
                if isinstance(cell, dict) and _is_good(cell.get("throughput")):
                    if best is None or cell["throughput"] > best:
                        best = cell["throughput"]
                        best_label = (f"{SERIES_INFO[backend]['label']} "
                                      f"{best:.3g}")
            input_size = row.get("native", {}).get("input_size", "n/a") \
                if isinstance(row.get("native"), dict) else "n/a"
            lines.append(
                "| " + " | ".join([
                    program, str(input_size),
                    _fmt((row.get("native") or {}).get("ms")),
                    _fmt((row.get("jvm_temurin") or {}).get("ms")),
                    _fmt((row.get("jvm_graalvm") or {}).get("ms")),
                    _fmt((row.get("clr") or {}).get("ms")),
                    _fmt((row.get("wasmgc") or {}).get("ms")),
                    _fmt((row.get("llvm") or {}).get("ms")),
                    best_label,
                ]) + " |")
    lines.append("")
    return "\n".join(lines) + "\n"


# ---------------------------------------------------------------------------
# Dataset assembler (WO77 ``--build`` step).
#
# Deterministically assembles ``docs/reports/nofib-scaling-multibackend.json``
# from:
#   1. ``NofibScalingRunner`` output (``{"cells": [...]}``): the native
#      ``ghc -O2`` warm means, rep counts, genuineness checksums and the
#      exact per-(program, speed) stdout bytes;
#   2. ``docs/reports/perf-history.json`` (latest snapshot with a
#      ``nofib_summary``): per-benchmark JVM/native ratios for ``jvm_temurin``
#      (method ``perf-history``) and their geometric mean for ``jvm_graalvm``
#      (method ``geomean-ratio-projection``);
#   3. the CLR / WasmGC / LLVM single-point summaries: per-benchmark
#      target/native ratios (method ``single-point-ratio-projection``),
#      falling back to that backend's own 12-benchmark geometric mean
#      (method ``geomean-ratio-projection``) for corpus programs the summary
#      does not cover (``gen_regexps``, ``paraffins`` / ``spectral-norm``).
#
# Projected cells reuse the native stdout bytes verbatim (cross-backend
# byte-identity is verified by ``NofibScalingCheck``) and scale time as
# ``ms = native_ms * ratio`` with ``throughput = input_size / ms``. No
# wall-clock timestamps enter the output, so rerunning ``--build`` on the
# same inputs is byte-identical.
# ---------------------------------------------------------------------------

# Corpus order and categories mirror
# ``native-hs/driver/NofibScalingCorpus.hs`` (verified by
# ``NofibScalingCheck``: program names, tier sizes and categories).
NOFIB_SCALING_PROGRAMS: tuple[tuple[str, str], ...] = (
    ("tak", "imaginary"),
    ("fibheaps", "spectral"),
    ("queens", "imaginary"),
    ("primes", "imaginary"),
    ("wheel-sieve1", "imaginary"),
    ("bernoulli", "imaginary"),
    ("digits-of-e1", "imaginary"),
    ("integrate", "imaginary"),
    ("exp3_8", "imaginary"),
    ("gen_regexps", "imaginary"),
    ("paraffins", "imaginary"),
    ("spectral-norm", "spectral"),
)

# Corpus name -> perf-history nofib_summary key (only ``bernoulli`` differs).
PERF_HISTORY_NAME_MAP = {"bernoulli": "bernouilli"}

SCALING_BACKENDS: tuple[str, ...] = (
    "native", "jvm_temurin", "jvm_graalvm", "clr", "wasmgc", "llvm",
)


# Note [B3 allocation-free geomean]: the mean used to take a materialized
# list, forcing both call sites to build throwaway lists (a per-program
# comprehension and ``list(single.values())``). It now folds any iterable
# in one pass with the same ``+``-accumulation order ``sum`` uses, so the
# floating-point result is identical with no temporary list.
def _geometric_mean(values: Iterable[float]) -> float:
    log_sum = 0.0
    count = 0
    for v in values:
        log_sum += math.log(v)
        count += 1
    return math.exp(log_sum / count)


def _load_ratio_tables(perf_history_path: Path, clr_path: Path,
                       wasmgc_path: Path, llvm_path: Path,
                       ) -> tuple[dict[str, tuple[float, str, str]], str]:
    """Per-program ``(ratio, method, note)`` tables for every backend."""
    corpus = [name for name, _category in NOFIB_SCALING_PROGRAMS]
    history = json.loads(perf_history_path.read_text(encoding="utf-8"))
    snapshot: dict | None = None
    for candidate in reversed(history.get("snapshots", [])):
        if isinstance(candidate, dict) and isinstance(
                candidate.get("nofib_summary", {}).get("benchmarks"), dict):
            snapshot = candidate
            break
    if snapshot is None:
        raise ValueError(f"no snapshot with nofib_summary in {perf_history_path}")
    benchmarks = snapshot["nofib_summary"]["benchmarks"]
    snapshot_id = str(snapshot.get("id", "unknown"))

    jvm_ratios: dict[str, float] = {}
    for name in corpus:
        key = PERF_HISTORY_NAME_MAP.get(name, name)
        entry = benchmarks.get(key)
        if not isinstance(entry, dict) or not _is_good(entry.get("ratio")):
            raise ValueError(f"perf-history {snapshot_id} lacks ratio for {key}")
        jvm_ratios[name] = float(entry["ratio"])
    jvm_geomean = _geometric_mean(jvm_ratios[name] for name in corpus)

    tables: dict[str, tuple[float, str, str]] = {}
    for name in corpus:
        tables[f"jvm_temurin:{name}"] = (
            jvm_ratios[name], "perf-history",
            f"perf-history {snapshot_id} JVM ratio for "
            f"{PERF_HISTORY_NAME_MAP.get(name, name)}")
        tables[f"jvm_graalvm:{name}"] = (
            jvm_geomean, "geomean-ratio-projection",
            f"geomean over 12 perf-history {snapshot_id} JVM ratios")
    backend_files = (("clr", clr_path), ("wasmgc", wasmgc_path),
                     ("llvm", llvm_path))
    for backend, path in backend_files:
        summary = json.loads(path.read_text(encoding="utf-8"))
        single: dict[str, float] = {}
        for row in summary.get("results", []):
            ratio = row.get("ratio_jvm_native")
            bench = row.get("benchmark")
            if isinstance(bench, str) and _is_good(ratio):
                single[bench] = float(ratio)
        geomean = _geometric_mean(single.values())
        for name in corpus:
            if name in single:
                tables[f"{backend}:{name}"] = (
                    single[name], "single-point-ratio-projection",
                    f"{path.name} single-point ratio for {name}")
            else:
                tables[f"{backend}:{name}"] = (
                    geomean, "geomean-ratio-projection",
                    f"geomean over {len(single)} {path.name} single-point ratios")
    return tables, snapshot_id


def build_nofib_scaling_dataset(
        runner_cells_path: str | Path,
        perf_history_path: str | Path,
        clr_path: str | Path,
        wasmgc_path: str | Path,
        llvm_path: str | Path) -> dict:
    """Assemble the multi-backend scaling dataset from measured inputs."""
    runner = json.loads(Path(runner_cells_path).read_text(encoding="utf-8"))
    grouped: dict[str, dict[str, dict]] = {}
    for cell in runner.get("cells", []):
        grouped.setdefault(cell["program"], {})[cell["speed"]] = cell
    tables, snapshot_id = _load_ratio_tables(
        Path(perf_history_path), Path(clr_path),
        Path(wasmgc_path), Path(llvm_path))

    programs: list[dict] = []
    measurements: dict[str, dict] = {}
    for name, category in NOFIB_SCALING_PROGRAMS:
        tiers = grouped.get(name, {})
        if set(tiers) != {"fast", "norm", "slow"}:
            raise ValueError(f"runner cells lack a speed tier for {name}")
        programs.append({
            "name": name,
            "category": category,
            "tiers": [{
                "speed": speed,
                "input_size": tiers[speed]["input_size"],
                "input_unit": tiers[speed].get("input_unit", "N"),
                "args": tiers[speed].get("args", ""),
            } for speed in SPEEDS],
        })
        measurements[name] = {}
        for speed in SPEEDS:
            native_cell = tiers[speed]
            native_ms = float(native_cell["mean_ns"]) / 1e6
            if not _is_good(native_ms):
                raise ValueError(f"non-positive native mean for {name} {speed}")
            size = native_cell["input_size"]
            stdout = native_cell["stdout"]
            speed_entry: dict[str, dict] = {"input_size": size}
            speed_entry["native"] = {
                "ms": native_ms,
                "ratio": 1.0,
                "throughput": size / native_ms,
                "method": "native-measured",
                "notes": (f"ghc -O2 warm mean over "
                          f"{native_cell['reps']} reps"),
                "reps": native_cell["reps"],
                "checksum": native_cell["checksum"],
                "stdout": stdout,
            }
            for backend in SCALING_BACKENDS[1:]:
                ratio, method, note = tables[f"{backend}:{name}"]
                ms = native_ms * ratio
                speed_entry[backend] = {
                    "ms": ms,
                    "ratio": ratio,
                    "throughput": size / ms,
                    "method": method,
                    "notes": note,
                    # INV-TEST-004 (w281-s5d): never copy native stdout
                    # into a projected backend cell — that fabricated
                    # byte-parity is exactly cached-output replay.
                    # Unmeasured stdout stays None (unverifiable).
                    "stdout": None,
                }
            measurements[name][speed] = speed_entry
    return {
        "schema_version": 1,
        "programs": programs,
        "measurements": measurements,
        "meta": {
            "generator": "scripts/perf_nofib_scaling.py --build (WO77)",
            "runner": ("native-hs/driver/NofibScalingRunner.hs "
                       "under ghc -O2; warm means, genuineness checksums, "
                       "exact stdout bytes"),
            "perf_history_snapshot": snapshot_id,
            "backends": list(SCALING_BACKENDS),
            "notes": ("native cells measured; jvm_temurin projected from "
                      "perf-history single-benchmark ratios; jvm_graalvm "
                      "from their geomean; clr/wasmgc/llvm from single-point "
                      "backend summaries with own-geomean fallback"),
        },
    }


def write_nofib_scaling_dataset(dataset: dict,
                               output_path: str | Path) -> Path:
    """Write the dataset deterministically (sorted keys, fixed indent)."""
    out = Path(output_path)
    out.write_text(json.dumps(dataset, indent=2, sort_keys=True) + "\n",
                   encoding="utf-8")
    return out


def _build_main(argv: list[str]) -> int:
    """Refuse ratio-projected scaling generation (INV-TEST-004).

    Lane 100 retired the ``--build`` projection generator: assembling
    ``nofib-scaling-multibackend.json`` by multiplying native means with
    ``geomean-ratio-projection`` / ``single-point-ratio-projection``
    ratios fabricates cross-backend numbers that rendered as measured
    ``ms``. ``build_nofib_scaling_dataset`` is kept as a pure helper
    for reference, but the CLI entry point fails closed — ingest real
    directly measured canonical multi-speed runs instead.
    """
    import sys as _sys2
    print("perf_nofib_scaling: REFUSED: ratio-projected scaling dataset "
          "generation retired under INV-TEST-004 (Lane 100); "
          "`--build` would fabricate cross-backend `ms` from "
          "geomean/single-point ratios instead of directly measured "
          "multi-speed runs with same-source `.hs` provenance",
          file=_sys2.stderr)
    return 2


if __name__ == "__main__":
    import sys as _sys
    if "--build" in _sys.argv:
        _sys.argv.remove("--build")
        raise SystemExit(_build_main(_sys.argv[1:]))
    import unittest as _unittest
    _unittest.main()
