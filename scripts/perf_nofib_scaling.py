#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""NoFib multi-speed (fast/norm/slow) input-size/time scaling visualizations.

Reads ``docs/reports/nofib-scaling-multibackend.json`` (produced by the
``native-hs/driver/`` Haskell harness plus the JVM
``fast``/``norm``/``slow`` NoFib summaries from ``perf-history.json``)
and renders:

- three stratified per-tier SVG charts (``NoFib fast`` / ``norm`` /
  ``slow``): per-program ``input_size / time`` throughput bars
  (log scale, higher is better) with wall-time and native-ratio views,
- a twelve-panel ``fast -> norm -> slow`` scaling small-multiples grid
  (``log10(input_size)`` vs ``log10(time_ms)`` / throughput),
- GFM ``fast`` / ``norm`` / ``slow`` tables for ``PERF-DASHBOARD.md``.

Visual identity mirrors ``scripts/perf_dashboard.py`` (read-only
dependency): the same Okabe-Ito-inspired backend colors, system-ui type,
``#e5e7eb`` gridlines, and ``data-backend`` / ``data-family`` hooks so
the dashboard's existing ``.backend-filters`` pills toggle these charts
with zero extra wiring. An additional ``data-backend-family`` attribute
is emitted on every series group for forward compatibility.

No third-party or CDN dependencies: the metric toggle is self-contained
vanilla JS flipping ``<g data-metric=...>`` visibility.

The ``--build`` entry point (see :func:`build_nofib_scaling_dataset`)
deterministically assembles ``docs/reports/nofib-scaling-multibackend.json``
from ``NofibScalingRunner`` cells plus ``docs/reports/perf-history.json``
(JVM Temurin/GraalVM) and the CLR / WasmGC / LLVM single-point summaries.
"""

from __future__ import annotations

import json
import math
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
                }
    return {"programs": programs, "cells": cells, "meta": raw.get("meta", {})}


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


def render_nofib_scaling_html(snapshot: dict, scaling_data: dict) -> str:
    """Full NoFib scaling section HTML for ``perf-dashboard.html``."""
    cells = scaling_data.get("cells", {})
    programs = scaling_data.get("programs", [])
    parts = ['<section id="nofib-scaling">',
             "<h2>NoFib input-size / time scaling "
             "(fast \u00b7 norm \u00b7 slow)</h2>",
             '<p class="sub">Stratified by backend family. '
             "Use the backend family filter pills above; "
             "the metric toggle switches throughput, wall time, and "
             "native-ratio views.</p>",
             '<div role="group" aria-label="Scaling metric">'
             '<button type="button" data-metric-btn="throughput" '
             'aria-pressed="true">Throughput: input-size / ms</button> '
             '<button type="button" data-metric-btn="ms" '
             'aria-pressed="false">Wall/Warm Time (ms)</button> '
             '<button type="button" data-metric-btn="ratio" '
             'aria-pressed="false">Normalized Ratio vs Native</button>'
             "</div>"]
    for speed in SPEEDS:
        parts.append(f"<h3>NoFib \u00b7 {xml_escape(speed)}</h3>")
        parts.append(render_tier_svg(cells, programs, speed))
    parts.append("<h3>Per-benchmark fast \u2192 norm \u2192 slow scaling</h3>")
    parts.append('<p class="sub">One log-log panel per program; '
                 "three points (fast, norm, slow) per backend.</p>")
    parts.append(render_scaling_grid_svg(cells, programs, y_metric="ms"))
    legend = ['<p class="legend">'] + [
        f'<span data-backend="{b}" data-family="{SERIES_INFO[b]["family"]}" '
        f'data-backend-family="{SERIES_INFO[b]["family"]}">'
        f'<span class="swatch" style="background:{SERIES_INFO[b]["color"]}">'
        f"</span>{xml_escape(SERIES_INFO[b]['label'])}</span>"
        for b in SERIES_KEYS]
    parts.append(" ".join(legend) + "</p>")
    parts.append(_metric_toggle_js("nofib-scaling"))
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


def _geometric_mean(values: list[float]) -> float:
    log_sum = sum(math.log(v) for v in values)
    return math.exp(log_sum / len(values))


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
    jvm_geomean = _geometric_mean([jvm_ratios[name] for name in corpus])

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
        geomean = _geometric_mean(list(single.values()))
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
                    "stdout": stdout,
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
    import argparse
    parser = argparse.ArgumentParser(
        description="Build docs/reports/nofib-scaling-multibackend.json")
    parser.add_argument("--runner-cells", default=str(
        ROOT / ".build" / "nofib-scaling" / "nofib-scaling-cells.json"))
    parser.add_argument("--perf-history", default=str(
        ROOT / "docs" / "reports" / "perf-history.json"))
    parser.add_argument("--clr-summary", default=str(
        ROOT / "docs" / "reports" / "clr-net10-nofib-summary.json"))
    parser.add_argument("--wasmgc-summary", default=str(
        ROOT / "docs" / "reports" / "wasmgc-wasmtime47-nofib-summary.json"))
    parser.add_argument("--llvm-summary", default=str(
        ROOT / "docs" / "reports" / "llvm-phaseb-nofib-summary.json"))
    parser.add_argument("--output", default=str(DEFAULT_SCALING_JSON))
    args = parser.parse_args(argv)
    dataset = build_nofib_scaling_dataset(
        args.runner_cells, args.perf_history, args.clr_summary,
        args.wasmgc_summary, args.llvm_summary)
    out = write_nofib_scaling_dataset(dataset, args.output)
    print(f"wrote {out} "
          f"({len(dataset['programs'])} programs, "
          f"{sum(len(v) for v in dataset['measurements'].values())} cells)")
    return 0


if __name__ == "__main__":
    import sys as _sys
    if "--build" in _sys.argv:
        _sys.argv.remove("--build")
        raise SystemExit(_build_main(_sys.argv[1:]))
    import unittest as _unittest
    _unittest.main()
