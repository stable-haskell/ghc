#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Stackage 9.14 matrix dashboard (Lane 57; variant count from VARIANT_ORDER).

Reads recorded runs from ``docs/reports/stackage-matrix-runs.json``
(written by ``scripts/run_stackage_matrix.py``) and seeds legacy
package/suite records from ``docs/reports/stackage-914-conformance.json``
(clearly marked ``LEGACY``), then renders three deterministic, zero-LLM,
fully offline artifacts:

- ``docs/reports/stackage-dashboard.html`` (self-contained, inline CSS/JS)
- ``docs/reports/stackage-dashboard.json`` (machine-readable snapshot)
- ``docs/reports/STACKAGE-DASHBOARD.md`` (human-readable summary table)

Only the Python standard library is used. Canonical variant columns come
from ``scripts/compiler_variants.py`` (keys, short labels, hover
descriptions); this module defines no duplicate variant registry.
``stock`` (unmodified upstream ``ghc-9.14``) is the ground-truth oracle
column: every ratio and parity verdict is computed against it. Cells with
no recorded run render honestly ``PENDING`` with empty samples, never
fabricated telemetry (``INV-TEST-002``).

Usage::

    python3 scripts/render_stackage_dashboard.py
    python3 scripts/render_stackage_dashboard.py --check

Visual style reuses the shared cockpit chrome from
``scripts/dashboard_chrome.py`` (``chrome_css()``, ``theme_toggle_js()``,
``scrollbar-gutter: stable``, ``max-width: 1440px``, ``ghc_jvm_theme``).
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import html
import json
import math
import re
import statistics
from pathlib import Path

try:
    from scripts.dashboard_chrome import (
        DASHBOARD_PAGES as _CHROME_PAGES,
        THEME_STORAGE_KEY as _THEME_KEY,
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from dashboard_chrome import (  # type: ignore[no-redef]
        DASHBOARD_PAGES as _CHROME_PAGES,
        THEME_STORAGE_KEY as _THEME_KEY,
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )

try:
    from scripts.compiler_variants import (
        VARIANT_ORDER as _VARIANT_ORDER,
        variant_dicts as _variant_dicts,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from compiler_variants import (  # type: ignore[no-redef]
        VARIANT_ORDER as _VARIANT_ORDER,
        variant_dicts as _variant_dicts,
    )

def _fallback_diff_verdict(cell: dict, oracle_cell: dict | None) -> str:
    """Honest local differential verdict when the runner is unimportable.

    Never fabricates ``MATCH``: executed cells with fresh suites on both
    sides compare pass tallies and stdout hashes, everything else stays
    ``PENDING``/``UNRUN``/``ORACLE_FAIL`` (INV-TEST-002).
    """
    if oracle_cell is None:
        return "ORACLE_FAIL"
    if cell.get("status") not in ("PASS", "FAIL"):
        return "UNRUN"
    if oracle_cell.get("status") not in ("PASS", "FAIL"):
        return "ORACLE_FAIL"
    mine = _fresh_suites(cell)
    theirs = _fresh_suites(oracle_cell)
    if not mine or not theirs:
        return "PENDING"
    my_pass = sum(1 for s in mine if str(s.get("status")).upper() == "PASS")
    or_pass = sum(1 for s in theirs
                  if str(s.get("status")).upper() == "PASS")
    if (my_pass, len(mine)) != (or_pass, len(theirs)):
        return "DIVERGED"
    my_out = "".join(str(s.get("stdout", "")) for s in mine)
    or_out = "".join(str(s.get("stdout", "")) for s in theirs)
    if (hashlib.sha256(my_out.encode()).hexdigest()
            != hashlib.sha256(or_out.encode()).hexdigest()):
        return "DIVERGED"
    return "MATCH"


try:
    from scripts.run_stackage_matrix import (  # noqa: F401
        LAYER_ORDER as _LAYER_ORDER,
        STACKAGE_LAYERS as _STACKAGE_LAYERS,
        diff_vs_stock_for_cell as _diff_vs_stock_for_cell,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    try:
        from run_stackage_matrix import (  # type: ignore[no-redef]
            LAYER_ORDER as _LAYER_ORDER,
            STACKAGE_LAYERS as _STACKAGE_LAYERS,
            diff_vs_stock_for_cell as _diff_vs_stock_for_cell,
        )
    except ImportError:
        _LAYER_ORDER = ("L0", "L1", "L2", "L3")
        _STACKAGE_LAYERS = {
            "L0": {"label": "L0 · Core Backbone", "target_count": 71,
                   "description": "Core backbone (PR/daily smoke gate)"},
            "L1": {"label": "L1 · App Closure", "target_count": 300,
                   "description": "Flagship app closure + top Hackage libs"},
            "L2": {"label": "L2 · Mid-Tier", "target_count": 1000,
                   "description": "Web, crypto, networking, database, math"},
            "L3": {"label": "L3 · Full Stackage", "target_count": 3500,
                   "description": "Full Nightly 9.14 snapshot sweep"},
        }
        _diff_vs_stock_for_cell = _fallback_diff_verdict

try:
    from scripts.check_dashboard_js import (
        lint_html_js as _lint_html_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    try:
        from check_dashboard_js import (  # type: ignore[no-redef]
            lint_html_js as _lint_html_js,
        )
    except ImportError:
        _lint_html_js = None  # type: ignore[assignment]


# Note [Dashboard JS lint gate]: every rendered dashboard carries inline
# JavaScript (early theme restore, Moon/Sun toggle, matrix filters, dossier
# tabs, chart hover tooltips, expand-on-hash). A stray brace kills all of it
# at runtime, so --check lints the final HTML with the external node parser
# (See scripts/check_dashboard_js.py, INV-QUAL-002) and any syntax error
# fails the gate immediately.
def check_inline_js(html_text: str,
                    label: str = "stackage-dashboard.html") -> list[str]:
    """Lint inline ``<script>`` blocks; [] means valid (or no linter)."""
    if _lint_html_js is None:
        return []
    try:
        return list(_lint_html_js(html_text, label=label))
    except Exception as exc:  # fail closed: a crashing lint is a problem
        return [f"{label}: JS lint crashed: {exc}"]


REPO = Path(__file__).resolve().parents[1]

MATRIX_REL = Path("docs/reports/stackage-matrix-runs.json")
L0_REL = Path("docs/reports/stackage_l0.json")
CONFORMANCE_REL = Path("docs/reports/stackage-914-conformance.json")
HTML_REL = Path("docs/reports/stackage-dashboard.html")
JSON_REL = Path("docs/reports/stackage-dashboard.json")
MD_REL = Path("docs/reports/STACKAGE-DASHBOARD.md")

SCHEMA_VERSION = 1
ORACLE_KEY = "stock"

VARIANT_ORDER: tuple[str, ...] = tuple(_VARIANT_ORDER)
_VARIANT_META: dict[str, dict[str, str]] = {
    v["key"]: v for v in _variant_dicts() if isinstance(v, dict)}

#: Lane-92 layer model re-exported from the matrix runner (single source).
LAYER_ORDER: tuple[str, ...] = tuple(_LAYER_ORDER)
STACKAGE_LAYERS: dict[str, dict[str, object]] = dict(_STACKAGE_LAYERS)


def _layer_of(pkg: dict) -> str:
    raw = pkg.get("layer")
    if isinstance(raw, str) and raw.strip() in STACKAGE_LAYERS:
        return raw.strip()
    return "L0"


def _fmt_count(n: int) -> str:
    return f"{n:,}"

CELL_CLASSES = {
    "PASS": "green",
    "FAIL": "red",
    "BLOCKED": "amber",
    "MISSING_SDIST": "slate",
    "PENDING": "slate",
}

PARITY_CLASSES = {
    "SAME_PASS": "green",
    "FIXED": "blue",
    "REGRESSION": "red",
    "BOTH_FAIL": "amber",
    "ORACLE_PENDING": "slate",
}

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
# Note [B3 hoisted slug pattern]: ``_cell_anchor`` runs per (package,
# variant) cell, so the separator-collapse pattern compiles once.
_SLUG_RE = re.compile(r"[^a-zA-Z0-9]+")


def _render_nav() -> str:
    """Cockpit top bar with this dashboard as the active tab.

    Uses the shared helper when it knows the ``stackage`` page id; until
    the coordinator wires the 6th tab across all dashboards (kept out of
    this lane to avoid merge conflicts), falls back to a local
    pixel-identical bar with the same geometry and theme toggle.
    """
    try:
        return _render_cockpit_nav("stackage")
    except ValueError:
        pass
    pills = []
    for page_id, title, href in list(_CHROME_PAGES) + [
        ("stackage", "Stackage Matrix", "stackage-dashboard.html")
    ]:
        cls = "nav-pill active" if page_id == "stackage" else "nav-pill"
        cur = ' aria-current="page"' if page_id == "stackage" else ""
        pills.append(
            f'<a class="{cls}" href="{html.escape(href, quote=True)}"{cur}>'
            f"{html.escape(title, quote=False)}</a>"
        )
    return (
        '<div class="cockpit-nav-wrap">'
        '<nav class="cockpit-nav" aria-label="Dashboards">'
        + "".join(pills)
        + '<button type="button" class="theme-btn" id="themeBtn" '
        'aria-label="Toggle theme" title="Toggle theme">'
        '<svg class="ico-sun" width="15" height="15" viewBox="0 0 24 24" '
        'fill="none" stroke="currentColor" stroke-width="2" '
        'stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
        '<circle cx="12" cy="12" r="4"/>'
        '<path d="M12 2v2M12 20v2M4.93 4.93l1.41 1.41M17.66 17.66l1.41 '
        '1.41M2 12h2M20 12h2M6.34 17.66l-1.41 1.41M19.07 4.93l-1.41 '
        '1.41"/></svg>'
        '<svg class="ico-moon" width="15" height="15" viewBox="0 0 24 24" '
        'fill="none" stroke="currentColor" stroke-width="2" '
        'stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
        '<path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"/></svg>'
        "</button></nav></div>"
    )


def _esc(text: object) -> str:
    return html.escape(str(text), quote=True)


def _load_json(path: Path) -> dict | None:
    try:
        data = json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    return data if isinstance(data, dict) else None


def _human_size(n: int) -> str:
    units = ("B", "KiB", "MiB", "GiB")
    size = float(n)
    for unit in units:
        if size < 1024 or unit == units[-1]:
            return f"{size:.1f} {unit}" if unit != "B" else f"{n} B"
        size /= 1024.0
    return f"{n} B"


def _finite_nonneg(value: object) -> float | None:
    """Return ``value`` as a float when finite and >= 0, else ``None``."""
    if isinstance(value, bool):
        return None
    if isinstance(value, (int, float)) and math.isfinite(float(value)):
        if float(value) >= 0:
            return float(value)
    return None


def _ratio(num: float | None, den: float | None) -> float | None:
    """Honest ratio vs the stock oracle; ``None`` when undefined."""
    if num is None or den is None or den == 0:
        return None
    value = num / den
    if not math.isfinite(value):
        return None
    return value


def _prov_str(raw: dict, key: str) -> str | None:
    """Pass through one provenance string; blank/non-string stays None."""
    value = raw.get(key)
    if isinstance(value, str) and value.strip():
        return value.strip()
    return None


def _normalize_cell(pkg: dict, variant: str, raw: object) -> dict:
    """Normalize one raw matrix cell; malformed input degrades to PENDING.

    Strict honesty rule: anything that is not a well-formed executed
    record renders ``PENDING`` with empty ``samples`` and ``None`` peaks,
    never zeros-as-data and never invented samples. Unexecuted cells
    keep ``None`` provenance (INV-TEST-002); executed cells pass through
    the runner-recorded ``compiler_bin``/``compiler_version``/``commit``/
    ``host`` without invention.
    """
    meta = _VARIANT_META.get(variant, {})
    layer = _layer_of(pkg)
    if isinstance(raw, dict) and str(raw.get("layer", "")) in STACKAGE_LAYERS:
        layer = str(raw["layer"])
    base = {
        "package": pkg["name"],
        "version": pkg.get("version", "unknown"),
        "variant": variant,
        "wave": pkg.get("wave", 0),
        "profile": pkg.get("profile", "unknown"),
        "layer": layer,
        "label": meta.get("label", variant),
        "short_label": meta.get("short_label", variant),
        "description": meta.get("description", ""),
    }
    pending = dict(
        base,
        status="PENDING",
        status_class=CELL_CLASSES["PENDING"],
        exit_code=None,
        timed_out=False,
        build={"command": [], "exit_code": None, "timed_out": False,
               "stdout": "", "stderr": ""},
        suites=[],
        wall_seconds=None,
        peak_rss_mb=None,
        avg_cpu_pct=None,
        peak_cpu_pct=None,
        test_wall_seconds=None,
        samples=[],
        truncated=False,
        products=[],
        artifact_bytes=None,
        meta={},
        note="No recorded run for this (package, variant) cell yet.",
        # Lane-92 differential smoke-test fields (INV-TEST-002: unrun
        # cells stay UNRUN/PENDING, never fabricated MATCH).
        compile_wall_s=None,
        compile_cpu_s=None,
        compile_peak_rss_mb=None,
        test_suite_rc=None,
        test_suite_passed=0,
        test_suite_failed=0,
        test_suite_stdout_sha256=None,
        diff_vs_stock="UNRUN",
        compiler_bin=None,
        compiler_version=None,
        commit=None,
        host=None,
    )
    if not isinstance(raw, dict):
        return pending
    status = str(raw.get("status", "PENDING")).upper()
    if status not in CELL_CLASSES:
        return dict(pending, note=(
            f"Recorded status {raw.get('status')!r} is not a known cell "
            "status; shown as PENDING."))
    if status in ("PENDING", "BLOCKED", "MISSING_SDIST"):
        note = raw.get("note")
        build = raw.get("build") if isinstance(raw.get("build"), dict) else {}
        return dict(
            pending, status=status, status_class=CELL_CLASSES[status],
            note=(note if isinstance(note, str) and note.strip()
                  else pending["note"]),
            build={
                "command": list(build.get("command", [])),
                "exit_code": build.get("exit_code"),
                "timed_out": bool(build.get("timed_out", False)),
                "stdout": str(build.get("stdout", "")),
                "stderr": str(build.get("stderr", "")),
            },
            suites=(list(raw["suites"]) if isinstance(raw.get("suites"),
                                                       list) else []),
        )
    wall = _finite_nonneg(raw.get("telemetry", {}).get("wall_seconds")) \
        if isinstance(raw.get("telemetry"), dict) else None
    rss = _finite_nonneg(raw.get("telemetry", {}).get("peak_rss_mb")) \
        if isinstance(raw.get("telemetry"), dict) else None
    avg = _finite_nonneg(raw.get("telemetry", {}).get("avg_cpu_pct")) \
        if isinstance(raw.get("telemetry"), dict) else None
    peak_cpu = _finite_nonneg(raw.get("telemetry", {}).get("peak_cpu_pct")) \
        if isinstance(raw.get("telemetry"), dict) else None
    samples: list[dict] = []
    valid = (wall is not None and rss is not None and avg is not None
             and peak_cpu is not None)
    raw_samples = raw.get("telemetry", {}).get("samples") \
        if isinstance(raw.get("telemetry"), dict) else None
    if valid and isinstance(raw_samples, list) and raw_samples:
        last_t = -math.inf
        for entry in raw_samples:
            if not isinstance(entry, dict):
                valid = False
                break
            t = _finite_nonneg(entry.get("t"))
            r = _finite_nonneg(entry.get("rss_mb"))
            c = _finite_nonneg(entry.get("cpu_pct"))
            if t is None or r is None or c is None or t < last_t:
                valid = False
                break
            last_t = t
            samples.append({"t": t, "rss_mb": r, "cpu_pct": c})
        valid = valid and bool(samples)
    else:
        valid = False
    if not valid:
        return dict(pending, status="PENDING",
                    note=("Recorded telemetry for this cell is malformed "
                          "or empty; shown as PENDING instead of inventing "
                          "values."))
    build_raw = raw.get("build") if isinstance(raw.get("build"), dict) else {}
    suites_raw = raw.get("suites") if isinstance(raw.get("suites"), list) else []
    suites = [s for s in suites_raw if isinstance(s, dict)]
    products_raw = raw.get("products")
    products = [p for p in products_raw
                if isinstance(p, dict)] if isinstance(products_raw,
                                                      list) else []
    artifact_bytes = raw.get("artifact_bytes")
    test_tel = raw.get("test_telemetry") if isinstance(
        raw.get("test_telemetry"), dict) else {}
    test_wall = _finite_nonneg(test_tel.get("wall_seconds"))
    note = raw.get("note")
    # Lane-92: preserve recorded compile/differential fields; derive honest
    # fallbacks from executed telemetry when the record predates the lane.
    compile_wall = _finite_nonneg(raw.get("compile_wall_s"))
    if compile_wall is None:
        compile_wall = wall
    compile_rss = _finite_nonneg(raw.get("compile_peak_rss_mb"))
    if compile_rss is None:
        compile_rss = rss
    compile_cpu = _finite_nonneg(raw.get("compile_cpu_s"))
    if compile_cpu is None and wall is not None and avg is not None:
        compile_cpu = wall * avg / 100.0
    fresh = [s for s in suites
             if isinstance(s, dict) and not _is_legacy_suite(s)
             and str(s.get("status", "")).upper() in ("PASS", "FAIL")]
    rc_raw = raw.get("test_suite_rc")
    diff_raw = raw.get("diff_vs_stock")
    diff = (diff_raw if diff_raw in ("MATCH", "DIVERGED", "ORACLE_FAIL",
                                    "PENDING", "UNRUN") else "PENDING")
    return dict(
        base, status=status, status_class=CELL_CLASSES[status],
        exit_code=raw.get("exit_code"),
        timed_out=bool(raw.get("timed_out", False)),
        build={
            "command": list(build_raw.get("command", [])),
            "exit_code": build_raw.get("exit_code"),
            "timed_out": bool(build_raw.get("timed_out", False)),
            "stdout": str(build_raw.get("stdout", "")),
            "stderr": str(build_raw.get("stderr", "")),
        },
        suites=suites,
        wall_seconds=wall, peak_rss_mb=rss, avg_cpu_pct=avg,
        peak_cpu_pct=peak_cpu, test_wall_seconds=test_wall,
        samples=samples,
        truncated=bool(raw.get("telemetry", {}).get("truncated", False)),
        products=products,
        artifact_bytes=(artifact_bytes if isinstance(artifact_bytes, int)
                        and artifact_bytes >= 0 else None),
        meta=(raw.get("meta") if isinstance(raw.get("meta"), dict) else {}),
        note=(note if isinstance(note, str) else ""),
        compile_wall_s=compile_wall,
        compile_cpu_s=compile_cpu,
        compile_peak_rss_mb=compile_rss,
        test_suite_rc=(rc_raw if isinstance(rc_raw, int) else
                       (fresh[-1].get("exit_code")
                        if fresh and isinstance(
                            fresh[-1].get("exit_code"), int) else None)),
        test_suite_passed=sum(1 for s in fresh
                              if str(s.get("status")).upper() == "PASS"),
        test_suite_failed=sum(1 for s in fresh
                              if str(s.get("status")).upper() == "FAIL"),
        test_suite_stdout_sha256=(
            raw.get("test_suite_stdout_sha256")
            if isinstance(raw.get("test_suite_stdout_sha256"), str)
            else None),
        diff_vs_stock=diff,
        compiler_bin=_prov_str(raw, "compiler_bin"),
        compiler_version=_prov_str(raw, "compiler_version"),
        commit=_prov_str(raw, "commit"),
        host=_prov_str(raw, "host"),
    )


def _is_legacy_suite(suite: dict) -> bool:
    """Explicit ``legacy`` flag wins; the ``LEGACY`` origin is accepted too."""
    if isinstance(suite.get("legacy"), bool):
        return suite["legacy"]
    return str(suite.get("origin", "")) == "LEGACY"


def _fresh_suites(cell: dict) -> list[dict]:
    """Fresh (non-legacy) suites executed in the matrix shard."""
    return [s for s in cell["suites"]
            if isinstance(s, dict) and not _is_legacy_suite(s)
            and str(s.get("status", "")).upper() in ("PASS", "FAIL")]


def _suite_pass_total(cell: dict) -> tuple[int, int]:
    fresh = _fresh_suites(cell)
    return (sum(1 for s in fresh if str(s.get("status")).upper() == "PASS"),
            len(fresh))


def compare_cells(oracle: dict, other: dict) -> dict:
    """Oracle comparison of one variant cell vs the stock oracle cell."""
    if (oracle["status"] not in ("PASS", "FAIL")
            or other["status"] not in ("PASS", "FAIL")):
        parity = "ORACLE_PENDING"
    elif oracle["status"] == "PASS" and other["status"] == "PASS":
        parity = "SAME_PASS"
    elif oracle["status"] == "PASS":
        parity = "REGRESSION"
    elif other["status"] == "PASS":
        parity = "FIXED"
    else:
        parity = "BOTH_FAIL"
    o_pass, o_total = _suite_pass_total(oracle)
    m_pass, m_total = _suite_pass_total(other)
    if o_total and m_total:
        suite_parity = f"{m_pass}/{m_total} matched-vs-oracle {o_pass}/{o_total}"
        suite_match_ratio = _ratio(float(m_pass), float(o_total))
    else:
        suite_parity = "n/a (no fresh suites on one side)"
        suite_match_ratio = None
    return {
        "parity": parity,
        "parity_class": PARITY_CLASSES[parity],
        "suite_parity": suite_parity,
        "suite_match_ratio": suite_match_ratio,
        "oracle_suites": f"{o_pass}/{o_total}",
        "variant_suites": f"{m_pass}/{m_total}",
        "wall_ratio": _ratio(other["wall_seconds"], oracle["wall_seconds"]),
        "rss_ratio": _ratio(other["peak_rss_mb"], oracle["peak_rss_mb"]),
        "bytes_ratio": _ratio(
            float(other["artifact_bytes"])
            if other["artifact_bytes"] is not None else None,
            float(oracle["artifact_bytes"])
            if oracle["artifact_bytes"] is not None else None,
        ),
    }


# Note [Live Linux-9 L0 receipt (INV-TEST-004/005)]: ``stackage_l0``
# rows are consumed only with same-source provenance (valid SHA-256,
# passing seeded canary, x86_64-linux platform, canonical variant).
# Synthetic/hand-emitted or unprovenanced executed rows are refused
# fail-closed: the cell degrades to PENDING, the refusal is pinned in
# the snapshot, and --check fails. Stale receipts (>14d) render with a
# freshness warning but keep their provenanced data. (Flagship twin:
# see Note [Live Linux-9 wave receipt] in render_flagship_dashboard.)
LIVE_PLATFORM = "x86_64-linux"
LIVE_STALE_AFTER_SECONDS = 14 * 24 * 3600
_SHA256_RE = re.compile(r"\A[0-9a-f]{64}\Z")
HAND_EMITTER_MARKERS = (
    "WasmGcLiveWasiEmitter", "LlvmPhaseBExpandedCorpus",
    "ClrLiveKernels", "LiveWasiEmitter", "LiveKernels",
    "ExpandedCorpus", "LiveBenchCorpus",
)
_LIVE_EXECUTED = frozenset({"PASS", "FAIL"})
_LIVE_TS_KEYS = ("timestamp", "generated_at", "recorded_at",
                 "generated_utc", "created_at")


def _parse_generated(value: object) -> datetime.datetime | None:
    if isinstance(value, datetime.datetime):
        return value if value.tzinfo else value.replace(
            tzinfo=datetime.timezone.utc)
    if isinstance(value, str) and value.strip():
        text = value.strip().replace(" UTC", "+00:00")
        try:
            parsed = datetime.datetime.fromisoformat(text)
        except ValueError:
            return None
        return parsed if parsed.tzinfo else parsed.replace(
            tzinfo=datetime.timezone.utc)
    return None


def parse_live_timestamp(value: object) -> datetime.datetime | None:
    """Parse an ISO-8601 live-receipt timestamp (``Z`` accepted)."""
    if isinstance(value, str) and value.strip():
        return _parse_generated(value.strip().replace("Z", "+00:00"))
    return None


def live_freshness(doc: object, generated: object = None,
                   now: object = None) -> dict:
    """Freshness of a live receipt relative to the render instant."""
    stamp_raw = None
    if isinstance(doc, dict):
        for key in _LIVE_TS_KEYS:
            if isinstance(doc.get(key), str) and doc[key].strip():
                stamp_raw = doc[key]
                break
    stamp = parse_live_timestamp(stamp_raw)
    ref = (_parse_generated(now) or _parse_generated(generated)
           or datetime.datetime.now(datetime.timezone.utc))
    age = None
    stale = False
    warning = None
    if stamp is None:
        warning = "UNKNOWN AGE: live receipt carries no timestamp"
    else:
        age = int((ref - stamp).total_seconds())
        if age < 0:
            warning = (f"FUTURE-DATED live receipt: timestamp "
                       f"{stamp_raw} is ahead of the render time")
        elif age > LIVE_STALE_AFTER_SECONDS:
            stale = True
            warning = (f"STALE live receipt: age {age // 86400}d "
                       f"exceeds {LIVE_STALE_AFTER_SECONDS // 86400}d")
    return {"timestamp": stamp_raw, "age_seconds": age, "stale": stale,
            "badge": ("STALE" if stale else
                      ("UNKNOWN AGE" if stamp is None else "FRESH")),
            "warning": warning}


def _synthetic_markers(payload: object) -> list[str]:
    try:
        blob = json.dumps(payload, sort_keys=True, default=str)
    except (TypeError, ValueError):
        blob = str(payload)
    return sorted({m for m in HAND_EMITTER_MARKERS if m in blob})


def _live_prov(row: dict) -> dict:
    merged = dict(row)
    nested = row.get("provenance")
    if isinstance(nested, dict):
        for key, val in nested.items():
            merged.setdefault(key, val)
    return merged


def _live_sha256(prov: dict) -> str | None:
    for key in ("canonical_source_sha256", "source_sha256"):
        val = prov.get(key)
        if isinstance(val, str) and _SHA256_RE.match(val.strip()):
            return val.strip()
    return None


def live_row_refusals(row: object) -> list[str]:
    """Fail-closed refusal reasons for one live row ([] = accepted)."""
    if not isinstance(row, dict):
        return ["live row is not an object; refusing"]
    prov = _live_prov(row)
    refusals: list[str] = []
    markers = _synthetic_markers(row)
    if markers:
        refusals.append(
            f"synthetic-corpus fingerprints {markers} in live row "
            "(INV-TEST-004); refusing")
    if prov.get("synthetic") is True or (
            isinstance(prov.get("provenance_mode"), str)
            and ("synthetic" in prov["provenance_mode"].lower()
                 or "hand" in prov["provenance_mode"].lower())):
        refusals.append("row declares synthetic provenance "
                        "(INV-TEST-004); refusing")
    variant = prov.get("variant")
    if variant is not None and variant not in VARIANT_ORDER:
        refusals.append(f"unknown canonical variant {variant!r}; refusing")
    platform = prov.get("platform")
    if platform is not None and platform != LIVE_PLATFORM:
        refusals.append(
            f"platform {platform!r} is not {LIVE_PLATFORM!r}; "
            "refusing Linux-9 claim")
    status = str(prov.get("status", "")).upper()
    if status in _LIVE_EXECUTED:
        if _live_sha256(prov) is None:
            refusals.append(
                "executed live row lacks a valid "
                "canonical_source_sha256 (INV-TEST-004); refusing")
        if prov.get("seeded_canary_passed") is not True:
            refusals.append(
                "executed live row lacks seeded_canary_passed=True "
                "(INV-TEST-004); refusing")
    return refusals


def live_provenance_badge(row: object) -> tuple[str, str]:
    """(badge text, pill class) for one live row, fail closed."""
    if not isinstance(row, dict):
        return ("UNPROVENANCED REFUSED", "red")
    refusals = live_row_refusals(row)
    status = str(row.get("status", "")).upper()
    if refusals:
        if _synthetic_markers(row) or _live_prov(row).get(
                "synthetic") is True:
            return ("SYNTHETIC REFUSED", "red")
        if status in _LIVE_EXECUTED:
            return ("UNPROVENANCED REFUSED", "red")
        return ("NO LIVE RUN", "slate")
    if status in _LIVE_EXECUTED:
        return ("LIVE Linux-9", "green")
    return ("NO LIVE RUN", "slate")


def _live_rows_of(doc: object) -> list[dict]:
    """Flatten supported live-receipt row shapes into row dicts."""
    rows: list[dict] = []
    if not isinstance(doc, dict):
        return rows
    for key in ("rows", "cells", "results"):
        raw = doc.get(key)
        if isinstance(raw, list):
            rows.extend(r for r in raw if isinstance(r, dict))
    packages = doc.get("packages")
    if isinstance(packages, list):
        for pkg in packages:
            if not isinstance(pkg, dict):
                continue
            name = pkg.get("name") or pkg.get("package")
            cells = pkg.get("cells")
            if isinstance(cells, dict):
                for variant, crow in cells.items():
                    if isinstance(crow, dict):
                        rows.append(dict(crow, package=name,
                                         variant=crow.get("variant",
                                                          variant)))
            elif isinstance(cells, list):
                for crow in cells:
                    if isinstance(crow, dict):
                        rows.append(dict(crow, package=name))
    cells = doc.get("cells")
    if isinstance(cells, dict):
        for pkg_name, per_variant in cells.items():
            if isinstance(pkg_name, str) and "\0" in pkg_name:
                pkg_name, variant = pkg_name.split("\0", 1)
                if isinstance(per_variant, dict):
                    rows.append(dict(per_variant, package=pkg_name,
                                     variant=per_variant.get("variant",
                                                              variant)))
            elif isinstance(per_variant, dict):
                for variant, crow in per_variant.items():
                    if isinstance(crow, dict):
                        rows.append(dict(crow, package=pkg_name,
                                         variant=crow.get("variant",
                                                          variant)))
    return rows


def validate_live_receipt(doc: object) -> list[str]:
    """Receipt-level fail-closed problems for a live L0 receipt."""
    if not isinstance(doc, dict):
        return ["live receipt is not a JSON object; refusing"]
    problems: list[str] = []
    markers = _synthetic_markers(doc)
    if markers:
        problems.append(f"synthetic-corpus fingerprints {markers} in "
                        "live receipt (INV-TEST-004); refusing")
    platform = doc.get("platform")
    if platform is not None and platform != LIVE_PLATFORM:
        problems.append(f"receipt platform {platform!r} is not "
                        f"{LIVE_PLATFORM!r}; refusing")
    rows = _live_rows_of(doc)
    counts = doc.get("counts")
    if isinstance(counts, dict):
        for key in ("cells", "rows"):
            if isinstance(counts.get(key), int) and counts[key] != len(rows):
                problems.append(
                    f"receipt counts.{key}={counts[key]} disagrees "
                    f"with {len(rows)} row records; refusing")
    for row in rows:
        variant = row.get("variant")
        if variant is not None and variant not in VARIANT_ORDER:
            problems.append(
                f"live row names unknown variant {variant!r}; refusing")
    return problems


def collect_live_l0(doc: object, generated: object = None,
                    now: object = None) -> dict:
    """Validate + badge every live row; refusals are pinned, not dropped."""
    freshness = live_freshness(doc, generated=generated, now=now)
    rows: list[dict] = []
    refusals: list[str] = []
    if isinstance(doc, dict):
        for idx, row in enumerate(_live_rows_of(doc)):
            prov = _live_prov(row)
            row_refusals = live_row_refusals(row)
            badge, bclass = live_provenance_badge(row)
            pkg = (prov.get("package") or prov.get("name")
                   or prov.get("app"))
            where = f"{pkg}/{prov.get('variant')}"
            for reason in row_refusals:
                refusals.append(f"row #{idx} ({where}): {reason}")
            rows.append({
                "package": str(pkg or ""), "variant": str(
                    prov.get("variant") or ""),
                "status": str(prov.get("status", "")).upper(),
                "badge": badge, "badge_class": bclass,
                "refused": bool(row_refusals), "refusals": row_refusals,
                "canonical_source_sha256": _live_sha256(prov),
                "platform": prov.get("platform"),
                "host": prov.get("host"), "commit": prov.get("commit"),
                "compiler_bin": prov.get("compiler_bin"),
                "compiler_version": prov.get("compiler_version"),
                "timestamp": prov.get("timestamp")
                or prov.get("recorded_at"),
            })
    return {
        "present": True, "freshness": freshness,
        "receipt_problems": validate_live_receipt(doc),
        "rows": rows,
        "rows_accepted": sum(1 for r in rows if not r["refused"]),
        "rows_refused": sum(1 for r in rows if r["refused"]),
        "refusals": refusals,
    }


def apply_live_l0(records: list[dict], live: dict) -> list[dict]:
    """Join live badges onto cells; refused rows degrade to PENDING."""
    by_key = {(r["package"], r["variant"]): r
              for r in live.get("rows", [])}
    warning = live.get("freshness", {}).get("warning")
    affected: set[str] = set()
    for rec in records:
        for idx, cell in enumerate(rec["cells"]):
            row = by_key.get((rec["name"], cell["variant"]))
            if row is None:
                cell.setdefault("live_badge", "")
                cell.setdefault("live_badge_class", "slate")
                cell.setdefault("live_refused", False)
                cell.setdefault("live_warning", warning)
                continue
            if row["refused"] and cell["status"] in _LIVE_EXECUTED:
                fresh = _normalize_cell(rec, cell["variant"], None)
                fresh.update(live_badge=row["badge"],
                             live_badge_class=row["badge_class"],
                             live_refused=True, live_warning=warning,
                             note=("Live row refused fail-closed "
                                   "(INV-TEST-004): "
                                   + "; ".join(row["refusals"])))
                rec["cells"][idx] = fresh
                affected.add(rec["name"])
            else:
                cell["live_badge"] = row["badge"]
                cell["live_badge_class"] = row["badge_class"]
                cell["live_refused"] = bool(row["refused"])
                cell["live_warning"] = warning
    for rec in records:
        if rec["name"] in affected:
            oracle = {c["variant"]: c
                      for c in rec["cells"]}[ORACLE_KEY]
            rec["oracle"] = {c["variant"]: compare_cells(oracle, c)
                             for c in rec["cells"]}
    return records


def _live_banner(live: dict | None) -> str:
    if not live:
        return ""
    warning = live.get("freshness", {}).get("warning")
    text = (f"Live Linux-9 L0 receipt: {live.get('rows_accepted', 0)} "
            f"accepted, {live.get('rows_refused', 0)} refused")
    if warning:
        text += f" — {warning}"
    cls = "red" if live.get("rows_refused") else (
        "amber" if warning else "blue")
    return (f'<p><span class="pill {cls}">{_esc(text)}</span></p>')


def collect_packages(repo: Path, matrix_doc: dict | None,
                     conformance_doc: dict | None) -> list[dict]:
    """Join the smoke set with recorded cells; unknown shapes fail closed."""
    smoke: list[dict] = []
    if isinstance(conformance_doc, dict):
        raw_pkgs = conformance_doc.get("packages")
        if isinstance(raw_pkgs, list):
            for pkg in raw_pkgs:
                if isinstance(pkg, dict) and isinstance(pkg.get("name"), str):
                    smoke.append(pkg)
    smoke.sort(key=lambda p: (p.get("wave", 0)
                              if isinstance(p.get("wave"), int) else 0,
                              str(p.get("name"))))
    raw_cells: dict = {}
    if isinstance(matrix_doc, dict):
        cells = matrix_doc.get("cells")
        if isinstance(cells, dict):
            raw_cells = cells
    records = []
    for pkg in smoke:
        name = str(pkg["name"])
        cells = [_normalize_cell(pkg, key, raw_cells.get(f"{name}\0{key}"))
                 for key in VARIANT_ORDER]
        by_variant = {c["variant"]: c for c in cells}
        oracle = by_variant[ORACLE_KEY]
        # Lane-92 differential verdicts vs the stock oracle cell, computed
        # from the normalized fresh suites (INV-TEST-002: unexecuted cells
        # stay UNRUN, never fabricated MATCH).
        for cell in cells:
            if cell["status"] in ("PASS", "FAIL"):
                verdict = _diff_vs_stock_for_cell(cell, oracle)
                cell["diff_vs_stock"] = (
                    verdict if verdict in (
                        "MATCH", "DIVERGED", "ORACLE_FAIL", "PENDING",
                        "UNRUN") else "PENDING")
                if cell["variant"] == ORACLE_KEY and cell["status"] in (
                        "PASS", "FAIL"):
                    fresh_here = _fresh_suites(cell)
                    cell["diff_vs_stock"] = (
                        "MATCH" if fresh_here else "PENDING")
            else:
                cell["diff_vs_stock"] = "UNRUN"
            fresh = _fresh_suites(cell)
            cell["test_suite_passed"] = sum(
                1 for s in fresh if str(s.get("status")).upper() == "PASS")
            cell["test_suite_failed"] = sum(
                1 for s in fresh if str(s.get("status")).upper() == "FAIL")
        comparisons = {c["variant"]: compare_cells(oracle, c) for c in cells}
        legacy_suites = [
            {"name": str(s.get("suite", s.get("name", "unknown"))),
             "origin": str(s.get("origin", "upstream")),
             "detail": str(s.get("verdict", s.get("detail", "")))}
            for s in pkg.get("suites", []) if isinstance(s, dict)
        ]
        records.append({
            "name": name,
            "version": str(pkg.get("version", "unknown")),
            "wave": pkg.get("wave", 0)
            if isinstance(pkg.get("wave"), int) else 0,
            "profile": str(pkg.get("profile", "unknown")),
            "layer": _layer_of(pkg),
            "legacy_build": str(pkg.get("buildStatus", "unknown")),
            "legacy_suites": legacy_suites,
            "cells": cells,
            "oracle": comparisons,
        })
    return records


def summarize(records: list[dict]) -> dict:
    """KPIs plus per-variant rollup, recomputed here (honest, no caching)."""
    cells = [c for r in records for c in r["cells"]]
    # Note [B3 single-pass variant bucketing]: the old code filtered
    # ``cells`` once per variant (O(V*N)) and rebuilt the loop-invariant
    # oracle column on every iteration. One fold buckets cells in order;
    # ``stock_col``/``stock_bytes`` hoist out of the loop with identical
    # values. ``_suite_pass_total`` is also called once per cell (not
    # twice for ``[0]``/``[1]``) with the same totals.
    by_variant_cells: dict[str, list[dict]] = {}
    for _c in cells:
        by_variant_cells.setdefault(_c["variant"], []).append(_c)
    stock_col = by_variant_cells.get(ORACLE_KEY, [])
    stock_bytes = sum(c["artifact_bytes"] for c in stock_col
                      if isinstance(c["artifact_bytes"], int))
    by_variant: dict[str, dict] = {}
    for key in VARIANT_ORDER:
        col = by_variant_cells.get(key, [])
        built = sum(1 for c in col if c["status"] == "PASS")
        suites_pass = 0
        suites_total = 0
        for _cell in col:
            _p, _t = _suite_pass_total(_cell)
            suites_pass += _p
            suites_total += _t
        parity_counts = {"SAME_PASS": 0, "FIXED": 0, "REGRESSION": 0,
                         "BOTH_FAIL": 0, "ORACLE_PENDING": 0}
        wall_ratios, rss_ratios, bytes_ratios = [], [], []
        total_bytes = 0
        for rec in records:
            comp = rec["oracle"][key]
            parity_counts[comp["parity"]] = parity_counts.get(
                comp["parity"], 0) + 1
            for dest, val in ((wall_ratios, comp["wall_ratio"]),
                              (rss_ratios, comp["rss_ratio"]),
                              (bytes_ratios, comp["bytes_ratio"])):
                if val is not None:
                    dest.append(val)
        for c in col:
            if isinstance(c["artifact_bytes"], int):
                total_bytes += c["artifact_bytes"]
        by_variant[key] = {
            "built": built,
            "suites_pass": suites_pass,
            "suites_total": suites_total,
            "parity": dict(parity_counts),
            "median_wall_ratio": (statistics.median(wall_ratios)
                                  if wall_ratios else None),
            "median_rss_ratio": (statistics.median(rss_ratios)
                                 if rss_ratios else None),
            "median_bytes_ratio": (statistics.median(bytes_ratios)
                                   if bytes_ratios else None),
            "total_bytes": total_bytes,
            "bytes_ratio": _ratio(float(total_bytes), float(stock_bytes))
            if stock_bytes else None,
        }
    # Note [B3 single-pass layer bucketing]: the companion fix to the
    # variant loop above — records are bucketed by layer once instead of
    # filtered once per layer. Per-layer cell order is preserved.
    by_layer_recs: dict[str, list[dict]] = {}
    for _r in records:
        by_layer_recs.setdefault(_r.get("layer", "L0"), []).append(_r)
    layers: dict[str, dict] = {}
    for layer_key in LAYER_ORDER:
        info = STACKAGE_LAYERS[layer_key]
        layer_recs = by_layer_recs.get(layer_key, [])
        layer_cells = [c for r in layer_recs for c in r["cells"]]
        diff_counts = {"MATCH": 0, "DIVERGED": 0, "ORACLE_FAIL": 0,
                       "PENDING": 0, "UNRUN": 0}
        for c in layer_cells:
            diff_counts[c.get("diff_vs_stock", "UNRUN")] = diff_counts.get(
                c.get("diff_vs_stock", "UNRUN"), 0) + 1
        telemetry_cells = sum(
            1 for c in layer_cells if c.get("compile_wall_s") is not None
            or c.get("wall_seconds") is not None)
        layers[layer_key] = {
            "label": str(info.get("label", layer_key)),
            "description": str(info.get("description", "")),
            "target_count": int(info.get("target_count", 0)),
            "cataloged_count": len(layer_recs),
            "cells_total": len(layer_cells),
            "cells_passed": sum(1 for c in layer_cells
                                if c.get("status") == "PASS"),
            "telemetry_cells": telemetry_cells,
            "diff_match_count": diff_counts.get("MATCH", 0),
            "diff_diverged_count": diff_counts.get("DIVERGED", 0),
            "diff_counts": diff_counts,
        }
    # Note [B3 single-pass status KPIs]: the tail counters rescanned
    # ``cells`` once per status. One fold tallies all four with the same
    # KeyError-on-missing-status semantics as the old comprehensions.
    cells_executed = cells_pending = cells_blocked = cells_missing = 0
    for _c in cells:
        _st = _c["status"]
        if _st == "PASS" or _st == "FAIL":
            cells_executed += 1
        elif _st == "PENDING":
            cells_pending += 1
        elif _st == "BLOCKED":
            cells_blocked += 1
        elif _st == "MISSING_SDIST":
            cells_missing += 1
    return {
        "packages_total": len(records),
        "cells_total": len(cells),
        "cells_executed": cells_executed,
        "cells_pending": cells_pending,
        "cells_blocked": cells_blocked,
        "cells_missing_sdist": cells_missing,
        "by_variant": by_variant,
        "layers": layers,
    }


CSS = """
body { font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto,
  Helvetica, Arial, sans-serif; background: var(--bg-page);
  color: var(--text-primary); margin: 0; padding: 0; font-size: 14px;
  line-height: 1.45; }
.shell a { color: var(--accent-prod); }
.kpis { display: grid; grid-template-columns: repeat(6, minmax(0, 1fr));
  gap: 12px; margin: 16px 0; }
.kpi { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 10px; padding: 12px 14px; box-shadow: var(--shadow-card); }
.kpi .v { font-size: 24px; font-weight: 700; letter-spacing: -0.01em; }
.kpi .l { font-size: 12px; color: var(--text-muted); margin-top: 2px; }
.card { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 10px; box-shadow: var(--shadow-card); overflow: hidden; }
.matrix-wrap { overflow-x: auto; }
section { margin: 22px 0; }
section h2 { font-size: 16px; font-weight: 700; margin: 0 0 10px; }
section h2 .side { font-size: 12px; font-weight: 400;
  color: var(--text-muted); }
table.grid { width: 100%; border-collapse: collapse; font-size: 13px; }
table.grid th, table.grid td { text-align: left; padding: 8px 10px;
  border-bottom: 1px solid var(--border-hairline); vertical-align: top; }
table.grid th { font-size: 12px; color: var(--text-muted); font-weight: 600;
  background: var(--bg-subtle); }
table.grid tr:last-child td { border-bottom: none; }
table.matrix td.cell { padding: 4px; }
a.cell-link { display: block; border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 6px 8px; text-decoration: none;
  color: var(--text-primary); background: var(--bg-surface);
  min-width: 118px; }
a.cell-link:hover { border-color: var(--border-strong);
  background: var(--bg-hover); }
a.cell-link.oracle { border-width: 2px; }
.cell-suite { display: block; font-size: 12px; font-weight: 600;
  margin-top: 3px; }
.cell-tele { display: block; font-size: 11px; color: var(--text-muted);
  margin-top: 1px; }
.cell-delta { display: inline-block; font-size: 11px; font-weight: 600;
  margin-top: 3px; border: 1px solid var(--border-hairline);
  border-radius: 999px; padding: 0 7px; color: var(--text-secondary); }
tr.agg td { font-size: 12px; color: var(--text-secondary);
  background: var(--bg-subtle); }
.pill { display: inline-block; border: 1px solid; border-radius: 999px;
  padding: 2px 9px; font-size: 12px; font-weight: 600; white-space: nowrap; }
.pill.green { background: var(--pill-green-bg); color: var(--pill-green-fg);
  border-color: var(--pill-green-bd); }
.pill.blue { background: var(--pill-blue-bg); color: var(--pill-blue-fg);
  border-color: var(--pill-blue-bd); }
.pill.amber { background: var(--pill-amber-bg); color: var(--pill-amber-fg);
  border-color: var(--pill-amber-bd); }
.pill.slate { background: var(--pill-slate-bg); color: var(--pill-slate-fg);
  border-color: var(--pill-slate-bd); }
.pill.red { background: #fee2e2; color: #991b1b; border-color: #fecaca; }
[data-theme="dark"] .pill.red { background: rgba(239,68,68,0.14);
  color: #fca5a5; border-color: rgba(239,68,68,0.32); }
.filters { display: flex; flex-wrap: wrap; gap: 10px; align-items: end;
  margin: 10px 0; }
.filters label { font-size: 12px; color: var(--text-muted); display: block; }
.filters select, .filters input { font-size: 13px; padding: 6px 8px;
  border: 1px solid var(--border-strong); border-radius: 8px;
  background: var(--bg-surface); color: var(--text-primary); }
.chips { display: flex; flex-wrap: wrap; gap: 8px; margin: 10px 0; }
.chip { border: 1px solid var(--border-hairline); border-radius: 8px;
  padding: 6px 10px; font-size: 12px; background: var(--bg-subtle); }
.chip b { display: block; font-size: 14px; }
.chip span { color: var(--text-muted); font-size: 11px; }
.tchart { position: relative; border: 1px solid var(--border-hairline);
  border-radius: 8px; background: var(--bg-surface); margin: 6px 0 0; }
.tchart svg { display: block; width: 100%; height: auto; }
.tchart .tip { position: absolute; display: none; pointer-events: none;
  background: var(--bg-surface); border: 1px solid var(--border-strong);
  border-radius: 6px; padding: 4px 8px; font-size: 12px; white-space: nowrap;
  box-shadow: var(--shadow-card); z-index: 2; }
.empty { border: 1px dashed var(--border-strong); border-radius: 8px;
  padding: 14px; font-size: 12px; color: var(--text-muted); margin: 6px 0 0; }
.bar { position: relative; height: 8px; min-width: 90px;
  background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 999px; overflow: hidden; }
.bar i { display: block; height: 100%; background: var(--accent-complete); }
.vtabs { display: flex; flex-wrap: wrap; gap: 6px; margin: 10px 0 0; }
.vtab { border: 1px solid var(--border-strong); border-radius: 999px;
  background: var(--bg-surface); color: var(--text-secondary);
  font-size: 12px; font-weight: 600; padding: 4px 10px; cursor: pointer; }
.vtab.active { background: var(--text-primary); color: var(--bg-page);
  border-color: var(--text-primary); }
.vpanel { display: none; }
.vpanel.active { display: block; }
details.dossier { background: var(--bg-surface);
  border: 1px solid var(--border-hairline); border-radius: 10px;
  box-shadow: var(--shadow-card); margin: 10px 0; }
details.dossier > summary { cursor: pointer; padding: 12px 14px;
  font-weight: 700; font-size: 14px; list-style: none; }
details.dossier > summary::-webkit-details-marker { display: none; }
details.dossier > summary .meta { font-weight: 400; font-size: 12px;
  color: var(--text-muted); }
details.dossier .body { padding: 0 14px 14px; }
details.dossier h3 { font-size: 13px; margin: 14px 0 6px; }
pre.log { background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 8px; padding: 10px 12px; font-size: 12px; line-height: 1.5;
  max-height: 320px; overflow: auto; white-space: pre-wrap;
  word-break: break-word; margin: 6px 0 0; }
code.cmd { font-size: 12px; background: var(--bg-subtle);
  border: 1px solid var(--border-hairline); border-radius: 6px;
  padding: 1px 6px; }
.notice { font-size: 12px; color: var(--text-muted); margin: 6px 0; }
.sha { font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  font-size: 12px; }
footer { font-size: 12px; color: var(--text-muted); margin-top: 18px; }
@media (max-width: 1100px) { .kpis { grid-template-columns: 1fr 1fr 1fr; } }
@media (max-width: 900px) { .kpis { grid-template-columns: 1fr 1fr; } }
"""


def _pct_text(passed: int, total: int) -> str:
    if not total:
        return "n/a"
    return f"{100.0 * passed / total:.1f}%"


def _tele_text(cell: dict) -> str:
    if cell["wall_seconds"] is None or cell["peak_rss_mb"] is None:
        return "no telemetry"
    return f"wall {cell['wall_seconds']:.1f}s · RSS {cell['peak_rss_mb']:.0f} MiB"


def _ratio_text(value: float | None) -> str:
    if value is None:
        return "n/a"
    return f"{value:.2f}x"


def _layer_md_label(summary: dict, key: str) -> str:
    layers = summary.get("layers", {})
    info = layers.get(key, {})
    label = str(info.get("label", STACKAGE_LAYERS[key].get("label", key)))
    return label.replace("|", "/")


def _cell_anchor(pkg_name: str, variant: str) -> str:
    slug = _SLUG_RE.sub("-", pkg_name).strip("-")
    return f"pkg-{slug}--{variant}"


def render_kpi_strip(summary: dict) -> str:
    s = summary
    cards = (
        (str(s["packages_total"]), "Smoke-set packages (Stackage 9.14)"),
        (f"{s['cells_executed']}/{s['cells_total']}",
         "Variant cells with sampled runs"),
        (str(s["cells_pending"]), "Cells honestly PENDING"),
        (str(s["cells_blocked"]), "Cells BLOCKED (package blocker)"),
        (str(s["cells_missing_sdist"]), "Cells MISSING_SDIST"),
        (f"{s['by_variant'][ORACLE_KEY]['built']}/{s['packages_total']}",
         "Stock oracle packages built (PASS)"),
    )
    return '<div class="kpis">' + "".join(
        f'<div class="kpi"><div class="v">{_esc(v)}</div>'
        f'<div class="l">{_esc(label)}</div></div>'
        for v, label in cards
    ) + "</div>"


def _layer_queue_state(cataloged: int, target: int) -> str:
    if target <= 0:
        return "queued"
    if cataloged >= target:
        return "cataloged"
    if cataloged > 0:
        return "in progress"
    return "queued"


def render_layer_ladder(summary: dict) -> str:
    """Lane-92 Layer Ladder strip (L0 -> L1 -> L2 -> L3).

    Shows per-layer package counts (cataloged vs target), compile
    telemetry coverage (wall/CPU/peak RSS vs stock), and differential
    ``cabal test`` parity (MATCH / DIVERGED / PENDING).
    """
    layers = summary.get("layers", {})
    rows = []
    for key in LAYER_ORDER:
        info = layers.get(key, {})
        label = str(info.get("label", STACKAGE_LAYERS[key].get(
            "label", key)))
        target = int(info.get("target_count",
                              STACKAGE_LAYERS[key].get("target_count", 0)))
        cataloged = int(info.get("cataloged_count", 0))
        tele = int(info.get("telemetry_cells", 0))
        cells_total = int(info.get("cells_total", 0))
        diff = info.get("diff_counts", {})
        match = int(info.get("diff_match_count",
                             diff.get("MATCH", 0) if isinstance(
                                 diff, dict) else 0))
        diverged = int(info.get("diff_diverged_count",
                                diff.get("DIVERGED", 0) if isinstance(
                                    diff, dict) else 0))
        pending = (int(diff.get("PENDING", 0)) + int(diff.get("UNRUN", 0))
                   if isinstance(diff, dict) else cells_total - match)
        state = _layer_queue_state(cataloged, target)
        rows.append(
            "<tr>"
            f"<td><span class=\"pill blue\">{_esc(key)}</span></td>"
            f"<td>{_esc(label)}</td>"
            f"<td>{_fmt_count(cataloged)}/{_fmt_count(target)} "
            f"{_esc(state)}</td>"
            f"<td>{_fmt_count(tele)}/{_fmt_count(cells_total)} cells</td>"
            f"<td>{_fmt_count(match)} MATCH / "
            f"{_fmt_count(diverged)} DIVERGED / "
            f"{_fmt_count(pending)} PENDING</td>"
            "</tr>"
        )
    return (
        '<div class="card matrix-wrap"><table class="grid" id="layerLadder">'
        "<thead><tr><th>Layer</th><th>Scope</th><th>Packages</th>"
        "<th>Compile telemetry (wall/CPU/peak RSS vs stock)</th>"
        "<th>Differential cabal test parity</th></tr></thead>"
        "<tbody>" + "".join(rows) + "</tbody></table></div>"
        "<p class=\"notice\">L0 is the 71-package core backbone "
        "(PR/daily smoke gate); L1-L3 scale transparently to the full "
        "Stackage Nightly 9.14 snapshot. Telemetry and parity count "
        "executed (package, variant) cells only; unrun cells stay honestly "
        "PENDING with empty samples.</p>"
    )


def render_variant_rollup(summary: dict) -> str:
    head = ("<tr><th>Variant (oracle: stock highlighted)</th>"
            "<th>Packages Built</th><th>Test Suites Passed</th>"
            "<th>Parity vs Stock Oracle</th>"
            "<th>Median Build Time (vs Stock)</th>"
            "<th>Median Peak RSS (vs Stock)</th>"
            "<th>Total Artifact Size (vs Stock)</th></tr>")
    rows = []
    for key in VARIANT_ORDER:
        meta = _VARIANT_META[key]
        roll = summary["by_variant"][key]
        parity = roll["parity"]
        parity_txt = (f"{parity.get('SAME_PASS', 0)} same-pass, "
                      f"{parity.get('REGRESSION', 0)} regression, "
                      f"{parity.get('FIXED', 0)} fixed, "
                      f"{parity.get('BOTH_FAIL', 0)} both-fail, "
                      f"{parity.get('ORACLE_PENDING', 0)} oracle-pending")
        label = _esc(meta["short_label"])
        if key == ORACLE_KEY:
            label = f"<strong>{label} (oracle baseline)</strong>"
        rows.append(
            "<tr>"
            f"<td><span title=\"{_esc(meta['description'])}\">{label}</span></td>"
            f"<td>{roll['built']}</td>"
            f"<td>{roll['suites_pass']}/{roll['suites_total']}</td>"
            f"<td>{_esc(parity_txt)}</td>"
            f"<td>{_ratio_text(roll['median_wall_ratio'])}</td>"
            f"<td>{_ratio_text(roll['median_rss_ratio'])}</td>"
            f"<td>{_human_size(roll['total_bytes'])} "
            f"({_ratio_text(roll['bytes_ratio'])})</td>"
            "</tr>"
        )
    return ('<div class="card matrix-wrap"><table class="grid">'
            f"<thead>{head}</thead><tbody>{''.join(rows)}</tbody>"
            "</table></div>")


def _row_flags(rec: dict) -> tuple[bool, bool, bool]:
    """Return (has_diff, has_failure, has_built) for status filtering."""
    has_diff = has_failure = has_built = False
    oracle_status = next(c["status"] for c in rec["cells"]
                         if c["variant"] == ORACLE_KEY)
    for cell in rec["cells"]:
        if cell["status"] == "FAIL":
            has_failure = True
        if cell["status"] == "PASS":
            has_built = True
        comp = rec["oracle"][cell["variant"]]
        if comp["parity"] in ("REGRESSION", "FIXED", "BOTH_FAIL"):
            has_diff = True
        elif (cell["variant"] != ORACLE_KEY and cell["status"] != "PENDING"
              and cell["status"] != oracle_status):
            has_diff = True
    return (has_diff, has_failure, has_built)


def render_matrix(records: list[dict]) -> str:
    waves = sorted({r["wave"] for r in records})
    profiles = sorted({r["profile"] for r in records})
    present_layers = [k for k in LAYER_ORDER
                      if any(r.get("layer", "L0") == k for r in records)]
    wave_opts = ('<option value="">All waves</option>' + "".join(
        f'<option value="{w}">wave {w}</option>' for w in waves))
    prof_opts = ('<option value="">All profiles</option>' + "".join(
        f'<option value="{_esc(p)}">{_esc(p)}</option>' for p in profiles))
    layer_opts = ('<option value="">All layers</option>' + "".join(
        f'<option value="{_esc(k)}">{_esc(k)}</option>'
        for k in present_layers))
    header_cells = "".join(
        f"<th><span title=\"{_esc(_VARIANT_META[key]['description'])}\">"
        f"{_esc(_VARIANT_META[key]['short_label'])}</span></th>"
        for key in VARIANT_ORDER
    )
    rows = []
    for rec in records:
        has_diff, has_failure, has_built = _row_flags(rec)
        cells = []
        dossier_id = _cell_anchor(rec["name"], "dossier")
        for cell in rec["cells"]:
            anchor = _cell_anchor(rec["name"], cell["variant"])
            panel_id = f"{anchor}-panel"
            comp = rec["oracle"][cell["variant"]]
            v_pass, v_total = _suite_pass_total(cell)
            suite_txt = (f"suites {v_pass}/{v_total}" if v_total
                         else ("legacy only" if any(
                             _is_legacy_suite(s)
                             for s in cell["suites"]
                             if isinstance(s, dict)) else "suites —"))
            delta = ("oracle baseline" if cell["variant"] == ORACLE_KEY
                     else (f"{comp['wall_ratio']:.2f}x wall"
                           if comp["wall_ratio"] is not None else "n/a"))
            wall_s = (f"{cell['wall_seconds']:.1f}s compile wall time"
                      if cell["wall_seconds"] is not None else "no wall time")
            rss_s = (f"{cell['peak_rss_mb']:.0f} MiB peak compiler RSS"
                     if cell["peak_rss_mb"] is not None else "no RSS")
            ratio_s = ("oracle baseline" if cell["variant"] == ORACLE_KEY
                       else (f"{comp['wall_ratio']:.2f}x compile wall vs stock"
                             if comp["wall_ratio"] is not None
                             else "ratio vs stock n/a"))
            tip = (f"{rec['name']} {rec['version']} on {cell['label']} · "
                   f"status: {cell['status']} · {suite_txt} · "
                   f"{wall_s} · {rss_s} · {ratio_s} · "
                   "Click to open full dossier & telemetry chart below")
            oracle_cls = " oracle" if cell["variant"] == ORACLE_KEY else ""
            cells.append(
                f"<td class=\"cell\"><a class=\"cell-link{oracle_cls}\" "
                f"href=\"#{anchor}\" data-panel=\"{_esc(panel_id)}\" "
                f"data-dossier=\"{_esc(dossier_id)}\" "
                f"title=\"{_esc(tip)}\">"
                f"<span class=\"pill {cell['status_class']}\">"
                f"{_esc(cell['status'])}</span>"
                f"<span class=\"cell-suite\">{_esc(suite_txt)}</span>"
                f"<span class=\"cell-tele\">{_esc(_tele_text(cell))}</span>"
                f"<span class=\"cell-delta\">{_esc(delta)}</span></a></td>"
            )
        sort_key = f"{rec['wave']:02d}-{rec['name']}"
        layer = rec.get("layer", "L0")
        rows.append(
            f"<tr data-wave=\"{rec['wave']}\" "
            f"data-profile=\"{_esc(rec['profile'])}\" "
            f"data-layer=\"{_esc(layer)}\" "
            f"data-diff=\"{int(has_diff)}\" "
            f"data-failure=\"{int(has_failure)}\" "
            f"data-built=\"{int(has_built)}\" "
            f"data-name=\"{_esc(rec['name'].lower())}\" "
            f"data-sort=\"{_esc(sort_key)}\">"
            f"<td><strong>{_esc(rec['name'])}</strong> "
            f"{_esc(rec['version'])} "
            f"<span class=\"pill blue\">{_esc(layer)}</span><br>"
            f"<span class=\"notice\">wave {rec['wave']} · "
            f"{_esc(rec['profile'])} · legacy: "
            f"{_esc(rec['legacy_build'][:60])}</span></td>"
            + "".join(cells) + "</tr>"
        )
    return (
        '<div class="filters">'
        '<div><label for="fWave">Wave</label>'
        f'<select id="fWave">{wave_opts}</select></div>'
        '<div><label for="fProfile">Profile</label>'
        f'<select id="fProfile">{prof_opts}</select></div>'
        '<div><label for="fLayer">Layer</label>'
        f'<select id="fLayer">{layer_opts}</select></div>'
        '<div><label for="fStatus">Status</label><select id="fStatus">'
        '<option value="">All</option>'
        '<option value="diff">Diff vs Stock</option>'
        '<option value="failures">Failures</option>'
        '<option value="built">Built</option>'
        "</select></div>"
        '<div><label for="fSearch">Search</label>'
        '<input id="fSearch" type="search" placeholder="package name">'
        "</div>"
        '<div><label for="fSort">Sort</label><select id="fSort">'
        '<option value="wave">Wave, then name</option>'
        '<option value="name">Name</option>'
        "</select></div>"
        "</div>"
        '<div class="notice" style="margin:6px 0 8px">'
        '<strong>Cell key:</strong> '
        'Line 1 = build status (<code>PASS</code>/<code>FAIL</code>/<code>PENDING</code>) · '
        'Line 2 = test suites passed/total (<code>suites N/M</code>) · '
        'Line 3 = compile wall time (<code>wall Ns</code>) &amp; peak compiler memory (<code>RSS N MiB</code>) · '
        'Line 4 = compile wall-time ratio vs <code>stock</code> oracle (<code>Nx wall</code>; lower is faster). '
        '<strong>Click any cell</strong> to jump to and expand its full dossier, telemetry chart, and build logs below.'
        '</div>'
        '<div class="card matrix-wrap"><table class="grid matrix" '
        'id="matrixTable">'
        f"<thead><tr><th>Package</th>{header_cells}</tr></thead><tbody>"
        + "".join(rows) + "</tbody></table></div>"
        f"<p class=\"notice\">All {len(VARIANT_ORDER)} columns come from "
        "<code class=\"cmd\">scripts/compiler_variants.py</code> "
        "(canonical <code class=\"cmd\">VARIANT_ORDER</code>; every variant "
        "is in principle a cross-compiler). "
        "<code class=\"cmd\">stock</code> is the ground-truth oracle column "
        "(double border). Clicking a cell jumps to and expands that "
        "(package, variant) dossier panel below.</p>"
    )


# Note [Dual-axis telemetry charts]: each executed matrix cell renders one
# inline SVG: elapsed build time on the X axis, Memory RSS (MiB) as a teal
# filled area + line on the left axis, CPU utilization (%) as an amber
# dashed line on the right axis. Colors come from the shared theme
# variables (See scripts/dashboard_chrome.py) via inline ``style`` so
# light and dark mode both stay legible. Hover tooltips are driven by the
# ``.tchart`` script in ``CHART_JS`` reading the numeric
# ``data-t``/``data-r``/``data-c`` attributes. Points are downsampled to
# at most 240 for SVG size; the JSON snapshot keeps every sample.
_CHART_W = 640
_CHART_H = 230
_CHART_PAD_L = 46
_CHART_PAD_R = 46
_CHART_PAD_T = 12
_CHART_PAD_B = 24
_CHART_MAX_POINTS = 240


def _fmt_num(value: float) -> str:
    return f"{value:.3f}"


def render_telemetry_chart(cell: dict) -> str:
    """Inline SVG memory/CPU-over-time chart, or an honest empty-state box."""
    samples = cell["samples"]
    if not samples:
        return (
            '<div class="empty">No build telemetry recorded yet for this '
            "cell: no sampled build has been executed, so there is no "
            "memory/CPU-over-time series to chart.</div>"
        )
    stride = max(1, -(-len(samples) // _CHART_MAX_POINTS))
    pts = samples[::stride]
    if len(pts) == 1:
        pts = [pts[0], dict(pts[0], t=pts[0]["t"] + 0.001)]
    wall = cell["wall_seconds"] or 0.0
    x_max = max(wall, pts[-1]["t"], 0.001)
    y_max_l = max(cell["peak_rss_mb"] or 0.0,
                  max(p["rss_mb"] for p in pts), 0.001)
    y_max_r = max(cell["peak_cpu_pct"] or 0.0,
                  max(p["cpu_pct"] for p in pts), 1.0)
    plot_w = _CHART_W - _CHART_PAD_L - _CHART_PAD_R
    plot_h = _CHART_H - _CHART_PAD_T - _CHART_PAD_B

    def x_of(t: float) -> float:
        return _CHART_PAD_L + (t / x_max) * plot_w

    def yl_of(v: float) -> float:
        return _CHART_PAD_T + plot_h - (v / y_max_l) * plot_h

    def yr_of(v: float) -> float:
        return _CHART_PAD_T + plot_h - (v / y_max_r) * plot_h

    coords = [(x_of(p["t"]), yl_of(p["rss_mb"]), yr_of(p["cpu_pct"]))
              for p in pts]
    line = "M" + " L".join(f"{x:.1f},{y:.1f}" for x, y, _ in coords)
    base = _CHART_PAD_T + plot_h
    area = (f"M{coords[0][0]:.1f},{base:.1f} L"
            + " L".join(f"{x:.1f},{y:.1f}" for x, y, _ in coords)
            + f" L{coords[-1][0]:.1f},{base:.1f} Z")
    cpu_line = "M" + " L".join(f"{x:.1f},{yc:.1f}" for x, _, yc in coords)
    grid = []
    for frac, lab_l, lab_r in ((0.0, "0", "0"),
                               (0.5, f"{y_max_l / 2:.0f}",
                                f"{y_max_r / 2:.0f}"),
                               (1.0, f"{y_max_l:.0f}", f"{y_max_r:.0f}")):
        gy = _CHART_PAD_T + plot_h - frac * plot_h
        grid.append(
            f"<line x1=\"{_CHART_PAD_L}\" y1=\"{gy:.1f}\" "
            f"x2=\"{_CHART_W - _CHART_PAD_R}\" y2=\"{gy:.1f}\" "
            "style=\"stroke:var(--border-hairline);stroke-width:1\"/>"
            f"<text x=\"{_CHART_PAD_L - 5}\" y=\"{gy + 4:.1f}\" "
            "text-anchor=\"end\" font-size=\"10\" "
            f"style=\"fill:var(--text-muted)\">{_esc(lab_l)}</text>"
            f"<text x=\"{_CHART_W - _CHART_PAD_R + 5}\" y=\"{gy + 4:.1f}\" "
            "text-anchor=\"start\" font-size=\"10\" "
            f"style=\"fill:var(--text-muted)\">{_esc(lab_r)}</text>"
        )
    xticks = []
    for frac in (0.0, 0.5, 1.0):
        gx = _CHART_PAD_L + frac * plot_w
        xticks.append(
            f"<text x=\"{gx:.1f}\" y=\"{_CHART_H - 6}\" "
            "text-anchor=\"middle\" font-size=\"10\" "
            f"style=\"fill:var(--text-muted)\">{x_max * frac:.1f}s</text>")
    cpu_dots = "".join(
        f"<circle cx=\"{x:.1f}\" cy=\"{yc:.1f}\" r=\"1.6\" "
        "style=\"fill:var(--accent-active)\"/>"
        for x, _, yc in coords[:: max(1, len(coords) // 60)])
    data_t = ",".join(_fmt_num(p["t"]) for p in pts)
    data_r = ",".join(_fmt_num(p["rss_mb"]) for p in pts)
    data_c = ",".join(_fmt_num(p["cpu_pct"]) for p in pts)
    return (
        f"<div class=\"tchart\" data-t=\"{data_t}\" data-r=\"{data_r}\" "
        f"data-c=\"{data_c}\" data-w=\"{_CHART_W}\" "
        f"data-pad=\"{_CHART_PAD_L}\" data-plot=\"{plot_w}\">"
        f"<svg viewBox=\"0 0 {_CHART_W} {_CHART_H}\" role=\"img\" "
        f"aria-label=\"Memory RSS and CPU utilization over "
        f"{x_max:.1f} seconds\">"
        + "".join(grid) + "".join(xticks) +
        f"<text x=\"{_CHART_PAD_L - 5}\" y=\"{_CHART_PAD_T - 2}\" "
        "text-anchor=\"end\" font-size=\"10\" "
        "style=\"fill:var(--accent-engine)\">MiB</text>"
        f"<text x=\"{_CHART_W - _CHART_PAD_R + 5}\" "
        f"y=\"{_CHART_PAD_T - 2}\" text-anchor=\"start\" font-size=\"10\" "
        "style=\"fill:var(--accent-active)\">%</text>"
        f"<path d=\"{area}\" style=\"fill:var(--accent-engine)\" "
        "fill-opacity=\"0.18\" stroke=\"none\"/>"
        f"<path d=\"{line}\" fill=\"none\" "
        "style=\"stroke:var(--accent-engine)\" stroke-width=\"2\"/>"
        f"<path d=\"{cpu_line}\" fill=\"none\" "
        "style=\"stroke:var(--accent-active)\" stroke-width=\"1.5\" "
        "stroke-dasharray=\"5,3\"/>"
        + cpu_dots +
        f"<rect x=\"{_CHART_PAD_L}\" y=\"{_CHART_PAD_T}\" width=\"{plot_w}\" "
        f"height=\"{plot_h}\" fill=\"transparent\" class=\"hover-zone\"/>"
        "</svg><div class=\"tip\"></div></div>"
    )


FILTER_TABS_CHART_JS = """
(function(){
function openCellAnchor(rawId){
  if(!rawId){return false;}
  var id=rawId.charAt(0)==="#"?rawId.slice(1):rawId;
  if(!id){return false;}
  var panel=document.getElementById(id+"-panel")||document.getElementById(id);
  if(!panel){return false;}
  var det=panel.tagName==="DETAILS"?panel:(panel.closest?panel.closest("details.dossier"):null);
  if(det){det.open=true;}
  if(det&&panel.classList&&panel.classList.contains("vpanel")){
    var pid=panel.id;
    det.querySelectorAll(".vtab").forEach(function(b){
      b.classList.toggle("active",b.getAttribute("data-panel")===pid);
    });
    det.querySelectorAll(".vpanel").forEach(function(p){
      p.classList.toggle("active",p.id===pid);
    });
  }
  var target=det||panel;
  if(target&&target.scrollIntoView){
    target.scrollIntoView({behavior:"smooth",block:"start"});
  }
  if(det){
    det.style.outline="2px solid var(--accent-active, #f59e0b)";
    setTimeout(function(){det.style.outline="";},1800);
  }
  return true;
}
function openHash(){
  var h=location.hash;
  if(!h||h.length<2){return;}
  openCellAnchor(h.slice(1));
}
window.addEventListener("hashchange",openHash);
openHash();
document.querySelectorAll("a.cell-link").forEach(function(a){
  a.addEventListener("click",function(ev){
    var pid=a.getAttribute("data-panel")||a.getAttribute("href");
    if(openCellAnchor(pid)){
      ev.preventDefault();
      var href=a.getAttribute("href");
      if(href&&href.charAt(0)==="#"&&history&&history.replaceState){
        history.replaceState(null,"",href);
      }
    }
  });
});
function applyFilters(){
  var w=document.getElementById("fWave");
  var p=document.getElementById("fProfile");
  var ly=document.getElementById("fLayer");
  var s=document.getElementById("fStatus");
  var q=document.getElementById("fSearch");
  var sort=document.getElementById("fSort");
  var wv=w?w.value:"", pf=p?p.value:"", lv=ly?ly.value:"",
      st=s?s.value:"",
      qv=(q?q.value:"").toLowerCase(), mode=sort?sort.value:"wave";
  var tb=document.querySelector("#matrixTable tbody");
  if(!tb){return;}
  var rows=Array.prototype.slice.call(tb.querySelectorAll("tr"));
  rows.forEach(function(r){
    var ok=true;
    if(wv&&r.getAttribute("data-wave")!==wv){ok=false;}
    if(pf&&r.getAttribute("data-profile")!==pf){ok=false;}
    if(lv&&r.getAttribute("data-layer")!==lv){ok=false;}
    if(st==="diff"&&r.getAttribute("data-diff")!=="1"){ok=false;}
    if(st==="failures"&&r.getAttribute("data-failure")!=="1"){ok=false;}
    if(st==="built"&&r.getAttribute("data-built")!=="1"){ok=false;}
    if(qv&&r.getAttribute("data-name").indexOf(qv)<0){ok=false;}
    r.style.display=ok?"":"none";
  });
  rows.sort(function(a,b){
    var ka=a.getAttribute("data-sort"), kb=b.getAttribute("data-sort");
    if(mode==="name"){
      ka=a.getAttribute("data-name"); kb=b.getAttribute("data-name");
    }
    return ka<kb?-1:(ka>kb?1:0);
  });
  rows.forEach(function(r){tb.appendChild(r);});
}
["fWave","fProfile","fLayer","fStatus","fSort"].forEach(function(id){
  var el=document.getElementById(id);
  if(el){el.addEventListener("change",applyFilters);}
});
var sq=document.getElementById("fSearch");
if(sq){sq.addEventListener("input",applyFilters);}
document.querySelectorAll(".vtabs").forEach(function(bar){
  var btns=bar.querySelectorAll(".vtab");
  btns.forEach(function(btn){
    btn.addEventListener("click",function(){
      var target=btn.getAttribute("data-panel");
      btns.forEach(function(b){
        b.classList.toggle("active",b===btn);
      });
      var scope=bar.parentElement;
      scope.querySelectorAll(".vpanel").forEach(function(p){
        p.classList.toggle("active",p.getAttribute("id")===target);
      });
    });
  });
});
document.querySelectorAll(".tchart").forEach(function(box){
  var svg=box.querySelector("svg");
  var tip=box.querySelector(".tip");
  if(!svg||!tip){return;}
  var ts=box.getAttribute("data-t").split(",").map(Number);
  var rs=box.getAttribute("data-r").split(",").map(Number);
  var cs=box.getAttribute("data-c").split(",").map(Number);
  var w=parseFloat(box.getAttribute("data-w"));
  var pad=parseFloat(box.getAttribute("data-pad"));
  var plot=parseFloat(box.getAttribute("data-plot"));
  if(!ts.length||!w||!plot){return;}
  svg.addEventListener("mousemove",function(ev){
    var rect=svg.getBoundingClientRect();
    var sx=(ev.clientX-rect.left)/rect.width*w;
    var idx=Math.round((sx-pad)/plot*(ts.length-1));
    if(idx<0){idx=0;}
    if(idx>=ts.length){idx=ts.length-1;}
    tip.style.display="block";
    tip.textContent="t="+ts[idx].toFixed(2)+"s RSS="+rs[idx].toFixed(1)+
      " MiB CPU="+cs[idx].toFixed(1)+"%";
    var px=(pad+plot*(ts[idx]/ts[ts.length-1]||0))/w*100;
    if(!isFinite(px)){px=(sx-pad)/plot*100;}
    if(px<0){px=0;}
    if(px>100){px=100;}
    tip.style.left=px+"%";
    tip.style.top="4px";
  });
  svg.addEventListener("mouseleave",function(){tip.style.display="none";});
});
})();
"""


def _metric_chips(cell: dict) -> str:
    wall = ("—" if cell["wall_seconds"] is None
            else f"{cell['wall_seconds']:.2f} s")
    rss = ("—" if cell["peak_rss_mb"] is None
           else f"{cell['peak_rss_mb']:.1f} MiB")
    avg = ("—" if cell["avg_cpu_pct"] is None
           else f"{cell['avg_cpu_pct']:.1f}%")
    peak = ("—" if cell["peak_cpu_pct"] is None
            else f"{cell['peak_cpu_pct']:.1f}%")
    size = (_human_size(cell["artifact_bytes"])
            if cell["artifact_bytes"] else "—")
    passed, total = _suite_pass_total(cell)
    suite = f"{passed}/{total}" if total else "—"
    chips = (
        (wall, "Build Time"),
        (rss, "Peak RSS"),
        (avg, "Avg CPU"),
        (peak, "Peak CPU"),
        (size, "Product Size"),
        (suite, "Fresh Suite"),
    )
    return '<div class="chips">' + "".join(
        f'<div class="chip"><b>{_esc(v)}</b><span>{_esc(label)}</span></div>'
        for v, label in chips
    ) + "</div>"


def _compare_bar(label: str, value: float | None, unit: str,
                 ratio: float | None) -> str:
    if value is None or ratio is None:
        return (f"<tr><td>{_esc(label)}</td><td>n/a (oracle pending)</td>"
                "<td></td></tr>")
    width = max(2.0, min(100.0, 100.0 * ratio / max(ratio, 2.0)))
    return (
        f"<tr><td>{_esc(label)}</td>"
        f"<td>{_esc(f'{value:.2f} {unit} ({ratio:.2f}x stock)')}</td>"
        f"<td><div class=\"bar\"><i style=\"width:{width:.0f}%\"></i></div>"
        "</td></tr>"
    )


def _cell_products_table(cell: dict) -> str:
    rows = []
    for prod in cell["products"]:
        size = prod.get("size_bytes")
        size_cell = (_human_size(size) if isinstance(size, int)
                     else "<span class=\"notice\">missing</span>")
        sha = str(prod.get("sha256", ""))
        sha_cell = (f"<span class=\"sha\">{_esc(sha[:12])}</span>"
                    if sha else "<span class=\"notice\">missing</span>")
        rows.append(
            "<tr>"
            f"<td><span class=\"sha\">{_esc(prod.get('path', ''))}</span></td>"
            f"<td>{_esc(prod.get('kind', ''))}</td>"
            f"<td>{size_cell}</td>"
            f"<td>{sha_cell}</td>"
            "</tr>"
        )
    if not rows:
        return ("<p class=\"notice\">No build products recorded for this "
                "cell yet.</p>")
    return ('<table class="grid">'
            "<thead><tr><th>Artifact</th><th>Kind</th><th>Size</th>"
            "<th>SHA-256</th></tr></thead><tbody>"
            + "".join(rows) + "</tbody></table>")


def _log_block(title: str, cmd: list, exit_code: object,
               timed_out: bool, stdout: str, stderr: str,
               empty_note: str) -> str:
    if not cmd and not stdout and not stderr:
        return f"<p class=\"notice\">{_esc(empty_note)}</p>"
    cmd_txt = " ".join(str(c) for c in cmd) if cmd else "(no command recorded)"
    header = (f"$ {cmd_txt}\nexit_code={exit_code} "
              f"timed_out={timed_out}")
    body = header + "\n" + stdout
    if stderr:
        body += "\n--- stderr ---\n" + stderr
    return (
        f"<details><summary>{_esc(title)}</summary>"
        f"<pre class=\"log\">{_esc(body.rstrip(chr(10)))}\n</pre></details>"
    )


def _suite_rows(cell: dict) -> str:
    rows = []
    for suite in cell["suites"]:
        if not isinstance(suite, dict):
            continue
        origin = str(suite.get("origin", "upstream"))
        if _is_legacy_suite(suite):
            rows.append(
                "<tr>"
                f"<td>{_esc(suite.get('name', ''))}</td>"
                "<td><span class=\"pill slate\">LEGACY</span></td>"
                "<td>—</td><td>—</td>"
                f"<td>{_esc(suite.get('detail', ''))}</td>"
                "</tr>"
            )
            continue
        status = str(suite.get("status", "")).upper()
        cls = {"PASS": "green", "FAIL": "red"}.get(status, "slate")
        wall = suite.get("wall_seconds")
        wall_txt = f"{wall:.2f}s" if isinstance(wall, (int, float)) else "—"
        rows.append(
            "<tr>"
            f"<td>{_esc(suite.get('name', ''))}</td>"
            f"<td><span class=\"pill {cls}\">{_esc(status)}</span></td>"
            f"<td>{_esc(str(suite.get('exit_code')))}</td>"
            f"<td>{_esc(wall_txt)}</td>"
            f"<td>{_esc(suite.get('verdict_vs_stock', ''))}</td>"
            "</tr>"
        )
    if not rows:
        return "<p class=\"notice\">No suites recorded for this cell.</p>"
    return ('<table class="grid">'
            "<thead><tr><th>Suite</th><th>Status</th><th>Exit</th>"
            "<th>Wall</th><th>Verdict vs Stock</th></tr></thead><tbody>"
            + "".join(rows) + "</tbody></table>")


def _legacy_block(rec: dict) -> str:
    suites = "".join(
        f"<tr><td>{_esc(s.get('name', ''))}</td>"
        f"<td>{_esc(s.get('origin', ''))}</td>"
        f"<td>{_esc(s.get('detail', ''))}</td></tr>"
        for s in rec["legacy_suites"]
    )
    body = (suites if suites else
            "<tr><td colspan=\"3\">no legacy suites recorded</td></tr>")
    return (
        "<h3>Legacy campaign record "
        "(stackage-914-conformance.json)</h3>"
        f"<p class=\"notice\">Legacy build: "
        f"{_esc(rec['legacy_build'][:200])}</p>"
        '<table class="grid"><thead><tr><th>Suite</th><th>Origin</th>'
        "<th>Legacy verdict</th></tr></thead><tbody>"
        + body + "</tbody></table>"
    )


def _compiler_provenance_bar(cell: dict) -> str:
    """Render compiler binary/version/commit provenance inside a variant dossier."""
    build = cell.get("build") if isinstance(cell.get("build"), dict) else {}
    cmd = build.get("command") if isinstance(build.get("command"), list) else []
    comp_bin = str(cell.get("compiler_bin") or (cmd[0] if cmd else "")).strip()
    comp_ver = str(cell.get("compiler_version") or "").strip()
    commit = str(cell.get("commit") or "").strip()
    host = str(cell.get("host") or "").strip()
    if not comp_bin and not comp_ver and not commit and not host:
        return (
            '<p class="notice compiler-prov">'
            '<strong>Compiler provenance:</strong> not yet executed'
            '</p>'
        )
    bits = []
    if comp_bin:
        bits.append(f'binary <code class="cmd">{_esc(comp_bin)}</code>')
    if comp_ver:
        bits.append(f'version <code class="cmd">{_esc(comp_ver)}</code>')
    bits.append(f'commit <code class="cmd">{_esc(commit or "unrecorded")}</code>')
    if host:
        bits.append(f'host <code class="cmd">{_esc(host)}</code>')
    warn = ""
    if "multi-9.14.0.stable.1" in comp_bin:
        warn = (
            ' <span class="pill amber" title="Pre-fix ghcup stable-ghc build '
            'lacking optimization flags (~2.47x slower than stock); rebuild '
            'with optimized stable-ghc queued">PRE-FIX BUILD (rebuild queued)</span>'
        )
    return (
        '<p class="notice compiler-prov">'
        '<strong>Compiler provenance:</strong> '
        + " · ".join(bits) + warn + "</p>"
    )


def render_dossiers(records: list[dict]) -> str:
    out = []
    for rec in records:
        oracle = next(c for c in rec["cells"]
                      if c["variant"] == ORACLE_KEY)
        head = (
            f"<h3>{_esc(rec['name'])} {_esc(rec['version'])} "
            f"<span class=\"pill blue\">{_esc(rec.get('layer', 'L0'))}</span> "
            f"<span class=\"meta\">wave {rec['wave']} · "
            f"{_esc(rec['profile'])}</span></h3>"
            f"{_legacy_block(rec)}"
        )
        tabs = []
        panels = []
        for idx, cell in enumerate(rec["cells"]):
            comp = rec["oracle"][cell["variant"]]
            panel_id = f"{_cell_anchor(rec['name'], cell['variant'])}-panel"
            active = " active" if idx == 0 else ""
            tabs.append(
                f"<button type=\"button\" class=\"vtab{active}\" "
                f"data-panel=\"{_esc(panel_id)}\">"
                f"{_esc(cell['short_label'])}</button>"
            )
            passed, total = _suite_pass_total(cell)
            build = cell["build"]
            fresh_logs = "".join(
                _log_block(
                    f"Suite log: {s.get('name', '')}",
                    [], s.get("exit_code"), False,
                    str(s.get("stdout", "")), str(s.get("stderr", "")),
                    "No log recorded for this suite.")
                for s in cell["suites"]
                if isinstance(s, dict) and s.get("origin") != "LEGACY"
            )
            panels.append(
                f"<div class=\"vpanel{active}\" id=\"{_esc(panel_id)}\">"
                f"<h3>{_esc(cell['label'])} "
                f"<span class=\"pill {cell['status_class']}\">"
                f"{_esc(cell['status'])}</span> "
                f"<span class=\"pill {comp['parity_class']}\">"
                f"{_esc(comp['parity'])}</span>"
                + (f" <span class=\"pill {cell.get('live_badge_class', 'slate')}\">"
                   f"{_esc(cell.get('live_badge', ''))}</span>"
                   if cell.get("live_badge") else "")
                + "</h3>"
                f"{_compiler_provenance_bar(cell)}"
                f"{_metric_chips(cell)}"
                "<h3>Side-by-side vs stock oracle</h3>"
                '<table class="grid"><thead><tr><th>Metric</th><th>Value '
                "(ratio vs stock)</th><th></th></tr></thead><tbody>"
                + _compare_bar("Build time", cell["wall_seconds"], "s",
                               comp["wall_ratio"])
                + _compare_bar("Peak RSS", cell["peak_rss_mb"], "MiB",
                               comp["rss_ratio"])
                + _compare_bar(
                    "Artifact size",
                    (float(cell["artifact_bytes"])
                     if cell["artifact_bytes"] is not None else None),
                    "B", comp["bytes_ratio"])
                + "</tbody></table>"
                f"<p class=\"notice\">Fresh suites {passed}/{total}; "
                f"oracle suites {comp['oracle_suites']}; "
                f"suite parity: {_esc(comp['suite_parity'])}.</p>"
                "<h3>Memory &amp; CPU over time</h3>"
                f"{render_telemetry_chart(cell)}"
                "<h3>Build products</h3>"
                f"{_cell_products_table(cell)}"
                "<h3>Test suites</h3>"
                f"{_suite_rows(cell)}"
                "<h3>Build log</h3>"
                + _log_block(
                    "Build log", build.get("command", []),
                    build.get("exit_code"), bool(build.get("timed_out")),
                    str(build.get("stdout", "")),
                    str(build.get("stderr", "")),
                    "No captured build stdout/stderr log exists for this "
                    "cell yet (no sampled build has been executed).")
                + ("<h3>Fresh suite run logs</h3>" + fresh_logs
                   if fresh_logs else "")
                + ("<h3>Cell note</h3>"
                   f"<p class=\"notice\">{_esc(cell['note'])}</p>"
                   if cell["note"] else "")
                + "</div>"
            )
        dossier_id = _cell_anchor(rec["name"], "dossier")
        summary_line = (
            f"{_esc(rec['name'])} {_esc(rec['version'])} "
            f"<span class=\"meta\">wave {rec['wave']} · "
            f"{_esc(rec['profile'])} · stock: {_esc(oracle['status'])}"
            f"</span>"
        )
        out.append(
            f"<details class=\"dossier\" id=\"{_esc(dossier_id)}\">"
            f"<summary>{summary_line}</summary>"
            "<div class=\"body\">"
            + head
            + "<h3>Variant tabs (stock is the oracle baseline)</h3>"
            "<div class=\"vtabs\">" + "".join(tabs) + "</div>"
            + "".join(panels) + "</div></details>"
        )
    return "".join(out)


def render_html(generated: str, records: list[dict], summary: dict,
                live: dict | None = None) -> str:
    topbar = (
        '<header class="topbar cockpit-header"><div>'
        "<h1>Stackage 9.14 Matrix</h1>"
        '<p class="sub">Package x variant build matrix, oracle comparison '
        "ratios, and per-cell telemetry dossiers for the L0 71-package "
        f"Stackage 9.14 core backbone across all {len(VARIANT_ORDER)} canonical compiler/runtime "
        "variants (stock is the ground-truth oracle; ladder: "
        "L1: 300, L2: 1k, L3: 3.5k+ full)</p>"
        f"<p class=\"meta\">Generated {_esc(generated)} &middot; "
        f"source: {_esc(str(MATRIX_REL))} + {_esc(str(CONFORMANCE_REL))}"
        f"</p>{_live_banner(live)}</div></header>")
    return (
        "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
        "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
        "<title>Stackage 9.14 Matrix Dashboard</title>\n<style>\n" + CSS
        + "\n" + _chrome_css()
        + "\n</style>\n</head>\n<body>\n<script>try{var s=null;try{s=localStorage.getItem("
        "'ghc_jvm_theme')}catch(e){}if(s){document.documentElement.setAttribute("
        "'data-theme',s)}}catch(e){}try{if(location.protocol!=='file:')document.documentElement.setAttribute('data-live','1')}catch(e){}</script>\n"
        + _render_nav() + "\n"
        f'<div class="shell cockpit-page">{topbar}'
        '<section><h2>Executive KPIs <span class="side">recomputed from '
        "recorded matrix runs; unmeasured cells stay PENDING</span></h2>"
        f"{render_kpi_strip(summary)}</section>"
        '<section><h2>Layer Ladder <span class="side">L0 core backbone '
        "scales to the full Stackage snapshot at L3</span></h2>"
        f"{render_layer_ladder(summary)}</section>"
        f'<section><h2>Variant Rollup <span class="side">rows: {len(VARIANT_ORDER)} canonical '
        "variants (stock highlighted as oracle baseline)</span></h2>"
        f"{render_variant_rollup(summary)}</section>"
        '<section><h2>Package x Variant Matrix <span class="side">'
        "filter by wave, profile, layer, status; sort by wave or name; "
        "click a cell for its dossier</span></h2>"
        f"{render_matrix(records)}</section>"
        '<section><h2>Per-Package Dossiers <span class="side">'
        "expandable panels: variant tabs, side-by-side vs stock, "
        "memory/CPU-over-time charts, build products, and logs</span></h2>"
        f"{render_dossiers(records)}</section>"
        "<footer>Deterministic zero-LLM render of stackage-matrix-runs.json "
        "seeded with legacy stackage-914-conformance.json rows (marked "
        "LEGACY). Every variant column comes from "
        "scripts/compiler_variants.py; every telemetry number comes from "
        "a real sampled build, and unrun cells stay honestly PENDING with "
        "empty samples. Sibling view: <a href=\"project-dashboard.html\">"
        "project-dashboard.html</a>.</footer></div>\n"
        "<script>\n" + _theme_toggle_js() + "\n</script>\n"
        "<script>\n" + _redact_toggle_js() + "\n</script>\n"
        "<script>\n" + _live_client_js() + "\n</script>\n"
        "<script>\n" + _annotate_client_js() + "\n</script>\n"
        "<script>\n" + FILTER_TABS_CHART_JS + "\n</script>\n"
        "</body>\n</html>\n")


def render_snapshot(generated: str, records: list[dict],
                    summary: dict, live: dict | None = None) -> dict:
    snapshot = {
        "schema_version": SCHEMA_VERSION,
        "generated_utc": generated,
        "source": {"matrix_runs": str(MATRIX_REL),
                   "conformance": str(CONFORMANCE_REL)},
        "summary": summary,
        "layers": {key: {
            "label": str(STACKAGE_LAYERS[key].get("label", key)),
            "description": str(STACKAGE_LAYERS[key].get("description", "")),
            "target_count": int(
                STACKAGE_LAYERS[key].get("target_count", 0)),
            **summary.get("layers", {}).get(key, {}),
        } for key in LAYER_ORDER},
        "variants": _variant_dicts(),
        "packages": [
            {
                "name": r["name"], "version": r["version"],
                "wave": r["wave"], "profile": r["profile"],
                "layer": r.get("layer", "L0"),
                "legacy_build": r["legacy_build"],
                "legacy_suites": r["legacy_suites"],
                "cells": [
                    {
                        "variant": c["variant"],
                        "status": c["status"],
                        "layer": c.get("layer", r.get("layer", "L0")),
                        "exit_code": c["exit_code"],
                        "timed_out": c["timed_out"],
                        "wall_seconds": c["wall_seconds"],
                        "peak_rss_mb": c["peak_rss_mb"],
                        "avg_cpu_pct": c["avg_cpu_pct"],
                        "peak_cpu_pct": c["peak_cpu_pct"],
                        "test_wall_seconds": c["test_wall_seconds"],
                        "samples": c["samples"],
                        "truncated": c["truncated"],
                        "artifact_bytes": c["artifact_bytes"],
                        "products": c["products"],
                        "build": c["build"],
                        "suites": c["suites"],
                        "note": c["note"],
                        "compile_wall_s": c.get("compile_wall_s"),
                        "compile_cpu_s": c.get("compile_cpu_s"),
                        "compile_peak_rss_mb": c.get(
                            "compile_peak_rss_mb"),
                        "test_suite_rc": c.get("test_suite_rc"),
                        "test_suite_passed": c.get(
                            "test_suite_passed", 0),
                        "test_suite_failed": c.get(
                            "test_suite_failed", 0),
                        "test_suite_stdout_sha256": c.get(
                            "test_suite_stdout_sha256"),
                        "diff_vs_stock": c.get("diff_vs_stock", "UNRUN"),
                        "live_badge": c.get("live_badge", ""),
                        "live_badge_class": c.get("live_badge_class",
                                                   "slate"),
                        "live_refused": bool(c.get("live_refused", False)),
                        "oracle": r["oracle"][c["variant"]],
                    }
                    for c in r["cells"]
                ],
            }
            for r in records
        ],
    }
    if live is not None:
        snapshot["live_l0"] = live
    return snapshot


def render_markdown(generated: str, records: list[dict],
                    summary: dict) -> str:
    short = {key: _VARIANT_META[key]["short_label"] for key in VARIANT_ORDER}
    _live_acc = sum(1 for r in records for c in r["cells"]
                    if c.get("live_badge") == "LIVE Linux-9")
    _live_ref = sum(1 for r in records for c in r["cells"]
                    if c.get("live_refused"))
    _live_warn = next((c.get("live_warning") for r in records
                       for c in r["cells"] if c.get("live_warning")), None)
    _live_lines = ([f"Live Linux-9 L0 (`{L0_REL}`): {_live_acc} accepted "
                    f"/ {_live_ref} refused"
                    + (f"; {_live_warn}" if _live_warn else "") + ".", ""]
                   if _live_acc or _live_ref else [])
    lines = [
        f"# STACKAGE-DASHBOARD — L0 71-package, {len(VARIANT_ORDER)}-variant "
        "build & telemetry status (L1: 300 · L2: 1k · L3: 3.5k+ full)",
        "",
        f"Generated {generated}; sources `{MATRIX_REL}` + `{CONFORMANCE_REL}`.",
        "",
        "Canonical variants (from `scripts/compiler_variants.py`, "
        "`VARIANT_ORDER`; all in principle cross-compilers): "
        + "; ".join(f"{key} ({short[key]})" for key in VARIANT_ORDER)
        + " (`stock` is the ground-truth oracle column).",
        "",
        *_live_lines,
        "",
        f"Packages: {summary['packages_total']}; cells executed: "
        f"{summary['cells_executed']}/{summary['cells_total']} "
        f"({summary['cells_pending']} pending, {summary['cells_blocked']} "
        f"blocked, {summary['cells_missing_sdist']} missing-sdist).",
        "",
        "## Layer Ladder (L0 -> L1 -> L2 -> L3)",
        "",
        "| layer | scope | packages | compile telemetry | "
        "differential cabal test parity |",
        "| --- | --- | --- | --- | --- |",
    ] + [
        f"| {key} | {_layer_md_label(summary, key)} | "
        f"{summary['layers'][key]['cataloged_count']}/"
        f"{summary['layers'][key]['target_count']} | "
        f"{summary['layers'][key]['telemetry_cells']}/"
        f"{summary['layers'][key]['cells_total']} cells | "
        f"{summary['layers'][key]['diff_match_count']} MATCH / "
        f"{summary['layers'][key]['diff_diverged_count']} DIVERGED |"
        for key in LAYER_ORDER
    ] + [
        "",
        "## Variant rollup",
        "",
        "| variant | built | suites | parity vs stock | median wall | "
        "median rss | artifact size |",
        "| --- | --- | --- | --- | --- | --- | --- |",
    ]
    for key in VARIANT_ORDER:
        roll = summary["by_variant"][key]
        parity = roll["parity"]
        lines.append(
            f"| {key} | {roll['built']} | "
            f"{roll['suites_pass']}/{roll['suites_total']} | "
            f"{parity.get('SAME_PASS', 0)} same / "
            f"{parity.get('REGRESSION', 0)} reg / "
            f"{parity.get('FIXED', 0)} fix / "
            f"{parity.get('BOTH_FAIL', 0)} both-fail / "
            f"{parity.get('ORACLE_PENDING', 0)} pending | "
            f"{_ratio_text(roll['median_wall_ratio'])} | "
            f"{_ratio_text(roll['median_rss_ratio'])} | "
            f"{_human_size(roll['total_bytes'])} "
            f"({_ratio_text(roll['bytes_ratio'])}) |"
        )
    lines += [
        "",
        "## Per-package oracle verdicts (stock vs rest)",
        "",
        "| package | version | wave | profile | layer | " +
        " | ".join(short[k] for k in VARIANT_ORDER) + " |",
        "| --- | --- | --- | --- | --- | " +
        " | ".join("---" for _ in VARIANT_ORDER) + " |",
    ]
    for rec in records:
        cells = []
        for cell in rec["cells"]:
            comp = rec["oracle"][cell["variant"]]
            if cell["status"] == "PENDING":
                cells.append("PENDING")
            elif cell["wall_seconds"] is None:
                cells.append(f"{cell['status']} {comp['parity']}")
            else:
                cells.append(
                    f"{cell['status']} {cell['wall_seconds']:.1f}s/"
                    f"{cell['peak_rss_mb']:.0f}MB {comp['parity']}")
        lines.append(
            f"| {rec['name']} | {rec['version']} | {rec['wave']} | "
            f"{rec['profile']} | {rec.get('layer', 'L0')} | " +
            " | ".join(cells) + " |"
        )
    lines += [
        "",
        "PENDING = no sampled run recorded yet for that cell (never "
        "fabricated). Legacy campaign suites are marked LEGACY in the HTML "
        "dossiers and JSON snapshot, distinct from fresh matrix-probe runs.",
        "",
    ]
    return "\n".join(lines)


def check_outputs(html_text: str, snapshot: dict,
                   records: list[dict]) -> list[str]:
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
    if len(records) != 71:
        problems.append(f"packages: got {len(records)}, want 71")
    names = sorted(r["name"] for r in records)
    if len(set(names)) != 71:
        problems.append("packages: names are not 71 distinct values")
    for rec in records:
        got = [c["variant"] for c in rec["cells"]]
        if got != list(VARIANT_ORDER):
            problems.append(
                f"{rec['name']}: cell columns {got} != "
                f"{list(VARIANT_ORDER)}")
    for token in ("Executive KPIs", "Variant Rollup", "Layer Ladder",
                  "layerLadder", "Layer",
                  "Compile telemetry (wall/CPU/peak RSS vs stock)",
                  "Differential cabal test parity",
                  "Package x Variant Matrix",
                  "Per-Package Dossiers",
                  "Memory &amp; CPU over time",
                  "Build products", "Build log", "Test suites",
                  "Side-by-side vs stock oracle",
                  "Legacy campaign record",
                  "cockpit-nav-wrap", "ghc_jvm_theme",
                  "scrollbar-gutter: stable",
                  "max-width: 1440px", "scripts/compiler_variants.py",
                  "VARIANT_ORDER", "fWave", "fProfile", "fLayer", "fStatus",
                  "fSearch", "fSort", "matrixTable", "vtab", "vpanel",
                  "data-layer", "layerLadder",
                  "No build telemetry recorded yet for this cell"):
        if token not in html_text:
            problems.append(f"HTML: missing required section/token {token!r}")
    for layer_key in LAYER_ORDER:
        if layer_key not in html_text:
            problems.append(f"HTML: missing layer marker {layer_key!r}")
    summary = snapshot.get("summary", {}) if isinstance(
        snapshot.get("summary"), dict) else {}
    layers = summary.get("layers")
    if not isinstance(layers, dict) or set(layers) != set(LAYER_ORDER):
        problems.append("summary: layers must cover L0..L3")
    else:
        for layer_key in LAYER_ORDER:
            info = layers[layer_key]
            for field in ("label", "target_count", "cataloged_count",
                          "cells_passed", "diff_match_count",
                          "diff_diverged_count", "telemetry_cells"):
                if field not in info:
                    problems.append(
                        f"summary: layers[{layer_key}] missing {field!r}")
        if layers.get("L0", {}).get("cataloged_count") != len(records):
            problems.append("summary: layers[L0].cataloged_count != records")
        top_layers = snapshot.get("layers")
        if not isinstance(top_layers, dict) or set(top_layers) != set(
                LAYER_ORDER):
            problems.append("snapshot: top-level layers must cover L0..L3")
    for key in VARIANT_ORDER:
        meta = _VARIANT_META[key]
        if _esc(meta["short_label"]) not in html_text:
            problems.append(f"HTML: missing variant header {key!r}")
        if _esc(meta["description"]) not in html_text:
            problems.append(f"HTML: missing hover description {key!r}")
    has_samples = any(c["samples"] for r in records for c in r["cells"])
    if has_samples:
        if "tchart" not in html_text or "<svg" not in html_text:
            problems.append("HTML: executed cells must render SVG charts")
    for rec in records:
        dossier_id = _cell_anchor(rec["name"], "dossier")
        if f'id="{dossier_id}"' not in html_text:
            problems.append(f"HTML: missing dossier anchor #{dossier_id}")
        for cell in rec["cells"]:
            anchor = _cell_anchor(rec["name"], cell["variant"])
            if f'href="#{anchor}"' not in html_text:
                problems.append(f"HTML: matrix cell missing link #{anchor}")
    live = snapshot.get("live_l0") if isinstance(snapshot, dict) else None
    if isinstance(live, dict):
        for reason in live.get("receipt_problems", []):
            problems.append(f"live_l0: {reason}")
        for reason in live.get("refusals", []):
            problems.append(f"live_l0: refused row: {reason}")
    problems += check_inline_js(html_text)
    return problems


def build(repo: Path, matrix_rel: Path = MATRIX_REL,
          conformance_rel: Path = CONFORMANCE_REL,
          generated: str | None = None, *,
          l0_rel: Path | None = None,
          live_now: str | None = None
          ) -> tuple[str, list[dict], dict, dict, str]:
    matrix_doc = _load_json(repo / matrix_rel)
    conformance_doc = _load_json(repo / conformance_rel)
    if generated is None:
        generated = datetime.datetime.now(datetime.timezone.utc).replace(
            second=0, microsecond=0).strftime("%Y-%m-%d %H:%M UTC")
    live_path = repo / (l0_rel if l0_rel is not None else L0_REL)
    live_doc = _load_json(live_path) if live_path.is_file() else None
    live = (collect_live_l0(live_doc, generated=live_now or generated)
            if live_doc is not None else None)
    if conformance_doc is None:
        empty_summary = summarize([])
        snapshot: dict = {
            "schema_version": SCHEMA_VERSION,
            "generated_utc": generated,
            "source": {"matrix_runs": str(matrix_rel),
                       "conformance": str(conformance_rel)},
            "summary": empty_summary, "variants": _variant_dicts(),
            "packages": []}
        if live is not None:
            snapshot["live_l0"] = live
        return (generated, [], empty_summary, snapshot, "")
    records = collect_packages(repo, matrix_doc, conformance_doc)
    if live is not None:
        records = apply_live_l0(records, live)
    summary = summarize(records)
    snapshot = render_snapshot(generated, records, summary, live=live)
    return (generated, records, summary, snapshot,
            render_html(generated, records, summary, live=live))


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Render Stackage matrix dashboard")
    ap.add_argument("--repo-root", default=".")
    ap.add_argument("--matrix-json", default=str(MATRIX_REL))
    ap.add_argument("--l0-json", default=str(L0_REL))
    ap.add_argument("--conformance-json", default=str(CONFORMANCE_REL))
    ap.add_argument("--out-html", default=str(HTML_REL))
    ap.add_argument("--out-json", default=str(JSON_REL))
    ap.add_argument("--out-md", default=str(MD_REL))
    ap.add_argument("--check", action="store_true")
    args = ap.parse_args(argv)

    repo = Path(args.repo_root).resolve()
    generated, records, summary, snapshot, html_text = build(
        repo, Path(args.matrix_json), Path(args.conformance_json),
        l0_rel=Path(args.l0_json))
    problems = check_outputs(html_text, snapshot, records)
    # Determinism: identical inputs (including timestamp) must render byte-identical artifacts.
    _, records2, summary2, _, html_text2 = build(
        repo, Path(args.matrix_json), Path(args.conformance_json),
        generated=generated, l0_rel=Path(args.l0_json))
    if html_text2 != html_text or summary2 != summary:
        problems.append("render is not deterministic")

    if args.check:
        if problems:
            print("stackage-dashboard --check FAILED:")
            for prob in problems:
                print(f"- {prob}")
            return 1
        print(f"stackage-dashboard --check OK ({summary['packages_total']} "
              f"packages, {summary['cells_executed']}/"
              f"{summary['cells_total']} cells executed, "
              f"{summary['cells_pending']} pending)")
        return 0
    if problems:
        print("stackage-dashboard FAILED:")
        for prob in problems:
            print(f"- {prob}")
        return 1
    (repo / args.out_html).write_text(html_text, encoding="utf-8")
    (repo / args.out_json).write_text(
        json.dumps(snapshot, indent=2, sort_keys=True) + "\n",
        encoding="utf-8")
    (repo / args.out_md).write_text(
        render_markdown(generated, records, summary), encoding="utf-8")
    print(f"wrote {args.out_html}, {args.out_json}, {args.out_md}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
