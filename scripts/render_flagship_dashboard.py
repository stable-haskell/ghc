#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Flagship Applications dashboard (Lane 54).

Reads ``docs/reports/flagship-apps-status.json`` (written by
``scripts/run_flagship_apps_matrix.py --check``) plus the evidence files
it pins on disk, and renders three deterministic, zero-LLM, fully
offline artifacts:

- ``docs/reports/flagship-dashboard.html`` (self-contained, inline CSS/JS)
- ``docs/reports/flagship-dashboard.json`` (machine-readable snapshot)
- ``docs/reports/FLAGSHIP-DASHBOARD.md`` (human-readable summary table)

Only the Python standard library is used. Every field shown is ingested
from a real recorded artifact; nothing is fabricated:

- Build status comes from each app's recorded ``status`` (``probed-pass``
  becomes ``PROBE_PASS``, ``driver-evidence`` becomes ``PROBE_PASS``
  with a driver qualifier, anything else becomes ``FAIL``/``UNRUN``).
  Wall time and commit SHA are not recorded by the matrix, so the
  dashboard says so honestly instead of inventing values.
- Build logs are the recorded per-probe ``stdout`` blocks (plus the exact
  ``compile_rc``/``run_rc`` codes). No captured build stdout/stderr log
  file exists beyond those blocks, so the viewer says so and prints the
  exact check command that reproduces them.
- Build products are evidence files present on disk (report markdown,
  driver scripts), each with real byte size and SHA-256. No ``.jar`` or
  native binary is produced by the probe matrix, so the dashboard states
  that plainly instead of listing phantom artifacts.
- Test-suite results are the recorded per-probe ``verdict`` counts with
  CLI differential parity (``byte-identical`` detail) and the recorded
  run ``stdout`` as the run log.

Usage::

    python3 scripts/render_flagship_dashboard.py
    python3 scripts/render_flagship_dashboard.py --check

Visual style matches the sibling dashboards exactly: the shared palette,
``scrollbar-gutter: stable``, ``max-width: 1440px`` and ``ghc_jvm_theme``
Moon/Sun toggle come from ``scripts/dashboard_chrome.py``. The cockpit
nav is rendered by a local helper with the identical pixel-locked
``.cockpit-nav-wrap`` / ``.cockpit-nav`` geometry (the shared helper only
accepts the 4 original dashboard ids, and the 5th Flagship tab lands
after the sibling lane merges).
"""

from __future__ import annotations

import argparse
import datetime
import hashlib
import html
import json
import re
from pathlib import Path

try:
    from scripts.dashboard_chrome import (
        chrome_css as _chrome_css,
        theme_toggle_js as _theme_toggle_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from dashboard_chrome import (
        chrome_css as _chrome_css,
        theme_toggle_js as _theme_toggle_js,
    )

try:
    from scripts.check_dashboard_js import (
        lint_html_js as _lint_html_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    try:
        from check_dashboard_js import (
            lint_html_js as _lint_html_js,
        )
    except ImportError:
        _lint_html_js = None  # type: ignore[assignment]


# Note [Dashboard JS lint gate]: every rendered dashboard carries inline
# JavaScript (early theme restore, Moon/Sun toggle). A stray brace kills
# all of it at runtime, so --check lints the final HTML with the external
# node parser (See scripts/check_dashboard_js.py, INV-QUAL-002) and any
# syntax error fails the gate immediately.
def check_inline_js(html_text: str,
                    label: str = "flagship-dashboard.html") -> list[str]:
    """Lint inline ``<script>`` blocks; [] means valid (or no linter)."""
    if _lint_html_js is None:
        return []
    try:
        return list(_lint_html_js(html_text, label=label))
    except Exception as exc:  # fail closed: a crashing lint is a problem
        return [f"{label}: JS lint crashed: {exc}"]

REPO = Path(__file__).resolve().parents[1]

STATUS_REL = Path("docs/reports/flagship-apps-status.json")
HTML_REL = Path("docs/reports/flagship-dashboard.html")
MD_REL = Path("docs/reports/FLAGSHIP-DASHBOARD.md")
JSON_REL = Path("docs/reports/flagship-dashboard.json")

SCHEMA_VERSION = 1

# The nine flagship applications, in canonical display order.
EXPECTED_APPS = (
    "cabal-install", "ghcup", "pandoc", "simplex-chat", "cardano-node",
    "alex", "happy", "hscolour", "ShellCheck",
)

# Build products pinned per app: (repo-relative path, kind label). These
# mirror the evidence map in ``scripts/run_flagship_apps_matrix.py``
# (APPS ``evidence`` entries); each file is stated on disk with its real
# size and SHA-256, or reported missing (never fabricated).
EVIDENCE: dict[str, list[tuple[str, str]]] = {
    "cabal-install": [
        ("docs/reports/ECO-CABAL-INSTALL.md", "report"),
        ("scripts/eco_cabal_install.py", "driver script"),
    ],
    "ghcup": [
        ("docs/reports/ECO-GHCUP.md", "report"),
        ("scripts/eco_ghcup.py", "driver script"),
    ],
    "pandoc": [
        ("docs/reports/ECO-PANDOC.md", "report"),
        ("scripts/eco_pandoc.py", "driver script"),
    ],
    "simplex-chat": [
        ("scripts/eco_simplex_chat.py", "driver script"),
    ],
    "cardano-node": [
        ("scripts/eco_cardano_node.py", "driver script"),
    ],
    "alex": [
        ("native-hs/driver/DemoHighlightsPins.hs", "driver script"),
    ],
    "happy": [
        ("native-hs/driver/DemoHighlightsPins.hs", "driver script"),
    ],
    "hscolour": [
        ("native-hs/driver/DemoHighlightsPins.hs", "driver script"),
    ],
    "ShellCheck": [
        ("native-hs/driver/DemoHighlightsPins.hs", "driver script"),
    ],
}

MATRIX_CHECK = "python3 scripts/run_flagship_apps_matrix.py --check"

# Per-app reproduction command shown in each dossier.
CHECK_CMD: dict[str, str] = {
    "cabal-install": "python3 scripts/eco_cabal_install.py --check",
    "ghcup": "python3 scripts/eco_ghcup.py --check",
    "pandoc": "python3 scripts/eco_pandoc.py --check",
    "simplex-chat": "python3 scripts/eco_simplex_chat.py --check",
    "cardano-node": "python3 scripts/eco_cardano_node.py --check",
    "alex": MATRIX_CHECK,
    "happy": MATRIX_CHECK,
    "hscolour": MATRIX_CHECK,
    "ShellCheck": MATRIX_CHECK,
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


def _file_identity(path: Path) -> tuple[int, str] | None:
    """Return (size_bytes, sha256_hex) for a file, or None when unreadable."""
    try:
        digest = hashlib.sha256()
        size = 0
        with open(path, "rb") as fh:
            for chunk in iter(lambda: fh.read(65536), b""):
                digest.update(chunk)
                size += len(chunk)
        return (size, digest.hexdigest())
    except OSError:
        return None


def collect_products(repo: Path, app_name: str) -> list[dict]:
    """Stat pinned evidence files; missing files stay missing (never stubbed)."""
    products: list[dict] = []
    for rel, kind in EVIDENCE.get(app_name, []):
        ident = _file_identity(repo / rel)
        if ident is None:
            products.append({
                "path": rel, "kind": kind, "present": False,
                "size_bytes": None, "size_human": "missing",
                "sha_prefix": "missing", "sha_full": "",
                "verifier": "not built locally",
            })
        else:
            size, sha = ident
            products.append({
                "path": rel, "kind": kind, "present": True,
                "size_bytes": size, "size_human": _human_size(size),
                "sha_prefix": sha[:12], "sha_full": sha,
                "verifier": "present on disk, SHA-256 pinned",
            })
    return products


def _build_verdict(raw_status: object) -> tuple[str, str]:
    """Map recorded status to (pill text, pill class), fail closed."""
    if raw_status == "probed-pass":
        return ("PROBE_PASS", "green")
    if raw_status == "driver-evidence":
        return ("PROBE_PASS (driver)", "amber")
    if raw_status == "fail":
        return ("FAIL", "red")
    return ("UNRUN", "slate")


def _scope_badge(kind: object) -> tuple[str, str]:
    """Strictly truthful scope: the matrix builds probe kernels and library
    drivers only, so no app may ever claim Full Upstream here."""
    if kind == "live-probe":
        return ("Probe Closure", "blue")
    if kind == "library-driver":
        return ("Admission Evidence", "amber")
    return ("Unknown scope", "slate")


def collect_apps(repo: Path, doc: dict) -> list[dict]:
    """Join recorded apps with recorded probes; unknown shapes fail closed."""
    raw_apps = doc.get("apps")
    raw_probes = doc.get("probes")
    if not isinstance(raw_apps, list) or not isinstance(raw_probes, list):
        return []
    by_probe: dict[str, dict] = {}
    for probe in raw_probes:
        if isinstance(probe, dict) and isinstance(probe.get("probe"), str):
            by_probe.setdefault(str(probe["probe"]), probe)
    records: list[dict] = []
    order = {name: idx for idx, name in enumerate(EXPECTED_APPS)}
    seen: set[str] = set()
    for app in raw_apps:
        if not isinstance(app, dict):
            continue
        name = app.get("name")
        if not isinstance(name, str) or name in seen:
            continue
        seen.add(name)
        probe_names = app.get("probes") if isinstance(
            app.get("probes"), list) else []
        probes = [by_probe[p] for p in probe_names
                  if isinstance(p, str) and p in by_probe]
        passed = sum(1 for p in probes if p.get("verdict") == "pass")
        total = len(probes)
        byte_identical = (total > 0 and all(
            p.get("verdict") == "pass"
            and p.get("detail") == "byte-identical stdout" for p in probes))
        verdict, vclass = _build_verdict(app.get("status"))
        scope, sclass = _scope_badge(app.get("kind"))
        products = collect_products(repo, name)
        verified = sum(1 for pr in products if pr["present"])
        prod_bytes = sum(pr["size_bytes"] for pr in products
                         if pr["present"] and pr["size_bytes"] is not None)
        pass_pct = (100.0 * passed / total) if total else None
        records.append({
            "name": name,
            "package": app.get("package") if isinstance(
                app.get("package"), str) else name,
            "version": app.get("version") if isinstance(
                app.get("version"), str) else "unknown",
            "kind": app.get("kind") if isinstance(
                app.get("kind"), str) else "unknown",
            "raw_status": app.get("status"),
            "verdict": verdict, "verdict_class": vclass,
            "scope": scope, "scope_class": sclass,
            "blocker": app.get("blocker") if isinstance(
                app.get("blocker"), str) else "",
            "wall_time": "n/a (matrix records no wall clock)",
            "commit": "not recorded by matrix",
            "probes": [
                {"probe": str(p.get("probe", "")),
                 "verdict": str(p.get("verdict", "unknown")),
                 "compile_rc": p.get("compile_rc"),
                 "run_rc": p.get("run_rc"),
                 "detail": str(p.get("detail", "")),
                 "source_sha256": str(p.get("source_sha256", "")),
                 "stdout": str(p.get("stdout", ""))}
                for p in probes
            ],
            "probes_pass": passed, "probes_total": total,
            "pass_pct": pass_pct,
            "cli_parity": ("byte-identical" if byte_identical
                           else ("n/a (driver evidence, no CLI probe)"
                                 if total == 0 else "n/a (see probe detail)")),
            "cli_byte_identical": byte_identical,
            "products": products,
            "products_verified": verified,
            "products_total": len(products),
            "products_bytes": prod_bytes,
            "check_cmd": CHECK_CMD.get(name, MATRIX_CHECK),
        })
    records.sort(key=lambda r: (order.get(r["name"], 999), r["name"]))
    return records


def summarize(records: list[dict]) -> dict:
    """KPIs over the collected per-app records (honest, recomputed here)."""
    passing = sum(1 for r in records if r["verdict"].startswith("PROBE_PASS"))
    verified = sum(r["products_verified"] for r in records)
    probe_pass = sum(r["probes_pass"] for r in records)
    probe_total = sum(r["probes_total"] for r in records)
    cli_ok = sum(1 for r in records if r["cli_byte_identical"])
    cli_apps = sum(1 for r in records if r["probes_total"] > 0)
    return {
        "apps_total": len(records),
        "apps_passing": passing,
        "products_verified": verified,
        "probe_pass": probe_pass,
        "probe_total": probe_total,
        "probe_pass_pct": (100.0 * probe_pass / probe_total
                           if probe_total else None),
        "cli_byte_identical_apps": cli_ok,
        "cli_probed_apps": cli_apps,
    }


# Note [Flagship nav]: the shared ``render_cockpit_nav`` only accepts the
# 4 original dashboard ids, so this lane renders its own strip with the
# identical pixel-locked classes (``.cockpit-nav-wrap`` / ``.cockpit-nav``
# / ``.nav-pill`` / ``.theme-btn``) and the shared ``ghc_jvm_theme``
# toggle. The sibling lane adds the 5th tab into ``dashboard_chrome.py``
# cleanly after both merge; geometry here already matches exactly.
_NAV_PAGES = (
    ("Project Cockpit", "project-dashboard.html", False),
    ("Performance", "perf-dashboard.html", False),
    ("Testsuite Matrix", "testsuite-pixel-normal.html", False),
    ("Estimation Model", "estimation-dashboard.html", False),
    ("Flagship", "flagship-dashboard.html", True),
)


def _render_nav() -> str:
    pills = []
    for title, href, active in _NAV_PAGES:
        if active:
            pills.append(
                '<a class="nav-pill active" href="%s" '
                'aria-current="page">%s</a>'
                % (_esc(href), _esc(title))
            )
        else:
            pills.append(
                '<a class="nav-pill" href="%s">%s</a>'
                % (_esc(href), _esc(title))
            )
    return (
        '<div class="cockpit-nav-wrap">'
        '<nav class="cockpit-nav" aria-label="Dashboards">'
        + "".join(pills) +
        '<button type="button" class="theme-btn" id="themeBtn" '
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
        '<path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"/>'
        "</svg></button></nav></div>"
    )


CSS = """
body { font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto,
  Helvetica, Arial, sans-serif; background: var(--bg-page);
  color: var(--text-primary); margin: 0; padding: 0; font-size: 14px;
  line-height: 1.45; }
.shell a { color: var(--accent-prod); }
.kpis { display: grid; grid-template-columns: repeat(5, minmax(0, 1fr));
  gap: 12px; margin: 16px 0; }
.kpi { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 10px; padding: 12px 14px; box-shadow: var(--shadow-card); }
.kpi .v { font-size: 24px; font-weight: 700; letter-spacing: -0.01em; }
.kpi .l { font-size: 12px; color: var(--text-muted); margin-top: 2px; }
.card { background: var(--bg-surface); border: 1px solid var(--border-hairline);
  border-radius: 10px; box-shadow: var(--shadow-card); overflow: hidden; }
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
.bar { position: relative; height: 8px; min-width: 90px;
  background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 999px; overflow: hidden; }
.bar i { display: block; height: 100%; background: var(--accent-complete); }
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
@media (max-width: 900px) { .kpis { grid-template-columns: 1fr 1fr; } }
"""


def _pct_text(passed: int, total: int) -> str:
    if not total:
        return "n/a"
    return f"{100.0 * passed / total:.1f}%"


def _bar(passed: int, total: int) -> str:
    width = (100.0 * passed / total) if total else 0.0
    return (f'<span class="bar" role="img" aria-label="{passed}/{total}">'
            f'<i style="width:{width:.1f}%"></i></span>')


def render_kpi_strip(summary: dict) -> str:
    pass_rate = summary["probe_pass_pct"]
    rate_txt = f"{pass_rate:.1f}%" if pass_rate is not None else "n/a"
    cli_txt = (f"{summary['cli_byte_identical_apps']}/"
               f"{summary['cli_probed_apps']}")
    cards = (
        (str(summary["apps_total"]), "Flagship apps"),
        (str(summary["apps_passing"]), "Builds passing (PROBE_PASS)"),
        (str(summary["products_verified"]), "Build products verified"),
        (f"{summary['probe_pass']}/{summary['probe_total']} ({rate_txt})",
         "Test-suite pass rate"),
        (cli_txt, "CLI differential parity (byte-identical)"),
    )
    return '<div class="kpis">' + "".join(
        f'<div class="kpi"><div class="v">{_esc(v)}</div>'
        f'<div class="l">{_esc(label)}</div></div>'
        for v, label in cards
    ) + "</div>"


def render_matrix(records: list[dict]) -> str:
    rows = []
    for rec in records:
        anchor = "app-" + re.sub(r"[^a-zA-Z0-9]+", "-", rec["name"]).strip("-")
        prod_txt = (f"{rec['products_verified']}/{rec['products_total']} "
                    f"({_human_size(rec['products_bytes'])})")
        suite_txt = f"{rec['probes_pass']}/{rec['probes_total']}"
        rows.append(
            "<tr>"
            f"<td><strong>{_esc(rec['name'])}</strong><br>"
            f"<span class=\"notice\">{_esc(rec['package'])} "
            f"{_esc(rec['version'])}</span></td>"
            f"<td><span class=\"pill {rec['scope_class']}\">"
            f"{_esc(rec['scope'])}</span></td>"
            f"<td><span class=\"pill {rec['verdict_class']}\">"
            f"{_esc(rec['verdict'])}</span><br>"
            f"<span class=\"notice\">{_esc(rec['wall_time'])}</span></td>"
            f"<td>{_esc(prod_txt)}</td>"
            f"<td>{_esc(suite_txt)} {_bar(rec['probes_pass'], rec['probes_total'])}<br>"
            f"<span class=\"notice\">{_esc(_pct_text(rec['probes_pass'], rec['probes_total']))}</span></td>"
            f"<td><span class=\"pill {'green' if rec['cli_byte_identical'] else 'slate'}\">"
            f"{_esc(rec['cli_parity'])}</span></td>"
            f"<td><a href=\"#{anchor}\">details</a></td>"
            "</tr>"
        )
    return (
        '<div class="card"><table class="grid">'
        "<thead><tr><th>App</th><th>Scope</th><th>Build</th>"
        "<th>Build products</th><th>Test suite</th><th>CLI diff</th>"
        "<th></th></tr></thead><tbody>"
        + "".join(rows) + "</tbody></table></div>"
    )


def _product_table(rec: dict) -> str:
    rows = []
    for prod in rec["products"]:
        if prod["present"]:
            sha_cell = (f"<span class=\"sha\" title=\"{_esc(prod['sha_full'])}\">"
                        f"{_esc(prod['sha_prefix'])}</span>")
            size_cell = (f"{_esc(prod['size_human'])} "
                         f"({_esc(str(prod['size_bytes']))} B)")
        else:
            sha_cell = "<span class=\"notice\">missing</span>"
            size_cell = "<span class=\"notice\">missing</span>"
        rows.append(
            "<tr>"
            f"<td><span class=\"sha\">{_esc(prod['path'])}</span></td>"
            f"<td>{_esc(prod['kind'])}</td>"
            f"<td>{size_cell}</td>"
            f"<td>{sha_cell}</td>"
            f"<td>{_esc(prod['verifier'])}</td>"
            "</tr>"
        )
    if not rows:
        return ("<p class=\"notice\">No recorded build products for this app. "
                "No .jar or native binary is produced by the probe matrix; "
                "probe kernels run in-process.</p>")
    return (
        '<table class="grid">'
        "<thead><tr><th>Artifact</th><th>Kind</th><th>Size</th><th>SHA-256</th>"
        "<th>Verifier</th></tr></thead><tbody>"
        + "".join(rows) + "</tbody></table>"
        + "<p class=\"notice\">No .jar or native binary is produced by the "
        "probe matrix; probe kernels compile and execute in-process. "
        "Full-executable linkage stays pending per each blocker below.</p>"
    )


def _build_log_block(rec: dict) -> str:
    if not rec["probes"]:
        return (
            "<p class=\"notice\">No captured build stdout/stderr log file "
            "exists for this app (library-driver admission: no probe kernel "
            "ran). Reproduce with "
            f"<code class=\"cmd\">{_esc(rec['check_cmd'])}</code>.</p>"
        )
    parts = []
    for probe in rec["probes"]:
        header = (f"$ probe {probe['probe']}: "
                  f"compile_rc={probe['compile_rc']} "
                  f"run_rc={probe['run_rc']} verdict={probe['verdict']} "
                  f"detail={probe['detail']}")
        parts.append(_esc(header) + "\n" + _esc(probe["stdout"]).rstrip("\n"))
    return (
        "<p class=\"notice\">Recorded probe stdout from "
        "flagship-apps-status.json (no separate captured build log file "
        "exists beyond these blocks).</p>"
        "<details><summary>Build log</summary>"
        f"<pre class=\"log\">{chr(10).join(parts)}\n</pre></details>"
    )


def _test_log_block(rec: dict) -> str:
    if not rec["probes"]:
        return ("<p class=\"notice\">No test-suite run log recorded for this "
                "app (library-driver admission: no probe kernel ran).</p>")
    parts = []
    for probe in rec["probes"]:
        header = (f"$ testsuite {probe['probe']}: "
                  f"verdict={probe['verdict']} detail={probe['detail']} "
                  f"source_sha256={probe['source_sha256']}")
        parts.append(_esc(header) + "\n" + _esc(probe["stdout"]).rstrip("\n"))
    return (
        "<details><summary>Test-suite run log</summary>"
        f"<pre class=\"log\">{chr(10).join(parts)}\n</pre></details>"
    )


def render_dossiers(records: list[dict]) -> str:
    out = []
    for rec in records:
        anchor = "app-" + re.sub(r"[^a-zA-Z0-9]+", "-", rec["name"]).strip("-")
        title = (f"{rec['name']} "
                 f"{rec['package']} {rec['version']} "
                 f"{rec['verdict']} {rec['probes_pass']}/{rec['probes_total']}")
        out.append(
            f'<details class="dossier" id="{_esc(anchor)}">'
            f"<summary>{_esc(title)}<br>"
            f"<span class=\"meta\">{_esc(rec['scope'])} &middot; "
            f"{_esc(rec['cli_parity'])} &middot; blocker: "
            f"{_esc(rec['blocker'])}</span></summary>"
            '<div class="body">'
            f"<p class=\"notice\">Build wall time: {_esc(rec['wall_time'])}; "
            f"commit SHA: {_esc(rec['commit'])}.</p>"
            "<h3>Build products</h3>"
            f"{_product_table(rec)}"
            "<h3>Build log</h3>"
            f"{_build_log_block(rec)}"
            "<h3>Test-suite run log</h3>"
            f"{_test_log_block(rec)}"
            "<h3>Check commands</h3>"
            f"<p><code class=\"cmd\">{_esc(rec['check_cmd'])}</code><br>"
            f"<code class=\"cmd\">{_esc(MATRIX_CHECK)}</code></p>"
            "</div></details>"
        )
    return "".join(out)


def render_html(generated: str, records: list[dict], summary: dict) -> str:
    topbar = (
        '<header class="topbar cockpit-header"><div>'
        "<h1>Flagship Applications</h1>"
        '<p class="sub">Build logs, build products, and test-suite results '
        "for all nine flagship applications</p>"
        f"<p class=\"meta\">Generated {_esc(generated)} &middot; "
        f"source: {_esc(str(STATUS_REL))}</p></div></header>")
    return (
        "<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
        "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
        "<title>Flagship Applications Dashboard</title>\n<style>\n" + CSS
        + "\n" + _chrome_css()
        + "\n</style>\n</head>\n<body>\n<script>try{var s=null;try{s=localStorage.getItem("
        "'ghc_jvm_theme')}catch(e){}if(s){document.documentElement.setAttribute("
        "'data-theme',s)}}catch(e){}</script>\n"
        + _render_nav() + "\n"
        f'<div class="shell cockpit-page">{topbar}'
        '<section><h2>Executive KPIs <span class="side">recomputed from '
        "recorded probe verdicts and on-disk evidence</span></h2>"
        f"{render_kpi_strip(summary)}</section>"
        '<section><h2>Per-App Summary Matrix <span class="side">one row per '
        "flagship application</span></h2>"
        f"{render_matrix(records)}</section>"
        '<section><h2>Per-App Dossiers <span class="side">expandable build '
        "products, build logs, and test-suite run logs</span></h2>"
        f"{render_dossiers(records)}</section>"
        "<footer>Deterministic zero-LLM render of flagship-apps-status.json. "
        "No full-executable upstream build is claimed: every app is a probe "
        "closure or admission-evidence slice until its blocker is linked. "
        'Sibling view: <a href="project-dashboard.html">project-dashboard.html'
        "</a>.</footer></div>\n"
        "<script>\n" + _theme_toggle_js() + "\n</script>\n"
        "</body>\n</html>\n")


def render_snapshot(generated: str, records: list[dict],
                    summary: dict) -> dict:
    return {
        "schema_version": SCHEMA_VERSION,
        "generated_utc": generated,
        "source": {"file": str(STATUS_REL)},
        "summary": summary,
        "apps": [
            {
                "name": r["name"], "package": r["package"],
                "version": r["version"], "kind": r["kind"],
                "verdict": r["verdict"], "scope": r["scope"],
                "blocker": r["blocker"],
                "probes_pass": r["probes_pass"],
                "probes_total": r["probes_total"],
                "pass_pct": r["pass_pct"],
                "cli_parity": r["cli_parity"],
                "products_verified": r["products_verified"],
                "products_total": r["products_total"],
                "products_bytes": r["products_bytes"],
                "check_cmd": r["check_cmd"],
                "products": r["products"],
            }
            for r in records
        ],
    }


def render_markdown(generated: str, records: list[dict], summary: dict) -> str:
    lines = [
        "# FLAGSHIP-DASHBOARD — nine-app build & test status",
        "",
        f"Generated {generated}; source `{STATUS_REL}`.",
        "",
        f"Apps passing: {summary['apps_passing']}/{summary['apps_total']}; "
        f"build products verified: {summary['products_verified']}; "
        f"test-suite: {summary['probe_pass']}/{summary['probe_total']}; "
        f"CLI byte-identical apps: {summary['cli_byte_identical_apps']}/"
        f"{summary['cli_probed_apps']}.",
        "",
        "| app | scope | build | build products | test suite | CLI diff |",
        "| --- | --- | --- | --- | --- | --- |",
    ]
    for rec in records:
        suite = (f"{rec['probes_pass']}/{rec['probes_total']}"
                 if rec["probes_total"] else "n/a (driver)")
        lines.append(
            f"| {rec['name']} | {rec['scope']} | {rec['verdict']} | "
            f"{rec['products_verified']}/{rec['products_total']} | "
            f"{suite} | {rec['cli_parity']} |"
        )
    lines += [
        "",
        "No full-executable upstream build is claimed: every app is a probe "
        "closure or admission-evidence slice until its blocker links.",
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
    if "Full Upstream" in html_text:
        problems.append("HTML: must not claim Full Upstream scope")
    names = [r["name"] for r in records]
    if sorted(names) != sorted(EXPECTED_APPS):
        problems.append(
            f"apps mismatch: got {sorted(names)}, want {sorted(EXPECTED_APPS)}")
    for token in ("Executive KPIs", "Per-App Summary Matrix", "Per-App Dossiers",
                  "Build products", "Build log", "Test-suite run log",
                  "Check commands", "cockpit-nav-wrap", "ghc_jvm_theme",
                  "scrollbar-gutter: stable", "max-width: 1440px"):
        if token not in html_text:
            problems.append(f"HTML: missing required section/token {token!r}")
    for rec in records:
        anchor = "app-" + re.sub(
            r"[^a-zA-Z0-9]+", "-", rec["name"]).strip("-")
        if f'id="{anchor}"' not in html_text:
            problems.append(f"HTML: missing dossier anchor #{anchor}")
    problems += check_inline_js(html_text)
    return problems


def build(repo: Path, status_rel: Path = STATUS_REL
          ) -> tuple[str, list[dict], dict, dict, str]:
    doc = _load_json(repo / status_rel)
    generated = datetime.datetime.now(datetime.timezone.utc).replace(
        second=0, microsecond=0).strftime("%Y-%m-%d %H:%M UTC")
    if doc is None:
        return (generated, [], summarize([]),
                {"schema_version": SCHEMA_VERSION,
                 "generated_utc": generated,
                 "source": {"file": str(status_rel)},
                 "summary": summarize([]), "apps": []}, "")
    records = collect_apps(repo, doc)
    summary = summarize(records)
    snapshot = render_snapshot(generated, records, summary)
    return (generated, records, summary, snapshot,
            render_html(generated, records, summary))


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Render flagship dashboard")
    ap.add_argument("--repo-root", default=".")
    ap.add_argument("--status-json", default=str(STATUS_REL))
    ap.add_argument("--out-html", default=str(HTML_REL))
    ap.add_argument("--out-json", default=str(JSON_REL))
    ap.add_argument("--out-md", default=str(MD_REL))
    ap.add_argument("--check", action="store_true")
    args = ap.parse_args(argv)

    repo = Path(args.repo_root).resolve()
    generated, records, summary, snapshot, html_text = build(
        repo, Path(args.status_json))
    problems = check_outputs(html_text, snapshot, records)
    # Determinism: identical inputs must render byte-identical artifacts.
    _, records2, summary2, _, html_text2 = build(repo, Path(args.status_json))
    if html_text2 != html_text or summary2 != summary:
        problems.append("render is not deterministic")

    if args.check:
        if problems:
            print("flagship-dashboard --check FAILED:")
            for prob in problems:
                print(f"- {prob}")
            return 1
        print(f"flagship-dashboard --check OK ({summary['apps_total']} apps, "
              f"{summary['probe_pass']}/{summary['probe_total']} probes pass)")
        return 0
    if problems:
        print("flagship-dashboard FAILED:")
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
