#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Unified cockpit chrome shared by all 4 HTML dashboards (Lane 46).

Zero-dependency, standard-library-only helper that renders the shared top
navigation bar linking the 4 sibling dashboards plus the shared right-aligned
SVG Moon/Sun light/dark theme toggle backed by one shared ``localStorage``
key (:data:`THEME_STORAGE_KEY`).

``project-dashboard.html`` is the canonical aesthetic base: the CSS custom
properties below copy its exact light/dark palette, and every dashboard wires
the same nav markup and toggle script so theme choice persists across pages.
"""

from __future__ import annotations

import html

# Canonical sibling pages: (page id, display title, file name).
DASHBOARD_PAGES = (
    ("project", "Project Cockpit", "project-dashboard.html"),
    ("perf", "Performance", "perf-dashboard.html"),
    ("testsuite", "Testsuite Matrix", "testsuite-pixel-normal.html"),
    ("estimation", "Estimation Model", "estimation-dashboard.html"),
    ("flagship", "Flagship Apps", "flagship-dashboard.html"),
    ("stackage", "Stackage Matrix", "stackage-dashboard.html"),
    ("guide", "GHC-NG Guide", "ghc-ng-architecture.html"),
)

# Shared localStorage key backing the theme toggle on all 7 dashboards.
THEME_STORAGE_KEY = "ghc_jvm_theme"

_VALID_IDS = frozenset(page_id for page_id, _, _ in DASHBOARD_PAGES)

_SUN_SVG = (
    '<svg class="ico-sun" width="15" height="15" viewBox="0 0 24 24" '
    'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" '
    'stroke-linejoin="round" aria-hidden="true">'
    '<circle cx="12" cy="12" r="4"/>'
    '<path d="M12 2v2M12 20v2M4.93 4.93l1.41 1.41M17.66 17.66l1.41 1.41M2 '
    '12h2M20 12h2M6.34 17.66l-1.41 1.41M19.07 4.93l-1.41 1.41"/></svg>'
)

_MOON_SVG = (
    '<svg class="ico-moon" width="15" height="15" viewBox="0 0 24 24" '
    'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" '
    'stroke-linejoin="round" aria-hidden="true">'
    '<path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"/></svg>'
)


def chrome_css() -> str:
    """Shared CSS: project-dashboard.html palette, typography, cockpit nav.

    ``:root`` (light) and ``[data-theme="dark"]`` custom properties match the
    canonical ``project-dashboard.html`` palette exactly; the ``.cockpit-nav``
    bar, ``.nav-pill`` / ``.nav-pill.active`` links, and the right-aligned
    ``.theme-btn`` SVG Moon/Sun button reuse the same surface, border, and
    text tokens in both modes.

    Pixel-lock contract (Lane 49): ``html`` carries
    ``scrollbar-gutter: stable`` and ``body`` carries zero margin/padding so
    scrollbar presence can never shift the top strip. ``.cockpit-nav-wrap``
    is a full-bleed top strip rendered as the first visible element inside
    ``<body>``; ``.cockpit-nav`` inside it has one fixed canonical geometry
    (``max-width: 1440px``, centered, ``min-height: 48px``) shared by all 4
    dashboards. ``.cockpit-page`` / ``.cockpit-header`` give every page below
    the strip the same container width and title typography.
    """
    return """:root {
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
  --accent-complete: #16a34a;
  --accent-active: #d97706;
  --accent-blocked: #dc2626;
  --accent-isolated: #7c3aed;
  --pill-green-bg: #dcfce7; --pill-green-fg: #166534; --pill-green-bd: #bbf7d0;
  --pill-blue-bg: #dbeafe;  --pill-blue-fg: #1e40af;  --pill-blue-bd: #bfdbfe;
  --pill-amber-bg: #fef3c7; --pill-amber-fg: #92400e; --pill-amber-bd: #fde68a;
  --pill-slate-bg: #f1f5f9; --pill-slate-fg: #334155; --pill-slate-bd: #cbd5e1;
  --pill-violet-bg: #ede9fe;--pill-violet-fg: #5b21b6;--pill-violet-bd: #ddd6fe;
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
  --accent-complete: #22c55e;
  --accent-active: #f59e0b;
  --accent-blocked: #ef4444;
  --accent-isolated: #a78bfa;
  --pill-green-bg: rgba(34,197,94,0.14);  --pill-green-fg: #86efac;  --pill-green-bd: rgba(34,197,94,0.32);
  --pill-blue-bg: rgba(59,130,246,0.14);  --pill-blue-fg: #93c5fd;   --pill-blue-bd: rgba(59,130,246,0.32);
  --pill-amber-bg: rgba(245,158,11,0.14); --pill-amber-fg: #fcd34d;  --pill-amber-bd: rgba(245,158,11,0.32);
  --pill-slate-bg: rgba(148,163,184,0.12);--pill-slate-fg: #cbd5e1;  --pill-slate-bd: rgba(148,163,184,0.26);
  --pill-violet-bg: rgba(167,139,250,0.14);--pill-violet-fg:#ddd6fe; --pill-violet-bd: rgba(167,139,250,0.32);
  --shadow-card: none;
}
html { scrollbar-gutter: stable; }
body { margin: 0; padding: 0; }
.cockpit-nav-wrap { width: 100%; background: var(--bg-surface);
  border-bottom: 1px solid var(--border-hairline); box-sizing: border-box; }
.cockpit-nav { max-width: 1440px; margin: 0 auto; padding: 10px 24px;
  min-height: 48px; display: flex; align-items: center; gap: 8px;
  box-sizing: border-box; }
.nav-pill { border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; padding: 6px 12px; font-size: 13px;
  font-weight: 600; text-decoration: none; cursor: pointer; font-family: inherit;
  white-space: nowrap; box-sizing: border-box; }
.nav-pill:hover { background: var(--bg-hover); color: var(--text-primary); }
.nav-pill.active { background: var(--text-primary); color: var(--bg-page);
  border-color: var(--text-primary); font-weight: 600; }
.theme-btn { margin-left: auto; display: inline-flex; align-items: center;
  justify-content: center; width: 34px; height: 34px; padding: 0; flex: 0 0 auto;
  border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; cursor: pointer; font-family: inherit;
  box-sizing: border-box; }
.theme-btn:hover { background: var(--bg-hover); color: var(--text-primary); }
.cockpit-page { max-width: 1440px; margin: 0 auto; padding: 20px 24px 36px;
  box-sizing: border-box; }
.cockpit-header { max-width: 1440px; margin: 0 auto; box-sizing: border-box; }
.cockpit-header h1 { font-size: 22px; font-weight: 700; letter-spacing: -0.015em;
  margin: 0 0 4px; }
.cockpit-header .subtitle, .cockpit-header .sub { font-size: 13px;
  color: var(--text-muted); margin: 2px 0 0; }
.cockpit-header .meta { font-size: 13px; color: var(--text-muted); margin: 4px 0 0; }
.cockpit-nav .ico-sun { display: none; }
.cockpit-nav [data-theme="dark"] .ico-sun, [data-theme="dark"] .cockpit-nav .ico-sun { display: block; }
.cockpit-nav [data-theme="dark"] .ico-moon, [data-theme="dark"] .cockpit-nav .ico-moon { display: none; }"""


def render_cockpit_nav(active_id: str, right_extra_html: str = "") -> str:
    """Render the unified top bar linking all 4 sibling dashboards.

    The link matching *active_id* carries ``aria-current="page"`` and the
    ``.active`` class. Raises :exc:`ValueError` on an unknown *active_id*.

    The bar renders as ``<div class="cockpit-nav-wrap"><nav
    class="cockpit-nav">`` so every dashboard places an identical full-bleed
    strip as the first visible element inside ``<body>``. ``#themeBtn``
    keeps ``margin-left: auto`` and a fixed ``34x34`` size, so it stays
    pinned at the far right and *right_extra_html* (page-specific badges,
    kept out of the tab row by callers) can never shift the 4 nav pills or
    the toggle.

    Every helper-controlled string (page titles, hrefs, *right_extra_html*)
    is HTML-escaped, so hostile markup passed through these paths renders as
    inert text and is never injected as live elements.
    """
    if active_id not in _VALID_IDS:
        raise ValueError(
            "unknown dashboard id %r; want one of %s"
            % (active_id, sorted(_VALID_IDS))
        )
    pills = []
    for page_id, title, href in DASHBOARD_PAGES:
        safe_href = html.escape(href, quote=True)
        safe_title = html.escape(title, quote=False)
        if page_id == active_id:
            pills.append(
                '<a class="nav-pill active" href="%s" '
                'aria-current="page">%s</a>' % (safe_href, safe_title)
            )
        else:
            pills.append(
                '<a class="nav-pill" href="%s">%s</a>' % (safe_href, safe_title)
            )
    extra = html.escape(right_extra_html) if right_extra_html else ""
    button = (
        '<button type="button" class="theme-btn" id="themeBtn" '
        'aria-label="Toggle theme" title="Toggle theme">'
        + _SUN_SVG + _MOON_SVG + "</button>"
    )
    return (
        '<div class="cockpit-nav-wrap">'
        '<nav class="cockpit-nav" aria-label="Dashboards">'
        + "".join(pills) + extra + button + "</nav></div>"
    )


def theme_toggle_js() -> str:
    """Compact inline theme toggle (< 600 bytes).

    Restores ``document.documentElement.dataset.theme`` from
    ``localStorage.getItem("ghc_jvm_theme")`` and flips between ``"light"``
    and ``"dark"`` on ``#themeBtn`` clicks. Every ``localStorage`` access is
    guarded so a ``SecurityError`` degrades to an unthemed page, never a
    thrown exception.
    """
    return (
        '(function(){var b=document.getElementById("themeBtn");'
        'function get(){try{return localStorage.getItem("ghc_jvm_theme")}'
        "catch(e){return null}}"
        "function set(t){document.documentElement.dataset.theme=t;"
        'try{document.documentElement.setAttribute("data-theme",t)}'
        "catch(e){}}"
        "var s=get();if(s){set(s)}if(b){b.addEventListener(\"click\","
        "function(){var c=document.documentElement.dataset.theme||"
        'document.documentElement.getAttribute("data-theme");'
        'var n=c==="dark"?"light":"dark";set(n);'
        'try{localStorage.setItem("ghc_jvm_theme",n)}catch(e){}})}})();'
    )
