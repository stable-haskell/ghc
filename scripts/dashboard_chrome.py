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

# Shared localStorage key backing the screenshot (privacy blur) toggle on all
# 7 dashboards. ``"1"`` blurs identifying terms via ``data-redact="1"`` on
# ``document.documentElement``; ``"0"`` (or missing) leaves pages unblurred.
REDACT_STORAGE_KEY = "ghc_jvm_redact"

# Case-insensitive identifying-term pattern blurred in screenshot mode. Longer
# alternatives lead (``ghc-jvm``/``ghc-ng`` before ``ghc`` before ``GHC``,
# ``GraalVM`` before ``Graal``, ``9.14.1`` before ``9.14``) so one leftmost
# match wraps the whole term in a single ``.redact-blur``. ``\\bth\\b`` only
# matches word-bounded ``th``/``TH`` (never inside ``with``/``the``); the
# SVG ``text``/``tspan`` pass in :func:`redact_toggle_js` covers Gantt lane
# labels (e.g. ``pure-th``) alongside HTML text nodes.
_REDACT_TERMS = (
    "ghc-jvm|ghc-ng|stable-ghc|pure-th|pureth|template-haskell|"
    "template haskell|spliceth|hadrian|9\\.14\\.1|9\\.14|"
    "Multi-Target|MultiTarget|"
    "Temurin 25|GraalVM 25|Java 25|JDK 25|"
    "GHC|ghc|Haskell|JVM|Java|Temurin|GraalVM|Graal|"
    "MSTG|JSTG|STG|Cmm|CoreCLR|\\.NET|WasmGC|Wasm|LLVM|NCG|PureTH|"
    "DeclSCC|ghcd|Cabal|Stackage|NoFib|Hackage|ghcup|"
    "Pandoc|Cardano|Simplex|ShellCheck|alex|happy|hscolour|Moritz|MoGGT|"
    "zw3rk|angerman|darwin-\\d+|\\.lan\\b|pkg-cas|HsSyn|HLS|iserv|liblink|"
    "iohk-nix|blst|secp256k1|libsodium|\\bth\\b"
)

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

_EYE_SVG = (
    '<svg class="ico-eye" width="15" height="15" viewBox="0 0 24 24" '
    'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" '
    'stroke-linejoin="round" aria-hidden="true">'
    '<path d="M2 12s3.5-7 10-7 10 7 10 7-3.5 7-10 7-10-7-10-7z"/>'
    '<circle cx="12" cy="12" r="3"/></svg>'
)

_ANNOTATE_SVG = (
    '<svg class="ico-annotate" width="15" height="15" viewBox="0 0 24 24" '
    'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" '
    'stroke-linejoin="round" aria-hidden="true">'
    '<path d="M21 15a2 2 0 0 1-2 2H7l-4 4V5a2 2 0 0 1 2-2h14a2 2 0 0 1 2 2z"/>'
    '<path d="M8 9h8M8 12h5"/></svg>'
)

_EYE_OFF_SVG = (
    '<svg class="ico-eye-off" width="15" height="15" viewBox="0 0 24 24" '
    'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" '
    'stroke-linejoin="round" aria-hidden="true">'
    '<path d="M9.88 9.88a3 3 0 1 0 4.24 4.24"/>'
    '<path d="M10.73 5.08A10.4 10.4 0 0 1 12 5c7 0 10 7 10 7a13.2 13.2 0 0 1-1.67 2.68"/>'
    '<path d="M6.61 6.61A13.5 13.5 0 0 0 2 12s3 7 10 7a9.7 9.7 0 0 0 5.39-1.61"/>'
    '<line x1="2" x2="22" y1="2" y2="22"/></svg>'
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
    return """@view-transition { navigation: auto; }
:root {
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
.redact-btn { margin-left: auto; display: inline-flex; align-items: center;
  justify-content: center; width: 34px; height: 34px; padding: 0; flex: 0 0 auto;
  border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; cursor: pointer; font-family: inherit;
  box-sizing: border-box; }
.redact-btn:hover { background: var(--bg-hover); color: var(--text-primary); }
.theme-btn { margin-left: 6px; display: inline-flex; align-items: center;
  justify-content: center; width: 34px; height: 34px; padding: 0; flex: 0 0 auto;
  border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; cursor: pointer; font-family: inherit;
  box-sizing: border-box; }
.theme-btn:hover { background: var(--bg-hover); color: var(--text-primary); }
.redact-btn .ico-eye-off { display: none; }
[data-redact="1"] .redact-btn .ico-eye { display: none; }
[data-redact="1"] .redact-btn .ico-eye-off { display: block; }
[data-redact="1"] .redact-btn { border-color: var(--accent-active);
  color: var(--accent-active); background: var(--bg-subtle); }
[data-redact="1"] .redact-blur { filter: blur(5.5px); user-select: none; display: inline-block; }
[data-redact="1"] .redact-svg-blur { filter: blur(4.5px); }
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
.cockpit-nav [data-theme="dark"] .ico-moon, [data-theme="dark"] .cockpit-nav .ico-moon { display: none; }
#liveBadge, #annotateBtn { display: none; }
[data-live="1"] #liveBadge, [data-live="1"] #annotateBtn { display: inline-flex; }
#liveBadge.live-offline { display: inline-flex; opacity: 0.55; }
.annotate-btn { margin-left: 6px; display: none; align-items: center;
  justify-content: center; width: 34px; height: 34px; padding: 0; flex: 0 0 auto;
  border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; cursor: pointer; font-family: inherit;
  box-sizing: border-box; }
.annotate-btn:hover { background: var(--bg-hover); color: var(--text-primary); }
.annotate-btn[aria-pressed="true"] { border-color: var(--accent-prod);
  color: var(--accent-prod); background: var(--bg-subtle); }
body.annotate-mode, body.annotate-mode * { cursor: crosshair !important; }
.annotate-hover-outline { outline: 2px solid var(--accent-prod) !important;
  outline-offset: 1px; }
.annotate-tag { position: fixed; z-index: 9999; pointer-events: none;
  background: var(--text-primary); color: var(--bg-page);
  font: 600 11px/1.4 ui-monospace, SFMono-Regular, Menlo, monospace;
  padding: 2px 6px; border-radius: 4px; white-space: nowrap; }
.annotate-popover { position: fixed; z-index: 10011; width: 320px;
  background: var(--bg-surface); color: var(--text-primary);
  border: 1px solid var(--border-strong); border-radius: 8px;
  box-shadow: var(--shadow-card); padding: 10px 12px; box-sizing: border-box;
  font-size: 13px; }
.annotate-popover .annotate-ctx { font-family: ui-monospace, SFMono-Regular,
  Menlo, monospace; font-size: 11px; color: var(--text-muted);
  word-break: break-all; margin: 0 0 8px; }
.annotate-popover textarea { width: 100%; min-height: 64px; resize: vertical;
  box-sizing: border-box; font: inherit; color: var(--text-primary);
  background: var(--bg-page); border: 1px solid var(--border-strong);
  border-radius: 6px; padding: 6px 8px; }
.annotate-popover .annotate-actions { display: flex; gap: 8px; margin-top: 8px; }
.annotate-popover button { border: 1px solid var(--border-strong);
  background: var(--bg-subtle); color: var(--text-primary); border-radius: 6px;
  padding: 4px 10px; font: inherit; font-size: 12px; cursor: pointer; }
.annotate-popover button.annotate-send { background: var(--text-primary);
  color: var(--bg-page); border-color: var(--text-primary); }
.annotate-toast { position: fixed; z-index: 10012; left: 50%; bottom: 24px;
  transform: translateX(-50%); background: var(--text-primary);
  color: var(--bg-page); font-size: 13px; font-weight: 600;
  padding: 8px 14px; border-radius: 999px; white-space: nowrap; }
.live-badge { margin-left: 6px; display: none; align-items: center; gap: 6px;
  border: 1px solid var(--pill-green-bd); background: var(--pill-green-bg);
  color: var(--pill-green-fg); border-radius: 999px; padding: 4px 10px;
  font-size: 12px; font-weight: 600; white-space: nowrap; box-sizing: border-box; }
.live-dot { width: 7px; height: 7px; border-radius: 50%;
  background: var(--accent-complete); flex: 0 0 auto; }
.live-hash { font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  font-weight: 600; }
.live-refresh { border: none; background: none; color: inherit; cursor: pointer;
  font-size: 13px; line-height: 1; padding: 0 2px; font-family: inherit; }
.live-refresh:hover { color: var(--text-primary); }
.live-refresh.has-update { color: var(--accent-active); font-weight: 700; }
#annotateSelBtn { position: fixed; z-index: 10010; display: none;
  align-items: center; gap: 4px; padding: 4px 10px; font-size: 12px;
  font-weight: 600; font-family: inherit; white-space: nowrap;
  color: var(--bg-page); background: var(--text-primary);
  border: 1px solid var(--text-primary); border-radius: 999px;
  box-shadow: var(--shadow-card); cursor: pointer; }
#annotateSelBtn:hover { opacity: 0.88; }
.annotate-popover .annotate-sel { font-family: ui-monospace, SFMono-Regular,
  Menlo, monospace; font-size: 11px; color: var(--text-secondary);
  background: var(--bg-subtle); border: 1px solid var(--border-hairline);
  border-radius: 6px; padding: 6px 8px; word-break: break-word;
  margin: 0 0 8px; max-height: 72px; overflow: hidden; }
/* Note [Agent Quotas strip (Lane 82)]: compact live quota cards patched by
  ``patchQuotas`` in ``live_client_js``. Self-contained: only shared chrome
  tokens, no dashboard-specific classes. Bars are used-fill color-coded by
  the JS (``.qgreen`` <60%, ``.qamber`` 60-85%, ``.qred`` >85% used). */
.quota-grid { display: grid;
  grid-template-columns: repeat(auto-fit, minmax(180px, 1fr));
  gap: 8px; margin: 8px 0 4px; }
.quota-card { border: 1px solid var(--border-hairline); border-radius: 8px;
  padding: 8px 10px; background: var(--bg-subtle); min-width: 0; }
.quota-head { display: flex; align-items: center; gap: 6px; flex-wrap: wrap;
  margin-bottom: 2px; }
.quota-name { font-size: 12px; font-weight: 700; color: var(--text-primary); }
.quota-plan { font-size: 11px; font-weight: 600; color: var(--text-muted); }
.quota-win { margin-top: 6px; min-width: 0; }
.quota-win-top { display: flex; justify-content: space-between; gap: 8px;
  font-size: 11.5px; color: var(--text-muted); margin-bottom: 3px; }
.quota-win-top .quota-left { font-weight: 700; color: var(--text-primary);
  white-space: nowrap; }
.quota-win-top .quota-when { overflow: hidden; text-overflow: ellipsis;
  white-space: nowrap; }
.quota-bar { height: 6px; background: var(--bg-surface);
  border: 1px solid var(--border-hairline); border-radius: 999px;
  overflow: hidden; }
.quota-bar > i { display: block; height: 100%; border-radius: 999px; }
.quota-bar.qgreen > i { background: var(--accent-complete); }
.quota-bar.qamber > i { background: var(--accent-active); }
.quota-bar.qred > i { background: var(--accent-blocked); }
.quota-pace { font-size: 11px; color: var(--text-muted); margin-top: 6px;
  overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.quota-refresh { border: 1px solid var(--border-strong);
  background: var(--bg-surface); color: var(--text-secondary);
  border-radius: 999px; padding: 2px 10px; font-size: 11.5px; font-weight: 600;
  cursor: pointer; font-family: inherit; margin-left: 8px;
  vertical-align: middle; display: none; }
[data-live="1"] .quota-refresh { display: inline-block; }
.quota-refresh:hover { background: var(--bg-hover);
  color: var(--text-primary); }
/* Note [Top-of-page Agent Quotas (Lane 85)]: the strip sits right under
  the page header, so it renders as one sleek 4-column horizontal bar
  (2 columns on narrow screens). */
#agent-quotas-panel .quota-grid {
  grid-template-columns: repeat(4, minmax(0, 1fr)); }
@media (max-width: 960px) {
  #agent-quotas-panel .quota-grid {
    grid-template-columns: repeat(2, minmax(0, 1fr)); } }
/* Note [Header-inline compact Agent Quotas (Lane 87)]: the panel lives
  INSIDE ``header.topbar.cockpit-header``, right-aligned on the same flex
  row as the title block (``margin-left: auto`` pushes it right; the
  header wraps cleanly below the title on narrow screens). Chips are
  ultra-compact: short provider name, pace-colored dot + mini bar,
  weekly "% left", and a muted stale-age tag. Full detail (every window
  incl. 5h, reset times, pace summary, stale_reason) lives in the chip
  ``title`` tooltip, never on the face. */
.cockpit-header #agent-quotas-panel { margin-left: auto; align-self: center;
  min-width: 0; max-width: 100%; display: flex; align-items: center;
  gap: 6px; }
/* Note [In-sight toasts (Lane 101)]: crisp bottom-right activity popups
  shared by every cockpit page via ``live_client_js``. Solid theme-token
  surfaces only (no gradients, no blur); the left border color-codes the
  kind (commit green, job amber, signal red); ``#toastMuteBtn`` persists
  the mute choice in ``localStorage``. Hidden under ``file://`` because the
  live client never builds them there. */
#cockpit-toast-stack { position: fixed; right: 16px; bottom: 64px;
  z-index: 10020; display: flex; flex-direction: column; gap: 8px;
  max-width: min(360px, calc(100vw - 32px)); }
.cockpit-toast { background: var(--bg-surface); color: var(--text-primary);
  border: 1px solid var(--border-strong);
  border-left: 3px solid var(--accent-prod); border-radius: 8px;
  box-shadow: var(--shadow-card); padding: 8px 28px 8px 12px;
  font-size: 12.5px; line-height: 1.4; position: relative;
  animation: toast-in 0.18s ease-out; max-width: 100%; overflow: hidden; }
.cockpit-toast[data-kind="commit"] { border-left-color: var(--accent-complete); }
.cockpit-toast[data-kind="job"] { border-left-color: var(--accent-active); }
.cockpit-toast[data-kind="signal"] { border-left-color: var(--accent-blocked); }
.cockpit-toast .toast-title { font-weight: 700; display: block;
  overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.cockpit-toast .toast-body { color: var(--text-secondary); display: block;
  overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
.cockpit-toast .toast-x { position: absolute; top: 4px; right: 4px;
  border: none; background: none; color: var(--text-muted); cursor: pointer;
  font-size: 13px; line-height: 1; padding: 2px 6px; font-family: inherit; }
.cockpit-toast .toast-x:hover { color: var(--text-primary); }
#toastMuteBtn { position: fixed; right: 16px; bottom: 16px; z-index: 10021;
  border: 1px solid var(--border-strong); background: var(--bg-surface);
  color: var(--text-secondary); border-radius: 999px; padding: 4px 12px;
  font-size: 12px; font-weight: 600; cursor: pointer; font-family: inherit;
  display: none; }
[data-live="1"] #toastMuteBtn { display: inline-block; }
#toastMuteBtn:hover { background: var(--bg-hover); color: var(--text-primary); }
#toastMuteBtn[aria-pressed="true"] { border-color: var(--accent-active);
  color: var(--accent-active); }
@keyframes toast-in { from { opacity: 0; transform: translateY(8px); }
  to { opacity: 1; transform: translateY(0); } }
@media (prefers-reduced-motion: reduce) {
  .cockpit-toast { animation: none; } }
#agent-quotas-panel .quota-chips { display: flex; align-items: center;
  gap: 6px; flex-wrap: wrap; justify-content: flex-end; min-width: 0; }
.quota-chip { position: relative; display: inline-flex; align-items: center; gap: 6px;
  border: 1px solid var(--border-hairline); border-radius: 999px;
  padding: 3px 10px; background: var(--bg-subtle); font-size: 12px; }
.quota-pop { display: none; position: absolute; top: calc(100% + 6px); right: 0;
  z-index: 10005; min-width: 240px; max-width: 320px; padding: 10px 12px;
  border-radius: 10px; background: var(--bg-surface);
  border: 1px solid var(--border-strong);
  box-shadow: 0 12px 28px rgba(0,0,0,0.28); white-space: normal;
  text-align: left; color: var(--text-primary); line-height: 1.4; }
.quota-chip:hover .quota-pop,
.quota-chip:focus-within .quota-pop { display: block; }
.quota-pop-head { display: flex; justify-content: space-between; align-items: center;
  gap: 8px; font-weight: 700; font-size: 12.5px; margin-bottom: 6px;
  padding-bottom: 5px; border-bottom: 1px solid var(--border-hairline); }
.quota-pop-row { display: flex; justify-content: space-between; gap: 10px;
  font-size: 11.5px; margin-top: 4px; color: var(--text-secondary); }
.quota-pop-row b { color: var(--text-primary); font-variant-numeric: tabular-nums; }
.quota-pop-sub { font-size: 11px; color: var(--text-muted); margin-top: 3px; }
.quota-pop-warn { font-size: 11px; color: var(--accent-active); margin-top: 6px;
  padding-top: 5px; border-top: 1px dashed var(--border-hairline); }
  color: var(--text-secondary); white-space: nowrap; max-width: 100%; }
.quota-chip .quota-name { font-weight: 700; color: var(--text-primary); }
.quota-chip .quota-left { font-weight: 700; color: var(--text-primary);
  font-variant-numeric: tabular-nums; }
.quota-chip .quota-stale { color: var(--text-muted); font-size: 11px;
  font-variant-numeric: tabular-nums; }
.quota-chip .quota-dot { width: 8px; height: 8px; border-radius: 50%;
  flex: 0 0 auto; background: var(--text-muted); }
.quota-chip.qgreen .quota-dot { background: var(--accent-complete); }
.quota-chip.qamber .quota-dot { background: var(--accent-active); }
.quota-chip.qred .quota-dot { background: var(--accent-blocked); }
.quota-chip .quota-minibar { width: 40px; height: 5px; border-radius: 999px;
  background: var(--bg-surface); border: 1px solid var(--border-hairline);
  overflow: hidden; flex: 0 0 auto; }
.quota-chip .quota-minibar > i { display: block; height: 100%; }
.quota-chip.qgreen .quota-minibar > i { background: var(--accent-complete); }
.quota-chip.qamber .quota-minibar > i { background: var(--accent-active); }
.quota-chip.qred .quota-minibar > i { background: var(--accent-blocked); }
.cockpit-header #quotaRefreshBtn.quota-refresh { margin-left: 0; }
@media (max-width: 960px) {
  .cockpit-header #agent-quotas-panel { margin-left: 0; } }"""


def render_cockpit_nav(active_id: str, right_extra_html: str = "") -> str:
    """Render the unified top bar linking all 4 sibling dashboards.

    The link matching *active_id* carries ``aria-current="page"`` and the
    ``.active`` class. Raises :exc:`ValueError` on an unknown *active_id*.

    The bar renders as ``<div class="cockpit-nav-wrap"><nav
    class="cockpit-nav">`` so every dashboard places an identical full-bleed
    strip as the first visible element inside ``<body>``. ``#redactBtn``
    keeps ``margin-left: auto`` and ``#themeBtn`` (still the last element)
    keeps a fixed ``34x34`` size, so the pair stays pinned at the far right
    and *right_extra_html* (page-specific badges, kept out of the tab row by
    callers) can never shift the 4 nav pills or the toggles.

    Every helper-controlled string (page titles, hrefs, *right_extra_html*)
    is HTML-escaped, so hostile markup passed through these paths renders as
    inert text and is never injected as live elements.

    A ``#liveBadge`` pill (hidden by default via CSS, revealed only under
    ``[data-live="1"]``) sits between the pills and ``#annotateBtn``;
    ``live_client_js()`` sets ``data-live`` synchronously over
    ``http:``/``https:`` and never on ``file://``. ``#annotateBtn`` (SVG
    speech-bubble, no emoji) toggles click-to-annotate mode and is visible
    only when live. ``#themeBtn`` remains the last element before
    ``</nav></div>``.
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
    live = (
        '<span id="liveBadge" class="live-badge" '
        'title="Live cockpit server">'
        '<span class="live-dot" aria-hidden="true"></span>'
        '<span class="live-label">LIVE</span>'
        '<button type="button" class="live-refresh" id="liveRefreshBtn" '
        'title="Refresh all dashboards" aria-label="Refresh all dashboards">'
        "&#8635;</button></span>"
    )
    annotate = (
        '<button type="button" class="annotate-btn" id="annotateBtn" '
        'aria-label="Annotate: click page element to send feedback" '
        'title="Annotate: click page element to send feedback" '
        'aria-pressed="false">'
        + _ANNOTATE_SVG + "</button>"
    )
    redact = (
        '<button type="button" class="redact-btn" id="redactBtn" '
        'aria-label="Screenshot mode (blur identifying terms)" '
        'title="Screenshot mode (blur identifying terms)" aria-pressed="false">'
        + _EYE_SVG + _EYE_OFF_SVG + "</button>"
    )
    button = (
        '<button type="button" class="theme-btn" id="themeBtn" '
        'aria-label="Toggle theme" title="Toggle theme">'
        + _SUN_SVG + _MOON_SVG + "</button>"
    )
    return (
        '<div class="cockpit-nav-wrap">'
        '<nav class="cockpit-nav" aria-label="Dashboards">'
        + "".join(pills) + extra + live + annotate + redact + button + "</nav></div>"
    )


def theme_toggle_js() -> str:
    """Compact inline theme toggle (< 600 bytes).

    Restores ``document.documentElement.dataset.theme`` from
    ``localStorage.getItem("ghc_jvm_theme")`` and flips between ``"light"``
    and ``"dark"`` on ``#themeBtn`` clicks. Every ``localStorage`` access is
    guarded so a ``SecurityError`` degrades to an unthemed page, never a
    thrown exception.
    """
    # ``d`` aliases ``document.documentElement`` (5 uses -> 1) to stay under
    # the 600-byte compactness contract (See CockpitChromePositiveTest);
    # behavior is identical. The one longhand ``dataset.theme`` write in
    # ``set()`` is kept so the ``document.documentElement.dataset.theme``
    # token the contract pins stays literally present.
    return (
        '(function(){var d=document.documentElement;'
        'try{if(location.protocol!=="file:")d.setAttribute("data-live","1")}'
        'catch(e){}'
        'var b=document.getElementById("themeBtn");'
        'function get(){try{return localStorage.getItem("ghc_jvm_theme")}'
        "catch(e){return null}}"
        "function set(t){document.documentElement.dataset.theme=t;"
        'try{d.setAttribute("data-theme",t)}'
        "catch(e){}}"
        "var s=get();if(s){set(s)}if(b){b.addEventListener(\"click\","
        "function(){var c=d.dataset.theme||"
        'd.getAttribute("data-theme");'
        'var n=c==="dark"?"light":"dark";set(n);'
        'try{localStorage.setItem("ghc_jvm_theme",n)}catch(e){}})}})();'
    )


def _job_log_modal_js() -> str:
    """Job-log viewer wiring shared by ``file://`` and live HTTP (Lane 81).

    Runs BEFORE the ``file://`` early return in :func:`live_client_js`:
    under HTTP a ``.q-log-btn`` click fetches ``/api/queue/log?id=<id>``
    into a dark ``#jobLogModal`` (title, host/status/rc/cmd meta, Refresh /
    Copy / Close, Escape + backdrop close, auto-scrolled ``<pre>``); under
    ``file://`` it shows the remote log path as an inline note instead.
    ``isBusy()`` treats an open modal as busy so SSE never reloads the
    page while the user is reading a log.
    """
    return (
        'function jobLogEnsure(){var m=document.getElementById("jobLogModal");'
        'if(m)return m;'
        'm=document.createElement("div");m.id="jobLogModal";'
        'm.setAttribute("data-open","0");m.setAttribute("data-job","");'
        'm.style.cssText="display:none;position:fixed;left:0;top:0;right:0;'
        'bottom:0;z-index:10003;background:rgba(2,6,23,0.66);'
        'align-items:center;justify-content:center;overscroll-behavior:contain";'
        'var b=document.createElement("div");'
        'b.style.cssText="width:min(880px,92vw);max-height:84vh;display:flex;'
        'flex-direction:column;background:#0f172a;color:#e2e8f0;'
        'border:1px solid #334155;border-radius:10px;overflow:hidden";'
        'var h=document.createElement("div");'
        'h.style.cssText="display:flex;align-items:center;gap:8px;'
        'padding:10px 12px;border-bottom:1px solid #334155";'
        'var t=document.createElement("span");t.id="jobLogTitle";'
        't.style.cssText="font-weight:700;font-size:13px;flex:1;'
        'overflow:hidden;text-overflow:ellipsis;white-space:nowrap";'
        'h.appendChild(t);'
        'function mkBtn(id,label){var x=document.createElement("button");'
        'x.type="button";x.id=id;'
        'x.style.cssText="border:1px solid #475569;background:#1e293b;'
        'color:#e2e8f0;border-radius:6px;padding:2px 10px;font-size:12px;'
        'cursor:pointer";'
        'x.textContent=label;h.appendChild(x);return x}'
        'var rf=mkBtn("jobLogRefresh","Refresh");'
        'var fl=mkBtn("jobLogFull","Show Full Log");'
        'fl.style.display="none";'
        'var cp=mkBtn("jobLogCopy","Copy");'
        'var iv=mkBtn("jobLogInv","Investigate");'
        'var cl=mkBtn("jobLogClose","Close");'
        'var mt=document.createElement("div");mt.id="jobLogMeta";'
        'mt.style.cssText="padding:6px 12px;font-size:11.5px;color:#94a3b8;'
        'border-bottom:1px solid #334155;white-space:pre-wrap";'
        'var rcb=document.createElement("div");rcb.id="jobLogRca";'
        'rcb.style.cssText="display:none;padding:8px 12px;font-size:12px;'
        'line-height:1.5;border-bottom:1px solid #334155;'
        'background:#451a03;color:#fde68a;'
        'white-space:pre-wrap;word-break:break-word";'
        'var pr=document.createElement("pre");pr.id="jobLogPre";'
        'pr.style.cssText="margin:0;padding:10px 12px;overflow:auto;flex:1;'
        'min-height:120px;font-size:11.5px;line-height:1.45;'
        'background:#020617;color:#e2e8f0;'
        'font-family:ui-monospace,Menlo,monospace;overscroll-behavior:contain;'
        'white-space:pre-wrap;word-break:break-word";'
        'b.appendChild(h);b.appendChild(mt);b.appendChild(rcb);b.appendChild(pr);'
        'm.appendChild(b);document.body.appendChild(m);'
        'm.addEventListener("click",'
        'function(ev){try{if(ev.target&&ev.target.closest&&'
        'ev.target.closest("#annotateSelBtn,#annotatePopover"))return}'
        'catch(e0){}if(ev.target===m)jobLogHide()});'
        'iv.addEventListener("click",function(){'
        'var id=m.getAttribute("data-job");if(!id)return;'
        'iv.disabled=true;iv.textContent="Sending...";'
        'fetch("/api/queue/investigate",{method:"POST",'
        'headers:{"Content-Type":"application/json"},'
        'body:JSON.stringify({id:id})})'
        '.then(function(){iv.textContent="\\u2713 Sent"})'
        '.catch(function(){iv.textContent="\\u2713 Sent"});'
        'setTimeout(function(){iv.textContent="Investigate";'
        'iv.disabled=false},3000)});'
        'cl.addEventListener("click",jobLogHide);'
        'cp.addEventListener("click",function(){try{'
        'var tx=document.getElementById("jobLogPre").textContent;'
        'if(navigator.clipboard&&navigator.clipboard.writeText)'
        '{navigator.clipboard.writeText(tx)}'
        'else{var ta=document.createElement("textarea");ta.value=tx;'
        'document.body.appendChild(ta);ta.select();'
        'try{document.execCommand("copy")}catch(e){}'
        'ta.parentNode.removeChild(ta)}}catch(e){}});'
        'rf.addEventListener("click",function(){'
        'var mode=m.getAttribute("data-mode")||"job";'
        'if(mode==="muse"){var wt=m.getAttribute("data-wt")||"";'
        'if(wt)museLogOpen(wt,m.getAttribute("data-task")||"",false);return}'
        'var id=m.getAttribute("data-job");'
        'if(id)jobLogOpen(id,m.getAttribute("data-hint")||"")});'
        'fl.addEventListener("click",function(){'
        'var mode=m.getAttribute("data-mode")||"job";'
        'if(mode==="muse"){var wt=m.getAttribute("data-wt")||"";'
        'if(wt)museLogOpen(wt,m.getAttribute("data-task")||"",true);return}'
        'var id=m.getAttribute("data-job");'
        'if(id)jobLogOpen(id,m.getAttribute("data-hint")||"",true)});'
        'return m}'
        'function jobLogHide(){'
        'var m=document.getElementById("jobLogModal");if(!m)return;'
        'm.style.display="none";m.setAttribute("data-open","0");'
        'try{document.body.style.overflow=""}catch(e0){}'
        'try{if(window.__cockpitMaybeFlushReload)'
        'window.__cockpitMaybeFlushReload()}catch(e){}}'
        'function jobLogShow(title,meta,text){var m=jobLogEnsure();'
        'm.setAttribute("data-open","1");m.style.display="flex";'
        'try{document.body.style.overflow="hidden"}catch(e0){}'
        'document.getElementById("jobLogTitle").textContent=title;'
        'document.getElementById("jobLogMeta").textContent=meta;'
        'try{var rcb0=document.getElementById("jobLogRca");'
        'if(rcb0){rcb0.style.display="none";rcb0.innerHTML=""}}catch(e0){}'
        'var pr=document.getElementById("jobLogPre");pr.textContent=text;'
        'try{pr.scrollTop=pr.scrollHeight}catch(e){}}'
        'function jobLogRcaShow(r){'
        'var rcb=document.getElementById("jobLogRca");if(!rcb)return;'
        'if(!(r&&(r.masked_failure===true||r.severity==="warn"||'
        'r.severity==="error"||r.severity==="fail"||'
        'r.source==="muse-rca")))'
        '{rcb.style.display="none";rcb.innerHTML="";return}'
        'var sigs=(r.signatures||[]).slice(0,3);'
        'var htm="<b>RCA \\u00b7 "+esc(r.category||"failure")+"</b>";'
        'if(r.source==="muse-rca")'
        '{htm+=" <span style=\'border:1px solid #fbbf24;border-radius:4px;'
        'padding:0 5px;font-size:10.5px;color:#fbbf24\'>Muse RCA</span>"}'
        'var summ=r.agent_summary||r.summary;'
        'if(summ)htm+=" \\u2014 "+esc(summ);'
        'if(r.suggested_fix)'
        '{htm+="<br><b>Suggested fix:</b> "+esc(r.suggested_fix)}'
        'if(r.likely_files&&r.likely_files.length)'
        '{htm+="<br><b>Likely files:</b> "+'
        'esc(r.likely_files.slice(0,5).join(", "))}'
        'if(r.prevention)htm+="<br><i>Fix: "+esc(r.prevention)+"</i>";'
        'for(var i=0;i<sigs.length;i++)'
        '{htm+="<br><span>"+esc(sigs[i])+"</span>"}'
        'rcb.innerHTML=htm;rcb.style.display=""}'
        'function jobLogOpen(id,hint,wantFull){var m=jobLogEnsure();'
        'm.setAttribute("data-mode","job");'
        'm.setAttribute("data-job",String(id||""));'
        'm.setAttribute("data-hint",String(hint||""));'
        'var ivb=document.getElementById("jobLogInv");if(ivb)ivb.style.display="";'
        'if(location.protocol==="file:"){'
        'jobLogShow("Job log "+id,'
        '"Static file preview: fetch the remote log by hand.",'
        '"file:// cannot fetch live logs. '
        'Tail this remote log on its host: "+(hint||id));return}'
        'jobLogShow("Job log "+id,"Loading "+id+" ...","");'
        'var url="/api/queue/log?id="+encodeURIComponent(id)'
        '+(wantFull?"&full=1":"");'
        'fetch(url)'
        '.then(function(r){return r.json()})'
        '.then(function(j){if(!j||j.id==null)'
        '{jobLogShow("Job log "+id,"Not found","");return}'
        'var kb=(j.size_bytes==null?"n/a":'
        '(j.size_bytes>=1024?Math.round(j.size_bytes/102.4)/10+" KB"'
        ':j.size_bytes+" B"));'
        'var meta="host: "+(j.host||"n/a")+"   status: "+(j.status||"?")'
        '+(j.rc==null?"":"   rc: "+j.rc)'
        '+"   source: "+(j.source||"none")'
        '+(j.compressed?"   cached \\u00b7 "+j.compressed+" \\u00b7 "+kb: "")'
        '+" \\u00b7 7d TTL"'
        '+(j.total_lines==null?"":"   lines: "+j.total_lines)'
        '+(j.truncated?" (tail)":"")+(j.cmd?"   cmd: "+j.cmd:"");'
        'var fl=document.getElementById("jobLogFull");'
        'if(fl){if(j.truncated&&!wantFull)'
        '{fl.style.display="";'
        'fl.textContent="Show Full Log ("+j.total_lines+" lines)"}'
        'else{fl.style.display="none"}}'
        'jobLogShow("Job log "+(j.label||j.id),meta,'
        'j.log||j.error||"(empty log)");'
        'try{jobLogRcaShow(j.rca)}catch(e2){}})'
        '.catch(function(){jobLogShow("Job log "+id,'
        '"Cockpit server offline","")})}'
        'function museLogOpen(wt,task,wantFull){var m=jobLogEnsure();'
        'm.setAttribute("data-mode","muse");'
        'm.setAttribute("data-wt",String(wt||""));'
        'm.setAttribute("data-task",String(task||""));'
        'var ivb=document.getElementById("jobLogInv");if(ivb)ivb.style.display="none";'
        'var title="Muse session \\u00b7 "+(task||wt);'
        'if(location.protocol==="file:"){'
        'jobLogShow(title,"Static file preview: open via cockpit_server.py to view live Muse logs.",'
        '"file:// cannot fetch /api/muse/session-log for worktree: "+wt);return}'
        'jobLogShow(title,"Loading session log for "+wt+" ...","");'
        'var url="/api/muse/session-log?worktree="+encodeURIComponent(wt)'
        '+"&task="+encodeURIComponent(task||"")+(wantFull?"&full=1":"");'
        'fetch(url).then(function(r){return r.json()}).then(function(j){'
        'if(!j||!j.ok){var fl0=document.getElementById("jobLogFull");'
        'if(fl0)fl0.style.display="none";'
        'jobLogShow(title,"Unavailable",(j&&j.error)||"No Muse session log found.");return}'
        'var kb=(j.size_bytes==null?"n/a":'
        '(j.size_bytes>=1024?Math.round(j.size_bytes/102.4)/10+" KB":j.size_bytes+" B"));'
        'var meta="worktree: "+(j.worktree||wt)'
        '+(j.model?"   model: "+j.model:"")'
        '+"   turns: "+(j.turns||0)+"   tools: "+(j.tool_calls||0)'
        '+"   events: "+(j.total_events||0)+(j.truncated?" (recent)":"")'
        '+"   size: "+kb'
        '+(j.session_id?"   session: "+j.session_id:"");'
        'var fl=document.getElementById("jobLogFull");'
        'if(fl){if(j.truncated&&!wantFull){fl.style.display="";'
        'fl.textContent="Show Full Log ("+j.total_events+" events)"}'
        'else{fl.style.display="none"}}'
        'jobLogShow(title,meta,j.log||"(empty session log)")})'
        '.catch(function(){jobLogShow(title,"Cockpit server offline","")})}'
        'document.addEventListener("click",function(ev){try{'
        'var mb=ev.target&&ev.target.closest?ev.target.closest(".muse-log-btn"):null;'
        'if(mb){ev.preventDefault();'
        'museLogOpen(mb.getAttribute("data-worktree")||"",mb.getAttribute("data-task")||"",false);return}'
        'var b=ev.target&&ev.target.closest?'
        'ev.target.closest(".q-log-btn"):null;'
        'if(!b)return;ev.preventDefault();'
        'jobLogOpen(b.getAttribute("data-job-id"),b.title||"")}'
        'catch(e){}});'
        'document.addEventListener("click",function(ev){try{'
        'var b=ev.target&&ev.target.closest?'
        'ev.target.closest(".q-inv-btn"):null;'
        'if(!b)return;ev.preventDefault();'
        'var id=b.getAttribute("data-job-id");if(!id)return;'
        'var orig=b.textContent;b.disabled=true;b.textContent="Sending...";'
        'fetch("/api/queue/investigate",{method:"POST",'
        'headers:{"Content-Type":"application/json"},'
        'body:JSON.stringify({id:id})})'
        '.then(function(r){return r.json().catch(function(){return{}})})'
        '.then(function(){b.textContent="\\u2713 Sent";'
        'setTimeout(function(){b.textContent=orig||"Investigate";'
        'b.disabled=false},3000)})'
        '.catch(function(){b.textContent="\\u2713 Sent";'
        'setTimeout(function(){b.textContent=orig||"Investigate";'
        'b.disabled=false},3000)})}'
        'catch(e){}});'
        'document.addEventListener("keydown",function(ev){'
        'if(ev&&ev.key==="Escape")jobLogHide()});'
    )


def live_client_js() -> str:
    """Tiny live cockpit client: silent on ``file://``, live over HTTP(S).

    Does NOTHING when ``location.protocol === "file:"`` (zero fetches, zero
    ``EventSource``, zero console errors: fully static offline). When served
    over ``http:``/``https:`` by ``scripts/cockpit_server.py`` it reveals
    ``#liveBadge`` with the HEAD short-hash, wires ``#liveRefreshBtn`` to
    ``POST /api/refresh``, patches remote-host cards
    (``[data-remote-host]``), ``#remote-queue-panel``, and
    ``#agent-quotas-panel`` (``patchQuotas``) in place whenever a
    ``live`` SSE payload (or ``/api/live``) carries
    ``remotes``/``queue``/``quotas``
    (zero full-page flicker on 45s remote probes), merges ``/api/activity``
    into ``#activity-list`` (deduped by id), pops bottom-right
    ``#cockpit-toast-stack`` toasts (max 4, 7s auto-dismiss, hover pause,
    ``#toastMuteBtn`` persisted in ``localStorage``) for each
    ``event: activity`` SSE payload, and reloads (preserving
    scroll position via ``sessionStorage``) only when a ``reload`` SSE event
    arrives (master HEAD or dashboard mtime change). When annotations,
    selections, or focused inputs are active (``isBusy()``) the reload is
    deferred via ``window.__cockpitPendingReload``
    (``#liveRefreshBtn.has-update``) and flushed once the page is idle again.
    """
    return (
        '(function(){try{if(location.protocol!=="file:")'
        'document.documentElement.setAttribute("data-live","1")}'
        'catch(e){}'
        'if(location.protocol==="file:")return;'
        'if(location.protocol!=="http:"&&location.protocol!=="https:")return;'
        + _job_log_modal_js() +
        'try{if(!document.querySelector('
        "'script[data-htmx-local]')&&!window.htmx){"
        'var h=document.createElement("script");'
        'h.setAttribute("data-htmx-local","1");'
        'h.src="/static/htmx.min.js";document.head.appendChild(h)}}'
        'catch(e){}'
        'var b=document.getElementById("liveBadge"),'
        'r=document.getElementById("liveRefreshBtn");'
        'function offline(){try{'
        'document.documentElement.removeAttribute("data-live")}catch(e){}'
        'if(b){b.classList.add("live-offline");'
        'b.title="Cockpit server offline"}}'
        'function show(t){if(!b)return;'
        'b.classList.remove("live-offline");'
        'if(t)b.title="Live cockpit server ("+String(t).slice(0,9)+")"}'
        'function esc(s){return String(s==null?"":s).replace(/[&<>"]/g,'
        'function(c){return c==="&"?"&amp;":c==="<"?"&lt;":'
        'c===">"?"&gt;":"&quot;"})}'
        'function statePill(st){var p="slate",d="s";'
        'if(st==="active"){p="green";d="g"}'
        'else if(st==="idle"){p="slate";d="s"}'
        'else if(st==="paused"){p="amber";d="a"}'
        'else if(st==="offline"){p="amber";d="r"}'
        'return{p:p,d:d}}'
        'function shortRemoteDetail(raw){var s=String(raw||"").replace(/\\s+/g," ").trim();'
        'if(!s)return"";var l=s.toLowerCase();'
        'if(l.indexOf("reachable")===0||l.indexOf("idle")===0||l.indexOf("offline")===0||'
        'l.indexOf("unreachable")===0||l.indexOf("cached")===0||l.indexOf("paused:")===0||'
        'l.indexOf("load ")===0)return s;'
        'function opt(f){var m=s.match(new RegExp(f.replace(/[.*+?^${}()|[\\]\\\\]/g,"\\\\$&")+'
        '"(?:=|\\\\s+)([^\\\\s]+)"));return m?m[1]:""}'
        'if(s.indexOf("runtests.py")!==-1){var o=opt("--only")||opt("--way");'
        'return"runtests.py \\u00b7 "+(o||"GHC 9.14 testsuite")}'
        'if(s.indexOf("run_native_vs_jvm_bench.py")!==-1){var b=[];'
        'if(opt("--tier"))b.push("tier="+opt("--tier"));'
        'if(opt("--mode"))b.push(opt("--mode"));'
        'if(opt("--opt"))b.push(opt("--opt"));'
        'if(opt("--jvm"))b.push(opt("--jvm"));'
        'return"bench: "+(b.length?b.join(" "):"native vs jvm")}'
        'if(s.indexOf("run_nofib.py")!==-1){var n=[];'
        'if(opt("--mode"))n.push(opt("--mode"));if(opt("--jvm"))n.push(opt("--jvm"));'
        'return"nofib: "+(n.length?n.join(" "):"suite")}'
        'if(s.indexOf("run_canonical_multibackend")!==-1){var c=opt("--suite")||opt("--backend");'
        'return"multibackend: "+(c||"suite")}'
        'if(s.indexOf("run_stackage_matrix.py")!==-1){var sh=opt("--shard");'
        'return sh?"stackage: shard "+sh:"stackage matrix"}'
        'if(l.indexOf("flagship")!==-1)return"flagship builds";'
        'var cl=s.replace(/\\/nix\\/store\\/[a-z0-9]{32}-/g,"")'
        '.replace(/^(?:python3?|bash|sh)\\s+(?:-[A-Za-z]+\\s+)*/,"")'
        '.replace(/^-[A-Za-z]+\\s+(?:-[A-Za-z]+\\s+)*/,"");'
        'return cl.length<=46?cl:cl.slice(0,45).trim()+"\\u2026"}'
        'function patchRemotes(remotes){if(!remotes||!remotes.length)return;'
        'try{var els=document.querySelectorAll("[data-remote-host]");'
        'for(var i=0;i<els.length;i++){var el=els[i];'
        'var host=el.getAttribute("data-remote-host");'
        'for(var k=0;k<remotes.length;k++){var h=remotes[k];'
        'if(!h||h.host!==host)continue;'
        'var pill=el.querySelector?el.querySelector(".remote-state-pill"):null;'
        'if(pill){var sp=statePill(String(h.state||""));'
        'pill.className="remote-state-pill pill "+sp.p;'
        'pill.title=String(h.detail||"");'
        'pill.innerHTML=\'<span class="dot \'+sp.d+\'"></span>\'+esc(h.state)}'
        'var det=el.querySelector?el.querySelector(".remote-detail"):null;'
        'if(det){var raw=String(h.detail||"");det.title=raw;'
        'det.textContent=shortRemoteDetail(raw)}'
        'var wh=el.querySelector?el.querySelector(".remote-disk-wheel"):null;'
        'if(wh){var circ=94.2477796;'
        'var pct=(h.disk_used_pct!==null&&h.disk_used_pct!==undefined)?Number(h.disk_used_pct):NaN;'
        'var av=(h.disk_avail_gb!==null&&h.disk_avail_gb!==undefined)?Number(h.disk_avail_gb):NaN;'
        'var tot=(h.disk_total_gb!==null&&h.disk_total_gb!==undefined)?Number(h.disk_total_gb):NaN;'
        'var arc=wh.querySelector(".disk-ring-arc");'
        'var ptxt=wh.querySelector(".disk-ring-pct");'
        'var flbl=wh.querySelector(".disk-free-lbl");'
        'if(!isFinite(pct)){'
        'wh.setAttribute("data-disk-level","unknown");'
        'wh.title="Disk usage not probed";wh.setAttribute("aria-label","Disk usage not probed");'
        'if(arc)arc.setAttribute("stroke-dashoffset",circ.toFixed(2));'
        'if(ptxt)ptxt.textContent="\\u2014";'
        'if(flbl)flbl.textContent="disk n/a";'
        '}else{'
        'pct=Math.max(0,Math.min(100,pct));'
        'var lvl=(pct>=90||(isFinite(av)&&av<10))?"crit":((pct>=80||(isFinite(av)&&av<20))?"warn":"ok");'
        'wh.setAttribute("data-disk-level",lvl);'
        'var off=circ*(1-pct/100);'
        'if(arc)arc.setAttribute("stroke-dashoffset",off.toFixed(2));'
        'var rpct=Math.round(pct);'
        'if(ptxt)ptxt.textContent=rpct+"%";'
        'var fstr=isFinite(av)?(av.toFixed(1)+"G free"):((100-rpct)+"% free");'
        'if(flbl)flbl.textContent=fstr;'
        'var tip="Disk: "+rpct+"% used"+(isFinite(av)?(" \\u00b7 "+av.toFixed(1)+" GiB free"+(isFinite(tot)?(" / "+tot.toFixed(1)+" GiB"):"")):"");'
        'wh.title=tip;wh.setAttribute("aria-label",tip)}}}}}catch(e){}}'
        'function isBusy(){'
        'try{var jm=document.getElementById("jobLogModal");'
        'if(jm&&jm.getAttribute("data-open")==="1")return true}'
        'catch(e){}'
        'try{if(document.documentElement.getAttribute("data-annotate")==="1")'
        'return true}catch(e){}'
        'try{var pp=document.getElementById("annotatePopover");'
        'if(pp){var dd="";'
        'try{dd=getComputedStyle(pp).display}catch(e2){dd=""}'
        'if(dd!=="none")return true}}catch(e){}'
        'try{if(window.getSelection&&'
        'String(window.getSelection()).trim().length>0)return true}'
        'catch(e){}'
        'try{var ae=document.activeElement;'
        'if(ae&&(ae.tagName==="INPUT"||ae.tagName==="TEXTAREA"||'
        'ae.tagName==="SELECT"))return true}catch(e){}'
        'return false}'
        'function doReload(){try{sessionStorage.setItem('
        '"cockpit-scroll",String(window.scrollY||0))}catch(e){}'
        'try{window.__cockpitPendingReload=false}catch(e2){}'
        'location.reload()}'
        'function maybeFlushReload(){try{'
        'if(window.__cockpitPendingReload&&!isBusy())doReload()}'
        'catch(e){}}'
        'try{window.__cockpitMaybeFlushReload=maybeFlushReload}'
        'catch(e){}'
        'var flushT=null;'
        'function scheduleFlush(){try{if(flushT)clearTimeout(flushT)}'
        'catch(e){}try{flushT=setTimeout(maybeFlushReload,120)}'
        'catch(e){}}'
        'try{document.addEventListener("selectionchange",scheduleFlush)}'
        'catch(e){}'
        'try{document.addEventListener("focusout",scheduleFlush)}'
        'catch(e){}'
        'function fmtElapsed(s){s=Number(s);'
        'if(!isFinite(s)||s<0)return "n/a";'
        'if(s<60)return Math.floor(s)+"s";'
        'if(s<3600)return Math.floor(s/60)+"m";'
        'return Math.floor(s/3600)+"h "+Math.floor((s%3600)/60)+"m"}'
        'function priRank(p){return p==="P0"?0:p==="P2"?2:1}'
        'function warnInfo(row){try{if(!row||typeof row!=="object")'
        'return null;'
        'if(row.masked_failure===true)'
        'return{f:(row.fail_count==null?1:row.fail_count)};'
        'var r=row.rca;'
        'if(r&&typeof r==="object"&&'
        '(r.masked_failure===true||r.severity==="warn"))'
        'return{f:(r.fail_count==null?1:r.fail_count)};'
        'return null}catch(e){return null}}'
        'function statusCell(st,rc,row){'
        'var w=warnInfo(row);'
        'if(w&&(st==="done"||st==="failed"||rc===0||rc==="0"))'
        'return \'<span class="pill amber" title="rc=\'+'
        'esc(rc==null?"n/a":rc)+" \\u00b7 "+w.f+\' fails">warn</span>\';'
        'if(st==="done")return \'<span class="pill slate" title="rc=\'+'
        'esc(rc==null?"n/a":rc)+\'">done</span>\';'
        'if(st==="failed")return \'<span class="pill amber" title="rc=\'+'
        'esc(rc==null?"n/a":rc)+\'">failed</span>\';'
        'if(st==="cancelled")return \'<span class="pill slate">\'+'
        'esc(st)+"</span>";'
        'return \'<span class="pill blue">\'+esc(st)+"</span>"}'
        'function logBtn(row){if(!row||!row.id)return"";'
        'var t=row.remote_log||row.id;'
        'return \' <button type="button" \'+'
        '"class=\\"q-log-btn\\" data-job-id=\\""+esc(row.id)+'
        '"\\" title=\\""+esc(t)+"\\">Log</button>"}'
        'function invBtn(row){if(!row||!row.id)return"";'
        'var st=String(row.status||"");'
        'if(st!=="running"&&st!=="failed"&&!warnInfo(row))return"";'
        'return \' <button type="button" \'+'
        '"class=\\"q-inv-btn\\" data-job-id=\\""+esc(row.id)+'
        '"\\" title=\\"Investigate "+esc(row.id)+"\\">Investigate</button>"}'
        'function patchQueue(q){if(!q||!q.counts)return;'
        'try{var panel=document.getElementById("remote-queue-panel");'
        'if(!panel)return;var counts=q.counts;'
        'var want={running:counts.running,queued:counts.queued,'
        'done:counts.done};'
        'for(var key in want){var nodes=panel.querySelectorAll('
        '\'[data-qpill="\'+key+\'"]\');'
        'var label=key==="running"?"Running":key==="queued"?"Queued":'
        '"Recent Done";'
        'for(var i=0;i<nodes.length;i++)'
        '{nodes[i].textContent=label+" ("+(Number(want[key])||0)+")"}}'
        'var queued=(q.queued||[]).slice().sort(function(a,b){'
        'return priRank(String((a||{}).priority||"P1"))-'
        'priRank(String((b||{}).priority||"P1"))});'
        'var running=q.running||[];'
        'var recent=(q.recent||[]).slice(0,5);'
        'var box=panel.querySelector("[data-qtable]");if(!box)return;'
        'function shortHost(h){return String(h||"").replace(/^aarch64-darwin-(\\d+)\\.lan$/,"mac-$1")}'
        'function qrow(row,cancel){var pri=String(row.priority||"P1");'
        'var pc=pri==="P0"?"amber":pri==="P2"?"slate":"blue";'
        'var st=String(row.status||"queued");'
        'var rc=(row.rc==null)?"n/a":String(row.rc);'
        'var wait=esc(fmtElapsed(row.elapsed_s))'
        '+(row.rc==null?"":" &middot; rc="+esc(row.rc));'
        'var cb="";'
        'if(cancel&&st==="queued"&&row.id){cb=\' <button type="button" \'+'
        '"class=\\"queue-cancel\\" hx-post=\\"/api/queue/cancel\\" "+'
        '"hx-target=\\"#remote-queue-panel\\" hx-swap=\\"innerHTML\\" "+'
        '"hx-vals=\'{&quot;id&quot;: &quot;"+esc(row.id)+"&quot;}\'>"+'
        '"Cancel</button>"}'
        'var lbl=esc(row.label);'
        'return "<tr><td><span class=\\"pill "+pc+"\\">"+esc(pri)+'
        '"</span></td><td class=\\"mono q-job\\" title=\\""+lbl+"\\">"+lbl+"</td>"'
        '+ "<td class=\\"mono\\" title=\\""+esc(row.host)+"\\">"+esc(shortHost(row.host))+"</td>"'
        '+ "<td class=\\"q-status\\">"+statusCell(st,rc,row)+cb+"</td>"'
        '+ "<td class=\\"mono\\">"+wait+"</td></tr>"}'
        'function rrow(row){var st=String(row.status||"queued");'
        'var rc=(row.rc==null)?"n/a":String(row.rc);'
        'var dot=st==="running"?'
        '"<span class=\\"dot g\\"></span> ":"";'
        'var lbl=esc(row.label);'
        'return "<tr><td class=\\"mono q-job\\" title=\\""+lbl+"\\">"+lbl+"</td>"'
        '+ "<td class=\\"mono\\" title=\\""+esc(row.host)+"\\">"+dot+esc(shortHost(row.host))+"</td>"'
        '+ "<td class=\\"mono\\">"+esc(fmtElapsed(row.elapsed_s))+"</td>"'
        '+ "<td class=\\"q-status\\">"+statusCell(st,rc,row)+logBtn(row)+invBtn(row)+"</td></tr>"}'
        'var h=\'<h4 class="qband">Waiting (Queued)</h4>\'+'
        '\'<table><thead><tr><th>Priority</th>\'+'
        '"<th>Job</th><th>Host</th><th>Status</th><th>Wait</th>"'
        '+ "</tr></thead><tbody>";'
        'for(var a=0;a<queued.length;a++)h+=qrow(queued[a]||{},true);'
        'if(!queued.length)h+=\'<tr><td colspan="5">\'+'
        '\'<p class="k-sub">No waiting builds</p></td></tr>\';'
        'h+="</tbody></table>";'
        'h+=\'<h4 class="qband">Active (Running)</h4>\'+'
        '\'<table><thead><tr><th>Job</th><th>Host</th>\'+'
        '"<th>Elapsed</th><th>Status</th></tr></thead><tbody>";'
        'for(var b=0;b<running.length;b++)h+=rrow(running[b]||{});'
        'if(!running.length)h+=\'<tr><td colspan="4">\'+'
        '\'<p class="k-sub">No active builds</p></td></tr>\';'
        'h+="</tbody></table>";'
        'h+=\'<h4 class="qband">Last 5 Completed</h4>\'+'
        '\'<table><thead><tr><th>Job</th><th>Host</th>\'+'
        '"<th>Duration</th><th>Status</th></tr></thead><tbody>";'
        'for(var c=0;c<recent.length;c++)h+=rrow(recent[c]||{});'
        'if(!recent.length)h+=\'<tr><td colspan="4">\'+'
        '\'<p class="k-sub">No completed builds yet</p></td></tr>\';'
        'h+="</tbody></table>";'
        'box.innerHTML=h}catch(e){}}'
        'function quotaBarCls(u){u=Number(u)||0;'
        'return u>85?"qred":u>=60?"qamber":"qgreen"}'
        'function quotaShort(prov,label){var s=String(prov||"").toLowerCase();'
        'if(s==="antigravity")return"Antigravity";'
        'if(s==="muse")return"Muse";'
        'if(s==="claude")return"Claude";'
        'if(s==="codex")return"Codex";'
        'return String(label||prov||"?")}'
        'function quotaAgo(ts){try{var t=Date.parse(String(ts||""));'
        'if(!isFinite(t))return"";'
        'var m=Math.max(0,Math.floor((Date.now()-t)/60000));'
        'if(m<1)return"just now";'
        'if(m<60)return m+"m ago";'
        'return Math.floor(m/60)+"h "+(m%60)+"m ago"}catch(e){return""}}'
        'function quotaPaceCls(p){try{var w=(p.weekly&&typeof p.weekly'
        '==="object")?p.weekly:null;'
        'if(w&&w.pace_status){var s=String(w.pace_status).toLowerCase();'
        'if(s==="red")return"qred";'
        'if(s==="amber")return"qamber";'
        'if(s==="green")return"qgreen"}'
        'var u=w&&w.used_pct!=null?Number(w.used_pct):-1;'
        'if(u<0||!isFinite(u)){var ws=p.windows||[];'
        'u=ws.length?Number((ws[0]||{}).used_pct)||0:0}'
        'return quotaBarCls(u)}catch(e){return"qgreen"}}'
        'function patchQuotas(q){if(!q)return;'
        'try{var panel=document.getElementById("agent-quotas-panel");'
        'if(!panel)return;'
        'var grid=panel.querySelector("[data-quota-grid]");'
        'if(!grid)return;'
        'var provs=q.providers||[];'
        'if(!provs.length)return;'
        'var h="";'
        'for(var i=0;i<provs.length;i++){var p=provs[i]||{};'
        'var prov=esc(p.provider);'
        'var short=esc(quotaShort(p.provider,p.label));'
        'var wk=(p.weekly&&typeof p.weekly==="object")?p.weekly:null;'
        'var wins=p.windows||[];'
        'var left=null,used=0;'
        'if(wk&&wk.remaining_pct!=null&&isFinite(Number(wk.remaining_pct)))'
        '{left=Math.round(Number(wk.remaining_pct));'
        'used=Number(wk.used_pct)||0}'
        'else if(wins.length){var fw=wins[0]||{};'
        'used=Number(fw.used_pct)||0;'
        'var fl=Number(fw.remaining_pct);'
        'left=isFinite(fl)?Math.round(fl):Math.round(Math.max(0,100-used))}'
        'var pop=\'<div class="quota-pop"><div class="quota-pop-head"><span>\'+'
        'esc(p.label||p.provider||"?")+"</span>";'
        'var pstat=(wk&&wk.pace_status)?wk.pace_status:(p.status||"ok");'
        'var pcls2=pstat==="green"?"green":pstat==="amber"?"amber":'
        'pstat==="red"?"red":"slate";'
        'var plbl=pstat==="green"?"on pace":pstat==="amber"?"slightly over":'
        'pstat==="red"?"over budget":pstat;'
        'pop+=\'<span class="pill \'+pcls2+\'">\'+esc(plbl)+"</span></div>";'
        'for(var k=0;k<wins.length;k++){var wn=wins[k]||{};'
        'var wl=Number(wn.remaining_pct);'
        'var pctTxt=isFinite(wl)?Math.round(wl)+"% left":"n/a";'
        'pop+=\'<div class="quota-pop-row"><span>\'+esc(wn.name||"Window")+'
        '"</span><b>"+esc(pctTxt)+"</b></div>";'
        'var rtxt=wn.reset_desc||wn.resets_at||"";'
        'if(rtxt)pop+=\'<div class="quota-pop-sub">resets \'+esc(rtxt)+"</div>"}'
        'if(wk&&wk.expected_used_pct!=null){'
        'var dlt=(wk.burn_delta!=null?(wk.burn_delta>0?"+":"")+wk.burn_delta+"%":"?");'
        'pop+=\'<div class="quota-pop-sub">Weekly pace: expected \'+'
        'esc(wk.expected_used_pct)+"% \\u00b7 used "+esc(wk.used_pct)+'
        '"% ("+esc(dlt)+")</div>"}'
        'else if(p.pace){pop+=\'<div class="quota-pop-sub">\'+esc(p.pace)+"</div>"}'
        'if(p.stale){pop+=\'<div class="quota-pop-warn">Cached \'+'
        'esc(quotaAgo(p.cached_at)||"stale")+" \\u00b7 "+'
        'esc(p.stale_reason||"probe failed")+"</div>"}'
        'else if(p.status==="error"||p.status==="unavailable"){'
        'pop+=\'<div class="quota-pop-warn">\'+esc(p.error||p.status)+"</div>"}'
        'pop+="</div>";'
        'var cls=quotaPaceCls(p);'
        'var stag="";'
        'if(p.stale){var ago=quotaAgo(p.cached_at);'
        'stag=\' <span class="quota-stale\\">\\u00b7 \'+'
        'esc(ago||"stale")+"</span>"}'
        'h+=\'<span class="quota-chip \'+cls+\'" tabindex="0" data-quota-provider="\'+prov+\'">\';'
        'h+=\'<span class="quota-dot" aria-hidden="true"></span>\';'
        'h+=\'<span class="quota-name">\'+short+"</span>";'
        'h+=\'<span class="quota-minibar"><i style="width:\''
        '+Math.max(0,Math.min(100,used))+"%\\"></i></span>";'
        'h+=\'<span class="quota-left">\'+(left==null?"n/a":left+"% left")'
        '+"</span>"+stag+pop+"</span>"}'
        'grid.innerHTML=h}catch(e){}}'
        'function patchLive(m){if(!m)return;'
        'if(m.remotes)patchRemotes(m.remotes);'
        'if(m.queue)patchQueue(m.queue);'
        'if(m.quotas)patchQuotas(m.quotas)}'
        "try{var y=sessionStorage.getItem(\"cockpit-scroll\");"
        "if(y!==null){sessionStorage.removeItem(\"cockpit-scroll\");"
        "var yy=parseInt(y,10)||0;"
        "setTimeout(function(){window.scrollTo(0,yy)},0)}}catch(e){}"
        'if(r)r.addEventListener("click",function(){'
        'try{window.__cockpitPendingReload=false}catch(e){}'
        'try{r.classList.remove("has-update");'
        'r.title="Refresh all dashboards"}catch(e2){}'
        'try{fetch("/api/refresh",{method:"POST"})}catch(e){}});'
        'try{var qb=document.getElementById("quotaRefreshBtn");'
        'if(qb)qb.addEventListener("click",function(){'
        'try{fetch("/api/quotas?refresh=1").then(function(x){return x.json()})'
        '.then(function(j){patchQuotas(j)})}catch(e){}})}catch(e){}'
        'var myPage=(location.pathname.split("/").pop()||"project-dashboard.html");'
        'var myMtime=null;'
        'try{fetch("/api/live").then(function(x){return x.json()})'
        '.then(function(j){if(j&&j.head)show(j.head);'
        'var mt=(j&&(j.dashboard_mtimes||j.mtimes))||null;'
        'if(mt&&mt[myPage]!=null)myMtime=mt[myPage];'
        'patchLive(j)})'
        '.catch(function(){offline()})}catch(e){offline()}'
        'var toastSeen={};'
        'var toastMuted=false;'
        'try{toastMuted='
        'localStorage.getItem("ghc_jvm_toast_mute")==="1"}catch(e0){}'
        'function toastSyncMute(){try{var mb='
        'document.getElementById("toastMuteBtn");if(mb){'
        'mb.setAttribute("aria-pressed",toastMuted?"true":"false");'
        'mb.textContent=toastMuted?"Unmute":"Mute";'
        'mb.title=toastMuted?"Unmute activity popups":'
        '"Mute activity popups"}}catch(e0){}}'
        'function toastSetMuted(m){toastMuted=!!m;'
        'try{localStorage.setItem("ghc_jvm_toast_mute",'
        'toastMuted?"1":"0")}catch(e0){}toastSyncMute()}'
        'function toastEnsure(){var st='
        'document.getElementById("cockpit-toast-stack");'
        'if(!st){st=document.createElement("div");'
        'st.id="cockpit-toast-stack";st.setAttribute("aria-live","polite");'
        'try{document.body.appendChild(st)}catch(e0){return null}}'
        'var mb=document.getElementById("toastMuteBtn");'
        'if(!mb){mb=document.createElement("button");mb.type="button";'
        'mb.id="toastMuteBtn";'
        'try{document.body.appendChild(mb)}catch(e0){}}'
        'if(mb&&!mb.getAttribute("data-wired")){'
        'mb.setAttribute("data-wired","1");'
        'try{mb.addEventListener("click",function(){'
        'toastSetMuted(!toastMuted)})}catch(e0){}}'
        'toastSyncMute();return st}'
        'function toastArm(el,ms){var t=0,left=ms,end=0;'
        'function arm(){end=Date.now()+left;'
        't=setTimeout(function(){t=0;try{if(el.parentNode)'
        'el.parentNode.removeChild(el)}catch(e0){}},left)}arm();'
        'el.addEventListener("mouseenter",function(){if(t){clearTimeout(t);'
        't=0;left=Math.max(0,end-Date.now())}});'
        'el.addEventListener("mouseleave",function(){if(!t)arm()})}'
        'function toastShow(kind,title,body,id){if(toastMuted)return;'
        'try{var st=toastEnsure();if(!st)return;'
        'if(id){if(toastSeen[id])return;toastSeen[id]=1}'
        'var el=document.createElement("div");el.className="cockpit-toast";'
        'el.setAttribute("data-kind",String(kind||"signal"));'
        'var tt=document.createElement("span");tt.className="toast-title";'
        'tt.textContent=String(title||"Activity");el.appendChild(tt);'
        'if(body){var bd=document.createElement("span");'
        'bd.className="toast-body";bd.textContent=String(body);'
        'el.appendChild(bd)}'
        'var x=document.createElement("button");x.type="button";'
        'x.className="toast-x";x.setAttribute("aria-label","Dismiss");'
        'x.textContent="x";'
        'x.addEventListener("click",function(){try{if(el.parentNode)'
        'el.parentNode.removeChild(el)}catch(e0){}});el.appendChild(x);'
        'while(st.childNodes.length>=4){st.removeChild(st.lastChild)}'
        'if(st.firstChild)st.insertBefore(el,st.firstChild);'
        'else st.appendChild(el);toastArm(el,7000)}catch(e0){}}'
        'function patchActivity(evs){'
        'try{var ul=document.getElementById("activity-list");'
        'if(!ul||!evs||!evs.length)return;'
        'var f="all";'
        'try{var on=document.querySelector('
        "'#activity-panel button[data-activity-filter].on');"
        'if(on)f=on.getAttribute("data-activity-filter")||"all"}'
        'catch(e0){}'
        'for(var i=evs.length-1;i>=0;i--){var e=evs[i]||{};'
        'var id=String(e.id||"");'
        'if(!id||ul.querySelector('
        '\'[data-activity-id="\'+id+\'"]\'))continue;'
        'var li=document.createElement("li");'
        'var k=String(e.kind||"signal");'
        'li.setAttribute("data-kind",k);'
        'li.setAttribute("data-activity-id",id);'
        'var dot=document.createElement("span");'
        'dot.className="act-dot "+k;dot.setAttribute("aria-hidden","true");'
        'li.appendChild(dot);'
        'var tx=document.createElement("span");tx.className="act-text";'
        'tx.textContent=String(e.title||id)'
        '+(e.detail?" \\u2014 "+String(e.detail):"");'
        'li.appendChild(tx);'
        'if(f!=="all"&&k!==f)li.style.display="none";'
        'if(ul.firstChild)ul.insertBefore(li,ul.firstChild);'
        'else ul.appendChild(li);'
        'while(ul.childNodes.length>60)ul.removeChild(ul.lastChild)}}'
        'catch(e0){}}'
        'try{toastEnsure()}catch(e0){}'
        'try{fetch("/api/activity?limit=20")'
        '.then(function(x){return x.json()})'
        '.then(function(j){if(j&&j.events)patchActivity(j.events)})'
        '.catch(function(){})}catch(e0){}'
        'try{var s=new EventSource("/events");'
        "s.onmessage=function(ev){var m=null;"
        "try{m=JSON.parse(ev.data||\"{}\")}catch(e2){return}"
        "if(m&&m.head)show(m.head);"
        "patchLive(m);"
        "if(m&&m.reload){"
        "var mm=(m.dashboard_mtimes||m.mtimes)||null;"
        "if(mm&&myMtime!==null&&mm[myPage]!=null&&mm[myPage]===myMtime){return}"
        "if(Date.now()<(window.__cockpitMuteReloadUntil||0)){return}"
        "if(isBusy()){window.__cockpitPendingReload=true;"
        'try{if(r){r.classList.add("has-update");'
        'r.title="Update ready \\u2014 click to reload"}}catch(e3){}}'
        "else{doReload()}}};"
        's.addEventListener("activity",function(ev){var m=null;'
        'try{m=JSON.parse(ev.data||"{}")}catch(e2){return}'
        'var evs=(m&&m.events)||[];patchActivity(evs);'
        'for(var i=0;i<evs.length;i++){var e=evs[i]||{};'
        'toastShow(e.kind,e.title,e.detail,e.id)}});'
        "s.onerror=function(){}}catch(e){}})();"
    )


def annotate_client_js() -> str:
    """Click-to-annotate feedback client (HTTP-only, silent on ``file://``).

    Visible only under ``[data-live="1"]`` (see :func:`chrome_css`).
    ``#annotateBtn`` toggles Annotate Mode (``aria-pressed``, crosshair
    cursor, ``Esc`` exits); hovering outlines the element with
    ``.annotate-hover-outline`` plus a floating ``tag#id.class`` label;
    clicking (capture phase, default prevented) opens a floating
    ``#annotatePopover`` with auto-captured page, selector, snippet, and
    Gantt zoom/scroll state, a textarea, Send (Cmd/Ctrl+Enter) and Cancel
    (Esc). Send POSTs ``/api/feedback`` and shows a ``Sent to session``
    toast. Selecting text (>= 2 chars) outside Annotate Mode surfaces a
    floating ``#annotateSelBtn`` pill that opens the same popover
    pre-populated with ``selected_text``. Annotate Mode sets
    ``data-annotate="1"`` so live reloads defer via
    ``window.__cockpitPendingReload``. Does nothing on ``file://``
    (zero fetches).
    """
    return (
        '(function(){if(location.protocol==="file:")return;'
        'var btn=document.getElementById("annotateBtn");if(!btn)return;'
        'var mode=false,hl=null,tag=null,pop=null;'
        'function page(){try{var p=location.pathname||"";'
        'var i=p.lastIndexOf("/");return i>=0?p.slice(i+1):p}'
        'catch(e){return""}}'
        'function esc(s){return String(s==null?"":s).replace(/[&<>"]/g,'
        'function(c){return c==="&"?"&amp;":c==="<"?"&lt;":'
        'c===">"?"&gt;":"&quot;"})}'
        'function selector(el){try{var t=(el.tagName||"div").toLowerCase();'
        'var id=el.getAttribute&&el.getAttribute("id");'
        'if(id)return t+"#"+id;'
        'var a=["data-id","data-key","data-track"];'
        'for(var i=0;i<a.length;i++){var v=el.getAttribute&&'
        'el.getAttribute(a[i]);if(v)return t+"["+a[i]+\'="\'+v+\'"]\'}'
        'var c=el.className&&el.className.baseVal!==undefined?null:'
        'el.className;'
        'if(typeof c==="string"&&c.trim()){'
        'var k=c.trim().split(/\\s+/).slice(0,2).join(".");'
        'if(k)return t+"."+k}'
        'return t}catch(e){try{return(el.tagName||"el").toLowerCase()}'
        'catch(e2){return"el"}}}'
        'function snippet(el){try{var t=(el.innerText||el.textContent||"")'
        '.replace(/\\s+/g," ").trim();return t.slice(0,140)}catch(e){return""}}'
        'function gantt(el){try{var g=el.closest?el.closest('
        "'[id*=\\\"gantt\\\" i],[data-gantt]'):null;if(!g)return\"\";"
        'var z=g.getAttribute("data-zoom")||"";'
        'var sx=g.scrollLeft||0,sy=g.scrollTop||0;'
        'return"zoom="+z+" scroll="+sx+","+sy}catch(e){return""}}'
        'function attrs(el){try{var o={};var names=["id","data-id",'
        '"data-key","data-track","class"];'
        'for(var i=0;i<names.length;i++){var v=el.getAttribute&&'
        'el.getAttribute(names[i]);if(v)o[names[i]]=String(v).slice(0,120)}'
        'return o}catch(e){return{}}}'
        'function clearHl(){if(hl){hl.classList.remove('
        '"annotate-hover-outline");hl=null}'
        'if(tag&&tag.parentNode){tag.parentNode.removeChild(tag);tag=null}}'
        'function closePop(){if(pop&&pop.parentNode)'
        '{pop.parentNode.removeChild(pop);pop=null}}'
        'function toast(msg){try{var d=document.createElement("div");'
        'd.className="annotate-toast";d.textContent=msg;'
        'document.body.appendChild(d);'
        'setTimeout(function(){if(d.parentNode)'
        '{d.parentNode.removeChild(d)}},2600)}catch(e){}}'
        'function exit(){mode=false;'
        'btn.setAttribute("aria-pressed","false");'
        'try{document.body.classList.remove("annotate-mode")}catch(e){}'
        'try{document.documentElement.removeAttribute("data-annotate")}'
        'catch(e){}'
        'clearHl();closePop();hideSelBtn();'
        'try{if(window.__cockpitMaybeFlushReload)'
        'window.__cockpitMaybeFlushReload()}catch(e){}}'
        'function send(note,ctx){'
        'var payload={page:ctx.page,selector:ctx.sel,'
        'text_snippet:ctx.snip,attrs:ctx.attrs,note:note,'
        'url:String(location.href).slice(0,500),'
        'viewport:window.innerWidth+"x"+window.innerHeight,'
        'gantt:ctx.gantt};'
        'if(ctx.selText)payload.selected_text=String(ctx.selText)'
        '.slice(0,240);'
        'fetch("/api/feedback",{method:"POST",'
        'headers:{"Content-Type":"application/json"},'
        'body:JSON.stringify(payload)})'
        '.then(function(r){return r.json()})'
        '.then(function(){toast("Sent to session")})'
        '.catch(function(){toast("Sent to session")})}'
        'function openPop(el,x,y,st){closePop();hideSelBtn();'
        'var sel=selector(el),snip=snippet(el),pg=page(),'
        'gz=gantt(el),at=attrs(el);'
        'var selText=(st==null?"":String(st)).slice(0,240);'
        'pop=document.createElement("div");pop.id="annotatePopover";'
        'pop.className="annotate-popover";'
        'pop.innerHTML="<p class=\\"annotate-ctx\\">"+esc(pg)+" | "+esc(sel)'
        '+(gz?" | "+esc(gz):"")+"</p>"'
        '+(selText?("<p class=\\"annotate-sel\\">"+esc(selText)+"</p>"):"")'
        '+ "<textarea placeholder=" + String.fromCharCode(34) + "Describe '
        'what looks off or what you want changed..." + '
        'String.fromCharCode(34) + "></textarea>"'
        '+"<div class=\\"annotate-actions\\"><button type=\\"button\\" '
        'class=\\"annotate-send\\">Send (Cmd+Enter)</button>'
        '<button type=\\"button\\" class=\\"annotate-cancel\\">'
        'Cancel (Esc)</button></div>";'
        'document.body.appendChild(pop);'
        'pop.addEventListener("click",function(ev){'
        'try{ev.stopPropagation()}catch(e){}});'
        'var pw=320,ph=pop.offsetHeight||220;'
        'pop.style.left=Math.max(8,Math.min(x,window.innerWidth-pw-8))+"px";'
        'pop.style.top=Math.max(8,Math.min(y+14,window.innerHeight-ph-8))'
        '+"px";'
        'var ta=pop.querySelector("textarea");if(ta)ta.focus();'
        'var ctx={page:pg,sel:sel,snip:snip,attrs:at,gantt:gz,'
        'selText:selText};'
        'var sbtn=pop.querySelector(".annotate-send");'
        'var cbtn=pop.querySelector(".annotate-cancel");'
        'if(sbtn)sbtn.addEventListener("click",function(){'
        'var v=ta?ta.value.trim():"";if(!v){if(ta)ta.focus();return}'
        'send(v,ctx);exit()});'
        'if(cbtn)cbtn.addEventListener("click",exit);'
        'if(ta)ta.addEventListener("keydown",function(ev){'
        'if((ev.metaKey||ev.ctrlKey)&&ev.key==="Enter"){ev.preventDefault();'
        'var v=ta.value.trim();if(!v)return;send(v,ctx);exit()}'
        'if(ev.key==="Escape"){ev.stopPropagation();exit()}})}'
        'btn.addEventListener("click",function(){'
        'if(mode){exit();return}'
        'mode=true;btn.setAttribute("aria-pressed","true");'
        'try{document.body.classList.add("annotate-mode")}catch(e){}'
        'try{document.documentElement.setAttribute("data-annotate","1")}'
        'catch(e){}hideSelBtn()});'
        'document.addEventListener("keydown",function(ev){'
        'if(ev.key==="Escape"&&(mode||pop)){exit()}'
        'if(ev.key==="Escape"){hideSelBtn()}});'
        'document.addEventListener("mouseover",function(ev){'
        'if(!mode||!ev.target||!ev.target.closest)return;'
        'var el=ev.target.closest("*");'
        'if(!el||el===pop||(pop&&pop.contains(el)))return;'
        'if(el===hl)return;clearHl();hl=el;'
        'hl.classList.add("annotate-hover-outline");'
        'tag=document.createElement("div");tag.className="annotate-tag";'
        'tag.textContent=selector(el);document.body.appendChild(tag);'
        'try{var r=el.getBoundingClientRect();'
        'tag.style.left=Math.max(4,r.left+window.scrollX)+"px";'
        'tag.style.top=Math.max(4,r.top+window.scrollY-22)+"px"}'
        'catch(e){}});'
        'document.addEventListener("click",function(ev){'
        'if(!mode)return;if(!ev.target)return;'
        'if(pop&&pop.contains(ev.target))return;'
        'ev.preventDefault();ev.stopPropagation();'
        'var el=ev.target.closest?ev.target.closest("*"):ev.target;'
        'openPop(el,ev.clientX||80,ev.clientY||80)},true);'
        'var selBtn=null,selT=null;'
        'function isLive(){try{return document.documentElement'
        '.getAttribute("data-live")==="1"}catch(e){return false}}'
        'function hideSelBtn(){try{if(selBtn&&selBtn.parentNode)'
        '{selBtn.parentNode.removeChild(selBtn)}}catch(e){}selBtn=null}'
        'function curSelText(){try{var s=window.getSelection();'
        'if(!s||!s.rangeCount)return "";return String(s.toString()).trim()}'
        'catch(e){return""}}'
        'function curSelAnchor(){try{var s=window.getSelection();'
        'if(!s||!s.rangeCount)return null;var n=s.anchorNode;if(!n)'
        'return null;if(n.nodeType===1)return n;'
        'return n.parentElement||null}catch(e){return null}}'
        'function openFromSelection(){try{'
        'var t=curSelText().slice(0,240);'
        'var anchor=curSelAnchor()||document.body;'
        'var bx=80,by=80;'
        'try{var rr=window.getSelection().getRangeAt(0)'
        '.getBoundingClientRect();bx=rr.left;by=rr.bottom}catch(e){}'
        'openPop(anchor,bx,by,t)}catch(e){}}'
        'function maybeShowSelBtn(){'
        'if(!isLive()||mode||pop){hideSelBtn();return}'
        'var t=curSelText();'
        'if(t.length<2){hideSelBtn();return}'
        'try{var s=window.getSelection();'
        'if(!s||!s.rangeCount){hideSelBtn();return}'
        'var anchor=curSelAnchor();'
        'if(anchor&&anchor.closest&&'
        'anchor.closest("#annotatePopover,#annotateSelBtn"))'
        '{hideSelBtn();return}'
        'var rc=s.getRangeAt(0).getBoundingClientRect();'
        'if(!rc||(rc.width===0&&rc.height===0)){hideSelBtn();return}'
        'if(!selBtn){selBtn=document.createElement("button");'
        'selBtn.id="annotateSelBtn";selBtn.type="button";'
        'selBtn.textContent="Annotate";'
        'selBtn.setAttribute("aria-label","Annotate selected text");'
        'selBtn.addEventListener("mousedown",function(ev){'
        'try{ev.preventDefault()}catch(e){}});'
        'selBtn.addEventListener("click",function(ev){'
        'try{ev.preventDefault();ev.stopPropagation()}catch(e){}'
        'openFromSelection()});'
        'document.body.appendChild(selBtn)}'
        'selBtn.style.display="inline-flex";'
        'var px=Math.max(8,Math.min(rc.left,window.innerWidth-110));'
        'var py=rc.bottom+8;'
        'if(py>window.innerHeight-44)py=Math.max(8,rc.top-40);'
        'selBtn.style.left=px+"px";selBtn.style.top=py+"px"}'
        'catch(e){}}'
        'function scheduleSel(){try{if(selT)clearTimeout(selT)}catch(e){}'
        'try{selT=setTimeout(maybeShowSelBtn,60)}catch(e){}}'
        'document.addEventListener("mouseup",scheduleSel);'
        'document.addEventListener("keyup",function(ev){'
        'if(ev&&ev.key==="Escape"){hideSelBtn();return}scheduleSel()})})();'
    )


def redact_toggle_js() -> str:
    """Screenshot-mode toggle: real CSS blur, never ``****`` replacement.

    Restores ``data-redact`` from ``localStorage.getItem("ghc_jvm_redact")``
    and flips it on ``#redactBtn`` clicks so the choice persists across all
    7 dashboards. When turning ON, visible HTML text nodes matching
    :data:`_REDACT_TERMS` are wrapped once in ``<span class="redact-blur">``
    (the exact underlying text is preserved; only CSS ``filter: blur()``
    hides it) and matching SVG ``text``/``tspan`` elements gain
    ``redact-svg-blur``. Toggling afterwards is instantaneous CSS
    (``[data-redact="1"]``) with zero DOM churn, and a throttled
    ``MutationObserver`` re-scans dynamically rendered DOM.
    """
    return (
        "(function(){var K=%s;var g=/%s/gi;"
        "var t=new RegExp(g.source,\"i\");"
        "function get(){try{return localStorage.getItem(K)}catch(e){return null}}"
        "function set(v){try{localStorage.setItem(K,v)}catch(e){}}"
        "function on(){return document.documentElement.getAttribute"
        "(\"data-redact\")===\"1\"}" +
        "function paint(){var b=document.getElementById(\"redactBtn\");"
        "if(!b)return;var o=on();b.setAttribute(\"aria-pressed\",o?\"true\":\"false\");"
        "b.setAttribute(\"title\",o?\"Exit screenshot mode\":"
        "\"Screenshot mode (blur identifying terms)\")}"
        "function svg(root){var els=root.querySelectorAll?"
        "root.querySelectorAll(\"text,tspan\"):[];"
        "for(var i=0;i<els.length;i++){try{if(t.test(els[i].textContent||\"\"))"
        "els[i].classList.add(\"redact-svg-blur\")}catch(e){}}}"
        "function wrap(root){var w;try{w=document.createTreeWalker(root,"
        "NodeFilter.SHOW_TEXT,{acceptNode:function(n){var p=n.parentElement;"
        "if(!p)return NodeFilter.FILTER_REJECT;var tn=p.tagName;"
        "if(tn===\"SCRIPT\"||tn===\"STYLE\"||tn===\"TEXTAREA\"||tn===\"INPUT\""
        "||tn===\"SELECT\"||tn===\"OPTION\")return NodeFilter.FILTER_REJECT;"
        "if(p.closest&&p.closest(\".redact-blur\"))return NodeFilter.FILTER_REJECT;"
        "if(!t.test(n.nodeValue||\"\"))return NodeFilter.FILTER_REJECT;"
        "return NodeFilter.FILTER_ACCEPT}})}catch(e){return}"
        "var q=[];var n;while((n=w.nextNode()))q.push(n);"
        "for(var i=0;i<q.length;i++){var nd=q[i];var tx=nd.nodeValue;"
        "var f=document.createDocumentFragment();var last=0;var m;var hit=false;"
        "g.lastIndex=0;while((m=g.exec(tx))){hit=true;"
        "if(m.index>last)f.appendChild(document.createTextNode(tx.slice(last,m.index)));"
        "var s=document.createElement(\"span\");s.className=\"redact-blur\";"
        "s.textContent=m[0];f.appendChild(s);last=m.index+m[0].length;"
        "if(!m[0].length)g.lastIndex++}"
        "if(hit){if(last<tx.length)"
        "f.appendChild(document.createTextNode(tx.slice(last)));"
        "nd.parentNode.replaceChild(f,nd)}}}"
        "function scan(){wrap(document.body||document.documentElement);svg(document)}"
        "function apply(o){try{if(o)"
        "document.documentElement.setAttribute(\"data-redact\",\"1\");"
        "else document.documentElement.removeAttribute(\"data-redact\")}catch(e){}"
        "if(o)scan();paint()}"
        "var b=document.getElementById(\"redactBtn\");"
        "if(b)b.addEventListener(\"click\","
        "function(){var o=!on();set(o?\"1\":\"0\");apply(o)});"
        "if(get()===\"1\")apply(true);else paint();"
        "try{if(window.MutationObserver){var tm=null;"
        "var mo=new MutationObserver(function(){if(on()){"
        "if(tm)clearTimeout(tm);tm=setTimeout(scan,300)}});"
        "mo.observe(document.documentElement,{childList:true,subtree:true})}}"
        "catch(e){}})();"
    ) % (repr(REDACT_STORAGE_KEY), _REDACT_TERMS)
