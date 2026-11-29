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
# alternatives lead (``ghc-ng`` before ``GHC``, ``GraalVM`` before ``Graal``)
# so one leftmost match wraps the whole term in a single ``.redact-blur``.
_REDACT_TERMS = (
    "ghc-ng|stable-ghc|GHC|Haskell|JVM|Java|Temurin|GraalVM|Graal|"
    "MSTG|JSTG|STG|Cmm|CoreCLR|\\.NET|WasmGC|Wasm|LLVM|NCG|PureTH|"
    "DeclSCC|ghcd|Cabal|Stackage|NoFib|Hackage|ghcup|Pandoc|Cardano|"
    "Simplex|ShellCheck|alex|happy|hscolour|Moritz|MoGGT|zw3rk|angerman|"
    "darwin-\\d+|\\.lan\\b|pkg-cas|HsSyn|HLS|iserv|liblink|iohk-nix|"
    "blst|secp256k1|libsodium"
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
.live-refresh:hover { color: var(--text-primary); }"""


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

    A ``#liveBadge`` pill (hidden by default via ``display: none``) sits
    between the pills and ``#redactBtn``; ``live_client_js()`` reveals it
    only when served over ``http:``/``https:`` by the local cockpit server.
    ``#themeBtn`` remains the last element before ``</nav></div>``.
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
        '<span id="liveBadge" class="live-badge" style="display:none" '
        'title="Live cockpit server">'
        '<span class="live-dot" aria-hidden="true"></span>'
        '<span class="live-label">LIVE</span>'
        '<button type="button" class="live-refresh" id="liveRefreshBtn" '
        'title="Refresh all dashboards" aria-label="Refresh all dashboards">'
        "&#8635;</button></span>"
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
        + "".join(pills) + extra + live + redact + button + "</nav></div>"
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


def live_client_js() -> str:
    """Tiny live cockpit client: silent on ``file://``, live over HTTP(S).

    Does NOTHING when ``location.protocol === "file:"`` (zero fetches, zero
    ``EventSource``, zero console errors: fully static offline). When served
    over ``http:``/``https:`` by ``scripts/cockpit_server.py`` it reveals
    ``#liveBadge`` with the HEAD short-hash, wires ``#liveRefreshBtn`` to
    ``POST /api/refresh``, patches remote-host cards
    (``[data-remote-host]``) and ``#remote-queue-panel`` in place whenever a
    ``live`` SSE payload (or ``/api/live``) carries ``remotes``/``queue``
    (zero full-page flicker on 45s remote probes), and reloads (preserving
    scroll position via ``sessionStorage``) only when a ``reload`` SSE event
    arrives (master HEAD or dashboard mtime change).
    """
    return (
        '(function(){if(location.protocol==="file:")return;'
        'var b=document.getElementById("liveBadge"),'
        'r=document.getElementById("liveRefreshBtn");'
        'function show(t){if(!b)return;'
        'b.style.display="inline-flex";'
        'if(t)b.title="Live cockpit server ("+String(t).slice(0,9)+")"}'
        'function esc(s){return String(s==null?"":s).replace(/[&<>"]/g,'
        'function(c){return c==="&"?"&amp;":c==="<"?"&lt;":'
        'c===">"?"&gt;":"&quot;"})}'
        'function statePill(st){var p="slate",d="s";'
        'if(st==="active"){p="green";d="g"}'
        'else if(st==="idle"){p="slate";d="s"}'
        'else if(st==="offline"){p="amber";d="r"}'
        'return{p:p,d:d}}'
        'function patchRemotes(remotes){if(!remotes||!remotes.length)return;'
        'try{var els=document.querySelectorAll("[data-remote-host]");'
        'for(var i=0;i<els.length;i++){var el=els[i];'
        'var host=el.getAttribute("data-remote-host");'
        'for(var k=0;k<remotes.length;k++){var h=remotes[k];'
        'if(!h||h.host!==host)continue;'
        'var pill=el.querySelector?el.querySelector(".remote-state-pill"):null;'
        'if(pill){var sp=statePill(String(h.state||""));'
        'pill.className="remote-state-pill pill "+sp.p;'
        'pill.innerHTML=\'<span class="dot \'+sp.d+\'"></span>\'+esc(h.state)}'
        'var det=el.querySelector?el.querySelector(".remote-detail"):null;'
        'if(det){det.textContent=String(h.detail||"")}}}}catch(e){}}'
        'function fmtElapsed(s){s=Number(s);'
        'if(!isFinite(s)||s<0)return "n/a";'
        'if(s<60)return Math.floor(s)+"s";'
        'if(s<3600)return Math.floor(s/60)+"m";'
        'return Math.floor(s/3600)+"h "+Math.floor((s%3600)/60)+"m"}'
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
        'var rows=(q.running||[]).concat(q.queued||[])'
        '.concat((q.recent||[]).slice(0,8));'
        'var box=panel.querySelector("[data-qtable]");if(!box)return;'
        'if(!rows.length){box.innerHTML=\'<p class="k-sub">Queue empty '
        '\u2014 enqueue via scripts/remote_queue.py enqueue</p>\';return}'
        'var pcls={P0:"amber",P1:"blue",P2:"slate"};'
        'var scls={running:"green",queued:"blue",done:"slate",'
        'failed:"amber",cancelled:"slate"};'
        'var h=\'<table><thead><tr><th>Priority</th><th>Job</th><th>Host</th>'
        '<th>Status</th><th>Elapsed / RC</th></tr></thead><tbody>\';'
        'for(var n=0;n<rows.length;n++){var row=rows[n]||{};'
        'var pri=String(row.priority||"P1");'
        'var st=String(row.status||"queued");'
        'var rc=(row.rc==null)?"n/a":String(row.rc);'
        'h+="<tr><td><span class=\\"pill "+(pcls[pri]||"slate")+"\\">"+esc(pri)'
        '+"</span></td><td class=\\"mono\\">"+esc(row.label)+"</td>'
        '<td class=\\"mono\\">"+esc(row.host)+"</td>'
        '<td><span class=\\"pill "+(scls[st]||"slate")+"\\">"+esc(st)'
        '+"</span></td><td class=\\"mono\\">"+esc(fmtElapsed(row.elapsed_s))'
        '+" / "+esc(rc)+"</td></tr>"}'
        'h+="</tbody></table>";box.innerHTML=h}catch(e){}}'
        'function patchLive(m){if(!m)return;'
        'if(m.remotes)patchRemotes(m.remotes);'
        'if(m.queue)patchQueue(m.queue)}'
        "try{var y=sessionStorage.getItem(\"cockpit-scroll\");"
        "if(y!==null){sessionStorage.removeItem(\"cockpit-scroll\");"
        "var yy=parseInt(y,10)||0;"
        "setTimeout(function(){window.scrollTo(0,yy)},0)}}catch(e){}"
        'if(r)r.addEventListener("click",function(){'
        'try{fetch("/api/refresh",{method:"POST"})}catch(e){}});'
        'try{fetch("/api/live").then(function(x){return x.json()})'
        '.then(function(j){if(j&&j.head)show(j.head);patchLive(j)})'
        '.catch(function(){})}catch(e){}'
        'try{var s=new EventSource("/events");'
        "s.onmessage=function(ev){var m=null;"
        "try{m=JSON.parse(ev.data||\"{}\")}catch(e2){return}"
        "if(m&&m.head)show(m.head);"
        "patchLive(m);"
        "if(m&&m.reload){try{sessionStorage.setItem("
        '"cockpit-scroll",String(window.scrollY||0))}catch(e3){}'
        "location.reload()}};"
        "s.onerror=function(){}}catch(e){}})();"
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
