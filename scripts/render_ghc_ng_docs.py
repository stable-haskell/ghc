#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deterministic renderer & mechanical source-citation verifier for the
GHC-NG (stable-ghc-ng-9.14) 10-Chapter Technical Manual.

Renders:
  - Self-contained 7th cockpit dashboard page:
      docs/reports/ghc-ng-architecture.html
  - Companion Markdown technical manual:
      docs/architecture/GHC-NG-TECHNICAL-MANUAL.md

From structured sources under docs/architecture/ghc-ng-manual/ plus live
ground-truth registries (scripts/compiler_variants.py, docs/reports/*.json).

Usage::

    python3 scripts/render_ghc_ng_docs.py
    python3 scripts/render_ghc_ng_docs.py --check
    python3 scripts/render_ghc_ng_docs.py --repo-root . --manual-dir ... --check
"""

from __future__ import annotations

import argparse
import html
import json
import math
import os
import re
import sys
import tempfile
from pathlib import Path
from typing import Any

# Ensure scripts/ is importable whether invoked as `python3 scripts/...` or module.
_SCRIPT_DIR = Path(__file__).resolve().parent
_DEFAULT_REPO = _SCRIPT_DIR.parent
if str(_SCRIPT_DIR) not in sys.path:
    sys.path.insert(0, str(_SCRIPT_DIR))

import dashboard_chrome as chrome  # noqa: E402
from check_dashboard_js import lint_html_js  # noqa: E402
from compiler_variants import COMPILER_VARIANTS  # noqa: E402

REQUIRED_CHAPTER_IDS: tuple[str, ...] = tuple(f"ch{i:02d}" for i in range(10))
VALID_STATUSES: frozenset[str] = frozenset(
    {"SHIPPED", "QUALIFYING", "IN_PROGRESS", "ISOLATED"}
)

_SRC_TOKEN_RE = re.compile(r"`src:([^`\s]+)`")
_MD_LINK_RE = re.compile(r"\[([^\]]+)\]\(([^)\s]+)\)")
_FN_DEF_RE = re.compile(r"^\[\^([A-Za-z0-9_-]+)\]:\s*(.+)$")
_FN_REF_RE = re.compile(r"\[\^([A-Za-z0-9_-]+)\]")
_DATA_SRC_RE = re.compile(r'data-src-path="([^"]+)"')
_BANNED_CSS_RE = re.compile(
    r"(?:linear-gradient|radial-gradient|backdrop-filter)", re.IGNORECASE
)
_UNINTERP_RE = re.compile(r"(?:\{\{[A-Z0-9_:\-]+\}\}|\{_[a-zA-Z0-9_]+\()")
_SCRIPT_STYLE_RE = re.compile(
    r"<(?:script|style)\b[^>]*>.*?</(?:script|style)>",
    re.IGNORECASE | re.DOTALL,
)
_EXT_LINK_RE = re.compile(
    r"""<(?:script|link)\b[^>]*(?:src|href)\s*=\s*["']\s*https?:""",
    re.IGNORECASE,
)
_BARE_BAD_CELL_RE = re.compile(r"<td\b[^>]*>\s*(?:NaN|undefined|None)\s*</td>")
_PROCESS_JARGON_RE = re.compile(
    r"(?:\bINV-[A-Z]+-\d+\b|\bWO-[A-Z0-9-]+\b|\bBatch\s+\d+\b|\bSlot\s+\d+\b|\bLane\s+\d+\b|\bGoal\s+\d{4}\b)"
)
# Note [B3 hoisted inline-markdown patterns]: ``_clean_track_title``,
# ``_inline_md_to_html`` and ``_md_to_html`` run per title/line/row, so
# every previously inline ``re.sub``/``re.match`` pattern compiles once
# here. Patterns and replacements are unchanged.
_CLEAN_INV_RE = re.compile(r"\bINV-[A-Z]+-\d+(?:\.\.\d+)?\s*")
_CLEAN_GOAL_RE = re.compile(r"\bGoal\s+\d{4}(?:\s*[:\-]\s*|\s+)?")
_CLEAN_WS2_RE = re.compile(r"\s{2,}")
_INLINE_CODE_RE = re.compile(r"`([^`]+)`")
_INLINE_BOLD_RE = re.compile(r"\*\*([^*]+)\*\*")
_INLINE_ITALIC_RE = re.compile(r"(?<!\*)\*([^*]+)\*(?!\*)")
_MD_TABLE_SEP_RE = re.compile(r"^\|[\s:\-|]+\|$")
_MD_ORDERED_RE = re.compile(r"^\d+\.\s+")


def _esc(s: Any) -> str:
    return html.escape(str(s), quote=True)


def _atomic_write(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_name = tempfile.mkstemp(
        prefix=f".{path.name}.", suffix=".tmp", dir=str(path.parent)
    )
    try:
        with os.fdopen(fd, "w", encoding="utf-8", newline="\n") as fh:
            fh.write(content)
        os.replace(tmp_name, path)
    except Exception:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def _load_json(path: Path) -> Any:
    if not path.is_file():
        raise FileNotFoundError(f"required JSON file missing: {path}")
    return json.loads(path.read_text(encoding="utf-8"))


# ---------------------------------------------------------------------------
# Inline theme-aware SVG diagrams (zero gradients, zero external links)
# ---------------------------------------------------------------------------


def _svg_north_star_radar() -> str:
    """7-Axis North Star Spider/Radar diagram comparing stock ghc-9.14 + HLS vs ghc-ng.

    Uses a 0..10 qualitative capability & measured-evidence rubric (clearly
    labeled per INV-TEST-002; never fabricated benchmark claims).
    """
    cx, cy, r_max = 248.0, 232.0, 128.0
    axes = [
        (
            "Compile Time",
            4.5,
            8.5,
            "[Verified Arch + Boot-207]",
            "Zero /tmp files, in-memory NativeHsCpp, binary LLVM .bc (zero .ll text), "
            "lazy mmap .pkg-cas (zero Finder stat storms), DeclSCC wave parallelism.",
            0.0,
            -14.0,
            "middle",
        ),
        (
            "Runtime Speed",
            6.5,
            7.0,
            "[Measured: perf-history]",
            "Measured JVM Tier 1-3 warm geomean 1.46x vs stock native (Tier 1: 0.72x "
            "faster than native; GraalVM 1.47x); NoFib norm 11.00x still qualifying; "
            "Phase-B fastcc LLVM SSA unlocks vectorization.",
            12.0,
            0.0,
            "start",
        ),
        (
            "IDE / HLS Latency",
            3.5,
            8.5,
            "[SLO Arch | Bench Queued]",
            "Resident ghcd --lsp with GreenCst incremental chunks, zero .hie/hiedb disk "
            "churn, H_sig firewall (P50 < 2ms target). Note: head-to-head ghcd --lsp vs "
            "upstream HLS latency benchmark is queued in TODO.md.",
            12.0,
            6.0,
            "start",
        ),
        (
            "Versatility",
            4.0,
            9.5,
            "[Verified Capability]",
            "Multi-backend MSTG 3.0 & CodeAtom targets (JVM 25 Temurin/Graal, binary "
            "LLVM .bc, Direct Native 6 ISAs, CoreCLR 10, WasmGC) + cross-compilation "
            "+ unified ghcd (--lsp / --dap / --mcp).",
            8.0,
            14.0,
            "start",
        ),
        (
            "Security",
            4.0,
            9.5,
            "[Verified Capability]",
            "Hermetic IO-free PureTH (zero iserv, PureThImpurityGate), Loader.check "
            "sandbox, post-TNTC XOM/PAC/BTI, .pkg-cas v2 SLSA + K-of-N "
            "quorum, and pinned Nix-flake & iohk-nix native libraries.",
            -8.0,
            14.0,
            "end",
        ),
        (
            "Product Size & DCE",
            4.0,
            9.0,
            "[Measured + Verified]",
            "Declaration-level DeclSCC / H_mstg reachability DCE (links only reachable "
            "SCCs via CodeAtom.linkReachable instead of whole modules), 6.06x smaller "
            ".bc vs .ll, zero -dynamic-too 2x bloat, .pkg-cas trained-dict compression.",
            -12.0,
            6.0,
            "end",
        ),
        (
            "Caching & Repro",
            3.5,
            9.5,
            "[Measured + Verified]",
            "DeclSCC H_sig/H_sem/H_mstg incremental reuse (Boot-207 207/207 invariance, "
            "0 .hs-boot), zero-copy mmap .pkg-cas, bit-for-bit -j1 == -j8 determinism, "
            "4-layer ArtifactABI cross-rebuild reuse.",
            -12.0,
            0.0,
            "end",
        ),
    ]
    n_axes = len(axes)

    def _pt(idx: int, score: float) -> tuple[float, float]:
        ang = -math.pi / 2.0 + idx * (2.0 * math.pi / n_axes)
        rad = r_max * (score / 10.0)
        return (cx + rad * math.cos(ang), cy + rad * math.sin(ang))

    rings_svg: list[str] = []
    for level in (2.0, 4.0, 6.0, 8.0, 10.0):
        pts = " ".join(f"{_pt(i, level)[0]:.1f},{_pt(i, level)[1]:.1f}" for i in range(n_axes))
        rings_svg.append(
            f'<polygon points="{pts}" fill="none" stroke="var(--border-hairline)" '
            f'stroke-width="1" stroke-dasharray="{"none" if level == 10.0 else "3 3"}"/>'
        )

    spokes_svg: list[str] = []
    labels_svg: list[str] = []
    for i, (name, s_stock, s_ng, tag, detail, dx, dy, anchor) in enumerate(axes):
        x2, y2 = _pt(i, 10.0)
        spokes_svg.append(
            f'<line x1="{cx:.1f}" y1="{cy:.1f}" x2="{x2:.1f}" y2="{y2:.1f}" '
            f'stroke="var(--border-strong)" stroke-width="1"/>'
        )
        lx, ly = _pt(i, 10.7)
        labels_svg.append(
            f'<g><title>{_esc(name)} ({_esc(tag)}) — stock+HLS: {s_stock:.1f}/10, ghc-ng: {s_ng:.1f}/10. {_esc(detail)}</title>'
            f'<text x="{lx + dx:.1f}" y="{ly + dy:.1f}" text-anchor="{anchor}" '
            f'font-size="11" font-weight="700" fill="var(--text-primary)">{_esc(name)}</text></g>'
        )

    stock_pts = " ".join(f"{_pt(i, axes[i][1])[0]:.1f},{_pt(i, axes[i][1])[1]:.1f}" for i in range(n_axes))
    ng_pts = " ".join(f"{_pt(i, axes[i][2])[0]:.1f},{_pt(i, axes[i][2])[1]:.1f}" for i in range(n_axes))

    dots_svg: list[str] = []
    for i, (name, s_stock, s_ng, tag, detail, _, _, _) in enumerate(axes):
        sx, sy = _pt(i, s_stock)
        nx, ny = _pt(i, s_ng)
        dots_svg.append(
            f'<circle cx="{sx:.1f}" cy="{sy:.1f}" r="3.5" fill="var(--text-muted)">'
            f'<title>stock (ghc-9.14) + HLS — {_esc(name)}: {s_stock:.1f}/10</title></circle>'
        )
        dots_svg.append(
            f'<circle cx="{nx:.1f}" cy="{ny:.1f}" r="4.5" fill="var(--accent-engine)" '
            f'stroke="var(--bg-surface)" stroke-width="1.5">'
            f'<title>ghc-ng — {_esc(name)} ({_esc(tag)}): {s_ng:.1f}/10. {_esc(detail)}</title></circle>'
        )

    # Right-side structured evidence panel (7 rows)
    panel_items: list[str] = []
    y_cur = 72
    short_notes = [
        ("1. Compile Time", "[Verified Arch]", "0 /tmp, NativeHsCpp, binary .bc, lazy mmap .pkg-cas, DeclSCC wave par"),
        ("2. Runtime Speed", "[Measured]", "JVM Tier 1-3 warm 1.46x (Tier 1: 0.72x); NoFib norm 11.00x qualifying"),
        ("3. IDE / HLS Latency", "[Arch | Queued]", "ghcd --lsp GreenCst + 0 .hie; head-to-head HLS bench queued in TODO.md"),
        ("4. Versatility", "[Verified Cap.]", "JVM 25, LLVM .bc, Direct Native (6 ISAs), CLR 10, WasmGC + ghcd"),
        ("5. Security", "[Verified Cap.]", "Hermetic PureTH (0 iserv), Loader.check, XOM/PAC, SLSA, Nix FFI"),
        ("6. Product Size & DCE", "[Meas. + Ver.]", "DeclSCC/H_mstg SCC-level DCE, 6.06x smaller .bc vs .ll, 0 -dynamic-too"),
        ("7. Caching & Repro", "[Meas. + Ver.]", "DeclSCC H_sem/H_mstg (Boot-207), mmap .pkg-cas, -j1 == -j8, ArtifactABI"),
    ]
    for title, badge, desc in short_notes:
        panel_items.append(
            f'<rect x="502" y="{y_cur}" width="432" height="46" rx="6" fill="var(--bg-surface)" stroke="var(--border-hairline)"/>'
            f'<text x="514" y="{y_cur + 17}" font-size="10.5" font-weight="700" fill="var(--text-primary)">{_esc(title)}</text>'
            f'<text x="922" y="{y_cur + 17}" text-anchor="end" font-size="9" font-weight="600" fill="var(--accent-prod)">{_esc(badge)}</text>'
            f'<text x="514" y="{y_cur + 34}" font-size="9.2" fill="var(--text-secondary)">{_esc(desc)}</text>'
        )
        y_cur += 52

    return f"""<figure class="diagram-card">
  <figcaption class="diagram-caption">Figure 0.0 — Seven-Axis Capability &amp; Measured-Evidence Profile: <code>stock</code> (<code>ghc-9.14</code> + HLS) vs. <code>stable-ghc-ng-9.14</code> (<code>ghc-ng</code>) (0–10 rubric, <strong>outward = better</strong>; hover vertices for details)</figcaption>
  <svg class="arch-svg" viewBox="0 0 960 452" role="img" aria-label="Seven-axis North Star radar diagram comparing Stock GHC 9.14 plus HLS against ghc-ng (outward is better)">
    <rect x="12" y="12" width="936" height="428" rx="8" fill="var(--bg-subtle)" stroke="var(--border-hairline)"/>

    <!-- Legend header -->
    <text x="28" y="34" font-size="12" font-weight="700" fill="var(--text-primary)">7-AXIS NORTH STAR PROFILE (0–10 · OUTWARD = BETTER)</text>
    <text x="28" y="48" font-size="9.5" fill="var(--text-muted)">Further from center = stronger (faster, lower latency, smaller artifacts, tighter security, better caching)</text>
    <rect x="28" y="56" width="12" height="12" rx="2" fill="var(--text-muted)" fill-opacity="0.28" stroke="var(--text-muted)" stroke-width="1.5"/>
    <text x="46" y="66" font-size="10.5" font-weight="600" fill="var(--text-secondary)">stock (ghc-9.14) + HLS</text>
    <rect x="206" y="56" width="12" height="12" rx="2" fill="var(--accent-engine)" fill-opacity="0.24" stroke="var(--accent-engine)" stroke-width="2"/>
    <text x="224" y="66" font-size="10.5" font-weight="600" fill="var(--accent-engine)">ghc-ng (stable-ghc-ng-9.14)</text>

    <!-- Radar web -->
    {"".join(rings_svg)}
    {"".join(spokes_svg)}

    <!-- Stock polygon -->
    <polygon points="{stock_pts}" fill="var(--text-muted)" fill-opacity="0.16" stroke="var(--text-muted)" stroke-width="1.8" stroke-dasharray="5 3"/>

    <!-- GHC-NG polygon -->
    <polygon points="{ng_pts}" fill="var(--accent-engine)" fill-opacity="0.20" stroke="var(--accent-engine)" stroke-width="2.2"/>

    {"".join(dots_svg)}
    {"".join(labels_svg)}

    <!-- Right-side evidence rubric -->
    <text x="502" y="36" font-size="12" font-weight="700" fill="var(--text-primary)">EVIDENCE RUBRIC (MEASURED VS. ARCHITECTURAL)</text>
    <text x="502" y="54" font-size="10" fill="var(--text-muted)">Separates measured receipts, verified capabilities, and queued benchmarks.</text>
    {"".join(panel_items)}
  </svg>
</figure>"""


def _svg_lineage_concentric() -> str:
    """Nested concentric source-tree lineage diagram."""
    return """<figure class="diagram-card">
  <figcaption class="diagram-caption">Figure 0.1 — Nested Source-Tree Lineage (each outer layer preserves full Haskell 9.14 compatibility while adding distinct capabilities)</figcaption>
  <svg class="arch-svg" viewBox="0 0 960 400" role="img" aria-label="Nested concentric lineage diagram from stock ghc-9.14 through stable-ghc-9.14 to stable-ghc-ng-9.14">
    <!-- Outer Layer: stable-ghc-ng-9.14 (ghc-ng) -->
    <rect x="12" y="12" width="936" height="376" rx="12" fill="var(--bg-subtle)" stroke="var(--accent-engine)" stroke-width="2"/>
    <text x="28" y="36" font-size="12" font-weight="700" fill="var(--accent-engine)">OUTER LAYER — stable-ghc-ng-9.14 (ghc-ng): Next-Generation Architecture Added on Top of stable-ghc-9.14</text>

    <!-- 4 capability cards inside outer ring -->
    <rect x="28" y="48" width="218" height="62" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1"/>
    <text x="38" y="66" font-size="10.5" font-weight="700" fill="var(--text-primary)">Resident ghcd &amp; Zero-/tmp</text>
    <text x="38" y="82" font-size="9.3" fill="var(--text-secondary)">--lsp / --dap / --mcp, NativeHsCpp</text>
    <text x="38" y="96" font-size="9.3" fill="var(--text-muted)">GreenCst incremental CST, 0 -dynamic-too</text>

    <rect x="256" y="48" width="218" height="62" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1"/>
    <text x="266" y="66" font-size="10.5" font-weight="700" fill="var(--text-primary)">DeclSCC &amp; Two-Tier CAS</text>
    <text x="266" y="82" font-size="9.3" fill="var(--text-secondary)">0 .hs-boot, H_sig / H_sem / H_mstg</text>
    <text x="266" y="96" font-size="9.3" fill="var(--text-muted)">mmap .pkg-cas v1/v2, -j1 == -j8 repro</text>

    <rect x="484" y="48" width="218" height="62" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1"/>
    <text x="494" y="66" font-size="10.5" font-weight="700" fill="var(--text-primary)">PureTH &amp; MSTG 3.0 Hub</text>
    <text x="494" y="82" font-size="9.3" fill="var(--text-secondary)">Hermetic IO-free TH (0 iserv, BCOv2)</text>
    <text x="494" y="96" font-size="9.3" fill="var(--text-muted)">Resumable Freeze/Thaw IRs + MstgOpt</text>

    <rect x="712" y="48" width="220" height="62" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1"/>
    <text x="722" y="66" font-size="10.5" font-weight="700" fill="var(--text-primary)">Multi-Target &amp; Causal JFR</text>
    <text x="722" y="82" font-size="9.3" fill="var(--text-secondary)">JVM .jar/Fiber, LLVM .bc/GOT, 6 ISAs</text>
    <text x="722" y="96" font-size="9.3" fill="var(--text-muted)">CoreCLR 10, WasmGC, CCS + JFR profiling</text>

    <!-- Middle Layer: stock-stable-ghc (stable-haskell/ghc stable-ghc-9.14) -->
    <rect x="42" y="126" width="876" height="242" rx="10" fill="var(--bg-surface)" stroke="var(--accent-prod)" stroke-width="1.8"/>
    <text x="58" y="150" font-size="11.8" font-weight="700" fill="var(--accent-prod)">MIDDLE LAYER — stock-stable-ghc (stable-haskell/ghc stable-ghc-9.14): Curated Stability Wrapper</text>

    <rect x="58" y="162" width="272" height="34" rx="5" fill="var(--bg-subtle)" stroke="var(--pill-blue-bd)"/>
    <text x="194" y="183" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">Curated Stability Backports &amp; Fixes</text>

    <rect x="344" y="162" width="272" height="34" rx="5" fill="var(--bg-subtle)" stroke="var(--pill-blue-bd)"/>
    <text x="480" y="183" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">Cross-Compilation &amp; Toolchain Hygiene</text>

    <rect x="630" y="162" width="272" height="34" rx="5" fill="var(--bg-subtle)" stroke="var(--pill-blue-bd)"/>
    <text x="766" y="183" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">Release Reliability (No ghc-ng Divergence)</text>

    <!-- Innermost Layer: stock (unmodified upstream ghc-9.14) -->
    <rect x="74" y="212" width="812" height="136" rx="8" fill="var(--bg-subtle)" stroke="var(--border-strong)" stroke-width="1.6"/>
    <text x="90" y="236" font-size="11.5" font-weight="700" fill="var(--text-primary)">INNERMOST CORE — stock (unmodified upstream ghc-9.14): Normative Differential Oracle</text>
    <text x="90" y="253" font-size="9.8" fill="var(--text-muted)">Baseline Haskell 9.14 semantics, upstream testsuite/ (10,796 tests), and native benchmark denominator</text>

    <rect x="90" y="268" width="122" height="62" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="151" y="294" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">Frontend</text>
    <text x="151" y="311" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Parse / Rn / TC</text>

    <rect x="222" y="268" width="122" height="62" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="283" y="294" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">Core</text>
    <text x="283" y="311" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Simplifier &amp; Rules</text>

    <rect x="354" y="268" width="122" height="62" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="415" y="294" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">STG</text>
    <text x="415" y="311" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Unarise &amp; Tagging</text>

    <rect x="486" y="268" width="122" height="62" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="547" y="294" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">Cmm</text>
    <text x="547" y="311" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">CPS &amp; TNTC IR</text>

    <rect x="618" y="268" width="122" height="62" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="679" y="294" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">NCG / LLVM</text>
    <text x="679" y="311" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">-fasm / .ll text</text>

    <rect x="750" y="268" width="120" height="62" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="810" y="294" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">Native C RTS</text>
    <text x="810" y="311" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">StgTSO &amp; C GC</text>
  </svg>
</figure>"""


def _svg_pipeline_comparison() -> str:
    return """<figure class="diagram-card">
  <figcaption class="diagram-caption">Figure 0.2 — Full Stage-by-Stage Architectural Diff: Stock GHC 9.14 Pipeline vs. <code>stable-ghc-ng-9.14</code> (<code>ghc-ng</code>) Rearchitected Pipeline (showing eliminated stages, replaced hubs, and CAS short-circuit bypasses)</figcaption>
  <svg class="arch-svg" viewBox="0 0 960 472" role="img" aria-label="Stage-by-stage architectural diff between Stock GHC 9.14 and ghc-ng compilation pipelines">
    <defs>
      <marker id="arr-muted" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--text-muted)"/>
      </marker>
      <marker id="arr-engine" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--accent-engine)"/>
      </marker>
      <marker id="arr-complete" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--accent-complete)"/>
      </marker>
    </defs>

    <!-- TOP BAND: Full Stock GHC 9.14 Pipeline -->
    <rect x="12" y="12" width="936" height="122" rx="8" fill="var(--bg-subtle)" stroke="var(--border-hairline)"/>
    <text x="24" y="33" font-size="11.5" font-weight="700" fill="var(--text-secondary)">STOCK GHC 9.14 — Module-Granular, Subprocess-Heavy, /tmp-Sprawl Pipeline</text>

    <!-- 7 Stock stage boxes -->
    <rect x="22" y="46" width="116" height="74" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="80" y="66" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">1. Foo.hs -&gt; cc -E</text>
    <text x="80" y="82" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">/tmp/*.hscpp</text>
    <text x="80" y="96" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Finder stat() storm</text>
    <text x="80" y="110" text-anchor="middle" font-size="8.8" fill="var(--accent-blocked)">External spawn</text>

    <line x1="138" y1="83" x2="148" y2="83" stroke="var(--text-muted)" stroke-width="1.3" marker-end="url(#arr-muted)"/>

    <rect x="150" y="46" width="116" height="74" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="208" y="66" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">2. Parse/Rn/TC</text>
    <text x="208" y="82" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Whole-file ModGraph</text>
    <text x="208" y="96" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">.hs-boot cycles</text>
    <text x="208" y="110" text-anchor="middle" font-size="8.8" fill="var(--text-muted)">Serial god-modules</text>

    <line x1="266" y1="83" x2="276" y2="83" stroke="var(--text-muted)" stroke-width="1.3" marker-end="url(#arr-muted)"/>

    <rect x="278" y="46" width="116" height="74" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="336" y="66" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">3. iserv IPC (TH)</text>
    <text x="336" y="82" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Host .so dlopen</text>
    <text x="336" y="96" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">-dynamic-too 2x</text>
    <text x="336" y="110" text-anchor="middle" font-size="8.8" fill="var(--accent-blocked)">Cross-compile break</text>

    <line x1="394" y1="83" x2="404" y2="83" stroke="var(--text-muted)" stroke-width="1.3" marker-end="url(#arr-muted)"/>

    <rect x="406" y="46" width="118" height="74" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="465" y="66" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">4. Core &amp; .hi</text>
    <text x="465" y="82" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Eager .hi / .dyn_hi</text>
    <text x="465" y="96" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Module fingerprint</text>
    <text x="465" y="110" text-anchor="middle" font-size="8.8" fill="var(--accent-blocked)">Cascade rebuilds</text>

    <line x1="524" y1="83" x2="534" y2="83" stroke="var(--text-muted)" stroke-width="1.3" marker-end="url(#arr-muted)"/>

    <rect x="536" y="46" width="122" height="74" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="597" y="66" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">5. STG -&gt; Cmm</text>
    <text x="597" y="82" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Unmanaged CPS</text>
    <text x="597" y="96" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Mandatory TNTC</text>
    <text x="597" y="110" text-anchor="middle" font-size="8.8" fill="var(--accent-blocked)">Write-only IR</text>

    <line x1="658" y1="83" x2="668" y2="83" stroke="var(--text-muted)" stroke-width="1.3" marker-end="url(#arr-muted)"/>

    <rect x="670" y="46" width="134" height="74" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="737" y="66" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">6. .s / .ll + 2x</text>
    <text x="737" y="82" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">NCG (.s) / LLVM (.ll)</text>
    <text x="737" y="96" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">opt -&gt; llc -&gt; as -&gt; ld</text>
    <text x="737" y="110" text-anchor="middle" font-size="8.8" fill="var(--accent-blocked)">.o + .dyn_o sprawl</text>

    <line x1="804" y1="83" x2="814" y2="83" stroke="var(--text-muted)" stroke-width="1.3" marker-end="url(#arr-muted)"/>

    <rect x="816" y="46" width="122" height="74" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="877" y="66" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">7. Native Binary</text>
    <text x="877" y="82" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Whole-module link</text>
    <text x="877" y="96" text-anchor="middle" font-size="9.2" fill="var(--text-muted)">Separate HLS/GHCi</text>
    <text x="877" y="110" text-anchor="middle" font-size="8.8" fill="var(--text-muted)">4-16 GB IDE RSS</text>

    <!-- MIDDLE DIFF CALLOUT STRIP (aligned to all 7 columns) -->
    <rect x="22" y="144" width="116" height="24" rx="12" fill="var(--pill-amber-bg)" stroke="var(--pill-amber-bd)"/>
    <text x="80" y="160" text-anchor="middle" font-size="8.8" font-weight="700" fill="var(--pill-amber-fg)">ELIMINATED: cc -E</text>

    <rect x="150" y="144" width="116" height="24" rx="12" fill="var(--pill-blue-bg)" stroke="var(--pill-blue-bd)"/>
    <text x="208" y="160" text-anchor="middle" font-size="8.8" font-weight="700" fill="var(--pill-blue-fg)">REPLACED: .hs-boot</text>

    <rect x="278" y="144" width="116" height="24" rx="12" fill="var(--pill-amber-bg)" stroke="var(--pill-amber-bd)"/>
    <text x="336" y="160" text-anchor="middle" font-size="8.8" font-weight="700" fill="var(--pill-amber-fg)">ELIMINATED: iserv</text>

    <rect x="406" y="144" width="118" height="24" rx="12" fill="var(--pill-green-bg)" stroke="var(--pill-green-bd)"/>
    <text x="465" y="160" text-anchor="middle" font-size="8.8" font-weight="700" fill="var(--pill-green-fg)">CAS CUT: H_sig/H_sem</text>

    <rect x="536" y="144" width="122" height="24" rx="12" fill="var(--pill-blue-bg)" stroke="var(--pill-blue-bd)"/>
    <text x="597" y="160" text-anchor="middle" font-size="8.8" font-weight="700" fill="var(--pill-blue-fg)">REPLACED: Cmm Hub</text>

    <rect x="670" y="144" width="134" height="24" rx="12" fill="var(--pill-amber-bg)" stroke="var(--pill-amber-bd)"/>
    <text x="737" y="160" text-anchor="middle" font-size="8.8" font-weight="700" fill="var(--pill-amber-fg)">ELIMINATED: .s/.ll/as/ld</text>

    <rect x="816" y="144" width="122" height="24" rx="12" fill="var(--pill-green-bg)" stroke="var(--pill-green-bd)"/>
    <text x="877" y="160" text-anchor="middle" font-size="8.8" font-weight="700" fill="var(--pill-green-fg)">SCC DCE + Hot-Load</text>

    <!-- BOTTOM BAND: GHC-NG Rearchitected Pipeline -->
    <rect x="12" y="178" width="936" height="282" rx="8" fill="var(--bg-subtle)" stroke="var(--accent-engine)" stroke-width="1.6"/>
    <text x="24" y="199" font-size="11.5" font-weight="700" fill="var(--accent-engine)">GHC-NG (stable-ghc-ng-9.14) — Warm Resident ghcd, Zero-/tmp, DeclSCC CAS &amp; Multi-Target Direct Emission</text>

    <!-- 7 GHC-NG stage boxes -->
    <rect x="22" y="212" width="116" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1.2"/>
    <text x="80" y="232" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">1. ghcd + NativeHsCpp</text>
    <text x="80" y="248" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">GreenCst chunks</text>
    <text x="80" y="262" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">In-memory CPP</text>
    <text x="80" y="280" text-anchor="middle" font-size="8.8" font-weight="600" fill="var(--accent-complete)">0 /tmp, 0 cc -E</text>

    <line x1="138" y1="254" x2="148" y2="254" stroke="var(--accent-engine)" stroke-width="1.4" marker-end="url(#arr-engine)"/>

    <rect x="150" y="212" width="116" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1.2"/>
    <text x="208" y="232" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">2. Parse/Rn/TC</text>
    <text x="208" y="248" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">DeclSCC Tarjan</text>
    <text x="208" y="262" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">Wave 1/2 cut-pts</text>
    <text x="208" y="280" text-anchor="middle" font-size="8.8" font-weight="600" fill="var(--accent-complete)">0 .hs-boot, -jN</text>

    <line x1="266" y1="254" x2="276" y2="254" stroke="var(--accent-engine)" stroke-width="1.4" marker-end="url(#arr-engine)"/>

    <rect x="278" y="212" width="116" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1.2"/>
    <text x="336" y="232" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">3. PureTH (BCOv2)</text>
    <text x="336" y="248" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">In-process eval</text>
    <text x="336" y="262" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">ImpurityGate (15)</text>
    <text x="336" y="280" text-anchor="middle" font-size="8.8" font-weight="600" fill="var(--accent-complete)">0 iserv, 0 2x</text>

    <line x1="394" y1="254" x2="404" y2="254" stroke="var(--accent-engine)" stroke-width="1.4" marker-end="url(#arr-engine)"/>

    <rect x="406" y="212" width="118" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-complete)" stroke-width="1.5"/>
    <text x="465" y="232" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">4. Core + H_sem</text>
    <text x="465" y="248" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">De Bruijn Merkle</text>
    <text x="465" y="262" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">mmap .pkg-cas</text>
    <text x="465" y="280" text-anchor="middle" font-size="8.8" font-weight="600" fill="var(--accent-complete)">H_sig / H_sem hit</text>

    <line x1="524" y1="254" x2="534" y2="254" stroke="var(--accent-engine)" stroke-width="1.4" marker-end="url(#arr-engine)"/>

    <rect x="536" y="212" width="122" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-prod)" stroke-width="1.5"/>
    <text x="597" y="232" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--accent-prod)">5. STG -&gt; MSTG 3.0</text>
    <text x="597" y="248" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">Freeze/Thaw + Lint</text>
    <text x="597" y="262" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">MstgOpt + H_mstg</text>
    <text x="597" y="280" text-anchor="middle" font-size="8.8" font-weight="600" fill="var(--accent-complete)">ArtifactABI reuse</text>

    <line x1="658" y1="254" x2="668" y2="254" stroke="var(--accent-engine)" stroke-width="1.4" marker-end="url(#arr-engine)"/>

    <rect x="670" y="212" width="134" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-prod)" stroke-width="1.4"/>
    <text x="737" y="230" text-anchor="middle" font-size="10" font-weight="700" fill="var(--text-primary)">6. Direct Backends</text>
    <text x="737" y="245" text-anchor="middle" font-size="8.9" fill="var(--text-secondary)">JVM .jar + Fiber RTS</text>
    <text x="737" y="259" text-anchor="middle" font-size="8.9" fill="var(--text-secondary)">Binary LLVM .bc / GOT</text>
    <text x="737" y="273" text-anchor="middle" font-size="8.9" fill="var(--text-secondary)">Mach-O/ELF/PE (6 ISAs)</text>
    <text x="737" y="287" text-anchor="middle" font-size="8.9" fill="var(--text-muted)">CoreCLR 10 | WasmGC</text>

    <line x1="804" y1="254" x2="814" y2="254" stroke="var(--accent-engine)" stroke-width="1.4" marker-end="url(#arr-engine)"/>

    <rect x="816" y="212" width="122" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-complete)" stroke-width="1.4"/>
    <text x="877" y="232" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">7. CAS Link / Run</text>
    <text x="877" y="248" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">CodeAtom SCC DCE</text>
    <text x="877" y="262" text-anchor="middle" font-size="9.2" fill="var(--text-secondary)">HiddenClass hot-eval</text>
    <text x="877" y="280" text-anchor="middle" font-size="8.8" font-weight="600" fill="var(--accent-complete)">-j1 == -j8 identical</text>

    <!-- CAS Short-Circuit Bypass Paths -->
    <path d="M 597 296 L 597 334 L 856 334 L 856 298" fill="none" stroke="var(--accent-complete)" stroke-width="1.6" stroke-dasharray="5 3" marker-end="url(#arr-complete)"/>
    <rect x="646" y="322" width="180" height="22" rx="11" fill="var(--pill-green-bg)" stroke="var(--pill-green-bd)"/>
    <text x="736" y="337" text-anchor="middle" font-size="9.2" font-weight="700" fill="var(--pill-green-fg)">H_mstg CAS Hit: skip codegen</text>

    <path d="M 465 296 L 465 370 L 896 370 L 896 298" fill="none" stroke="var(--accent-complete)" stroke-width="1.8" stroke-dasharray="5 3" marker-end="url(#arr-complete)"/>
    <rect x="562" y="358" width="248" height="22" rx="11" fill="var(--pill-green-bg)" stroke="var(--pill-green-bd)"/>
    <text x="686" y="373" text-anchor="middle" font-size="9.2" font-weight="700" fill="var(--pill-green-fg)">H_sem CAS Hit: skip STG + MSTG + codegen</text>

    <!-- Bottom Unified Engine Strip -->
    <rect x="22" y="396" width="916" height="50" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)" stroke-dasharray="4 3"/>
    <text x="480" y="417" text-anchor="middle" font-size="11" font-weight="700" fill="var(--text-primary)">Single Resident Engine (ghcd) — One Warm (H_sig, H_sem, H_mstg) Store &amp; .pkg-cas mmap</text>
    <text x="480" y="434" text-anchor="middle" font-size="9.8" fill="var(--text-secondary)">CLI (ghc --diagnostics=json)  |  LSP 3.17 (0 B .hie)  |  Zero-Deopt Lazy DAP (DapRuntimeGate)  |  MCP Speculative Overlays (0 B disk)</text>
  </svg>
</figure>"""


def _svg_cas_declscc() -> str:
    return """<figure class="diagram-card">
  <figcaption class="diagram-caption">Figure 3.1 — Declaration-Level SCCs (<code>DeclSCC</code>), Three-Hash Cutoff Firewall (<code>H_sig</code> / <code>H_sem</code> / <code>H_mstg</code>) &amp; <code>.pkg-cas</code> Lookup</figcaption>
  <svg class="arch-svg" viewBox="0 0 960 280" role="img" aria-label="DeclSCC and two-tier CAS hash cutoff diagram">
    <defs>
      <marker id="arr-cas" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--accent-engine)"/>
      </marker>
      <marker id="arr-hit" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--accent-complete)"/>
      </marker>
    </defs>

    <rect x="12" y="12" width="936" height="256" rx="8" fill="var(--bg-subtle)" stroke="var(--border-hairline)"/>

    <!-- Box 1: Unit DeclSCC -->
    <rect x="28" y="34" width="166" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1.3"/>
    <text x="111" y="57" text-anchor="middle" font-size="11.5" font-weight="700" fill="var(--text-primary)">Unit DeclSCC Graph</text>
    <text x="111" y="75" text-anchor="middle" font-size="10" fill="var(--text-secondary)">Wave 1: Type/Inst Seal</text>
    <text x="111" y="91" text-anchor="middle" font-size="10" fill="var(--text-secondary)">Wave 1b: PureTH Cone</text>
    <text x="111" y="107" text-anchor="middle" font-size="10" fill="var(--text-muted)">Wave 2: Cut-Point Par</text>

    <line x1="194" y1="76" x2="226" y2="76" stroke="var(--accent-engine)" stroke-width="1.5" marker-end="url(#arr-cas)"/>

    <!-- Box 2: H_sig -->
    <rect x="228" y="34" width="174" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-prod)" stroke-width="1.3"/>
    <text x="315" y="57" text-anchor="middle" font-size="11.5" font-weight="700" fill="var(--accent-prod)">H_sig Firewall</text>
    <text x="315" y="75" text-anchor="middle" font-size="10" fill="var(--text-secondary)">Exported Sig + Kind</text>
    <text x="315" y="91" text-anchor="middle" font-size="10" fill="var(--text-secondary)">forall Vis + FixityEnv</text>
    <text x="315" y="107" text-anchor="middle" font-size="9.5" fill="var(--accent-complete)">Match =&gt; 0 caller re-TC</text>

    <line x1="402" y1="76" x2="434" y2="76" stroke="var(--accent-engine)" stroke-width="1.5" marker-end="url(#arr-cas)"/>

    <!-- Box 3: H_sem -->
    <rect x="436" y="34" width="194" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1.3"/>
    <text x="533" y="57" text-anchor="middle" font-size="11.5" font-weight="700" fill="var(--accent-engine)">H_sem (Core Merkle)</text>
    <text x="533" y="75" text-anchor="middle" font-size="10" fill="var(--text-secondary)">De Bruijn alpha-norm</text>
    <text x="533" y="91" text-anchor="middle" font-size="10" fill="var(--text-secondary)">encVarRef callee H_sem</text>
    <text x="533" y="107" text-anchor="middle" font-size="9.5" fill="var(--accent-complete)">Hit =&gt; CoreSemCache</text>

    <line x1="630" y1="76" x2="662" y2="76" stroke="var(--accent-engine)" stroke-width="1.5" marker-end="url(#arr-cas)"/>

    <!-- Box 4: H_mstg -->
    <rect x="664" y="34" width="268" height="84" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)" stroke-width="1.3"/>
    <text x="798" y="57" text-anchor="middle" font-size="11.5" font-weight="700" fill="var(--accent-engine)">H_mstg (Post-MstgOpt)</text>
    <text x="798" y="75" text-anchor="middle" font-size="10" fill="var(--text-secondary)">Tarjan SCC + 1D WL Tie-Break</text>
    <text x="798" y="91" text-anchor="middle" font-size="10" fill="var(--text-secondary)">ExtRef(H_dep, idx) / MutualRef</text>
    <text x="798" y="107" text-anchor="middle" font-size="9.5" fill="var(--accent-complete)">Keyed with TargetId + ArtifactABI</text>

    <!-- Down arrows to .pkg-cas -->
    <line x1="315" y1="118" x2="315" y2="156" stroke="var(--accent-complete)" stroke-width="1.5" marker-end="url(#arr-hit)"/>
    <line x1="533" y1="118" x2="533" y2="156" stroke="var(--accent-complete)" stroke-width="1.5" marker-end="url(#arr-hit)"/>
    <line x1="798" y1="118" x2="798" y2="156" stroke="var(--accent-complete)" stroke-width="1.5" marker-end="url(#arr-hit)"/>

    <!-- Bottom: .pkg-cas v1/v2 Store -->
    <rect x="28" y="158" width="904" height="92" rx="6" fill="var(--bg-surface)" stroke="var(--accent-complete)" stroke-width="1.4"/>
    <text x="480" y="180" text-anchor="middle" font-size="12" font-weight="700" fill="var(--text-primary)">mmap .pkg-cas v1/v2 &amp; DeclSccAbiCasStore (Bit-for-Bit -j1 == -j8 Deterministic)</text>

    <rect x="44" y="192" width="194" height="44" rx="5" fill="var(--bg-subtle)" stroke="var(--border-strong)"/>
    <text x="141" y="210" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">Sec 1-2: Strings &amp; SwissTable</text>
    <text x="141" y="226" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">O(1) SymId lookup, 0 stat()</text>

    <rect x="252" y="192" width="214" height="44" rx="5" fill="var(--bg-subtle)" stroke="var(--border-strong)"/>
    <text x="359" y="210" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">Sec 3-4: Coherence &amp; 64B SCCs</text>
    <text x="359" y="226" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">Lazy TypeBlob / UnfoldingSlice</text>

    <rect x="480" y="192" width="214" height="44" rx="5" fill="var(--bg-subtle)" stroke="var(--border-strong)"/>
    <text x="587" y="210" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">Sec 5: CodeAtom / Bytecode</text>
    <text x="587" y="226" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">4-layer ArtifactABI reuse</text>

    <rect x="708" y="192" width="208" height="44" rx="5" fill="var(--bg-subtle)" stroke="var(--border-strong)"/>
    <text x="812" y="210" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">v2 Distributed Sync (S15-S18)</text>
    <text x="812" y="226" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">Bloom + SLSA + Dict + Quorum</text>
  </svg>
</figure>"""


def _svg_jvm_fiber_thunk() -> str:
    return """<figure class="diagram-card">
  <figcaption class="diagram-caption">Figure 6.1 — Explicit <code>Fiber</code> Stack, <code>VarHandle</code> + <code>RtsLock</code> Thunk State Machine (<code>ADR-0013 L1–L5</code>) &amp; Weak Hidden-Class Linking (<code>ADR-0031</code>)</figcaption>
  <svg class="arch-svg" viewBox="0 0 960 296" role="img" aria-label="JVM Fiber stack, Thunk state machine, and hidden class loader diagram">
    <defs>
      <marker id="arr-jvm" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--accent-prod)"/>
      </marker>
      <marker id="arr-warn" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--accent-active)"/>
      </marker>
    </defs>

    <!-- Left panel: Explicit Fiber Stack -->
    <rect x="12" y="12" width="300" height="272" rx="8" fill="var(--bg-subtle)" stroke="var(--accent-prod)" stroke-width="1.3"/>
    <text x="162" y="34" text-anchor="middle" font-size="11.5" font-weight="700" fill="var(--accent-prod)">Explicit Fiber Stack (Non-Load-Bearing Java Stack)</text>

    <rect x="30" y="48" width="264" height="36" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="162" y="64" text-anchor="middle" font-size="10.2" font-weight="600" fill="var(--text-primary)">$jvmDirect (&lt;=1024) / Fiber (24/256/640)</text>
    <text x="162" y="78" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">Bounce on fuel / thunk / async / alloc</text>

    <line x1="162" y1="84" x2="162" y2="104" stroke="var(--accent-prod)" stroke-width="1.4" marker-end="url(#arr-jvm)"/>

    <rect x="30" y="106" width="264" height="32" rx="5" fill="var(--bg-surface)" stroke="var(--accent-engine)"/>
    <text x="162" y="126" text-anchor="middle" font-size="10.5" font-weight="600" fill="var(--text-primary)">ThunkUpdate Frame (activeThunkDepth++)</text>

    <rect x="30" y="144" width="264" height="32" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="162" y="164" text-anchor="middle" font-size="10.5" font-weight="600" fill="var(--text-primary)">CatchFrame / MaskFrame / AtomicallyFrame</text>

    <rect x="30" y="182" width="264" height="32" rx="5" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="162" y="202" text-anchor="middle" font-size="10.5" font-weight="600" fill="var(--text-primary)">PromptFrame / CaptureFrame (cloneMyStack#)</text>

    <rect x="30" y="220" width="264" height="48" rx="5" fill="var(--bg-surface)" stroke="var(--accent-complete)"/>
    <text x="162" y="240" text-anchor="middle" font-size="10.5" font-weight="700" fill="var(--text-primary)">Dispatcher.run() Trampoline</text>
    <text x="162" y="256" text-anchor="middle" font-size="9.5" fill="var(--text-secondary)">currentCostCenterId + tailBudget (24)</text>

    <!-- Right-top panel: ADR-0013 Thunk State Machine -->
    <rect x="328" y="12" width="620" height="148" rx="8" fill="var(--bg-subtle)" stroke="var(--accent-engine)" stroke-width="1.3"/>
    <text x="638" y="34" text-anchor="middle" font-size="11.2" font-weight="700" fill="var(--accent-engine)">Lock-Free Claim + RtsLock Contended Thunk Protocol (ADR-0013 L1–L5, 0 B on Info)</text>

    <rect x="346" y="54" width="150" height="50" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="421" y="75" text-anchor="middle" font-size="10.8" font-weight="700" fill="var(--text-primary)">UNEVALUATED (0)</text>
    <text x="421" y="92" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">Static Info + free vars</text>

    <line x1="496" y1="73" x2="556" y2="73" stroke="var(--accent-prod)" stroke-width="1.5" marker-end="url(#arr-jvm)"/>
    <text x="526" y="66" text-anchor="middle" font-size="9" fill="var(--text-secondary)">CAS claim</text>

    <rect x="558" y="54" width="174" height="50" rx="6" fill="var(--bg-surface)" stroke="var(--accent-active)" stroke-width="1.3"/>
    <text x="645" y="75" text-anchor="middle" font-size="10.8" font-weight="700" fill="var(--accent-active)">BLACKHOLE (1, Fiber)</text>
    <text x="645" y="92" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">RtsLock waiters; self =&gt; &lt;&lt;loop&gt;&gt;</text>

    <!-- Revert arrow under -->
    <path d="M 605 104 Q 526 138 450 106" fill="none" stroke="var(--accent-active)" stroke-width="1.4" stroke-dasharray="4 3" marker-end="url(#arr-warn)"/>
    <text x="528" y="142" text-anchor="middle" font-size="9.3" font-weight="600" fill="var(--accent-active)">L4 token-checked owner-death revert (RtsLock) =&gt; UNEVALUATED</text>

    <line x1="732" y1="79" x2="782" y2="79" stroke="var(--accent-prod)" stroke-width="1.5" marker-end="url(#arr-jvm)"/>
    <text x="757" y="70" text-anchor="middle" font-size="9" fill="var(--text-secondary)">publish</text>

    <rect x="784" y="54" width="146" height="50" rx="6" fill="var(--bg-surface)" stroke="var(--accent-complete)" stroke-width="1.3"/>
    <text x="857" y="75" text-anchor="middle" font-size="10.8" font-weight="700" fill="var(--accent-complete)">INDIRECTION (2)</text>
    <text x="857" y="92" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">WHNF + free vars cleared</text>

    <!-- Right-bottom panel: Weak Hidden Class & FFM -->
    <rect x="328" y="176" width="620" height="108" rx="8" fill="var(--bg-subtle)" stroke="var(--border-strong)"/>
    <text x="638" y="198" text-anchor="middle" font-size="11.5" font-weight="700" fill="var(--text-primary)">Sandboxed Linking (ADR-0031) &amp; Standard JDK 25 FFM Boundary (ADR-0005)</text>

    <rect x="346" y="210" width="286" height="60" rx="6" fill="var(--bg-surface)" stroke="var(--accent-isolated)"/>
    <text x="489" y="230" text-anchor="middle" font-size="10.5" font-weight="700" fill="var(--text-primary)">CasHiddenLoader + CasLinkBootstrap</text>
    <text x="489" y="246" text-anchor="middle" font-size="9.3" fill="var(--text-secondary)">Loader.check -&gt; defineHiddenClassWithClassData(..., false)</text>
    <text x="489" y="260" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">Weak (no STRONG) =&gt; C2 fold + 0 Metaspace leak</text>

    <rect x="646" y="210" width="284" height="60" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)"/>
    <text x="788" y="230" text-anchor="middle" font-size="10.5" font-weight="700" fill="var(--text-primary)">JDK 25 FFM (NativeBootstrap / Segment)</text>
    <text x="788" y="246" text-anchor="middle" font-size="9.5" fill="var(--text-secondary)">Owner/lifetime checked, 0 JNI / 0 Unsafe</text>
    <text x="788" y="260" text-anchor="middle" font-size="9.5" fill="var(--text-muted)">Pinned Nix-flake &amp; iohk-nix crypto libraries only</text>
  </svg>
</figure>"""


def _svg_rts_toolchain_decoupling() -> str:
    """Contrast monolithic Stock GHC RTS/linker/toolchain coupling vs. decoupled .h contract + liblink + declarative toolchain."""
    return """<figure class="diagram-card">
  <figcaption class="diagram-caption">Figure 7.1 — Runtime, Linker &amp; Toolchain Decoupling: Monolithic Stock GHC Coupling vs. Minimal <code>.h</code> RTS Contract, Standalone <code>liblink</code> &amp; Declarative Platform Toolchain</figcaption>
  <svg class="arch-svg" viewBox="0 0 960 356" role="img" aria-label="Comparison between monolithic Stock GHC RTS/linker/toolchain coupling and ghc-ng decoupled .h contract, standalone liblink, and declarative toolchain">
    <defs>
      <marker id="arr-decouple" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--accent-engine)"/>
      </marker>
      <marker id="arr-bad" viewBox="0 0 10 10" refX="9" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">
        <path d="M 0 1 L 10 5 L 0 9 z" fill="var(--accent-blocked)"/>
      </marker>
    </defs>

    <!-- LEFT PANEL: Monolithic Stock GHC Coupling -->
    <rect x="12" y="12" width="456" height="332" rx="8" fill="var(--bg-subtle)" stroke="var(--accent-blocked)" stroke-width="1.3"/>
    <text x="28" y="36" font-size="11.5" font-weight="700" fill="var(--accent-blocked)">STOCK GHC 9.14 — MONOLITHIC COUPLING &amp; PROBING</text>

    <rect x="28" y="52" width="424" height="104" rx="6" fill="var(--bg-surface)" stroke="var(--accent-blocked)" stroke-dasharray="4 3"/>
    <text x="240" y="72" text-anchor="middle" font-size="11" font-weight="700" fill="var(--text-primary)">Entangled Compiler + RTS + rts/linker/</text>
    <rect x="44" y="84" width="122" height="58" rx="5" fill="var(--bg-subtle)" stroke="var(--border-strong)"/>
    <text x="105" y="106" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">ghc Compiler</text>
    <text x="105" y="122" text-anchor="middle" font-size="9" fill="var(--text-muted)">Cmm / RTS macros</text>

    <line x1="166" y1="113" x2="184" y2="113" stroke="var(--accent-blocked)" stroke-width="1.4" marker-end="url(#arr-bad)"/>

    <rect x="186" y="84" width="124" height="58" rx="5" fill="var(--bg-subtle)" stroke="var(--border-strong)"/>
    <text x="248" y="106" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">rts/linker/</text>
    <text x="248" y="122" text-anchor="middle" font-size="9" fill="var(--text-muted)">stgMallocBytes, Rts.h</text>

    <line x1="310" y1="113" x2="328" y2="113" stroke="var(--accent-blocked)" stroke-width="1.4" marker-end="url(#arr-bad)"/>

    <rect x="330" y="84" width="106" height="58" rx="5" fill="var(--bg-subtle)" stroke="var(--border-strong)"/>
    <text x="383" y="106" text-anchor="middle" font-size="10" font-weight="600" fill="var(--text-primary)">GC / Sched</text>
    <text x="383" y="122" text-anchor="middle" font-size="9" fill="var(--text-muted)">Cannot link alone</text>

    <rect x="28" y="172" width="424" height="72" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="42" y="194" font-size="10.8" font-weight="700" fill="var(--text-primary)">Fake Unit: system-cxx-std-lib in Package DB</text>
    <text x="42" y="212" font-size="9.5" fill="var(--text-secondary)">Smuggles -lc++ / -lstdc++ as a virtual Haskell package dependency;</text>
    <text x="42" y="228" font-size="9.5" fill="var(--text-muted)">breaks relocatable / cross-compilation package databases.</text>

    <rect x="28" y="258" width="424" height="72" rx="6" fill="var(--bg-surface)" stroke="var(--border-strong)"/>
    <text x="42" y="280" font-size="10.8" font-weight="700" fill="var(--text-primary)">Configure-Time Prober: ghc-toolchain</text>
    <text x="42" y="298" font-size="9.5" fill="var(--text-secondary)">Spawns host CC/LD subprocesses to guess flags into opaque settings;</text>
    <text x="42" y="314" font-size="9.5" fill="var(--text-muted)">host probe compiler disagrees with cross-target linker.</text>

    <!-- RIGHT PANEL: GHC-NG Decoupled Architecture -->
    <rect x="492" y="12" width="456" height="332" rx="8" fill="var(--bg-subtle)" stroke="var(--accent-engine)" stroke-width="1.5"/>
    <text x="508" y="36" font-size="11.5" font-weight="700" fill="var(--accent-engine)">GHC-NG — MINIMAL .h CONTRACT &amp; DECLARATIVE TOOLCHAIN</text>

    <rect x="508" y="52" width="424" height="40" rx="6" fill="var(--bg-surface)" stroke="var(--accent-prod)" stroke-width="1.3"/>
    <text x="720" y="76" text-anchor="middle" font-size="11" font-weight="700" fill="var(--accent-prod)">Compiler (ghc-ng) — Zero Private RTS Coupling</text>

    <line x1="720" y1="92" x2="720" y2="112" stroke="var(--accent-engine)" stroke-width="1.6" marker-end="url(#arr-decouple)"/>

    <!-- Minimal .h Contract Bar -->
    <rect x="508" y="114" width="424" height="32" rx="6" fill="var(--pill-green-bg)" stroke="var(--pill-green-bd)" stroke-width="1.3"/>
    <text x="720" y="134" text-anchor="middle" font-size="10.5" font-weight="700" fill="var(--pill-green-fg)">Versioned Minimal .h RTS &amp; Linker Contract (LibLink.h / RTS ABI)</text>

    <!-- Pluggable RTS + Standalone liblink -->
    <line x1="578" y1="146" x2="578" y2="164" stroke="var(--accent-engine)" stroke-width="1.3" marker-end="url(#arr-decouple)"/>
    <line x1="720" y1="146" x2="720" y2="164" stroke="var(--accent-engine)" stroke-width="1.3" marker-end="url(#arr-decouple)"/>
    <line x1="862" y1="146" x2="862" y2="164" stroke="var(--accent-engine)" stroke-width="1.3" marker-end="url(#arr-decouple)"/>

    <rect x="508" y="166" width="136" height="66" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)"/>
    <text x="576" y="186" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">Standalone liblink</text>
    <text x="576" y="202" text-anchor="middle" font-size="9" fill="var(--text-secondary)">Plain ISO C + dlfcn.h</text>
    <text x="576" y="216" text-anchor="middle" font-size="8.8" fill="var(--accent-complete)">Links vs libc only</text>

    <rect x="654" y="166" width="132" height="66" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)"/>
    <text x="720" y="186" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">Pluggable RTSs</text>
    <text x="720" y="202" text-anchor="middle" font-size="9" fill="var(--text-secondary)">Native C | JVM RTS</text>
    <text x="720" y="216" text-anchor="middle" font-size="8.8" fill="var(--text-muted)">Linear / Custom RTS</text>

    <rect x="796" y="166" width="136" height="66" rx="6" fill="var(--bg-surface)" stroke="var(--accent-engine)"/>
    <text x="864" y="186" text-anchor="middle" font-size="10.2" font-weight="700" fill="var(--text-primary)">Isolated Testing</text>
    <text x="864" y="202" text-anchor="middle" font-size="9" fill="var(--text-secondary)">Independent build</text>
    <text x="864" y="216" text-anchor="middle" font-size="8.8" fill="var(--accent-complete)">Zero Rts.h / GC roots</text>

    <!-- Declarative Platform Toolchain Plan -->
    <rect x="508" y="248" width="424" height="82" rx="6" fill="var(--bg-surface)" stroke="var(--accent-complete)" stroke-width="1.3"/>
    <text x="522" y="270" font-size="10.8" font-weight="700" fill="var(--accent-complete)">Declarative Platform Toolchain Plan (PlatformToolchain.hs)</text>
    <text x="522" y="288" font-size="9.5" fill="var(--text-secondary)">Closed target-triple table: CC/CXX/LD/AR/NM/RANLIB, merge-objs, C++ words</text>
    <text x="522" y="304" font-size="9.5" fill="var(--text-secondary)">Closed C++ vocab (-lc++, -lstdc++, -lm, -lc); zero system-cxx-std-lib unit</text>
    <text x="522" y="320" font-size="9.3" font-weight="600" fill="var(--text-primary)">Zero configure-time subprocess probing; unknown triples fail closed</text>
  </svg>
</figure>"""


SVG_DIAGRAMS: dict[str, tuple[str, str]] = {
    "lineage-concentric": (
        _svg_lineage_concentric(),
        "> **Figure 0.1 (Nested Source-Tree Lineage):**\n"
        "> - **Innermost (`stock` / `ghc-9.14`):** Unmodified upstream GHC 9.14 (Frontend, Core, STG, Cmm, NCG/LLVM, Native C RTS; differential oracle).\n"
        "> - **Middle (`stock-stable-ghc` / `stable-haskell/ghc` `stable-ghc-9.14`):** Curated stability backports, cross-compilation & toolchain hygiene, release reliability without `ghc-ng` architectural divergence.\n"
        "> - **Outer (`stable-ghc-ng-9.14` / `ghc-ng`):** Resident `ghcd` (`--lsp`/`--dap`/`--mcp`), `NativeHsCpp` + `GreenCst`, `PureTH` (zero `iserv`), `DeclSCC` + two-tier CAS (`H_sig`/`H_sem`/`H_mstg`, `.pkg-cas` v1/v2, `-j1 == -j8`), Resumable IRs + `MSTG 3.0`/`MstgOpt`, JVM `.jar`/Fiber RTS, binary LLVM `.bc`/GOT, Direct Native Mach-O/ELF/PE (6 ISAs), CoreCLR 10 & WasmGC, and CCS+JFR causal profiling.",
    ),
    "north-star-radar": (
        _svg_north_star_radar(),
        "> **Figure 0.0 (Seven-Axis Capability & Measured-Evidence Profile — `stock` + HLS vs `ghc-ng`, outward = better):**\n"
        "> 1. **Compile Time** `[Verified Arch + Boot-207]`: Zero `/tmp`, in-memory `NativeHsCpp`, binary LLVM `.bc` (zero `.ll` text), lazy `mmap` `.pkg-cas`, `DeclSCC` wave parallelism.\n"
        "> 2. **Runtime Speed** `[Measured]`: JVM Tier 1–3 warm geomean `1.46×` vs stock native (`0.72×` Tier 1 faster than native; GraalVM `1.47×`); NoFib norm `11.00×` still qualifying (`docs/reports/perf-history.json`); Phase-B `fastcc` LLVM SSA unlocks vectorization.\n"
        "> 3. **IDE / HLS Latency** `[Arch SLO | Bench Queued]`: Resident `ghcd --lsp` with `GreenCst` incremental chunks, `0 B` `.hie`/`hiedb` disk churn, `H_sig` firewall (P50 `< 2 ms` target); head-to-head `ghcd --lsp` vs upstream HLS latency benchmark queued in `TODO.md`.\n"
        "> 4. **Versatility** `[Verified Capability]`: Multi-backend `MSTG 3.0` & `CodeAtom` (JVM 25 Temurin/Graal, binary LLVM `.bc`, Direct Native 6 ISAs, CoreCLR 10, WasmGC) + cross-compilation + unified `ghcd` (`--lsp`/`--dap`/`--mcp`).\n"
        "> 5. **Security** `[Verified Capability]`: Hermetic IO-free `PureTH` (zero `iserv`, `PureThImpurityGate`), `Loader.check` sandbox, post-`TNTC` `XOM`/`PAC`/`BTI`, `.pkg-cas` v2 SLSA + `K`-of-`N` quorum, pinned Nix-flake & `iohk-nix` native libraries.\n"
        "> 6. **Build Product Size & DCE** `[Measured + Verified]`: Declaration-level `DeclSCC` / `H_mstg` reachability DCE (`CodeAtom.linkReachable`, linking only reachable SCCs instead of whole modules), `6.06×` smaller `.bc` vs `.ll`, zero `-dynamic-too` 2× bloat, `.pkg-cas` Slice-17 trained-dict LZ77+Huffman compression.\n"
        "> 7. **Caching & Reproducibility** `[Measured + Verified]`: `DeclSCC` (`H_sig`/`H_sem`/`H_mstg`) incremental reuse on Boot-207 (`207/207` invariance, `0` `.hs-boot`), zero-copy `mmap` `.pkg-cas`, `-j1 == -j8` determinism, 4-layer `ArtifactABI` reuse.",
    ),
    "pipeline-comparison": (
        _svg_pipeline_comparison(),
        "> **Figure 0.1 (Pipeline Comparison):** Stock GHC 9.14 (`cc -E` -> `ModGraph`/`iserv` -> eager `.hi` -> `Cmm`/`TNTC` -> `.ll`/`.s` -> `opt`/`llc`/`as`/`ld`) vs. `ghc-ng` (`NativeHsCpp` + `GreenCst` -> `DeclSCC` + `PureTH` -> `(H_sig, H_sem, H_mstg)` + `mmap` `.pkg-cas` -> `MSTG 3.0` Hub -> JVM 25 / Binary LLVM `.bc` + GOT / Direct Native Mach-O/ELF/PE / CoreCLR 10 / WasmGC, unified by resident `ghcd`).",
    ),
    "cas-declscc": (
        _svg_cas_declscc(),
        "> **Figure 3.1 (DeclSCC & Two-Tier CAS):** Unit `DeclSCC` Graph (Wave 1 seal / Wave 1b `PureTH` / Wave 2 cut-point parallel) -> `H_sig` firewall (0 caller re-TC) -> `H_sem` Core Merkle (`CoreSemCache`) -> `H_mstg` post-`MstgOpt` (Tarjan + 1D WL) -> `mmap` `.pkg-cas` v1/v2 (`-j1 == -j8` deterministic, Bloom/SLSA/Dict/Quorum sync).",
    ),
    "jvm-fiber-thunk": (
        _svg_jvm_fiber_thunk(),
        "> **Figure 6.1 (JVM RTS State Architecture):** Explicit `Fiber` Stack (`$jvmDirect` depth<=1024, per-kind `Fiber` bounds 24/256/640, `TAIL_BUDGET=24` -> `ThunkUpdate` / `Catch` / `Prompt` -> `Dispatcher.run()`) + `ADR-0013` (`L1–L5`, `L6` optional) Lock-Free Uncontended Claim + `RtsLock` Contended Thunk Lifecycle (`UNEVALUATED (0)` <-> `BLACKHOLE (1, Fiber)` with `L4` token-checked owner-death revert -> `INDIRECTION (2, WHNF)`) + `ADR-0031` weak hidden classes (`defineHiddenClassWithClassData(..., false)`) & `ADR-0005` JDK 25 FFM.",
    ),
    "rts-toolchain-decoupling": (
        _svg_rts_toolchain_decoupling(),
        "> **Figure 7.1 (Runtime, Linker & Toolchain Decoupling):** Stock GHC 9.14's monolithic compiler/`rts/linker/`/`Rts.h`/`stgMallocBytes` coupling, fake `system-cxx-std-lib` virtual package, and configure-time `ghc-toolchain` subprocess probing vs. `ghc-ng`'s minimal versioned `.h` RTS/linker contract (`LibLink.h`), pluggable RTS implementations, standalone ISO-C `liblink`, and fail-closed declarative target-triple toolchain plan (`PlatformToolchain.hs`).",
    ),
}


# ---------------------------------------------------------------------------
# Live data blocks (canonical variants, registry, perf, tracks, flag sprawl)
# ---------------------------------------------------------------------------


def _render_variants_table_html() -> str:
    rows = []
    for v in COMPILER_VARIANTS:
        rows.append(
            "<tr>"
            f"<td><code>{_esc(v.key)}</code></td>"
            f"<td><strong>{_esc(v.label)}</strong></td>"
            f"<td>{_esc(v.source_tree)}</td>"
            f"<td>{_esc(v.host_runtime)}</td>"
            f"<td>{_esc(v.target_output)}</td>"
            "</tr>"
        )
    return (
        '<div class="table-wrap"><table class="doc-table">'
        "<thead><tr>"
        "<th>Variant Key</th><th>Display Label</th><th>Source Tree</th>"
        "<th>Host Runtime</th><th>Output Backend</th>"
        "</tr></thead>"
        f"<tbody>{''.join(rows)}</tbody></table></div>"
    )


def _render_variants_table_md() -> str:
    lines = [
        "| Variant Key | Display Label | Source Tree | Host Runtime | Output Backend |",
        "|---|---|---|---|---|",
    ]
    for v in COMPILER_VARIANTS:
        lines.append(
            f"| `{v.key}` | {v.label} | {v.source_tree} | {v.host_runtime} | {v.target_output} |"
        )
    return "\n".join(lines)


def _status_badge_html(status: str) -> str:
    cls_map = {
        "SHIPPED": "pill-green",
        "QUALIFYING": "pill-blue",
        "IN_PROGRESS": "pill-amber",
        "ISOLATED": "pill-violet",
    }
    cls = cls_map.get(status, "pill-slate")
    return f'<span class="status-pill {cls}">{_esc(status)}</span>'


def _render_registry_html(entries: list[dict[str, Any]]) -> str:
    subsystems = sorted({e["subsystem"] for e in entries})
    statuses = ["SHIPPED", "QUALIFYING", "IN_PROGRESS", "ISOLATED"]
    sub_opts = ['<option value="">All subsystems</option>'] + [
        f'<option value="{_esc(s)}">{_esc(s)}</option>' for s in subsystems
    ]
    st_opts = ['<option value="">All statuses</option>'] + [
        f'<option value="{_esc(s)}">{_esc(s)}</option>' for s in statuses
    ]
    rows = []
    for e in entries:
        spec_paths = [p for p in e["paths"] if str(p).startswith("docs/")]
        src_paths = [p for p in e["paths"] if not str(p).startswith("docs/")]
        adr_tags = [
            tag for tag in e.get("invariants", []) if str(tag).startswith("ADR-")
        ]
        spec_items = []
        for idx, p in enumerate(spec_paths, start=1):
            spec_items.append(
                f'<a class="ref-num" href="../../{_esc(p)}" data-src-path="{_esc(p)}" '
                f'title="{_esc(p)}">{idx}</a>'
            )
        for idx, tag in enumerate(adr_tags, start=len(spec_paths) + 1):
            spec_items.append(
                f'<span class="ref-num ref-tag" title="{_esc(tag)}">{_esc(tag)}</span>'
            )
        src_items = [
            f'<a class="ref-num" href="../../{_esc(p)}" data-src-path="{_esc(p)}" '
            f'title="{_esc(p)}">{idx}</a>'
            for idx, p in enumerate(src_paths, start=1)
        ]
        ref_parts = []
        if spec_items:
            ref_parts.append(f'<strong>Spec:</strong> {", ".join(spec_items)}')
        if src_items:
            ref_parts.append(f'<strong>Source:</strong> {", ".join(src_items)}')
        refs_line = "; ".join(ref_parts)
        search_blob = " ".join(
            [
                e["id"],
                e["subsystem"],
                e["feature"],
                e["summary"],
                e["impact"],
                e["status"],
                " ".join(e["paths"]),
                " ".join(adr_tags),
            ]
        ).lower()
        rows.append(
            f'<tr class="reg-row" data-subsystem="{_esc(e["subsystem"])}" '
            f'data-status="{_esc(e["status"])}" '
            f'data-search="{_esc(search_blob)}">'
            f'<td class="col-id" rowspan="2"><code>{_esc(e["id"])}</code><div class="sub-label">{_esc(e["subsystem"])}</div></td>'
            f'<td class="col-feat"><div class="feat-title">{_esc(e["feature"])}</div>'
            f'<div class="feat-desc">{_esc(e["summary"])}</div>'
            f'<div class="feat-impact"><strong>Impact:</strong> {_esc(e["impact"])}</div></td>'
            f'<td class="col-status" rowspan="2">{_status_badge_html(e["status"])}</td>'
            "</tr>"
            f'<tr class="reg-row-meta"><td class="col-refs">{refs_line}</td></tr>'
        )
    return (
        '<div class="reg-controls" role="region" aria-label="Filter modifications registry">'
        '<input type="search" id="regSearch" class="reg-input" '
        'placeholder="Search feature, module, subsystem, or path..." aria-label="Search modifications registry"/>'
        f'<select id="regSubsystem" class="reg-select" aria-label="Filter by subsystem">{"".join(sub_opts)}</select>'
        f'<select id="regStatus" class="reg-select" aria-label="Filter by status">{"".join(st_opts)}</select>'
        '<button type="button" id="regClear" class="reg-btn">Clear</button>'
        f'<span id="regCount" class="reg-count">{len(entries)} / {len(entries)} shown</span>'
        "</div>"
        '<div class="table-wrap"><table class="doc-table reg-table" id="regTable">'
        "<thead><tr>"
        "<th>ID &amp; Subsystem</th><th>Modification / Feature &amp; Impact</th>"
        "<th>Status</th>"
        "</tr></thead>"
        f"<tbody>{''.join(rows)}</tbody></table></div>"
    )


def _render_registry_md(entries: list[dict[str, Any]]) -> str:
    lines = [
        "| ID | Subsystem | Feature | Summary & Impact | Source Modules | Status |",
        "|---|---|---|---|---|---|",
    ]
    for e in entries:
        paths = ", ".join(f"`{p}`" for p in e["paths"])
        desc = f"{e['summary']} **Impact:** {e['impact']}"
        lines.append(
            f"| `{e['id']}` | {e['subsystem']} | **{e['feature']}** | {desc} | {paths} | `{e['status']}` |"
        )
    return "\n".join(lines)


def _fmt_ratio(val: Any) -> str:
    if isinstance(val, (int, float)):
        return f"{val:.2f}x"
    return "n/a"


def _render_live_perf_html(perf_data: dict[str, Any]) -> str:
    snaps = perf_data.get("snapshots") or []
    if not snaps:
        return "<p><em>No performance snapshots available.</em></p>"
    base = snaps[0]
    latest = snaps[-1]
    bs = base.get("suite_summary") or {}
    bt = (base.get("tier_geomeans") or {}).get("warm") or {}
    ls = latest.get("suite_summary") or {}
    lt = (latest.get("tier_geomeans") or {}).get("warm") or {}
    gw = latest.get("graalvm_warm") or {}
    nf_t = latest.get("nofib_norm_summary") or {}
    nf_g = latest.get("graal_nofib_norm_summary") or {}
    rows = [
        ("Snapshot ID", f"<code>{_esc(base.get('id'))}</code>", f"<code>{_esc(latest.get('id'))}</code>"),
        ("Paired Tier 1-3 Cells", str(bs.get("paired_cells", 0)), str(ls.get("paired_cells", 0))),
        ("Temurin 25 Warm Geomean (vs Stock Native)", _fmt_ratio(bs.get("geomean_warm_ratio")), f"<strong>{_fmt_ratio(ls.get('geomean_warm_ratio'))}</strong>"),
        ("Temurin 25 Tier 1 / Tier 2 / Tier 3 Warm", f"{_fmt_ratio(bt.get('tier1'))} / {_fmt_ratio(bt.get('tier2'))} / {_fmt_ratio(bt.get('tier3'))}", f"<strong>{_fmt_ratio(lt.get('tier1'))}</strong> / {_fmt_ratio(lt.get('tier2'))} / {_fmt_ratio(lt.get('tier3'))}"),
        ("GraalVM 25 Warm Geomean (Tier 1-3)", "not measured", f"<strong>{_fmt_ratio(gw.get('geomean_ratio'))}</strong>"),
        ("Upstream NoFib Norm Geomean (Temurin / GraalVM)", "baseline fast only", f"{_fmt_ratio(nf_t.get('geomean_ratio'))} ({nf_t.get('passed', 0)}/{nf_t.get('total', 0)}) / {_fmt_ratio(nf_g.get('geomean_ratio'))} ({nf_g.get('passed', 0)}/{nf_g.get('total', 0)})"),
    ]
    body = "".join(
        f"<tr><td><strong>{k}</strong></td><td>{v1}</td><td>{v2}</td></tr>"
        for k, v1, v2 in rows
    )
    return (
        '<div class="table-wrap"><table class="doc-table">'
        "<thead><tr><th>Metric (Same-Source .hs Benchmarks)</th>"
        "<th>Pre-Wave-1 Baseline</th><th>Latest Measured Wave</th></tr></thead>"
        f"<tbody>{body}</tbody></table></div>"
    )


def _render_live_perf_md(perf_data: dict[str, Any]) -> str:
    snaps = perf_data.get("snapshots") or []
    if not snaps:
        return "_No performance snapshots available._"
    base = snaps[0]
    latest = snaps[-1]
    bs = base.get("suite_summary") or {}
    bt = (base.get("tier_geomeans") or {}).get("warm") or {}
    ls = latest.get("suite_summary") or {}
    lt = (latest.get("tier_geomeans") or {}).get("warm") or {}
    gw = latest.get("graalvm_warm") or {}
    nf_t = latest.get("nofib_norm_summary") or {}
    nf_g = latest.get("graal_nofib_norm_summary") or {}
    lines = [
        "| Metric (Same-Source `.hs` Benchmarks) | Pre-Wave-1 Baseline | Latest Measured Wave |",
        "|---|---|---|",
        f"| Snapshot ID | `{base.get('id')}` | `{latest.get('id')}` |",
        f"| Paired Tier 1-3 Cells | {bs.get('paired_cells', 0)} | {ls.get('paired_cells', 0)} |",
        f"| Temurin 25 Warm Geomean (vs Stock Native) | {_fmt_ratio(bs.get('geomean_warm_ratio'))} | **{_fmt_ratio(ls.get('geomean_warm_ratio'))}** |",
        f"| Temurin 25 Tier 1 / Tier 2 / Tier 3 Warm | {_fmt_ratio(bt.get('tier1'))} / {_fmt_ratio(bt.get('tier2'))} / {_fmt_ratio(bt.get('tier3'))} | **{_fmt_ratio(lt.get('tier1'))}** / {_fmt_ratio(lt.get('tier2'))} / {_fmt_ratio(lt.get('tier3'))} |",
        f"| GraalVM 25 Warm Geomean (Tier 1-3) | not measured | **{_fmt_ratio(gw.get('geomean_ratio'))}** |",
        f"| Upstream NoFib Norm Geomean (Temurin / GraalVM) | baseline fast only | {_fmt_ratio(nf_t.get('geomean_ratio'))} ({nf_t.get('passed', 0)}/{nf_t.get('total', 0)}) / {_fmt_ratio(nf_g.get('geomean_ratio'))} ({nf_g.get('passed', 0)}/{nf_g.get('total', 0)}) |",
    ]
    return "\n".join(lines)


def _render_live_jvm_jit_html(perf_data: dict[str, Any]) -> str:
    snaps = perf_data.get("snapshots") or []
    latest = snaps[-1] if snaps else {}
    snap_id = latest.get("id", "n/a")
    host = latest.get("host", "unknown")
    ls = latest.get("suite_summary") or {}
    lt = (latest.get("tier_geomeans") or {}).get("warm") or {}
    gw = latest.get("graalvm_warm") or {}
    nf_t = latest.get("nofib_norm_summary") or {}
    nf_g = latest.get("graal_nofib_norm_summary") or {}
    jit_cell = (
        f"<strong>Temurin 25 (HotSpot C2):</strong> {_fmt_ratio(ls.get('geomean_warm_ratio'))} Tier 1–3 warm geomean "
        f"({_fmt_ratio(lt.get('tier1'))} Tier 1), {_fmt_ratio(nf_t.get('geomean_ratio'))} NoFib norm "
        f"({nf_t.get('passed', 0)}/{nf_t.get('total', 0)}); "
        f"<strong>GraalVM 25:</strong> {_fmt_ratio(gw.get('geomean_ratio'))} Tier 1–3 warm geomean, "
        f"{_fmt_ratio(nf_g.get('geomean_ratio'))} NoFib norm ({nf_g.get('passed', 0)}/{nf_g.get('total', 0)}) "
        f"(snapshot <code>{_esc(snap_id)}</code>, host <code>{_esc(host)}</code>, "
        f"<a class=\"doc-link\" href=\"../../docs/reports/perf-history.json\" data-src-path=\"docs/reports/perf-history.json\">perf-history.json</a>)"
    )
    rows = [
        ("Physical Heap &amp; GC", "Custom generational copying/non-moving C RTS GC (<code>Hp</code> bump nursery)", "Host JVM GC (G1/ZGC/Generational) + RTS semantic reachability"),
        ("Haskell Stack", "Heap-allocated <code>StgTSO</code> stack (<code>Sp</code>)", "Explicit <code>Fiber</code> stack + bounded <code>$jvmDirect</code> (<code>1024</code>) &amp; per-kind <code>Fiber</code> bounds (<code>24/256/640</code>)"),
        ("Concurrency", "M:N green threads (<code>Capability</code> + <code>StgTSO</code>)", "M:N RTS <code>Fiber</code>s on <code>Capability</code>s (zero <code>Thread.interrupt</code> semantics)"),
        ("Native Interop", "Direct C ABI / <code>libffi</code>", "Standard JDK 25 FFM (<code>Linker</code>/<code>MemorySegment</code>) + pinned Nix-flake libraries"),
        ("JIT Tier Comparison", "Ahead-of-time NCG (<code>-fasm</code>) / LLVM", jit_cell),
    ]
    body = "".join(
        f"<tr><td><strong>{d}</strong></td><td>{s}</td><td>{j}</td></tr>"
        for d, s, j in rows
    )
    return (
        '<div class="table-wrap"><table class="doc-table">'
        "<thead><tr><th>Dimension</th><th>Stock GHC 9.14 (Native Cmm/RTS)</th>"
        "<th><code>ghc-ng</code> JVM (<code>temurin-jar</code> / <code>graal-jar</code>)</th></tr></thead>"
        f"<tbody>{body}</tbody></table></div>"
    )


def _render_live_jvm_jit_md(perf_data: dict[str, Any]) -> str:
    snaps = perf_data.get("snapshots") or []
    latest = snaps[-1] if snaps else {}
    snap_id = latest.get("id", "n/a")
    host = latest.get("host", "unknown")
    ls = latest.get("suite_summary") or {}
    lt = (latest.get("tier_geomeans") or {}).get("warm") or {}
    gw = latest.get("graalvm_warm") or {}
    nf_t = latest.get("nofib_norm_summary") or {}
    nf_g = latest.get("graal_nofib_norm_summary") or {}
    jit_cell = (
        f"**Temurin 25 (HotSpot C2):** `{_fmt_ratio(ls.get('geomean_warm_ratio'))}` Tier 1–3 warm geomean "
        f"(`{_fmt_ratio(lt.get('tier1'))}` Tier 1), `{_fmt_ratio(nf_t.get('geomean_ratio'))}` NoFib norm "
        f"({nf_t.get('passed', 0)}/{nf_t.get('total', 0)}); "
        f"**GraalVM 25:** `{_fmt_ratio(gw.get('geomean_ratio'))}` Tier 1–3 warm geomean, "
        f"`{_fmt_ratio(nf_g.get('geomean_ratio'))}` NoFib norm ({nf_g.get('passed', 0)}/{nf_g.get('total', 0)}) "
        f"(snapshot `{snap_id}`, host `{host}`, `docs/reports/perf-history.json`)"
    )
    lines = [
        "| Dimension | Stock GHC 9.14 (Native Cmm/RTS) | `ghc-ng` JVM (`temurin-jar` / `graal-jar`) |",
        "|---|---|---|",
        "| **Physical Heap & GC** | Custom generational copying/non-moving C RTS GC (`Hp` bump nursery) | Host JVM GC (G1/ZGC/Generational) + RTS semantic reachability |",
        "| **Haskell Stack** | Heap-allocated `StgTSO` stack (`Sp`) | Explicit `Fiber` stack + bounded `$jvmDirect` (`1024`) & per-kind `Fiber` bounds (`24/256/640`) |",
        "| **Concurrency** | M:N green threads (`Capability` + `StgTSO`) | M:N RTS `Fiber`s on `Capability`s (zero `Thread.interrupt` semantics) |",
        "| **Native Interop** | Direct C ABI / `libffi` | Standard JDK 25 FFM (`Linker`/`MemorySegment`) + pinned Nix-flake libraries |",
        f"| **JIT Tier Comparison** | Ahead-of-time NCG (`-fasm`) / LLVM | {jit_cell} |",
    ]
    return "\n".join(lines)


def _render_live_flag_sprawl_html(flag_data: dict[str, Any]) -> str:
    s = flag_data.get("summary") or {}
    return (
        '<div class="kpi-strip">'
        f'<div class="kpi-box"><div class="kpi-val">{_esc(s.get("total", 0))}</div><div class="kpi-lbl">Total Audited Flags</div></div>'
        f'<div class="kpi-box"><div class="kpi-val">{_esc(s.get("keep-user", 0))}</div><div class="kpi-lbl">Keep (User)</div></div>'
        f'<div class="kpi-box"><div class="kpi-val">{_esc(s.get("keep-diagnostic", 0))}</div><div class="kpi-lbl">Keep (Diagnostic)</div></div>'
        f'<div class="kpi-box"><div class="kpi-val">{_esc(s.get("retire-commit-default", 0))}</div><div class="kpi-lbl">Retire (Commit Default)</div></div>'
        f'<div class="kpi-box"><div class="kpi-val">{_esc(s.get("retire-dead", 0))}</div><div class="kpi-lbl">Retire (Dead)</div></div>'
        "</div>"
    )


def _render_live_flag_sprawl_md(flag_data: dict[str, Any]) -> str:
    s = flag_data.get("summary") or {}
    return (
        f"- **Flag-Sprawl Registry (`docs/reports/flag-sprawl-registry.json`):** "
        f"`{s.get('total', 0)}` audited switches — `{s.get('keep-user', 0)}` keep-user, "
        f"`{s.get('keep-diagnostic', 0)}` keep-diagnostic, "
        f"`{s.get('retire-commit-default', 0)}` retire-commit-default, "
        f"`{s.get('retire-dead', 0)}` retire-dead."
    )


def _clean_track_title(title: Any) -> str:
    """Strip internal governance codes (e.g. INV-QUAL-001..007, Goal 0037) from live track titles."""
    cleaned = _CLEAN_INV_RE.sub("", str(title or ""))
    cleaned = _CLEAN_GOAL_RE.sub("", cleaned)
    return _CLEAN_WS2_RE.sub(" ", cleaned).strip()


def _render_live_tracks_html(tracks_data: dict[str, Any]) -> str:
    tracks = tracks_data.get("tracks") or []
    counts: dict[str, int] = {}
    for t in tracks:
        st = str(t.get("status", "UNKNOWN"))
        counts[st] = counts.get(st, 0) + 1
    non_done = [t for t in tracks if t.get("status") != "DONE"]
    rows = []
    for t in non_done:
        st = str(t.get("status", ""))
        eng = t.get("engine_pct", 0)
        prod = t.get("prod_pct", 0)
        cls = "pill-blue" if st in ("QUALIFYING", "PROD CUTOVER") else (
            "pill-violet" if st == "ISOLATED" else "pill-amber"
        )
        rows.append(
            "<tr>"
            f"<td><code>{_esc(t.get('id'))}</code></td>"
            f"<td>{_esc(_clean_track_title(t.get('title')))}</td>"
            f'<td><span class="status-pill {cls}">{_esc(st)}</span></td>'
            f"<td>{eng}%</td>"
            f"<td>{prod}%</td>"
            "</tr>"
        )
    summary_pills = " ".join(
        f'<span class="inv-tag">{_esc(k)}: {v}</span>'
        for k, v in sorted(counts.items())
    )
    return (
        f'<p class="track-totals"><strong>{len(tracks)} Total Tracks:</strong> {summary_pills}</p>'
        '<div class="table-wrap"><table class="doc-table">'
        "<thead><tr><th>Track ID</th><th>Title</th><th>Status</th>"
        "<th>Engine %</th><th>Prod %</th></tr></thead>"
        f"<tbody>{''.join(rows)}</tbody></table></div>"
    )


def _render_live_tracks_md(tracks_data: dict[str, Any]) -> str:
    tracks = tracks_data.get("tracks") or []
    counts: dict[str, int] = {}
    for t in tracks:
        st = str(t.get("status", "UNKNOWN"))
        counts[st] = counts.get(st, 0) + 1
    non_done = [t for t in tracks if t.get("status") != "DONE"]
    summary = ", ".join(f"{k}: {v}" for k, v in sorted(counts.items()))
    lines = [
        f"**{len(tracks)} Total Tracks** ({summary}). Open / Non-`DONE` Tracks:",
        "",
        "| Track ID | Title | Status | Engine % | Prod % |",
        "|---|---|---|---|---|",
    ]
    for t in non_done:
        lines.append(
            f"| `{t.get('id')}` | {_clean_track_title(t.get('title'))} | `{t.get('status')}` | {t.get('engine_pct', 0)}% | {t.get('prod_pct', 0)}% |"
        )
    return "\n".join(lines)


# ---------------------------------------------------------------------------
# Lightweight deterministic Markdown -> HTML converter
# ---------------------------------------------------------------------------


def _inline_md_to_html(text: str, *, chapter_id: str = "") -> str:
    # Extract code spans, links, and footnote refs first so inner chars aren't mangled.
    placeholders: list[str] = []

    def _stash(html_snippet: str) -> str:
        idx = len(placeholders)
        placeholders.append(html_snippet)
        return f"\x00PH{idx}\x00"

    def _code_repl(m: re.Match[str]) -> str:
        raw = m.group(1)
        if raw.startswith("src:") and " " not in raw:
            p = raw[4:]
            return _stash(
                f'<a class="src-link" href="../../{_esc(p)}" data-src-path="{_esc(p)}">'
                f'<code class="src-ref">{_esc(p)}</code></a>'
            )
        return _stash(f"<code>{_esc(raw)}</code>")

    def _link_repl(m: re.Match[str]) -> str:
        label = m.group(1)
        target = m.group(2)
        if target.startswith(("http://", "https://", "#")):
            return _stash(f'<a class="doc-link" href="{_esc(target)}">{_esc(label)}</a>')
        return _stash(
            f'<a class="doc-link" href="../../{_esc(target)}" '
            f'data-src-path="{_esc(target)}">{_esc(label)}</a>'
        )

    def _fn_repl(m: re.Match[str]) -> str:
        fid = m.group(1)
        if not chapter_id:
            return _stash(f'<sup class="fn-sup">[{_esc(fid)}]</sup>')
        return _stash(
            f'<sup class="fn-sup" id="{_esc(chapter_id)}-ref-{_esc(fid)}">'
            f'<a class="fn-ref" href="#{_esc(chapter_id)}-fn-{_esc(fid)}">[{_esc(fid)}]</a></sup>'
        )

    work = _INLINE_CODE_RE.sub(_code_repl, text)
    work = _MD_LINK_RE.sub(_link_repl, work)
    work = _FN_REF_RE.sub(_fn_repl, work)
    work = _esc(work)
    # Bold **...** then italic *...*
    work = _INLINE_BOLD_RE.sub(r"<strong>\1</strong>", work)
    work = _INLINE_ITALIC_RE.sub(r"<em>\1</em>", work)
    for idx, snippet in enumerate(placeholders):
        work = work.replace(f"\x00PH{idx}\x00", snippet)
    return work


def _md_to_html(
    md_text: str,
    directives_html: dict[str, str],
    *,
    chapter_id: str = "",
) -> str:
    raw_lines = md_text.splitlines()
    lines: list[str] = []
    footnotes: list[tuple[str, str]] = []
    for ln in raw_lines:
        fm = _FN_DEF_RE.match(ln.strip())
        if fm:
            footnotes.append((fm.group(1), fm.group(2)))
        else:
            lines.append(ln)

    out: list[str] = []
    i = 0
    n = len(lines)
    while i < n:
        line = lines[i]
        stripped = line.strip()
        if not stripped:
            i += 1
            continue
        # Directive line {{...}}
        if stripped in directives_html:
            out.append(directives_html[stripped])
            i += 1
            continue
        # Fenced code block
        if stripped.startswith("```"):
            lang = stripped[3:].strip()
            code_lines: list[str] = []
            i += 1
            while i < n and not lines[i].strip().startswith("```"):
                code_lines.append(lines[i])
                i += 1
            i += 1  # consume closing fence
            cls = f' class="lang-{_esc(lang)}"' if lang else ""
            out.append(
                f"<pre class=\"code-block\"><code{cls}>{_esc(chr(10).join(code_lines))}</code></pre>"
            )
            continue
        # Headings ### / ####
        if stripped.startswith("#### "):
            out.append(f"<h4>{_inline_md_to_html(stripped[5:].strip(), chapter_id=chapter_id)}</h4>")
            i += 1
            continue
        if stripped.startswith("### "):
            out.append(f"<h3>{_inline_md_to_html(stripped[4:].strip(), chapter_id=chapter_id)}</h3>")
            i += 1
            continue
        # GFM Table
        if stripped.startswith("|") and i + 1 < n and _MD_TABLE_SEP_RE.match(
            lines[i + 1].strip()
        ):
            headers = [c.strip() for c in stripped.strip("|").split("|")]
            i += 2
            body_rows: list[list[str]] = []
            while i < n and lines[i].strip().startswith("|"):
                body_rows.append(
                    [c.strip() for c in lines[i].strip().strip("|").split("|")]
                )
                i += 1
            th = "".join(
                f"<th>{_inline_md_to_html(h, chapter_id=chapter_id)}</th>" for h in headers
            )
            trs = []
            for r in body_rows:
                tds = "".join(
                    f"<td>{_inline_md_to_html(c, chapter_id=chapter_id)}</td>" for c in r
                )
                trs.append(f"<tr>{tds}</tr>")
            out.append(
                '<div class="table-wrap"><table class="doc-table">'
                f"<thead><tr>{th}</tr></thead>"
                f"<tbody>{''.join(trs)}</tbody></table></div>"
            )
            continue
        # Unordered list
        if stripped.startswith("- "):
            items: list[str] = []
            while i < n and lines[i].strip().startswith("- "):
                items.append(
                    f"<li>{_inline_md_to_html(lines[i].strip()[2:].strip(), chapter_id=chapter_id)}</li>"
                )
                i += 1
            out.append(f"<ul>{''.join(items)}</ul>")
            continue
        # Ordered list
        if _MD_ORDERED_RE.match(stripped):
            items = []
            while i < n and _MD_ORDERED_RE.match(lines[i].strip()):
                item_txt = _MD_ORDERED_RE.sub("", lines[i].strip())
                items.append(f"<li>{_inline_md_to_html(item_txt, chapter_id=chapter_id)}</li>")
                i += 1
            out.append(f"<ol>{''.join(items)}</ol>")
            continue
        # Paragraph
        para_lines = [stripped]
        i += 1
        while i < n:
            nxt = lines[i].strip()
            if (
                not nxt
                or nxt.startswith("#")
                or nxt.startswith("- ")
                or nxt.startswith("```")
                or nxt.startswith("|")
                or _MD_ORDERED_RE.match(nxt)
                or nxt in directives_html
            ):
                break
            para_lines.append(nxt)
            i += 1
        out.append(
            f"<p>{_inline_md_to_html(' '.join(para_lines), chapter_id=chapter_id)}</p>"
        )

    if footnotes:
        fn_items = []
        for fid, ftext in footnotes:
            rendered = _inline_md_to_html(ftext, chapter_id="")
            back = (
                f' <a class="fn-back" href="#{_esc(chapter_id)}-ref-{_esc(fid)}" '
                f'aria-label="Back to reference {fid}">&#8617;</a>'
                if chapter_id
                else ""
            )
            fn_items.append(
                f'<li id="{_esc(chapter_id)}-fn-{_esc(fid)}">{rendered}{back}</li>'
            )
        out.append(
            '<aside class="footnotes-block" aria-label="Sources and footnotes">'
            '<div class="fn-heading">Sources &amp; Footnotes</div>'
            f'<ol class="fn-list">{"".join(fn_items)}</ol></aside>'
        )

    return "\n".join(out)


def _md_to_clean_md(
    md_text: str,
    directives_md: dict[str, str],
    *,
    chapter_id: str = "",
) -> str:
    out_lines: list[str] = []
    for line in md_text.splitlines():
        stripped = line.strip()
        if stripped in directives_md:
            out_lines.append(directives_md[stripped])
            continue
        cleaned = _SRC_TOKEN_RE.sub(r"`\1`", line)
        if chapter_id:
            fm = _FN_DEF_RE.match(cleaned.strip())
            if fm:
                cleaned = f"[^{chapter_id}-{fm.group(1)}]: {fm.group(2)}"
            else:
                cleaned = _FN_REF_RE.sub(rf"[^{chapter_id}-\1]", cleaned)
        out_lines.append(cleaned)
    return "\n".join(out_lines)


# ---------------------------------------------------------------------------
# Navigation chrome (reuses dashboard_chrome.py without modifying it)
# ---------------------------------------------------------------------------


def _render_nav() -> str:
    ids = {pid for pid, _, _ in chrome.DASHBOARD_PAGES}
    if "guide" in ids:
        return chrome.render_cockpit_nav("guide")
    pills = []
    for _, title, href in chrome.DASHBOARD_PAGES:
        pills.append(
            f'<a class="nav-pill" href="{_esc(href)}">{_esc(title)}</a>'
        )
    pills.append(
        '<a class="nav-pill active" href="ghc-ng-architecture.html" '
        'aria-current="page">Architecture</a>'
    )
    button = (
        '<button type="button" class="theme-btn" id="themeBtn" '
        'aria-label="Toggle theme" title="Toggle theme">'
        + chrome._SUN_SVG
        + chrome._MOON_SVG
        + "</button>"
    )
    return (
        '<div class="cockpit-nav-wrap">'
        '<nav class="cockpit-nav" aria-label="Dashboards">'
        + "".join(pills)
        + button
        + "</nav></div>"
    )


def _page_css() -> str:
    return """
body {
  font-family: -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, "Helvetica Neue", Arial, sans-serif;
  background: var(--bg-page);
  color: var(--text-primary);
  line-height: 1.62;
  font-size: 15px;
}
code {
  font-family: ui-monospace, SFMono-Regular, Menlo, Monaco, Consolas, monospace;
  font-size: 0.87em;
  background: var(--bg-subtle);
  padding: 1px 5px;
  border-radius: 4px;
  border: 1px solid var(--border-hairline);
}
code.src-ref {
  color: var(--accent-prod);
  background: var(--pill-blue-bg);
  border-color: var(--pill-blue-bd);
}
.manual-hero {
  border-bottom: 1px solid var(--border-hairline);
  padding-bottom: 18px;
  margin-bottom: 24px;
}
.hero-badges {
  display: flex;
  flex-wrap: wrap;
  gap: 8px;
  margin-top: 12px;
}
.manual-layout {
  display: grid;
  grid-template-columns: 260px minmax(0, 1fr);
  gap: 28px;
  align-items: start;
}
.toc-sidebar {
  position: sticky;
  top: 20px;
  background: var(--bg-surface);
  border: 1px solid var(--border-hairline);
  border-radius: 10px;
  padding: 14px 12px;
  box-shadow: var(--shadow-card);
  max-height: calc(100vh - 40px);
  overflow-y: auto;
}
.toc-title {
  font-size: 11px;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: var(--text-muted);
  padding: 0 8px 8px;
  border-bottom: 1px solid var(--border-hairline);
  margin-bottom: 8px;
}
.toc-list {
  list-style: none;
  margin: 0;
  padding: 0;
  display: flex;
  flex-direction: column;
  gap: 2px;
}
.toc-link {
  display: flex;
  align-items: baseline;
  gap: 8px;
  padding: 6px 8px;
  border-radius: 6px;
  text-decoration: none;
  color: var(--text-secondary);
  font-size: 13px;
  font-weight: 500;
  border-left: 2px solid transparent;
}
.toc-link:hover {
  background: var(--bg-hover);
  color: var(--text-primary);
}
.toc-link.active {
  background: var(--bg-subtle);
  color: var(--accent-prod);
  border-left-color: var(--accent-prod);
  font-weight: 600;
}
.toc-num {
  font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  font-size: 11px;
  color: var(--text-muted);
  flex: 0 0 auto;
}
.manual-content {
  min-width: 0;
  display: flex;
  flex-direction: column;
  gap: 24px;
}
.chapter-card {
  background: var(--bg-surface);
  border: 1px solid var(--border-hairline);
  border-radius: 10px;
  padding: 24px 28px;
  box-shadow: var(--shadow-card);
  scroll-margin-top: 18px;
}
.chapter-kicker {
  font-size: 11px;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.07em;
  color: var(--accent-engine);
  margin-bottom: 4px;
}
.chapter-card h2 {
  font-size: 20px;
  font-weight: 700;
  margin: 0 0 14px;
  padding-bottom: 10px;
  border-bottom: 1px solid var(--border-hairline);
  letter-spacing: -0.01em;
}
.chapter-card h3 {
  font-size: 16px;
  font-weight: 700;
  margin: 22px 0 8px;
  color: var(--text-primary);
}
.chapter-card h4 {
  font-size: 14px;
  font-weight: 700;
  margin: 16px 0 6px;
  color: var(--text-secondary);
}
.chapter-card p { margin: 0 0 12px; color: var(--text-primary); }
.chapter-card ul, .chapter-card ol { margin: 0 0 14px; padding-left: 22px; }
.chapter-card li { margin-bottom: 6px; }
.code-block {
  background: var(--bg-subtle);
  border: 1px solid var(--border-hairline);
  border-radius: 8px;
  padding: 12px 14px;
  overflow-x: auto;
  margin: 12px 0 16px;
}
.code-block code {
  background: transparent;
  border: none;
  padding: 0;
  font-size: 12.5px;
}
.table-wrap {
  overflow-x: auto;
  margin: 12px 0 16px;
  border: 1px solid var(--border-hairline);
  border-radius: 8px;
}
.doc-table {
  width: 100%;
  border-collapse: collapse;
  font-size: 13px;
}
.doc-table th, .doc-table td {
  text-align: left;
  padding: 9px 11px;
  border-bottom: 1px solid var(--border-hairline);
  vertical-align: top;
}
.doc-table th {
  background: var(--bg-subtle);
  font-weight: 600;
  color: var(--text-secondary);
  white-space: nowrap;
}
.doc-table tbody tr:last-child td { border-bottom: none; }
.doc-table tbody tr:hover { background: var(--bg-hover); }
.diagram-card {
  margin: 16px 0 18px;
  padding: 14px;
  background: var(--bg-page);
  border: 1px solid var(--border-hairline);
  border-radius: 8px;
}
.diagram-caption {
  font-size: 12.5px;
  font-weight: 600;
  color: var(--text-secondary);
  margin-bottom: 10px;
}
.arch-svg {
  width: 100%;
  height: auto;
  display: block;
}
.status-pill {
  display: inline-block;
  font-size: 11px;
  font-weight: 700;
  padding: 2px 8px;
  border-radius: 999px;
  border: 1px solid transparent;
  white-space: nowrap;
}
.pill-green { background: var(--pill-green-bg); color: var(--pill-green-fg); border-color: var(--pill-green-bd); }
.pill-blue { background: var(--pill-blue-bg); color: var(--pill-blue-fg); border-color: var(--pill-blue-bd); }
.pill-amber { background: var(--pill-amber-bg); color: var(--pill-amber-fg); border-color: var(--pill-amber-bd); }
.pill-slate { background: var(--pill-slate-bg); color: var(--pill-slate-fg); border-color: var(--pill-slate-bd); }
.pill-violet { background: var(--pill-violet-bg); color: var(--pill-violet-fg); border-color: var(--pill-violet-bd); }
.inv-tag {
  display: inline-block;
  font-size: 11px;
  font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
  padding: 1px 6px;
  border-radius: 4px;
  background: var(--pill-slate-bg);
  color: var(--pill-slate-fg);
  border: 1px solid var(--pill-slate-bd);
  margin: 2px 3px 2px 0;
}
.reg-controls {
  display: flex;
  flex-wrap: wrap;
  gap: 8px;
  align-items: center;
  margin: 12px 0;
  padding: 10px 12px;
  background: var(--bg-subtle);
  border: 1px solid var(--border-hairline);
  border-radius: 8px;
}
.reg-input, .reg-select {
  background: var(--bg-surface);
  color: var(--text-primary);
  border: 1px solid var(--border-strong);
  border-radius: 6px;
  padding: 6px 10px;
  font-size: 13px;
  font-family: inherit;
}
.reg-input { flex: 1 1 240px; min-width: 180px; }
.reg-btn {
  background: var(--bg-surface);
  color: var(--text-secondary);
  border: 1px solid var(--border-strong);
  border-radius: 6px;
  padding: 6px 10px;
  font-size: 12.5px;
  font-weight: 600;
  cursor: pointer;
}
.reg-btn:hover { background: var(--bg-hover); color: var(--text-primary); }
.reg-count {
  margin-left: auto;
  font-size: 12.5px;
  font-weight: 600;
  color: var(--text-muted);
}
.col-id { white-space: nowrap; }
.sub-label { font-size: 11px; color: var(--text-muted); margin-top: 3px; }
.feat-title { font-weight: 700; color: var(--text-primary); margin-bottom: 3px; }
.feat-desc { color: var(--text-secondary); margin-bottom: 4px; }
.feat-impact { font-size: 12.5px; color: var(--text-primary); }
.path-list { display: flex; flex-wrap: wrap; gap: 4px; margin-bottom: 6px; }
.path-list code { font-size: 11.5px; }
.kpi-strip {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(140px, 1fr));
  gap: 10px;
  margin: 12px 0 16px;
}
.kpi-box {
  background: var(--bg-subtle);
  border: 1px solid var(--border-hairline);
  border-radius: 8px;
  padding: 10px 12px;
}
.kpi-val { font-size: 20px; font-weight: 700; color: var(--text-primary); }
.kpi-lbl { font-size: 11.5px; color: var(--text-muted); }
.track-totals { margin: 10px 0; }
.doc-link {
  color: var(--accent-prod);
  text-decoration: none;
  border-bottom: 1px dotted var(--border-strong);
}
.doc-link:hover { text-decoration: underline; }
.src-link { text-decoration: none; }
.src-link:hover code { border-color: var(--accent-prod); }
.fn-sup { font-size: 0.72em; line-height: 0; margin-left: 1px; }
.fn-ref {
  color: var(--accent-prod);
  text-decoration: none;
  font-weight: 600;
}
.fn-ref:hover { text-decoration: underline; }
.footnotes-block {
  margin-top: 22px;
  padding-top: 12px;
  border-top: 1px solid var(--border-hairline);
  font-size: 12.5px;
  color: var(--text-secondary);
}
.fn-heading {
  font-size: 11px;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: 0.06em;
  color: var(--text-muted);
  margin-bottom: 8px;
}
.fn-list {
  margin: 0;
  padding-left: 20px;
}
.fn-list li {
  margin-bottom: 5px;
  scroll-margin-top: 24px;
}
.fn-back {
  color: var(--text-muted);
  text-decoration: none;
  margin-left: 4px;
}
.fn-back:hover { color: var(--accent-prod); }
.manual-footer {
  margin-top: 28px;
  padding-top: 14px;
  border-top: 1px solid var(--border-hairline);
  font-size: 12.5px;
  color: var(--text-muted);
  display: flex;
  justify-content: space-between;
  flex-wrap: wrap;
  gap: 8px;
}
@media (max-width: 960px) {
  .manual-layout { grid-template-columns: 1fr; }
  .toc-sidebar { position: static; max-height: none; }
}
"""


def _interactive_js() -> str:
    return """(function(){
  var search = document.getElementById("regSearch");
  var subSel = document.getElementById("regSubsystem");
  var stSel = document.getElementById("regStatus");
  var clearBtn = document.getElementById("regClear");
  var countEl = document.getElementById("regCount");
  var rows = Array.prototype.slice.call(document.querySelectorAll("#regTable tbody tr.reg-row"));

  function applyFilter() {
    if (!rows.length) return;
    var q = (search && search.value ? search.value : "").trim().toLowerCase();
    var sub = subSel ? subSel.value : "";
    var st = stSel ? stSel.value : "";
    var shown = 0;
    for (var i = 0; i < rows.length; i++) {
      var r = rows[i];
      var okSub = !sub || r.getAttribute("data-subsystem") === sub;
      var okSt = !st || r.getAttribute("data-status") === st;
      var okQ = !q || (r.getAttribute("data-search") || "").indexOf(q) !== -1;
      var vis = okSub && okSt && okQ;
      r.style.display = vis ? "" : "none";
      var meta = r.nextElementSibling;
      if (meta && meta.classList.contains("reg-row-meta")) {
        meta.style.display = vis ? "" : "none";
      }
      if (vis) shown++;
    }
    if (countEl) {
      countEl.textContent = shown + " / " + rows.length + " shown";
    }
  }

  if (search) search.addEventListener("input", applyFilter);
  if (subSel) subSel.addEventListener("change", applyFilter);
  if (stSel) stSel.addEventListener("change", applyFilter);
  if (clearBtn) {
    clearBtn.addEventListener("click", function() {
      if (search) search.value = "";
      if (subSel) subSel.value = "";
      if (stSel) stSel.value = "";
      applyFilter();
    });
  }

  var tocLinks = Array.prototype.slice.call(document.querySelectorAll(".toc-link"));
  var sections = Array.prototype.slice.call(document.querySelectorAll("section.chapter-card"));
  function setActive(id) {
    for (var i = 0; i < tocLinks.length; i++) {
      var a = tocLinks[i];
      if (a.getAttribute("href") === "#" + id) {
        a.classList.add("active");
      } else {
        a.classList.remove("active");
      }
    }
  }
  if (typeof IntersectionObserver !== "undefined" && sections.length) {
    var io = new IntersectionObserver(function(entries) {
      for (var i = 0; i < entries.length; i++) {
        if (entries[i].isIntersecting) {
          setActive(entries[i].target.id);
          break;
        }
      }
    }, { rootMargin: "-15% 0px -70% 0px", threshold: 0.01 });
    for (var j = 0; j < sections.length; j++) {
      io.observe(sections[j]);
    }
  }
  if (tocLinks.length) {
    tocLinks[0].classList.add("active");
  }
})();"""


# ---------------------------------------------------------------------------
# Build & Verify Engine
# ---------------------------------------------------------------------------


def build_manual(
    repo_root: Path, manual_dir: Path
) -> tuple[str, str, dict[str, Any]]:
    """Load chapter sources + live reports and return (html_doc, md_doc, stats)."""
    manifest = _load_json(manual_dir / "chapters.json")
    registry = _load_json(manual_dir / "registry.json")
    chapters = manifest.get("chapters")
    entries = registry.get("entries")
    if not isinstance(chapters, list) or not chapters:
        raise ValueError("chapters.json must contain a non-empty 'chapters' list")
    if not isinstance(entries, list) or not entries:
        raise ValueError("registry.json must contain a non-empty 'entries' list")

    # Live reports from repo_root
    reports_dir = repo_root / "docs" / "reports"
    perf_data = _load_json(reports_dir / "perf-history.json")
    tracks_data = _load_json(reports_dir / "project-tracks.json")
    flag_data = _load_json(reports_dir / "flag-sprawl-registry.json")

    directives_html: dict[str, str] = {
        "{{VARIANTS_TABLE}}": _render_variants_table_html(),
        "{{REGISTRY_TABLE}}": _render_registry_html(entries),
        "{{LIVE_PERF_SUMMARY}}": _render_live_perf_html(perf_data),
        "{{LIVE_JVM_JIT_COMPARISON}}": _render_live_jvm_jit_html(perf_data),
        "{{LIVE_TRACKS_STATUS}}": _render_live_tracks_html(tracks_data),
        "{{LIVE_FLAG_SPRAWL}}": _render_live_flag_sprawl_html(flag_data),
    }
    directives_md: dict[str, str] = {
        "{{VARIANTS_TABLE}}": _render_variants_table_md(),
        "{{REGISTRY_TABLE}}": _render_registry_md(entries),
        "{{LIVE_PERF_SUMMARY}}": _render_live_perf_md(perf_data),
        "{{LIVE_JVM_JIT_COMPARISON}}": _render_live_jvm_jit_md(perf_data),
        "{{LIVE_TRACKS_STATUS}}": _render_live_tracks_md(tracks_data),
        "{{LIVE_FLAG_SPRAWL}}": _render_live_flag_sprawl_md(flag_data),
    }
    for diag_id, (svg_html, md_caption) in SVG_DIAGRAMS.items():
        directives_html[f"{{{{SVG:{diag_id}}}}}"] = svg_html
        directives_md[f"{{{{SVG:{diag_id}}}}}"] = md_caption

    cited_paths: set[str] = set()
    for e in entries:
        for req_k in ("id", "subsystem", "feature", "summary", "impact", "paths", "status"):
            if req_k not in e:
                raise ValueError(f"registry entry missing required key {req_k!r}: {e}")
        if e["status"] not in VALID_STATUSES:
            raise ValueError(
                f"registry entry {e['id']} has invalid status {e['status']!r}"
            )
        if not isinstance(e["paths"], list) or not e["paths"]:
            raise ValueError(f"registry entry {e['id']} must cite at least one path")
        for p in e["paths"]:
            cited_paths.add(str(p))

    toc_items: list[str] = []
    chapter_sections_html: list[str] = []
    chapter_sections_md: list[str] = [
        "<!-- SPDX-License-Identifier: Apache-2.0 -->",
        f"# {manifest.get('title', 'GHC-NG Technical Manual')}",
        "",
        f"_{manifest.get('subtitle', '')}_",
        "",
        "> **Generated deterministically** by `scripts/render_ghc_ng_docs.py` from `docs/architecture/ghc-ng-manual/` and live repository registries. Run `python3 scripts/render_ghc_ng_docs.py --check` to verify all cited source paths, chapters, and invariants.",
        "",
        "## Table of Contents",
        "",
    ]

    seen_ids: list[str] = []
    chapter_lengths: dict[str, int] = {}

    for ch in chapters:
        cid = str(ch["id"])
        num = int(ch["num"])
        title = str(ch["title"])
        short_title = str(ch["short_title"])
        ch_file = manual_dir / str(ch["file"])
        if not ch_file.is_file():
            raise FileNotFoundError(f"chapter markdown file missing: {ch_file}")
        raw_md = ch_file.read_text(encoding="utf-8")
        seen_ids.append(cid)
        chapter_lengths[cid] = len(raw_md.strip())

        for m in _SRC_TOKEN_RE.finditer(raw_md):
            cited_paths.add(m.group(1))
        for m in _MD_LINK_RE.finditer(raw_md):
            target = m.group(2)
            if not target.startswith(("http://", "https://", "#")):
                cited_paths.add(target)

        toc_items.append(
            f'<li><a class="toc-link" href="#{_esc(cid)}">'
            f'<span class="toc-num">{num:02d}</span>'
            f"<span>{_esc(short_title)}</span></a></li>"
        )
        body_html = _md_to_html(raw_md, directives_html, chapter_id=cid)
        chapter_sections_html.append(
            f'<section class="chapter-card" id="{_esc(cid)}">'
            f'<div class="chapter-kicker">Chapter {num}</div>'
            f"<h2>{num}. {_esc(title)}</h2>"
            f"{body_html}"
            "</section>"
        )

        chapter_sections_md.append(f"- [Chapter {num} — {title}](#chapter-{num})")

    chapter_sections_md.append("")
    for ch in chapters:
        cid = str(ch["id"])
        num = int(ch["num"])
        title = str(ch["title"])
        raw_md = (manual_dir / str(ch["file"])).read_text(encoding="utf-8")
        body_md = _md_to_clean_md(raw_md, directives_md, chapter_id=cid)
        chapter_sections_md.append(f'<a id="chapter-{num}"></a>')
        chapter_sections_md.append(f"## Chapter {num} — {title}")
        chapter_sections_md.append("")
        chapter_sections_md.append(body_md)
        chapter_sections_md.append("")

    html_title = manifest.get("title", "GHC-NG Technical Manual")
    html_sub = manifest.get("subtitle", "")

    html_doc = (
        "<!DOCTYPE html>\n"
        '<html lang="en">\n'
        "<head>\n"
        '<meta charset="utf-8"/>\n'
        '<meta name="viewport" content="width=device-width, initial-scale=1"/>\n'
        f"<title>{_esc(html_title)}</title>\n"
        "<style>\n"
        + chrome.chrome_css()
        + "\n"
        + _page_css()
        + "\n</style>\n"
        "</head>\n"
        "<body>\n"
        "<script>try{if(location.protocol!=='file:')"
        "document.documentElement.setAttribute('data-live','1')"
        "}catch(e){}</script>\n"
        + _render_nav()
        + '\n<div class="cockpit-page">\n'
        '  <header class="cockpit-header manual-hero">\n'
        '    <h1><span title="stable-ghc-9.14" style="border-bottom:1px dotted var(--text-muted);cursor:help">Moritz&#x27;s GHC-NG</span> Technical Manual <span style="font-weight:400;font-size:0.72em;color:var(--text-muted)">(MoGGT manual)</span></h1>\n'
        f'    <p class="subtitle">{_esc(html_sub)}</p>\n'
        '    <div class="hero-badges">\n'
        f'      <span class="status-pill pill-blue">{len(chapters)} Chapters</span>\n'
        f'      <span class="status-pill pill-green">{len(entries)} Registry Entries</span>\n'
        f'      <span class="status-pill pill-slate">{len(cited_paths)} Verified Source Paths</span>\n'
        '      <span class="status-pill pill-slate">Companion MD: docs/architecture/GHC-NG-TECHNICAL-MANUAL.md</span>\n'
        "    </div>\n"
        "  </header>\n"
        '  <div class="manual-layout">\n'
        '    <aside class="toc-sidebar" aria-label="Chapters">\n'
        '      <div class="toc-title">Manual Chapters</div>\n'
        f'      <ul class="toc-list">{"".join(toc_items)}</ul>\n'
        "    </aside>\n"
        '    <main class="manual-content">\n'
        + "\n".join(chapter_sections_html)
        + "\n    </main>\n"
        "  </div>\n"
        '  <footer class="manual-footer">\n'
        "    <span>GHC-NG (stable-ghc-ng-9.14) Technical Manual — 100% source-grounded &amp; mechanically verified</span>\n"
        "    <span>Generator: scripts/render_ghc_ng_docs.py</span>\n"
        "  </footer>\n"
        "</div>\n"
        f"<script>{chrome.theme_toggle_js()}</script>\n"
        f"<script>{chrome.redact_toggle_js()}</script>\n"
        f"<script>{chrome.live_client_js()}</script>\n"
        f"<script>{chrome.annotate_client_js()}</script>\n"
        f"<script>{_interactive_js()}</script>\n"
        "</body>\n"
        "</html>\n"
    )

    md_doc = "\n".join(chapter_sections_md).rstrip() + "\n"

    stats = {
        "chapters": seen_ids,
        "chapter_lengths": chapter_lengths,
        "registry_count": len(entries),
        "cited_paths": sorted(cited_paths),
    }
    return html_doc, md_doc, stats


def verify_manual(
    repo_root: Path,
    manual_dir: Path,
    html_doc: str,
    md_doc: str,
    stats: dict[str, Any],
) -> list[str]:
    """Run all mechanical verification gates; return list of error strings."""
    errors: list[str] = []

    # 1. All 10 required chapters present with non-trivial prose
    seen = stats["chapters"]
    if tuple(seen) != REQUIRED_CHAPTER_IDS:
        errors.append(
            f"chapter IDs mismatch: got {seen!r}, expected {list(REQUIRED_CHAPTER_IDS)!r}"
        )
    for cid, length in stats["chapter_lengths"].items():
        if length < 300:
            errors.append(f"chapter {cid} prose too short ({length} chars < 300)")
        if f'id="{cid}"' not in html_doc:
            errors.append(f"missing HTML section anchor id={cid!r}")

    # 2. Every cited source path exists on disk under repo_root
    html_paths = set(_DATA_SRC_RE.findall(html_doc))
    all_paths = sorted(set(stats["cited_paths"]) | html_paths)
    if not all_paths:
        errors.append("no cited source paths found (expected verified repo citations)")
    for rel in all_paths:
        p = (repo_root / rel).resolve()
        try:
            p.relative_to(repo_root.resolve())
        except ValueError:
            errors.append(f"cited path escapes repo root: {rel}")
            continue
        if not p.exists():
            errors.append(f"cited source path does not exist on disk: {rel}")

    # 3. Template, hygiene, and static-HTML checks
    visible_html = _SCRIPT_STYLE_RE.sub("", html_doc)
    if _UNINTERP_RE.search(visible_html):
        errors.append("uninterpolated template token found in rendered HTML")
    if _UNINTERP_RE.search(md_doc):
        errors.append("uninterpolated template token found in rendered Markdown")
    if _BANNED_CSS_RE.search(html_doc):
        errors.append("banned CSS token (gradient / backdrop-filter) found in HTML")
    if _EXT_LINK_RE.search(html_doc):
        errors.append("external HTTP(S) script/stylesheet link found in HTML")
    if _BARE_BAD_CELL_RE.search(visible_html):
        errors.append("bare NaN/undefined/None table cell found in HTML")
    # Reader-facing prose & SVG labels must stay free of internal process jargon
    jargon_hits = sorted(set(_PROCESS_JARGON_RE.findall(visible_html)))
    if jargon_hits:
        errors.append(
            f"internal process jargon leaked into reader-facing HTML: {jargon_hits[:10]}"
        )

    # 4. Inline SVG diagrams present
    for diag_id in SVG_DIAGRAMS:
        if f"{{{{SVG:{diag_id}}}}}" in html_doc:
            errors.append(f"SVG directive not expanded: {diag_id}")
    if html_doc.count("<svg class=\"arch-svg\"") < 6:
        errors.append("expected at least 6 inline architecture SVG diagrams")

    # 5. External node --check JS validation
    js_errs = lint_html_js(html_doc, label="ghc-ng-architecture.html")
    errors.extend(js_errs)

    # 6. Determinism check (second pass must be byte-identical)
    html_doc2, md_doc2, _ = build_manual(repo_root, manual_dir)
    if html_doc != html_doc2:
        errors.append("non-deterministic HTML rendering detected across two passes")
    if md_doc != md_doc2:
        errors.append("non-deterministic Markdown rendering detected across two passes")

    return errors


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Render and verify the 10-Chapter GHC-NG Technical Manual."
    )
    parser.add_argument(
        "--repo-root",
        type=Path,
        default=_DEFAULT_REPO,
        help="Repository root directory (default: parent of scripts/)",
    )
    parser.add_argument(
        "--manual-dir",
        type=Path,
        default=None,
        help="Structured manual source dir (default: <repo>/docs/architecture/ghc-ng-manual)",
    )
    parser.add_argument(
        "--html-out",
        type=Path,
        default=None,
        help="HTML dashboard output path (default: <repo>/docs/reports/ghc-ng-architecture.html)",
    )
    parser.add_argument(
        "--md-out",
        type=Path,
        default=None,
        help="Companion Markdown output path (default: <repo>/docs/architecture/GHC-NG-TECHNICAL-MANUAL.md)",
    )
    parser.add_argument(
        "--check",
        action="store_true",
        help="Verify all chapters, source paths, JS syntax, and determinism without writing files.",
    )
    args = parser.parse_args(argv)

    repo_root = args.repo_root.resolve()
    manual_dir = (
        args.manual_dir.resolve()
        if args.manual_dir
        else repo_root / "docs" / "architecture" / "ghc-ng-manual"
    )
    html_out = (
        args.html_out.resolve()
        if args.html_out
        else repo_root / "docs" / "reports" / "ghc-ng-architecture.html"
    )
    md_out = (
        args.md_out.resolve()
        if args.md_out
        else repo_root / "docs" / "architecture" / "GHC-NG-TECHNICAL-MANUAL.md"
    )

    try:
        html_doc, md_doc, stats = build_manual(repo_root, manual_dir)
    except Exception as exc:
        print(f"render_ghc_ng_docs FAILED (build): {exc}", file=sys.stderr)
        return 1

    errors = verify_manual(repo_root, manual_dir, html_doc, md_doc, stats)
    if errors:
        for err in errors:
            print(f"render_ghc_ng_docs FAILED: {err}", file=sys.stderr)
        return 1

    if args.check:
        # Also verify on-disk outputs match if they already exist
        if html_out.is_file() and html_out.read_text(encoding="utf-8") != html_doc:
            print(
                f"render_ghc_ng_docs FAILED: stale HTML on disk at {html_out}; re-run without --check",
                file=sys.stderr,
            )
            return 1
        if md_out.is_file() and md_out.read_text(encoding="utf-8") != md_doc:
            print(
                f"render_ghc_ng_docs FAILED: stale Markdown on disk at {md_out}; re-run without --check",
                file=sys.stderr,
            )
            return 1
        print(
            f"ghc-ng-docs CHECK OK: {len(stats['chapters'])} chapters, "
            f"{stats['registry_count']} registry entries, "
            f"{len(stats['cited_paths'])} verified source paths, deterministic, js-lint OK"
        )
        return 0

    _atomic_write(html_out, html_doc)
    _atomic_write(md_out, md_doc)
    print(
        f"ghc-ng-docs RENDER OK: {html_out} ({len(html_doc)} B), "
        f"{md_out} ({len(md_doc)} B) | "
        f"{len(stats['chapters'])} chapters, {stats['registry_count']} registry entries, "
        f"{len(stats['cited_paths'])} verified source paths"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
