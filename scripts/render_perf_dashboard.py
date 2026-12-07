#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Platform-stratified perf comparison history and dashboard section.

``x86_64-linux`` (Hetzner i9-9900K, P2 idle-filler) and ``aarch64-darwin``
runners measure on different silicon, so their numbers MUST never mix in
trendlines, deltas, or headline summaries. This script reads the
``perf-history.json`` ledger (via ``perf_dashboard.load_history``,
read-only), groups snapshots by canonical platform
(``ingest_wave_results.normalize_platform``: explicit ``snapshot["platform"]``
when present, else inferred from ``snapshot["host"]``, else ``"unknown"``),
and renders:

- a **Platform Stratification** summary table (Markdown) injected into
  ``docs/reports/PERF-DASHBOARD.md`` between
  ``PLATFORM-STRATIFICATION`` markers (idempotent; other content untouched);
- a matching ``<section id="platform-stratification">`` with a platform
  selector injected into ``docs/reports/perf-dashboard.html``;
- a ``perf-dashboard.json`` payload exporting ``"platforms"`` keyed by
  canonical platform (snapshot count, latest snapshot id/host/geomean,
  same-platform delta).

Per-platform latest snapshot, trendline, and latest-vs-previous delta are
computed strictly within one platform: an ``x86_64-linux`` snapshot never
diffs against, and never overwrites, the ``aarch64-darwin`` latest. With
only ``aarch64-darwin`` snapshots present the output degrades to a single
platform row, preserving the existing dashboard meaning.

Malformed snapshots (non-object entries, garbage ``platform``/``host``
values) fall back to ``"unknown"`` and never crash rendering.
"""

from __future__ import annotations

import argparse
import json
import math
import sys
from pathlib import Path

SCRIPTS = Path(__file__).resolve().parent
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash
from ingest_wave_results import normalize_platform

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_HISTORY = ROOT / "docs" / "reports" / "perf-history.json"
DEFAULT_MD_OUT = ROOT / "docs" / "reports" / "PERF-DASHBOARD.md"
DEFAULT_HTML_OUT = ROOT / "docs" / "reports" / "perf-dashboard.html"
DEFAULT_JSON_OUT = ROOT / "docs" / "reports" / "perf-dashboard.json"

PAYLOAD_SCHEMA = "ghcjvm-perf-platform-payload-v1"

MD_START = "<!-- PLATFORM-STRATIFICATION:START -->"
MD_END = "<!-- PLATFORM-STRATIFICATION:END -->"

# Note [Platform stratification]: canonical platform derivation lives in
# ``ingest_wave_results.normalize_platform`` (single source of truth);
# this renderer only groups by it. Unknown/malformed entries land in
# ``"unknown"`` so rendering stays total over legacy ledgers.


def snapshot_platform(snap: object) -> str:
    """Canonical platform for one snapshot (never raises)."""
    if not isinstance(snap, dict):
        return "unknown"
    try:
        return normalize_platform(snap.get("platform"), snap.get("host"))
    except ValueError:
        # Hand-edited garbage in an explicit snapshot["platform"] must
        # not crash rendering; quarantine it visibly instead.
        return "unknown"


def stratify_snapshots(history: dict) -> dict[str, list[dict]]:
    """Group ledger snapshots by canonical platform (ledger order kept)."""
    groups: dict[str, list[dict]] = {}
    snapshots = history.get("snapshots", []) if isinstance(history, dict) else []
    if not isinstance(snapshots, list):
        return {}
    for snap in snapshots:
        if not isinstance(snap, dict):
            continue
        groups.setdefault(snapshot_platform(snap), []).append(snap)
    return dict(sorted(groups.items()))


def _warm_geomean(snap: dict) -> float | None:
    summary = snap.get("suite_summary")
    if not isinstance(summary, dict):
        return None
    value = summary.get("geomean_warm_ratio")
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value) or value <= 0):
        return None
    return float(value)


def platform_trendline(snaps: list[dict]) -> list[dict]:
    """Per-point ``(id, timestamp, host, warm geomean)`` trendline."""
    return [
        {
            "id": snap.get("id"),
            "timestamp": snap.get("timestamp"),
            "host": snap.get("host"),
            "geomean_warm_ratio": _warm_geomean(snap),
        }
        for snap in snaps
    ]


def platform_delta(snaps: list[dict]) -> dict | None:
    """Latest-vs-previous warm-geomean delta within ONE platform.

    Returns None when the platform has fewer than two snapshots or
    either geomean is unusable. Never diffs across platforms: callers
    pass a single platform's snapshot list.
    """
    if len(snaps) < 2:
        return None
    old, new = snaps[-2], snaps[-1]
    old_geo, new_geo = _warm_geomean(old), _warm_geomean(new)
    if old_geo is None or new_geo is None:
        return None
    return {
        "old_snapshot_id": old.get("id"),
        "new_snapshot_id": new.get("id"),
        "old_geomean_warm_ratio": old_geo,
        "new_geomean_warm_ratio": new_geo,
        "delta_pct": (new_geo - old_geo) / old_geo * 100.0,
        "log10_delta": math.log10(new_geo) - math.log10(old_geo),
    }


def platform_payload(history: dict) -> dict:
    """Dashboard payload: per-platform counts, latest, and delta."""
    groups = stratify_snapshots(history)
    platforms: dict[str, dict] = {}
    for plat, snaps in groups.items():
        latest = snaps[-1]
        latest_geo = _warm_geomean(latest)
        delta = platform_delta(snaps)
        platforms[plat] = {
            "snapshot_count": len(snaps),
            "latest_snapshot_id": latest.get("id"),
            "latest_host": latest.get("host"),
            "latest_timestamp": latest.get("timestamp"),
            "latest_geomean_warm_ratio": latest_geo,
            "previous_geomean_warm_ratio": (
                delta["old_geomean_warm_ratio"] if delta else None),
            "delta_pct_vs_previous_same_platform": (
                delta["delta_pct"] if delta else None),
            "log10_delta_vs_previous_same_platform": (
                delta["log10_delta"] if delta else None),
            "trendline": platform_trendline(snaps),
        }
    return {"schema": PAYLOAD_SCHEMA, "platforms": platforms}


def _fmt_geomean(value: object) -> str:
    if (isinstance(value, bool) or not isinstance(value, (int, float))
            or not math.isfinite(value)):
        return "n/a"
    return f"{float(value):.3f}x"


def _fmt_delta(delta: dict | None) -> str:
    if delta is None:
        return "n/a (first snapshot on this platform)"
    pct = delta["delta_pct"]
    log = delta["log10_delta"]
    sign = "+" if pct >= 0 else ""
    return (f"{sign}{pct:.2f}% (log10 {log:+.3f}) "
            f"`{delta['old_snapshot_id']}` -> `{delta['new_snapshot_id']}`")


def render_stratification_markdown(history: dict) -> str:
    """Platform Stratification Markdown section (per-platform rows)."""
    groups = stratify_snapshots(history)
    lines = [
        "## Platform Stratification",
        "",
        "_Snapshots are grouped by canonical platform (`aarch64-darwin` vs "
        "`x86_64-linux`). Trendlines and deltas are computed strictly "
        "within one platform: an `x86_64-linux` snapshot never diffs "
        "against, and never overwrites, the `aarch64-darwin` latest._",
        "",
        "| Platform | Snapshots | Latest snapshot | Host | "
        "Warm geomean | Delta vs previous (same platform) |",
        "| --- | --- | --- | --- | --- | --- |",
    ]
    if not groups:
        lines.append("| _none_ | 0 | _none_ | _none_ | n/a | n/a |")
    for plat, snaps in groups.items():
        latest = snaps[-1]
        lines.append(
            f"| `{plat}` | {len(snaps)} | `{latest.get('id')}` | "
            f"{latest.get('host')} | {_fmt_geomean(_warm_geomean(latest))} | "
            f"{_fmt_delta(platform_delta(snaps))} |")
    lines += [
        "",
        "### Per-platform trendlines (warm geomean)",
        "",
    ]
    for plat, snaps in groups.items():
        points = [
            f"`{p['id']}`: {_fmt_geomean(p['geomean_warm_ratio'])}"
            for p in platform_trendline(snaps)
        ]
        lines.append(f"- `{plat}` ({len(snaps)}): " + (
            " -> ".join(points) if points else "_no snapshots_"))
    lines.append("")
    return "\n".join(lines)


def _html_escape(text: object) -> str:
    return (str(text).replace("&", "&amp;").replace("<", "&lt;")
            .replace(">", "&gt;").replace('"', "&quot;"))


def render_stratification_html(history: dict) -> str:
    """Platform Stratification HTML section with a platform selector."""
    groups = stratify_snapshots(history)
    payload = platform_payload(history)
    options = "\n".join(
        f'      <option value="{_html_escape(plat)}">'
        f"{_html_escape(plat)} ({len(snaps)})</option>"
        for plat, snaps in groups.items())
    cards = "\n".join(
        f'''    <div class="platform-card" data-platform="{_html_escape(plat)}">
      <h3>{_html_escape(plat)} <span class="platform-count">
        {len(snaps)} snapshot(s)</span></h3>
      <p>Latest: <code>{_html_escape(snaps[-1].get("id"))}</code>
        host <code>{_html_escape(snaps[-1].get("host"))}</code>,
        warm geomean
        <strong>{_html_escape(_fmt_geomean(_warm_geomean(snaps[-1])))}</strong>.
        Delta vs previous (same platform):
        <code>{_html_escape(_fmt_delta(platform_delta(snaps)))}</code></p>
      <p class="platform-trend">Trendline:
        {" → ".join(
            _html_escape(f"{p['id']}: "
                         f"{_fmt_geomean(p['geomean_warm_ratio'])}")
            for p in platform_trendline(snaps)) if snaps else "none"}</p>
    </div>'''
        for plat, snaps in groups.items())
    return f"""<section id="platform-stratification">
  <h2>Platform Stratification</h2>
  <p>Snapshots are grouped by canonical platform
    (<code>aarch64-darwin</code> vs <code>x86_64-linux</code>).
    Trendlines and deltas are computed strictly within one platform.</p>
  <label for="platform-selector">Platform:</label>
  <select id="platform-selector" onchange="filterPlatformCards(this.value)">
    <option value="all">all ({sum(len(s) for s in groups.values())})</option>
{options}
  </select>
{cards}
  <script>
  function filterPlatformCards(value) {{
    var cards = document.querySelectorAll('#platform-stratification .platform-card');
    cards.forEach(function (card) {{
      card.style.display = (value === 'all' || card.dataset.platform === value)
        ? '' : 'none';
    }});
  }}
  </script>
</section>
<!-- platform-payload: {json.dumps(payload["platforms"])} -->"""


def inject_marked_section(text: str, section: str,
                           start: str, end: str) -> str:
    """Insert/replace a marked section (idempotent; rest untouched)."""
    block = f"{start}\n{section.rstrip()}\n{end}"
    if start in text and end in text:
        pre, _, rest = text.partition(start)
        _, _, post = rest.partition(end)
        return f"{pre}{block}{post}"
    if not text.endswith("\n"):
        text += "\n"
    return f"{text}\n{block}\n"


def inject_html_section(html: str, section: str) -> str:
    """Inject the stratification section before </body> (idempotent)."""
    block = f"  {MD_START}\n{section}\n  {MD_END}"
    if MD_START in html and MD_END in html:
        pre, _, rest = html.partition(MD_START)
        _, _, post = rest.partition(MD_END)
        return f"{pre}{block}{post}"
    if "</body>" in html:
        return html.replace("</body>", f"{block}\n</body>", 1)
    if not html.endswith("\n"):
        html += "\n"
    return f"{html}\n{block}\n"


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(
        description="Stratify perf history by canonical platform and "
                    "render the Platform Stratification dashboard section.")
    ap.add_argument("--history", type=Path, default=DEFAULT_HISTORY)
    ap.add_argument("--md-out", type=Path, default=DEFAULT_MD_OUT,
                    help="PERF-DASHBOARD.md to inject the section into")
    ap.add_argument("--html-out", type=Path, default=DEFAULT_HTML_OUT,
                    help="perf-dashboard.html to inject the section into")
    ap.add_argument("--json-out", type=Path, default=DEFAULT_JSON_OUT,
                    help="perf-dashboard.json payload to write")
    ap.add_argument("--render", action="store_true",
                    help="inject the section into --md-out/--html-out and "
                         "write --json-out (default: print the Markdown "
                         "section to stdout, changing no files)")
    args = ap.parse_args(argv)

    try:
        history = dash.load_history(args.history)
    except (OSError, ValueError) as exc:
        print(f"render_perf_dashboard: cannot load history: {exc}",
              file=sys.stderr)
        return 2

    payload = platform_payload(history)
    md_section = render_stratification_markdown(history)
    html_section = render_stratification_html(history)

    for plat, snaps in sorted(stratify_snapshots(history).items()):
        latest = snaps[-1]
        print(f"render_perf_dashboard: platform {plat}: {len(snaps)} "
              f"snapshot(s), latest {latest.get('id')} "
              f"({_fmt_geomean(_warm_geomean(latest))})")

    if not args.render:
        print(md_section)
        return 0

    if args.md_out.exists():
        md_text = args.md_out.read_text(encoding="utf-8")
    else:
        md_text = "# Managed/Native Performance Dashboard (log10 scale)\n"
    args.md_out.parent.mkdir(parents=True, exist_ok=True)
    args.md_out.write_text(
        inject_marked_section(md_text, md_section, MD_START, MD_END),
        encoding="utf-8")

    if args.html_out.exists():
        html_text = args.html_out.read_text(encoding="utf-8")
    else:
        html_text = ("<!DOCTYPE html><html><body>\n</body></html>\n")
    args.html_out.parent.mkdir(parents=True, exist_ok=True)
    args.html_out.write_text(inject_html_section(html_text, html_section),
                             encoding="utf-8")

    args.json_out.parent.mkdir(parents=True, exist_ok=True)
    args.json_out.write_text(json.dumps(payload, indent=2) + "\n",
                             encoding="utf-8")
    print(f"render_perf_dashboard: wrote {args.md_out}, {args.html_out}, "
          f"{args.json_out}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
