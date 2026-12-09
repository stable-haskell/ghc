#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Unified fail-closed cross-dashboard consistency gate (Lane 59).

Single entry point auditing all 6 cockpit dashboards — ``Project Cockpit``
(``project-dashboard``), ``Performance`` (``perf-dashboard``), ``Testsuite
Matrix`` (``testsuite-pixel-normal``), ``Estimation Model``
(``estimation-dashboard``), ``Flagship Apps`` (``flagship-dashboard``),
``Stackage Matrix`` (``stackage-dashboard``) — in one fast (~3s) pass.
Exits non-zero on any failure; prints one line per check area.

Checks (stdlib only, except the external ``node --check`` JS parser which
INV-QUAL-002 already requires for every dashboard):

1. Valid JSON receipts & snapshots: ``json.loads()`` every
   ``docs/reports/{project,estimation,flagship,stackage}-dashboard.json``,
   ``testsuite-pixel-normal.json``, ``remediation-backlog.json``,
   ``stackage-matrix-runs.json``, ``flagship-apps-status.json`` — catches
   trailing ``\\n`` literals or partial writes immediately.
2. Zero template / render bugs in all 6 HTML pages, scoped to what a user
   can actually see (``<script>`` / ``<style>`` / ``<!-- -->`` stripped):
   zero uninterpolated Python/f-string tokens (``{_name(``), zero bare
   ``None`` / ``NaN`` / ``undefined`` table cells, zero *unsigned* ``> 100%``
   percentages (signed ``+171.2%`` perf deltas are legitimate regression
   deltas, not share fractions, and are exempt).
3. JS syntax (``node --check`` via ``scripts/check_dashboard_js.py``) plus
   pixel-locked 6-tab nav: identical ``.cockpit-nav`` link order matching
   ``scripts/dashboard_chrome.py`` (``DASHBOARD_PAGES``) across all 6 pages.
4. Cross-panel mathematical & ground-truth consistency:
   ``project-dashboard.json`` (zero ``100/100`` tracks with
   ``priority != "DONE"``, zero ``priority == "DONE"`` tracks below 100%,
   zero stale DONE-track/unchecked-TODO contradictions),
   ``testsuite-pixel-normal`` Conformance Matrix (identical catalog
   denominator ``len(catalog["tests"])`` in every executed cell plus
   ``0.0 <= pct <= 100.0``, store ``catalog_sha256`` pinned to the catalog
   file), ``flagship`` / ``stackage`` dashboards (variant order matches
   ``scripts/compiler_variants.VARIANT_ORDER`` verbatim, ``PENDING`` cells
   carry empty ``samples`` — zero fabricated telemetry).
5. Freshness advisories (warnings by default, errors under
   ``--strict-freshness``): ``perf-history.json`` older than 24h, or
   ``project-dashboard.json`` with ``remotes.probed == False``.

Usage::

    python3 scripts/check_all_dashboards.py
    python3 scripts/check_all_dashboards.py --repo-root .
    python3 scripts/check_all_dashboards.py --strict-freshness
"""

from __future__ import annotations

import argparse
import hashlib
import json
import re
import shutil
import sys
import time
from pathlib import Path

try:
    from scripts.dashboard_chrome import DASHBOARD_PAGES
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    try:
        from dashboard_chrome import DASHBOARD_PAGES
    except ImportError:
        DASHBOARD_PAGES = (
            ("project", "Project Cockpit", "project-dashboard.html"),
            ("perf", "Performance", "perf-dashboard.html"),
            ("testsuite", "Testsuite Matrix",
             "testsuite-pixel-normal.html"),
            ("estimation", "Estimation Model",
             "estimation-dashboard.html"),
            ("flagship", "Flagship Apps", "flagship-dashboard.html"),
            ("stackage", "Stackage Matrix", "stackage-dashboard.html"),
        )

try:
    from scripts.compiler_variants import VARIANT_ORDER
except ImportError:
    try:
        from compiler_variants import VARIANT_ORDER
    except ImportError:
        VARIANT_ORDER = ()

try:
    from scripts.check_dashboard_js import lint_html_js, lint_many_html
except ImportError:
    try:
        from check_dashboard_js import lint_html_js, lint_many_html
    except ImportError:
        lint_html_js = None  # type: ignore[assignment]
        lint_many_html = None  # type: ignore[assignment]

# Note [Gate import discipline]: the renderers offer the same importable
# ground-truth helpers (``track_todo_contradictions``); the gate re-implements
# the two one-line predicates it needs instead of importing the 4000-line
# project renderer so this fast gate never pays a heavy import.
REPO = Path(__file__).resolve().parents[1]
REPORTS = Path("docs") / "reports"

JSON_RECEIPTS: tuple[str, ...] = (
    "project-dashboard.json",
    "estimation-dashboard.json",
    "flagship-dashboard.json",
    "stackage-dashboard.json",
    "testsuite-pixel-normal.json",
    "remediation-backlog.json",
    "stackage-matrix-runs.json",
    "flagship-apps-status.json",
)

HTML_PAGES: tuple[str, ...] = (
    "project-dashboard.html",
    "perf-dashboard.html",
    "testsuite-pixel-normal.html",
    "estimation-dashboard.html",
    "flagship-dashboard.html",
    "stackage-dashboard.html",
    "ghc-ng-architecture.html",
)

EXPECTED_NAV_HREFS: tuple[str, ...] = tuple(
    page[2] for page in DASHBOARD_PAGES)

_UNINTERPOLATED_RE = re.compile(r"\{_[A-Za-z_]")
_BARE_CELL_RE = re.compile(
    r"<t[dh][^>]*>\s*(None|NaN|undefined)\s*</t[dh]\s*>")
# Signed deltas (``+171.2%``/``-49.1%`` perf regression deltas) are exempt:
# only an *unsigned* share fraction above 100% is a render bug.
_UNSIGNED_PCT_RE = re.compile(r"([+\-−]?)(\d+(?:\.\d+)?)%")
_CATALOG_CELL_RE = re.compile(
    r"([\d,]+)\s*/\s*([\d,]+)\s*catalog tests")
_BOLD_PCT_RE = re.compile(r"<b>([\d.]+)%</b>")
_NAV_RE = re.compile(
    r'<nav[^>]*class="[^"]*cockpit-nav[^"]*"[^>]*>(.*?)</nav>',
    re.IGNORECASE | re.DOTALL)
_HREF_RE = re.compile(r'href="([^"]+)"')
_SCRIPT_RE = re.compile(r"<script\b.*?</script\s*>",
                        re.IGNORECASE | re.DOTALL)
_STYLE_RE = re.compile(r"<style\b.*?</style\s*>",
                       re.IGNORECASE | re.DOTALL)
_COMMENT_RE = re.compile(r"<!--.*?-->", re.DOTALL)

CATALOG_REL = Path("docs") / "testing" / "testsuite-catalog.json"
PERF_HISTORY_REL = REPORTS / "perf-history.json"
PROJECT_JSON_REL = REPORTS / "project-dashboard.json"


def visible_text(html_text: str) -> str:
    """Strip script/style/comments: what a user can actually see."""
    text = _SCRIPT_RE.sub("", html_text)
    text = _STYLE_RE.sub("", text)
    return _COMMENT_RE.sub("", text)


def check_json_receipts(repo: Path) -> list[str]:
    """json.loads() every receipt/snapshot; fail closed on any error."""
    problems: list[str] = []
    for name in JSON_RECEIPTS:
        path = repo / REPORTS / name
        try:
            raw = path.read_text(encoding="utf-8")
        except OSError as exc:
            problems.append(f"json: {name}: unreadable: {exc}")
            continue
        try:
            json.loads(raw)
        except ValueError as exc:
            problems.append(f"json: {name}: invalid JSON: {exc}")
    return problems


def check_html_hygiene(page: str, html_text: str) -> list[str]:
    """Zero render bugs in visible HTML (see module docstring scoping)."""
    problems: list[str] = []
    vis = visible_text(html_text)
    uninterp = _UNINTERPOLATED_RE.search(vis)
    if uninterp:
        token = uninterp.group(0)
        problems.append(
            f"html: {page}: uninterpolated template token {token!r}")
    for cell in _BARE_CELL_RE.findall(vis):
        problems.append(
            f"html: {page}: bare {cell} table cell in visible HTML")
    for sign, pct in _UNSIGNED_PCT_RE.findall(vis):
        if not sign and float(pct) > 100:
            problems.append(
                f"html: {page}: unsigned percentage > 100%: {pct}%")
    return problems


def check_js_syntax(repo: Path,
                    html_cache: dict[str, str] | None = None) -> list[str]:
    """node --check every inline script block across all 6 dashboards.

    When ``html_cache`` (page name -> text) is given, pages are linted
    from memory instead of re-reading them from disk; missing entries
    fall back to a disk read with identical diagnostics.
    """
    if lint_html_js is None and lint_many_html is None:
        return ["js: check_dashboard_js linter unavailable, "
                "refusing to pass JS gate blind"]
    # Note [Single node invocation for the whole gate]: linting per page
    # spawned one batched `node` process per dashboard (7 spawns, each
    # with its own 90s timeout), so a loaded fleet could stretch the gate
    # past any caller timeout. `lint_many_html` parses every page's
    # blocks in ONE node invocation with identical diagnostics; the
    # per-page path remains only for linters without the batch API.
    texts: dict[str, str] = {}
    problems_by_page: dict[str, list[str]] = {}
    for page in HTML_PAGES:
        if html_cache is not None and page in html_cache:
            texts[page] = html_cache[page]
        else:
            path = repo / REPORTS / page
            try:
                texts[page] = path.read_text(encoding="utf-8")
            except OSError as exc:
                problems_by_page[page] = [f"js: {page}: unreadable: {exc}"]
    problems: list[str] = []
    if lint_many_html is not None:
        pairs = [(page, texts[page]) for page in HTML_PAGES if page in texts]
        if pairs and shutil.which("node") is None:
            # Fail closed exactly as the per-page linter did, including
            # pages whose inline blocks happen to be empty.
            for page, _text in pairs:
                problems_by_page[page] = [
                    f"js: {page}: 'node' binary not found for JS syntax "
                    "check"]
        elif pairs:
            try:
                grouped = lint_many_html(pairs)
            except Exception as exc:  # fail closed: crashing lint
                for page, _text in pairs:
                    problems_by_page[page] = [
                        f"js: {page}: lint crashed: {exc}"]
            else:
                for page, _text in pairs:
                    errs = grouped.get(page, [])
                    if errs:
                        problems_by_page[page] = [
                            f"js: {page}: {err}" for err in errs]
    else:
        for page, html_text in texts.items():
            try:
                errors = lint_html_js(html_text, label=page)  # type: ignore[misc]
            except Exception as exc:  # fail closed: a crashing lint
                problems_by_page[page] = [f"js: {page}: lint crashed: {exc}"]
                continue
            if errors:
                problems_by_page[page] = [
                    f"js: {page}: {err}" for err in errors]
    for page in HTML_PAGES:
        problems.extend(problems_by_page.get(page, []))
    return problems


def check_nav_order(repo: Path,
                    html_cache: dict[str, str] | None = None) -> list[str]:
    """Identical 6-tab .cockpit-nav link order on every page.

    When ``html_cache`` (page name -> text) is given, pages are checked
    from memory instead of re-reading them from disk; missing entries
    fall back to a disk read with identical diagnostics.
    """
    problems: list[str] = []
    for page in HTML_PAGES:
        if html_cache is not None and page in html_cache:
            html_text = html_cache[page]
        else:
            path = repo / REPORTS / page
            try:
                html_text = path.read_text(encoding="utf-8")
            except OSError as exc:
                problems.append(f"nav: {page}: unreadable: {exc}")
                continue
        match = _NAV_RE.search(html_text)
        if not match:
            problems.append(f"nav: {page}: no .cockpit-nav block found")
            continue
        hrefs = tuple(_HREF_RE.findall(match.group(1)))
        if hrefs != EXPECTED_NAV_HREFS:
            problems.append(
                f"nav: {page}: link order {list(hrefs)} != "
                f"canonical {list(EXPECTED_NAV_HREFS)}")
    return problems


def check_project_math(snapshot: dict) -> list[str]:
    """100/100 <=> DONE priority, zero stale DONE/unchecked-TODO links."""
    problems: list[str] = []
    tracks = snapshot.get("tracks", [])
    if not isinstance(tracks, list):
        return ["project: tracks is not a list"]
    for track in tracks:
        if not isinstance(track, dict):
            problems.append("project: track entry is not an object")
            continue
        tid = track.get("id", "?")
        try:
            lo = min(float(track.get("engine_pct", -1)),
                     float(track.get("prod_pct", -1)))
        except (TypeError, ValueError):
            problems.append(f"project: {tid}: non-numeric engine/prod pct")
            continue
        pri = str(track.get("priority", ""))
        if lo >= 100 and pri != "DONE":
            problems.append(
                f"project: {tid}: 100/100 track with priority {pri!r} "
                f"(must be DONE)")
        if pri == "DONE" and lo < 100:
            problems.append(
                f"project: {tid}: priority DONE but pct {lo} < 100")
    if "ground_truth_audit" not in snapshot or not isinstance(
            snapshot.get("ground_truth_audit"), dict):
        problems.append("project: ground_truth_audit section missing")
    else:
        audit = snapshot["ground_truth_audit"]
        for tid in audit.get("full_100_non_done", []) or []:
            problems.append(
                f"project: audit lists 100/100 non-DONE track {tid}")
        for tid in audit.get("done_below_100", []) or []:
            problems.append(
                f"project: audit lists DONE track below 100%: {tid}")
        for entry in audit.get("done_todo_contradictions", []) or []:
            track = entry.get("track", "?") if isinstance(
                entry, dict) else entry
            problems.append(
                f"project: DONE track {track} contradicts an unchecked "
                f"TODO.md item")
    # Note [Independent TODO cross-check]: recompute the DONE-track linkage
    # from the snapshot's own tracks + todo.open_items so a stale or
    # hand-edited audit section can never hide a contradiction.
    todo = snapshot.get("todo", {})
    open_items = todo.get("open_items", []) if isinstance(todo, dict) else []
    # Single pass over open items: precompute each item's searchable blob
    # once instead of rebuilding it for every DONE track (O(T*O) -> O(T+O)).
    blobs: list[tuple[str, str]] = []
    for item in open_items:
        if not isinstance(item, dict):
            continue
        blobs.append((
            (str(item.get("title", "")) + " "
             + str(item.get("section", ""))).lower(),
            str(item.get("title", ""))[:80],
        ))
    for track in tracks:
        if not isinstance(track, dict) or track.get("status") != "DONE":
            continue
        keys = [str(track.get("id", "")).lower()]
        short = str(track.get("short_title") or "").lower()
        if len(short) >= 6:
            keys.append(short)
        keys = [k for k in keys if k]
        for blob, short_title in blobs:
            if any(k in blob for k in keys):
                problems.append(
                    f"project: DONE track {track.get('id')} contradicts "
                    f"unchecked TODO.md item "
                    f"{short_title!r}")
                break
    return problems


def _load_snapshot_json(repo: Path, name: str,
                        problems: list[str]) -> dict | None:
    try:
        return json.loads((repo / REPORTS / name).read_text(
            encoding="utf-8"))
    except (OSError, ValueError) as exc:
        problems.append(f"json: {name}: cannot load for math gate: {exc}")
        return None


def check_pixel_matrix(repo: Path,
                       html_cache: dict[str, str] | None = None) -> list[str]:
    """Conformance Matrix: one catalog denominator, pct in [0, 100]."""
    problems: list[str] = []
    try:
        # Single read: parse and hash the same bytes instead of reading
        # the catalog file twice.
        catalog_raw = (repo / CATALOG_REL).read_bytes()
        catalog = json.loads(catalog_raw.decode("utf-8"))
        catalog_len = len(catalog["tests"])
    except (OSError, ValueError, KeyError, TypeError) as exc:
        return [f"pixel: cannot load catalog {CATALOG_REL}: {exc}"]
    store = _load_snapshot_json(repo, "testsuite-pixel-normal.json",
                                problems)
    if store is None:
        return problems
    if not isinstance(store.get("runs"), list) or not store["runs"]:
        problems.append("pixel: run store has no runs")
    pinned = store.get("catalog_sha256", "")
    actual = hashlib.sha256(catalog_raw).hexdigest()
    if pinned and pinned != actual:
        problems.append(
            "pixel: catalog_sha256 does not match "
            f"{CATALOG_REL} (stale catalog pin)")
    pixel_page = "testsuite-pixel-normal.html"
    if html_cache is not None and pixel_page in html_cache:
        html_text = html_cache[pixel_page]
    else:
        try:
            html_text = (repo / REPORTS / pixel_page).read_text(
                             encoding="utf-8")
        except OSError as exc:
            return problems + [f"pixel: HTML unreadable: {exc}"]
    vis = visible_text(html_text)
    denoms = {_strip_int(d) for _, d in _CATALOG_CELL_RE.findall(vis)}
    if denoms and denoms != {catalog_len}:
        problems.append(
            f"pixel: conformance denominators {sorted(denoms)} != "
            f"catalog len {catalog_len}")
    for pct_raw in _BOLD_PCT_RE.findall(vis):
        try:
            pct = float(pct_raw)
        except ValueError:
            problems.append(f"pixel: non-numeric pct {pct_raw!r}")
            continue
        if not 0.0 <= pct <= 100.0:
            problems.append(f"pixel: conformance pct out of range: "
                            f"{pct_raw}%")
    return problems


def _strip_int(text: str) -> int:
    return int(text.replace(",", ""))


def _cells_with_status(node: object,
                       _out: list[dict] | None = None) -> list[dict]:
    """Every dict carrying both ``status`` and ``samples`` keys.

    Single-pass accumulation into one list instead of quadratic
    per-level list copies.
    """
    found = _out if _out is not None else []
    if isinstance(node, dict):
        if "status" in node and "samples" in node:
            found.append(node)
        for value in node.values():
            _cells_with_status(value, found)
    elif isinstance(node, list):
        for value in node:
            _cells_with_status(value, found)
    return found


def check_variant_dashboards(repo: Path) -> list[str]:
    """Variant order == VARIANT_ORDER; PENDING cells have empty samples."""
    problems: list[str] = []
    for name in ("flagship-dashboard.json", "stackage-dashboard.json"):
        snapshot = _load_snapshot_json(repo, name, problems)
        if snapshot is None:
            continue
        variants = snapshot.get("variants", [])
        keys: list[str] = []
        for variant in variants:
            keys.append(variant.get("key") if isinstance(variant, dict)
                        else str(variant))
        if VARIANT_ORDER and tuple(keys) != tuple(VARIANT_ORDER):
            problems.append(
                f"variants: {name}: order {keys} != canonical "
                f"{list(VARIANT_ORDER)}")
        for cell in _cells_with_status(snapshot):
            if cell.get("status") == "PENDING" and cell.get("samples"):
                label = cell.get("label", cell.get("note", "?"))
                problems.append(
                    f"variants: {name}: PENDING cell {str(label)[:60]!r} "
                    f"carries fabricated telemetry samples")
    return problems


def check_freshness(repo: Path) -> list[str]:
    """Freshness advisories: warnings (errors under --strict-freshness)."""
    advisories: list[str] = []
    try:
        age_h = (time.time() - (repo / PERF_HISTORY_REL).stat().st_mtime) \
            / 3600.0
        if age_h > 24:
            advisories.append(
                f"freshness: perf-history.json is {age_h:.1f}h old (> 24h)")
    except OSError as exc:
        advisories.append(f"freshness: perf-history.json stat failed: {exc}")
    snapshot = _load_snapshot_json(repo, "project-dashboard.json", [])
    if snapshot is None:
        advisories.append("freshness: project-dashboard.json unreadable")
    elif isinstance(snapshot.get("remotes"), dict) and \
            snapshot["remotes"].get("probed") is False:
        advisories.append(
            "freshness: project-dashboard.json remotes.probed == False")
    return advisories


def audit_repo(repo: Path,
               strict_freshness: bool = False) -> tuple[list[str],
                                                       list[str]]:
    """Run every gate area; return (errors, warnings)."""
    errors: list[str] = []
    errors.extend(check_json_receipts(repo))
    html_cache: dict[str, str] = {}
    for page in HTML_PAGES:
        try:
            html_cache[page] = (repo / REPORTS / page).read_text(
                encoding="utf-8")
        except OSError as exc:
            errors.append(f"html: {page}: unreadable: {exc}")
    for page, html_text in html_cache.items():
        errors.extend(check_html_hygiene(page, html_text))
    # Single-read HTML: the JS and nav gates lint the cached texts instead
    # of re-reading every page from disk (identical diagnostics).
    errors.extend(check_js_syntax(repo, html_cache))
    errors.extend(check_nav_order(repo, html_cache))
    snapshot = _load_snapshot_json(repo, "project-dashboard.json", errors)
    if snapshot is not None:
        errors.extend(check_project_math(snapshot))
    errors.extend(check_pixel_matrix(repo, html_cache))
    errors.extend(check_variant_dashboards(repo))
    freshness = check_freshness(repo)
    if strict_freshness:
        errors.extend(freshness)
        return errors, []
    return errors, freshness


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(
        description="Unified fail-closed cross-dashboard consistency gate.")
    parser.add_argument("--repo-root", default=".")
    parser.add_argument("--strict-freshness", action="store_true",
                        help="freshness advisories become errors")
    args = parser.parse_args(argv)
    repo = Path(args.repo_root).resolve()
    errors, warnings = audit_repo(repo,
                                  strict_freshness=args.strict_freshness)
    for warning in warnings:
        print(f"warning: {warning}")
    if errors:
        print("check_all_dashboards FAILED:")
        for problem in errors:
            print(f"- {problem}")
        return 1
    print(f"check_all_dashboards OK (6 dashboards, {len(warnings)} "
          f"freshness advisories)")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
