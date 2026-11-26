# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Longitudinal upstream-GHC testsuite pixel matrix (``commits x tests``).

One test is one pixel.  Facets of the ``(commits x tests x ways x targets)``
hypercube are rendered as strictly 2D rasters indexed by ``(target, way)``.

Subcommands: ``ingest``, ``render``, ``diff-facets``, ``diff-commits``,
``render-html``, ``update-catalog``, ``stats``.  Standard library only.
"""

from __future__ import annotations

import argparse
import base64
import gzip
import hashlib
import html
import json
import struct
import subprocess
import sys
import zlib
from datetime import datetime, timezone
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from testsuite_t_parser import parse_t_file  # noqa: E402

SCHEMA = 1

# Pixel color semantics: 1 test x 1 commit = 1 RGB pixel.
RGB = {
    "PASS": (0x22, 0xC5, 0x5E),
    "FAIL": (0xEF, 0x44, 0x44),
    "EXPECTED_BROKEN": (0xF5, 0x9E, 0x0B),
    "UNEXPECTED_PASS": (0x06, 0xB6, 0xD4),
    "BLOCKED": (0xA8, 0x55, 0xF7),
    "SKIPPED": (0x33, 0x41, 0x55),
    "NOT_RUN": (0x0F, 0x17, 0x2A),
}
STATUSES = tuple(RGB)

# Viewer legend: one line per coarse status.  Swatches are derived from
# ``RGB`` at render time so the legend always matches the canvas pixels.
STATUS_DESCRIPTIONS = {
    "PASS": "test compiled & matched expected output/behavior",
    "FAIL": "test failed (compile error, runtime error, or output/stderr mismatch)",
    "EXPECTED_BROKEN": "marked expect_broken in upstream .T",
    "UNEXPECTED_PASS": "marked expect_broken upstream but passed",
    "BLOCKED": "requires harness features outside standalone .T runner "
               "(e.g. Makefile/GHCi/multi-stage)",
    "SKIPPED": "skipped by platform/way predicate",
    "NOT_RUN": "not executed in this run",
}


def _commit_subject(commit):
    """Resolve a commit's subject line via local git; ``""`` on any miss.

    ``UNBOUND:`` pseudo-commits and hashes unknown to the local clone
    (shallow worktrees, partial fetches) degrade to an empty string so a
    missing object never breaks the standalone viewer build.
    """
    if not commit or commit.startswith("UNBOUND:") or commit == "UNKNOWN":
        return ""
    try:
        out = subprocess.run(
            ["git", "log", "-1", "--format=%s", commit],
            capture_output=True, text=True, timeout=10, check=False)
    except (OSError, subprocess.SubprocessError):
        return ""
    if out.returncode != 0:
        return ""
    return (out.stdout or "").strip().splitlines()[0] if out.stdout.strip() else ""

# Fine-grained run-store verdicts keep a category prefix (``FAIL:COMPILE``,
# ``FAIL:COMPILE_TIMEOUT``, ``BLOCKED:SPAWN_FAILED``, ``SKIPPED:WAY_NA``,
# ...).  Every raster/HTML/stats consumer buckets them through
# :func:`canonical_status` so the coarse legend stays intact and
# genuinely unknown strings fail closed instead of rendering silently.
_COARSE_HEADS = ("FAIL", "BLOCKED", "SKIPPED")


def canonical_status(status):
    """Bucket a run-store status to its coarse legend entry.

    Coarse statuses pass through verbatim; ``FAIL:*``/``BLOCKED:*``/
    ``SKIPPED:*`` sub-statuses map to their head (``FAIL:COMPILE`` ->
    ``FAIL``).  Anything else -- a genuinely unknown string, a
    non-string, or a prefixed status outside the three refinable
    categories -- raises ``ValueError`` so corrupt stores fail closed
    instead of landing on a wrong pixel.
    """
    if isinstance(status, str):
        if status in RGB:
            return status
        head, sep, tail = status.partition(":")
        # A refinable verdict needs a non-empty reason after the colon;
        # a bare "FAIL:" is malformed, not a coarse FAIL.
        if sep and tail and head in _COARSE_HEADS:
            return head
    raise ValueError("unknown test status %r" % (status,))

DIFF_RGB = {
    "same": (0x1E, 0x29, 0x3B),
    "regression": (0xFF, 0x2D, 0x78),   # PASS -> FAIL
    "fix": (0x10, 0xB9, 0x81),          # FAIL -> PASS
    "changed": (0xF5, 0x9E, 0x0B),      # any other status change
    "uncovered": (0x33, 0x41, 0x55),    # involving NOT_RUN
}

TARGETS = ("jvm", "jvm-temurin25", "jvm-graal25", "jvm-pure", "clr-net10",
           "clr-nativeaot", "llvm-bc", "ncg-x86_64", "ncg-aarch64",
           "ncg-armv7a", "stock-ghc-oracle")

GHCI_WAYS = ("ghci", "ghci-opt")


# --------------------------------------------------------------------------
# Catalog I/O
# --------------------------------------------------------------------------

def load_catalog(path):
    """Load a catalog file; return ``(catalog, by_id)``."""
    catalog = json.loads(Path(path).read_text(encoding="utf-8"))
    by_id = {t["id"]: t for t in catalog["tests"]}
    return catalog, by_id


def column_index(catalog):
    """Map ``canonical_id -> column_index`` in stored order."""
    return {t["id"]: i for i, t in enumerate(catalog["tests"])}


def catalog_columns(catalog):
    """Column metadata parallel to raster x-axis: one entry per test."""
    return catalog["tests"]


# --------------------------------------------------------------------------
# Pure-stdlib PNG codec (24-bit RGB, filter 0)
# --------------------------------------------------------------------------

def _chunk(ctype, data):
    body = ctype + data
    return struct.pack(">I", len(data)) + body + struct.pack(
        ">I", zlib.crc32(body) & 0xFFFFFFFF)


def encode_png_rgb(width, height, rows):
    """Encode *rows* (height x width x 3 ints) as a 24-bit RGB PNG."""
    if width <= 0 or height <= 0:
        raise ValueError("raster dimensions must be positive")
    if len(rows) != height:
        raise ValueError("row count %d != height %d" % (len(rows), height))
    raw = bytearray()
    for row in rows:
        if len(row) != width:
            raise ValueError("row width %d != %d" % (len(row), width))
        raw.append(0)
        for px in row:
            raw.extend(px)
    ihdr = struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0)
    return (b"\x89PNG\r\n\x1a\n" + _chunk(b"IHDR", ihdr)
            + _chunk(b"IDAT", zlib.compress(bytes(raw), 9))
            + _chunk(b"IEND", b""))


def decode_png_rgb(blob):
    """Decode a PNG written by :func:`encode_png_rgb`; return ``(w, h, rows)``."""
    if blob[:8] != b"\x89PNG\r\n\x1a\n":
        raise ValueError("not a PNG")
    pos, w, h, ctype, idat = 8, None, None, None, bytearray()
    while pos < len(blob):
        (length,) = struct.unpack(">I", blob[pos:pos + 4])
        ctype = blob[pos + 4:pos + 8]
        data = blob[pos + 8:pos + 8 + length]
        if ctype == b"IHDR":
            w, h, depth, c, comp, filt, inter = struct.unpack(">IIBBBBB", data)
            if not (depth == 8 and c == 2 and comp == 0 and filt == 0
                    and inter == 0):
                raise ValueError("unsupported PNG header %r" % (data,))
        elif ctype == b"IDAT":
            idat.extend(data)
        elif ctype == b"IEND":
            break
        pos += 12 + length
    if w is None:
        raise ValueError("missing IHDR")
    raw = zlib.decompress(bytes(idat))
    rows, p, stride = [], 0, w * 3
    for _ in range(h):
        f = raw[p]
        if f != 0:
            raise ValueError("unsupported filter %d" % f)
        p += 1
        row = [tuple(raw[p + i:p + i + 3]) for i in range(0, stride, 3)]
        rows.append(row)
        p += stride
    return w, h, rows


# --------------------------------------------------------------------------
# Way/target applicability (WAY_NA -> SKIPPED, never FAIL or NOT_RUN)
# --------------------------------------------------------------------------

def way_excluded(test, way):
    """Decide whether *way* is statically excluded for a catalog *test*.

    Uses exact ``only_ways``/``omit_ways``/``extra_ways`` bindings when the
    catalog carries them (``wl``), else the runner-based defaults from the
    upstream driver matrix: ``ghci_script``-family runners only run under
    ``ghci`` ways, and ``req_interp``-gated tests likewise.  Returns
    ``(excluded, reason)``.
    """
    wl = test.get("wl") or {}
    only, omit = wl.get("only"), wl.get("omit")
    if omit and way in omit:
        return True, "omit_ways"
    if only is not None and way not in only:
        return True, "only_ways"
    runner = test.get("r") or ""
    gates = test.get("g") or []
    if runner.startswith("ghci") or "req_interp" in gates:
        if way not in GHCI_WAYS:
            return True, "ghci-way-only"
    return False, ""


def target_applicable(test, target):
    """Conservative target check; unknown arch/os bindings never exclude."""
    return True, ""


# --------------------------------------------------------------------------
# Evidence ingestion (read-only; never mutates the committed sources)
# --------------------------------------------------------------------------

def _canon(suite, name):
    return "%s:%s" % (suite, name)


def _expect_broken(test, way):
    # Structured entries (xb) are way-precise: a bare ticket applies to
    # every way, a [ticket, ways] entry only to its listed ways. Without
    # structured entries, fall back to the legacy gate tags.
    xb = test.get("xb")
    if xb:
        for entry in xb:
            if isinstance(entry, list):
                _ticket, ways = entry
                if not ways or way in ways:
                    return True
            else:
                return True
        return False
    gates = test.get("g") or []
    if "expect_broken_for" in gates:
        return True
    return "expect_broken" in gates


def classify_ingested(raw_status, test, way, apply_gates=True):
    """Map a raw source verdict to a matrix status for *test*.

    Gate-based reclassification (FAIL on an ``expect_broken``-gated test
    reproduces the upstream expectation as EXPECTED_BROKEN; PASS there is an
    UNEXPECTED_PASS) applies only to sources that carry no expectation of
    their own (the ledger).  Sources with their own verdict taxonomy
    (campaign, stock oracle) keep the source verdict verbatim
    (``INV-TEST-001``); their gates stay visible in the inspector payload.
    """
    if raw_status in ("PASS", "pass", "expected_pass"):
        if apply_gates and _expect_broken(test, way):
            return "UNEXPECTED_PASS"
        return "PASS"
    if raw_status in ("FAIL", "fail", "unexpected_failure"):
        if apply_gates and _expect_broken(test, way):
            return "EXPECTED_BROKEN"
        return "FAIL"
    if raw_status in ("fail_expected", "expected_fail", "EXPECTED_BROKEN"):
        return "EXPECTED_BROKEN"
    if raw_status in ("pass_unexpected", "unexpected_pass", "XPASS"):
        return "UNEXPECTED_PASS"
    if raw_status in ("BLOCKED", "blocked"):
        return "BLOCKED"
    if raw_status in ("SKIPPED", "skipped", "WAY_NA"):
        return "SKIPPED"
    return "NOT_RUN"


def _cell_status(raw_outcomes, test, way):
    """Collapse retry attempts to one cell: any FAIL wins, else first hit.

    Priority ``FAIL > PASS > BLOCKED > SKIPPED`` keeps a flaky red pixel red
    instead of letting the last retry decide; mixed groups are reported via
    the run's ``flaky`` map so no verdict is silently dropped.
    """
    order = {"FAIL": 0, "PASS": 1, "BLOCKED": 2, "SKIPPED": 3}
    ranked = sorted(((order.get(classify_ingested(o, test, way), 9), o)
                     for o in raw_outcomes))
    return classify_ingested(ranked[0][1], test, way)


def ingest_ledger(ledger_path, by_id):
    """Group ledger events into one run per ``implementation_commit``."""
    ledger = json.loads(Path(ledger_path).read_text(encoding="utf-8"))
    by_commit = {}
    for ev in ledger.get("events", []):
        by_commit.setdefault(ev.get("implementation_commit", "UNKNOWN"),
                             []).append(ev)
    runs = []
    for commit in sorted(by_commit):
        evs = by_commit[commit]
        by_way = {}
        for ev in evs:
            by_way.setdefault(ev.get("way", "normal"), []).append(ev)
        for way, wevs in sorted(by_way.items()):
            attempts = {}
            for ev in wevs:
                tid = _canon(ev.get("suite", ""), ev.get("test", ""))
                if tid in by_id:
                    attempts.setdefault(tid, []).append(ev.get("outcome"))
            outcomes = {tid: _cell_status(raws, by_id[tid], way)
                        for tid, raws in attempts.items()}
            flaky = {tid: sorted(set(raws)) for tid, raws in attempts.items()
                     if len(set(raws)) > 1}
            ts = sorted(e.get("executed_at_utc", "") for e in wevs)[0]
            runs.append({
                "run_id": "ledger:%s:%s" % (commit[:12], way),
                "source": "ledger",
                "commit": commit,
                "timestamp": ts,
                "target": "jvm",
                "way": way,
                "ghc_rev": wevs[0].get("ghc_source_rev", ""),
                "outcomes": outcomes,
                "attempts": sum(len(v) for v in attempts.values()),
                "flaky": flaky,
            })
    return runs


def ingest_campaign(campaign_path, by_id):
    """Ingest the upstream admission-sweep campaign as a single run."""
    campaign = json.loads(Path(campaign_path).read_text(encoding="utf-8"))
    outcomes = {}
    for suite, per in campaign.get("per_suite", {}).items():
        for res in per.get("results", []):
            tid = _canon(suite, res.get("test", ""))
            test = by_id.get(tid)
            if test is None:
                continue
            verdict = res.get("verdict", "")
            if verdict == "PASS":
                raw, gated = "PASS", True
            elif verdict.startswith("FAIL:ADMISSION"):
                # Structural non-admission (foreign build, multi-file,
                # non-boot dep): a JVM-backend verdict of its own, never
                # conflated with an upstream breakage expectation.
                raw, gated = "FAIL", False
            elif verdict.startswith("FAIL"):
                raw, gated = "FAIL", True
            else:
                raw, gated = "SKIPPED", False
            outcomes[tid] = classify_ingested(raw, test, "normal",
                                             apply_gates=gated)
    return [{
        "run_id": "campaign:admission-sweep:normal",
        "source": "campaign",
        "commit": "UNBOUND:admission-sweep",
        "timestamp": campaign.get("generated", ""),
        "target": "jvm",
        "way": "normal",
        "ghc_rev": (campaign.get("ghc_source") or ""),
        "outcomes": outcomes,
        "denominator": {
            "total_declarations": campaign.get("total_declarations", 0),
            "live": campaign.get("summary", {}).get("live_declarations", 0),
            "note": "562 live results + 1 commented-out #test('T7319') denominator line",
        },
    }]


def ingest_stock(stock_path, by_id):
    """Ingest the stock-GHC oracle report as a single run."""
    stock = json.loads(Path(stock_path).read_text(encoding="utf-8"))
    outcomes = {}
    for row in stock.get("tests", []):
        tid = _canon(row.get("suite", ""), row.get("test", ""))
        test = by_id.get(tid)
        if test is None:
            continue
        outcomes[tid] = classify_ingested(row.get("outcome", ""), test,
                                          row.get("way", "normal"),
                                          apply_gates=False)
    summary = stock.get("summary", {})
    return [{
        "run_id": "stock:oracle:normal",
        "source": "stock",
        "commit": "UNBOUND:stock-oracle",
        "timestamp": stock.get("generated_at_utc", ""),
        "target": "stock-ghc-oracle",
        "way": "normal",
        "ghc_rev": "",
        "outcomes": outcomes,
        "denominator": {
            "total_test_cases": summary.get("total_test_cases", 0),
            "expected_passes": summary.get("expected_passes", 0),
            "unexpected_failures": summary.get("unexpected_failures", 0),
            "unexpected_passes": summary.get("unexpected_passes", 0),
            "expected_failures": summary.get("expected_failures", 0),
            "fragile": summary.get("fragile", 0),
            "skipped": summary.get("skipped", 0),
            "missing_libs": summary.get("missing_libs", 0),
            "note": ("summary-only counts (expected_failures/skipped/fragile) "
                     "have no per-test rows upstream and stay denominator-only"),
        },
    }]


def _as_shard_list(doc):
    """Normalize one matrix-run shard file into a list of shard dicts."""
    if isinstance(doc, list):
        return doc
    if isinstance(doc, dict) and isinstance(doc.get("shards"), list):
        return doc["shards"]
    return [doc]


def ingest_matrix_runs(shard_paths, by_id):
    """Merge sharded matrix-run files into one run per ``(commit, target, way)``.

    Each shard file carries single-test outcomes for a subset of the catalog
    columns (parallel execution shards); shards sharing ``(commit, target,
    way)`` merge into one run whose matrix row spans all catalog columns
    (unobserved tests render ``NOT_RUN`` via :func:`facet_matrix`).  Merging
    is repeatable: shard files are processed in sorted-path order with a
    content tiebreak, outcomes resolve deterministically (conflicting
    duplicates collapse FAIL-wins via :func:`_cell_status`, mirroring ledger
    retry accounting), and every distinct raw verdict survives in the run's
    ``conflicts`` map.  No matched verdict is dropped; unmatched ids are
    reported in ``unmatched``, never merged.
    """
    shards = []
    for path in sorted(shard_paths, key=str):
        doc = json.loads(Path(path).read_text(encoding="utf-8"))
        for shard in _as_shard_list(doc):
            if not isinstance(shard, dict):
                raise ValueError("matrix-run shard must be an object: %s"
                                 % path)
            shards.append((str(path), shard))
    shards.sort(key=lambda ps: (ps[0], json.dumps(ps[1], sort_keys=True,
                                                 default=str)))
    groups, order = {}, []
    for path, shard in shards:
        commit = shard.get("commit", "UNKNOWN")
        target = shard.get("target", "jvm")
        way = shard.get("way", "normal")
        key = (commit, target, way)
        group = groups.get(key)
        if group is None:
            group = groups[key] = {"labels": [], "raws": {},
                                   "timestamps": [], "ghc_revs": [],
                                   "extra_opts": {}, "extra_conflicts": {},
                                   "unmatched": set()}
            order.append(key)
        label = shard.get("shard", path)
        group["labels"].append(label)
        if shard.get("timestamp"):
            group["timestamps"].append(shard["timestamp"])
        if shard.get("ghc_rev"):
            group["ghc_revs"].append(shard["ghc_rev"])
        for opt_key, opt_val in (shard.get("extra_opts") or {}).items():
            seen = group["extra_opts"].setdefault(opt_key, [])
            if opt_val not in seen:
                seen.append(opt_val)
                if len(seen) > 1:
                    group["extra_conflicts"][opt_key] = sorted(
                        seen, key=lambda v: json.dumps(v, sort_keys=True,
                                                      default=str))
        for tid, raw in (shard.get("outcomes") or {}).items():
            if tid in by_id:
                group["raws"].setdefault(tid, []).append(raw)
            else:
                group["unmatched"].add(tid)
    runs = []
    for key in sorted(order):
        commit, target, way = key
        group = groups[key]
        outcomes = {}
        conflicts = {}
        for tid in sorted(group["raws"]):
            raws = group["raws"][tid]
            test = by_id[tid]
            if len(set(raws)) > 1:
                conflicts[tid] = sorted(set(raws))
                outcomes[tid] = _cell_status(raws, test, way)
            else:
                outcomes[tid] = classify_ingested(raws[0], test, way)
        timestamps = sorted(group["timestamps"])
        ghc_revs = sorted(set(group["ghc_revs"]))
        runs.append({
            "run_id": "matrix:%s:%s:%s" % (commit[:12], target, way),
            "source": "matrix",
            "commit": commit,
            "timestamp": timestamps[0] if timestamps else "",
            "target": target,
            "way": way,
            "ghc_rev": ghc_revs[0] if ghc_revs else "",
            "outcomes": outcomes,
            "attempts": sum(len(v) for v in group["raws"].values()),
            "shards": sorted(set(group["labels"])),
            "conflicts": conflicts,
            "unmatched": sorted(group["unmatched"]),
            "extra_opts": {k: (v[0] if len(v) == 1 else v)
                           for k, v in sorted(group["extra_opts"].items())},
            "extra_opts_conflicts": {k: group["extra_conflicts"][k]
                                     for k in sorted(
                                         group["extra_conflicts"])},
        })
    return runs


def build_runs(catalog_path, ledger_path=None, campaign_path=None,
               stock_path=None, matrix_run_paths=None):
    """Ingest all evidence sources into a run store (lossless, read-only)."""
    catalog, by_id = load_catalog(catalog_path)
    runs = []
    if ledger_path:
        runs.extend(ingest_ledger(ledger_path, by_id))
    if campaign_path:
        runs.extend(ingest_campaign(campaign_path, by_id))
    if stock_path:
        runs.extend(ingest_stock(stock_path, by_id))
    if matrix_run_paths:
        runs.extend(ingest_matrix_runs(matrix_run_paths, by_id))
    return {"schema": SCHEMA, "catalog_sha256": _file_sha256(catalog_path),
            "runs": runs}


def _file_sha256(path):
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for blk in iter(lambda: fh.read(1 << 20), b""):
            h.update(blk)
    return h.hexdigest()


# --------------------------------------------------------------------------
# Facet matrix assembly and 2D rasterizer
# --------------------------------------------------------------------------

def facet_runs(runs, target, way):
    """Select runs for a ``(target, way)`` facet, oldest commit first."""
    sel = [r for r in runs if r.get("target") == target and r.get("way") == way]
    sel.sort(key=lambda r: (r.get("timestamp", ""), r.get("commit", ""),
                            r.get("run_id", "")))
    return sel


def facet_matrix(catalog, runs):
    """Build the status matrix for one facet: list of rows, one per run.

    Each row has one status per catalog test (column order).  Tests with no
    recorded outcome stay NOT_RUN; statically excluded ways become SKIPPED.
    """
    tests = catalog_columns(catalog)
    way = runs[0]["way"] if runs else "normal"
    matrix = []
    for run in runs:
        outcomes = run.get("outcomes", {})
        row = []
        for t in tests:
            if t["id"] in outcomes:
                # Fine-grained verdicts (FAIL:COMPILE, ...) bucket to
                # the coarse legend; unknown strings raise ValueError.
                row.append(canonical_status(outcomes[t["id"]]))
                continue
            excluded, _reason = way_excluded(t, way)
            row.append("SKIPPED" if excluded else "NOT_RUN")
        matrix.append(row)
    return matrix


def render_facet_png(catalog, runs, commit_order="chronological"):
    """Render one facet matrix to PNG bytes (width=N tests, height=M runs).

    Fine-grained verdicts bucket to the coarse legend via
    :func:`canonical_status`; genuinely unknown strings raise
    ``ValueError``.
    """
    if commit_order not in ("chronological", "reverse"):
        raise ValueError("commit_order must be chronological|reverse")
    matrix = facet_matrix(catalog, runs)
    if commit_order == "reverse":
        matrix = matrix[::-1]
    width = len(catalog_columns(catalog))
    rows = [[RGB[status] for status in mrow] for mrow in matrix]
    return encode_png_rgb(width, len(rows), rows)


def diff_matrices(before, after):
    """2D XOR comparison of two equal-shape status matrices -> RGB rows."""
    if len(before) != len(after):
        raise ValueError("diff needs equal row counts")
    out = []
    for brow, arow in zip(before, after):
        if len(brow) != len(arow):
            raise ValueError("diff needs equal row widths")
        orow = []
        for b_raw, a_raw in zip(brow, arow):
            # Compare coarse buckets so FAIL:COMPILE still reads as
            # red; unknown strings raise ValueError via
            # canonical_status.
            b, a = canonical_status(b_raw), canonical_status(a_raw)
            if b == a:
                orow.append(DIFF_RGB["same"])
            elif b == "PASS" and a == "FAIL":
                orow.append(DIFF_RGB["regression"])
            elif b == "FAIL" and a == "PASS":
                orow.append(DIFF_RGB["fix"])
            elif "NOT_RUN" in (a, b):
                orow.append(DIFF_RGB["uncovered"])
            else:
                orow.append(DIFF_RGB["changed"])
        out.append(orow)
    return out


def scoreboard(matrix):
    """Count statuses over a facet matrix.

    Cells bucket through :func:`canonical_status`, so raw matrices
    carrying ``FAIL:*`` sub-statuses aggregate exactly and unknown
    strings raise ``ValueError``.
    """
    counts = {s: 0 for s in STATUSES}
    for row in matrix:
        for status in row:
            counts[canonical_status(status)] += 1
    return counts


# --------------------------------------------------------------------------
# Incremental catalog updates (column stability)
# --------------------------------------------------------------------------

def update_catalog(catalog, t_relpath, suite_relpath, band_order, band_id,
                   source_root=None):
    """Re-parse one ``.T`` file and merge it, preserving existing columns.

    Returns ``(catalog, added, removed)``.  Existing
    ``(band, canonical_id)`` bindings keep their column index; brand-new
    tests are appended at the end of their band (columns of later bands
    shift right, earlier bands never move).
    """
    root = Path(source_root) if source_root else None
    path = (root / t_relpath) if root else Path(t_relpath)
    parsed = parse_t_file(path, t_relpath=t_relpath, suite_relpath=suite_relpath)
    existing = {t["id"]: t for t in catalog["tests"]}
    added, seen = [], set()
    for rec in parsed.records:
        if rec["disabled_template"] or not rec["name"]:
            continue
        cid = "%s:%s" % (suite_relpath, rec["name"])
        seen.add(cid)
        if cid in existing:
            continue
        added.append({
            "id": cid, "b": band_order, "s": suite_relpath, "f": t_relpath,
            "l": rec["line"], "n": rec["name"], "r": rec["runner"],
            **({"w": [g for g in rec["gates"] if "ways" in g]} if any(
                "ways" in g for g in rec["gates"]) else {}),
            **({"g": rec["gates"]} if rec["gates"] else {}),
            "col": -1,
        })
    removed = sorted(t["id"] for t in catalog["tests"]
                     if t["f"] == t_relpath and t["id"] not in seen)
    kept = [t for t in catalog["tests"] if t["id"] not in set(removed)]
    fresh = sorted(added, key=lambda r: (r["s"], r["n"]))
    band_end = {}
    for i, t in enumerate(kept):
        band_end[t["b"]] = i
    for rec in fresh:
        pos = band_end.get(rec["b"], len(kept) + sum(
            1 for r in kept if r["b"] < rec["b"]))
        kept.insert(pos + 1, rec)
        for b in list(band_end):
            if b >= rec["b"]:
                band_end[b] += 1
    for i, t in enumerate(kept):
        t["col"] = i
    catalog["tests"] = kept
    return catalog, [r["id"] for r in fresh], removed


# --------------------------------------------------------------------------
# Standalone HTML5 Canvas viewer (zero dependencies)
# --------------------------------------------------------------------------

_STATUS_CHAR = {"PASS": "P", "FAIL": "F", "EXPECTED_BROKEN": "E",
                "UNEXPECTED_PASS": "U", "BLOCKED": "B", "SKIPPED": "S",
                "NOT_RUN": "N"}
_CHAR_STATUS = {v: k for k, v in _STATUS_CHAR.items()}

VIEWER_JS = r"""
'use strict';
const PAY = window.PIXEL_MATRIX;
const CHAR_RGB = {P:'#22c55e',F:'#ef4444',E:'#f59e0b',U:'#06b6d4',B:'#a855f7',S:'#334155',N:'#0f172a'};
const CHAR_NAME = {P:'PASS',F:'FAIL',E:'EXPECTED_BROKEN',U:'UNEXPECTED_PASS',B:'BLOCKED',S:'SKIPPED',N:'NOT_RUN'};
const STOCK_TARGET = 'stock-ghc-oracle';
const cols = PAY.columns, runs = PAY.runs, bands = PAY.bands;
let view = {facet: 0, x0: 0, x1: cols.length, y0: 0, y1: 0, diff: -1, band: '_all_', onlyStock: false, highlight: 'off'};
const cv = document.getElementById('raster'), ctx = cv.getContext('2d');
ctx.imageSmoothingEnabled = false;
const bandbar = document.getElementById('bands'), info = document.getElementById('info'),
      score = document.getElementById('score'), rowlabels = document.getElementById('rowlabels'),
      progress = document.getElementById('progress'), baselineEl = document.getElementById('baseline'),
      tip = document.getElementById('tip');
function esc(s) {
  return String(s == null ? '' : s).replace(/[&<>"']/g, c => (
    {'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
}
function fmtInt(n) { return Number(n).toLocaleString('en-US'); }
function placeTip(x, y) {
  if (!tip) return;
  tip.style.display = 'block';
  const w = tip.offsetWidth || 280, h = tip.offsetHeight || 120;
  let lx = x + 14, ly = y + 14;
  if (lx + w > window.innerWidth - 8) lx = Math.max(8, x - w - 12);
  if (ly + h > window.innerHeight - 8) ly = Math.max(8, y - h - 12);
  tip.style.left = lx + 'px'; tip.style.top = ly + 'px';
}
function showTip(html, x, y) {
  if (!tip) return;
  tip.innerHTML = html; tip.style.display = 'block';
  placeTip(x, y);
}
function hideTip() { if (tip) { tip.style.display = 'none'; } }
function facets() {
  const seen = [];
  runs.forEach((r, i) => { if (!seen.some(s => s.t === r.target && s.w === r.way)) seen.push({t: r.target, w: r.way, i}); });
  return seen;
}
function facetRuns(fi) {
  const f = facets()[fi];
  return runs.map((r, i) => ({r, i})).filter(o => o.r.target === f.t && o.r.way === f.w)
    .sort((a, b) => (a.r.timestamp < b.r.timestamp ? -1 : 1));
}
function cellStatus(fr, c) { return (fr.r.outcomes[String(c)] || 'N'); }
function shortHash(c) {
  if (!c) return '?';
  if (c.indexOf('UNBOUND:') === 0) return c;
  return c.slice(0, 12);
}
function stockBaseline(way) {
  const c = runs.filter(r => r.target === STOCK_TARGET && r.way === (way || 'normal'))
    .sort((a, b) => (a.timestamp < b.timestamp ? -1 : 1));
  if (c.length) return {r: c[0], i: runs.indexOf(c[0])};
  const any = runs.filter(r => r.target === STOCK_TARGET)
    .sort((a, b) => (a.timestamp < b.timestamp ? -1 : 1));
  return any.length ? {r: any[0], i: runs.indexOf(any[0])} : null;
}
function stockPassSet(base) {
  const s = new Set();
  if (!base) return s;
  cols.forEach((c, i) => { if ((base.r.outcomes[String(i)] || 'N') === 'P') s.add(i); });
  return s;
}
function visibleCols() {
  if (!view.onlyStock) return cols.map((c, i) => i);
  const f = facets()[view.facet];
  const base = stockBaseline(f ? f.w : 'normal');
  if (!base) return cols.map((c, i) => i);
  const pass = stockPassSet(base);
  const out = cols.map((c, i) => i).filter(i => pass.has(i));
  return out.length ? out : cols.map((c, i) => i);
}
function rowPass(row, colIdx) {
  let p = 0;
  for (const c of colIdx) if (cellStatus(row, c) === 'P') p++;
  return p;
}
function render() {
  const fr = facetRuns(view.facet);
  const colIdx = visibleCols();
  const H = Math.max(fr.length, 1), W = colIdx.length;
  view.y1 = H;
  const off = document.createElement('canvas'); off.width = W; off.height = H;
  const octx = off.getContext('2d');
  const img = octx.createImageData(W, H);
  const counts = {P:0,F:0,E:0,U:0,B:0,S:0,N:0};
  const f = facets()[view.facet];
  const base = f ? stockBaseline(f.w) : null;
  const baseOut = base ? base.r.outcomes : {};
  for (let y = 0; y < H; y++) {
    const row = fr[y];
    const prev = y > 0 ? fr[y - 1] : null;
    for (let vx = 0; vx < W; vx++) {
      const x = colIdx[vx];
      let ch = row ? cellStatus(row, x) : 'N';
      if (view.diff >= 0) {
        const or_ = facetRuns(view.diff)[y];
        const oc = or_ ? cellStatus(or_, x) : 'N';
        if (ch === oc) ch = 'N';
        else if (ch === 'P' && oc === 'F') ch = 'U';
        else if (ch === 'F' && oc === 'P') ch = 'F';
      }
      counts[ch]++;
      let rgb = CHAR_RGB[ch];
      if (view.highlight !== 'off' && ch === 'P' && view.diff < 0) {
        let ref = 'P';
        if (view.highlight === 'vs prior row') ref = prev ? cellStatus(prev, x) : 'N';
        else if (view.highlight === 'vs stock') ref = baseOut[String(x)] || 'N';
        if (ref !== 'P') rgb = '#a3e635';
      }
      const o = (y * W + vx) * 4;
      img.data[o] = parseInt(rgb.slice(1, 3), 16);
      img.data[o+1] = parseInt(rgb.slice(3, 5), 16);
      img.data[o+2] = parseInt(rgb.slice(5, 7), 16);
      img.data[o+3] = 255;
    }
  }
  octx.putImageData(img, 0, 0);
  const vw = Math.max(1, view.x1 - view.x0), vh = Math.max(1, view.y1 - view.y0);
  cv.width = Math.min(vw, 1600); cv.height = Math.min(vh * 8, 640);
  ctx.imageSmoothingEnabled = false;
  ctx.clearRect(0, 0, cv.width, cv.height);
  ctx.drawImage(off, view.x0, view.y0, vw, vh, 0, 0, cv.width, cv.height);
  score.textContent = 'Total ' + (W*H) + ' | ' + Object.keys(counts).map(k => CHAR_NAME[k] + ' ' + counts[k]).join(' | ');
  renderSparks(fr);
  renderRows(fr, colIdx, base);
  return {fr, off};
}
function renderSparks(fr) {
  const agg = {};
  cols.forEach((c, x) => {
    const o = agg[c.b] || (agg[c.b] = {p: 0, t: 0});
    for (let y = 0; y < fr.length; y++) {
      const ch = cellStatus(fr[y], x);
      if (ch !== 'N') { o.t++; if (ch === 'P') o.p++; }
    }
  });
  document.querySelectorAll('#sparkbars .spark').forEach(el => {
    const o = agg[+el.getAttribute('data-band')];
    const pct = o && o.t ? Math.round(100 * o.p / o.t) : 100;
    el.style.background = 'linear-gradient(90deg,#22c55e ' + pct + '%,#ef4444 ' + pct + '%)';
    el.title = el.textContent + ' | facet pass ' + pct + '%';
  });
}
let last = null;
function rowSummary(row, colIdx, base, prev) {
  const p = rowPass(row, colIdx);
  const pctAll = colIdx.length ? (100 * p / colIdx.length) : 0;
  let parity = null;
  if (base) {
    const bcols = stockPassSet(base);
    const denom = colIdx.filter(c => bcols.has(c)).length || bcols.size;
    parity = denom ? (100 * colIdx.filter(c => bcols.has(c) && cellStatus(row, c) === 'P').length / denom) : 0;
  }
  const dp = prev ? p - rowPass(prev, colIdx) : 0;
  return {p, pctAll, parity, dp};
}
function rowSummaryLine(row, colIdx, base, prev) {
  const s = rowSummary(row, colIdx, base, prev);
  let t = 'PASS ' + fmtInt(s.p) + ' (' + s.pctAll.toFixed(1) + '%)';
  if (s.parity !== null) t += ' \u00b7 ' + s.parity.toFixed(1) + '% of stock';
  if (prev) t += ' \u00b7 ' + (s.dp >= 0 ? '+' + s.dp : String(s.dp)) + ' vs prior';
  return t;
}
function trendHtml(x, fr, y) {
  const start = Math.max(0, fr.length - 5);
  let cells = '';
  for (let i = start; i < fr.length; i++) {
    const ch = cellStatus(fr[i], x);
    const ring = (i === y) ? ' ring' : '';
    cells += '<span class="trend' + ring + '" style="background:' + CHAR_RGB[ch] + '" title="' +
      esc(CHAR_NAME[ch]) + '"></span>';
  }
  return cells;
}
function stockCharFor(x, way) {
  const base = stockBaseline(way);
  if (!base) return null;
  return base.r.outcomes[String(x)] || 'N';
}
function rowCardHtml(row, colIdx, base, prev, isBaseline) {
  const s = rowSummary(row, colIdx, base, prev);
  let parityLine = s.parity !== null
    ? '<div class="tip-row"><span>stock</span><b>' + s.parity.toFixed(1) + '% of stock</b></div>' : '';
  let deltaLine = prev
    ? '<div class="tip-row"><span>delta</span><b>' + (s.dp >= 0 ? '+' + s.dp : String(s.dp)) + ' vs prior</b></div>' : '';
  return '<div class="tip-head"><span class="tip-test">' + esc(shortHash(row.r.commit)) +
    '</span>' + (isBaseline ? '<span class="tip-runner">stock</span>' : '') + '</div>' +
    '<div class="tip-commit"><span class="tip-subject">' + esc(row.r.commit_subject || '(no subject)') + '</span>' +
    '<span class="tip-ts">' + esc(row.r.timestamp || '') + '</span></div>' +
    '<div class="tip-row"><span>PASS</span><b>' + fmtInt(s.p) + ' (' + s.pctAll.toFixed(1) + '%)</b></div>' +
    parityLine + deltaLine;
}
function rowTip(row, colIdx, base, prev) {
  // Compact accessible title for gutter labels (detailed numbers live in
  // the floating hover card, not the gutter text itself).
  return shortHash(row.r.commit) + ' | ' + rowSummaryLine(row, colIdx, base, prev);
}
function pixelCardFor(x, row, y, fr, colIdx, base, prev) {
  const c = cols[x], f = facets()[view.facet];
  const ch = cellStatus(row, x);
  const stockCh = stockCharFor(x, f.w);
  return '<div class="tip-head"><span class="tip-test">' + esc(c.s + ':' + c.n) + '</span>' +
    '<span class="tip-runner">' + esc(c.r || '') + '</span></div>' +
    '<div class="tip-row"><span class="sw" style="background:' + CHAR_RGB[stockCh || 'N'] + '"></span>' +
    '<span>stock ' + esc(stockCh ? CHAR_NAME[stockCh] : 'n/a') + '</span></div>' +
    '<div class="tip-trend">' + trendHtml(x, fr, y) + '</div>' +
    '<div class="tip-commit"><b>' + esc(shortHash(row.r.commit)) + '</b>' +
    '<span class="tip-subject">' + esc(row.r.commit_subject || '(no subject)') + '</span>' +
    '<span class="tip-ts">' + esc(row.r.timestamp || '') + ' \u00b7 ' + esc(CHAR_NAME[ch]) + '</span></div>' +
    '<div class="tip-summary">' + esc(rowSummaryLine(row, colIdx, base, prev)) + '</div>';
}
function renderRows(fr, colIdx, base) {
  rowlabels.innerHTML = '';
  progress.innerHTML = '';
  hideTip();
  const W = colIdx.length;
  const rowH = Math.max(10, cv.height / Math.max(fr.length + (base ? 1 : 0), 1));
  function labelDiv(text, row, rbase, rprev, cls, isBaseline) {
    const d = document.createElement('div');
    d.className = 'rowlabel' + (cls ? ' ' + cls : '');
    d.style.height = rowH + 'px';
    d.style.lineHeight = rowH + 'px';
    d.textContent = text;
    d.title = rowTip(row, colIdx, rbase, rprev);
    d.addEventListener('mousemove', (ev) => {
      showTip(rowCardHtml(row, colIdx, rbase, rprev, !!isBaseline), ev.clientX, ev.clientY);
    });
    d.addEventListener('mouseleave', hideTip);
    return d;
  }
  let stockP = 0, stockDenom = 0;
  if (base) {
    const bcols = stockPassSet(base);
    stockP = bcols.size;
    stockDenom = W;
    baselineEl.textContent = 'stock-ghc-oracle (baseline): PASS ' + fmtInt(stockP) +
      ' — standalone .T execution without Hadrian full make-validate harness leaves' +
      ' Makefile/GHCi/stage2 recipes BLOCKED, so this is the apples-to-apples runnable ceiling.';
    baselineEl.title = (base.r.timestamp || '') + ' ' + (base.r.commit_subject || '(no subject)') +
      ' commit=' + base.r.commit;
    if (facets()[view.facet].t !== STOCK_TARGET) {
      rowlabels.appendChild(labelDiv(shortHash(base.r.commit) + ' stock',
        base, null, null, 'basediv', true));
    }
  } else {
    baselineEl.textContent = 'stock-ghc-oracle (baseline): no stock run in this payload.';
  }
  let prev = null;
  fr.forEach((row) => {
    rowlabels.appendChild(labelDiv(shortHash(row.r.commit), row, base, prev, '', false));
    const p = document.createElement('div');
    p.className = 'progline';
    p.textContent = shortHash(row.r.commit);
    p.title = rowTip(row, colIdx, base, prev);
    progress.appendChild(p);
    prev = row;
  });
  markBandButtons();
}
function inspect(ev) {
  const r = cv.getBoundingClientRect();
  const fx = (ev.clientX - r.left) / r.width, fy = (ev.clientY - r.top) / r.height;
  const colIdx = visibleCols();
  const vx = Math.floor(view.x0 + fx * (view.x1 - view.x0));
  const fr = facetRuns(view.facet);
  const y = Math.floor(view.y0 + fy * (view.y1 - view.y0));
  if (vx < 0 || vx >= colIdx.length || y < 0 || y >= fr.length) { hideTip(); return; }
  const x = colIdx[vx], c = cols[x], row = fr[y];
  const prev = y > 0 ? fr[y - 1] : null;
  const f = facets()[view.facet];
  const base = stockBaseline(f.w);
  info.textContent = c.s + ':' + c.n + ' [' + (c.r || '') + '] ' +
    CHAR_NAME[cellStatus(row, x)] + ' @ ' + shortHash(row.r.commit);
  showTip(pixelCardFor(x, row, y, fr, colIdx, base, prev), ev.clientX, ev.clientY);
}
function resetBand() {
  view.band = '_all_';
  view.x0 = 0; view.x1 = cols.length;
  render();
}
function markBandButtons() {
  bandbar.querySelectorAll('button').forEach(el => {
    if (el.getAttribute('data-band') === String(view.band)) el.classList.add('active');
    else el.classList.remove('active');
  });
}
function buildBar() {
  bandbar.innerHTML = '';
  const all = document.createElement('button');
  all.textContent = 'All bands (Reset)';
  all.setAttribute('data-band', '_all_');
  all.title = 'Reset selection to _all_ (show all tests). Clicking the active band or pressing Escape does the same.';
  all.onclick = resetBand;
  bandbar.appendChild(all);
  bands.forEach(b => {
    const d = document.createElement('button');
    d.textContent = b.id;
    d.setAttribute('data-band', String(b.order));
    d.onclick = () => {
      if (view.band === b.order) { resetBand(); return; }
      view.band = b.order;
      let x0 = cols.length, x1 = 0;
      cols.forEach((c, i) => { if (c.b === b.order) { x0 = Math.min(x0, i); x1 = Math.max(x1, i + 1); } });
      if (x1 > x0) { view.x0 = x0; view.x1 = x1; render(); }
      else markBandButtons();
    };
    bandbar.appendChild(d);
  });
  markBandButtons();
}
function defaultFacet() {
  const fs = facets();
  let best = 0, bestN = -1;
  fs.forEach((f, i) => {
    const n = runs.filter(r => r.target === f.t && r.way === f.w).length;
    const score = n + (f.t === STOCK_TARGET ? 0 : 0.5);
    if (score > bestN) { bestN = score; best = i; }
  });
  return best;
}
function buildFacets() {
  const t = document.getElementById('facet'), d = document.getElementById('difffacet');
  t.innerHTML = ''; d.innerHTML = '<option value="-1">no diff</option>';
  facets().forEach((f, i) => {
    const o = document.createElement('option'); o.value = i; o.textContent = f.t + ' / ' + f.w;
    t.appendChild(o);
    const o2 = document.createElement('option'); o2.value = i; o2.textContent = f.t + ' / ' + f.w;
    d.appendChild(o2);
  });
  t.value = view.facet;
  t.onchange = () => { view.facet = +t.value; render(); };
  d.onchange = () => { view.diff = +d.value; render(); };
}
document.getElementById('search').onchange = (ev) => {
  const q = ev.target.value;
  const i = cols.findIndex(c => c.n === q || c.id === q);
  if (i >= 0) { const w = Math.max(50, Math.floor(cols.length / 40)); view.x0 = Math.max(0, i - 8); view.x1 = Math.min(cols.length, view.x0 + w); render(); }
};
document.addEventListener('keydown', (ev) => {
  if (ev.key === 'Escape') resetBand();
});
document.getElementById('onlyStock').onchange = (ev) => { view.onlyStock = ev.target.checked; render(); };
document.getElementById('highlight').onchange = (ev) => { view.highlight = ev.target.value; render(); };
cv.addEventListener('mousemove', inspect);
cv.addEventListener('click', inspect);
cv.addEventListener('mouseleave', hideTip);
cv.addEventListener('wheel', (ev) => {
  ev.preventDefault();
  const w = view.x1 - view.x0, cx = (view.x0 + view.x1) / 2;
  const nw = Math.max(20, Math.min(cols.length, Math.floor(w * (ev.deltaY > 0 ? 1.25 : 0.8))));
  view.x0 = Math.max(0, Math.floor(cx - nw / 2)); view.x1 = Math.min(cols.length, view.x0 + nw);
  render();
}, {passive: false});
view.facet = defaultFacet();
buildBar(); buildFacets(); render();
"""


def viewer_payload(catalog, runs_data):
    """Compact JSON payload for the viewer: columns + per-run outcomes."""
    index = {t["id"]: i for i, t in enumerate(catalog["tests"])}
    columns = [{"id": t["id"], "b": t["b"], "s": t["s"], "f": t["f"],
                "l": t.get("l"), "n": t["n"], "r": t.get("r"),
                **({"e": t["e"]} if t.get("e") else {}),
                **({"g": t["g"]} if t.get("g") else {}),
                **({"w": t["w"]} if t.get("w") else {}),
                **({"tickets": t["tickets"]} if t.get("tickets") else {})}
               for t in catalog["tests"]]
    runs = []
    for run in runs_data["runs"]:
        outcomes = {}
        for tid, status in run.get("outcomes", {}).items():
            if tid in index:
                # Bucket FAIL:*/BLOCKED:*/SKIPPED:* to the coarse
                # legend char; genuinely unknown strings raise
                # ValueError instead of rendering a wrong pixel.
                outcomes[str(index[tid])] = _STATUS_CHAR[
                    canonical_status(status)]
        runs.append({"run_id": run.get("run_id"), "commit": run.get("commit"),
                     "commit_subject": run.get(
                         "commit_subject") or _commit_subject(
                             run.get("commit", "")),
                     "timestamp": run.get("timestamp", ""),
                     "target": run.get("target"), "way": run.get("way"),
                     "outcomes": outcomes})
    return {"bands": catalog.get("bands", []), "columns": columns, "runs": runs}


def catalog_badges(catalog):
    """Count marker populations shown as viewer badges (deterministic)."""
    broken = fragile = extra_opts = 0
    for t in catalog["tests"]:
        gates = t.get("g") or []
        if "expect_broken" in gates or "expect_broken_for" in gates:
            broken += 1
        if "fragile" in gates or "fragile_for" in gates:
            fragile += 1
        if "extra_ways" in (t.get("w") or []) or "extra_ways" in gates:
            extra_opts += 1
    return {"broken": broken, "fragile": fragile, "extra_opts": extra_opts}


def band_sizes(catalog):
    """Per-band test counts in band order: ``[(order, id, count)]``."""
    counts = {}
    for t in catalog["tests"]:
        counts[t["b"]] = counts.get(t["b"], 0) + 1
    names = {b.get("order"): b.get("id", "") for b in catalog.get("bands", [])}
    return [(o, names.get(o, ""), counts[o]) for o in sorted(counts)]


def _stock_baseline_pass(catalog, runs_data):
    """Coarse PASS count of the earliest stock-ghc-oracle run (or None)."""
    stock = sorted(
        (r for r in runs_data.get("runs", [])
         if r.get("target") == "stock-ghc-oracle"),
        key=lambda r: (r.get("timestamp", ""), r.get("commit", ""),
                       r.get("run_id", "")))
    if not stock:
        return None
    matrix = facet_matrix(catalog, stock[:1])
    return scoreboard(matrix)["PASS"]


def legend_html():
    """Color-code legend; swatches reuse the exact canvas ``RGB`` values."""
    items = "".join(
        "<span class=\"legitem\" title=\"%s\">"
        "<span class=\"swatch\" style=\"background:#%02x%02x%02x\"></span>"
        "<b>%s</b> — %s</span>" % (
            html.escape(STATUS_DESCRIPTIONS[s]),
            RGB[s][0], RGB[s][1], RGB[s][2],
            html.escape(s), html.escape(STATUS_DESCRIPTIONS[s]))
        for s in STATUSES)
    return ("<div id=\"legend\" title=\"Canvas color code: one pixel per test per commit\">"
            "<b>Color Legend:</b> " + items + "</div>\n")


def render_html(catalog, runs_data, title="Testsuite pixel matrix"):
    """Render the standalone viewer HTML."""
    payload = viewer_payload(catalog, runs_data)
    data = json.dumps(payload, separators=(",", ":"))
    badges = catalog_badges(catalog)
    sizes = band_sizes(catalog)
    peak = max((n for _, _, n in sizes), default=1)
    sparks = "".join(
        "<span class=\"spark\" data-band=\"%d\" style=\"width:%dpx\" "
        "title=\"%s: %d tests\">%s</span>" % (
            o, max(8, round(160 * n / peak)),
            html.escape("%s" % bid), n, html.escape("%s" % bid))
        for o, bid, n in sizes)
    stock_pass = _stock_baseline_pass(catalog, runs_data)
    if stock_pass is None:
        baseline_static = ("<div id=\"baseline\">stock-ghc-oracle (baseline): "
                           "no stock run in this payload.</div>\n")
        stock_note = ""
    else:
        baseline_static = (
            "<div id=\"baseline\">stock-ghc-oracle (baseline): PASS %d — "
            "standalone .T execution without Hadrian's full make validate "
            "harness leaves Makefile/GHCi/stage2 recipes BLOCKED, so this is "
            "the apples-to-apples runnable ceiling.</div>\n" % stock_pass)
        stock_note = ("<label><input type=\"checkbox\" id=\"onlyStock\">"
                      "Only stock-passing (%d)</label>\n" % stock_pass)
    doc = ("<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
           "<title>" + html.escape(title) + "</title>\n<style>\n"
           "body{background:#0f172a;color:#e2e8f0;font-family:sans-serif;margin:8px}\n"
           "#raster{image-rendering:pixelated;border:1px solid #334155;cursor:crosshair;max-width:100%}\n"
           "#bands button{margin:1px;font-size:11px}\n"
           "#bands button.active{outline:2px solid #e2e8f0}\n"
           "#info{font-family:monospace;font-size:12px;margin:6px 0;min-height:2em}\n"
           "#score{font-size:12px;margin:4px 0}\n"
           "#badges{font-size:12px;margin:4px 0}\n"
           ".badge{display:inline-block;margin:1px 2px;padding:1px 8px;border-radius:8px;font-size:11px}\n"
           ".broken{background:#f59e0b;color:#0f172a}\n"
           ".fragile{background:#a855f7;color:#fff}\n"
           ".extra{background:#06b6d4;color:#0f172a}\n"
           "#sparkbars{margin:4px 0}\n"
           ".spark{display:inline-block;height:10px;margin:1px;background:#334155;overflow:hidden;"
           "font-size:9px;color:#0f172a;vertical-align:middle}\n"
           "#legend{font-size:12px;margin:6px 0;padding:6px;border:1px solid #334155}\n"
           ".legitem{white-space:nowrap;margin-right:10px}\n"
           ".swatch{display:inline-block;width:12px;height:12px;margin-right:4px;vertical-align:-1px;border:1px solid #64748b}\n"
           "#baseline{font-size:12px;margin:6px 0;padding:6px;border:1px solid #475569;background:#1e293b}\n"
           "#matrixWrap{display:flex;align-items:flex-start;gap:6px}\n"
           "#rowlabels{display:flex;flex-direction:column}\n"
           ".rowlabel{font-family:monospace;font-size:10px;white-space:nowrap;overflow:hidden;color:#e2e8f0;cursor:default}\n"
           "#tip{position:fixed;display:none;z-index:50;max-width:340px;background:#0b1220;"
           "border:1px solid #475569;border-radius:8px;box-shadow:0 8px 24px rgba(0,0,0,.55);"
           "padding:10px 12px;font-size:12px;line-height:1.45;pointer-events:none}\n"
           ".tip-head{display:flex;align-items:center;gap:6px;margin-bottom:6px}\n"
           ".tip-test{font-family:monospace;font-weight:700;color:#f8fafc;overflow-wrap:anywhere}\n"
           ".tip-runner{font-size:10px;color:#cbd5e1;border:1px solid #475569;border-radius:999px;padding:0 7px}\n"
           ".tip-row{display:flex;align-items:center;gap:6px;margin:3px 0;color:#cbd5e1}\n"
           ".tip-row b{color:#f1f5f9}\n"
           ".tip-trend{display:flex;gap:4px;margin:6px 0}\n"
           ".trend{display:inline-block;width:14px;height:14px;border-radius:3px;border:1px solid #64748b}\n"
           ".trend.ring{outline:2px solid #f8fafc;outline-offset:1px}\n"
           ".tip-commit{display:flex;flex-direction:column;gap:2px;margin:6px 0;color:#e2e8f0}\n"
           ".tip-subject{white-space:normal;overflow-wrap:anywhere;color:#cbd5e1}\n"
           ".tip-ts{color:#94a3b8;font-size:11px}\n"
           ".tip-summary{margin-top:6px;color:#f1f5f9}\n"
           ".sw{display:inline-block;width:12px;height:12px;border:1px solid #64748b;border-radius:2px}\n"
           ".rowlabel.basediv{border-top:1px solid #475569;color:#a3e635}\n"
           "#progress{font-family:monospace;font-size:11px;margin:6px 0}\n"
           ".progline{margin:1px 0}\n"
           "select,input{margin:2px}\n</style>\n</head>\n<body>\n"
           "<h2>" + html.escape(title) + "</h2>\n"
           + legend_html()
           + baseline_static +
           "<div id=\"badges\">"
           "<span class=\"badge broken\" title=\"tests gated expect_broken/expect_broken_for\">"
           "broken " + str(badges["broken"]) + "</span>"
           "<span class=\"badge fragile\" title=\"tests gated fragile\">"
           "fragile " + str(badges["fragile"]) + "</span>"
           "<span class=\"badge extra\" title=\"tests with extra_ways markers\">"
           "extra-opts " + str(badges["extra_opts"]) + "</span></div>\n"
           "<div id=\"sparkbars\" title=\"per-band test counts; recolored by facet pass rate\">"
           + sparks + "</div>\n"
           "<div><label>Target x Way <select id=\"facet\"></select></label>\n"
           "<label>XOR diff against <select id=\"difffacet\"></select></label>\n"
           "<label>Search test <input id=\"search\" placeholder=\"T12345 or suite:name\"></label>\n"
           "<label>Highlight newly green <select id=\"highlight\">"
           "<option value=\"off\">off</option>"
           "<option value=\"vs prior row\">vs prior row</option>"
           "<option value=\"vs stock\">vs stock</option></select></label>\n"
           + stock_note + "</div>\n"
           "<div id=\"bands\"></div>\n<div id=\"score\"></div>\n"
           "<div id=\"matrixWrap\"><div id=\"rowlabels\"></div>"
           "<canvas id=\"raster\"></canvas></div>\n<div id=\"info\"></div>\n"
           "<div id=\"tip\" role=\"tooltip\"></div>\n"
           "<div id=\"progress\"></div>\n"
           "<script>\nwindow.PIXEL_MATRIX = " + data + ";\n</script>\n"
           "<script>\n" + VIEWER_JS + "\n</script>\n</body>\n</html>\n")
    return doc


# --------------------------------------------------------------------------
# CLI
# --------------------------------------------------------------------------

def cmd_ingest(args):
    runs = build_runs(args.catalog, ledger_path=args.ledger,
                      campaign_path=args.campaign, stock_path=args.stock,
                      matrix_run_paths=args.matrix_run)
    Path(args.out).write_text(json.dumps(runs, separators=(",", ":")),
                              encoding="utf-8")
    print("runs=%d out=%s" % (len(runs["runs"]), args.out))


def _load_both(args):
    catalog, _by_id = load_catalog(args.catalog)
    runs_data = json.loads(Path(args.runs).read_text(encoding="utf-8"))
    if runs_data.get("catalog_sha256") != _file_sha256(args.catalog):
        print("warning: runs were ingested from a different catalog "
              "revision", file=sys.stderr)
    return catalog, runs_data


def cmd_render(args):
    catalog, runs_data = _load_both(args)
    fruns = facet_runs(runs_data["runs"], args.target, args.way)
    if not fruns:
        raise SystemExit("no runs for facet %s/%s" % (args.target, args.way))
    blob = render_facet_png(catalog, fruns, commit_order=args.commit_order)
    Path(args.out).write_bytes(blob)
    print("facet=%s/%s rows=%d cols=%d out=%s"
          % (args.target, args.way, len(fruns), len(catalog["tests"]), args.out))


def cmd_diff_facets(args):
    catalog, runs_data = _load_both(args)
    a = facet_runs(runs_data["runs"], args.target_a, args.way_a)
    b = facet_runs(runs_data["runs"], args.target_b, args.way_b)
    if not a or not b:
        raise SystemExit("both facets need at least one run")
    n = min(len(a), len(b))
    ma, mb = facet_matrix(catalog, a[:n]), facet_matrix(catalog, b[:n])
    blob = encode_png_rgb(len(catalog["tests"]), n, diff_matrices(ma, mb))
    Path(args.out).write_bytes(blob)
    print("diff %s/%s vs %s/%s rows=%d out=%s"
          % (args.target_a, args.way_a, args.target_b, args.way_b, n, args.out))


def cmd_diff_commits(args):
    catalog, runs_data = _load_both(args)
    fruns = facet_runs(runs_data["runs"], args.target, args.way)
    pick = {r["commit"]: r for r in fruns}
    if args.before not in pick or args.after not in pick:
        raise SystemExit("commit not found in facet %s/%s" % (args.target,
                                                              args.way))
    ma = facet_matrix(catalog, [pick[args.before]])
    mb = facet_matrix(catalog, [pick[args.after]])
    blob = encode_png_rgb(len(catalog["tests"]), 1, diff_matrices(ma, mb))
    Path(args.out).write_bytes(blob)
    print("diff %s -> %s out=%s" % (args.before[:12], args.after[:12],
                                    args.out))


def cmd_render_html(args):
    catalog, runs_data = _load_both(args)
    Path(args.out).write_text(render_html(catalog, runs_data,
                                          title=args.title),
                              encoding="utf-8")
    print("facets=%d tests=%d runs=%d out=%s"
          % (len({(r["target"], r["way"]) for r in runs_data["runs"]}),
             len(catalog["tests"]), len(runs_data["runs"]), args.out))


def cmd_update_catalog(args):
    catalog, _by_id = load_catalog(args.catalog)
    before = {t["id"]: t["col"] for t in catalog["tests"]}
    catalog, added, removed = update_catalog(
        catalog, args.t_file, args.suite, args.band_order, args.band_id,
        source_root=args.source_root)
    for t in catalog["tests"]:
        if t["id"] in before and t["id"] not in added:
            assert t["col"] == before[t["id"]] or t["b"] >= args.band_order, \
                "column moved in an earlier band for %s" % t["id"]
    out = args.out or args.catalog
    Path(out).write_text(json.dumps(catalog, separators=(",", ":")),
                         encoding="utf-8")
    print("added=%d removed=%d total=%d out=%s"
          % (len(added), len(removed), len(catalog["tests"]), out))


def cmd_stats(args):
    catalog, runs_data = _load_both(args)
    facets = sorted({(r.get("target"), r.get("way"))
                     for r in runs_data["runs"]})
    print("tests=%d bands=%d runs=%d facets=%d"
          % (len(catalog["tests"]), len(catalog.get("bands", [])),
             len(runs_data["runs"]), len(facets)))
    for target, way in facets:
        fruns = facet_runs(runs_data["runs"], target, way)
        counts = scoreboard(facet_matrix(catalog, fruns))
        print("%s/%s rows=%d %s" % (target, way, len(fruns),
                                    " ".join("%s=%d" % (k, counts[k])
                                              for k in STATUSES)))


def main(argv=None):
    parser = argparse.ArgumentParser(
        description="Longitudinal GHC testsuite pixel matrix (1 test = 1 px)")
    sub = parser.add_subparsers(dest="cmd", required=True)

    p = sub.add_parser("ingest", help="ingest evidence into a run store")
    p.add_argument("--catalog", required=True)
    p.add_argument("--ledger", default=None)
    p.add_argument("--campaign", default=None)
    p.add_argument("--stock", default=None)
    p.add_argument("--matrix-run", default=None, action="append",
                   help="sharded matrix-run JSON file (repeatable); shards "
                        "sharing commit/target/way merge into one row")
    p.add_argument("--out", required=True)
    p.set_defaults(func=cmd_ingest)

    p = sub.add_parser("render", help="render one (target, way) facet to PNG")
    p.add_argument("--catalog", required=True)
    p.add_argument("--runs", required=True)
    p.add_argument("--target", required=True)
    p.add_argument("--way", required=True)
    p.add_argument("--commit-order", default="chronological",
                   choices=("chronological", "reverse"))
    p.add_argument("--out", required=True)
    p.set_defaults(func=cmd_render)

    p = sub.add_parser("diff-facets", help="2D XOR PNG between two facets")
    p.add_argument("--catalog", required=True)
    p.add_argument("--runs", required=True)
    p.add_argument("--target-a", required=True)
    p.add_argument("--way-a", required=True)
    p.add_argument("--target-b", required=True)
    p.add_argument("--way-b", required=True)
    p.add_argument("--out", required=True)
    p.set_defaults(func=cmd_diff_facets)

    p = sub.add_parser("diff-commits", help="2D XOR PNG between two commits")
    p.add_argument("--catalog", required=True)
    p.add_argument("--runs", required=True)
    p.add_argument("--target", required=True)
    p.add_argument("--way", required=True)
    p.add_argument("--before", required=True)
    p.add_argument("--after", required=True)
    p.add_argument("--out", required=True)
    p.set_defaults(func=cmd_diff_commits)

    p = sub.add_parser("render-html", help="render the standalone viewer")
    p.add_argument("--catalog", required=True)
    p.add_argument("--runs", required=True)
    p.add_argument("--out", required=True)
    p.add_argument("--title", default="Testsuite pixel matrix")
    p.set_defaults(func=cmd_render_html)

    p = sub.add_parser("update-catalog",
                       help="merge one re-parsed .T file, keeping columns")
    p.add_argument("--catalog", required=True)
    p.add_argument("--t-file", required=True)
    p.add_argument("--suite", required=True)
    p.add_argument("--band-order", required=True, type=int)
    p.add_argument("--band-id", required=True)
    p.add_argument("--source-root", default=None)
    p.add_argument("--out", default=None)
    p.set_defaults(func=cmd_update_catalog)

    p = sub.add_parser("stats", help="scoreboard per facet")
    p.add_argument("--catalog", required=True)
    p.add_argument("--runs", required=True)
    p.set_defaults(func=cmd_stats)

    args = parser.parse_args(argv)
    args.func(args)


if __name__ == "__main__":
    main()
