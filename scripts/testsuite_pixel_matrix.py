# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Longitudinal upstream-GHC testsuite pixel matrix (``commits x tests``).

One test is one pixel.  Facets of the ``(commits x tests x ways x targets)``
hypercube are rendered as strictly 2D rasters indexed by ``(target, way)``.

Subcommands: ``ingest``, ``render``, ``diff-facets``, ``diff-commits``,
``render-html``, ``update-catalog``, ``reconcile-catalog``, ``stats``.
Standard library only.
"""

from __future__ import annotations

import argparse
import base64
import copy
import gzip
import hashlib
import html
import json
import math
import re
import struct
import subprocess
import sys
import tempfile
import xml.etree.ElementTree as ET
import zlib
from datetime import datetime, timezone
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
from testsuite_t_parser import parse_t_file  # noqa: E402
try:
    from testsuite_expected import expect_broken as _expected_expect_broken
    from testsuite_expected import expect_fail_gated as _expected_expect_fail_gated
    from testsuite_expected import (
        normalize_raw_status as _expected_normalize_raw_status)
    from testsuite_expected import stale_req_th_xpass as _expected_stale_req_th_xpass
    from testsuite_expected import suite_bucket as _xpass_suite_bucket
except ImportError:  # pragma: no cover - module ships beside us
    _expected_expect_broken = None
    _expected_expect_fail_gated = None
    _expected_normalize_raw_status = None
    _expected_stale_req_th_xpass = None
    _xpass_suite_bucket = None

# Canonical 8-variant keys (single source: scripts/compiler_variants.py,
# same guarded pattern as scripts/run_upstream_runtests.py).  The literal
# fallback is byte-identical to the registry and pinned by the variants
# triad (runner keys == pixel-matrix keys == registry keys).
try:
    from compiler_variants import VARIANT_BY_KEY as _VARIANT_BY_KEY
except ImportError:  # pragma: no cover - registry always ships beside us
    _VARIANT_BY_KEY = {}
CANONICAL_VARIANT_KEYS = (
    frozenset(_VARIANT_BY_KEY)
    or frozenset({"stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
                  "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar"}))

# Matrix target labels with committed test/viewer coverage that predate
# the canonical 8-variant scheme (stock-oracle and earlier JVM-lane runs
# keep ingesting verbatim; new runs should use a canonical variant key).
# Mirrored by ``FROM_RUNTTESTS_ACTIVE_TARGETS`` in
# ``scripts/run_upstream_runtests.py``; the variants triad pins both sets.
FROM_RUNTTESTS_ACTIVE_TARGETS = frozenset(
    {"stock-ghc-oracle", "jvm", "jvm-temurin", "jvm-graal"})

# Canonical stock-oracle identity (Lane 75): unmodified upstream
# ``ghc-9.14.1`` renders as the single canonical ``"stock"`` target.
# ``"stock-ghc-oracle"`` is the legacy pre-taxonomy label: accepted on
# ingest and in every baseline/render lookup for backwards compatibility
# with archived stores and synthetic fixtures, always canonicalized to
# ``"stock"`` for storage and display.
STOCK_TARGETS = ("stock", "stock-ghc-oracle")


def canonical_matrix_target(target):
    """Canonical stored/display label for a matrix target.

    The legacy ``"stock-ghc-oracle"`` label canonicalizes to ``"stock"``;
    every other label passes through unchanged (including ``""``).
    """
    if target == "stock-ghc-oracle":
        return "stock"
    return target


def is_stock_target(target) -> bool:
    """True for either stock-oracle label (canonical or legacy)."""
    return target in STOCK_TARGETS


def resolve_runtests_target(target):
    """Validate a ``--from-runtests --target`` to its stored matrix label.

    Accepted keys ingest verbatim (canonical variant keys keep their
    exact variant identity; active pre-canonical labels stay comparable
    for the stock-oracle and earlier JVM-lane baselines), so the JUnit +
    summary evidence flows through the identical classification and
    ``SUMMARY`` rendering path on all 8 variants.  The legacy
    ``"stock-ghc-oracle"`` label canonicalizes to ``"stock"`` on ingest.
    Stale matrix labels (remaining :data:`TARGETS` members such as
    ``jvm-temurin25``) and unknown keys raise ``ValueError`` instead of
    landing on a non-comparable facet.
    """
    if target == "stock-ghc-oracle":
        return "stock"
    if (target in CANONICAL_VARIANT_KEYS
            or target in FROM_RUNTTESTS_ACTIVE_TARGETS):
        return target
    if target in TARGETS:
        raise ValueError(
            "legacy matrix target %r: re-run ingestion with its canonical "
            "compiler variant key (one of: %s); see "
            "scripts/compiler_variants.py"
            % (target, ", ".join(sorted(CANONICAL_VARIANT_KEYS))))
    raise ValueError(
        "unknown --from-runtests target %r: want a canonical variant key "
        "(%s) or an active matrix label (%s)"
        % (target, ", ".join(sorted(CANONICAL_VARIANT_KEYS)),
           ", ".join(sorted(FROM_RUNTTESTS_ACTIVE_TARGETS))))
try:
    from scripts.dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )
except ImportError:  # direct ``scripts/`` execution puts helpers on sys.path
    from dashboard_chrome import (
        annotate_client_js as _annotate_client_js,
        chrome_css as _chrome_css,
        redact_toggle_js as _redact_toggle_js,
        render_cockpit_nav as _render_cockpit_nav,
        live_client_js as _live_client_js,
        theme_toggle_js as _theme_toggle_js,
    )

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
# Tooltips stay concise plain English: each names what happened to the
# test, never just the code.
STATUS_DESCRIPTIONS = {
    "PASS": "test built and its output matched what upstream GHC expects",
    "FAIL": ("test failed: would not compile (FAIL:COMPILE), timed out "
             "(FAIL:COMPILE_TIMEOUT), crashed when run, or printed "
             "wrong output / wrong exit code"),
    "EXPECTED_BROKEN": ("upstream already logged this as an expected fail "
                        "(expect_broken in its .T file), and it failed "
                        "as expected"),
    "UNEXPECTED_PASS": ("upstream marked this test broken, but it passed "
                        "-- usually good news worth upstreaming"),
    "BLOCKED": ("could not even try: needs Makefile, GHCi, or multi-stage "
                "harness features the standalone runner does not have"),
    "SKIPPED": "does not apply to this platform or build way, so not tried",
    "NOT_RUN": "no result recorded for this test in this run",
}

# Fine-grained verdicts live only in the composition chart and hover
# cards: the raster buckets them into the coarse red FAIL above so one
# pixel keeps one meaning.  Swatches reuse ``COMP_COLORS``.
FINE_DESCRIPTIONS = {
    "FAIL:COMPILE": ("chart-only split of FAIL: the test source would "
                     "not compile (compile error, shown red in the raster)"),
    "TIMEOUT": ("chart-only split of FAIL: the test timed out "
                "(FAIL:COMPILE_TIMEOUT, FAIL:RUN_TIMEOUT, or FAIL:TIMEOUT; "
                "shown red in the raster)"),
}

# Plain-English glossary for the target-aware way labels rendered by
# :func:`way_display_label` (gate keys in parentheses are never renamed).
WAY_DESCRIPTIONS = {
    "normal (-O0)": "unoptimized build, the default developer way",
    "opt (-O1)": ("optimized build (-O1); called 'opt' (not 'optasm') on "
                 "managed targets such as jvm/clr/llvm so nobody mistakes "
                 "it for emitted native assembly"),
    "optasm (-O1)": ("optimized build (-O1) on native NCG/stock targets, "
                     "where the way really is the upstream 'optasm' way"),
    "O2 (-O2)": "heavily optimized build (-O2)",
    "threaded1 (-threaded -O0, -N2)": "unoptimized build on the threaded runtime (-N2)",
    "threaded2 (-threaded -O1, -N2)": "optimized build on the threaded runtime (-N2)",
    "threaded2_O2 (-threaded -O2, -N2)": "heavily optimized build on the threaded runtime (-N2)",
    "prof (-prof -fprof-auto, +RTS -p)": "profiled build with cost-centre attribution (.prof via +RTS -p)",
    "profasm (-prof -fprof-auto, +RTS -p)": "profiled native-codegen build with cost-centre attribution (.prof via +RTS -p)",
    "profthreaded (-prof -fprof-auto -threaded, +RTS -p -N2)": "profiled threaded build with cost-centre attribution (.prof via +RTS -p -N2)",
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
#
# Note [B3 Tally single pass]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# ``canonical_status`` runs per recorded outcome (thousands per
# ingested run), so the refinable-head vocabulary is a frozenset for
# O(1) lookup; ``_tally_summary_counts`` likewise dispatches the
# direct coarse buckets through ``_TALLY_DIRECT`` instead of an
# eight-way string-compare chain (the ``FAIL`` residual keeps its
# exact compile/timeout split below, untouched).
_COARSE_HEADS = frozenset(("FAIL", "BLOCKED", "SKIPPED"))
_TALLY_DIRECT = {
    "PASS": "passed",
    "UNEXPECTED_PASS": "xpass",
    "EXPECTED_BROKEN": "xfail",
    "BLOCKED": "blocked",
    "SKIPPED": "skipped",
    "NOT_RUN": "notrun",
}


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

# Canonical facet-way spellings (Lane W183): the raw ``-O``/``-O1``/``O1``
# spellings all name the repo-level optimized way ``opt`` (``-O1``), so
# the ingestor stores the facet way canonicalized and a direct
# ``ingest --way O1`` cannot fork a second ``O1`` facet next to the
# ``opt`` facet measuring the same lane.  Mirrors ``WAY_ALIASES`` /
# ``normalize_way`` in ``scripts/run_upstream_runtests.py`` and
# ``scripts/pixel_auto_ingest.py`` (same four-key map, same direction).
WAY_ALIASES = {
    "-O": "opt",
    "-O1": "opt",
    "O1": "opt",
    "opt": "opt",
}

# Ways the pixel matrix ingests and the viewer labels (mirror
# ``KNOWN_WAYS`` in ``scripts/run_upstream_runtests.py``): the batch
# ways ``normal``/``optasm``/``optllvm``/``opt``, ``O2``, the profiling
# ways, the threaded lanes, and the ghci lanes.  ``opt`` (repo-level
# ``-O1`` lane) vs ``O2`` vs ``normal`` stay three distinct facets:
# normalization only folds alternative ``-O1`` spellings, never across
# optimization levels.  Anything else fails closed at ingest: an
# unknown ``--way`` would otherwise fork a non-comparable facet and
# silently poison cross-way comparison.
KNOWN_FACET_WAYS = frozenset({
    "normal", "opt", "optasm", "optllvm", "O2",
    "prof", "profasm", "profthreaded",
    "threaded1", "threaded2", "threaded2_O2",
    "ghci", "ghci-opt",
})


def normalize_way(way):
    """Canonicalize a facet-way spelling to its stored facet key.

    ``-O``/``-O1``/``O1``/``opt`` all become ``opt``; every other token
    passes through unchanged for :func:`validate_facet_way` to accept
    or refuse.  Non-string tokens pass through untouched (validation
    fails them closed).
    """
    if isinstance(way, str) and way in WAY_ALIASES:
        return WAY_ALIASES[way]
    return way


def validate_facet_way(way, label="--way"):
    """Canonicalize *way* and refuse unknown/empty facet ways.

    Returns the stored facet key (``O1`` -> ``opt``).  Non-strings,
    empty/whitespace-only strings, NUL-carrying strings, and strings
    outside :data:`KNOWN_FACET_WAYS` raise ``ValueError`` naming
    *label* (``--way`` or ``--source-way``), so a typo such as ``o2``
    or ``OPT`` can never fork a non-comparable facet.
    """
    if (not isinstance(way, str) or not way.strip() or "\0" in way):
        raise ValueError(
            "bad %s %r: pass a known facet way (one of: %s)"
            % (label, way, ", ".join(sorted(KNOWN_FACET_WAYS))))
    canonical = normalize_way(way)
    if canonical not in KNOWN_FACET_WAYS:
        raise ValueError(
            "bad %s %r: unknown way; want one of: %s"
            % (label, way, ", ".join(sorted(KNOWN_FACET_WAYS))))
    return canonical


# Targets whose backend is managed/JVM-like or otherwise non-NCG: the
# upstream ``optasm`` way name would falsely imply emitted native
# assembly there, so the viewer renders the honest ``opt (-O1)``
# label instead (the underlying ``.T`` gate key stays ``optasm``).
# Mirrored by ``MANAGED_TARGET_PREFIXES``/``JAR_BACKEND_VARIANT_KEYS``
# in ``scripts/run_upstream_runtests.py``.
MANAGED_TARGET_PREFIXES = ("jvm", "clr", "wasm", "llvm")

# Canonical jar-backend variant keys: JVM bytecode that cannot run
# directly (native temurin-ncg/temurin-llvm stay unmanaged).
JAR_BACKEND_VARIANT_KEYS = frozenset({"temurin-jar", "graal-jar"})


def is_managed_target(target) -> bool:
    """True for non-NCG targets where ``optasm`` must not imply asm."""
    text = str(target or "")
    return (text.startswith(MANAGED_TARGET_PREFIXES)
            or text in JAR_BACKEND_VARIANT_KEYS)


def way_display_label(way, target=None) -> str:
    """Human-truthful viewer label for a ``(target, way)`` facet.

    ``normal`` is unoptimized (``-O0``); the optimized batch way is
    ``opt (-O1)`` on managed targets and ``optasm (-O1)`` on native
    NCG/stock targets; ``O2`` and the threaded ways name their real
    flags. Unknown ways (``ghci``/``ghci-opt``) pass through
    unchanged: labels never rewrite gate keys.
    """
    if way == "normal":
        return "normal (-O0)"
    if way == "optasm":
        return "opt (-O1)" if is_managed_target(target) else "optasm (-O1)"
    if way == "O1" or way == "opt":
        return "opt (-O1)"
    if way == "O2":
        return "O2 (-O2)"
    if way == "threaded1":
        return "threaded1 (-threaded -O0, -N2)"
    if way == "threaded2":
        return "threaded2 (-threaded -O1, -N2)"
    if way == "threaded2_O2":
        return "threaded2_O2 (-threaded -O2, -N2)"
    if way == "prof":
        return "prof (-prof -fprof-auto, +RTS -p)"
    if way == "profasm":
        return "profasm (-prof -fprof-auto, +RTS -p)"
    if way == "profthreaded":
        return "profthreaded (-prof -fprof-auto -threaded, +RTS -p -N2)"
    return str(way)


def facet_display_label(target, way) -> str:
    """Full ``Target x Way`` facet label for selectors and KPI cards."""
    return "%s / %s" % (target, way_display_label(way, target))


def way_tooltip(way) -> str:
    """Tooltip attribution keeping the true ``.T`` gate key visible."""
    return "GHC way: %s" % way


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


PRE_CMD_FAILED_RAW = "BLOCKED:PRE_CMD_FAILED"
_PRE_CMD_FAILED_RE = re.compile(r"pre[_ ]cmd\s+failed", re.IGNORECASE)


def is_pre_cmd_failed(text):
    """True when *text* names a ``pre_cmd failed`` harness reason.

    The test never ran (setup recipe failed, e.g. the perf
    ``size_hello_*_gzip`` cluster on darwin-4), so it routes to
    BLOCKED -- never FAIL (a fake regression) and never
    EXPECTED_BROKEN under gates (a masked harness failure).
    Non-strings fail closed.  Mirrors
    ``testsuite_expected.is_pre_cmd_failed``.
    """
    return isinstance(text, str) and bool(_PRE_CMD_FAILED_RE.search(text))


def precmd_blocked_raw(raw, text):
    """Upgrade a bare ``FAIL`` raw to the pre_cmd BLOCKED raw, else *raw*."""
    if raw == "FAIL" and is_pre_cmd_failed(text):
        return PRE_CMD_FAILED_RAW
    return raw


def normalize_raw_status(raw):
    """Canonicalize a noisy raw status (stderr-flavoured spellings).

    Whitespace/case-folded known tokens map to the accepted ingest
    spellings; ``FAIL:<reason>``-style prefixes keep their reason.
    Unknown text passes through stripped (downstream ``NOT_RUN``);
    non-strings pass through untouched.  Normalization only folds
    spelling -- a FAIL token never becomes PASS/XPASS (INV-TEST-003).
    Delegates to ``testsuite_expected.normalize_raw_status`` when that
    module is importable; the local fallback below is kept byte-synced
    with it (reason underscores stripped, empty reason dropped).
    """
    if _expected_normalize_raw_status is not None:
        return _expected_normalize_raw_status(raw)
    if not isinstance(raw, str):
        return raw
    s = raw.strip()
    low = s.lower().replace(" ", "_")
    known = {"pass": "PASS", "expected_pass": "PASS",
             "fail": "FAIL", "unexpected_failure": "FAIL",
             "fail_expected": "EXPECTED_BROKEN",
             "expected_fail": "EXPECTED_BROKEN",
             "pass_unexpected": "UNEXPECTED_PASS",
             "unexpected_pass": "UNEXPECTED_PASS", "xpass": "UNEXPECTED_PASS",
             "blocked": "BLOCKED", "skipped": "SKIPPED", "way_na": "SKIPPED"}
    if low in known:
        return known[low]
    head, sep, tail = low.partition(":")
    if sep and head in known:
        # ``low`` folds spaces to underscores, so ``FAIL: pre cmd`` arrives
        # as ``fail:_pre_cmd``; strip those separator underscores or the
        # reason gains a spurious leading ``_`` downstream never matches.
        reason = tail.strip().strip("_").split()[0] if tail.strip("_") else ""
        return "%s:%s" % (known[head], reason.upper()) if reason else known[head]
    return s


def _norm_suite(suite):
    """Suite spelling hygiene: ``\\`` -> ``/``, strip ``./``/trailing ``/``,
    collapse ``//`` -- runtests dirs arrive in all of these spellings.
    Mirrors ``testsuite_expected._norm_suite``."""
    s = str(suite or "").replace("\\", "/").strip()
    while s.startswith("./"):
        s = s[2:]
    while "//" in s:
        s = s.replace("//", "/")
    return s.rstrip("/")


def _gates(test):
    """Gate tags, failing closed on malformed shapes.

    A bare string (``"expect_broken"``) would substring-match gate
    checks and a dict would iterate its keys -- both are malformed
    catalog records, so they raise ``ValueError`` (callers fail
    closed to ``unknown``) rather than granting a genuine tag.
    Synced with ``testsuite_expected._gates``.  Valid catalog records
    always carry ``g`` as a list (or omit it), so no valid verdict
    changes.
    """
    gates = test.get("g")
    if gates is None:
        return []
    if not isinstance(gates, (list, tuple)):
        raise ValueError("malformed gates %r" % (gates,))
    return gates


def _expect_broken(test, way):
    # Structured entries (xb) are way-precise: a bare ticket applies to
    # every way, a [ticket, ways] entry only to its listed ways. Without
    # structured entries, fall back to the legacy gate tags.  Malformed
    # structured entries (wrong arity, bare-string ways that would
    # substring-match) raise ValueError so callers fail closed to
    # `unknown`, never to a genuine/stale tag.  Tuple entries are
    # way-precise like lists.  Delegates to
    # ``testsuite_expected.expect_broken`` when importable; the local
    # fallback below is kept synced with it.
    if _expected_expect_broken is not None:
        return _expected_expect_broken(test, way)
    if not isinstance(test, dict):
        raise ValueError("unknown test record %r" % (test,))
    xb = test.get("xb")
    if xb:
        if not isinstance(xb, (list, tuple)):
            # A string/dict xb would iterate chars/keys and fall into the
            # bare-ticket branch below, failing open to genuine.
            raise ValueError("malformed xb %r" % (xb,))
        for entry in xb:
            if isinstance(entry, (list, tuple)):
                if len(entry) != 2:
                    raise ValueError("malformed xb entry %r" % (entry,))
                _ticket, ways = entry
                if ways is not None and not isinstance(ways, (list, tuple)):
                    raise ValueError("malformed xb ways %r" % (ways,))
                if not ways or way in ways:
                    return True
            elif entry is None or (isinstance(entry, int)
                                   and not isinstance(entry, bool)):
                # Bare ticket (or ticket-less marker, ``None`` as emitted
                # for digit-less aliases) applies to every way.
                return True
            else:
                raise ValueError("malformed xb entry %r" % (entry,))
        return False
    gates = _gates(test)
    if "expect_broken_for" in gates:
        return True
    return "expect_broken" in gates


#: Runners whose action executes the linked program. Mirrors
#: ``run_full_testsuite_matrix.RUNNERS_RUN`` (kept local: this module
#: must stay importable without the runner).
_RUN_LANE_RUNNERS = frozenset({
    "compile_and_run", "multimod_compile_and_run",
    "multi_compile_and_run", "warn_and_run", "run", "compile_run",
    "backpack_run",
})


def _expect_fail_gated(test):
    """Upstream ``expect_fail`` honored exactly where it transfers.

    Pinned upstream ``testlib`` gives ``expect_fail`` the same
    expectation semantics as ``expect_broken`` (``opts.expect =
    'fail'`` either way): a failure is expected, so the matrix must
    not report it as an unexpected regression. Two fail-closed
    guards keep this from hiding genuine signals the flat catalog
    gate cannot resolve:

    * platform-conditional markers stay loud: a co-present
      ``arch_specific``/``os_specific`` gate means the ``.T`` wraps
      the marker in ``when``/``unless`` over arch/OS the catalog
      does not record (e.g. ``when(arch('wasm32'),
      expect_fail)``), so honoring it flat would bury failures on
      platforms the marker never covered;
    * run lanes stay loud: run-lane ``expect_fail`` markers usually
      guard OS/process behaviour (Windows handles, signals, ``req_process``)
      that does not transfer to the JVM lane, whose link/run
      environment differs systematically from upstream.

    Passes never consult this predicate (a passing ``expect_fail``
    test stays ``PASS``, mirroring the stock oracle ingestion),
    and ``_fail``-lane unexpected compile success never maps here
    (callers downgrade that path back to ``FAIL``).

    Delegates to ``testsuite_expected.expect_fail_gated`` when
    importable; the local fallback below is kept synced with it.
    """
    if _expected_expect_fail_gated is not None:
        return _expected_expect_fail_gated(test)
    if not isinstance(test, dict):
        raise ValueError("unknown test record %r" % (test,))
    gates = _gates(test)
    if "expect_fail" not in gates:
        return False
    if "arch_specific" in gates or "os_specific" in gates:
        return False
    return str(test.get("r") or "") not in _RUN_LANE_RUNNERS


#: Suites whose upstream ``all.T`` file-scopes ``setTestOpts(req_th)``
#: (``th/all.T``, ``th/overloaded/all.T``): the catalog records no inline
#: ``req_th`` gate for their tests, but the lane evaluates every one as
#: req_th-gated. Mirrors ``run_pureth_burndown.FILE_SCOPED_REQ_TH_SUITES``
#: (kept local: this module must stay importable without the runner).
_FILE_SCOPED_REQ_TH_SUITES = frozenset({"th", "th/overloaded"})

#: Audited pinned-``all.T`` suites beyond the two file-scoped roots
#: (w273-s1c audit): every testlib invocation in these suites carries
#: ``req_th``/``req_interp`` inline (``th/T2014``, ``th/should_compile/
#: T13949|T24081|T24870|T8025``) or file-scoped (``th/T20674``:
#: ``setTestOpts(req_interp)``; its sole test is expect_broken-guarded
#: below). Catalog records for them normally carry the inline gate, so
#: this fallback only fires for minimal/id-only records (e.g. the
#: unmatched-evidence path) that lost ``g``. Deliberately NOT a blanket
#: ``th/`` prefix: ``th/TH_linker`` and ``th/wasm`` have no req_th in
#: pinned ``all.T``, and generic ``*/should_fail`` is mostly gateless --
#: their XPASS verdicts stay genuine signals.
_AUDITED_REQ_TH_SUITES = frozenset({
    "th/T2014", "th/T20674", "th/should_compile/T13949",
    "th/should_compile/T24081", "th/should_compile/T24870",
    "th/should_compile/T8025",
})


def _suite_is_file_scoped_req_th(suite):
    """True when *suite* is audited req_th/req_interp-uniform upstream.

    ``annotations/`` is uniform in pinned ``all.T`` (``should_compile``
    and ``should_fail`` declare ``req_th`` on every test;
    ``should_compile/th`` declares ``req_interp``; ``should_run``
    declares ``req_th``), modulo the expect_broken/expect_fail guards
    in :func:`_stale_req_th_xpass` which always run first.
    """
    suite = _norm_suite(suite)
    return (suite in _FILE_SCOPED_REQ_TH_SUITES
            or suite in _AUDITED_REQ_TH_SUITES
            or suite.startswith("annotations/"))


def _stale_req_th_xpass(test, way):
    """True when an XPASS rests solely on the stale req_th expectation.

    Upstream funnels ``req_th`` to ``req_interp`` to ``expect='fail'``
    when ``config.have_interp`` is false (w254 model). On the hermetic
    PureTH lane (``have_interp=False``, zero iserv) a genuinely passing
    th test therefore surfaces as an unexpected pass, while stock
    (``have_interp=True``) reports plain PASS -- e.g. ``ClosedFam1TH``,
    ``TH_overloaded_csp``, ``Lift_ByteArray``. That expectation is
    stale, not a product signal, so the pass is a pass. A genuine
    ``expect_broken`` (structured ``xb`` or gate tag) or ``expect_fail``
    gate keeps its XPASS verbatim (``INV-TEST-001``): only the
    req_th/req_interp-only class normalizes.

    Delegates to ``testsuite_expected.stale_req_th_xpass`` when
    importable; the local fallback below is kept synced with it.
    """
    if _expected_stale_req_th_xpass is not None:
        return _expected_stale_req_th_xpass(test, way)
    if _expect_broken(test, way):
        return False
    gates = _gates(test)
    # No blanket ``expect_broken_for`` gate-tag block here: when xb is
    # absent ``_expect_broken`` above already honored the legacy tag,
    # and when xb is present it is way-precise -- e.g. ``th:T25252``
    # (xb ``[[25260, ['ext-interp']]]``) is not expect-broken on
    # ``normal``, so its only fail expectation there is the stale
    # req_th funnel and its XPASS is a genuine pass. ``expect_fail``
    # stays blanket-blocked (platform/run-lane conditional upstream).
    if "expect_fail" in gates:
        return False
    if "req_th" in gates or "req_interp" in gates:
        return True
    suite = str(test.get("s") or "")
    if not suite:
        suite = str(test.get("id") or "").split(":", 1)[0]
    return _suite_is_file_scoped_req_th(_norm_suite(suite))


def classify_ingested(raw_status, test, way, apply_gates=True):
    """Map a raw source verdict to a matrix status for *test*.

    Gate-based reclassification (FAIL on an ``expect_broken``-gated test
    reproduces the upstream expectation as EXPECTED_BROKEN; PASS there is an
    UNEXPECTED_PASS) applies only to sources that carry no expectation of
    their own (the ledger).  Sources with their own verdict taxonomy
    (campaign, stock oracle) keep the source verdict verbatim
    (``INV-TEST-001``); their gates stay visible in the inspector payload.
    """
    raw_status = normalize_raw_status(raw_status)
    if raw_status in ("PASS", "pass", "expected_pass"):
        if apply_gates and _expect_broken(test, way):
            return "UNEXPECTED_PASS"
        return "PASS"
    if raw_status in ("FAIL", "fail", "unexpected_failure") or (
            isinstance(raw_status, str) and raw_status.startswith("FAIL:")):
        if apply_gates and (_expect_broken(test, way)
                             or _expect_fail_gated(test)):
            return "EXPECTED_BROKEN"
        return "FAIL"
    if raw_status in ("fail_expected", "expected_fail", "EXPECTED_BROKEN"):
        return "EXPECTED_BROKEN"
    if raw_status in ("pass_unexpected", "unexpected_pass", "XPASS",
                      "UNEXPECTED_PASS"):
        # Stale req_th-only XPASS is a genuine pass (see
        # :func:`_stale_req_th_xpass`); every other XPASS, in
        # particular a genuine expect_broken one, stays verbatim.
        if _stale_req_th_xpass(test, way):
            return "PASS"
        return "UNEXPECTED_PASS"
    if raw_status in ("BLOCKED", "blocked") or (
            isinstance(raw_status, str)
            and raw_status.startswith("BLOCKED:")):
        return "BLOCKED"
    if raw_status in ("SKIPPED", "skipped", "WAY_NA") or (
            isinstance(raw_status, str)
            and raw_status.startswith("SKIPPED:")):
        return "SKIPPED"
    return "NOT_RUN"


_XPASS_RAWS = frozenset(("pass_unexpected", "unexpected_pass", "XPASS",
                         "UNEXPECTED_PASS"))


def _xpass_bucket(test):
    if _xpass_suite_bucket is not None and isinstance(test, dict):
        return _xpass_suite_bucket(test)
    suite = str(test.get("s") or "") if isinstance(test, dict) else ""
    if not suite and isinstance(test, dict):
        suite = str(test.get("id") or "").split(":", 1)[0]
    suite = _norm_suite(suite)
    if suite == "th" or suite.startswith("th/"):
        return "th"
    if suite == "annotations" or suite.startswith("annotations/"):
        return "annotations"
    if "should_fail" in suite.split("/"):
        return "should_fail"
    return suite.split("/", 1)[0] if suite else "unknown"


def xpass_diagnostic(raw_status, test, way):
    """Tag one ingested verdict for XPASS dashboard triage (w275).

    Returns ``{status, tag, bucket, genuine}``: *status* is exactly
    :func:`classify_ingested` (real FAILs stay FAIL -- INV-TEST-003);
    *tag* is ``genuine_expect_broken``/``genuine_expect_fail`` (really
    implemented, worth upstreaming), ``stale_req_th`` (normalized to
    PASS), ``gateless`` (missing-expectation diagnostic, stays
    UNEXPECTED_PASS for audit), ``unknown`` (malformed record: never
    normalized), or ``not_xpass`` for non-XPASS raws.  A malformed
    record that makes classification raise fails closed: XPASS raws
    stay UNEXPECTED_PASS/unknown, never PASS.
    """
    raw_status = normalize_raw_status(raw_status)
    try:
        status = classify_ingested(raw_status, test, way)
    except Exception:
        if raw_status in _XPASS_RAWS:
            return {"status": "UNEXPECTED_PASS", "tag": "unknown",
                    "bucket": _xpass_bucket(test), "genuine": True}
        raise
    if raw_status not in _XPASS_RAWS and status != "UNEXPECTED_PASS":
        # Ledger PASS on an expect_broken test is an XPASS by gate:
        return {"status": status, "tag": "not_xpass",
                "bucket": _xpass_bucket(test), "genuine": False}
    if not isinstance(test, dict) or not test:
        return {"status": status, "tag": "unknown",
                "bucket": _xpass_bucket(test), "genuine": True}
    if status == "PASS" and _stale_req_th_xpass(test, way):
        tag = "stale_req_th"
    elif _expect_broken(test, way):
        tag = "genuine_expect_broken"
    elif "expect_fail" in _gates(test):
        # classify_ingested never normalizes expect_fail XPASS.
        tag = "genuine_expect_fail"
    elif status == "PASS":
        tag = "stale_req_th"
    else:
        tag = "gateless"
    return {"status": status, "tag": tag, "bucket": _xpass_bucket(test),
            "genuine": tag.startswith("genuine_")}


def xpass_triage_counts(outcomes, by_id, way):
    """Count surviving UNEXPECTED_PASS cells by ``bucket:tag``.

    *outcomes* maps test id to a raw or classified status; stale
    ``req_th`` XPASS normalize to PASS and drop out, so the counts
    split genuinely implemented passes from gateless diagnostics in
    the top buckets (``th/``, ``annotations/``, ``should_fail/``) for
    dashboard triage.  Unknown test ids count as ``unknown:unknown``.
    """
    counts = {}
    for tid, raw in (outcomes or {}).items():
        test = (by_id or {}).get(tid)
        diag = xpass_diagnostic(raw, test, way)
        if diag["status"] == "UNEXPECTED_PASS":
            key = "%s:%s" % (diag["bucket"], diag["tag"])
            counts[key] = counts.get(key, 0) + 1
    return counts


def _cell_status(raw_outcomes, test, way):
    """Collapse retry attempts to one cell: any FAIL wins, else first hit.

    Priority ``FAIL > EXPECTED_BROKEN > UNEXPECTED_PASS > PASS > BLOCKED >
    SKIPPED > NOT_RUN`` keeps a flaky red pixel red instead of letting the
    last retry decide (see Note [Gated verdicts survive retry collapse]);
    mixed groups are reported via the run's ``flaky`` map so no verdict is
    silently dropped.
    """
    # See Note [Gated verdicts survive retry collapse].
    order = {"FAIL": 0, "EXPECTED_BROKEN": 1, "UNEXPECTED_PASS": 2,
             "PASS": 3, "BLOCKED": 4, "SKIPPED": 5, "NOT_RUN": 6}
    ranked = sorted(((order.get(classify_ingested(o, test, way), 9), o)
                     for o in raw_outcomes))
    return classify_ingested(ranked[0][1], test, way)


# Note [Gated verdicts survive retry collapse]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Fact: :func:`classify_ingested` maps a gated retry (``PASS`` on an
# ``expect_broken`` test, ``FAIL`` on one) to ``UNEXPECTED_PASS`` /
# ``EXPECTED_BROKEN``, while an ungated retry of the same cell maps to
# bare ``PASS`` / ``FAIL`` / ``SKIPPED``.
# Fact: the old ``_cell_status`` priority only ranked the four ungated
# coarse statuses, so both gated verdicts fell into the ``9`` fallback
# bucket: a ``[PASS, UNEXPECTED_PASS]`` retry group collapsed to bare
# ``PASS`` and a ``[SKIPPED, EXPECTED_BROKEN]`` group to ``SKIPPED``,
# silently erasing the recorded expectation signal (on the Wave-1
# ``temurin-jar`` lane that signal is 363 ``UNEXPECTED_PASS`` cells).
# Inference: rank every coarse status explicitly with any ``FAIL`` still
# first (gates never weaken a failure: ``INV-TEST-003``), gated verdicts
# next (they carry strictly more expectation information than the bare
# verdict beside them, and ``EXPECTED_BROKEN`` outranks
# ``UNEXPECTED_PASS`` to preserve the historical FAIL-spelling-wins raw
# tiebreak within gated retries), and non-execution last.  The ``9``
# fallback now only catches values :func:`classify_ingested` can never
# return, i.e. it is unreachable rather than a silent misbucket.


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
            # Note [B3 Ledger-ingest single pass]: one pass over the
            # way's events collects outcome raws, earliest timestamp,
            # and per-cell status/flakiness together (the old code
            # scanned ``attempts`` three extra times: status dict,
            # flaky dict with two ``set()`` builds per cell, and a
            # full sort just for the minimum timestamp).
            attempts = {}
            ts = None
            for ev in wevs:
                stamp = ev.get("executed_at_utc", "")
                if ts is None or stamp < ts:
                    ts = stamp
                tid = _canon(ev.get("suite", ""), ev.get("test", ""))
                if tid in by_id:
                    attempts.setdefault(tid, []).append(ev.get("outcome"))
            outcomes = {}
            flaky = {}
            for tid, raws in attempts.items():
                outcomes[tid] = _cell_status(raws, by_id[tid], way)
                uniq = sorted(set(raws))
                if len(uniq) > 1:
                    flaky[tid] = uniq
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
        "target": "stock",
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


# --------------------------------------------------------------------------
# Upstream runtests.py evidence ingestion (zero-Hadrian JUnit + summary)
# --------------------------------------------------------------------------

# Upstream ``--summary-file`` verdict sections mapped to raw source verdicts
# (fed through :func:`classify_ingested`).  The driver only lists unexpected
# outcomes per test; expected failures stay count-only upstream, so an
# explicit ``Expected failures:``/``Expected broken:`` section (same
# ``<dir>  <test> [<reason>] (<way>)`` line shape) carries EXPECTED_BROKEN
# evidence when the caller has it.  ``Framework warnings:`` is informational
# (it never fails the driver) and records no outcome.  Within a FAIL
# section, a ``[pre_cmd failed: N]`` reason upgrades via
# :func:`precmd_blocked_raw` to BLOCKED (see :func:`is_pre_cmd_failed`);
# every other framework/unexpected reason stays FAIL (INV-TEST-003).
_RUNTESTS_SUMMARY_SECTIONS = {
    "unexpected passes": "unexpected_pass",
    "unexpected failures": "FAIL",
    "unexpected stat failures": "FAIL",
    "framework failures": "FAIL",
    "expected failures": "fail_expected",
    "expected broken": "fail_expected",
}

# Upstream summary entry: ``   <directory>  <testname> [<reason>] (<way>)``.
_RUNTESTS_ENTRY_RE = re.compile(
    r"^\s*(?P<dir>\S+)\s+(?P<test>\S+)\s+(?P<reason>\[.*\])\s+"
    r"\((?P<way>[^()]+)\)\s*$")

# Upstream JUnit testcase name: ``<testname>(<way>)``; the ``classname``
# attribute repeats the way, never the suite directory.
_TESTCASE_NAME_RE = re.compile(r"^(?P<test>.+)\((?P<way>[^()]+)\)\s*$")

# Note [JUnit control-byte sanitization]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Upstream ``runtests.py`` embeds captured compiler output verbatim in
# JUnit ``<failure>``/``<error>`` text.  The runner baseline carries
# ``-fdiagnostics-color=never``, but a test's own ``extra_hc_opts``
# legitimately overrides it (per-test options follow the baseline, so
# e.g. a color-exercising test such as ``T24172`` re-enables color and
# leaves raw ANSI CSI bytes -- ``ESC`` ``0x1b``, e.g. ``\x1b[;1m`` --
# in ``junit.xml``).  Those bytes are illegal in XML 1.0 (below
# ``0x20`` only ``0x09``/``0x0a``/``0x0d`` survive), so a strict parse
# fails with ``not well-formed (invalid token)`` and the whole
# ``temurin-jar`` ingest is lost for 5 dirty lines out of 65,698.
#
# :func:`_read_sanitized_junit_bytes` strips exactly the XML-1.0-illegal
# ASCII control bytes (``0x00-0x08``, ``0x0b-0x0c``, ``0x0e-0x1f``,
# including ANSI ``0x1b``) at the byte level before parsing.  Byte-level
# stripping is encoding-agnostic for this set (these values never occur
# in multi-byte UTF-8 sequences), and the bytes handed to ``ET``
# keep the document's own encoding declaration, so genuinely malformed
# inputs -- truncated XML, mismatched closing tags, a wrong root --
# still fail closed below exactly as before.  Sanitization never
# invents structure: it only deletes bytes no well-formed XML 1.0
# document may contain.
_JUNIT_ILLEGAL_BYTES_RE = re.compile(rb"[\x00-\x08\x0b\x0c\x0e-\x1f]")


def _read_sanitized_junit_bytes(junit_path):
    """Read JUnit XML bytes with XML-1.0-illegal control bytes removed.

    Returns the sanitized bytes for ``ET.fromstring`` (the declaration
    still governs decoding).  Unreadable files raise ``ValueError``.
    """
    try:
        raw = Path(junit_path).read_bytes()
    except OSError as exc:
        raise ValueError("cannot read JUnit XML %s: %s" % (junit_path, exc))
    return _JUNIT_ILLEGAL_BYTES_RE.sub(b"", raw)


def _junit_detail_text(tc):
    """Compact diagnostic note for one JUnit ``<testcase>`` element.

    Concatenates the ``type``/``message`` attributes and element text of
    the first ``<failure>``/``<error>``/``<skipped>`` child (whitespace
    collapsed, capped at 2000 chars).  Bare ``PASS`` cases carry ``""``.
    """
    for child in tc:
        if child.tag in ("failure", "error", "skipped"):
            bits = []
            for attr in ("type", "message"):
                val = (child.get(attr) or "").strip()
                if val:
                    bits.append(" ".join(val.split()))
            # Element text keeps its line structure (never whitespace-
            # collapsed): catalog ``em`` normalisers such as
            # ``grep_errmsg`` match per line, so collapsing newlines
            # here would destroy their fidelity.
            text = "".join(child.itertext()).strip("\n")
            text = "\n".join(line.rstrip() for line in text.split("\n"))
            text = text.strip()
            if text:
                bits.append(text)
            note = ": ".join(bits)
            return note[:2000]
    return ""


def _parse_junit_time_ms(raw_time):
    """Parse JUnit ``<testcase time="...">`` seconds into integer milliseconds.

    Returns ``None`` when absent, non-numeric, NaN/Inf, or negative (fail-closed).
    """
    if raw_time is None or isinstance(raw_time, bool):
        return None
    try:
        secs = float(str(raw_time).strip())
    except (TypeError, ValueError):
        return None
    if not math.isfinite(secs) or secs < 0.0:
        return None
    return int(round(secs * 1000.0))


def parse_runtests_junit_with_timings(junit_path):
    """Parse upstream JUnit XML into ``(dir, test, way, raw, detail, time_ms)``.

    ``time_ms`` is the integer millisecond wall time parsed from the
    ``<testcase time="...">`` attribute (or ``None`` when absent/malformed).
    """
    try:
        root = ET.fromstring(_read_sanitized_junit_bytes(junit_path))
    except ET.ParseError as exc:
        raise ValueError("malformed JUnit XML %s: %s" % (junit_path, exc))
    if root.tag not in ("testsuites", "testsuite"):
        raise ValueError("malformed JUnit XML %s: root is <%s>, want "
                         "<testsuites>" % (junit_path, root.tag))
    entries = []
    for tc in root.iter("testcase"):
        name = tc.get("name")
        if not name:
            raise ValueError("malformed JUnit XML %s: testcase without "
                             "a name" % (junit_path,))
        match = _TESTCASE_NAME_RE.match(name)
        if match:
            test, way = match.group("test"), match.group("way")
            if "(" in test or ")" in test:
                raise ValueError(
                    "malformed JUnit XML %s: testcase name %r carries "
                    "parens (want <test>(<way>))" % (junit_path, name))
        else:
            if "(" in name or ")" in name:
                raise ValueError(
                    "malformed JUnit XML %s: testcase name %r has a "
                    "malformed way suffix (want <test>(<way>))" % (
                        junit_path, name))
            test, way = name, tc.get("classname") or "normal"
        raw = "PASS"
        for child in tc:
            if child.tag == "skipped":
                raw = "SKIPPED"
                break
            if child.tag in ("failure", "error"):
                ftype = (child.get("type") or "").casefold()
                detail_blob = " ".join(
                    [child.get("type") or "", child.get("message") or "",
                     "".join(child.itertext())])
                if is_pre_cmd_failed(detail_blob):
                    raw = PRE_CMD_FAILED_RAW
                    break
                if "unexpected pass" in ftype:
                    raw = "unexpected_pass"
                    break
                if "unexpected failure" in ftype:
                    raw = "FAIL"
                    break
                if "expected fail" in ftype:
                    raw = "fail_expected"
                    break
                if "fragile" in ftype:
                    raw = "fail_expected"
                    break
                raw = "FAIL"
        time_ms = _parse_junit_time_ms(tc.get("time"))
        entries.append((None, test, way, raw, _junit_detail_text(tc), time_ms))
    return entries


def parse_runtests_junit_with_details(junit_path):
    """Parse upstream JUnit XML into ``(dir, test, way, raw, detail)``.

    ``detail`` is the compact ``<failure>``/``<error>``/``<skipped>``
    diagnostic note from :func:`_junit_detail_text` (``""`` for bare
    ``PASS``).  Malformed XML or a wrong root raises ``ValueError``.
    Raw ANSI/control bytes (see Note [JUnit control-byte
    sanitization]) are stripped before parsing; truncated tags,
    mismatched tags, and wrong roots still raise ``ValueError``.
    """
    return [(d, t, w, r, detail)
            for (d, t, w, r, detail, _time_ms)
            in parse_runtests_junit_with_timings(junit_path)]


def parse_runtests_junit(junit_path):
    """Parse upstream JUnit XML into ``(dir, test, way, raw)`` entries.

    ``dir`` is always ``None``: upstream ``junit()`` emits only
    ``classname=<way>`` + ``name=<testname>(<way>)``, so suite-directory
    disambiguation comes from the summary file (see
    :func:`parse_runtests_summary`).  Bare testcases are ``PASS``;
    ``<skipped/>`` is ``SKIPPED``; a ``<failure>``/``<error>`` whose
    ``type`` names an unexpected pass is ``unexpected_pass`` (an
    unexpected failure is ``FAIL``, matched before the ``expected
    fail`` substring it contains; an expected failure is
    ``fail_expected``); a ``fragile failure`` type is
    ``fail_expected`` (see Note [Upstream fragile bucket is non-gating]);
    any other failure is ``FAIL``.
    Malformed XML or a wrong root raises ``ValueError``.

    Diagnostic text is dropped here; use
    :func:`parse_runtests_junit_with_details` when the caller needs the
    per-test ``details`` note.
    """
    return [(d, t, w, r)
            for (d, t, w, r, _detail)
            in parse_runtests_junit_with_details(junit_path)]


# Note [Shard JUnit merge (w254-03)]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Four-Mac sharded Pixel campaigns (``--shard k/4`` in
# ``scripts/run_upstream_runtests.py``) produce one ``junit.xml`` per
# shard, but ``ingest --from-runtests`` takes exactly one JUnit per
# ``(commit, target, way)`` run -- and its same-``run_id`` replace guard
# refuses a partial re-ingest, so feeding shards one by one can never
# accumulate.  :func:`merge_shard_junits` unions the shard documents
# into one deterministic merged JUnit that ingests as a single full
# run: inputs process in sorted-path order, ``<testcase>`` elements are
# carried over verbatim (deep copies, so per-test diagnostics, timings,
# and ``classname`` spellings survive byte-identical), duplicates key
# on ``(test, way)`` with FAIL-wins severity
# (``FAIL > unexpected_pass > fail_expected > PASS > BLOCKED:* >
# SKIPPED``;
# ties keep the first sorted input), and the merged
# ``<testsuite>`` counters are recomputed from the winners.  Output
# cases sort by ``(test, way)`` so re-merging is byte-stable.
# Anything malformed (missing/empty input list, unreadable XML, a
# testcase without a name) raises ``ValueError`` -- a merged run must
# never silently drop a shard.  ``BLOCKED:*`` (e.g. the pre_cmd_failed
# raw, which carries a ``<failure>`` element) ranks above SKIPPED --
# ordering follows :func:`_cell_status` (PASS > BLOCKED > SKIPPED) --
# instead of falling into the unknown-rank fallback below both.
_MERGE_SEVERITY = {"FAIL": 5, "unexpected_pass": 4, "fail_expected": 3,
                   "PASS": 2, "SKIPPED": 0}
_MERGE_BLOCKED_RANK = 1


def merge_shard_junits(junit_paths, out_path):
    """Merge shard JUnit XML files into one deterministic JUnit document.

    ``junit_paths`` names at least one shard ``junit.xml``;
    ``out_path`` receives the merged ``<testsuites>`` document and is
    returned as ``str``.  Raises ``ValueError`` on an empty input
    list, an unreadable/malformed shard, a nameless testcase, an
    empty merge, or an unwritable output.
    """
    inputs = [str(p) for p in (junit_paths or [])]
    if not inputs:
        raise ValueError("merge-shard-junits: no shard JUnit files given")
    winners: dict[tuple[str, str], tuple[int, str, object]] = {}
    for shard in sorted(inputs):
        try:
            entries = parse_runtests_junit_with_details(shard)
        except ValueError as exc:
            raise ValueError("merge-shard-junits: %s" % (exc,))
        try:
            root = ET.fromstring(_read_sanitized_junit_bytes(shard))
        except ET.ParseError as exc:
            raise ValueError("malformed JUnit XML %s: %s" % (shard, exc))
        elements = list(root.iter("testcase"))
        if len(elements) != len(entries):
            raise ValueError(
                "merge-shard-junits: %s parsed %d cases but holds %d "
                "<testcase> elements; refusing" % (shard, len(entries),
                                                  len(elements)))
        for (_d, test, way, raw, _detail), elem in zip(entries, elements):
            rank = _MERGE_SEVERITY.get(
                raw,
                _MERGE_BLOCKED_RANK
                if isinstance(raw, str) and raw.startswith("BLOCKED:")
                else -1)
            key = (test, way)
            prev = winners.get(key)
            if prev is None or rank > prev[0]:
                winners[key] = (rank, shard, elem)
    if not winners:
        raise ValueError("merge-shard-junits: %d shard file(s) hold no "
                         "testcases; refusing an empty merge"
                         % (len(inputs),))
    suite = ET.Element("testsuite", {"name": "merged-shards"})
    failures = errors = skipped = 0
    for test, way in sorted(winners):
        _rank, _shard, elem = winners[(test, way)]
        clone = copy.deepcopy(elem)
        suite.append(clone)
        has_failure = clone.find("failure") is not None
        has_error = clone.find("error") is not None
        if has_failure:
            failures += 1
        if has_error:
            errors += 1
        if clone.find("skipped") is not None:
            skipped += 1
    suite.set("tests", str(len(winners)))
    suite.set("failures", str(failures))
    suite.set("errors", str(errors))
    suite.set("skipped", str(skipped))
    doc = ET.Element("testsuites")
    doc.append(suite)
    try:
        ET.indent(doc)
    except (AttributeError, ValueError, TypeError):
        pass
    try:
        ET.ElementTree(doc).write(str(out_path), encoding="utf-8",
                                  xml_declaration=True)
    except (OSError, ValueError, TypeError) as exc:
        raise ValueError("merge-shard-junits: cannot write %s: %s"
                         % (out_path, exc))
    return str(out_path)


def parse_runtests_summary(summary_path):
    """Parse upstream ``--summary-file`` verdict sections.

    Returns ``(dir, test, way, raw)`` entries for the known verdict
    sections (see ``_RUNTESTS_SUMMARY_SECTIONS``); count-only lines and
    ``Framework warnings:`` record nothing.  Unreadable files raise
    ``ValueError``.
    """
    try:
        text = Path(summary_path).read_text(encoding="utf-8")
    except OSError as exc:
        raise ValueError("cannot read summary %s: %s" % (summary_path, exc))
    except UnicodeDecodeError as exc:
        raise ValueError("malformed summary %s: %s" % (summary_path, exc))
    entries, current = [], None
    for line in text.splitlines():
        stripped = line.strip()
        if stripped.endswith(":"):
            # Every header line ends the previous verdict section, known
            # or not: unrecognized headers (notably ``Framework
            # warnings:``, which is informational and records no
            # outcome) reset the verdict context to ``None`` instead of
            # inheriting it, so entries listed under them can never
            # bleed into the previous section's verdict.
            current = _RUNTESTS_SUMMARY_SECTIONS.get(
                stripped[:-1].casefold())
            continue
        match = _RUNTESTS_ENTRY_RE.match(line)
        if match and current is not None:
            entries.append((match.group("dir"), match.group("test"),
                            match.group("way"),
                            precmd_blocked_raw(current,
                                               match.group("reason"))))
    return entries


# --------------------------------------------------------------------------
# End-of-run summary capture (hover payload)
# --------------------------------------------------------------------------

_SUMMARY_MAX_CHARS = 2048
_SUMMARY_MAX_LINES = 40

# Per-test list sections that must never enter the stored hover block:
# the driver's verdict sections plus ``Framework warnings:`` (informational,
# never a failure, but still a long per-test list).
_SUMMARY_LIST_HEADERS = frozenset(
    list(_RUNTESTS_SUMMARY_SECTIONS) + ["framework warnings"])


def extract_overall_summary_block(summary_path_or_text):
    """Extract the compact ``OVERALL SUMMARY`` header/totals block.

    Accepts a summary-file path (``str``/``Path``) or the raw summary text.
    Returns the block from the ``OVERALL SUMMARY for test run ...`` header
    line through the totals, stopping before the long per-test verdict
    lists (``Unexpected failures:`` / ``Unexpected passes:`` /
    ``Framework failures:`` / ...).  The block is capped at 40 lines and
    2,048 chars so the hover payload stays compact while preserving the
    exact totals.  Missing headers, empty files, and unreadable inputs
    return ``""`` so callers fall back to a synthesized summary.
    """
    if isinstance(summary_path_or_text, (bytes, bytearray)):
        try:
            text = bytes(summary_path_or_text).decode("utf-8")
        except UnicodeDecodeError:
            return ""
    elif isinstance(summary_path_or_text, Path):
        try:
            text = summary_path_or_text.read_text(encoding="utf-8")
        except (OSError, UnicodeDecodeError):
            return ""
    elif isinstance(summary_path_or_text, str):
        candidate = summary_path_or_text
        if "\n" not in candidate and Path(candidate).is_file():
            try:
                text = Path(candidate).read_text(encoding="utf-8")
            except (OSError, UnicodeDecodeError):
                return ""
        else:
            text = candidate
    else:
        return ""
    lines = text.splitlines()
    start = None
    for i, line in enumerate(lines):
        if line.strip().startswith(("OVERALL SUMMARY", "SUMMARY for test run")):
            start = i
            break
    if start is None:
        return ""
    kept = []
    for line in lines[start:]:
        stripped = line.strip()
        if kept and stripped.endswith(":") \
                and stripped[:-1].casefold() in _SUMMARY_LIST_HEADERS:
            break
        kept.append(line)
        if len(kept) >= _SUMMARY_MAX_LINES:
            break
    while kept and not kept[-1].strip():
        kept.pop()
    block = "\n".join(kept)
    if len(block) > _SUMMARY_MAX_CHARS:
        cut = block[:_SUMMARY_MAX_CHARS]
        newline = cut.rfind("\n")
        block = cut if newline < 0 else cut[:newline]
    return block


def _tally_summary_counts(outcome_values):
    """Tally raw outcome values into named summary buckets.

    *outcome_values* is an iterable of ``(status, weight)`` pairs, so
    both a run ``outcomes`` dict (weight 1 per test) and a precomputed
    raw-status ``->`` count mapping feed the same buckets.
    ``FAIL:COMPILE`` and ``FAIL:*TIMEOUT*`` split out exactly as
    :func:`fine_bucket` does; the residual is runtime FAIL.
    Genuinely unknown statuses raise ``ValueError`` via
    :func:`canonical_status` instead of silently misreporting.
    """
    tally = {"passed": 0, "xpass": 0, "xfail": 0, "fail": 0,
             "compile_fail": 0, "timeouts": 0, "blocked": 0,
             "skipped": 0, "notrun": 0}
    # See Note [B3 Tally single pass]: dict dispatch for the direct
    # buckets; the ``FAIL`` residual keeps its exact split below.
    for status, weight in outcome_values:
        coarse = canonical_status(status)
        direct = _TALLY_DIRECT.get(coarse)
        if direct is not None:
            tally[direct] += weight
        else:
            tally["fail"] += weight
            if status == "FAIL:COMPILE":
                tally["compile_fail"] += weight
            elif (isinstance(status, str) and "TIMEOUT" in status
                    and ":" in status):
                tally["timeouts"] += weight
    tally["runtime_fail"] = (tally["fail"] - tally["compile_fail"]
                             - tally["timeouts"])
    return tally


def _render_uniform_summary_block(run, tally, total):
    """Render the uniform ``OVERALL SUMMARY`` hover block.

    Shared by :func:`format_synthesized_summary` (per-test outcomes)
    and :func:`format_uniform_summary_text` (precomputed counts) so
    every target hovers the identical apples-to-apples format:
    header (timestamp, target/way/commit harness line), totals
    (total tests, expected passes, expected failures, unexpected
    passes, unexpected failures broken into runtime FAIL /
    FAIL:COMPILE / FAIL:COMPILE_TIMEOUT), blocked, skipped, and
    elapsed/jobs when the run record carries them.
    """
    lines = [
        "OVERALL SUMMARY for test run started at %s"
        % (run.get("timestamp") or "unknown"),
        "  target: %s  way: %s  commit: %s"
        % (run.get("target") or "?", run.get("way") or "?",
           run.get("commit") or "?"),
        "  %d total tests: %d passed, %d unexpected passes, "
        "%d expected failures, %d unexpected failures "
        "(%d runtime, %d compile failures, %d timeouts), %d blocked, "
        "%d skipped"
        % (total, tally["passed"], tally["xpass"], tally["xfail"],
           tally["fail"], tally["runtime_fail"], tally["compile_fail"],
           tally["timeouts"], tally["blocked"], tally["skipped"]),
    ]
    if tally["notrun"]:
        lines.append("  %d not run" % tally["notrun"])
    elapsed = run.get("elapsed_s", run.get("elapsed_seconds",
                                           run.get("elapsed")))
    jobs = run.get("jobs", run.get("workers"))
    if elapsed is not None or jobs is not None:
        lines.append("  elapsed: %ss  jobs: %s"
                     % (elapsed if elapsed is not None else "?",
                        jobs if jobs is not None else "?"))
    return "\n".join(lines)


def format_synthesized_summary(run):
    """Format a GHC-style ``OVERALL SUMMARY`` block for a run record.

    Used for retired standalone ``run_full_testsuite_matrix.py`` runs and
    legacy runs without a stored ``summary_text``.  Counts derive from the run's
    ``outcomes`` dict (``FAIL:COMPILE`` and ``FAIL:*TIMEOUT*`` split out
    exactly as :func:`fine_bucket` does, residual reported as runtime
    FAIL); elapsed/jobs metadata is appended when the run record
    carries it.  Genuinely unknown statuses raise ``ValueError`` via
    :func:`canonical_status` instead of silently misreporting.
    """
    run = run if isinstance(run, dict) else {}
    outcomes = run.get("outcomes") or {}
    tally = _tally_summary_counts((status, 1)
                                  for status in outcomes.values())
    return _render_uniform_summary_block(run, tally, len(outcomes))


def _canonical_summary_tally(run, counts=None):
    """Tally exact recorded outcomes into canonical summary buckets.

    *counts*, when given, is a raw-status ``->`` count mapping (as
    written by the matrix runner's ``summary.json``); otherwise the
    run's own ``outcomes`` dict is tallied at weight 1 per test.
    Returns ``(tally, total)`` where *tally* is the
    :func:`_tally_summary_counts` bucket dict and *total* the number
    of recorded tests.  Genuinely unknown statuses raise
    ``ValueError`` via :func:`canonical_status` instead of silently
    misreporting (fail closed).
    """
    run = run if isinstance(run, dict) else {}
    if counts is None:
        outcomes = run.get("outcomes") or {}
        tally = _tally_summary_counts((status, 1)
                                      for status in outcomes.values())
        return tally, len(outcomes)
    tally = _tally_summary_counts((status, n)
                                  for status, n in
                                  (counts or {}).items())
    return tally, sum(tally[k] for k in (
        "passed", "xpass", "xfail", "fail", "blocked",
        "skipped", "notrun"))


def _render_canonical_summary_block(run, tally, total):
    """Render the ONE canonical ``SUMMARY`` hover block (Lane 53).

    Identical layout for every target (``stock``,
    ``jvm-temurin``, ``jvm-graal``): the header names the target,
    the canonical way-group title (:func:`way_group_title`, exact
    compiler flags live on the matrix column header via
    ``WAY_GROUP_FLAGS``) and the short commit; every count derives
    from the exact recorded outcomes.  ``FAIL (runtime)`` is the
    residual coarse FAIL after the ``FAIL:COMPILE`` and
    ``FAIL:COMPILE_TIMEOUT`` splits; ``SKIPPED / NOT_RUN`` merges
    both non-executed buckets.  The ``% of executed`` note divides
    ``PASS`` by the executed denominator (``PASS + UNEXPECTED_PASS +
    FAIL + BLOCKED`` -- everything that actually ran, excluding
    ``EXPECTED_BROKEN`` / ``SKIPPED`` / ``NOT_RUN``); a zero
    executed denominator renders ``n/a`` instead of dividing by zero.
    """
    run = run if isinstance(run, dict) else {}
    target = run.get("target") or "?"
    way = run.get("way")
    title = (way_group_title(way_group_key(way))
             if isinstance(way, str) and way else "?")
    commit = _short_hash(run.get("commit", "")) if run.get("commit") else "?"
    executed = (tally["passed"] + tally["xpass"] + tally["fail"]
                + tally["blocked"])
    if executed > 0:
        exec_note = "(%.1f%% of executed)" % (
            100.0 * tally["passed"] / executed)
    else:
        exec_note = "(n/a of executed)"

    def num(n):
        return "%d" % n if isinstance(n, int) else "%s" % n
    # Fixed label column (23) keeps every target's block byte-aligned.
    lines = [
        "SUMMARY \u2014 %s / %s (%s)" % (target, title, commit),
        "%-23s%7s" % ("Total catalog tests:", num(total)),
        "%-23s%7s  %s" % ("PASS:", num(tally["passed"]), exec_note),
        "%-23s%7s" % ("EXPECTED_BROKEN:", num(tally["xfail"])),
        "%-23s%7s" % ("UNEXPECTED_PASS:", num(tally["xpass"])),
        "%-23s%7s" % ("FAIL (runtime):", num(tally["runtime_fail"])),
        "%-23s%7s" % ("FAIL:COMPILE:", num(tally["compile_fail"])),
        "%-23s%7s" % ("FAIL:COMPILE_TIMEOUT:", num(tally["timeouts"])),
        "%-23s%7s" % ("BLOCKED:", num(tally["blocked"])),
        "%-23s%7s" % ("SKIPPED / NOT_RUN:",
                       num(tally["skipped"] + tally["notrun"])),
    ]
    return "\n".join(lines)


def format_uniform_summary_text(run, counts=None):
    """Uniform hover ``SUMMARY`` block for every run row.

    Every target (``stock``, ``temurin-jar``,
    ``graal-jar``, ...) renders the ONE canonical structured summary from
    :func:`_render_canonical_summary_block` built from the exact
    recorded outcomes (or from *counts*, a raw-status ``->`` count
    mapping as written by the matrix runner's ``summary.json``), so
    hovering any row shows the same apples-to-apples summary format.

    The raw upstream ``runtests.py`` text is never lost: the run
    store keeps it verbatim in ``run["summary_text"]``
    (``INV-TEST-001``: ingestion in :func:`ingest_runtests` and
    :func:`ingest_matrix_runs` is untouched), and when a stored block
    differs from the canonical rendering it is appended after a
    clean ``--- Raw runtests.py ---`` tail.  Runs whose stored text
    already equals the canonical block render it exactly once
    (idempotent: re-rendering never duplicates the tail).
    """
    run = run if isinstance(run, dict) else {}
    tally, total = _canonical_summary_tally(run, counts)
    text = _render_canonical_summary_block(run, tally, total)
    stored = (run.get("summary_text") or "").strip()
    if stored and stored != text.strip() and stored not in text:
        text += "\n--- Raw runtests.py ---\n" + stored
    return text


# Marker locating the testsuite tree inside an absolute driver
# ``testdir`` (see Note [Nested testsuite paths in runtests evidence]).
_TESTSUITE_TESTS_MARKER = "testsuite/tests/"

# Test names whose same-suite catalog IDs differ only by a ``#runner``
# phase suffix (the ``if fast(): test('X', ..., compile) else:
# test('X', ..., compile_and_run)`` conditional-duplicate shape).
# JUnit carries no suite directory and the SUMMARY section (when the
# test even reaches one) cannot split the phases either, so these
# resolve deterministically to the default-speed branch: upstream
# ``config.speed`` defaults to ``1`` (``testglobals.py``), hence
# ``fast()`` is ``False`` and the ``not(fast())`` branch runs.  Our
# runner leaves ``--speed`` unset by default (same default), and
# refuses ``--ingest-into`` under ``--speed 2`` outright, so the map
# can never silently misattribute a fast-mode run.  Entries are
# validated against the live catalog (unknown/foreign targets fail
# closed); genuinely unknown IDs are NOT added here.
# A commented-out upstream twin can never emit evidence, so a bare
# directory-less verdict for its name belongs on the live test (same
# fail-closed validation as above: the pin is honored only when it
# names a live same-name catalog candidate).
_RUNTTESTS_KNOWN_AMBIGUOUS = {
    "records": "gadt:records#compile_and_run",
    "T17516": "perf/compiler:T17516",
}

# Note [Upstream-commented tests with live evidence]
# ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Fact: ``testsuite/tests/perf/size/all.T`` carries ``rts_so``
# commented out ("after the rts-split, there is not single rts
# anymore ... for now we disable this test"), so the pinned catalog
# deliberately excludes it (see ``docs/testing/TESTSUITE-CURATION.md``:
# 35 commented-out declarations stay out, 2 twins are tracked).
# Fact: valid ``runtests.py`` runs from GHC revisions where the test
# is enabled still emit it as live JUnit evidence (bare
# ``rts_so(normal)``: upstream ``junit()`` records no suite
# directory), e.g. the d3 stock prewarmed sweep.  Refusing the whole
# ingest over that one known ID would discard thousands of valid
# verdicts; silently dropping the verdict would lose evidence; and
# adding a column for a test the pinned source cannot run would
# contradict the catalog mirror (``update_catalog`` drops unseen
# tests on its next re-parse) and renumber every later column.
# Inference: resolve these names to their canonical ``suite:name``
# form and preserve them in the run's ``unmatched`` record (verdict
# kept under ``unmatched_outcomes``), exactly where matrix-run shards
# already park non-catalog evidence.  ``outcomes`` stays catalog-pure
# so every recorded outcome keeps its raster column and the
# reconcile/parity/hover-tally invariants hold (reconcile ignores
# non-catalog evidence by construction).  The map is consulted only
# after the live catalog resolution misses, so a future catalog
# revision gaining the test wins outright; genuinely unknown IDs
# still fail closed and are never added here.
_RUNTTESTS_KNOWN_COMMENTED = {
    "rts_so": "perf/size:rts_so",
}


def _commented_test_id(test, by_id):
    """Canonical id for a known upstream-commented test, else ``None``.

    Consulted only after the live catalog resolution misses (see Note
    [Upstream-commented tests with live evidence]), and honored only
    while the catalog still lacks the id -- a future catalog revision
    gaining the test resolves through the catalog outright.
    """
    mapped = _RUNTTESTS_KNOWN_COMMENTED.get(test)
    if mapped is not None and mapped not in by_id:
        return mapped
    return None


def _normalize_runtests_dir(directory, testname):
    """Relativize a nested/absolute runtests directory to suite form.

    Upstream records ``str(opts.testdir)`` as the SUMMARY directory,
    so tests running in a per-test ``<test>.run`` directory under the
    testsuite tree arrive as full paths such as
    ``.../testsuite/tests/driver/boot-target/boot1.run``.  Plain
    suite directories (``gadt``, ``driver``) pass through untouched;
    anything else without a ``testsuite/tests/`` marker (bare
    ``<test>.run``, unrooted oddities) is returned as-is so the
    caller falls back to by-name resolution or fails closed honestly.
    """
    if not directory:
        return directory
    text = str(directory).replace("\\", "/")
    if ("/" not in text and not text.endswith(".run")
            and not text.startswith("/")):
        return directory
    if _TESTSUITE_TESTS_MARKER in text:
        rel = text.split(_TESTSUITE_TESTS_MARKER)[-1]
    else:
        rel = text
    parts = [p for p in rel.split("/") if p not in ("", ".")]
    if parts and parts[-1].endswith(".run"):
        parts = parts[:-1]
    suite = "/".join(parts).lstrip("/")
    return suite or directory


def _runtests_suffix_match(directory, testname, cands):
    """Unique directory-suffix match among same-name catalog candidates.

    *cands* are the ``by_name[testname]`` catalog ids.  The recorded
    directory is normalized to suite form (see
    :func:`_normalize_runtests_dir`), then candidates whose suite is
    that directory modulo an omitted or extra prefix win: the catalog
    suite equals it, ends with ``"/" + directory`` (the record omits
    a leading prefix such as ``driver/``), or the record ends with
    ``"/" + suite`` (an unrooted absolute path without the
    ``testsuite/tests/`` marker).  Returns the id when exactly one
    candidate matches, else ``None`` (fail closed on ambiguity).
    """
    if not directory or len(cands) < 2:
        return None
    norm = _normalize_runtests_dir(directory, testname)
    hits = []
    for tid in cands:
        suite, sep, name = tid.partition(":")
        if not sep or name != testname:
            continue
        if (suite == norm or suite.endswith("/" + norm)
                or norm.endswith("/" + suite)):
            hits.append(tid)
    if len(hits) == 1:
        return hits[0]
    return None


def _runtests_resolve(directory, testname, by_id, by_name,
                      hint_by_test=None):
    """Resolve ``(directory, testname)`` to a catalog id or ``None``.

    An exact ``suite:name`` hit wins; otherwise a nested/absolute
    ``<test>.run`` directory is relativized to suite form (see
    :func:`_normalize_runtests_dir`) and retried.  Failing that, the
    same-run summary hint (a unanimous ``testname -> catalog id``
    attribution from resolved ``summary.txt`` entries, which carry
    full ``<test>.run`` directories while JUnit carries bare
    basenames) wins, then a test name unique across the catalog
    resolves by name, then a unique directory-suffix match (see
    :func:`_runtests_suffix_match`), then the pinned default-speed
    disambiguation in :data:`_RUNTTESTS_KNOWN_AMBIGUOUS` (validated
    against the live catalog).  Anything else returns ``None`` so
    the caller can fail closed with the full list.
    """
    if directory:
        cid = "%s:%s" % (directory, testname)
        if cid in by_id:
            return cid
        norm = _normalize_runtests_dir(directory, testname)
        if norm != directory:
            cid = "%s:%s" % (norm, testname)
            if cid in by_id:
                return cid
    if hint_by_test:
        hinted = hint_by_test.get(testname)
        if hinted is not None and hinted in by_id:
            return hinted
    cands = by_name.get(testname, [])
    if len(cands) == 1:
        return cands[0]
    if len(cands) > 1:
        suffix = _runtests_suffix_match(directory, testname, cands)
        if suffix is not None:
            return suffix
        # Note [Default-speed disambiguation of conditional duplicates]
        # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
        # Fact: ``gadt/all.T`` registers ``records`` twice under
        # complementary ``fast()``/``not(fast())`` guards (``compile``
        # vs ``compile_and_run``); exactly one runs per sweep.
        # Fact: neither JUnit (``name=testname(way)``, no directory)
        # nor SUMMARY (``dir=testdir``, same suite either way) can
        # split the phases.  Inference: with the default
        # ``config.speed == 1`` the ``not(fast())`` branch runs, so a
        # directory-less/phase-ambiguous ``records`` verdict belongs
        # on ``gadt:records#compile_and_run``.  The pinned map entry
        # is honored only when it names a live same-name candidate
        # (else ``None``: fail closed, never redirect to a foreign
        # test and never invent a catalog ID).
        mapped = _RUNTTESTS_KNOWN_AMBIGUOUS.get(testname)
        if mapped is not None and mapped in by_id and mapped in cands:
            return mapped
    return None


def normalize_runtests_test_id(directory, testname, by_id, by_name=None,
                               hint_by_test=None):
    """Resolve one ``runtests.py`` ``(directory, testname)`` pair.

    ``directory`` is the recorded suite directory (``None`` for bare
    JUnit basenames, which carry no directory) and ``testname`` the
    bare test name.  Returns the canonical catalog id, or ``None``
    when the pair is genuinely ambiguous or unknown (fail closed).
    ``by_name`` defaults to the ``test.get("n")`` index over
    *by_id*; *hint_by_test* is the unanimous same-run summary
    attribution (see :func:`ingest_runtests`).  Thin wrapper over
    :func:`_runtests_resolve` so triad suites and the ingestor share
    the one mapping.
    """
    if by_name is None:
        by_name = {}
        for tid, test in by_id.items():
            by_name.setdefault(test.get("n", ""), []).append(tid)
    return _runtests_resolve(directory, testname, by_id, by_name,
                             hint_by_test)


def _apply_em_filters(text, test):
    """Apply a catalog test's ``em`` errmsg normalisers to *text*.

    Mirrors ``run_full_testsuite_matrix.apply_errmsg_filters`` for the
    three upstream ``extra_errmsg_normaliser`` shapes (``grep_errmsg``,
    ``check_errmsg``, ``multiline_grep_errmsg``) so JUnit diagnostic
    notes stored in ``details`` carry the same fidelity as matrix-runner
    notes.  Unknown shapes raise ``ValueError`` (fail closed, never
    silently passed through).  Tests without ``em`` pass through verbatim.
    """
    import re as _re
    out = text
    for spec in (test.get("em") if isinstance(test, dict) else None) or []:
        fname = spec.get("f") if isinstance(spec, dict) else None
        needle = spec.get("needle") if isinstance(spec, dict) else None
        if not isinstance(needle, str):
            raise ValueError("bad errmsg filter (needle must be str): %r"
                             % (spec,))
        if fname == "grep_errmsg":
            groups = spec.get("groups")
            if groups is None:
                out = "".join(line for line in out.splitlines(keepends=True)
                              if _re.search(needle, line))
            else:
                if (not isinstance(groups, list)
                        or not all(isinstance(g, int) for g in groups)):
                    raise ValueError(
                        "bad errmsg filter (groups must be [int]): %r"
                        % (spec,))
                matches = []
                for line in out.splitlines(keepends=True):
                    m = _re.search(needle, line)
                    if m:
                        try:
                            got = "".join(
                                g for g in
                                (m.group(i) for i in groups)
                                if g is not None)
                        except IndexError:
                            raise ValueError(
                                "bad errmsg filter (group out of range): %r"
                                % (spec,))
                        matches.append(got)
                out = "\n".join(x for x in matches if x)
        elif fname == "check_errmsg":
            if "groups" in spec:
                raise ValueError(
                    "bad errmsg filter (check_errmsg takes no groups): %r"
                    % (spec,))
            if needle in out:
                out = "%s contained in -ddump-simpl\n" % needle
            else:
                out = "%s not contained in -ddump-simpl\n" % needle
        elif fname == "multiline_grep_errmsg":
            if "groups" in spec:
                raise ValueError(
                    "bad errmsg filter (multiline_grep_errmsg takes no "
                    "groups): %r" % (spec,))
            m = _re.search(needle, out)
            out = m.group(0) if m is not None else ""
        else:
            raise ValueError("unknown errmsg filter: %r" % (spec,))
    return out


def ingest_runtests(junit_path, by_id, summary_path=None, target="jvm",
                    way="normal", commit="UNKNOWN", timestamp=None,
                    source_way=None):
    """Ingest one upstream ``runtests.py`` run (JUnit XML + summary).

    Entries whose way differs from the source way (``source_way`` when
    given, else *way*) belong to other facets and are ignored.  Summary
    verdicts override JUnit verdicts for the same test:
    the summary is the driver's final word (and the only source carrying
    suite directories and EXPECTED_BROKEN evidence).  Bare JUnit
    basenames from nested suites (e.g. ``boot1`` for
    ``driver/boot-target:boot1``, whose passing verdicts never reach
    the summary) resolve through the same-run summary hint (a
    unanimous ``testname -> catalog id`` attribution from resolved
    summary entries, which carry full ``<test>.run`` directories),
    then unique name and unique directory-suffix matches (see
    :func:`_runtests_resolve`).  Unknown or directory-ambiguous test
    IDs raise ``ValueError`` instead of silently dropping tests;
    tests with no evidence at all stay ``NOT_RUN`` via
    :func:`facet_matrix` (they are simply absent from ``outcomes``).
    The one exception is pinned known upstream-commented tests with
    live evidence (see Note [Upstream-commented tests with live
    evidence], currently just ``rts_so``): their classified verdicts
    are preserved in the run's ``unmatched`` / ``unmatched_outcomes``
    record instead of failing the ingest, keeping ``outcomes``
    catalog-pure.
    Raw verdicts flow through :func:`classify_ingested` with
    ``apply_gates=False``: upstream ``runtests.py`` already evaluates
    every ``.T`` file's ``expect_broken`` / ``when`` natively and carries
    its own verdict taxonomy, so its verdicts are kept verbatim
    (``INV-TEST-001``) — a JUnit ``PASS`` on an
    ``expect_broken``-gated test stays ``PASS``.
    JUnit ``<failure>``/``<error>``/``<skipped>`` diagnostic text is
    preserved in the run's ``details`` map (non-PASS only, ``em``
    normalisers applied per catalog test) so ``--by-error-sig``
    clustering and the remediation backlog see the same evidence as
    matrix-runner notes.  No matched verdict is dropped.

    Single-way ``opt``/``O2`` upstream runs label their JUnit/summary
    evidence with the primary way (``normal``) while the optimization
    level travels via ``ghc_compiler_always_flags`` (``-O1``/``-O2``):
    pass that evidence way as ``source_way`` alongside the ledger facet
    *way* (``opt``/``O2``).  Entries filter on ``source_way`` while
    gate classification (``expect_broken`` way precision) and the
    recorded facet stay on *way*; the run entry carries
    ``"source_way"`` metadata exactly when it differs from *way*.
    ``source_way`` defaults to *way*; an omitted ``source_way`` keeps
    the strict contract (wrong *way* fails closed), and a bogus or
    empty ``source_way`` fails closed.
    """
    if not target or not way:
        raise ValueError("--from-runtests requires --target and --way")
    # Lane W183: store the facet way canonicalized (``O1`` -> ``opt``)
    # so an aliased ``--way`` cannot fork a parallel facet next to the
    # honest lane.  Unknown ways are NOT refused here: the pinned
    # contract is evidence-driven (an unknown ingest way matches no
    # evidence and fails closed below with ``no runtests entries for
    # way``), and the upstream runner already refuses unknown ways
    # before evidence is ever produced.
    way = normalize_way(way)
    # An explicitly passed ``--source-way`` is validated strictly; a
    # defaulted one (inherited from ``--way``, possibly bogus) keeps
    # the pinned evidence-driven contract and fails closed below with
    # ``no runtests entries for way``.
    source_way_explicit = source_way is not None
    if source_way is None:
        source_way = way
    if (not isinstance(source_way, str) or not source_way.strip()
            or "\0" in source_way):
        raise ValueError("bad --source-way %r: pass the evidence way "
                         "label (e.g. normal)" % (source_way,))
    # Lane W183: the evidence-way filter is canonicalized the same way
    # (``--source-way O1`` filters ``O1``-labeled evidence onto the
    # ``opt`` facet); an explicitly unknown evidence way fails closed
    # here instead of filtering everything out downstream.
    source_way = normalize_way(source_way)
    if source_way_explicit and source_way not in KNOWN_FACET_WAYS:
        raise ValueError("bad --source-way %r: unknown way; want one of: %s"
                         % (source_way,
                            ", ".join(sorted(KNOWN_FACET_WAYS))))
    target = resolve_runtests_target(target)
    by_name = {}
    for tid, test in by_id.items():
        by_name.setdefault(test.get("n", ""), []).append(tid)
    summary_entries = []
    if summary_path:
        summary_entries = parse_runtests_summary(summary_path)
    # Same-run suite hints: summary entries carry full ``<test>.run``
    # directories while JUnit carries bare basenames.  A unanimous
    # resolved attribution pins the suite for directory-less JUnit
    # entries of the same run.  Directory attribution is
    # way-independent, hence drawn from all ways; conflicting
    # attributions stay hintless and fail closed downstream.
    hint_by_test = {}
    if summary_entries:
        votes = {}
        for directory, test, _w, _r in summary_entries:
            tid = _runtests_resolve(directory, test, by_id, by_name)
            if tid is not None:
                votes.setdefault(test, set()).add(tid)
        for test, tids in votes.items():
            if len(tids) == 1:
                hint_by_test[test] = next(iter(tids))
    raws, unknown = {}, []
    raw_details = {}
    timings_ms = {}
    commented_raws = {}
    pending = []
    pending_details = {}
    pending_timings = {}
    seen_ways = set()
    for directory, test, entry_way, raw, detail, time_ms in \
            parse_runtests_junit_with_timings(junit_path):
        seen_ways.add(entry_way)
        # Lane W183: filter on the canonical evidence way so
        # ``O1``-labeled entries land on the ``opt`` facet instead of
        # being silently skipped (or forking a parallel lane).
        if normalize_way(entry_way) != source_way:
            continue
        tid = _runtests_resolve(directory, test, by_id, by_name,
                                hint_by_test)
        if tid is None:
            tid = _commented_test_id(test, by_id)
        if tid is None:
            pending.append((test, raw))
            if detail:
                pending_details[test] = detail
            if time_ms is not None:
                pending_timings[test] = time_ms
        elif tid not in by_id:
            # Known upstream-commented test (see Note
            # [Upstream-commented tests with live evidence]):
            # preserved below, never a catalog outcome.
            commented_raws[tid] = raw
        else:
            raws[tid] = raw
            if detail:
                raw_details[tid] = detail
            if time_ms is not None:
                timings_ms[tid] = time_ms
    seen = set()
    if summary_path:
        for directory, test, entry_way, raw in summary_entries:
            seen_ways.add(entry_way)
            if normalize_way(entry_way) != source_way:
                continue
            seen.add(test)
            tid = _runtests_resolve(directory, test, by_id, by_name)
            if tid is None:
                tid = _commented_test_id(test, by_id)
            if tid is None:
                unknown.append("%s:%s" % (directory, test))
            elif tid not in by_id:
                commented_raws[tid] = raw
            else:
                raws[tid] = raw
    for test, raw in pending:
        if test in seen:
            continue
        tid = _runtests_resolve(None, test, by_id, by_name,
                                hint_by_test)
        if tid is None:
            unknown.append(test)
        else:
            raws[tid] = raw
            if test in pending_details:
                raw_details[tid] = pending_details[test]
            if test in pending_timings:
                timings_ms[tid] = pending_timings[test]
    if unknown:
        raise ValueError("unknown runtests test IDs (%d): %s"
                         % (len(unknown),
                            ", ".join(sorted(set(unknown))[:12])))
    if not raws:
        # A way label matching nothing is a caller error (wrong --way /
        # --source-way for this evidence), not an empty facet: ingesting
        # it would render an all-NOT_RUN row indistinguishable from a
        # real all-missing run.  Unknown test IDs already failed closed
        # above, so reaching here means every entry belonged to another
        # facet (or there were no entries at all).  The message names
        # the evidence filter (``source_way``), which equals ``way``
        # unless a distinct ``--source-way`` was passed.
        raise ValueError(
            "no runtests entries for way %r in %s (saw ways: %s)"
            % (source_way, junit_path,
               ", ".join(sorted(seen_ways)) if seen_ways else "none"))
    if timestamp is None:
        mtimes = []
        for path in (junit_path, summary_path):
            if path is None:
                continue
            try:
                mtimes.append(Path(path).stat().st_mtime)
            except OSError:
                pass
        stamp = max(mtimes) if mtimes else None
        timestamp = (datetime.fromtimestamp(stamp, timezone.utc)
                     .strftime("%Y-%m-%dT%H:%M:%SZ") if stamp is not None
                     else datetime.now(timezone.utc)
                     .strftime("%Y-%m-%dT%H:%M:%SZ"))
    outcomes = {
        tid: classify_ingested(raw, by_id[tid], way, apply_gates=False)
        for tid, raw in raws.items()
    }
    # Known upstream-commented tests (see Note [Upstream-commented tests
    # with live evidence]): classified with a gateless record (gates are
    # off for runtests evidence anyway) and preserved verbatim -- never
    # merged into catalog outcomes, never dropped.
    unmatched_outcomes = {
        tid: classify_ingested(raw, {"id": tid}, way, apply_gates=False)
        for tid, raw in sorted(commented_raws.items())
    }
    details = {}
    for tid, note in raw_details.items():
        status = outcomes.get(tid)
        if status == "PASS" or not note:
            continue
        try:
            details[tid] = _apply_em_filters(note, by_id[tid])
        except ValueError:
            raise
        if not details[tid]:
            del details[tid]
    run = {
        "run_id": "runtests:%s:%s:%s" % (target, way, commit[:12]),
        "source": "runtests",
        "commit": commit,
        "timestamp": timestamp,
        "target": target,
        "way": way,
        "ghc_rev": "",
        "outcomes": outcomes,
        "attempts": len(raws) + len(commented_raws),
        "unmatched": sorted(unmatched_outcomes),
        "unmatched_outcomes": unmatched_outcomes,
        "details": dict(sorted(details.items())),
    }
    if timings_ms:
        run["timings_ms"] = dict(sorted(timings_ms.items()))
    if source_way != way:
        run["source_way"] = source_way
    if summary_path is not None:
        block = extract_overall_summary_block(summary_path)
        if block:
            run["summary_text"] = block
            run["summary_source"] = "runtests"
    return [run]


def _as_shard_list(doc, path):
    """Normalize one matrix-run shard file into a list of shard dicts.

    A run store (an object carrying a ``runs`` list and no shard
    ``outcomes``) is refused loudly: run stores travel via
    ``--merge-store``, never ``--matrix-run``.  Silently ingesting one
    used to emit a corrupt zero-outcome ``matrix:UNKNOWN:*`` run that
    ``render-html`` then refused downstream.
    """
    if (isinstance(doc, dict) and isinstance(doc.get("runs"), list)
            and "outcomes" not in doc):
        raise ValueError(
            "matrix-run file %s looks like a run store (object with a "
            "runs list, schema %r): pass run stores via --merge-store, "
            "not --matrix-run" % (path, doc.get("schema")))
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
    ``conflicts`` map.  Non-PASS diagnostic notes (shard ``details`` maps
    written by the matrix runner) merge first-wins in the same order with
    divergent notes preserved per test in ``detail_conflicts``.  No matched
    verdict is dropped; unmatched ids are reported in ``unmatched``, never
    merged.  Fail closed: a file that is actually a run store (object with
    a ``runs`` list) must travel via ``--merge-store``; a shard without
    shard ``outcomes``, and a ``(commit, target, way)`` group matching no
    catalog test at all, raise ``ValueError`` instead of emitting a
    zero-outcome ``matrix:`` run.
    """
    shards = []
    for path in sorted(shard_paths, key=str):
        try:
            doc = json.loads(Path(path).read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise ValueError("matrix-run file %s: cannot load: %s"
                             % (path, exc))
        for shard in _as_shard_list(doc, path):
            if not isinstance(shard, dict):
                raise ValueError("matrix-run shard must be an object: %s"
                                 % path)
            outcomes = shard.get("outcomes")
            if not isinstance(outcomes, dict) or not outcomes:
                raise ValueError(
                    "matrix-run shard in %s has no shard outcomes "
                    "(missing or empty 'outcomes' object); refusing to "
                    "emit an empty matrix run" % (path,))
            shards.append((str(path), shard))
    shards.sort(key=lambda ps: (ps[0], json.dumps(ps[1], sort_keys=True,
                                                 default=str)))
    groups, order = {}, []
    for path, shard in shards:
        commit = shard.get("commit", "UNKNOWN")
        target = canonical_matrix_target(shard.get("target", "jvm"))
        way = shard.get("way", "normal")
        key = (commit, target, way)
        group = groups.get(key)
        if group is None:
            group = groups[key] = {"labels": [], "raws": {},
                                   "timestamps": [], "ghc_revs": [],
                                   "extra_opts": {}, "extra_conflicts": {},
                                   "details": {}, "detail_notes": {},
                                   "unmatched": set(), "summaries": []}
            order.append(key)
        label = shard.get("shard", path)
        group["labels"].append(label)
        if shard.get("summary_text"):
            group["summaries"].append((str(label), shard.get("summary_text"),
                                      shard.get("summary_source")))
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
        for tid, note in (shard.get("details") or {}).items():
            if tid in by_id and isinstance(note, str) and note:
                seen = group["detail_notes"].setdefault(tid, [])
                if note not in seen:
                    seen.append(note)
                if tid not in group["details"]:
                    group["details"][tid] = note
            elif tid not in by_id:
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
        if not outcomes:
            # Every shard outcome missed the catalog (or shards carried
            # none at all): emitting a zero-outcome matrix run would
            # plant a corrupt row that render-html refuses downstream.
            raise ValueError(
                "matrix-run group commit=%r target=%r way=%r matched no "
                "catalog outcomes (shards: %s); refusing to emit an "
                "empty matrix run" % (
                    commit, target, way,
                    ", ".join(sorted(set(group["labels"]))) or "?"))
        timestamps = sorted(group["timestamps"])
        ghc_revs = sorted(set(group["ghc_revs"]))
        merged = {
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
            "details": dict(sorted(group["details"].items())),
            "detail_conflicts": {
                tid: notes for tid, notes in sorted(
                    group["detail_notes"].items()) if len(notes) > 1},
            "extra_opts": {k: (v[0] if len(v) == 1 else v)
                           for k, v in sorted(group["extra_opts"].items())},
            "extra_opts_conflicts": {k: group["extra_conflicts"][k]
                                     for k in sorted(
                                         group["extra_conflicts"])},
        }
        if group["summaries"]:
            # Shards of one campaign share the whole-run summary; the
            # first in deterministic shard order wins.
            _label, _text, _source = sorted(group["summaries"])[0]
            merged["summary_text"] = _text
            merged["summary_source"] = _source or "matrix_runner"
        else:
            # New runs going forward always carry a uniform hover
            # block even when no shard wrote one: synthesize the
            # identical-format SUMMARY from the merged outcome
            # counts so temurin/graal rows hover like stock rows.
            merged["summary_text"] = format_uniform_summary_text(merged)
            merged["summary_source"] = "synthesized"
        runs.append(merged)
    return runs


def load_merge_runs(store_path, catalog_sha256):
    """Load and validate one ``--merge-store`` run store.

    Fails closed with ``ValueError`` when the file is unreadable, is not
    a run-store object, carries a different schema or catalog revision,
    holds no runs list, or carries a run without a ``run_id`` or without
    shard outcomes (merging an empty-outcome run would plant a corrupt
    row that ``render-html`` refuses downstream).  A duplicated
    ``run_id`` within one file fails closed as non-deterministic.
    Individual verdict strings are NOT re-validated here: the rendering
    validators (``load_store`` in ``analyze_pixel_clusters.py``) remain
    the verdict authority, so stores that rendered before keep merging.
    """
    try:
        doc = json.loads(Path(store_path).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise ValueError("merge-store %s: cannot load: %s"
                         % (store_path, exc))
    if not isinstance(doc, dict):
        raise ValueError("merge-store %s: root must be a run-store object "
                         "(with a runs list)" % (store_path,))
    if doc.get("schema") != SCHEMA:
        raise ValueError("merge-store %s: schema %r, want %r"
                         % (store_path, doc.get("schema"), SCHEMA))
    if doc.get("catalog_sha256") != catalog_sha256:
        raise ValueError(
            "merge-store %s came from a different catalog revision "
            "(%.12s, want %.12s); reconcile it first or re-ingest from "
            "scratch" % (store_path, doc.get("catalog_sha256"),
                         catalog_sha256))
    runs = doc.get("runs")
    if not isinstance(runs, list):
        raise ValueError("merge-store %s: runs must be a list"
                         % (store_path,))
    seen = set()
    for run in runs:
        if not isinstance(run, dict):
            raise ValueError("merge-store %s: run entry must be an object"
                             % (store_path,))
        rid = run.get("run_id")
        if not isinstance(rid, str) or not rid:
            raise ValueError("merge-store %s: run entry without a run_id"
                             % (store_path,))
        if rid in seen:
            raise ValueError("merge-store %s: duplicate run_id %r "
                             "(non-deterministic)" % (store_path, rid))
        seen.add(rid)
        outcomes = run.get("outcomes")
        if not isinstance(outcomes, dict) or not outcomes:
            raise ValueError(
                "merge-store %s: run %r has no outcomes (empty shard); "
                "refusing to merge" % (store_path, rid))
    return runs


def _replace_run(acc, run):
    """Append *run* to *acc*, replacing any same-``run_id`` entry in place."""
    rid = run.get("run_id")
    return [r for r in acc if r.get("run_id") != rid] + [run]


def build_runs(catalog_path, ledger_path=None, campaign_path=None,
               stock_path=None, matrix_run_paths=None, runtests_junit=None,
               runtests_summary=None, target=None, way=None, commit=None,
               source_way=None, merge_store_paths=None,
               allow_sibling_summary=True):
    """Ingest all evidence sources into a run store (lossless, read-only).

    ``merge_store_paths`` names already-built run stores merged in first:
    every entry is validated by :func:`load_merge_runs` (schema and
    catalog revision must match this ingest exactly) and deduplicated by
    ``run_id`` (a later file wins); evidence ingested from the remaining
    sources in this invocation then wins over same-``run_id`` merged
    entries.
    """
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
    if runtests_junit is not None or runtests_summary is not None:
        if runtests_junit is None:
            raise ValueError("--runtests-summary requires --from-runtests")
        effective_summary = runtests_summary
        if effective_summary is None and allow_sibling_summary:
            sibling = Path(runtests_junit).parent / "summary.txt"
            if sibling.is_file() and sibling.stat().st_size > 0:
                effective_summary = str(sibling)
        runs.extend(ingest_runtests(runtests_junit, by_id,
                                    summary_path=effective_summary,
                                    target=target, way=way,
                                    commit=commit or "UNKNOWN",
                                    source_way=source_way))
    sha = _file_sha256(catalog_path)
    if merge_store_paths:
        merged = []
        for store_path in merge_store_paths:
            for run in load_merge_runs(store_path, sha):
                merged = _replace_run(merged, run)
        for run in runs:
            merged = _replace_run(merged, run)
        runs = merged
    return {"schema": SCHEMA, "catalog_sha256": sha, "runs": runs}


def _file_sha256(path):
    h = hashlib.sha256()
    with open(path, "rb") as fh:
        for blk in iter(lambda: fh.read(1 << 20), b""):
            h.update(blk)
    return h.hexdigest()


# --------------------------------------------------------------------------
# Catalog reconciliation (additive-only re-stamp; never alters verdicts)
# --------------------------------------------------------------------------

# Note [Catalog reconcile oracle]
#
# A run store stamps the exact catalog revision it was ingested from
# (``catalog_sha256``).  Rerunning ``ingest`` refuses to merge runs from a
# different revision, so a catalog enrichment (new ``hc``/``em`` entries,
# added tests) would otherwise orphan every stored run.  Reconciliation
# re-stamps a store to a newer catalog only when the upgrade is strictly
# additive:
#
# * every test ID referenced by any stored run (``outcomes`` plus
#   ``details`` keys; ``unmatched`` shard leftovers are non-catalog by
#   definition and stay out) still exists in the new catalog -- a removed
#   ID fails closed, since its stored verdicts would dangle;
# * no referenced test changed its verdict-classification oracle, i.e.
#   the ``g`` (feature/expectation gates) and ``xb`` (structured
#   expect-broken) keys that feed :func:`_expect_broken` -- a gate change
#   fails closed, since the stored PASS/FAIL/EXPECTED_BROKEN meaning
#   could silently shift.
#
# Runner-input enrichments (``hc`` flags, ``em`` errmsg filters, ``wl``
# way-scope refinements, column moves, suite metadata) never invalidate a
# recorded verdict, so they are reported as informational ``notes`` and
# never block the re-stamp.  Way-scope (``wl``) changes only affect how
# *absent* outcomes render (SKIPPED vs NOT_RUN via :func:`facet_matrix`);
# recorded outcomes keep their stored status verbatim.  Reconciliation
# never reclassifies, drops, or synthesizes a single verdict.
ORACLE_KEYS = ("g", "xb")

# Cap on listed IDs in fail-closed errors (mirrors the runtests ingestor).
_RECONCILE_LIST_CAP = 12


def _load_catalog_strict(path):
    """Load a catalog file strictly; return ``(catalog, by_id)``.

    Fails closed with ``ValueError`` on unreadable/malformed JSON, a
    missing or empty ``tests`` list, missing/duplicated test IDs, or
    non-object test records -- an ambiguous column map must never back
    a re-stamp.
    """
    try:
        catalog = json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise ValueError("cannot load catalog %s: %s" % (path, exc))
    tests = catalog.get("tests") if isinstance(catalog, dict) else None
    if not isinstance(tests, list) or not tests:
        raise ValueError("catalog %s has no tests" % (path,))
    by_id = {}
    for rec in tests:
        if not isinstance(rec, dict) or not rec.get("id"):
            raise ValueError("catalog %s: malformed test record" % (path,))
        if rec["id"] in by_id:
            raise ValueError("catalog %s: duplicated test id %r"
                             % (path, rec["id"]))
        by_id[rec["id"]] = rec
    return catalog, by_id


def _referenced_ids(store):
    """Every catalog-scoped test ID a store vouches for.

    Union of all runs' ``outcomes`` keys plus ``details`` keys (the
    runner's fine-grained SKIP/BLOCK reasons name catalog tests).
    ``unmatched`` shard leftovers are non-catalog by definition and stay
    out.  Non-dict runs or non-dict outcome maps fail closed.
    """
    referenced = set()
    runs = store.get("runs")
    if not isinstance(runs, list):
        raise ValueError("store has no runs list")
    for run in runs:
        if not isinstance(run, dict):
            raise ValueError("store run entry must be an object")
        outcomes = run.get("outcomes")
        if not isinstance(outcomes, dict):
            raise ValueError("run %r: outcomes must be an object"
                             % (run.get("run_id"),))
        referenced.update(outcomes)
        details = run.get("details") or {}
        if not isinstance(details, dict):
            raise ValueError("run %r: details must be an object"
                             % (run.get("run_id"),))
        referenced.update(details)
    return referenced


def _changed_keys(old_rec, new_rec, keys):
    """Sorted subset of *keys* whose values differ between records."""
    return sorted(k for k in keys if old_rec.get(k) != new_rec.get(k))


def reconcile_catalog_store(store, old_catalog, new_catalog, old_sha,
                            new_sha):
    """Re-stamp *store* from catalog revision *old_sha* to *new_sha*.

    *old_catalog* / *new_catalog* are parsed catalog objects (``{"tests":
    [...]}``); *old_sha* / *new_sha* are their hex digests.  Fails
    closed with ``ValueError`` when the store did not come from
    *old_sha*, when any referenced test ID is missing from either
    catalog, when a referenced test changed its :data:`ORACLE_KEYS`
    verdict oracle, or on any malformed input.  Returns ``{"store": ...,
    "report": ...}`` where the returned store is a copy carrying
    *new_sha* with every run (verdicts, details, conflicts, summaries)
    preserved verbatim.  Non-oracle enrichments (added tests, ``hc`` /
    ``em`` / ``wl`` refinements) are reported under ``report["notes"]``
    and never block.
    """
    if not isinstance(store, dict) or store.get("schema") != SCHEMA:
        raise ValueError("store has schema %r, want %d"
                         % (store.get("schema") if isinstance(store, dict)
                            else None, SCHEMA))
    if store.get("catalog_sha256") != old_sha:
        raise ValueError(
            "store was stamped %r, not old-catalog sha %r; refusing to "
            "reconcile across an unproven baseline"
            % (store.get("catalog_sha256"), old_sha))
    for label, catalog in (("old", old_catalog), ("new", new_catalog)):
        tests = catalog.get("tests") if isinstance(catalog, dict) else None
        if not isinstance(tests, list) or not tests:
            raise ValueError("%s catalog has no tests" % label)
    old_by_id = {t["id"]: t for t in old_catalog["tests"]
                 if isinstance(t, dict) and t.get("id")}
    new_by_id = {t["id"]: t for t in new_catalog["tests"]
                 if isinstance(t, dict) and t.get("id")}
    if len(old_by_id) != len(old_catalog["tests"]):
        raise ValueError("old catalog has malformed/duplicated test ids")
    if len(new_by_id) != len(new_catalog["tests"]):
        raise ValueError("new catalog has malformed/duplicated test ids")
    referenced = sorted(_referenced_ids(store))
    missing_old = [t for t in referenced if t not in old_by_id]
    if missing_old:
        raise ValueError(
            "store references %d test IDs absent from the old catalog "
            "(%s%s); baseline unproven, refusing to reconcile"
            % (len(missing_old), ", ".join(missing_old[:_RECONCILE_LIST_CAP]),
               "" if len(missing_old) <= _RECONCILE_LIST_CAP else ", ..."))
    removed = [t for t in referenced if t not in new_by_id]
    if removed:
        raise ValueError(
            "new catalog removed %d referenced test IDs (%s%s); "
            "additive-only upgrade refused"
            % (len(removed), ", ".join(removed[:_RECONCILE_LIST_CAP]),
               "" if len(removed) <= _RECONCILE_LIST_CAP else ", ..."))
    oracle_changed = [t for t in referenced
                      if _changed_keys(old_by_id[t], new_by_id[t],
                                       ORACLE_KEYS)]
    if oracle_changed:
        raise ValueError(
            "%d referenced tests changed verdict oracle %s (%s%s); "
            "stored PASS/FAIL meaning could shift, refusing to reconcile"
            % (len(oracle_changed), list(ORACLE_KEYS),
               ", ".join(oracle_changed[:_RECONCILE_LIST_CAP]),
               "" if len(oracle_changed) <= _RECONCILE_LIST_CAP
               else ", ..."))
    added = sorted(set(new_by_id) - set(old_by_id))
    scope_changed, enriched = [], []
    for tid in referenced:
        if _changed_keys(old_by_id[tid], new_by_id[tid], ("wl",)):
            scope_changed.append(tid)
        if _changed_keys(old_by_id[tid], new_by_id[tid],
                         ("hc", "em", "go", "ef", "mm", "mc", "ro", "io")):
            enriched.append(tid)
    restamped = dict(store)
    restamped["catalog_sha256"] = new_sha
    return {
        "store": restamped,
        "report": {
            "runs": len(store["runs"]),
            "referenced": len(referenced),
            "removed": [],
            "oracle_changed": [],
            "added": added,
            "notes": {
                "way_scope_changed": scope_changed,
                "runner_input_enriched": enriched,
            },
        },
    }


def diagnose_stock_skips(stock_outcomes, run_outcomes, by_id, way):
    """Split stock-PASS tests recorded SKIPPED in one run.

    Returns ``{"way": ..., "expected": [...], "unexpected": [...]}``
    where each entry is ``{"id": ..., "reason": ...}`` sorted by ID.
    A skip is *expected* when the catalog statically excludes the test
    from *way* (:func:`way_excluded`, e.g. ``only_ways: [normal]``
    module tests on ``O2``/``optasm``); anything else -- a recorded
    SKIPPED the catalog says should run, or an ID the catalog does not
    know -- is *unexpected* genuine evaporation worth triaging.  Only
    ``stock == PASS`` and ``run == SKIPPED`` pairs are considered; every
    other transition is out of scope for this diagnostic.
    """
    expected, unexpected = [], []
    for tid in sorted(run_outcomes):
        if stock_outcomes.get(tid) != "PASS":
            continue
        if run_outcomes[tid] != "SKIPPED":
            continue
        test = by_id.get(tid)
        if test is None:
            unexpected.append({"id": tid, "reason": "unknown-test-id"})
            continue
        excluded, reason = way_excluded(test, way)
        if excluded:
            expected.append({"id": tid, "reason": reason})
        else:
            unexpected.append({"id": tid, "reason": "way-applies"})
    return {"way": way, "expected": expected, "unexpected": unexpected}


# --------------------------------------------------------------------------
# Facet matrix assembly and 2D rasterizer
# --------------------------------------------------------------------------

def facet_runs(runs, target, way):
    """Select runs for a ``(target, way)`` facet, oldest commit first.

    Either stock-oracle label (canonical ``"stock"`` or legacy
    ``"stock-ghc-oracle"``) matches both, so archived stores and
    synthetic fixtures keep resolving.
    """
    if is_stock_target(target):
        sel = [r for r in runs
               if is_stock_target(r.get("target")) and r.get("way") == way]
    else:
        sel = [r for r in runs
               if r.get("target") == target and r.get("way") == way]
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

# A ``<name>.T`` single-test file keeps its containing directory as
# the suite (``driver/T8526/T8526.T`` -> suite ``driver/T8526``),
# matching the committed ``libraries/<pkg>/...`` and per-test-dir IDs.
_SINGLE_TEST_T_SUFFIX = ".T"


def discover_tree_t_files(source_root):
    """Enumerate ``.T`` files under a GHC source root in catalog form.

    Yields ``(t_relpath, suite_relpath)`` with the catalog's suite
    rule, sorted for deterministic batch ``update-catalog`` runs:
    ``testsuite/tests/...`` paths relativize the suite against
    ``testsuite/tests`` (so ``testsuite/tests/rts/all.T`` ->
    ``rts``), while ``libraries/<pkg>/tests/...`` paths keep the
    tree-relative suite (``libraries/base/tests``), matching the
    existing ``libraries/<pkg>/...`` catalog IDs that
    :func:`_normalize_runtests_dir` resolves.  Only ``testsuite/``
    and ``libraries/*/tests`` subtrees are scanned; anything else
    under the root is ignored.  A small set of historical parent-suite
    strip anomalies (``codeGen/should_compile`` ``cg009``/``cg010``,
    ``codeGen/should_run`` ``T23146`` et al.) keeps its pinned IDs and
    is NOT reproduced for new files, which follow the directory rule.
    """
    root = Path(source_root)
    found = []
    tests_top = root / "testsuite" / "tests"
    if tests_top.is_dir():
        for full in tests_top.rglob("*%s" % _SINGLE_TEST_T_SUFFIX):
            if not full.is_file():
                continue
            t_rel = str(full.relative_to(root))
            suite_rel = str(full.parent.relative_to(tests_top))
            found.append((t_rel, suite_rel if suite_rel != "." else "."))
    libs_top = root / "libraries"
    if libs_top.is_dir():
        try:
            pkgs = sorted(p.name for p in libs_top.iterdir())
        except OSError:
            pkgs = []
        for pkg in pkgs:
            tests_dir = libs_top / pkg / "tests"
            if not tests_dir.is_dir():
                continue
            for full in tests_dir.rglob("*%s" % _SINGLE_TEST_T_SUFFIX):
                if not full.is_file():
                    continue
                t_rel = str(full.relative_to(root))
                suite_rel = str(full.parent.relative_to(root))
                found.append((t_rel, suite_rel))
    found.sort()
    return found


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

# Fine-grained composition buckets: the coarse raster keeps ``F`` for every
# ``FAIL:*`` verdict (see ``_STATUS_CHAR``), while the stacked composition
# chart splits compile errors (``C``) and timeouts (``T``) out of generic
# runtime/diff failures (``F``) so they stay distinguishable end to end.
# ``fine`` travels as a parallel per-run dict in :func:`viewer_payload`;
# the coarse ``outcomes`` dict (and every pixel color) is untouched.
FINE_ORDER = ("PASS", "UNEXPECTED_PASS", "EXPECTED_BROKEN", "FAIL",
              "FAIL:COMPILE", "TIMEOUT", "BLOCKED", "SKIPPED", "NOT_RUN")
_FINE_CHAR = {"PASS": "P", "UNEXPECTED_PASS": "U", "EXPECTED_BROKEN": "E",
              "FAIL": "F", "FAIL:COMPILE": "C", "TIMEOUT": "T",
              "BLOCKED": "B", "SKIPPED": "S", "NOT_RUN": "N"}
_CHAR_FINE = {v: k for k, v in _FINE_CHAR.items()}
COMP_COLORS = {"PASS": "#22c55e", "UNEXPECTED_PASS": "#06b6d4",
               "EXPECTED_BROKEN": "#f59e0b", "FAIL": "#ef4444",
               "FAIL:COMPILE": "#f97316", "TIMEOUT": "#ec4899",
               "BLOCKED": "#a855f7", "SKIPPED": "#334155",
               "NOT_RUN": "#0f172a"}
# Legend buckets always shown (even at zero) so the six key swatches stay
# stable across facets; UNEXPECTED_PASS / EXPECTED_BROKEN / NOT_RUN join
# only when non-zero in the active scope.
COMP_ALWAYS = ("PASS", "FAIL", "FAIL:COMPILE", "TIMEOUT", "BLOCKED",
               "SKIPPED")


def fine_bucket(status):
    """Bucket a run-store verdict to a fine composition bucket.

    ``FAIL:COMPILE`` (exactly) maps to ``FAIL:COMPILE``; any other
    ``FAIL:*`` verdict containing ``TIMEOUT`` (``FAIL:COMPILE_TIMEOUT``,
    ``FAIL:RUN_TIMEOUT``, ``FAIL:TIMEOUT``) maps to ``TIMEOUT``; every
    other verdict buckets through :func:`canonical_status`.  Genuinely
    unknown strings raise ``ValueError`` via ``canonical_status``.
    """
    if status == "FAIL:COMPILE":
        return "FAIL:COMPILE"
    if (isinstance(status, str) and "TIMEOUT" in status
            and ":" in status):
        try:
            if canonical_status(status) == "FAIL":
                return "TIMEOUT"
        except ValueError:
            raise
    return canonical_status(status)

VIEWER_JS = r"""
'use strict';
const PAY = window.PIXEL_MATRIX;
const CHAR_RGB = {P:'#22c55e',F:'#ef4444',E:'#f59e0b',U:'#06b6d4',B:'#a855f7',S:'#334155',N:'#0f172a'};
const CHAR_NAME = {P:'PASS',F:'FAIL',E:'EXPECTED_BROKEN',U:'UNEXPECTED_PASS',B:'BLOCKED',S:'SKIPPED',N:'NOT_RUN'};
const STOCK_TARGET = 'stock';
// Lane 75: the legacy pre-taxonomy label canonicalizes to STOCK_TARGET.
function isStockTarget(t) { return t === STOCK_TARGET || t === 'stock-ghc-oracle'; }
// Honest way labels: on managed/non-NCG targets (jvm*, clr*, wasm*,
// llvm*) the upstream optasm way name would falsely imply emitted
// native assembly, so render opt (-O1); on native NCG/stock targets
// keep optasm (-O1). Gate keys (r.way) are never rewritten.
const MANAGED_RE = /^(jvm|clr|wasm|llvm)/;
function wayLabel(w, t) {
  if (w === 'normal') return 'normal (-O0)';
  if (w === 'optasm') return MANAGED_RE.test(t || '') ? 'opt (-O1)' : 'optasm (-O1)';
  if (w === 'O1' || w === 'opt') return 'opt (-O1)';
  if (w === 'O2') return 'O2 (-O2)';
  if (w === 'threaded1') return 'threaded1 (-threaded -O0, -N2)';
  if (w === 'threaded2') return 'threaded2 (-threaded -O1, -N2)';
  if (w === 'threaded2_O2') return 'threaded2_O2 (-threaded -O2, -N2)';
  if (w === 'prof') return 'prof (-prof -fprof-auto, +RTS -p)';
  if (w === 'profasm') return 'profasm (-prof -fprof-auto, +RTS -p)';
  if (w === 'profthreaded') return 'profthreaded (-prof -fprof-auto -threaded, +RTS -p -N2)';
  return w;
}
function facetLabel(f) { return f.t + ' / ' + wayLabel(f.w, f.t); }
function wayTip(w) { return 'GHC way: ' + w; }
const BASELINE_GAP = 4; // divider gap between the pinned stock baseline row and the target rows
const cols = PAY.columns, runs = PAY.runs, bands = PAY.bands;
let view = {facet: 0, x0: 0, x1: cols.length, y0: 0, y1: 0, diff: -1, band: '_all_', onlyStock: false, highlight: 'off', hoverX: -1};
const cv = document.getElementById('raster'), ctx = cv.getContext('2d');
ctx.imageSmoothingEnabled = false;
const bandbar = document.getElementById('bands'),
      rowlabels = document.getElementById('rowlabels'),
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
  const c = runs.filter(r => isStockTarget(r.target) && r.way === (way || 'normal'))
    .sort((a, b) => (a.timestamp < b.timestamp ? -1 : 1));
  if (c.length) return {r: c[0], i: runs.indexOf(c[0])};
  const any = runs.filter(r => isStockTarget(r.target))
    .sort((a, b) => (a.timestamp < b.timestamp ? -1 : 1));
  return any.length ? {r: any[0], i: runs.indexOf(any[0])} : null;
}
function stockPassSet(base) {
  const s = new Set();
  if (!base) return s;
  cols.forEach((c, i) => { if ((base.r.outcomes[String(i)] || 'N') === 'P') s.add(i); });
  return s;
}
function bandCols() {
  if (view.band === '_all_') return cols.map((c, i) => i);
  return cols.map((c, i) => i).filter(i => cols[i].b === view.band);
}
function visibleCols() {
  const bc = bandCols();
  if (!view.onlyStock) return bc;
  const f = facets()[view.facet];
  const base = stockBaseline(f ? f.w : 'normal');
  if (!base) return bc;
  const pass = stockPassSet(base);
  const out = bc.filter(i => pass.has(i));
  return out.length ? out : bc;
}
function rowHeightFor(n) {
  if (n <= 10) return 24;
  if (n >= 50) return 8;
  return Math.max(8, Math.round(24 - (n - 10) * 0.4));
}
function rowPass(row, colIdx) {
  let p = 0;
  for (const c of colIdx) if (cellStatus(row, c) === 'P') p++;
  return p;
}
// latest-row score (NOT a total across rows): live counts for the newest
// commit row over the current scope; the legend bar renders these.
function latestCounts(fr, colIdx) {
  const counts = {P:0,F:0,E:0,U:0,B:0,S:0,N:0};
  const row = fr[fr.length - 1];
  if (!row) return counts;
  for (const c of colIdx) counts[cellStatus(row, c)]++;
  return counts;
}
function render() {
  const fr = facetRuns(view.facet);
  const colIdx = visibleCols();
  const f = facets()[view.facet];
  const base = f ? stockBaseline(f.w) : null;
  const showBase = !!(base && f && !isStockTarget(f.t));
  const H = Math.max(fr.length, 1), W = Math.max(colIdx.length, 1);
  view.y1 = H;
  const off = document.createElement('canvas');
  off.width = W; off.height = H + 1;
  const octx = off.getContext('2d');
  const img = octx.createImageData(W, H + 1);
  const baseOut = base ? base.r.outcomes : {};
  for (let vx = 0; vx < W; vx++) {
    const x = colIdx[vx];
    const bch = baseOut[String(x)] || 'N';
    const brgb = CHAR_RGB[bch];
    const o = vx * 4;
    img.data[o] = parseInt(brgb.slice(1, 3), 16);
    img.data[o+1] = parseInt(brgb.slice(3, 5), 16);
    img.data[o+2] = parseInt(brgb.slice(5, 7), 16);
    img.data[o+3] = 255;
  }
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
      let rgb = CHAR_RGB[ch];
      if (view.highlight !== 'off' && ch === 'P' && view.diff < 0) {
        let ref = 'P';
        if (view.highlight === 'vs prior row') ref = prev ? cellStatus(prev, x) : 'N';
        else if (view.highlight === 'vs stock') ref = baseOut[String(x)] || 'N';
        if (ref !== 'P') rgb = '#a3e635';
      }
      const o = ((y + 1) * W + vx) * 4;
      img.data[o] = parseInt(rgb.slice(1, 3), 16);
      img.data[o+1] = parseInt(rgb.slice(3, 5), 16);
      img.data[o+2] = parseInt(rgb.slice(5, 7), 16);
      img.data[o+3] = 255;
    }
  }
  octx.putImageData(img, 0, 0);
  drawFrame(off, W, H, showBase, view.hoverX);
  updateLegend(latestCounts(fr, colIdx));
  updateKpis(fr, colIdx, base);
  updateBandBars(fr);
  renderRows(fr, colIdx, base, showBase);
  renderComposition(fr, colIdx, base, showBase);
  last = {off, W, H, showBase, fr, colIdx, base};
  return {fr, off};
}
// Blit the offscreen raster at the current zoom plus the pinned stock
// baseline row (row 0), a divider gap, 1px row dividers, and the vertical
// hover crosshair for the hovered column.
function drawFrame(off, W, H, showBase, hoverVx) {
  const n = H + (showBase ? 1 : 0);
  const rowH = rowHeightFor(Math.max(n, 1));
  const gap = showBase ? BASELINE_GAP : 0;
  const vw = Math.max(1, view.x1 - view.x0);
  cv.width = Math.min(vw, 1600);
  cv.height = rowH * n + gap;
  ctx.imageSmoothingEnabled = false;
  ctx.fillStyle = '#0b1120';
  ctx.fillRect(0, 0, cv.width, cv.height);
  if (showBase) {
    ctx.drawImage(off, view.x0, 0, vw, 1, 0, 0, cv.width, rowH);
    ctx.fillStyle = '#1f2937';
    ctx.fillRect(0, rowH, cv.width, gap);
  }
  ctx.drawImage(off, view.x0, 1, vw, H, 0, rowH + gap, cv.width, rowH * H);
  ctx.fillStyle = 'rgba(148,163,184,0.20)';
  for (let k = 1; k < H; k++) ctx.fillRect(0, rowH + gap + k * rowH - 1, cv.width, 1);
  if (hoverVx >= view.x0 && hoverVx < view.x1) {
    const cx = Math.floor((hoverVx - view.x0) / vw * cv.width);
    const cw = Math.max(1, Math.floor(cv.width / vw));
    ctx.fillStyle = 'rgba(226,232,240,0.16)';
    ctx.fillRect(cx, 0, cw, cv.height);
  }
  return rowH;
}
function updateLegend(counts) {
  document.querySelectorAll('#legend .legitem').forEach(el => {
    const st = el.getAttribute('data-status');
    const b = el.querySelector('.legcount');
    if (b && st && counts[st] != null) b.textContent = fmtInt(counts[st]);
  });
}
function updateKpis(fr, colIdx, base) {
  const row = fr[fr.length - 1], prev = fr.length > 1 ? fr[fr.length - 2] : null;
  const p = row ? rowPass(row, colIdx) : 0;
  const total = colIdx.length;
  const pct = total ? (100 * p / total) : 0;
  const passEl = document.getElementById('kpiPass');
  if (passEl) passEl.innerHTML = '<b>' + fmtInt(p) + ' / ' + fmtInt(total) + '</b><span>' + pct.toFixed(1) + '%</span>';
  const bar = document.getElementById('kpiPassBar');
  if (bar) bar.style.width = pct.toFixed(1) + '%';
  let ptxt = 'n/a', pden = 0;
  if (base && row) {
    const bset = stockPassSet(base);
    const scoped = colIdx.filter(c => bset.has(c));
    pden = scoped.length;
    const hit = scoped.filter(c => cellStatus(row, c) === 'P').length;
    ptxt = (pden ? (100 * hit / pden) : 0).toFixed(1) + '%';
  }
  const parEl = document.getElementById('kpiParity');
  if (parEl) parEl.innerHTML = '<b>' + ptxt + '</b><span>of ' + fmtInt(pden) + ' stock-passing</span>';
  let dhtml = '<b>only row</b><span>no prior commit</span>';
  if (row && prev) {
    let g = 0, r = 0;
    for (const c of colIdx) {
      const a = cellStatus(prev, c), b2 = cellStatus(row, c);
      if (a !== 'P' && b2 === 'P') g++;
      else if (a === 'P' && b2 !== 'P') r++;
    }
    dhtml = '<b>+' + g + ' / -' + r + '</b><span>greening vs prior</span>';
  }
  const cEl = document.getElementById('kpiCommit');
  if (cEl && row) cEl.innerHTML = '<b>' + esc(shortHash(row.r.commit)) + '</b>' +
    '<span>' + esc(row.r.commit_subject || '(no subject)') + '</span>' + dhtml;
  const sEl = document.getElementById('kpiScope');
  const showAll = document.getElementById('showAll');
  if (sEl) {
    const f = facets()[view.facet];
    const fl = f ? esc(facetLabel(f)) : '';
    const ft = f ? esc(wayTip(f.w)) : '';
    if (view.band === '_all_') {
      sEl.innerHTML = '<b>All ' + bands.length + ' bands</b><span>' + fmtInt(total) + ' tests</span>' +
        '<span title="' + ft + '">' + fl + '</span>';
      if (showAll) showAll.style.display = 'none';
    } else {
      const b = bands.filter(bb => bb.order === view.band)[0];
      const nm = b ? b.id : ('band ' + view.band);
      sEl.innerHTML = '<b>Band: ' + esc(nm) + '</b><span>' + fmtInt(total) + ' tests</span>' +
        '<span title="' + ft + '">' + fl + '</span>';
      if (showAll) showAll.style.display = '';
    }
  }
}
function updateBandBars(fr) {
  const row = fr[fr.length - 1];
  const agg = {};
  cols.forEach((c, x) => {
    const o = agg[c.b] || (agg[c.b] = {p: 0, t: 0});
    if (row && cellStatus(row, x) === 'P') o.p++;
    o.t++;
  });
  document.querySelectorAll('#bands .band').forEach(el => {
    const o = agg[el.getAttribute('data-band')];
    if (!o) return;
    const pct = o.t ? Math.round(100 * o.p / o.t) : 0;
    const bar = el.querySelector('.bandbar i');
    if (bar) bar.style.width = pct + '%';
    el.title = (bndsName(el.getAttribute('data-band'))) + ' | ' + o.t + ' tests | latest pass ' + pct + '%';
  });
}
function bndsName(order) {
  if (String(order) === '_all_') return 'All bands';
  const b = bands.filter(bb => String(bb.order) === String(order))[0];
  return b ? b.id : ('band ' + order);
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
  const rw = row.r.way || 'normal', rt = row.r.target || '';
  return '<div class="tip-head"><span class="tip-test">' + esc(shortHash(row.r.commit)) +
    '</span>' + (isBaseline ? '<span class="tip-runner">stock</span>' : '') + '</div>' +
    '<div class="tip-row" title="' + esc(wayTip(rw)) + '"><span>facet</span><b>' +
    esc(rt + ' / ' + wayLabel(rw, rt)) + '</b></div>' +
    '<div class="tip-commit"><span class="tip-subject">' + esc(row.r.commit_subject || '(no subject)') + '</span>' +
    '<span class="tip-ts">' + esc(row.r.timestamp || '') + '</span></div>' +
    '<div class="tip-row"><span>PASS</span><b>' + fmtInt(s.p) + ' (' + s.pctAll.toFixed(1) + '%)</b></div>' +
    parityLine + deltaLine + summaryPreHtml(row.r.summary_text, row.r.summary_source);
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
    '<div class="tip-row" title="' + esc(wayTip(f.w)) + '"><span>facet</span><b>' +
    esc(facetLabel(f)) + '</b></div>' +
    '<div class="tip-row"><span class="sw" style="background:' + CHAR_RGB[stockCh || 'N'] + '"></span>' +
    '<span>stock ' + esc(stockCh ? CHAR_NAME[stockCh] : 'n/a') + '</span></div>' +
    '<div class="tip-trend">' + trendHtml(x, fr, y) + '</div>' +
    '<div class="tip-commit"><b>' + esc(shortHash(row.r.commit)) + '</b>' +
    '<span class="tip-subject">' + esc(row.r.commit_subject || '(no subject)') + '</span>' +
    '<span class="tip-ts">' + esc(row.r.timestamp || '') + ' \u00b7 ' + esc(CHAR_NAME[ch]) + '</span></div>' +
    '<div class="tip-summary">' + esc(rowSummaryLine(row, colIdx, base, prev)) + '</div>';
}
function renderRows(fr, colIdx, base, showBase) {
  rowlabels.innerHTML = '';
  hideTip();
  const n = fr.length + (showBase ? 1 : 0);
  const rowH = rowHeightFor(Math.max(n, 1));
  function labelDiv(text, row, rbase, rprev, cls, isBaseline, stockPill) {
    const d = document.createElement('div');
    d.className = 'rowlabel' + (cls ? ' ' + cls : '');
    d.style.height = rowH + 'px';
    d.style.lineHeight = rowH + 'px';
    if (stockPill) d.innerHTML = '<span>' + esc(text) + '</span><span class="stockpill">stock</span>';
    else d.textContent = text;
    d.title = rowTip(row, colIdx, rbase, rprev);
    d.addEventListener('mousemove', (ev) => {
      showTip(rowCardHtml(row, colIdx, rbase, rprev, !!isBaseline), ev.clientX, ev.clientY);
    });
    d.addEventListener('mouseleave', hideTip);
    return d;
  }
  if (showBase) {
    rowlabels.appendChild(labelDiv(shortHash(base.r.commit) + ' stock',
      base, null, null, 'basediv', true, true));
    const gap = document.createElement('div');
    gap.className = 'rowgap';
    gap.style.height = BASELINE_GAP + 'px';
    rowlabels.appendChild(gap);
  }
  let prev = null;
  fr.forEach((row) => {
    rowlabels.appendChild(labelDiv(shortHash(row.r.commit), row, base, prev, '', false, false));
    prev = row;
  });
  markBandButtons();
}
function inspect(ev) {
  const r = cv.getBoundingClientRect();
  const fr = facetRuns(view.facet);
  const f = facets()[view.facet];
  const base = f ? stockBaseline(f.w) : null;
  const showBase = !!(base && f && !isStockTarget(f.t));
  const n = fr.length + (showBase ? 1 : 0);
  const rowH = rowHeightFor(Math.max(n, 1));
  const px = (ev.clientX - r.left) * (cv.width / Math.max(r.width, 1));
  const py = (ev.clientY - r.top) * (cv.height / Math.max(r.height, 1));
  const colIdx = visibleCols();
  const vx = Math.floor(view.x0 + px / Math.max(cv.width, 1) * (view.x1 - view.x0));
  let y = -1, isBase = false;
  if (showBase && py < rowH) { isBase = true; }
  else {
    const yy = showBase ? py - rowH - BASELINE_GAP : py;
    if (yy >= 0) y = Math.floor(yy / rowH);
  }
  if (vx < 0 || vx >= colIdx.length || (!isBase && (y < 0 || y >= fr.length))) {
    if (view.hoverX !== -1 && last) {
      view.hoverX = -1;
      drawFrame(last.off, last.W, last.H, last.showBase, -1);
    }
    hideTip(); return;
  }
  const x = colIdx[vx];
  view.hoverX = x;
  if (last) drawFrame(last.off, last.W, last.H, last.showBase, x);
  if (isBase) {
    showTip(rowCardHtml(base, colIdx, null, null, true), ev.clientX, ev.clientY);
    return;
  }
  const row = fr[y];
  const prev = y > 0 ? fr[y - 1] : null;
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
  all.className = 'band allbands';
  all.setAttribute('data-band', '_all_');
  all.title = 'Reset selection to _all_ (show all tests). Clicking the active band or pressing Escape does the same.';
  all.onclick = resetBand;
  bandbar.appendChild(all);
  bands.forEach(b => {
    const d = document.createElement('button');
    d.className = 'band';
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
  // Label and mini pass-rate bar per chip; counts refresh in updateBandBars.
  bandbar.querySelectorAll('.band').forEach(el => {
    const order = el.getAttribute('data-band');
    const nm = bndsName(order);
    const n = order === '_all_' ? cols.length : cols.filter(c => c.b === +order).length;
    el.innerHTML = '<span class="bname">' + esc(nm) + '</span>' +
      '<span class="bcount">' + fmtInt(n) + '</span>' +
      '<span class="bandbar"><i></i></span>';
  });
  updateBandBars(facetRuns(view.facet));
  markBandButtons();
}
function defaultFacet() {
  const fs = facets();
  let best = 0, bestN = -1;
  fs.forEach((f, i) => {
    const n = runs.filter(r => r.target === f.t && r.way === f.w).length;
    const score = n + (isStockTarget(f.t) ? 0 : 0.5);
    if (score > bestN) { bestN = score; best = i; }
  });
  return best;
}
function buildFacets() {
  const t = document.getElementById('facet'), d = document.getElementById('difffacet');
  t.innerHTML = ''; d.innerHTML = '<option value="-1">no diff</option>';
  facets().forEach((f, i) => {
    const o = document.createElement('option'); o.value = i; o.textContent = facetLabel(f);
    o.title = wayTip(f.w);
    t.appendChild(o);
    const o2 = document.createElement('option'); o2.value = i; o2.textContent = facetLabel(f);
    o2.title = wayTip(f.w);
    d.appendChild(o2);
  });
  t.value = view.facet;
  t.onchange = () => { view.facet = +t.value; render(); };
  d.onchange = () => { view.diff = +d.value; render(); };
}
const searchEl = document.getElementById('search');
if (searchEl) searchEl.addEventListener('input', (ev) => {
  const q = ev.target.value.trim().toLowerCase();
  const countEl = document.getElementById('searchCount');
  const clearBtn = document.getElementById('searchClear');
  if (!q) {
    if (countEl) countEl.textContent = '';
    if (clearBtn) clearBtn.style.display = 'none';
    render();
    return;
  }
  const hits = cols.map((c, i) => i)
    .filter(i => cols[i].n.toLowerCase().indexOf(q) >= 0 || cols[i].id.toLowerCase().indexOf(q) >= 0);
  if (countEl) countEl.textContent = hits.length
    ? (fmtInt(hits.length) + ' match' + (hits.length === 1 ? '' : 'es')) : 'no matches';
  if (clearBtn) clearBtn.style.display = '';
  if (hits.length) {
    const i = hits[0];
    const w = Math.max(50, Math.floor(cols.length / 40));
    view.x0 = Math.max(0, i - 8); view.x1 = Math.min(cols.length, view.x0 + w);
  }
  // Always re-render (even on zero matches) so the composition chart
  // recomputes over the search-filtered subset and degrades cleanly.
  render();
});
const searchClearBtn = document.getElementById('searchClear');
if (searchClearBtn) searchClearBtn.onclick = () => {
  const s = document.getElementById('search');
  if (s) s.value = '';
  const countEl = document.getElementById('searchCount');
  if (countEl) countEl.textContent = '';
  searchClearBtn.style.display = 'none';
  view.x0 = 0; view.x1 = cols.length; render();
};
document.addEventListener('keydown', (ev) => {
  if (ev.key === 'Escape') resetBand();
});
const onlyStockEl = document.getElementById('onlyStock');
if (onlyStockEl) onlyStockEl.onclick = () => {
  view.onlyStock = !view.onlyStock;
  onlyStockEl.setAttribute('aria-pressed', String(view.onlyStock));
  if (view.onlyStock) onlyStockEl.classList.add('on');
  else onlyStockEl.classList.remove('on');
  render();
};
const showAllEl = document.getElementById('showAll');
if (showAllEl) showAllEl.onclick = resetBand;
document.getElementById('highlight').onchange = (ev) => { view.highlight = ev.target.value; render(); };
cv.addEventListener('mousemove', inspect);
cv.addEventListener('click', inspect);
cv.addEventListener('mouseleave', () => {
  view.hoverX = -1;
  if (last) drawFrame(last.off, last.W, last.H, last.showBase, -1);
  hideTip();
});
cv.addEventListener('wheel', (ev) => {
  ev.preventDefault();
  const w = view.x1 - view.x0, cx = (view.x0 + view.x1) / 2;
  const nw = Math.max(20, Math.min(cols.length, Math.floor(w * (ev.deltaY > 0 ? 1.25 : 0.8))));
  view.x0 = Math.max(0, Math.floor(cx - nw / 2)); view.x1 = Math.min(cols.length, view.x0 + nw);
  render();
}, {passive: false});
// ---- Stacked test-composition-over-time chart (inline SVG, no deps) ----
// Fine-grained buckets: the coarse raster keeps F for every FAIL:*
// verdict, while the chart splits FAIL:COMPILE (C) and FAIL:*TIMEOUT*
// (T) out of generic runtime/diff failures (F).  Per-run `fine` dicts
// from viewer_payload carry the C/T codes; payloads without them fall
// back to the coarse char (F stays F).
const COMP_COLORS = {P:'#22c55e',U:'#06b6d4',E:'#f59e0b',F:'#ef4444',C:'#f97316',T:'#ec4899',B:'#a855f7',S:'#334155',N:'#0f172a'};
const COMP_NAMES = {P:'PASS',U:'UNEXPECTED_PASS',E:'EXPECTED_BROKEN',F:'FAIL',C:'FAIL:COMPILE',T:'TIMEOUT',B:'BLOCKED',S:'SKIPPED',N:'NOT_RUN'};
const COMP_ORDER = ['P','U','E','F','C','T','B','S','N'];
const COMP_ALWAYS = ['P','F','C','T','B','S'];
const COMP_VB_W = 960, COMP_VB_H = 128, COMP_ML = 36, COMP_MR = 8, COMP_MT = 8, COMP_MB = 18;
function cellFine(fr, c) {
  const fx = fr.r.fine;
  if (fx && fx[String(c)] != null && COMP_COLORS[fx[String(c)]]) return fx[String(c)];
  return cellStatus(fr, c);
}
function searchQuery() {
  const el = document.getElementById('search');
  return el ? el.value.trim().toLowerCase() : '';
}
function compCols(colIdx) {
  const q = searchQuery();
  if (!q) return colIdx;
  return colIdx.filter(i => cols[i].n.toLowerCase().indexOf(q) >= 0 || cols[i].id.toLowerCase().indexOf(q) >= 0);
}
function compCounts(frow, colIdx) {
  const counts = {P:0,U:0,E:0,F:0,C:0,T:0,B:0,S:0,N:0};
  for (const c of colIdx) {
    const ch = cellFine(frow, c);
    if (counts[ch] != null) counts[ch]++;
    else counts.N++;
  }
  return counts;
}
function compSeries(fr, colIdx, base, showBase) {
  const series = [];
  if (showBase && base) {
    series.push({commit: base.r.commit || '', subject: base.r.commit_subject || '',
      timestamp: base.r.timestamp || '', isBaseline: true,
      summary_text: base.r.summary_text || '', summary_source: base.r.summary_source || 'synthesized',
      counts: compCounts(base, colIdx), total: colIdx.length});
  }
  fr.forEach(row => {
    series.push({commit: row.r.commit || '', subject: row.r.commit_subject || '',
      timestamp: row.r.timestamp || '', isBaseline: false,
      summary_text: row.r.summary_text || '', summary_source: row.r.summary_source || 'synthesized',
      counts: compCounts(row, colIdx), total: colIdx.length});
  });
  return series;
}
function compSummaryLabel(src) {
  if (src === 'runtests') return 'runtests.py summary';
  if (src === 'matrix_runner') return 'matrix runner summary';
  return 'synthesized summary';
}
function summaryPreHtml(text, src) {
  if (!text) return '';
  return '<div class="comp-summary-src">' + esc(compSummaryLabel(src)) + '</div>' +
    '<pre class="comp-summary-pre">' + esc(text) + '</pre>';
}
function compLegendHtml(series) {
  const present = {};
  series.forEach(e => { for (const k in e.counts) if (e.counts[k]) present[k] = 1; });
  const latest = series.filter(e => !e.isBaseline).slice(-1)[0] || series[series.length - 1];
  const COMP_TIPS = {P:'test built and its output matched what upstream GHC expects',
    U:'upstream marked this test broken, but it passed -- usually good news worth upstreaming',
    E:'upstream already knows this test is broken (expect_broken in its .T file), and it failed as expected',
    F:'test failed: crashed when run, or printed wrong output / wrong exit code',
    C:'chart-only split of FAIL: the test source would not compile (shown red in the raster)',
    T:'chart-only split of FAIL: the test timed out (shown red in the raster)',
    B:'could not even try: needs Makefile, GHCi, or multi-stage harness features the standalone runner does not have',
    S:'does not apply to this platform or build way, so not tried',
    N:'no result recorded for this test in this run'};
  let h = '';
  COMP_ORDER.forEach(k => {
    if (COMP_ALWAYS.indexOf(k) < 0 && !present[k]) return;
    const n = latest ? latest.counts[k] : 0;
    h += '<span class="compleg" data-bucket="' + COMP_NAMES[k] + '" title="' + esc(COMP_TIPS[k] || COMP_NAMES[k]) +
      '"><span class="swatch" style="background:' +
      COMP_COLORS[k] + '"></span>' + esc(COMP_NAMES[k]) + ' <b>' + fmtInt(n) + '</b></span>';
  });
  return h;
}
function compTipHtml(entry) {
  let rows = '';
  COMP_ORDER.forEach(k => {
    const n = entry.counts[k];
    if (!n) return;
    const pct = entry.total ? (100 * n / entry.total) : 0;
    rows += '<div class="comp-row"><span class="sw" style="background:' + COMP_COLORS[k] + '"></span><span>' +
      esc(COMP_NAMES[k]) + '</span><b>' + fmtInt(n) + ' (' + pct.toFixed(1) + '%)</b></div>';
  });
  return '<div class="tip-head"><span class="tip-test">' + esc(shortHash(entry.commit)) + '</span>' +
    (entry.isBaseline ? '<span class="tip-runner">stock</span>' : '') + '</div>' +
    '<div class="tip-commit"><b>' + esc(entry.commit || '') + '</b>' +
    '<span class="tip-subject">' + esc(entry.subject || '(no subject)') + '</span>' +
    '<span class="tip-ts">' + esc(entry.timestamp || '') + '</span></div>' + rows +
    summaryPreHtml(entry.summary_text, entry.summary_source);
}
function compSvg(series, showBase) {
  const W = COMP_VB_W, ml = COMP_ML, mr = COMP_MR, mt = COMP_MT, mb = COMP_MB;
  const pl = ml, pt = mt, pw = W - ml - mr, ph = COMP_VB_H - mt - mb;
  let grid = '';
  [[1, '100%'], [0.5, '50%'], [0, '0%']].forEach(g => {
    const y = pt + ph * (1 - g[0]);
    grid += '<line x1="' + pl + '" y1="' + y.toFixed(1) + '" x2="' + (pl + pw) + '" y2="' + y.toFixed(1) +
      '" stroke="#1f2937" stroke-width="1"/>' +
      '<text x="2" y="' + y.toFixed(1) + '" font-size="9" fill="#64748b" text-anchor="start" ' +
      'dominant-baseline="middle">' + g[1] + '</text>';
  });
  const empty = !series.length || series.every(e => !e.total);
  if (empty) {
    return grid + '<text x="' + (pl + pw / 2) + '" y="' + (pt + ph / 2) + '" font-size="11" fill="#94a3b8" ' +
      'text-anchor="middle">No composition data for this scope</text>';
  }
  const n = series.length, slotW = pw / n;
  const mode = n <= 6 ? 'bars' : 'area';
  let body = '<g data-mode="' + mode + '">';
  if (showBase && n > 1) {
    const dx = pl + slotW;
    body += '<line x1="' + dx.toFixed(1) + '" y1="' + pt + '" x2="' + dx.toFixed(1) + '" y2="' + (pt + ph) +
      '" stroke="#475569" stroke-width="1" stroke-dasharray="3 3"/>';
  }
  if (mode === 'bars') {
    series.forEach((entry, i) => {
      const barW = Math.min(slotW * 0.62, 48);
      const bx = pl + i * slotW + (slotW - barW) / 2, bot = pt + ph;
      body += '<clipPath id="compClipLive' + i + '"><rect x="' + bx.toFixed(1) + '" y="' + pt + '" width="' +
        barW.toFixed(1) + '" height="' + ph + '" rx="2"/></clipPath>';
      body += '<g class="comp-bar" data-i="' + i + '"><g clip-path="url(#compClipLive' + i + ')">';
      let y = bot;
      COMP_ORDER.forEach(k => {
        const frac = entry.total ? entry.counts[k] / entry.total : 0;
        const sh = frac * ph;
        if (sh > 0) {
          y -= sh;
          body += '<rect x="' + bx.toFixed(1) + '" y="' + y.toFixed(1) + '" width="' + barW.toFixed(1) +
            '" height="' + sh.toFixed(1) + '" fill="' + COMP_COLORS[k] + '"/>';
        }
      });
      body += '</g>';
      const cx = pl + i * slotW + slotW / 2;
      body += '<text x="' + cx.toFixed(1) + '" y="' + (pt + ph + 13) + '" font-size="9" fill="#94a3b8" ' +
        'text-anchor="middle">' + esc(shortHash(entry.commit)) + '</text></g>';
    });
  } else {
    const xs = series.map((_, i) => pl + slotW * (i + 0.5));
    let cum = series.map(() => 0);
    COMP_ORDER.forEach(k => {
      const lo = cum.slice();
      cum = cum.map((v, i) => v + (series[i].total ? series[i].counts[k] / series[i].total : 0));
      const live = cum.some(v => v > 0) && cum.some((v, i) => v !== lo[i]);
      if (!live) return;
      let d = 'M' + xs[0].toFixed(1) + ',' + (pt + ph * (1 - cum[0])).toFixed(1);
      for (let i = 1; i < xs.length; i++) d += 'L' + xs[i].toFixed(1) + ',' + (pt + ph * (1 - cum[i])).toFixed(1);
      for (let i = xs.length - 1; i >= 0; i--) d += 'L' + xs[i].toFixed(1) + ',' + (pt + ph * (1 - lo[i])).toFixed(1);
      d += 'Z';
      body += '<path class="comp-layer" data-bucket="' + COMP_NAMES[k] + '" d="' + d + '" fill="' + COMP_COLORS[k] + '"/>';
    });
    const step = Math.max(1, Math.ceil(n / 12));
    series.forEach((entry, i) => {
      if (i % step) return;
      body += '<text x="' + xs[i].toFixed(1) + '" y="' + (pt + ph + 13) + '" font-size="9" fill="#94a3b8" ' +
        'text-anchor="middle">' + esc(shortHash(entry.commit)) + '</text>';
    });
    body += '<g id="compHover" style="display:none"><line id="compRule" y1="' + pt + '" y2="' + (pt + ph) +
      '" stroke="#e2e8f0" stroke-width="1"/><g id="compDots"></g></g>';
    body += '<rect id="compOverlay" x="' + pl + '" y="' + pt + '" width="' + pw + '" height="' + ph + '" fill="transparent"/>';
  }
  body += '</g>';
  return grid + body;
}
function compShowTip(html, x, y) {
  const tip = document.getElementById('compTip');
  if (!tip) return;
  tip.innerHTML = html; tip.style.display = 'block';
  const w = tip.offsetWidth || 280, h = tip.offsetHeight || 120;
  let lx = x + 14, ly = y + 14;
  if (lx + w > window.innerWidth - 8) lx = Math.max(8, x - w - 12);
  if (ly + h > window.innerHeight - 8) ly = Math.max(8, y - h - 12);
  tip.style.left = lx + 'px'; tip.style.top = ly + 'px';
}
function compHideTip() {
  const tip = document.getElementById('compTip');
  if (tip) tip.style.display = 'none';
}
function compHoverAt(svg, series, i) {
  const hov = svg.querySelector('#compHover');
  if (!hov) return;
  const pl = COMP_ML, pt = COMP_MT, pw = COMP_VB_W - COMP_ML - COMP_MR, ph = COMP_VB_H - COMP_MT - COMP_MB;
  const slotW = pw / series.length;
  const cx = pl + slotW * (i + 0.5);
  const rule = svg.querySelector('#compRule');
  if (rule) { rule.setAttribute('x1', cx.toFixed(1)); rule.setAttribute('x2', cx.toFixed(1)); }
  const dots = svg.querySelector('#compDots');
  if (dots) {
    let cum = 0, s = '';
    const entry = series[i];
    COMP_ORDER.forEach(k => {
      const frac = entry.total ? entry.counts[k] / entry.total : 0;
      cum += frac;
      if (frac > 0) {
        const cy = pt + ph * (1 - cum) + frac * ph / 2;
        s += '<circle cx="' + cx.toFixed(1) + '" cy="' + cy.toFixed(1) + '" r="3" fill="' + COMP_COLORS[k] +
          '" stroke="#0b1120" stroke-width="1"/>';
      }
    });
    dots.innerHTML = s;
  }
  hov.style.display = '';
}
function wireCompBars(svg, series) {
  svg.querySelectorAll('.comp-bar').forEach(g => {
    g.addEventListener('mousemove', (ev) => {
      const entry = series[+g.getAttribute('data-i')];
      if (entry) compShowTip(compTipHtml(entry), ev.clientX, ev.clientY);
    });
    g.addEventListener('mouseleave', compHideTip);
  });
  const ov = svg.querySelector('#compOverlay');
  if (ov) {
    ov.addEventListener('mousemove', (ev) => {
      const r = svg.getBoundingClientRect();
      const px = (ev.clientX - r.left) / Math.max(r.width, 1) * COMP_VB_W;
      const pl = COMP_ML, pw = COMP_VB_W - COMP_ML - COMP_MR;
      const slotW = pw / series.length;
      let i = Math.floor((px - pl) / slotW);
      i = Math.max(0, Math.min(series.length - 1, i));
      compHoverAt(svg, series, i);
      compShowTip(compTipHtml(series[i]), ev.clientX, ev.clientY);
    });
    ov.addEventListener('mouseleave', () => {
      const hov = svg.querySelector('#compHover');
      if (hov) hov.style.display = 'none';
      compHideTip();
    });
  }
}
function renderComposition(fr, colIdx, base, showBase) {
  const svg = document.getElementById('compositionChart');
  if (!svg) return;
  const sub = document.getElementById('compSubtitle');
  const leg = document.getElementById('compLegend');
  const f = facets()[view.facet];
  // Active filtered subset: band + Only-stock-passing + live search text.
  const cIdx = compCols(colIdx);
  const series = compSeries(fr, cIdx, base, showBase);
  if (sub) {
    const band = view.band === '_all_' ? 'All bands' : bndsName(view.band);
    sub.textContent = (f ? facetLabel(f) : '') + ' \u00b7 ' + band + ' \u00b7 ' + fmtInt(cIdx.length) + ' tests';
  }
  if (leg) leg.innerHTML = compLegendHtml(series);
  svg.innerHTML = compSvg(series, showBase);
  wireCompBars(svg, series);
}
// ---- Unified all-ways matrix grouped by optimization way ----
// Every row across all way groups shares the same column order
// (PAY.columns), so column x is the same test in every group.
// Rows inside each group follow the canonical target order
// (stock, stock-stable, ghc-ng, temurin, graal, others); the server
// renderer separates the blocks with dashed dividers.
function wayGroupKey(w) {
  if (w === 'normal') return 'normal';
  if (w === 'opt' || w === 'optasm' || w === 'O1') return 'opt';
  if (w === 'O2') return 'O2';
  return w;
}
function wayGroupTitle(k) {
  if (k === 'normal') return 'Normal \u00b7 -O0';
  if (k === 'opt') return 'Opt / Optasm \u00b7 -O1';
  if (k === 'O2') return 'O2 \u00b7 -O2';
  return k;
}
const U_WAY_ORDER = ['normal', 'opt', 'O2'];
const U_GAP = 6;
let umode = 'all';
let uhoverX = -1;
function uTargetRank(t) {
  // Mirrors canonical_target_rank (Lane 61): stock, stock-stable,
  // ghc-ng, temurin, graal, then anything else alphabetically.
  var s = String(t || ''), l = s.toLowerCase();
  if (l === 'stock' || l === 'stock-ghc-oracle' ||
      l.indexOf('stock-ghc-') === 0) return 0;
  if (l === 'stock-stable-ghc' || l.indexOf('stock-stable') === 0) return 1;
  if (l.indexOf('ghc-ng') === 0) return 2;
  if (l.indexOf('temurin') >= 0) return 3;
  if (l.indexOf('graal') >= 0) return 4;
  return 5;
}
function unifiedGroups() {
  const buckets = {};
  runs.forEach(r => {
    const k = wayGroupKey(r.way);
    (buckets[k] = buckets[k] || []).push(r);
  });
  const keys = U_WAY_ORDER.filter(k => buckets[k]).concat(
    Object.keys(buckets).filter(k => U_WAY_ORDER.indexOf(k) < 0).sort());
  return keys.map(k => ({
    key: k,
    rows: buckets[k].slice().sort((a, b) =>
      (uTargetRank(a.target) - uTargetRank(b.target)) ||
      (String(a.target) < String(b.target) ? -1 :
        (String(a.target) > String(b.target) ? 1 : 0)) ||
      (a.timestamp < b.timestamp ? -1 : (a.timestamp > b.timestamp ? 1 : 0)))
  }));
}
function uGroupStock(grows) {
  const s = grows.filter(r => isStockTarget(r.target))
    .sort((a, b) => (a.timestamp < b.timestamp ? -1 : 1));
  return s.length ? s[s.length - 1] : null;
}
function uParseHex(hex) {
  return [parseInt(hex.slice(1, 3), 16), parseInt(hex.slice(3, 5), 16),
    parseInt(hex.slice(5, 7), 16)];
}
const U_BG = [11, 17, 32];
const U_DIFF_DIM = 0.18;
const U_CYAN = '#22d3ee';
function uCellFill(ch, sch, isJvm) {
  if (umode !== 'diff' || !isJvm || sch == null) return CHAR_RGB[ch];
  if (ch === sch) return 'dim:' + ch;
  if (sch === 'P' && ch !== 'P') return ch === 'F' ? CHAR_RGB.F : '#f59e0b';
  if (ch === 'P' && sch !== 'P') return U_CYAN;
  return CHAR_RGB[ch];
}
function uFillToRgb(fill, ch) {
  if (typeof fill === 'string' && fill.indexOf('dim:') === 0) {
    const base = uParseHex(CHAR_RGB[ch]);
    return base.map(v => Math.round(U_BG[0] + (v - U_BG[0]) * U_DIFF_DIM));
  }
  return uParseHex(fill);
}
function uRowCount(g) { return g.rows.length; }
function uRunStockOutcomes(g) {
  const stock = uGroupStock(g.rows);
  return stock ? stock.outcomes : null;
}
function paintURow(cv, stockOut) {
  const W = cols.length;
  if (!W) return;
  const list = runs.filter(r => r.run_id === cv.getAttribute('data-run'));
  if (!list.length) return;
  const run = list[0];
  if (cv.width !== W) cv.width = W;
  const ctx = cv.getContext('2d');
  ctx.imageSmoothingEnabled = false;
  const isJvm = !isStockTarget(run.target);
  const img = ctx.createImageData(W, 1);
  for (let x = 0; x < W; x++) {
    const ch = run.outcomes[String(x)] || 'N';
    const sch = stockOut ? (stockOut[String(x)] || 'N') : null;
    const rgb = uFillToRgb(uCellFill(ch, sch, isJvm), ch);
    img.data[x * 4] = rgb[0]; img.data[x * 4 + 1] = rgb[1];
    img.data[x * 4 + 2] = rgb[2]; img.data[x * 4 + 3] = 255;
  }
  ctx.putImageData(img, 0, 0);
  // One synchronized table: the crosshair paints on EVERY row of
  // EVERY way section in lockstep (uhoverKey still records which
  // way group the pointer is over for the tooltip title).
  if (uhoverX >= 0 && uhoverX < W) {
    ctx.fillStyle = 'rgba(226,232,240,0.85)';
    ctx.fillRect(uhoverX, 0, 1, 1);
  }
}
function drawUnified(g) {
  const wrap = document.querySelector('tbody[data-waygroup="' + g.key + '"]');
  if (!wrap) return;
  const stockOut = uRunStockOutcomes(g);
  wrap.querySelectorAll('.ucanvas1').forEach(cv => paintURow(cv, stockOut));
}
function redrawUnified() { unifiedGroups().forEach(drawUnified); }
function uStatusLine(g, x) {
  const c = cols[x];
  const id = c.s + ':' + c.n;
  const stock = uGroupStock(g.rows);
  const pick = (t) => {
    const rs = g.rows.filter(r => r.target === t)
      .sort((a, b) => (a.timestamp < b.timestamp ? -1 : 1));
    if (!rs.length) return null;
    return {t, ch: rs[rs.length - 1].outcomes[String(x)] || 'N'};
  };
  const pickAny = (...ts) => {
    for (const t of ts) { const o = pick(t); if (o) return o; }
    return null;
  };
  const bits = [pickAny(STOCK_TARGET, 'stock-ghc-oracle'),
    pickAny('temurin-jar', 'jvm-temurin'),
    pickAny('graal-jar', 'jvm-graal')]
    .filter(Boolean)
    .map(o => '<div class="tip-row"><span>' + esc(o.t) + '</span><b>' +
      esc(CHAR_NAME[o.ch] || o.ch) + '</b></div>').join('');
  return '<div class="tip-head"><span class="tip-test">' + esc(id) + '</span></div>' +
    '<div class="tip-row"><span>way</span><b>' + esc(wayGroupTitle(g.key)) + '</b></div>' + bits;
}
let uhoverKey = null;
let uZoom = 1;
function applyUZoom() {
  // One synchronized table: zoom sets the strip column width once
  // via --u-zoom on .umatrix-tbl, so the shared ruler and every bar
  // scroll together inside .umatrix-scroll while labels stay pinned.
  document.querySelectorAll('.umatrix-tbl').forEach(tbl => {
    tbl.style.setProperty('--u-zoom', String(uZoom));
    tbl.setAttribute('data-zoom', String(uZoom));
  });
  document.querySelectorAll('[data-uzoom]').forEach(b => {
    const on = String(uZoom) === b.getAttribute('data-uzoom');
    b.classList.toggle('on', on);
    b.setAttribute('aria-pressed', String(on));
  });
}
function wireUnified() {
  const all = document.getElementById('modeAll'), df = document.getElementById('modeDiff');
  function setMode(m) {
    umode = m;
    if (all) { all.classList.toggle('on', m === 'all'); all.setAttribute('aria-pressed', String(m === 'all')); }
    if (df) { df.classList.toggle('on', m === 'diff'); df.setAttribute('aria-pressed', String(m === 'diff')); }
    redrawUnified();
  }
  if (all) all.onclick = () => setMode('all');
  if (df) df.onclick = () => setMode('diff');
  document.querySelectorAll('[data-uzoom]').forEach(b => {
    b.onclick = () => {
      uZoom = parseInt(b.getAttribute('data-uzoom'), 10) || 1;
      applyUZoom();
    };
  });
  applyUZoom();
  unifiedGroups().forEach(g => {
    const wrap = document.querySelector('tbody[data-waygroup="' + g.key + '"]');
    if (!wrap) return;
    wrap.querySelectorAll('.ucanvas1').forEach(cv => {
      cv.addEventListener('mousemove', (ev) => {
        const r = cv.getBoundingClientRect();
        const x = Math.floor((ev.clientX - r.left) / Math.max(r.width, 1) * cols.length);
        if (x < 0 || x >= cols.length) { hideTip(); return; }
        uhoverX = x;
        uhoverKey = g.key;
        redrawUnified();
        showTip(uStatusLine(g, x), ev.clientX, ev.clientY);
      });
      cv.addEventListener('mouseleave', () => {
        uhoverX = -1;
        uhoverKey = null;
        redrawUnified();
        hideTip();
      });
    });
    wrap.querySelectorAll('.urowlabel').forEach(el => {
      el.addEventListener('mousemove', (ev) => {
        const pre = el.querySelector('.usummary');
        showTip('<div class="tip-head"><span class="tip-test">' +
          esc(el.getAttribute('data-target') + ' / ' + el.getAttribute('data-way')) +
          '</span></div><div class="tip-row"><b>' + esc(el.title || '') +
          '</b></div>' + (pre && pre.textContent ? '<pre class="comp-summary-pre">' +
          esc(pre.textContent) + '</pre>' : ''), ev.clientX, ev.clientY);
      });
      el.addEventListener('mouseleave', hideTip);
    });
  });
}
view.facet = defaultFacet();
buildBar(); buildFacets(); render();
redrawUnified(); wireUnified();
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
        fine = {}
        for tid, status in run.get("outcomes", {}).items():
            if tid in index:
                # Bucket FAIL:*/BLOCKED:*/SKIPPED:* to the coarse
                # legend char; genuinely unknown strings raise
                # ValueError instead of rendering a wrong pixel.  The
                # parallel fine dict keeps FAIL:COMPILE (C) and
                # FAIL:*TIMEOUT* (T) distinct for the composition
                # chart; unknown strings raise there too.
                outcomes[str(index[tid])] = _STATUS_CHAR[
                    canonical_status(status)]
                fine[str(index[tid])] = _FINE_CHAR[fine_bucket(status)]
        stored = run.get("summary_text") or ""
        summary_text = format_uniform_summary_text(run)
        if stored:
            summary_source = run.get("summary_source") or "runtests"
        else:
            summary_source = "synthesized"
        runs.append({"run_id": run.get("run_id"), "commit": run.get("commit"),
                     "commit_subject": run.get(
                         "commit_subject") or _commit_subject(
                             run.get("commit", "")),
                     "timestamp": run.get("timestamp", ""),
                     "target": run.get("target"), "way": run.get("way"),
                     "outcomes": outcomes, "fine": fine,
                     "summary_text": summary_text,
                     "summary_source": summary_source})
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
    """Coarse PASS count of the earliest stock-oracle run (or None)."""
    stock = sorted(
        (r for r in runs_data.get("runs", [])
         if is_stock_target(r.get("target"))),
        key=lambda r: (r.get("timestamp", ""), r.get("commit", ""),
                       r.get("run_id", "")))
    if not stock:
        return None
    matrix = facet_matrix(catalog, stock[:1])
    return scoreboard(matrix)["PASS"]


def legend_html(counts=None):
    """Color-code legend; swatches reuse the exact canvas ``RGB`` values.

    Counts are the live latest-commit-row cells over the current scope
    (never a total across rows); the viewer refreshes them on every
    filter change via ``updateLegend``.  The two chart-only fine buckets
    (``FAIL:COMPILE``, ``TIMEOUT``) carry no live count -- they split the
    red FAIL wedge of the composition chart, while the raster keeps them
    red -- but they are listed so every abbreviation on the page is
    explained in one place.
    """
    items = "".join(
        "<span class=\"legitem\" data-status=\"%s\" title=\"%s\">"
        "<span class=\"swatch\" style=\"background:#%02x%02x%02x\"></span>"
        "<b>%s</b> <b class=\"legcount\">%s</b></span>" % (
            _STATUS_CHAR[s], html.escape(STATUS_DESCRIPTIONS[s]),
            RGB[s][0], RGB[s][1], RGB[s][2],
            html.escape(s),
            ("%d" % counts[s]) if counts and s in counts else "–")
        for s in STATUSES)
    fine = "".join(
        "<span class=\"legitem fine\" data-bucket=\"%s\" title=\"%s\">"
        "<span class=\"swatch\" style=\"background:%s\"></span>"
        "<b>%s</b> <b class=\"legcount\">chart-only</b></span>" % (
            html.escape(bucket), html.escape(FINE_DESCRIPTIONS[bucket]),
            COMP_COLORS[bucket], html.escape(bucket))
        for bucket in ("FAIL:COMPILE", "TIMEOUT"))
    return ("<div id=\"legend\" role=\"list\" aria-label=\"Color legend with live "
            "latest-row score; the stock baseline row is pinned at "
            "the top of the matrix\" title=\"Canvas color code: one pixel per "
            "test per commit; counts are the live latest-row score\">"
            "<b>Color Legend:</b> " + items
            + "<span class=\"legsplit\">Chart splits of red FAIL:</span> "
            + fine + "</div>\n"
)


def howto_html():
    """Static collapsible plain-English reading guide (zero JS needed).

    Exactly one ``<details id="howto">`` per page: statuses (coarse and
    chart-only), target-aware way labels, and the three headline numbers
    (PASS count, stock-parity %, +N/-N greening) each get one concise
    sentence so the page is self-explanatory without opening JSON.
    """
    status_items = "".join(
        "<li><b>%s</b> — %s</li>"
        % (html.escape(s), html.escape(STATUS_DESCRIPTIONS[s]))
        for s in STATUSES)
    fine_items = "".join(
        "<li><b>%s</b> — %s</li>"
        % (html.escape(b), html.escape(FINE_DESCRIPTIONS[b]))
        for b in ("FAIL:COMPILE", "TIMEOUT"))
    fail_buckets = "".join(
        "<li><b>%s</b> — %s</li>" % (code, text) for code, text in (
            ("FAIL:COMPILE", "the test source would not compile"),
            ("FAIL:COMPILE_TIMEOUT", "the compile step timed out"),
            ("FAIL:RUNTIME", "the test binary crashed when run"),
            ("FAIL:OUTPUT_MISMATCH", "it printed the wrong output"),
            ("FAIL:STDERR_MISMATCH", "it printed the wrong error output"),
            ("FAIL:EXIT_CODE_MISMATCH", "it exited with the wrong code"),
        ))
    way_items = "".join(
        "<li><b>%s</b> — %s</li>"
        % (html.escape(label), html.escape(text))
        for label, text in WAY_DESCRIPTIONS.items())
    return (
        "<details id=\"howto\" class=\"card\">\n"
        "<summary><b>How to read this page</b> "
        "<span>statuses, ways, and numbers in plain English</span></summary>\n"
        "<div class=\"howto-cols\">\n"
        "<div><b>Pixels and rows.</b> Each column is one upstream GHC test; "
        "each row is one commit, oldest at the top. The top pinned row "
        "labelled <b>stock</b> is the stock-GHC baseline for the selected "
        "way: compare every row against it, not against zero. Greener "
        "means closer to stock parity. Hover any pixel or commit hash for "
        "that test's verdict trail and the run's OVERALL SUMMARY.</div>\n"
        "<div><b>What the colors mean.</b><ul>" + status_items + "</ul>"
        "<b>Composition-chart-only splits</b> (still red in the raster):"
        "<ul>" + fine_items + "</ul>"
        "<b>FAIL bucket codes</b> (every red pixel is one of these):"
        "<ul>" + fail_buckets + "</ul></div>\n"
        "<div><b>Ways (Target × Way).</b> The gate key never changes; only "
        "the label is honest:<ul>" + way_items + "</ul></div>\n"
        "<div><b>The numbers.</b><ul>"
        "<li><b>PASS 6,042 / 10,796 (56.0%)</b> — green pixels in the "
        "newest commit row of the current view (live: filtering or "
        "switching facet updates it).</li>"
        "<li><b>Stock parity 76.0% of 7,776</b> — newest-row green pixels "
        "as a share of the tests stock GHC itself passes. 100% means "
        "no stock-passing test regressed.</li>"
        "<li><b>+N / −N greening vs prior</b> — tests that turned green "
        "minus tests that stopped being green since the previous commit "
        "row. + means net progress.</li>"
        "<li><b>Open clusters</b> below group every non-green "
        "stock-passing test by directory, runner, and failure kind, so "
        "the causes are visible without opening JSON.</li>"
        "</ul></div>\n"
        "</div>\n</details>\n")


def _cluster_parity_line(facet):
    """One-line plain-English parity summary for a cluster-panel facet."""
    last = facet["runs"][-1]
    vs = last["vs_stock"]
    d = last.get("delta_vs_prev") or {}
    delta = ""
    if d:
        delta = (" (%s%d matched vs prior)"
                 % ("+" if d["matched_pass"] >= 0 else "",
                    d["matched_pass"]))
    return ("%s / %s: %d commits, stock parity %d/%d (%s of stock-passing), "
            "%d regressed%s"
            % (facet["target"], facet["way"], facet["commits"],
               vs["matched_pass"], vs["stock_pass"],
               "%.1f%%" % (100.0 * vs["matched_pass"] / vs["stock_pass"])
               if vs["stock_pass"] else "n/a",
               vs["regressed_fail"], delta))


def _cluster_badges_html(facets):
    """Per-facet parity summary badges (compact, scannable)."""
    badges = []
    for facet in facets:
        last = facet["runs"][-1]
        vs = last["vs_stock"]
        denom = vs["stock_pass"]
        pct = (100.0 * vs["matched_pass"] / denom) if denom else 0.0
        badges.append(
            "<span class=\"cbadge\" title=\"%s\">"
            "<b>%s / %s</b> %d/%d stock-passing (%.1f%%) · "
            "%d regressed</span>"
            % (html.escape(_cluster_parity_line(facet)),
               html.escape(str(facet["target"])),
               html.escape(str(facet["way"])),
               vs["matched_pass"], denom, pct, vs["regressed_fail"]))
    return ("<div class=\"cfacets\">%s</div>\n" % " ".join(badges)
            if badges else "")


# Canonical per-backend status-dot targets (Lane 55, Lane 75): every
# failing sample test chip in ``#clusterPanel`` and ``#crossFacetPanel``
# carries one 7px dot per backend in this fixed order.  The stock slot
# is canonical ``"stock"``; legacy ``"stock-ghc-oracle"`` runs resolve
# to it (see :data:`_BACKEND_DOT_ALIASES`).
BACKEND_DOT_TARGETS = ("stock", "jvm-temurin", "jvm-graal")

# Lane 67: legacy custom-runner matrix targets archived out of the live
# page (``docs/reports/testsuite-pixel-legacy-matrix.json``) and their
# canonical upstream ``runtests:*`` successors.  The live store carries
# only the canonical labels; the legacy labels stay resolvable so
# archived stores and synthetic fixtures keep rendering.
LEGACY_MATRIX_TARGETS = frozenset({"jvm-temurin", "jvm-graal"})
CANONICAL_JAR_TARGETS = frozenset({"temurin-jar", "graal-jar"})

# Slot -> canonical-jar alias for the backend dots: the ``jvm-temurin``
# slot is satisfied by ``temurin-jar`` runs (likewise graal) so the
# Stock - Temurin - Graal dots stay lit on canonical-only stores.
# The canonical alias wins when both exist, so legacy-only stores
# render exactly as before.
_BACKEND_DOT_ALIASES = {"jvm-temurin": "temurin-jar",
                        "jvm-graal": "graal-jar"}


def _is_legacy_matrix_run(run):
    """True for archived custom-runner matrix rows (Lane 67).

    A run is legacy when its ``run_id`` carries the ``matrix:`` prefix
    or its target is a legacy ``jvm-temurin`` / ``jvm-graal`` label.
    """
    return (str((run or {}).get("run_id", "")).startswith("matrix:")
            or (run or {}).get("target") in LEGACY_MATRIX_TARGETS)


def _active_runs(runs, include_legacy_matrix=False):
    """Runs visible on the page: legacy rows filtered next to canonical.

    With the default ``include_legacy_matrix=False``, legacy
    ``matrix:*`` / ``jvm-temurin`` / ``jvm-graal`` rows are excluded
    whenever canonical ``temurin-jar`` / ``graal-jar`` runs exist, so a
    stray legacy row can never shadow the genuine upstream
    ``runtests:*`` facets.  Stores with no canonical jar runs (legacy
    archives, synthetic fixtures) pass through untouched, and
    ``include_legacy_matrix=True`` opts back into the full store.
    """
    runs = list(runs or [])
    if include_legacy_matrix:
        return runs
    targets = {r.get("target") for r in runs if isinstance(r, dict)}
    if targets & CANONICAL_JAR_TARGETS:
        return [r for r in runs if not _is_legacy_matrix_run(r)]
    return runs


def _backend_dot_class(status):
    """CSS suffix for one backend status dot (Lane 55 color key).

    ``PASS`` is crisp green, ``UNEXPECTED_PASS`` turquoise/cyan,
    ``EXPECTED_BROKEN`` muted slate, ``FAIL:COMPILE`` /
    ``FAIL:COMPILE_TIMEOUT`` amber, any other ``FAIL`` reddish,
    ``BLOCKED`` violet; ``SKIPPED`` / ``NOT_RUN`` / absent / unknown
    render the subtle hollow ring so corrupt inputs fail closed
    without crashing the page.
    """
    if status == "PASS":
        return "pass"
    if status == "UNEXPECTED_PASS":
        return "upass"
    if status == "EXPECTED_BROKEN":
        return "xbrok"
    if status in ("FAIL:COMPILE", "FAIL:COMPILE_TIMEOUT"):
        return "compile"
    if isinstance(status, str):
        head = status.partition(":")[0]
        if head == "FAIL" or status == "FAIL":
            return "fail"
        if head == "BLOCKED" or status == "BLOCKED":
            return "blocked"
    return "na"


def _latest_runs_by_target(runs_data, way_group):
    """Latest chronological run per canonical backend in one way group.

    Returns ``{slot: run}`` for the :data:`BACKEND_DOT_TARGETS` slots
    present in *way_group* (compared by :func:`way_group_key`).
    Lane 67: a ``jvm-temurin`` / ``jvm-graal`` slot is also satisfied
    by its canonical ``temurin-jar`` / ``graal-jar`` alias
    (:data:`_BACKEND_DOT_ALIASES`), so canonical-only stores keep lit
    dots; the canonical alias wins when both exist, while legacy-only
    stores render exactly as before.  Lane 75: the ``stock`` slot is
    likewise satisfied by legacy ``"stock-ghc-oracle"`` runs, with the
    canonical ``"stock"`` run winning when both exist.  Backends with
    no run there are simply absent so their dots render the hollow ring.
    """
    aliased = {}
    for run in (runs_data or {}).get("runs", []):
        if way_group_key(run.get("way")) != way_group:
            continue
        target = run.get("target")
        if target == "stock":
            slot, canon = "stock", True
        elif target == "stock-ghc-oracle":
            slot, canon = "stock", False
        elif target in BACKEND_DOT_TARGETS:
            slot, canon = target, False
        else:
            slot = next((s for s, a in _BACKEND_DOT_ALIASES.items()
                         if a == target), None)
            if slot is None:
                continue
            canon = True
        key = (run.get("timestamp", ""), run.get("commit", ""),
               run.get("run_id", ""))
        prev = aliased.get(slot)
        if prev is None or (canon, key) > (prev[0], prev[1]):
            aliased[slot] = (canon, key, run)
    return {slot: entry[2] for slot, entry in aliased.items()}


def _test_backend_dots_html(test_id, way_group, latest_by_target):
    """Three ordered backend status dots for one sample test chip.

    Looks up *test_id*'s latest outcome in *way_group* across the
    canonical backends in fixed order (stock, temurin, graal) from
    *latest_by_target* (as built by :func:`_latest_runs_by_target`:
    ``{slot: run}``).  Renders ``<span class="bdots">`` holding one
    7px ``<span class="bdot bdot-<status>" title="<run target>:
    <STATUS>">`` per backend; the title names the actual resolving
    run's target (``temurin-jar`` on canonical stores,
    ``jvm-temurin`` on legacy ones) and falls back to the slot label
    only when no run resolves.  Missing backends or missing outcomes
    render the hollow ring (``bdot-na``, ``N/A``) without crashing.
    """
    dots = []
    for slot in BACKEND_DOT_TARGETS:
        run = (latest_by_target or {}).get(slot)
        status = None
        if run is not None:
            status = (run.get("outcomes") or {}).get(test_id)
        label = status if status is not None else "N/A"
        title_target = (run.get("target") if run is not None else slot)
        dots.append(
            '<span class="bdot bdot-%s" title="%s: %s"></span>'
            % (_backend_dot_class(status),
               html.escape(str(title_target), quote=True),
               html.escape(str(label), quote=True)))
    return '<span class="bdots">%s</span>' % "".join(dots)


def _test_chip_html(test_id, way_group=None, latest_by_target=None):
    """Monospace sample-test chip, with backend dots when data is given.

    With *way_group* / *latest_by_target* (from
    :func:`_latest_runs_by_target`) the chip is ``<span
    class="tchip"><code>...</code><span class="bdots">...</span></span>``;
    without run data it stays the plain ``<code class="tchip">``
    so older callers keep rendering.
    """
    if way_group is None or latest_by_target is None:
        return '<code class="tchip">%s</code>' % html.escape(test_id)
    return ('<span class="tchip"><code>%s</code>%s</span>'
            % (html.escape(test_id),
               _test_backend_dots_html(test_id, way_group,
                                       latest_by_target)))


def _backend_dots_legend_html():
    """Compact color-key line shared by both differential panels."""
    return (
        "<p class=\"hint bdot-legend\">Dots per test "
        "(left \u2192 right): Stock \u00b7 Temurin \u00b7 Graal \u2014 "
        "<span class=\"bdot bdot-pass\"></span> green PASS \u00b7 "
        "<span class=\"bdot bdot-upass\"></span> cyan UNEXP_PASS \u00b7 "
        "<span class=\"bdot bdot-compile\"></span> amber COMPILE/TIMEOUT "
        "\u00b7 <span class=\"bdot bdot-fail\"></span> red FAIL \u00b7 "
        "<span class=\"bdot bdot-blocked\"></span> purple BLOCKED \u00b7 "
        "<span class=\"bdot bdot-na\"></span> ring SKIP/N/A</p>\n")


def cluster_panel_html(report, max_clusters=12, max_members=12,
                       runs_data=None):
    """Static collapsible open-cluster root-cause summary.

    Powered by :func:`analyze_pixel_clusters.analyze` (passed in as
    *report* by ``cmd_render_html``): per-facet parity badges plus the
    top open clusters ordered by open count as a compact table
    (directory, status pill, test count with proportional inline bar,
    sample tests as monospace chips, up to *max_members* per cluster).
    Rendered open (``<details open>``) so the causes are scannable
    without a click, collapsible for a compact page.  Exactly one
    ``<details id="clusterPanel">`` per page.

    When *runs_data* is given, every sample test chip carries three
    ordered per-backend status dots (stock, temurin, graal) looked up
    in the cluster's own way group, with the color key legend at the
    top of the panel.
    """
    facets = report.get("parity", [])
    clusters = [c for c in report.get("clusters", [])
                if c.get("status") == "open"]
    closed_n = sum(1 for c in report.get("clusters", [])
                   if c.get("status") != "open")
    meta = report.get("meta", {})
    stock_run = meta.get("stock_run_id", "unknown stock baseline")
    head = ("<details id=\"clusterPanel\" class=\"card\" open>\n"
            "<summary><b>Open Cluster Root-Cause Summary</b> "
            "<span>%d open cluster%s%s vs stock `%s`"
            " — why the non-green pixels exist</span></summary>\n"
            % (len(clusters), "" if len(clusters) == 1 else "s",
               (" (%d closed)" % closed_n) if closed_n else "",
               html.escape(str(stock_run))))
    body = _cluster_badges_html(facets)
    by_group = {}
    if runs_data is not None:
        body += _backend_dots_legend_html()
    if not clusters:
        body += ("<p class=\"cluster-empty\">No open stock-PASS "
                 "regressions: every test stock GHC passes also passes "
                 "here (or is blocked/skipped, never red).</p>\n")
    else:
        shown = clusters[:max_clusters]
        peak = max(1, max(c["open_count"] for c in shown))
        body += ("<table class=\"ctable\">\n<thead><tr>"
                 "<th>Directory</th><th>Status</th><th>Tests</th>"
                 "<th>Sample Tests</th></tr></thead>\n<tbody>\n")
        for cl in shown:
            members = cl.get("open_members", [])[:max_members]
            more = cl["open_count"] - len(members)
            group = way_group_key(cl.get("way", "normal"))
            if runs_data is not None and group not in by_group:
                by_group[group] = _latest_runs_by_target(runs_data,
                                                         group)
            latest = by_group.get(group) if runs_data is not None else None
            chips = " ".join(
                _test_chip_html(m, group, latest)
                if runs_data is not None
                else _test_chip_html(m)
                for m in members)
            if more > 0:
                chips += " <span class=\"tmore\">+%d more</span>" % more
            bar = max(2, round(100 * cl["open_count"] / peak))
            body += (
                "<tr><td><b>%s</b><br>"
                "<span class=\"csub\">%s · %s</span></td>"
                "<td><span class=\"cpill cp-open\">open</span></td>"
                "<td><b>%d</b> open / %d total"
                "<span class=\"cbar\"><i style=\"width:%d%%\"></i></span>"
                "</td><td>%s</td></tr>\n"
                % (html.escape(cl["suite_top"]),
                   html.escape(cl["runner"]),
                   html.escape(cl["transition"]),
                   cl["open_count"], cl["count"], bar, chips))
        body += "</tbody>\n</table>\n"
        if len(clusters) > len(shown):
            body += ("<p class=\"hint\">+%d further clusters in "
                     "testsuite-pixel-normal.json.</p>\n"
                     % (len(clusters) - len(shown)))
    body += ("<p class=\"hint\">Full machine-readable data: "
             "testsuite-pixel-normal.json · analyzer: "
             "scripts/analyze_pixel_clusters.py</p>\n")
    return head + body + "</details>\n"


def cluster_unavailable_html(reason):
    """Refusal notice rendered when no cluster report was supplied.

    Fail-closed presentation: the panel never fabricates clusters from
    the viewer payload -- it says exactly why analysis is missing.
    Exactly one ``<details id="clusterPanel">`` per page, same as
    :func:`cluster_panel_html`.
    """
    return (
        "<details id=\"clusterPanel\" class=\"card\">\n"
        "<summary><b>Open Cluster Root-Cause Summary</b> "
        "<span>cluster analysis unavailable</span></summary>\n"
        "<p class=\"cluster-empty\">No cluster analysis was computed for "
        "this rendering (%s). Re-render via "
        "<code>render-html</code> so <code>analyze_pixel_clusters."
        "analyze(...)</code> runs against the run store.</p>\n"
        "</details>\n" % html.escape(reason))


# Canonical cross-facet pairs for the viewer drilldown: the pure -O2
# optimization/lowering regression pair plus the VM/JIT divergence pair.
# ``render-html`` computes the subset whose facets both exist in the run
# store; explicitly requested pairs that are missing fail closed instead.
# Lane 67: the live page carries only genuine upstream ``runtests:*``
# runs, so the canonical pair is the jar VM/JIT divergence
# (``temurin-jar`` vs ``graal-jar``).  The retired custom-runner
# ``jvm-temurin`` / ``jvm-graal`` pairs stay resolvable through
# ``analyze_pixel_clusters`` defaults for archived legacy stores.
CANONICAL_CROSS_SPECS = (
    "temurin-jar/normal=graal-jar/normal",
)


def _store_facets(runs_data):
    """Sorted ``(target, way)`` facets present in a run store."""
    return sorted({(r.get("target"), r.get("way"))
                   for r in runs_data.get("runs", [])})


def auto_cross_specs(runs_data, candidates=CANONICAL_CROSS_SPECS):
    """Split *candidates* into ``(present, skipped)`` spec lists.

    A candidate is present only when both facets hold at least one run
    in *runs_data*; skipped specs are reported, never computed, so the
    default rendering degrades cleanly on stores without a
    ``jvm-graal`` facet while explicit requests still fail closed.
    """
    have = set(_store_facets(runs_data))
    present, skipped = [], []
    for spec in candidates:
        try:
            from analyze_pixel_clusters import parse_compare_spec
            pair = parse_compare_spec(spec)
        except ValueError:
            skipped.append(spec)
            continue
        if pair[0] in have and pair[1] in have:
            present.append(spec)
        else:
            skipped.append(spec)
    return present, skipped


def cross_facet_panel_html(cross_facets, unavailable_reason=None,
                           skipped=(), max_members=8, max_transitions=6,
                           runs_data=None):
    """Static cross-facet differential-matrix drilldown panel.

    *cross_facets* is the ``cross_facets`` list of an
    :func:`analyze_pixel_clusters.analyze` report (or ``None`` when no
    comparison was computed, rendering an explicit unavailable notice
    naming *unavailable_reason* instead of fabricating content).
    Each comparison lists PASS(base)->FAIL*(other) regressions (the -O2
    lowering signal), the reverse fixes, the top status transitions, and
    up to *max_members* example test IDs per direction.  Exactly one
    ``<details id="crossFacetPanel">`` per page.

    When *runs_data* is given, every divergence sample chip carries
    three ordered per-backend status dots (stock, temurin, graal)
    looked up in the comparison base facet's way group, with the
    color key legend at the top of the panel.
    """
    if cross_facets is None:
        return (
            "<details id=\"crossFacetPanel\" class=\"card\">\n"
            "<summary><b>Cross-Facet Differential Matrix</b> "
            "<span>comparison unavailable</span></summary>\n"
            "<p class=\"cluster-empty\">No cross-facet comparison was "
            "computed for this rendering (%s). Re-render via "
            "<code>render-html --compare-facets "
            "BASE=OTHER</code>.</p>\n"
            "</details>\n" % html.escape(unavailable_reason or
                                        "no cross-facet comparison computed"))
    head = ("<details id=\"crossFacetPanel\" class=\"card\" open>\n"
            "<summary><b>Cross-Facet Differential Matrix</b> "
            "<span>%d comparison%s — PASS(base) vs FAIL*(other) "
            "regressions and VM/JIT divergences</span></summary>\n"
            % (len(cross_facets),
               "" if len(cross_facets) == 1 else "s"))
    body = ""
    by_group = {}
    if runs_data is not None:
        body += _backend_dots_legend_html()
    if skipped:
        body += ("<p class=\"hint\">Not in this store, skipped: %s.</p>\n"
                 % html.escape(", ".join(skipped)))
    if not cross_facets:
        body += ("<p class=\"cluster-empty\">Both facets agree on every "
                 "compared test, or no comparison was requested.</p>\n")
    for comp in cross_facets:
        counts = comp["counts"]
        body += ("<div class=\"xcard\">\n<div class=\"xhead\">"
                 "<b>%s</b><br>"
                 "<span class=\"xsub\">base <code>%s</code> vs other "
                 "<code>%s</code></span></div>\n"
                 "<div class=\"xkis\">"
                 "<span class=\"xkpi xk-reg\" title=\"Tests passing on the "
                 "base facet but failing on the other\">"
                 "PASS &#8594; FAIL <b>%d</b></span> "
                 "<span class=\"xkpi xk-fix\" title=\"Tests failing on the "
                 "base facet but passing on the other\">"
                 "FAIL &#8594; PASS <b>%d</b></span> "
                 "<span class=\"xkpi\" title=\"Compared tests whose status "
                 "differs between the facets\">diverged <b>%d</b> / %d"
                 "</span></div>\n"
                 % (html.escape(comp["label"]),
                    html.escape(comp["base"]["run_id"]),
                    html.escape(comp["other"]["run_id"]),
                    counts["pass_to_fail"], counts["fail_to_pass"],
                    counts["diverged"], counts["compared"]))
        if comp["transitions"]:
            trans = ", ".join(
                "%s&#8594;%s (%d)" % (html.escape(str(tr["from"])),
                                      html.escape(str(tr["to"])),
                                      tr["count"])
                for tr in comp["transitions"][:max_transitions])
            body += ("<div class=\"xtrans\" title=\"Top status transitions "
                     "between the facets\">%s</div>\n" % trans)
        diverged = sorted(comp.get("diverged", []))
        if diverged:
            group = way_group_key((comp.get("base") or {}).get("way",
                                                               "normal"))
            if runs_data is not None and group not in by_group:
                by_group[group] = _latest_runs_by_target(runs_data,
                                                         group)
            latest = by_group.get(group) if runs_data is not None else None
            by_dir = {}
            for tid in diverged:
                by_dir.setdefault(_dir_top(tid), []).append(tid)
            top_dirs = sorted(by_dir.items(),
                              key=lambda kv: (-len(kv[1]), kv[0])
                              )[:12]
            body += ("<table class=\"xtable\">\n<thead><tr>"
                     "<th>Directory</th><th>Count</th>"
                     "<th>Sample Tests</th></tr></thead>\n<tbody>\n")
            for dname, tids in top_dirs:
                shown = sorted(tids)[:max_members]
                chips = " ".join(
                    _test_chip_html(t, group, latest)
                    if runs_data is not None
                    else _test_chip_html(t)
                    for t in shown)
                if len(tids) > len(shown):
                    chips += (" <span class=\"tmore\">+%d more</span>"
                              % (len(tids) - len(shown)))
                body += ("<tr><td><b>%s</b></td><td><b>%d</b></td>"
                         "<td>%s</td></tr>\n"
                         % (html.escape(dname), len(tids), chips))
            body += "</tbody>\n</table>\n"
            if len(by_dir) > len(top_dirs):
                body += ("<p class=\"hint\">+%d further directories with "
                         "divergences.</p>\n"
                         % (len(by_dir) - len(top_dirs)))
        if not comp["diverged"]:
            body += ("<p class=\"cluster-empty\">No divergences: facets "
                     "agree on every compared test.</p>\n")
        body += "</div>\n"
    body += ("<p class=\"hint\">Full machine-readable data: "
             "analyzer <code>--json</code> report "
             "<code>cross_facets</code> · analyzer: "
             "scripts/analyze_pixel_clusters.py</p>\n")
    return head + body + "</details>\n"


# Canonical unified-matrix way groups (Lane 50): the optimized batch
# way renders as one ``opt`` group matching the ``opt``/``optasm`` (and
# legacy ``O1``) gate keys; every other present way follows ``O2`` in
# sorted order so no run is ever dropped from the page.
WAY_GROUP_ORDER = ("normal", "opt", "O2")

WAY_GROUP_FLAGS = {
    "normal": "Default flags (no -O; optLevel = 0 unless overridden by .T extra_hc_opts)",
    "opt": "stock: -O -fasm (NCG; vs optllvm: -O -fllvm) | jvm: -O1",
    "O2": "-O2",
}

# Short flag chips shown inline in the unified-matrix way headers
# (``Normal · -O0``), matching the canonical viewer ``wayGroupTitle``
# strings.  Unknown way groups render their bare title with no suffix.
WAY_GROUP_SHORT_FLAGS = {
    "normal": "-O0",
    "opt": "-O1",
    "O2": "-O2",
}


def way_group_key(way) -> str:
    """Map a ``.T`` gate-key way to its unified-matrix group key."""
    if way == "normal":
        return "normal"
    if way in ("opt", "optasm", "O1"):
        return "opt"
    if way == "O2":
        return "O2"
    return str(way)


def way_group_title(key) -> str:
    """Clean way-card header text (exact compiler flags live on hover)."""
    if key == "normal":
        return "Normal"
    if key == "opt":
        return "Opt / Optasm"
    if key == "O2":
        return "O2"
    return str(key)


# Compact directory-band labels for the shared X-axis ruler pinned at the
# top of each way card.  Keys are catalog band ``order`` values; unknown
# bands fall back to their raw catalog id.
_BAND_SHORT = {
    1: "parser", 2: "rename", 3: "typecheck", 4: "types",
    5: "data", 6: "deriving", 7: "desugar", 8: "simplCore",
    9: "codeGen", 10: "codegen", 11: "numeric", 12: "rts",
    13: "concurrent", 14: "ffi", 15: "th", 16: "driver",
}


def _band_short(order, bid):
    """Compact ruler label for one catalog band."""
    try:
        return _BAND_SHORT.get(int(order), str(bid))
    except (TypeError, ValueError):
        return str(bid)


def _dir_top(tid):
    """Top directory component of a test id (``suite:rest`` -> ``suite``)."""
    suite = str(tid).partition(":")[0]
    return suite.split("/")[0] if suite else "(unknown)"


# Canonical target order (Lane 61): the Stock oracle first, then the
# stock-stable baseline, any ``ghc-ng-*`` compiler, the temurin family,
# the graal family, and finally any other target alphabetically.  Both
# the server renderer (:func:`unified_way_groups`,
# :func:`conformance_targets`) and the viewer (``uTargetRank``) share
# this order so Stock, Stock-Stable, Temurin and Graal blocks always
# read top to bottom.
_TARGET_GROUP_RANK = {"stock": 0, "stock-stable": 1, "ghc-ng": 2,
                      "temurin": 3, "graal": 4}


def canonical_target_group(target) -> str:
    """Canonical display group of a matrix target label.

    ``stock``/``stock-ghc-oracle`` share the ``"stock"`` group;
    ``stock-stable-ghc`` is ``"stock-stable"``; ``ghc-ng-*`` compilers
    are ``"ghc-ng"``; anything mentioning ``temurin``/``graal`` falls
    into that family group; every other label (including ``""``) is
    its own ``"other:<label>"`` group so distinct unknown targets stay
    visually separated and sort deterministically.
    """
    text = str(target or "")
    low = text.lower()
    if low in ("stock", "stock-ghc-oracle") or low.startswith("stock-ghc-"):
        return "stock"
    if low == "stock-stable-ghc" or low.startswith("stock-stable"):
        return "stock-stable"
    if low.startswith("ghc-ng"):
        return "ghc-ng"
    if "temurin" in low:
        return "temurin"
    if "graal" in low:
        return "graal"
    return "other:" + text


def canonical_target_rank(target):
    """``(group_rank, target)`` sort key for a matrix target label.

    Canonical groups first (stock, stock-stable, ghc-ng, temurin,
    graal), then any other label alphabetically; unknown labels
    (including ``""``) sort deterministically after ``graal``.
    """
    group = canonical_target_group(target)
    if group in _TARGET_GROUP_RANK:
        return (_TARGET_GROUP_RANK[group], str(target or ""))
    return (len(_TARGET_GROUP_RANK), str(target or ""))


def unified_way_groups(runs_data):
    """Group run-store rows for the unified all-ways matrix.

    Returns a list of ``(group_key, rows)`` in canonical order
    (``normal``, ``opt``, ``O2``, then any other present way sorted).
    Within each group, rows follow :func:`canonical_target_rank`
    (stock oracle, stock-stable, ghc-ng, temurin, graal, then other
    targets alphabetically; chronological inside each target) so
    progression reads top to bottom.
    """
    buckets = {}
    for run in runs_data.get("runs", []):
        buckets.setdefault(way_group_key(run.get("way")), []).append(run)

    ordered = []
    for key in list(WAY_GROUP_ORDER) + sorted(
            k for k in buckets if k not in WAY_GROUP_ORDER):
        rows = buckets.get(key, [])
        if not rows:
            continue
        rows = sorted(rows, key=lambda r: (
            canonical_target_rank(r.get("target", "")),
            r.get("timestamp", ""), r.get("commit", ""),
            r.get("run_id", "")))
        ordered.append((key, rows))
    return ordered


def unified_group_stock(rows):
    """Latest canonical-stock row of a way group, or ``None``."""
    stock = [r for r in rows
             if canonical_target_group(r.get("target")) == "stock"]
    if not stock:
        return None
    return sorted(stock, key=lambda r: (
        r.get("timestamp", ""), r.get("commit", ""),
        r.get("run_id", "")))[-1]


def unified_row_stat(catalog, run, prev_run=None, stock_row=None):
    """``(pass_count, delta_vs_prev, parity_pct_or_None, parity_denom)``.

    Counts are coarse statuses over every catalog column (missing
    outcomes mirror :func:`facet_matrix`: way-excluded tests count as
    SKIPPED, everything else as NOT_RUN).  *delta_vs_prev* is the net
    PASS-count delta vs the previous row of the same
    ``(target, way)`` (``None`` for the first row).  Parity is the
    share of the way group's stock-passing columns this row also
    passes (``None`` when the group has no stock baseline yet).
    """
    matrix = facet_matrix(catalog, [run])
    row = matrix[0] if matrix else []
    passed = sum(1 for s in row if s == "PASS")
    delta = None
    if prev_run is not None:
        prev = facet_matrix(catalog, [prev_run])
        prev_passed = sum(1 for s in prev[0] if s == "PASS") if prev else 0
        delta = passed - prev_passed
    parity_pct, parity_denom = None, 0
    if stock_row is not None:
        base = facet_matrix(catalog, [stock_row])
        stock_pass = {i for i, s in enumerate(base[0]) if s == "PASS"} \
            if base else set()
        parity_denom = len(stock_pass)
        if parity_denom:
            hit = sum(1 for i in stock_pass if row[i] == "PASS")
            parity_pct = 100.0 * hit / parity_denom
    return passed, delta, parity_pct, parity_denom


def _target_pill_class(target):
    """Short pill class/text bucket for a run target."""
    text = str(target or "")
    low = text.lower()
    if low in ("stock", "stock-ghc-oracle") or low.startswith("stock-ghc-"):
        return ("stock", "stock")
    if "stock" in low and "stable" in low:
        return ("stock", "stock-stable")
    if "temurin" in low:
        return ("temurin", "temurin")
    if "graal" in low:
        return ("graal", "graal")
    return ("other", text)


def _unified_row_label_html(catalog, run, prev_run, stock_row):
    """Sticky left label cell (``<th>``) of one unified-matrix table row.

    Keeps the ``urowlabel`` hook plus target/way, short SHA, PASS count,
    longitudinal delta and stock parity, and the uniform hover payload
    (``title`` + hidden ``.usummary`` holding
    :func:`format_uniform_summary_text`: the ONE canonical
    ``SUMMARY`` block for every target, with the raw upstream text
    appended after a ``--- Raw runtests.py ---`` tail when present).
    The cell pins via ``.u-sticky`` while the strip scrolls.
    """
    passed, delta, parity_pct, parity_denom = unified_row_stat(
        catalog, run, prev_run, stock_row)
    total = len(catalog.get("tests", []))
    tally, _rec = _canonical_summary_tally(run)
    # Note [Executed denominator counts each test once]
    # ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # ``tally["fail"]`` already includes the ``compile_fail`` and
    # ``timeouts`` splits (see ``_tally_summary_counts``), so adding
    # those splits again would double-count compile failures and
    # timeouts and understate the hover ``% run``.
    # See Note [Executed denominator counts each test once].
    executed = (tally["passed"] + tally["xpass"] + tally["xfail"]
                + tally["fail"] + tally["blocked"])
    exec_pct = (100.0 * passed / executed) if executed else 0.0
    all_pct = (100.0 * passed / total) if total else 0.0
    if executed and executed < total:
        metrics_txt = "PASS %d (%.1f%% run · %.1f%% all)" % (
            passed, exec_pct, all_pct)
    else:
        metrics_txt = "PASS %d (%.1f%%)" % (passed, all_pct)
    bits = [metrics_txt]
    if parity_pct is not None:
        bits.append("%.1f%% of stock" % parity_pct)
    if delta is not None:
        bits.append("%s%d vs prior" % ("+" if delta >= 0 else "", delta))
    else:
        bits.append("first row")
    # Uniform hover summary: the ONE canonical SUMMARY block from this
    # run's exact outcome counts (raw upstream text appended after the
    # --- Raw runtests.py --- tail), so every target (stock / temurin
    # / graal) hovers the same SUMMARY shape.
    summary = format_uniform_summary_text(run)
    pill_cls, pill_text = _target_pill_class(run.get("target", ""))
    delta_cls = ""
    if delta is not None:
        delta_cls = " up" if delta >= 0 else " down"
    parity_txt = ("%.1f%% of stock" % parity_pct
                  if parity_pct is not None else "no stock baseline")
    return (
        "<th class=\"u-sticky urowlabel\" scope=\"row\" "
        "data-commit=\"%s\" data-target=\"%s\" "
        "data-way=\"%s\" data-run=\"%s\" title=\"%s\">"
        "<span class=\"utarget ut-%s\">%s</span> "
        "<span class=\"uhash\">%s</span> "
        "<span class=\"umetrics\">%s</span> "
        "<span class=\"udelta%s\">%s</span> "
        "<span class=\"uparity\">%s</span>"
        "<span class=\"usummary\" hidden>%s</span>"
        "</th>"
        % (html.escape(run.get("commit", ""), quote=True),
           html.escape(run.get("target", ""), quote=True),
           html.escape(run.get("way", ""), quote=True),
           html.escape(run.get("run_id", ""), quote=True),
           html.escape("%s | %s" % (
               _short_hash(run.get("commit", "")), " · ".join(bits)),
               quote=True),
           html.escape(pill_cls, quote=True),
           html.escape(pill_text),
           html.escape(_short_hash(run.get("commit", ""))),
           html.escape(metrics_txt), delta_cls,
           html.escape("%s%d vs prior" % ("+" if (delta or 0) >= 0 else "",
                                           delta) if delta is not None
                       else "first row"),
           html.escape(parity_txt),
           html.escape(summary)))


def _unified_ruler_bands_html(catalog):
    """Proportional directory-band spans for the shared table-head ruler."""
    sizes = band_sizes(catalog)
    spans = []
    for order, bid, count in sizes:
        label = _band_short(order, bid)
        spans.append(
            "<span class=\"useg\" style=\"flex:%d 1 0\" title=\"%s: %d tests\">"
            "%s</span>" % (max(1, count), html.escape("%s" % bid),
                            count, html.escape(label)))
    return "".join(spans)


def _unified_way_head_html(key, pill_text):
    """Clean way header row: sticky left way title + parity pill.

    The title carries the short flag chip for known groups (``Normal
    · -O0``, see ``WAY_GROUP_SHORT_FLAGS``); unknown groups render
    their bare title with no fabricated suffix.  Semantic ``<tr
    class="uway-row">`` whose emphasis comes from CSS, never from
    literal ``===``/``---`` runs.  The right strip cell is an empty
    filler so the header spans the same two columns as every run row
    and scrolls with them.
    """
    flag_tip = WAY_GROUP_FLAGS.get(key, "")
    title = way_group_title(key)
    short = WAY_GROUP_SHORT_FLAGS.get(key)
    if short:
        title = "%s \u00b7 %s" % (title, short)
    return (
        "<tr class=\"uway-row\" data-waygroup=\"%s\">"
        "<th class=\"u-sticky uway-head\" scope=\"row\" title=\"%s\">"
        "<span class=\"wayname\">%s</span>"
        "<span class=\"uhost\" title=\"Current runs execute on aarch64-darwin; x86_64-linux matrix planned\">aarch64-darwin</span>"
        "<span class=\"upill\">%s</span></th>"
        "<td class=\"u-strip uway-fill\" aria-hidden=\"true\"></td></tr>"
        % (html.escape(key, quote=True),
           html.escape(flag_tip, quote=True),
           html.escape(title),
           html.escape(pill_text)))


def _unified_stock_missing_html(sample_way):
    """Clean muted placeholder row when a way has no stock baseline yet."""
    return (
        "<tr class=\"urow ustock-missing\" data-stock=\"missing\">"
        "<th class=\"u-sticky urowlabel\">"
        "<span class=\"utarget ut-none\">stock / %s</span> "
        "<span class=\"umuted\">not yet ingested \u2014 "
        "awaiting stock baseline</span></th>"
        "<td class=\"u-strip\"><div class=\"uawait\" "
        "title=\"No stock run ingested for this way yet\">"
        "awaiting stock baseline</div></td></tr>"
        % html.escape(str(sample_way)))


def _unified_row_html(catalog, run, prev_run, stock_row, key, ncols,
                      extra_cls=""):
    """One table row: sticky label cell + its own 1px-tall canvas.

    *extra_cls* tints the stock reference rows (``is-stock``) and marks
    the first JVM row below the stock block (``u-stock-divide``), whose
    ``1px dashed var(--border-strong)`` top border is the stock/JVM
    separator.  The canvas paints exactly one pixel per test with
    smoothing disabled (``height="1"`` + pixelated rendering + zero
    vertical blending), so bars can never misalign by one row.
    """
    width = max(1, ncols)
    return (
        "<tr class=\"urow%s\" data-run=\"%s\">%s"
        "<td class=\"u-strip\">"
        "<canvas class=\"ucanvas ucanvas1\" height=\"1\" width=\"%d\" "
        "data-run=\"%s\" data-waygroup=\"%s\"></canvas>"
        "</td></tr>"
        % (extra_cls,
           html.escape(run.get("run_id", ""), quote=True),
           _unified_row_label_html(catalog, run, prev_run, stock_row),
           width,
           html.escape(run.get("run_id", ""), quote=True),
           html.escape(key, quote=True)))


# Canonical top-level conformance rows (Lanes 53/61/75): stock oracle
# (canonical ``"stock"``), stock-stable, ghc-ng, temurin, graal, then any
# other present target alphabetically (see :func:`canonical_target_rank`)
# so no ingested run is ever dropped from the card.
CONFORMANCE_TARGET_ORDER = ("stock", "stock-stable-ghc",
                            "jvm-temurin", "jvm-graal")


def conformance_targets(runs_data):
    """Canonical card row order: stock, stock-stable, ghc-ng, temurin,
    graal, then any other present target alphabetically (unknown
    labels, including ``""``, sort deterministically after graal).

    Either stock-oracle label (canonical ``"stock"`` or legacy
    ``"stock-ghc-oracle"``) collapses to the single canonical ``"stock"``
    row so the card never shows a split stock row.
    """
    present = {canonical_matrix_target(r.get("target", ""))
               for r in runs_data.get("runs", [])}
    return sorted(present, key=canonical_target_rank)


def _conformance_group_rows(runs_data, target, group_key):
    """Oldest-first runs of one ``(target, way-group)`` card cell.

    The canonical ``"stock"`` cell also serves legacy
    ``"stock-ghc-oracle"`` runs so synthetic fixtures and archived
    stores keep resolving to the same cell.
    """
    rows = [r for r in runs_data.get("runs", [])
            if canonical_matrix_target(r.get("target", "")) == target
            and way_group_key(r.get("way")) == group_key]
    rows.sort(key=lambda r: (r.get("timestamp", ""), r.get("commit", ""),
                             r.get("run_id", "")))
    return rows


def _coarse_counts(catalog, run):
    """Coarse-bucket counts of one run over every catalog column.

    Missing outcomes mirror :func:`facet_matrix` (way-excluded tests
    count as SKIPPED, everything else as NOT_RUN); genuinely unknown
    statuses raise ``ValueError`` via :func:`canonical_status`.
    """
    matrix = facet_matrix(catalog, [run])
    counts = {s: 0 for s in STATUSES}
    for status in matrix[0] if matrix else []:
        counts[canonical_status(status)] += 1
    return counts


def _conformance_tint(pct):
    """Soft semantic tint class for a card percentage (or unrun)."""
    if pct is None:
        return "c-unrun"
    if pct >= 95.0:
        return "c-excellent"
    if pct >= 80.0:
        return "c-good"
    if pct >= 60.0:
        return "c-fair"
    return "c-poor"


def conformance_cell_stat(catalog, runs_data, target, group_key):
    """Display stat for one ``(target, way-group)`` conformance cell.

    Every executed cell in the Conformance Matrix uses the **same fixed
    catalog denominator** (``len(catalog["tests"])``) across all rows
    and columns so every column is directly apples-to-apples and
    ``0.0 <= pct <= 100.0`` is mathematically guaranteed (never > 100%).

    Returns a dict with ``kind`` of ``"unrun"`` (no run ingested yet,
    or a degenerate zero-executed run -- both render ``--``) or
    ``"catalog"`` (``passed / catalog_total`` with ``executed`` kept
    for hover detail), ``pct``, ``passed``, ``denom``, ``executed``,
    and ``delta`` (longitudinal PASS delta vs the prior run of the
    same ``(target, way-group)``).
    """
    rows = _conformance_group_rows(runs_data, target, group_key)
    if not rows:
        return {"kind": "unrun", "pct": None, "passed": 0, "denom": 0,
                "executed": 0, "delta": None}
    latest = rows[-1]
    counts = _coarse_counts(catalog, latest)
    passed = counts["PASS"]
    executed = (counts["PASS"] + counts["UNEXPECTED_PASS"]
                + counts["FAIL"] + counts["BLOCKED"])
    catalog_total = len(catalog.get("tests", []))
    prev = rows[-2] if len(rows) > 1 else None
    delta = None
    if prev is not None:
        delta = passed - _coarse_counts(catalog, prev)["PASS"]
    if not executed or not catalog_total:
        return {"kind": "unrun", "pct": None, "passed": 0, "denom": 0,
                "executed": 0, "delta": delta}
    pct = 100.0 * passed / catalog_total
    return {"kind": "catalog", "pct": pct, "passed": passed,
            "denom": catalog_total, "executed": executed, "delta": delta}


def _conformance_cell_html(stat, target, group_key):
    """One card ``<td>``: headline pct, exact counts, delta or ``--``."""
    kind = stat["kind"]
    if kind == "unrun" or stat["pct"] is None:
        return ("<td class=\"c-unrun\"><span class=\"cempty\" "
                "title=\"not yet run\">\u2014</span></td>")
    tint = _conformance_tint(stat["pct"])
    delta_txt = ""
    if stat["delta"] is not None:
        delta_txt = ("<span class=\"cdelta\">%s%d vs prior</span>"
                     % ("+" if stat["delta"] >= 0 else "",
                        stat["delta"]))
    sub = "%s / %s" % ("{:,}".format(stat["passed"]),
                       "{:,}".format(stat["denom"]))
    executed = stat.get("executed", 0)
    exec_pct = (100.0 * stat["passed"] / executed) if executed else 0.0
    tip = ("%s / %s: %s / %s catalog tests (%.1f%%); "
           "own executed: %s / %s (%.1f%%)"
           % (target, group_key,
              "{:,}".format(stat["passed"]), "{:,}".format(stat["denom"]),
              stat["pct"],
              "{:,}".format(stat["passed"]), "{:,}".format(executed),
              exec_pct))
    return (
        "<td class=\"%s\" title=\"%s\"><b>%.1f%%</b>"
        "<span class=\"csub\">%s</span>%s</td>"
        % (tint, html.escape(tip, quote=True), stat["pct"],
           html.escape(sub), delta_txt))


def conformance_summary_card_html(catalog, runs_data):
    """Top-level Target x Way conformance matrix card.

    Rows are targets in canonical order
    (``stock``, ``stock-stable-ghc``, ``temurin-jar``,
    ``graal-jar``, then any other present target); columns are the
    canonical way groups
    (``Normal``, ``Opt / Optasm``, ``O2``) with the exact compiler
    flags on the column-header hover via ``WAY_GROUP_FLAGS``.
    Every cell uses the **same fixed catalog denominator**
    (``len(catalog["tests"])``) so every column is directly comparable
    and percentages are strictly bounded to ``[0%, 100%]``.  Hover a
    cell for its own executed pass rate.
    """
    head_cells = "".join(
        "<th scope=\"col\" title=\"%s\">%s</th>"
        % (html.escape(WAY_GROUP_FLAGS.get(key, ""), quote=True),
           html.escape(way_group_title(key)))
        for key in WAY_GROUP_ORDER)
    body = ""
    for target in conformance_targets(runs_data):
        cells = "".join(
            _conformance_cell_html(
                conformance_cell_stat(catalog, runs_data, target, key),
                target, key)
            for key in WAY_GROUP_ORDER)
        body += ("<tr><th scope=\"row\">%s</th>%s</tr>\n"
                 % (html.escape(str(target)), cells))
    if not body:
        body = ("<tr><td colspan=\"%d\" class=\"c-unrun\">"
                "<span class=\"cempty\" title=\"not yet run\">"
                "no runs ingested yet \u2014</span></td></tr>\n"
                % (len(WAY_GROUP_ORDER) + 1))
    catalog_total = len(catalog.get("tests", []))
    return (
        "<section id=\"conformanceSummaryCard\" class=\"card\">\n"
        "<h2>Conformance Matrix \u2014 Target \u00d7 Way</h2>\n"
        "<p class=\"hint\">Every cell uses the same fixed catalog denominator "
        "(%s tests) so rows within each column are directly comparable and "
        "strictly bounded to 0\u2013100%%. Hover any cell for its own executed "
        "pass rate, or a column header for the exact compiler flags.</p>\n"
        "<table class=\"conformance-tbl\">\n<thead><tr>"
        "<th scope=\"col\">Target</th>%s</tr></thead>\n<tbody>\n%s"
        "</tbody>\n</table>\n</section>\n"
        % ("{:,}".format(catalog_total), head_cells, body))


# --------------------------------------------------------------------------
# Progress-over-time dot-line chart (Lane 60, right of the conformance card)
# --------------------------------------------------------------------------

_PROGRESS_VB_W, _PROGRESS_VB_H = 640, 260
_PROGRESS_ML, _PROGRESS_MR, _PROGRESS_MT, _PROGRESS_MB = 46, 10, 12, 32

# Deterministic fallback palette for targets outside the four named
# buckets below (stable index by md5 so new targets never shift colors).
_PROGRESS_FALLBACK = ("#38bdf8", "#f472b6", "#a3e635", "#facc15",
                      "#c084fc", "#fb7185", "#2dd4bf", "#93c5fd")


def _progress_target_color(target):
    """Accessible theme-aware series color, stratified by *target*.

    Stock is emerald, stock-stable slate-blue, temurin teal and graal
    amber; any other target takes a deterministic md5-indexed fallback
    so colors never depend on ingestion order.
    """
    text = str(target or "")
    lowered = text.lower()
    if "stable" in lowered:
        return "#6366f1"
    if "stock" in lowered:
        return "#16a34a"
    if "temurin" in lowered:
        return "#0d9488"
    if "graal" in lowered:
        return "#d97706"
    idx = int(hashlib.md5(text.encode("utf-8")).hexdigest(), 16)
    return _PROGRESS_FALLBACK[idx % len(_PROGRESS_FALLBACK)]


def _progress_way_dash(group_key):
    """Line style for a way group: solid / dashed / dotted.

    Returns the SVG ``stroke-dasharray`` value (``""`` means solid).
    """
    if group_key == "opt":
        return "6,3"
    if group_key == "O2":
        return "2,3"
    return ""


def _progress_parse_ts(value):
    """Epoch seconds for a run timestamp, or ``None`` when missing."""
    text = str(value or "").strip()
    if not text:
        return None
    try:
        iso = text[:-1] + "+00:00" if text.endswith(("Z", "z")) else text
        parsed = datetime.fromisoformat(iso)
    except (ValueError, TypeError):
        return None
    if parsed.tzinfo is None:
        parsed = parsed.replace(tzinfo=timezone.utc)
    try:
        return float(parsed.timestamp())
    except (ValueError, OverflowError, OSError):
        return None


def _progress_tick_label(epoch):
    """Short ``MM-DD HH:MM`` UTC tick label for an epoch."""
    moment = datetime.fromtimestamp(epoch, tz=timezone.utc)
    return "%02d-%02d %02d:%02d" % (moment.month, moment.day,
                                   moment.hour, moment.minute)


# Log-near-100% axis ticks (server-rendered default grid) and the
# linear 0-100% fallback grid (hidden until the toggle selects it).
_PROGRESS_LOG_TICKS = ((100.0, "100%"), (99.9, "99.9%"), (99.0, "99%"),
                       (90.0, "90%"), (50.0, "50%"), (0.0, "0%"))
_PROGRESS_LINEAR_TICKS = ((100.0, "100%"), (75.0, "75%"), (50.0, "50%"),
                          (25.0, "25%"), (0.0, "0%"))


def progress_pct(passed, applicable):
    """Applicable-denominator pass rate, or ``None`` when undefined.

    ``passed`` counts green ``PASS`` cells; ``applicable`` counts the
    tests the way actually ran with a definitive verdict (``PASS`` +
    ``FAIL`` + ``BLOCKED``).  Expectation-annotated ``EXPECTED_BROKEN``
    / ``UNEXPECTED_PASS``, ``SKIPPED``, and unrecorded (``NOT_RUN``)
    tests stay out of both ``N`` and ``M`` so partial ways (e.g. a
    threaded way running ~1.8k of ~10.8k catalog tests) read near 100%
    instead of near 0%.

    Fail-closed: non-numeric, ``None``, boolean, negative, or
    zero-denominator inputs yield ``None`` (callers skip the point)
    instead of raising ``ZeroDivisionError``/``ValueError`` or
    producing an undefined fraction.  Out-of-range results (``passed``
    above ``applicable``) also yield ``None``.
    """
    if isinstance(passed, bool) or isinstance(applicable, bool):
        return None
    if not isinstance(passed, (int, float)) or not isinstance(
            applicable, (int, float)):
        return None
    if not applicable > 0:
        return None
    if not passed >= 0:
        return None
    try:
        pct = 100.0 * passed / applicable
    except (ZeroDivisionError, ValueError, OverflowError):
        return None
    if not 0.0 <= pct <= 100.0:
        return None
    return pct


def progress_applicable_counts(catalog, run):
    """``(passed, applicable)`` for one progress point.

    ``passed`` is the coarse ``PASS`` count; ``applicable`` is
    ``PASS`` + ``FAIL`` + ``BLOCKED`` over every catalog column via
    :func:`facet_matrix` (way-excluded tests count as ``SKIPPED`` and
    stay out of ``M``).  Expectation-annotated outcomes stay out too,
    matching :func:`progress_pct`.
    """
    counts = _coarse_counts(catalog, run)
    passed = counts["PASS"]
    applicable = passed + counts["FAIL"] + counts["BLOCKED"]
    return passed, applicable


def progress_y_log100(pct):
    """Fraction down the plot (``0.0`` top .. ``1.0`` bottom) on the
    log-distance-to-100% axis, or ``None`` for invalid input.

    With ``err = max(0.01, 100.0 - pct)`` (clamping ``100.0%`` to the
    ``0.01%`` floor at the top and ``0.0%`` to the bottom), the axis is
    linear in ``log10(err)`` over ``[-2, +2]``, so gridlines land at
    ``100%`` / ``99.9%`` / ``99%`` / ``90%`` / ``50%`` / ``0%`` and
    ``99.6%`` vs ``99.9%`` separate by ~15% of the chart height.
    Invalid (``None``, non-numeric, boolean, or out-of-range) inputs
    yield ``None`` instead of raising or producing undefined values.
    """
    if isinstance(pct, bool) or not isinstance(pct, (int, float)):
        return None
    if not 0.0 <= pct <= 100.0:
        return None
    err = 100.0 - pct
    if err < 0.01:
        err = 0.01
    try:
        frac = (math.log10(err) + 2.0) / 4.0
    except (ValueError, OverflowError):
        return None
    if frac < 0.0:
        return 0.0
    if frac > 1.0:
        return 1.0
    return frac


def progress_y_linear(pct):
    """Fraction down the plot on the linear 0-100% axis, else ``None``.

    Same fail-closed contract as :func:`progress_y_log100`.
    """
    if isinstance(pct, bool) or not isinstance(pct, (int, float)):
        return None
    if not 0.0 <= pct <= 100.0:
        return None
    return (100.0 - pct) / 100.0


def conformance_progress_series(catalog, runs_data):
    """Per-``(target, way-group)`` chronological conformance series.

    Every plotted point uses the applicable denominator for the way it
    ran (``PASS`` / ``PASS`` + ``FAIL`` + ``BLOCKED`` via
    :func:`progress_applicable_counts`), so partial ways label their
    real ``N / M`` (e.g. ``1,815 / 1,826`` for a threaded way) instead
    of implying all ``len(catalog["tests"])`` catalog tests ran.  The
    left-hand matrix (:func:`conformance_cell_stat`) intentionally keeps
    the fixed catalog denominator, so chart dots and matrix cells
    answer different questions: per-way progress vs apples-to-apples
    stock parity.  Runs are ordered chronologically by
    ``timestamp_utc`` (``timestamp`` accepted too); runs without a
    parseable timestamp keep ingestion order after the timestamped
    ones.  Degenerate runs (no definitive ``PASS``/``FAIL``/``BLOCKED``
    verdict, so ``applicable == 0``) contribute no point, so degenerate
    stores yield an empty payload instead of an undefined fraction.

    Returns a dict with ``series`` (ordered ``(target, group)`` entries
    carrying ``color``, ``dash``, ``points`` and the latest pct plus
    its ``N``/``M``), ``ticks`` (``(x, label)`` axis ticks),
    ``mode`` (``"time"`` or ``"runs"``), ``catalog_total`` and
    ``span_s``.
    """
    catalog_total = len(catalog.get("tests", []))
    indexed = list(enumerate(runs_data.get("runs", [])))

    def _order(pair):
        idx, run = pair
        epoch = _progress_parse_ts(
            run.get("timestamp_utc", run.get("timestamp", "")))
        if epoch is None:
            return (1, 0.0, idx)
        return (0, epoch, idx)

    ordered = [run for _idx, run in sorted(indexed, key=_order)]
    raw = []
    for rank, run in enumerate(ordered):
        target = run.get("target", "")
        group = way_group_key(run.get("way"))
        passed, applicable = progress_applicable_counts(catalog, run)
        pct = progress_pct(passed, applicable)
        if pct is None:
            continue
        ts_text = str(
            run.get("timestamp_utc", run.get("timestamp", "")) or "")
        raw.append({
            "target": target, "group": group, "rank": rank,
            "way": str(run.get("way", "") or ""),
            "commit": str(run.get("commit", "") or ""),
            "timestamp": ts_text,
            "epoch": _progress_parse_ts(ts_text),
            "passed": passed, "applicable": applicable, "pct": pct,
        })
    epochs = [p["epoch"] for p in raw if p["epoch"] is not None]
    if len(set(epochs)) >= 2 and (max(epochs) - min(epochs)) > 0:
        mode, emin, emax = "time", min(epochs), max(epochs)
        span = emax - emin
    else:
        mode, emin, emax, span = "runs", 0.0, 0.0, 0.0
    n = len(raw)
    for pos, point in enumerate(raw):
        if mode == "time":
            frac = ((point["epoch"] - emin) / span
                    if point["epoch"] is not None else pos / max(1, n - 1)
                    if n > 1 else 0.5)
        else:
            frac = pos / (n - 1) if n > 1 else 0.5
        if frac < 0.0:
            frac = 0.0
        if frac > 1.0:
            frac = 1.0
        point["frac"] = frac
    if mode == "time":
        ticks = []
        for i in range(min(5, n) if n else 0):
            frac = i / 4 if n > 4 else (i / (n - 1) if n > 1 else 0.5)
            ticks.append((frac, _progress_tick_label(
                emin + frac * span)))
    else:
        ticks = []
        count = min(5, n) if n else 0
        for i in range(count):
            pos = round(i * (n - 1) / (count - 1)) if count > 1 else 0
            ticks.append((pos / (n - 1) if n > 1 else 0.5,
                          "Run %d" % (pos + 1)))
    buckets = {}
    for point in raw:
        buckets.setdefault(
            (point["target"], point["group"]), []).append(point)
    target_order = conformance_targets(runs_data)
    rank_of = {t: i for i, t in enumerate(target_order)}
    group_rank = {k: i for i, k in enumerate(WAY_GROUP_ORDER)}

    def _series_key(item):
        (target, group), _pts = item
        return (rank_of.get(target, len(rank_of)),
                str(target),
                group_rank.get(group, len(group_rank)),
                str(group))

    series = []
    for (target, group), pts in sorted(buckets.items(), key=_series_key):
        pts = sorted(pts, key=lambda p: (p["rank"], p["commit"]))
        latest = pts[-1]
        series.append({
            "target": target, "group": group,
            "color": _progress_target_color(target),
            "dash": _progress_way_dash(group),
            "points": pts, "latest_pct": latest["pct"],
            "latest_passed": latest["passed"],
            "latest_applicable": latest["applicable"],
        })
    return {"series": series, "ticks": ticks, "mode": mode,
            "catalog_total": catalog_total, "span_s": span}


def _progress_grid_group(ticks, y_of, scale, hidden, ml, mt, plot_w,
                       plot_h):
    """One Y-axis grid group (log or linear) for the progress chart."""
    parts = ["<g class=\"pgrid\" data-scale=\"%s\"%s>"
             % (scale, " style=\"display:none\"" if hidden else "")]
    for pct, lab in ticks:
        frac = y_of(pct)
        if frac is None:
            continue
        y = mt + plot_h * frac
        parts.append(
            "<line x1=\"%d\" y1=\"%.1f\" x2=\"%d\" y2=\"%.1f\" "
            "style=\"stroke:var(--border-hairline)\" "
            "stroke-width=\"1\"/>" % (ml, y, ml + plot_w, y))
        parts.append(
            "<text x=\"%d\" y=\"%.1f\" font-size=\"9\" "
            "style=\"fill:var(--text-muted)\" text-anchor=\"end\" "
            "dominant-baseline=\"middle\">%s</text>" % (ml - 4, y, lab))
    parts.append("</g>")
    return "".join(parts)


def _progress_svg(payload):
    """Render the progress payload as an inline SVG dot-line chart.

    The default Y scale is log-distance-to-100% (see
    :func:`progress_y_log100`): gridlines at ``100%`` / ``99.9%`` /
    ``99%`` / ``90%`` / ``50%`` / ``0%``.  A hidden linear 0-100%
    grid plus per-dot ``data-pct`` attributes let the ``[data-pscale]``
    toggle (``Log near 100%`` / ``Linear 0-100%``) re-seat every dot,
    polyline, and grid client-side with zero network and zero
    ``file://`` restrictions.  Every tooltip and legend entry carries
    the real ``N / M`` applicable counts beside the ``%``.
    """
    w, hgt = _PROGRESS_VB_W, _PROGRESS_VB_H
    ml, mr, mt, mb = (_PROGRESS_ML, _PROGRESS_MR,
                      _PROGRESS_MT, _PROGRESS_MB)
    plot_w = w - ml - mr
    plot_h = hgt - mt - mb
    head = ("<svg id=\"progressChart\" class=\"chart\" width=\"100%%\" "
            "height=\"%d\" viewBox=\"0 0 %d %d\" role=\"img\" "
            "data-ml=\"%d\" data-mt=\"%d\" data-pw=\"%d\" data-ph=\"%d\" "
            "aria-label=\"Conformance percentage over time by target and "
            "way\">" % (hgt, w, hgt, ml, mt, plot_w, plot_h))
    grid = (_progress_grid_group(_PROGRESS_LOG_TICKS, progress_y_log100,
                                 "log", False, ml, mt, plot_w, plot_h)
            + _progress_grid_group(_PROGRESS_LINEAR_TICKS,
                                   progress_y_linear, "linear", True,
                                   ml, mt, plot_w, plot_h))
    ticks = ""
    for frac, label in payload["ticks"]:
        x = ml + plot_w * frac
        ticks += ("<line x1=\"%.1f\" y1=\"%d\" x2=\"%.1f\" y2=\"%d\" "
                  "style=\"stroke:var(--border-strong)\" "
                  "stroke-width=\"1\"/>"
                  % (x, mt + plot_h, x, mt + plot_h + 4))
        ticks += ("<text x=\"%.1f\" y=\"%d\" font-size=\"9\" "
                  "style=\"fill:var(--text-muted)\" text-anchor=\"middle\">"
                  "%s</text>"
                  % (x, mt + plot_h + 16, html.escape(label)))
    if not payload["series"]:
        body = ("<text x=\"%d\" y=\"%d\" font-size=\"11\" "
                "style=\"fill:var(--text-muted)\" text-anchor=\"middle\">"
                "No conformance runs recorded yet</text>"
                % (ml + plot_w // 2, mt + plot_h // 2))
        return head + grid + ticks + body + "</svg>"
    body = ""
    for si, entry in enumerate(payload["series"]):
        pts = entry["points"]
        color = entry["color"]
        body += "<g data-series=\"%d\">" % si
        placed = []
        for p in pts:
            yfrac = progress_y_log100(p["pct"])
            if yfrac is None:
                continue
            placed.append((p, ml + plot_w * p["frac"],
                           mt + plot_h * yfrac))
        if len(placed) >= 2:
            coords = " ".join("%.1f,%.1f" % (cx, cy)
                              for _p, cx, cy in placed)
            pcts = ",".join("%.4f" % p["pct"] for p, _cx, _cy in placed)
            dash = (" stroke-dasharray=\"%s\"" % entry["dash"]
                    if entry["dash"] else "")
            body += ("<polyline points=\"%s\" data-pcts=\"%s\" "
                     "fill=\"none\" stroke=\"%s\" stroke-width=\"2\"%s "
                     "stroke-linecap=\"round\" stroke-linejoin=\"round\"/>"
                     % (coords, pcts, color, dash))
        for p, cx, cy in placed:
            commit = p["commit"][:12] if p["commit"] else "?"
            stamp = p["timestamp"] or "untimestamped"
            tip = ("%s \u00b7 %s \u00b7 %s \u00b7 %s \u00b7 %s / %s "
                   "(%.1f%%)"
                   % (p["target"], way_group_title(p["group"]),
                      commit, stamp,
                      "{:,}".format(p["passed"]),
                      "{:,}".format(p["applicable"]), p["pct"]))
            body += ("<circle cx=\"%.1f\" cy=\"%.1f\" r=\"4\" "
                     "data-pct=\"%.4f\" "
                     "fill=\"%s\" stroke=\"#0f172a\" stroke-width=\"1\">"
                     "<title>%s</title></circle>"
                     % (cx, cy, p["pct"], color, html.escape(tip)))
        body += "</g>"
    return head + grid + ticks + body + "</svg>"


_PROGRESS_JS = (
    "(function(){\n"
    "var card=document.getElementById(\"conformanceProgressCard\");\n"
    "if(!card){return;}\n"
    "var buttons=card.querySelectorAll(\".prog-leg\");\n"
    "buttons.forEach(function(btn){\n"
    "btn.addEventListener(\"click\",function(){\n"
    "var idx=btn.getAttribute(\"data-series\");\n"
    "var group=card.querySelector('g[data-series=\"'+idx+'\"]');\n"
    "if(!group){return;}\n"
    "var hidden=group.getAttribute(\"data-hidden\")===\"1\";\n"
    "if(hidden){group.setAttribute(\"data-hidden\",\"0\");"
    "group.style.opacity=\"1\";"
    "btn.style.opacity=\"1\";btn.setAttribute(\"aria-pressed\",\"true\");}\n"
    "else{group.setAttribute(\"data-hidden\",\"1\");"
    "group.style.opacity=\"0.15\";"
    "btn.style.opacity=\"0.45\";"
    "btn.setAttribute(\"aria-pressed\",\"false\");}\n"
    "});\n"
    "});\n"
    "var svg=card.querySelector(\"#progressChart\");\n"
    "function progFrac(pct,mode){\n"
    "var v=parseFloat(pct);\n"
    "if(!(v>=0&&v<=100)){return -1;}\n"
    "if(mode===\"linear\"){return 1-v/100;}\n"
    "var err=100-v;if(err<0.01){err=0.01;}\n"
    "var f=(Math.log(err)/Math.log(10)+2)/4;\n"
    "if(f<0){f=0;}if(f>1){f=1;}return f;}\n"
    "function progApply(mode){\n"
    "if(!svg){return;}\n"
    "var ml=parseFloat(svg.getAttribute(\"data-ml\"));\n"
    "var mt=parseFloat(svg.getAttribute(\"data-mt\"));\n"
    "var pw=parseFloat(svg.getAttribute(\"data-pw\"));\n"
    "var ph=parseFloat(svg.getAttribute(\"data-ph\"));\n"
    "if(!(ml>=0&&mt>=0&&pw>0&&ph>0)){return;}\n"
    "var dots=svg.querySelectorAll(\"circle[data-pct]\");\n"
    "dots.forEach(function(c){\n"
    "var f=progFrac(c.getAttribute(\"data-pct\"),mode);\n"
    "if(f<0){return;}\n"
    "c.setAttribute(\"cy\",(mt+ph*f).toFixed(1));});\n"
    "var lines=svg.querySelectorAll(\"polyline[data-pcts]\");\n"
    "lines.forEach(function(pl){\n"
    "var pts=pl.getAttribute(\"points\");if(!pts){return;}\n"
    "var ps=pl.getAttribute(\"data-pcts\");if(!ps){return;}\n"
    "var list=ps.split(\",\");\n"
    "var parts=pts.trim().split(/\\s+/);\n"
    "var out=[];\n"
    "for(var i=0;i<parts.length;i++){\n"
    "var xy=parts[i].split(\",\");\n"
    "if(xy.length!==2){continue;}\n"
    "var one=(i<list.length)?list[i]:\"\";\n"
    "var f2=progFrac(one,mode);\n"
    "if(f2<0){continue;}\n"
    "out.push(xy[0]+\",\"+(mt+ph*f2).toFixed(1));}\n"
    "pl.setAttribute(\"points\",out.join(\" \"));});\n"
    "var grids=svg.querySelectorAll(\".pgrid\");\n"
    "grids.forEach(function(g){\n"
    "g.style.display=(g.getAttribute(\"data-scale\")===mode)?\"\":\"none\";});}\n"
    "var scaleBtns=card.querySelectorAll(\"[data-pscale]\");\n"
    "scaleBtns.forEach(function(btn){\n"
    "btn.addEventListener(\"click\",function(){\n"
    "var mode=btn.getAttribute(\"data-pscale\");\n"
    "scaleBtns.forEach(function(b){\n"
    "var on=b===btn;\n"
    "if(b.classList){b.classList.toggle(\"on\",on);}\n"
    "b.setAttribute(\"aria-pressed\",on?\"true\":\"false\");});\n"
    "progApply(mode);});\n"
    "});\n"
    "})();\n"
)


def conformance_progress_card_html(catalog, runs_data):
    """Right-hand progress-over-time card mirroring the matrix card.

    Stratifies every run by ``(target, way_group_key(way))`` with color
    by target and line style by way; every dot uses the way's own
    applicable denominator (``N / M``) and the log-distance-to-100% Y
    axis by default, with a client-side ``Log near 100%`` /
    ``Linear 0-100%`` toggle.  Empty or fully degenerate stores render
    an honest muted empty state.
    """
    payload = conformance_progress_series(catalog, runs_data)
    head = (
        "<section id=\"conformanceProgressCard\" class=\"card\">\n"
        "<h2>Progress Over Time \u2014 Target \u00d7 Way</h2>\n"
        "<p class=\"hint\">Each dot is one run's applicable-denominator "
        "pass rate (PASS over the tests the way actually ran: "
        "PASS + FAIL + BLOCKED); lines connect runs of the same "
        "Target \u00d7 Way. Click a legend entry to toggle its series.</p>\n"
        "<div class=\"prog-scale\" role=\"group\" "
        "aria-label=\"Progress Y-axis scale\">"
        "<button type=\"button\" class=\"segbtn on\" data-pscale=\"log\" "
        "aria-pressed=\"true\" "
        "title=\"Log distance to 100%: gridlines at 100, 99.9, 99, 90, "
        "50, 0 percent\">Log near 100%</button> "
        "<button type=\"button\" class=\"segbtn\" data-pscale=\"linear\" "
        "aria-pressed=\"false\" "
        "title=\"Linear 0 to 100 percent\">Linear 0\u2013100%</button>"
        "</div>\n")
    if not payload["series"]:
        return (head + "<div class=\"prog-empty\">"
                "No conformance runs recorded yet</div>\n</section>\n")
    targets_order = []
    groups_order = []
    cells = {}
    for si, entry in enumerate(payload["series"]):
        tgt = str(entry["target"])
        grp = entry["group"]
        if tgt not in targets_order:
            targets_order.append(tgt)
        if grp not in groups_order:
            groups_order.append(grp)
        cells[(tgt, grp)] = (si, entry)
    thead_cols = "".join(
        "<th scope=\"col\">%s</th>" % html.escape(way_group_title(g))
        for g in groups_order
    )
    tbody_rows = []
    for tgt in targets_order:
        tds = []
        for grp in groups_order:
            hit = cells.get((tgt, grp))
            if hit is None:
                tds.append("<td class=\"prog-leg-empty\">\u2014</td>")
                continue
            si, entry = hit
            if entry["dash"] == "6,3":
                style = "dashed"
            elif entry["dash"] == "2,3":
                style = "dotted"
            else:
                style = "solid"
            nm = ("%s / %s" % ("{:,}".format(entry["latest_passed"]),
                               "{:,}".format(entry["latest_applicable"])))
            tds.append(
                "<td><button type=\"button\" class=\"prog-leg\" "
                "data-series=\"%d\" aria-pressed=\"true\" "
                "title=\"%s \u00b7 %s: %s (%.1f%%): toggle series\">"
                "<span class=\"psw\" style=\"background:%s\"></span>"
                "<span class=\"pstyle\" style=\"border-top:2px %s %s\">"
                "</span><b>%.1f%%</b> "
                "<span class=\"pnm\">%s</span></button></td>"
                % (si,
                   html.escape(tgt),
                   html.escape(way_group_title(grp)),
                   html.escape(nm), entry["latest_pct"],
                   entry["color"], style, entry["color"],
                   entry["latest_pct"], html.escape(nm))
            )
        tbody_rows.append(
            "<tr><th scope=\"row\">%s</th>%s</tr>"
            % (html.escape(tgt), "".join(tds))
        )
    legend_table = (
        "<table class=\"prog-leg-tbl\">"
        "<thead><tr><th scope=\"col\">Target</th>" + thead_cols + "</tr></thead>"
        "<tbody>" + "".join(tbody_rows) + "</tbody></table>"
    )
    # Note: the legend and scale toggles live in ``_PROGRESS_JS``, which
    # the page appends to the single viewer ``<script>`` bundle (the
    # hover-escape triad pins exactly seven ``</script>`` closers per
    # page, so no new script block may be added here).
    return (
        head + _progress_svg(payload)
        + "\n<div class=\"prog-legend\" role=\"group\" "
        "aria-label=\"Progress series legend\">" + legend_table + "</div>\n"
        "</section>\n")


def unified_section_html(catalog, runs_data):
    """Server-rendered unified all-ways matrix section (static first paint).

    Single synchronized layout: ONE ``<div class="umatrix-scroll">``
    outer horizontal scroll container wraps ONE ``<table
    class="umatrix-tbl">`` holding every way section.  The ``<thead>``
    carries the sticky corner cell plus the shared directory-band
    ruler; each way gets a ``<tbody>`` with a clean ``<tr
    class="uway-row">`` header (sticky way title + parity pill, never
    literal ``===``/``---``) followed by one ``<tr class="urow">`` per
    run (sticky ``<th class="u-sticky">`` label + ``<td
    class="u-strip">`` with that run's own ``<canvas height="1">``).
    Because ruler and bars share the strip column, zooming sets the
    column width once and everything scrolls horizontally in lockstep
    while labels stay pinned.  Rows within each way follow the
    canonical target order (stock oracle, stock-stable, ghc-ng,
    temurin, graal, others alphabetically); ways without an ingested
    stock baseline render an honest ``.ustock-missing`` placeholder
    row; the first JVM row below the stock block carries
    ``.u-stock-divide`` (crisp ``1px dashed var(--border-strong)``
    top border), and every later canonical target block opens with
    the faint ``.target-sep`` divider (``1px dashed
    var(--border-hairline)`` on both cells, never above the way's
    first data row).  Every label carries target pill, short SHA,
    PASS count, longitudinal delta and stock parity plus the uniform
    hover payload; per-row canvases are painted by the viewer script
    over the shared column order with smoothing off.
    """
    ncols = len(catalog.get("tests", []))
    parts = [
        "<section id=\"unifiedMatrix\" class=\"card\">\n"
        "<h2>All Ways, All Targets — Unified Longitudinal Matrix</h2>\n"
        "<p class=\"hint\">One table, one horizontal scroll: the shared "
        "directory-band ruler and every bar across all ways scroll "
        "together while the left labels stay pinned. Hovering a column "
        "draws a hairline across all rows and reports Stock vs Temurin "
        "vs Graal for that way. Within each way rows follow the canonical "
        "target order (stock oracle, stock-stable, temurin, graal, "
        "others); faint dashed dividers separate the target blocks.</p>\n"
        "<div class=\"uzoom\" role=\"group\" aria-label=\"Unified matrix "
        "horizontal zoom\">"
        "<button class=\"segbtn on\" data-uzoom=\"1\" aria-pressed=\"true\" "
        "title=\"Fit every row to the card width\">Fit</button> "
        "<button class=\"segbtn\" data-uzoom=\"2\" aria-pressed=\"false\" "
        "title=\"Double horizontal width (scroll)\">2x</button> "
        "<button class=\"segbtn\" data-uzoom=\"4\" aria-pressed=\"false\" "
        "title=\"Quadruple horizontal width (scroll)\">4x</button></div>\n"
        "<div class=\"umatrix-scroll\">\n"
        "<table class=\"umatrix-tbl\" data-zoom=\"1\">\n"
        "<colgroup><col class=\"u-col-label\">"
        "<col class=\"u-col-strip\"></colgroup>\n"
        "<thead><tr class=\"uhead-row\">"
        "<th class=\"u-corner u-sticky\" scope=\"col\">test \u2192</th>"
        "<td class=\"u-ruler-cell\">"
        "<div class=\"uruler-bands\" role=\"presentation\">%s</div>"
        "</td></tr></thead>\n" % _unified_ruler_bands_html(catalog)]
    for key, rows in unified_way_groups(runs_data):
        has_stock = any(canonical_target_group(r.get("target")) == "stock"
                        for r in rows)
        rest = [r for r in rows
                if canonical_target_group(r.get("target")) != "stock"]
        latest_stock = unified_group_stock(rows)
        # Way header parity pill: latest JVM row vs the way stock
        # baseline (or an honest no-baseline note).
        if latest_stock is not None and rest:
            newest = max(rest, key=lambda r: (
                r.get("timestamp", ""), r.get("commit", ""),
                r.get("run_id", "")))
            _p, _d, _par, _den = unified_row_stat(
                catalog, newest, None, latest_stock)
            pill = ("%.1f%% of stock" % _par) if _par is not None else \
                "no stock baseline"
        else:
            pill = "no stock baseline"
        parts.append("<tbody data-waygroup=\"%s\">\n"
                     % html.escape(key, quote=True))
        parts.append(_unified_way_head_html(key, pill))
        prev_by_facet = {}
        if not has_stock:
            parts.append(
                _unified_stock_missing_html(rows[0].get("way", key)))
        # Single ordered pass over the canonically sorted rows: the
        # crisp dashed stock/JVM separator lives on the first non-stock
        # row itself, and every later canonical target block opens with
        # the faint ``target-sep`` divider.  The first data row of a way
        # never carries ``target-sep`` (single-target ways render zero
        # dividers), and rows of the same target group never divide.
        prev_group = None
        first_data = True
        for run in rows:
            group = canonical_target_group(run.get("target"))
            facet = (run.get("target"), run.get("way"))
            extra = ""
            if group == "stock":
                # Stock reference rows share the per-row renderer so
                # label and canvas cells always stay in the same table
                # row; the ``is-stock`` tint marks the reference block.
                extra += " is-stock"
            elif first_data or prev_group == "stock":
                extra += " u-stock-divide"
            if not first_data and group != prev_group:
                extra += " target-sep"
            parts.append(_unified_row_html(
                catalog, run, prev_by_facet.get(facet),
                None if group == "stock" else latest_stock,
                key, ncols, extra_cls=extra))
            prev_by_facet[facet] = run
            prev_group = group
            first_data = False
        parts.append("</tbody>\n")
    parts.append("</table>\n</div>\n</section>\n")
    return "".join(parts)


def _default_facet_target_way(runs_data):
    """Mirror the viewer's ``defaultFacet``: most rows wins, else non-stock."""
    seen = []
    for r in runs_data.get("runs", []):
        key = (r.get("target"), r.get("way"))
        if key not in seen:
            seen.append(key)
    best, best_n = (("jvm", "normal") if not seen else seen[0]), -1
    for key in seen:
        n = sum(1 for r in runs_data.get("runs", [])
                if (r.get("target"), r.get("way")) == key)
        score = n + (0 if is_stock_target(key[0]) else 0.5)
        if score > best_n:
            best_n, best = score, key
    return best


def _sorted_facet_runs(runs_data, target, way):
    """Oldest-commit-first runs for one facet (mirrors ``facetRuns``).

    Either stock-oracle label matches both (see :func:`facet_runs`).
    """
    if is_stock_target(target):
        sel = [r for r in runs_data.get("runs", [])
               if is_stock_target(r.get("target")) and r.get("way") == way]
    else:
        sel = [r for r in runs_data.get("runs", [])
               if r.get("target") == target and r.get("way") == way]
    sel.sort(key=lambda r: (r.get("timestamp", ""), r.get("commit", ""),
                            r.get("run_id", "")))
    return sel


def _latest_scope_stats(catalog, runs_data):
    """Static-scope stats for the default facet's newest row.

    Returns ``(counts, parity_pct, parity_denom, delta_g, delta_r,
    latest_run, prev_run, base_run)`` over all catalog columns so the
    server-rendered KPI cards match the viewer's first paint.
    """
    target, way = _default_facet_target_way(runs_data)
    fruns = _sorted_facet_runs(runs_data, target, way)
    stock = sorted(
        (r for r in runs_data.get("runs", [])
         if is_stock_target(r.get("target"))),
        key=lambda r: (r.get("timestamp", ""), r.get("commit", ""),
                       r.get("run_id", "")))
    base = None
    for cand in stock:
        if cand.get("way") == way:
            base = cand
            break
    if base is None and stock:
        base = stock[0]
    matrix = facet_matrix(catalog, fruns) if fruns else []
    counts = {s: 0 for s in STATUSES}
    if matrix:
        for status in matrix[-1]:
            counts[canonical_status(status)] += 1
    parity_pct, parity_denom = 0.0, 0
    base_matrix = facet_matrix(catalog, [base]) if base else []
    if base_matrix and matrix:
        stock_pass = {i for i, s in enumerate(base_matrix[0]) if s == "PASS"}
        parity_denom = len(stock_pass)
        hit = sum(1 for i in stock_pass if matrix[-1][i] == "PASS")
        parity_pct = 100.0 * hit / parity_denom if parity_denom else 0.0
    delta_g = delta_r = 0
    if len(matrix) > 1:
        for a, b in zip(matrix[-2], matrix[-1]):
            if a != "PASS" and b == "PASS":
                delta_g += 1
            elif a == "PASS" and b != "PASS":
                delta_r += 1
    latest = fruns[-1] if fruns else None
    prev = fruns[-2] if len(fruns) > 1 else None
    return (counts, parity_pct, parity_denom, delta_g, delta_r,
            latest, prev, base, target, way)


def _short_hash(commit):
    if not commit:
        return "?"
    if commit.startswith("UNBOUND:"):
        return commit
    return commit[:9]


# --------------------------------------------------------------------------
# Stacked test-composition-over-time chart (inline SVG, zero dependencies)
# --------------------------------------------------------------------------

_COMP_VB_W, _COMP_VB_H = 960, 128
_COMP_ML, _COMP_MR, _COMP_MT, _COMP_MB = 36, 8, 8, 18


def _composition_series(catalog, runs_data, target, way, band="_all_"):
    """Per-commit fine-bucket counts for the composition chart.

    Returns ``(series, show_base)`` where each series entry holds the
    commit, subject, timestamp, baseline flag, per-bucket ``counts`` and
    ``total`` over the band-filtered column subset.  The pinned
    stock-oracle baseline row leads when the facet is not stock itself.
    Missing outcomes mirror :func:`facet_matrix` (way-excluded tests
    count as SKIPPED, everything else as NOT_RUN).  Empty scopes yield
    an empty series (never undefined fractions downstream).
    """
    tests = catalog.get("tests", [])
    if band == "_all_":
        cols = list(range(len(tests)))
    else:
        cols = [i for i, t in enumerate(tests)
                if str(t.get("b")) == str(band)]
    fruns = _sorted_facet_runs(runs_data, target, way)
    stock = sorted(
        (r for r in runs_data.get("runs", [])
         if is_stock_target(r.get("target"))),
        key=lambda r: (r.get("timestamp", ""), r.get("commit", ""),
                       r.get("run_id", "")))
    base = None
    for cand in stock:
        if cand.get("way") == way:
            base = cand
            break
    if base is None and stock:
        base = stock[0]
    show_base = bool(base) and not is_stock_target(target)

    def row_counts(run):
        counts = {b: 0 for b in FINE_ORDER}
        run_way = run.get("way", "normal")
        outcomes = run.get("outcomes", {})
        for i in cols:
            t = tests[i]
            if t["id"] in outcomes:
                try:
                    counts[fine_bucket(outcomes[t["id"]])] += 1
                except ValueError:
                    counts["NOT_RUN"] += 1
            elif way_excluded(t, run_way)[0]:
                counts["SKIPPED"] += 1
            else:
                counts["NOT_RUN"] += 1
        return counts

    series = []
    if show_base:
        series.append({
            "commit": base.get("commit", ""),
            "subject": (base.get("commit_subject")
                        or _commit_subject(base.get("commit", ""))),
            "timestamp": base.get("timestamp", ""),
            "isBaseline": True,
            "counts": row_counts(base),
            "total": len(cols),
        })
    for run in fruns:
        series.append({
            "commit": run.get("commit", ""),
            "subject": (run.get("commit_subject")
                        or _commit_subject(run.get("commit", ""))),
            "timestamp": run.get("timestamp", ""),
            "isBaseline": False,
            "counts": row_counts(run),
            "total": len(cols),
        })
    return series, show_base


def _composition_legend_items(series):
    """Legend buckets: always-set plus any non-zero bucket in *series*."""
    present = {b for entry in series for b, n in entry["counts"].items()
               if n}
    return [b for b in FINE_ORDER
            if b in COMP_ALWAYS or b in present]


def _composition_svg(series, show_base):
    """Render the composition SVG (bars for <=6 slots, areas above)."""
    w, hgt = _COMP_VB_W, _COMP_VB_H
    ml, mr, mt, mb = _COMP_ML, _COMP_MR, _COMP_MT, _COMP_MB
    plot_l, plot_t = ml, mt
    plot_w, plot_h = w - ml - mr, hgt - mt - mb
    empty = (not series) or all(e["total"] <= 0 for e in series)
    head = ("<svg id=\"compositionChart\" width=\"100%%\" height=\"128\" "
            "viewBox=\"0 0 %d %d\" role=\"img\" "
            "aria-label=\"Stacked test composition over time\">"
            % (w, hgt))
    grid = ""
    for frac, lab in ((1.0, "100%"), (0.5, "50%"), (0.0, "0%")):
        y = plot_t + plot_h * (1.0 - frac)
        grid += ("<line x1=\"%d\" y1=\"%.1f\" x2=\"%d\" y2=\"%.1f\" "
                 "stroke=\"#1f2937\" stroke-width=\"1\"/>"
                 % (plot_l, y, plot_l + plot_w, y))
        grid += ("<text x=\"%d\" y=\"%.1f\" font-size=\"9\" fill=\"#64748b\" "
                 "text-anchor=\"start\" dominant-baseline=\"middle\">%s</text>"
                 % (2, y, lab))
    if empty:
        body = ("<text x=\"%d\" y=\"%d\" font-size=\"11\" fill=\"#94a3b8\" "
                "text-anchor=\"middle\">No composition data for this scope"
                "</text>" % (plot_l + plot_w // 2, plot_t + plot_h // 2))
        return head + grid + body + "</svg>"
    n = len(series)
    slot_w = plot_w / n
    mode = "bars" if n <= 6 else "area"
    parts = ["<g data-mode=\"%s\">" % mode]
    if show_base and n > 1:
        dx = plot_l + slot_w
        parts.append(
            "<line x1=\"%.1f\" y1=\"%d\" x2=\"%.1f\" y2=\"%d\" "
            "stroke=\"#475569\" stroke-width=\"1\" stroke-dasharray=\"3 3\"/>"
            % (dx, plot_t, dx, plot_t + plot_h))
    if mode == "bars":
        for i, entry in enumerate(series):
            total = entry["total"]
            bar_w = min(slot_w * 0.62, 48)
            bx = plot_l + i * slot_w + (slot_w - bar_w) / 2
            bot = plot_t + plot_h
            clip_id = "compClip%d" % i
            parts.append(
                "<clipPath id=\"%s\"><rect x=\"%.1f\" y=\"%d\" width=\"%.1f\" "
                "height=\"%d\" rx=\"2\"/></clipPath>" % (clip_id, bx, plot_t,
                                                        bar_w, plot_h))
            parts.append(
                "<g class=\"comp-bar\" data-i=\"%d\" data-commit=\"%s\">"
                % (i, html.escape(entry["commit"] or "", quote=True)))
            parts.append(
                "<title>%s | %s</title>"
                % (html.escape(_short_hash(entry["commit"])),
                   html.escape(entry["subject"] or "(no subject)")))
            parts.append("<g clip-path=\"url(#%s)\">" % clip_id)
            y = float(bot)
            for b in FINE_ORDER:
                frac = (entry["counts"][b] / total) if total else 0.0
                seg_h = frac * plot_h
                if seg_h > 0:
                    y -= seg_h
                    parts.append(
                        "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" "
                        "height=\"%.1f\" fill=\"%s\"/>"
                        % (bx, y, bar_w, seg_h, COMP_COLORS[b]))
            parts.append("</g>")
            cx = plot_l + i * slot_w + slot_w / 2
            parts.append(
                "<text x=\"%.1f\" y=\"%d\" font-size=\"9\" fill=\"#94a3b8\" "
                "text-anchor=\"middle\">%s</text>"
                % (cx, plot_t + plot_h + 13,
                   html.escape(_short_hash(entry["commit"]))))
            parts.append("</g>")
    else:
        xs = [plot_l + slot_w * (i + 0.5) for i in range(n)]
        cum = [0.0] * n
        layers = []
        for b in FINE_ORDER:
            lo = list(cum)
            for i, entry in enumerate(series):
                total = entry["total"]
                frac = (entry["counts"][b] / total) if total else 0.0
                cum[i] += frac
            hi = list(cum)
            if any(v > 0 for v in hi) and any(t != l for t, l in zip(hi, lo)):
                layers.append((b, lo, hi))
        for b, lo, hi in layers:
            d = ("M%.1f,%.1f" % (xs[0], plot_t + plot_h * (1.0 - hi[0])))
            for x, v in zip(xs[1:], hi[1:]):
                d += "L%.1f,%.1f" % (x, plot_t + plot_h * (1.0 - v))
            for x, v in zip(reversed(xs), reversed(lo)):
                d += "L%.1f,%.1f" % (x, plot_t + plot_h * (1.0 - v))
            d += "Z"
            parts.append("<path class=\"comp-layer\" data-bucket=\"%s\" "
                         "d=\"%s\" fill=\"%s\"/>" % (b, d, COMP_COLORS[b]))
        step = max(1, -(-n // 12))
        for i, entry in enumerate(series):
            if i % step:
                continue
            cx = xs[i]
            parts.append(
                "<text x=\"%.1f\" y=\"%d\" font-size=\"9\" fill=\"#94a3b8\" "
                "text-anchor=\"middle\">%s</text>"
                % (cx, plot_t + plot_h + 13,
                   html.escape(_short_hash(entry["commit"]))))
        parts.append("<g id=\"compHover\" style=\"display:none\">"
                     "<line id=\"compRule\" y1=\"%d\" y2=\"%d\" "
                     "stroke=\"#e2e8f0\" stroke-width=\"1\"/>"
                     % (plot_t, plot_t + plot_h)
                     + "<g id=\"compDots\"></g></g>")
        parts.append("<rect id=\"compOverlay\" x=\"%d\" y=\"%d\" width=\"%d\" "
                     "height=\"%d\" fill=\"transparent\"/>" % (
                         plot_l, plot_t, plot_w, plot_h))
    parts.append("</g>")
    return head + grid + "".join(parts) + "</svg>"


def _composition_card_html(catalog, runs_data):
    """Static first-paint composition card for the default facet scope."""
    target, way = _default_facet_target_way(runs_data)
    series, show_base = _composition_series(catalog, runs_data, target,
                                            way)
    ntests = len(catalog.get("tests", []))
    subtitle = "%s &middot; All bands &middot; %s tests" % (
        html.escape(facet_display_label(target, way)), "%d" % ntests)
    latest = next((e for e in reversed(series) if not e["isBaseline"]),
                  series[-1] if series else None)
    legend = ""
    comp_tips = dict(STATUS_DESCRIPTIONS)
    comp_tips.update(FINE_DESCRIPTIONS)
    for b in _composition_legend_items(series):
        n = latest["counts"][b] if latest else 0
        legend += ("<span class=\"compleg\" data-bucket=\"%s\" title=\"%s\">"
                   "<span class=\"swatch\" style=\"background:%s\"></span>"
                   "%s <b>%d</b></span>"
                   % (html.escape(b), html.escape(comp_tips.get(b, b)),
                      COMP_COLORS[b], html.escape(b), n))
    return (
        "<div class=\"card\" id=\"compCard\" "
        "style=\"margin-bottom:12px;font-variant-numeric:tabular-nums\">\n"
        "<div id=\"compHead\" style=\"display:flex;justify-content:space-between;"
        "align-items:baseline;gap:12px;flex-wrap:wrap;margin-bottom:8px\">\n"
        "<div><b>Test Composition Over Time</b> "
        "<span id=\"compSubtitle\" style=\"color:#94a3b8;font-size:12px\">"
        + subtitle + "</span></div>\n"
        "<div id=\"compLegend\" style=\"display:flex;flex-wrap:wrap;gap:10px;"
        "font-size:11px;color:#cbd5e1\">" + legend + "</div>\n</div>\n"
        "<div id=\"compWrap\" style=\"position:relative\">"
        + _composition_svg(series, show_base) +
        "<div id=\"compTip\" role=\"tooltip\" style=\"position:fixed;display:none;"
        "z-index:40;max-width:460px;background:#0b1120;border:1px solid #475569;"
        "border-radius:8px;box-shadow:0 8px 24px rgba(0,0,0,.55);"
        "padding:10px 12px;font-size:12px;line-height:1.45;pointer-events:none;"
        "font-variant-numeric:tabular-nums\"></div>"
        "</div>\n</div>\n")


def _timing_subsystem(tid):
    """Extract coarse subsystem directory (e.g. ``concurrent/should_run``) from a test ID."""
    s = str(tid or "")
    prefix = s.split(":", 1)[0] if ":" in s else s
    parts = [p for p in prefix.split("/") if p and p != "tests"]
    if len(parts) >= 2:
        return parts[0] + "/" + parts[1]
    return parts[0] if parts else "(root)"


def _median_float(vals):
    if not vals:
        return 0.0
    s = sorted(vals)
    n = len(s)
    mid = n // 2
    return float(s[mid]) if (n % 2 == 1) else 0.5 * (s[mid - 1] + s[mid])


def compute_timing_correlation(runs_data, min_target_ms=500, top_tests=25, top_dirs=12):
    """Correlate per-test JUnit ``timings_ms`` against stock oracle baselines.

    Returns a dict with:
    - ``pairs``: list of ``{target, way, matched, hotspots[], subsystems[]}``
      for every non-stock target run that has overlapping both-PASS timings
      with the latest ``stock`` run of the same ``way``.
    - ``single_runs``: list of ``{target, way, count, total_s, slowest[]}``
      for any timed run (even before both stock and target have timings).
    """
    runs = (runs_data or {}).get("runs") or []
    latest_timed = {}
    for run in runs:
        if not isinstance(run, dict):
            continue
        tmap = run.get("timings_ms")
        if not isinstance(tmap, dict) or not tmap:
            continue
        target = str(run.get("target") or "")
        way = str(run.get("way") or "normal")
        if not target:
            continue
        latest_timed[(target, way)] = run

    single_runs = []
    for (target, way), run in sorted(latest_timed.items()):
        tmap = run.get("timings_ms") or {}
        outcomes = run.get("outcomes") or {}
        rows = []
        total_ms = 0
        for tid, ms in tmap.items():
            if not isinstance(ms, (int, float)) or isinstance(ms, bool) or ms <= 0:
                continue
            total_ms += int(ms)
            rows.append({
                "id": tid,
                "subsystem": _timing_subsystem(tid),
                "ms": int(ms),
                "status": str(outcomes.get(tid) or "?"),
            })
        rows.sort(key=lambda r: (-r["ms"], r["id"]))
        if rows:
            single_runs.append({
                "target": target,
                "way": way,
                "count": len(rows),
                "total_s": round(total_ms / 1000.0, 1),
                "slowest": rows[:top_tests],
            })

    pairs = []
    for (target, way), trun in sorted(latest_timed.items()):
        if target == "stock":
            continue
        srun = latest_timed.get(("stock", way))
        if srun is None:
            continue
        t_out = trun.get("outcomes") or {}
        s_out = srun.get("outcomes") or {}
        t_ms = trun.get("timings_ms") or {}
        s_ms = srun.get("timings_ms") or {}
        matched = []
        by_sub = {}
        for tid, tval in t_ms.items():
            if t_out.get(tid) != "PASS" or s_out.get(tid) != "PASS":
                continue
            sval = s_ms.get(tid)
            if (not isinstance(tval, (int, float)) or isinstance(tval, bool)
                    or not isinstance(sval, (int, float)) or isinstance(sval, bool)):
                continue
            if tval <= 0 or sval <= 0:
                continue
            ratio = float(tval) / float(sval)
            sub = _timing_subsystem(tid)
            rec = {
                "id": tid,
                "subsystem": sub,
                "target_ms": int(tval),
                "stock_ms": int(sval),
                "ratio": round(ratio, 2),
            }
            matched.append(rec)
            by_sub.setdefault(sub, []).append(rec)
        if not matched:
            continue
        sig = [r for r in matched if r["target_ms"] >= min_target_ms]
        pool = sig if len(sig) >= 5 else matched
        pool.sort(key=lambda r: (-r["ratio"], -r["target_ms"], r["id"]))
        sub_rows = []
        for sub, items in by_sub.items():
            ratios = [r["ratio"] for r in items]
            sub_rows.append({
                "subsystem": sub,
                "count": len(items),
                "median_ratio": round(_median_float(ratios), 2),
                "max_ratio": round(max(ratios), 2),
                "target_total_s": round(sum(r["target_ms"] for r in items) / 1000.0, 1),
            })
        sub_rows.sort(key=lambda r: (-r["median_ratio"], -r["target_total_s"], r["subsystem"]))
        pairs.append({
            "target": target,
            "way": way,
            "matched": len(matched),
            "median_ratio": round(_median_float([r["ratio"] for r in matched]), 2),
            "hotspots": pool[:top_tests],
            "subsystems": sub_rows[:top_dirs],
        })
    return {"pairs": pairs, "single_runs": single_runs}


def timing_correlation_html(runs_data):
    """Render collapsible Perf-Hotspot Timing Correlation card for pixel HTML."""
    corr = compute_timing_correlation(runs_data)
    pairs = corr["pairs"]
    singles = corr["single_runs"]
    note = (
        "<p class=\"csub\"><b>INV-TEST-002 caveat:</b> parallel <code>runtests.py</code> "
        "wall times combine compile + cold-start + execution. Use this as a 10,796-test "
        "<b>hotspot radar</b> to pinpoint slow subsystems for isolated profiling on "
        "<code>perf-dashboard.html</code>.</p>"
    )
    if pairs:
        blocks = []
        for p in pairs:
            sub_trs = "".join(
                "<tr><td class=\"mono\">%s</td><td>%d</td><td><b>%.2fx</b></td>"
                "<td>%.2fx</td><td>%.1fs</td></tr>"
                % (html.escape(s["subsystem"]), s["count"], s["median_ratio"],
                   s["max_ratio"], s["target_total_s"])
                for s in p["subsystems"]
            )
            hot_trs = "".join(
                "<tr><td class=\"mono\">%s</td><td class=\"mono\">%s</td>"
                "<td><b>%.2fx</b></td><td>%.2fs</td><td>%.2fs</td></tr>"
                % (html.escape(h["id"]), html.escape(h["subsystem"]), h["ratio"],
                   h["target_ms"] / 1000.0, h["stock_ms"] / 1000.0)
                for h in p["hotspots"]
            )
            blocks.append(
                "<div class=\"xcard\">"
                "<div class=\"xhead\"><b>%s vs stock (%s)</b> "
                "<span class=\"cbadge\">%d both-PASS timed · median %.2fx</span></div>"
                "<table class=\"ctable\"><thead><tr><th>Subsystem</th><th>Tests</th>"
                "<th>Median Ratio</th><th>Max Ratio</th><th>Target Wall</th></tr></thead>"
                "<tbody>%s</tbody></table>"
                "<table class=\"ctable\"><thead><tr><th>Test ID</th><th>Subsystem</th>"
                "<th>Target/Stock</th><th>Target</th><th>Stock</th></tr></thead>"
                "<tbody>%s</tbody></table></div>"
                % (html.escape(p["target"]), html.escape(p["way"]),
                   p["matched"], p["median_ratio"], sub_trs, hot_trs)
            )
        summary_badge = "%d paired target/stock timing view%s" % (
            len(pairs), "" if len(pairs) == 1 else "s")
        body = note + "".join(blocks)
    elif singles:
        blocks = []
        for s in singles:
            trs = "".join(
                "<tr><td class=\"mono\">%s</td><td class=\"mono\">%s</td>"
                "<td><b>%.2fs</b></td><td>%s</td></tr>"
                % (html.escape(r["id"]), html.escape(r["subsystem"]),
                   r["ms"] / 1000.0, html.escape(r["status"]))
                for r in s["slowest"]
            )
            blocks.append(
                "<div class=\"xcard\">"
                "<div class=\"xhead\"><b>%s (%s) — Top Slowest Tests</b> "
                "<span class=\"cbadge\">%d timed · %.1fs total wall</span></div>"
                "<table class=\"ctable\"><thead><tr><th>Test ID</th><th>Subsystem</th>"
                "<th>Wall Time</th><th>Status</th></tr></thead>"
                "<tbody>%s</tbody></table></div>"
                % (html.escape(s["target"]), html.escape(s["way"]),
                   s["count"], s["total_s"], trs)
            )
        summary_badge = "%d timed run%s (awaiting stock pair for ratios)" % (
            len(singles), "" if len(singles) == 1 else "s")
        body = note + "".join(blocks)
    else:
        summary_badge = "awaiting next JUnit ingest with &lt;testcase time=&quot;...&quot;&gt;"
        body = (
            note
            + "<p class=\"csub\">No ingested runs carry per-test <code>timings_ms</code> yet. "
            "Upstream <code>runtests.py --junit</code> emits <code>time=&quot;...&quot;</code> on every "
            "testcase and will populate this hotspot table automatically on the next ingest.</p>"
        )
    return (
        "<details id=\"timingCorrelation\" class=\"card\" style=\"margin:0 0 12px\">\n"
        "<summary><b>Perf-Hotspot Timing Correlation</b> "
        "<span class=\"csub\">%s</span></summary>\n"
        "%s\n</details>\n" % (summary_badge, body)
    )


def render_html(catalog, runs_data, title="Testsuite pixel matrix",
                cluster_report=None,
                cluster_unavailable_reason="no analysis payload",
                cross_facets=None,
                cross_unavailable_reason=(
                    "no cross-facet comparison computed"),
                cross_skipped=(),
                include_legacy_matrix=False):
    """Render the standalone viewer HTML.

    *cluster_report* is the :func:`analyze_pixel_clusters.analyze` report
    dict; when ``None`` the cluster panel renders an explicit
    unavailable notice naming *cluster_unavailable_reason* instead of
    fabricating content.  *cross_facets* is that report's
    ``cross_facets`` list (or ``None`` when no comparison was computed);
    *cross_skipped* names canonical pairs absent from this store.
    Lane 67: with the default ``include_legacy_matrix=False``, legacy
    ``matrix:*`` / ``jvm-temurin`` / ``jvm-graal`` rows are filtered
    through :func:`_active_runs` whenever canonical ``temurin-jar`` /
    ``graal-jar`` runs exist, so the page shows only genuine upstream
    ``runtests:*`` facets; legacy-only stores still render normally.
    """
    runs_data = dict(runs_data or {})
    runs_data["runs"] = _active_runs(runs_data.get("runs", []),
                                     include_legacy_matrix)
    payload = viewer_payload(catalog, runs_data)
    # ``<\/`` parses to ``</`` in JS but never closes the embedding
    # <script> block: stored summaries are free-form upstream text and
    # may contain ``</script>``.
    data = json.dumps(payload, separators=(",", ":")).replace("</", "<\\/")
    badges = catalog_badges(catalog)
    sizes = band_sizes(catalog)
    ntests = len(catalog.get("tests", []))
    nbands = len(catalog.get("bands", [])) or len(sizes)
    (counts, parity_pct, parity_denom, delta_g, delta_r,
     latest, _prev, _base, _dtarget, _dway) = _latest_scope_stats(
         catalog, runs_data)
    total = sum(counts.values()) or ntests
    passed = counts.get("PASS", 0)
    pass_pct = 100.0 * passed / total if total else 0.0
    latest_hash = _short_hash((latest or {}).get("commit", ""))
    latest_subject = ((latest or {}).get("commit_subject")
                      or _commit_subject((latest or {}).get("commit", "")))
    band_rates = {}
    if latest is not None:
        matrix = facet_matrix(
            catalog, _sorted_facet_runs(
                runs_data, latest.get("target"), latest.get("way")))
        if matrix:
            row = matrix[-1]
            for o, _bid, _n in sizes:
                cols = [i for i, t in enumerate(catalog["tests"])
                        if t["b"] == o]
                hits = sum(1 for i in cols if row[i] == "PASS")
                band_rates[o] = round(100 * hits / len(cols)) if cols else 0
    chips = (
        "<button class=\"band allbands\" data-band=\"_all_\" "
        "title=\"Reset selection to _all_ (show all tests). Clicking the "
        "active band or pressing Escape does the same.\">"
        "<span class=\"bname\">All bands</span>"
        "<span class=\"bcount\">%d</span>"
        "<span class=\"bandbar\"><i style=\"width:%d%%\"></i></span></button>"
        % (ntests, round(100 * passed / total) if total else 0))
    for o, bid, n in sizes:
        chips += (
            "<button class=\"band\" data-band=\"%d\" title=\"%s | %d tests | "
            "latest pass %d%%\">"
            "<span class=\"bname\">%s</span><span class=\"bcount\">%d</span>"
            "<span class=\"bandbar\"><i style=\"width:%d%%\"></i></span>"
            "</button>" % (o, html.escape("%s" % bid), n,
                           band_rates.get(o, 0),
                           html.escape("%s" % bid), n,
                           band_rates.get(o, 0)))
    if cluster_report is None:
        cluster_html = cluster_unavailable_html(cluster_unavailable_reason)
    else:
        cluster_html = cluster_panel_html(cluster_report,
                                          runs_data=runs_data)
    if cross_facets is None and cluster_report is not None:
        # Reports pre-dating the cross-facet matrix carry no key.
        cross_facets = cluster_report.get("cross_facets", [])
    cross_html = cross_facet_panel_html(
        cross_facets, cross_unavailable_reason, skipped=cross_skipped,
        runs_data=runs_data)
    doc = ("<!DOCTYPE html>\n<html lang=\"en\">\n<head>\n<meta charset=\"utf-8\">\n"
           "<title>" + html.escape(title) + "</title>\n<style>\n"
           + _chrome_css() + "\n"
           "body{background:var(--bg-page);color:var(--text-primary);font-family:system-ui,-apple-system,"
           "'Segoe UI',Roboto,sans-serif;margin:0}\n"
           ".page{max-width:1480px;margin:0 auto;padding:20px 24px 36px;box-sizing:border-box}\n"
           "header h1{font-size:22px;font-weight:700;margin:0 0 4px}\n"
           ".explainer{color:var(--text-muted);font-size:13px;margin:0 0 16px}\n"
           ".card{background:var(--bg-surface);border:1px solid var(--border-hairline);border-radius:10px;padding:12px 14px}\n"
           ".kpis{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:12px;margin-bottom:12px}\n"
           ".kpi .k{font-size:11px;color:var(--text-muted);margin-bottom:6px}\n"
           ".kpi b{font-size:18px;font-variant-numeric:tabular-nums}\n"
           ".kpi span{display:block;font-size:12px;color:var(--text-muted);margin-top:2px}\n"
           ".kpi .bar{height:6px;background:var(--border-hairline);border-radius:3px;margin-top:8px;overflow:hidden}\n"
           ".kpi .bar i{display:block;height:100%;background:#22c55e}\n"
           ".q{display:inline-block;width:16px;height:16px;line-height:16px;text-align:center;"
           "border:1px solid var(--border-strong);border-radius:50%;font-size:11px;color:var(--text-secondary);cursor:help;margin-left:4px}\n"
           "#kpiScopeWrap{display:flex;align-items:center;justify-content:space-between;gap:8px}\n"
           "#showAll{background:var(--border-hairline);color:var(--text-primary);border:1px solid var(--border-strong);border-radius:999px;"
           "font-size:11px;padding:4px 12px;cursor:pointer;white-space:nowrap}\n"
           "#bands{display:flex;flex-wrap:wrap;gap:8px;margin:0 0 12px}\n"
           "#bands .band{position:relative;background:var(--bg-surface);border:1px solid var(--border-hairline);border-radius:10px;"
           "color:var(--text-primary);padding:8px 12px 12px;font-size:12px;cursor:pointer;min-width:110px;text-align:left}\n"
           "#bands .band .bname{display:block;font-weight:600}\n"
           "#bands .band .bcount{display:block;color:var(--text-muted);font-size:11px;font-variant-numeric:tabular-nums}\n"
           "#bands .band .bandbar{position:absolute;left:10px;right:10px;bottom:5px;height:4px;"
           "background:var(--border-hairline);border-radius:2px;overflow:hidden}\n"
           "#bands .band .bandbar i{display:block;height:100%;background:linear-gradient(90deg,#22c55e,#4ade80)}\n"
           "#bands .band.active{outline:2px solid var(--text-primary)}\n"
           "#bands .allbands{border-style:dashed}\n"
           ".controls{display:flex;flex-wrap:wrap;gap:10px;align-items:center;margin-bottom:12px;"
           "background:var(--bg-surface);border:1px solid var(--border-hairline);border-radius:10px;padding:10px 14px;font-size:12px}\n"
           ".controls .search{display:flex;align-items:center;gap:6px}\n"
           "#searchCount{color:var(--text-muted);min-width:70px}\n"
           "#searchClear{background:var(--border-hairline);color:var(--text-primary);border:1px solid var(--border-strong);border-radius:6px;cursor:pointer}\n"
           ".segbtn{background:var(--border-hairline);color:var(--text-muted);border:1px solid var(--border-strong);border-radius:999px;"
           "font-size:12px;padding:5px 14px;cursor:pointer}\n"
           ".segbtn.on{background:#14532d;color:#dcfce7;border-color:#22c55e}\n"
           "#unifiedMatrix{margin:0 0 12px}\n"
           "#unifiedMatrix h2{font-size:15px;margin:0 0 4px}\n"
           "#conformanceSummaryCard{margin:0 0 12px}\n"
           "#conformanceSummaryCard h2{font-size:15px;margin:0 0 4px}\n"
           ".conformance-split{display:grid;"
           "grid-template-columns:minmax(0,1fr) minmax(0,1.15fr);"
           "gap:14px;align-items:stretch;margin:0 0 12px}\n"
           ".conformance-split #conformanceSummaryCard,"
           ".conformance-split #conformanceProgressCard{margin:0}\n"
           "#conformanceProgressCard h2{font-size:15px;margin:0 0 4px}\n"
           "#conformanceProgressCard svg.chart{display:block;width:100%;"
           "height:auto;margin-top:8px}\n"
           ".prog-scale{display:flex;gap:6px;align-items:center;"
           "margin-top:8px}\n"
           ".prog-legend{overflow-x:auto;margin-top:8px}\n"
           ".prog-leg-tbl{width:100%;border-collapse:collapse;font-size:11px}\n"
           ".prog-leg-tbl th,.prog-leg-tbl td{"
           "border:1px solid var(--border-hairline);padding:4px 6px;"
           "text-align:center;vertical-align:middle}\n"
           ".prog-leg-tbl thead th{background:var(--bg-page);"
           "color:var(--text-muted);font-weight:600;white-space:nowrap}\n"
           ".prog-leg-tbl tbody th{text-align:left;white-space:nowrap;"
           "font-family:ui-monospace,SFMono-Regular,Menlo,monospace;"
           "background:var(--bg-page);color:var(--text-primary)}\n"
           ".prog-leg-empty{color:var(--text-muted)}\n"
           ".prog-leg{display:inline-flex;align-items:center;gap:5px;"
           "background:transparent;color:var(--text-primary);"
           "border:1px solid transparent;border-radius:6px;"
           "padding:2px 6px;font-size:11px;cursor:pointer;white-space:nowrap}\n"
           ".prog-leg:hover{border-color:var(--border-strong);"
           "background:var(--bg-page)}\n"
           ".prog-leg[aria-pressed=\"false\"]{opacity:0.42}\n"
           ".prog-leg .psw{display:inline-block;width:9px;height:9px;"
           "border-radius:2px;flex:none}\n"
           ".prog-leg .pstyle{display:inline-block;width:14px;flex:none}\n"
           ".prog-leg b{font-variant-numeric:tabular-nums}\n"
           ".prog-leg .pnm{color:var(--text-muted);"
           "font-variant-numeric:tabular-nums}\n"
           ".prog-empty{color:var(--text-muted);font-size:12px;"
           "border:1px dashed var(--border-strong);border-radius:8px;"
           "padding:18px;text-align:center;margin-top:8px}\n"
           "@media (max-width:960px){.conformance-split{"
           "grid-template-columns:minmax(0,1fr)}}\n"
           ".conformance-tbl{width:100%;border-collapse:collapse;"
           "font-size:12px;margin-top:8px}\n"
           ".conformance-tbl th,.conformance-tbl td{"
           "border:1px solid var(--border-hairline);padding:6px 10px;"
           "text-align:center}\n"
           ".conformance-tbl thead th{background:var(--bg-page);"
           "font-size:11px;color:var(--text-muted)}\n"
           ".conformance-tbl tbody th{text-align:left;font-size:11px;"
           "font-family:ui-monospace,SFMono-Regular,Menlo,monospace;"
           "font-weight:600}\n"
           ".conformance-tbl td b{font-size:15px;display:block;"
           "font-variant-numeric:tabular-nums}\n"
           ".conformance-tbl .csub{display:block;font-size:10px;"
           "color:var(--text-muted);font-variant-numeric:tabular-nums}\n"
           ".conformance-tbl .cdelta{display:block;font-size:10px;"
           "color:#4ade80;font-variant-numeric:tabular-nums}\n"
           ".conformance-tbl .cempty{color:var(--text-muted)}\n"
           "td.c-excellent{background:rgba(34,197,94,0.16)}\n"
           "td.c-good{background:rgba(56,189,248,0.14)}\n"
           "td.c-fair{background:rgba(245,158,11,0.15)}\n"
           "td.c-poor{background:rgba(239,68,68,0.13)}\n"
           "td.c-unrun{background:transparent}\n"
           ".umatrix-scroll{overflow-x:auto;max-width:100%;border:1px solid var(--border-hairline);border-radius:8px}\n"
           ".umatrix-tbl{--u-zoom:1;width:calc(var(--u-zoom, 1) * 100%);min-width:100%;"
           "border-collapse:separate;border-spacing:0;table-layout:fixed}\n"
           ".umatrix-tbl .u-col-label{width:320px}\n"
           ".umatrix-tbl .u-sticky{position:sticky;left:0;width:320px;min-width:320px;"
           "background:var(--bg-surface);z-index:2;border-right:1px solid var(--border-hairline)}\n"
           ".u-corner.u-sticky{z-index:4;font-size:10px;color:var(--text-muted);font-weight:400;"
           "text-align:right;padding:4px 10px 4px 4px}\n"
           ".uhead-row .u-ruler-cell{padding:2px 0;vertical-align:middle}\n"
           ".uhead-row .u-sticky{background:var(--bg-surface)}\n"
           ".uway-row .uway-head{font-weight:700;font-size:13px;color:var(--text-primary);"
           "text-align:left;padding:8px 10px}\n"
           ".uway-row .uway-fill{background:var(--border-hairline)}\n"
           ".uway-row .wayflag{font-weight:400;font-size:11px;color:var(--text-secondary);margin-left:8px}\n"
           ".uway-row .uhost{display:inline-block;font-size:10px;font-weight:600;border-radius:999px;"
           "padding:1px 7px;margin-left:8px;color:var(--text-muted);background:var(--bg-subtle);"
           "border:1px solid var(--border-strong);font-family:ui-monospace,SFMono-Regular,Menlo,monospace}\n"
           ".uway-row .upill{display:inline-block;font-size:10px;font-weight:700;border-radius:999px;"
           "padding:0 8px;margin-left:8px;background:var(--border-hairline);color:var(--text-primary)}\n"
           ".umatrix-tbl tbody{margin:0}\n"
           "tr.urow > th, tr.urow > td{padding:1px 0;vertical-align:middle}\n"
           "tr.uway-row > th, tr.uway-row > td{padding:0}\n"
           "tr.u-stock-divide > th, tr.u-stock-divide > td{border-top:1px dashed var(--border-strong)}\n"
           "tr.urow.target-sep > th, tr.urow.target-sep > td{border-top:1px dashed var(--border-hairline)}\n"
           ".uruler-bands{display:flex;width:100%;font-size:10px;white-space:nowrap;overflow:hidden}\n"
           ".uruler-bands .useg{overflow:hidden;text-overflow:ellipsis;border-left:1px solid var(--border-hairline);padding:0 4px}\n"
           ".urowlabel{font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:10px;"
           "font-weight:400;text-align:left;"
           "font-variant-numeric:tabular-nums;white-space:nowrap;overflow:hidden;"
           "text-overflow:ellipsis;color:var(--text-primary)}\n"
           ".urowlabel .ulabel{color:var(--text-secondary)}\n"
           ".urowlabel .umetrics{color:var(--text-muted)}\n"
           ".urowlabel .uparity{color:var(--text-muted)}\n"
           ".urowlabel .udelta.up{color:#4ade80}\n"
           ".urowlabel .udelta.down{color:#f87171}\n"
           ".urow.is-stock > th{background:rgba(163,230,53,0.08)}\n"
           ".utarget{display:inline-block;font-size:9px;font-weight:700;border-radius:999px;padding:0 7px;margin-right:4px;vertical-align:1px}\n"
           ".ut-stock{background:#a3e635;color:#0b1120}\n"
           ".ut-temurin{background:#38bdf8;color:#0b1120}\n"
           ".ut-graal{background:#f472b6;color:#0b1120}\n"
           ".ut-other{background:var(--border-hairline);color:var(--text-primary)}\n"
           ".ut-none{background:transparent;color:var(--text-muted);border:1px dashed var(--border-strong)}\n"
           ".umuted{color:var(--text-muted)}\n"
           ".ucanvas1{display:block;height:16px;width:100%;image-rendering:pixelated;image-rendering:crisp-edges;"
           "border:1px solid var(--border-hairline);border-radius:4px;cursor:crosshair}\n"
           ".ucanvas{image-rendering:pixelated}\n"
           ".ustock-missing .uawait{height:16px;line-height:16px;font-size:10px;color:var(--text-muted);"
           "border:1px solid var(--border-hairline);border-radius:4px;padding:0 8px;white-space:nowrap;overflow:hidden;"
           "background:repeating-linear-gradient(45deg,transparent,transparent 6px,rgba(148,163,184,0.12) 6px,rgba(148,163,184,0.12) 8px)}\n"
           "#legacyFacet{margin:0 0 12px}\n"
           "#legacyFacet summary{cursor:pointer;font-size:13px}\n"
           ".cfacets{display:flex;flex-wrap:wrap;gap:6px;margin:8px 0}\n"
           ".cbadge{display:inline-block;font-size:11px;color:var(--text-secondary);"
           "background:var(--bg-page);border:1px solid var(--border-hairline);border-radius:999px;padding:2px 10px}\n"
           ".ctable,.xtable{width:100%;border-collapse:collapse;font-size:12px;margin:8px 0}\n"
           ".ctable th,.xtable th{text-align:left;font-size:11px;color:var(--text-muted);font-weight:600;"
           "border-bottom:1px solid var(--border-strong);padding:4px 8px}\n"
           ".ctable td,.xtable td{border-bottom:1px solid var(--border-hairline);padding:5px 8px;vertical-align:top}\n"
           ".csub{font-size:11px;color:var(--text-muted)}\n"
           ".cpill{display:inline-block;font-size:10px;font-weight:700;border-radius:999px;padding:0 8px}\n"
           ".cp-open{background:rgba(239,68,68,0.15);color:#f87171;border:1px solid rgba(239,68,68,0.4)}\n"
           ".cbar{display:block;height:4px;background:var(--border-hairline);border-radius:2px;overflow:hidden;margin-top:4px;min-width:80px}\n"
           ".cbar i{display:block;height:100%;background:#f59e0b}\n"
           ".tchip{display:inline-block;font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:10px;"
           "background:var(--bg-page);border:1px solid var(--border-hairline);border-radius:4px;padding:0 5px;margin:1px 2px 1px 0}\n"
           ".tchip code{font:inherit}\n"
           ".bdots{display:inline-flex;gap:2px;margin-left:5px;vertical-align:1px}\n"
           ".bdot{display:inline-block;width:7px;height:7px;border-radius:50%;border:1px solid transparent;vertical-align:middle}\n"
           ".bdot-pass{background:#22c55e;border-color:#22c55e}\n"
           ".bdot-upass{background:#06b6d4;border-color:#06b6d4}\n"
           ".bdot-xbrok{background:#64748b;border-color:#64748b}\n"
           ".bdot-compile{background:#f59e0b;border-color:#f59e0b}\n"
           ".bdot-fail{background:#ef4444;border-color:#ef4444}\n"
           ".bdot-blocked{background:#a855f7;border-color:#a855f7}\n"
           ".bdot-na{background:transparent;border-color:var(--border-strong)}\n"
           ".tmore{font-size:10px;color:var(--text-muted)}\n"
           ".xcard{background:var(--bg-page);border:1px solid var(--border-hairline);border-radius:8px;padding:8px 10px;margin:8px 0}\n"
           ".xhead{font-size:12px;margin-bottom:4px}\n"
           ".xsub{font-size:11px;color:var(--text-muted)}\n"
           ".xkis{display:flex;flex-wrap:wrap;gap:6px;margin:4px 0 6px}\n"
           ".xkpi{display:inline-block;font-size:11px;background:var(--bg-surface);border:1px solid var(--border-hairline);"
           "border-radius:999px;padding:2px 10px}\n"
           ".xk-reg{border-color:rgba(239,68,68,0.5);color:#f87171}\n"
           ".xk-fix{border-color:rgba(34,213,238,0.5);color:#22d3ee}\n"
           ".xtrans{font-size:11px;color:var(--text-muted);margin:2px 0 4px}\n"
           "#onlyStock{background:var(--border-hairline);color:var(--text-muted);border:1px solid var(--border-strong);border-radius:999px;"
           "font-size:12px;padding:5px 14px;cursor:pointer}\n"
           "#onlyStock.on{background:#14532d;color:#dcfce7;border-color:#22c55e}\n"
           "#raster{image-rendering:pixelated;border:1px solid var(--border-hairline);border-radius:6px;cursor:crosshair;max-width:100%}\n"
           "#badges{font-size:12px;margin:0 0 12px;color:var(--text-muted)}\n"
           ".badge{display:inline-block;margin:1px 2px;padding:1px 8px;border-radius:8px;font-size:11px}\n"
           ".broken{background:#f59e0b;color:#0f172a}\n"
           ".fragile{background:#a855f7;color:#fff}\n"
           ".extra{background:#06b6d4;color:#0f172a}\n"
           "#legend{font-size:12px;margin:0 0 12px;padding:10px 14px;background:var(--bg-surface);"
           "border:1px solid var(--border-hairline);border-radius:10px}\n"
           ".legitem{white-space:nowrap;margin-right:12px}\n"
           ".legitem .legcount{font-variant-numeric:tabular-nums}\n"
           ".legsplit{color:var(--text-muted);margin:0 8px 0 16px}\n"
           ".legitem.fine .legcount{color:var(--text-muted);font-weight:400}\n"
           "#howto{margin:0 0 12px}\n"
           "#howto summary{cursor:pointer;font-size:13px}\n"
           "#howto summary span{color:var(--text-muted);font-size:12px}\n"
           ".howto-cols{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:4px 24px;"
           "font-size:12px;color:var(--text-secondary);margin-top:8px}\n"
           ".howto-cols ul{margin:6px 0;padding-left:18px}\n"
           ".howto-cols li{margin:2px 0}\n"
           "#clusterPanel{margin:0 0 12px}\n"
           "#clusterPanel summary{cursor:pointer;font-size:13px}\n"
           "#clusterPanel summary span{color:var(--text-muted);font-size:12px}\n"
           "#crossFacetPanel{margin:0 0 12px}\n"
           "#crossFacetPanel summary{cursor:pointer;font-size:13px}\n"
           "#crossFacetPanel summary span{color:var(--text-muted);font-size:12px}\n"
           ".cluster-facets{font-size:12px;color:var(--text-secondary)}\n"
           ".cluster-facets ul,.clusters{margin:6px 0;padding-left:18px;font-size:12px;color:var(--text-secondary)}\n"
           ".clusters li{margin:3px 0}\n"
           ".cluster-eg{display:block;color:var(--text-muted);font-size:11px;"
           "font-family:ui-monospace,SFMono-Regular,Menlo,monospace;overflow-wrap:anywhere}\n"
           ".cluster-empty{font-size:12px;color:#a3e635}\n"
           "@media (max-width:900px){.howto-cols{grid-template-columns:minmax(0,1fr)}}\n"
           ".swatch{display:inline-block;width:12px;height:12px;margin-right:4px;vertical-align:-1px;border:1px solid #64748b;border-radius:2px}\n"
           "#matrixWrap{display:flex;align-items:flex-start;gap:8px;background:var(--bg-surface);"
           "border:1px solid var(--border-hairline);border-radius:10px;padding:12px}\n"
           "#rowlabels{display:flex;flex-direction:column;width:96px;flex:0 0 96px;overflow:hidden}\n"
           ".rowlabel{font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:10px;"
           "font-variant-numeric:tabular-nums;white-space:nowrap;overflow:hidden;color:var(--text-primary);cursor:default}\n"
           ".rowlabel.basediv{color:#a3e635}\n"
           ".rowgap{height:4px}\n"
           ".stockpill{display:inline-block;font-size:9px;color:#0b1120;background:#a3e635;"
           "border-radius:999px;padding:0 6px;margin-left:4px;vertical-align:1px}\n"
           ".hint{color:#64748b;font-size:11px;margin:8px 2px 0}\n"
           "#tip{position:fixed;display:none;z-index:50;max-width:460px;background:var(--bg-page);"
           "border:1px solid var(--border-strong);border-radius:8px;box-shadow:0 8px 24px rgba(0,0,0,.55);"
           "padding:10px 12px;font-size:12px;line-height:1.45;pointer-events:none}\n"
           ".tip-head{display:flex;align-items:center;gap:6px;margin-bottom:6px}\n"
           ".tip-test{font-family:ui-monospace,Menlo,monospace;font-weight:700;color:var(--text-primary);overflow-wrap:anywhere}\n"
           ".tip-runner{font-size:10px;color:var(--text-secondary);border:1px solid var(--border-strong);border-radius:999px;padding:0 7px}\n"
           ".tip-row{display:flex;align-items:center;gap:6px;margin:3px 0;color:var(--text-secondary)}\n"
           ".tip-row b{color:var(--text-primary);font-variant-numeric:tabular-nums}\n"
           ".tip-trend{display:flex;gap:4px;margin:6px 0}\n"
           ".trend{display:inline-block;width:14px;height:14px;border-radius:3px;border:1px solid #64748b}\n"
           ".trend.ring{outline:2px solid var(--text-primary);outline-offset:1px}\n"
           ".tip-commit{display:flex;flex-direction:column;gap:2px;margin:6px 0;color:var(--text-primary)}\n"
           ".tip-subject{white-space:normal;overflow-wrap:anywhere;color:var(--text-secondary)}\n"
           ".tip-ts{color:var(--text-muted);font-size:11px}\n"
           ".tip-summary{margin-top:6px;color:var(--text-primary);font-variant-numeric:tabular-nums}\n"
           ".sw{display:inline-block;width:12px;height:12px;border:1px solid #64748b;border-radius:2px}\n"
           "#compLegend .compleg{white-space:nowrap;font-variant-numeric:tabular-nums}\n"
           "#compLegend .compleg b{color:var(--text-primary)}\n"
           "#compositionChart{display:block}\n"
           ".comp-row{display:flex;align-items:center;gap:6px;margin:2px 0;color:var(--text-secondary)}\n"
           ".comp-row b{margin-left:auto;color:var(--text-primary);font-variant-numeric:tabular-nums}\n"
           ".comp-summary-src{font-size:10px;color:var(--text-muted);margin:8px 0 2px}\n"
           ".comp-summary-pre{max-width:440px;white-space:pre-wrap;font-size:11px;line-height:1.35;"
           "font-variant-numeric:tabular-nums;background:var(--bg-page);border:1px solid var(--border-strong);"
           "border-radius:6px;padding:6px 8px;margin:0;color:var(--text-primary);"
           "font-family:ui-monospace,SFMono-Regular,Menlo,monospace;overflow-wrap:anywhere}\n"
           "select,input{background:var(--bg-page);color:var(--text-primary);border:1px solid var(--border-strong);border-radius:6px;padding:4px 8px;font-size:12px}\n"
           "@media (max-width:900px){.kpis{grid-template-columns:repeat(2,minmax(0,1fr))}}\n"
           "</style>\n</head>\n<body>\n"
           "<script>try{var s=null;try{s=localStorage.getItem('ghc_jvm_theme')}catch(e){}\n"
           "if(s){document.documentElement.setAttribute('data-theme',s)}}catch(e){}try{if(location.protocol!=='file:')document.documentElement.setAttribute('data-live','1')}catch(e){}</script>\n"
           + _render_cockpit_nav("testsuite") + "\n"
           "<div class=\"page cockpit-page\">\n"
           "<header class=\"cockpit-header\"><h1>" + html.escape(title) + "</h1>\n"
           "<p class=\"explainer sub\">Each pixel column is one upstream GHC 9.14 test "
           "in the catalog (<b>%d total</b>); each row is one commit from oldest to newest "
           "(oldest at the top). Because upstream <code>.T</code> specs gate tests by "
           "<b>way</b> (<code>only_ways</code>/<code>omit_ways</code>), <b>platform</b> "
           "(Windows/Linux/x86-only tests skip on <b>aarch64-darwin</b>), and "
           "<b>compiler capabilities</b> (<code>req_profiling</code>, <code>req_dynamic</code>, "
           "etc.), each way executes a different eligible subset <b>M</b> (e.g. ~8,535 in "
           "<code>normal</code>, ~5,232 in <code>optasm</code>, ~2,436 in <code>ghci</code>, "
           "~1,870 in <code>threaded1/2</code>); skipped/disabled tests are shown neutrally "
           "and never inflate pass rates (<code>N/M</code> counts only eligible tests run). "
           "The top pinned <b>stock</b> row is the stock-GHC baseline: greener rows mean "
           "closer to stock parity. Hover any pixel or commit hash for details "
           "(<b>x86_64-linux</b> matrix planned).</p></header>\n" % ntests
           + howto_html()
           + "<div class=\"kpis\">\n"
           "<div class=\"card kpi\"><div class=\"k\" title=\"Green pixels in "
           "the newest commit row of the current view. Filtering, searching, "
           "or switching Target x Way updates this number live.\">Latest "
           "Pass Rate</div>"
           "<div id=\"kpiPass\"><b>%s / %s</b><span>%.1f%%</span></div>"
           "<div class=\"bar\"><i id=\"kpiPassBar\" style=\"width:%.1f%%\"></i></div></div>\n"
           % ("%d" % passed, "%d" % total, pass_pct, pass_pct)
           + "<div class=\"card kpi\"><div class=\"k\">Stock GHC Parity"
           "<span class=\"q\" title=\"Standalone .T execution leaves Makefile/GHCi/stage2 "
           "recipes BLOCKED, so stock is the apples-to-apples runnable ceiling, "
           "not full make-validate parity.\">?</span></div>"
           "<div id=\"kpiParity\"><b>%.1f%%</b><span>of %d stock-passing</span></div></div>\n"
           % (parity_pct, parity_denom)
           + "<div class=\"card kpi\"><div class=\"k\" title=\"+N tests turned "
           "green since the previous commit row; -N stopped being green. "
           "Net progress is + minus -.\">Latest Commit</div>"
           "<div id=\"kpiCommit\"><b>%s</b><span>%s</span>"
           "<b>+%d / -%d</b><span>greening vs prior</span></div></div>\n"
           % (html.escape(latest_hash), html.escape(latest_subject),
              delta_g, delta_r)
           + "<div class=\"card kpi\"><div class=\"k\">Current View / Scope</div>"
           "<div id=\"kpiScopeWrap\"><div id=\"kpiScope\"><b>All %d bands</b>"
           "<span>%s tests</span>"
           "<span title=\"%s\">%s</span></div>"
           "<button id=\"showAll\" style=\"display:none\">Show All</button>"
           "</div></div>\n" % (nbands, "%d" % ntests,
                               html.escape(way_tooltip(_dway),
                                           quote=True),
                               html.escape(facet_display_label(_dtarget,
                                                               _dway)))
           + "</div>\n"
           + legend_html(counts)
           + "<div id=\"badges\">"
           "<span class=\"badge broken\" title=\"tests gated expect_broken/expect_broken_for\">"
           "broken " + str(badges["broken"]) + "</span>"
           "<span class=\"badge fragile\" title=\"tests gated fragile\">"
           "fragile " + str(badges["fragile"]) + "</span>"
           "<span class=\"badge extra\" title=\"tests with extra_ways markers\">"
           "extra-opts " + str(badges["extra_opts"]) + "</span></div>\n"
           + "<div class=\"conformance-split\">\n"
           + conformance_summary_card_html(catalog, runs_data)
           + conformance_progress_card_html(catalog, runs_data)
           + "</div>\n"
           + cluster_html
           + cross_html
           + timing_correlation_html(runs_data)
           + "<nav id=\"bands\" aria-label=\"Band filter\">" + chips + "</nav>\n"
           "<div class=\"controls\">\n"
           "<label>Target × Way <select id=\"facet\"></select></label>\n"
           "<label class=\"search\">Search test <input id=\"search\" "
           "placeholder=\"T12345 or suite:name\"><span id=\"searchCount\"></span>"
           "<button id=\"searchClear\" style=\"display:none\" title=\"Clear search\">×</button></label>\n"
           "<button id=\"onlyStock\" aria-pressed=\"false\">Only stock-passing "
           "(%d)</button>\n" % parity_denom
           + "<label>Highlight newly green <select id=\"highlight\">"
           "<option value=\"off\">Off</option>"
           "<option value=\"vs prior row\">vs prior</option>"
           "<option value=\"vs stock\">vs stock</option></select></label>\n"
           "<label>XOR diff <select id=\"difffacet\"></select></label>\n"
           "<span role=\"group\" aria-label=\"Unified matrix outcome mode\">"
           "<button id=\"modeAll\" class=\"segbtn on\" aria-pressed=\"true\" "
           "title=\"Show every unified-matrix cell at full strength\">"
           "All Outcomes</button> "
           "<button id=\"modeDiff\" class=\"segbtn\" aria-pressed=\"false\" "
           "title=\"Dim cells matching the way stock oracle; flag stock-only "
           "failures and JVM-only passes\">Diff vs Stock Oracle</button></span>\n"
           "</div>\n"
           + _composition_card_html(catalog, runs_data)
           + unified_section_html(catalog, runs_data)
           + "<details id=\"legacyFacet\" class=\"card\">\n"
           "<summary><b>Single-Facet Matrix</b> "
           "<span>legacy per-facet view (kept for drilldown; the unified "
           "matrix above is the primary visual)</span></summary>\n"
           "<div id=\"matrixWrap\"><div id=\"rowlabels\"></div>"
           "<canvas id=\"raster\"></canvas></div>\n"
           "<p class=\"hint\">Hover any pixel or commit hash for details · "
           "Click a band to zoom · Esc to reset</p>\n"
           "</details>\n"
           + "<div id=\"tip\" role=\"tooltip\"></div>\n"
           "</div>\n"
           "<script>\nwindow.PIXEL_MATRIX = " + data + ";\n</script>\n"
           "<script>\n" + VIEWER_JS + _PROGRESS_JS + "</script>\n"
           "<script>\n" + _theme_toggle_js() + "\n</script>\n"
           "<script>\n" + _redact_toggle_js() + "\n</script>\n"
           "<script>\n" + _live_client_js() + "\n</script>\n"
           "<script>\n" + _annotate_client_js() + "\n</script>\n</body>\n</html>\n")
    return doc


# --------------------------------------------------------------------------
# CLI
# --------------------------------------------------------------------------

def _resolve_ingest_commit(commit, target=None):
    """Resolve --commit for --from-runtests: auto-resolve git HEAD, refuse UNKNOWN."""
    if commit is not None:
        cleaned = str(commit).strip()
        if cleaned.upper() == "UNKNOWN":
            raise ValueError(
                "refusing UNKNOWN commit; pass --commit <sha-or-release> "
                "or omit to auto-resolve git HEAD"
            )
        if cleaned:
            return cleaned
    try:
        out = subprocess.run(
            ["git", "rev-parse", "--short", "HEAD"],
            capture_output=True, text=True, timeout=10, check=False,
        )
        sha = (out.stdout or "").strip()
        if out.returncode == 0 and sha:
            return sha
    except OSError:
        pass
    if target and str(target).strip().lower() == "stock":
        return "stock-ghc-9.14.1"
    raise ValueError(
        "could not resolve --commit from git HEAD; pass --commit explicitly"
    )


def cmd_ingest(args):
    shard_paths = list(getattr(args, "from_runtests_shard", None) or [])
    has_runtests = args.from_runtests is not None or bool(shard_paths)
    if getattr(args, "no_runtests_summary", False) and args.runtests_summary:
        raise SystemExit(
            "ingest: --no-runtests-summary conflicts with --runtests-summary")
    if args.from_runtests is not None and (not args.target or not args.way):
        raise SystemExit("ingest: --from-runtests requires --target and --way")
    if shard_paths and (not args.target or not args.way):
        raise SystemExit(
            "ingest: --from-runtests-shard requires --target and --way")
    if (getattr(args, "source_way", None) is not None and not has_runtests):
        raise SystemExit("ingest: --source-way requires --from-runtests")
    tmpd = None
    try:
        runtests_junit = args.from_runtests
        if shard_paths:
            # Shard JUnits merge into one deterministic document first
            # (see Note [Shard JUnit merge (w254-03)]): the merged run
            # ingests as a single full run, never as partial columns.
            tmpd = tempfile.TemporaryDirectory(prefix="pixel-merge-")
            merged = str(Path(tmpd.name) / "merged-junit.xml")
            inputs = (([args.from_runtests] if args.from_runtests else [])
                      + shard_paths)
            merge_shard_junits(inputs, merged)
            runtests_junit = merged
        resolved_commit = (
            _resolve_ingest_commit(args.commit, args.target)
            if has_runtests
            else (args.commit or "UNKNOWN")
        )
        runs = build_runs(args.catalog, ledger_path=args.ledger,
                          campaign_path=args.campaign, stock_path=args.stock,
                          matrix_run_paths=args.matrix_run,
                          runtests_junit=runtests_junit,
                          runtests_summary=args.runtests_summary,
                          target=args.target, way=args.way,
                          commit=resolved_commit,
                          source_way=getattr(args, "source_way", None),
                          merge_store_paths=args.merge_store,
                          allow_sibling_summary=not getattr(
                              args, "no_runtests_summary", False)
                          and not shard_paths)
    except ValueError as exc:
        raise SystemExit("ingest: %s" % exc)
    finally:
        if tmpd is not None:
            tmpd.cleanup()
    out = Path(args.out)
    if out.is_file():
        # Merge into the existing store instead of clobbering it: the
        # multi-way stock workflow ingests normal/optasm/O2 successively
        # into one store, and re-ingesting the same evidence must be
        # idempotent (same run_id replaces in place).  Fail closed when
        # the existing file is not a compatible run store.
        try:
            existing = json.loads(out.read_text(encoding="utf-8"))
        except (OSError, ValueError) as exc:
            raise SystemExit("ingest: cannot merge into existing %s: %s"
                             % (args.out, exc))
        if (not isinstance(existing, dict)
                or not isinstance(existing.get("runs"), list)):
            raise SystemExit("ingest: existing %s is not a run store "
                             "(object with a runs list)" % args.out)
        if existing.get("schema") != SCHEMA:
            raise SystemExit("ingest: existing %s has schema %r, want %r"
                             % (args.out, existing.get("schema"), SCHEMA))
        if existing.get("catalog_sha256") != runs["catalog_sha256"]:
            raise SystemExit(
                "ingest: existing %s came from a different catalog "
                "revision; move it aside or re-ingest from scratch"
                % args.out)
        incoming_ids = {r.get("run_id") for r in runs["runs"]}
        # Lane W183: a same-run_id replacement must never silently drop
        # recorded columns.  A partial/truncated re-ingest (sharded
        # JUnit carrying fewer outcomes than the stored run) used to
        # clobber prior green cells with exit 0; refuse it loudly so
        # the operator re-ingests the full evidence instead.
        existing_by_id = {r.get("run_id"): r for r in existing["runs"]
                          if isinstance(r, dict)}
        for r in runs["runs"]:
            prev = existing_by_id.get(r.get("run_id"))
            if isinstance(prev, dict):
                lost = (set((prev.get("outcomes") or {}))
                        - set((r.get("outcomes") or {})))
                if lost:
                    raise SystemExit(
                        "ingest: refusing to replace run %r: incoming "
                        "evidence drops %d recorded columns (%s%s); "
                        "re-ingest the full evidence under the same "
                        "commit/target/way or ingest under a new one"
                        % (r.get("run_id"), len(lost),
                           ", ".join(sorted(lost)[:12]),
                           "" if len(lost) <= 12 else ", ..."))
        merged = [r for r in existing["runs"]
                  if r.get("run_id") not in incoming_ids]
        merged.extend(runs["runs"])
        merged.sort(key=lambda r: (r.get("timestamp", ""),
                                   r.get("commit", ""),
                                   r.get("run_id", "")))
        runs["runs"] = merged
    out.write_text(json.dumps(runs, separators=(",", ":")),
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
    # Lane W183: cross-facet requests resolve through the same
    # canonical way keys the ingestor stores (``O1`` -> ``opt``), so a
    # ``diff-facets --way-a opt --way-b O1`` compares one lane against
    # itself loudly instead of diffing two spellings of the same facet
    # as if they were distinct lanes.  Unknown ways fail closed here
    # (they can never match a stored facet); identical facets are
    # refused instead of rendering a vacuous all-same PNG.
    try:
        way_a = validate_facet_way(args.way_a, label="--way-a")
        way_b = validate_facet_way(args.way_b, label="--way-b")
    except ValueError as exc:
        raise SystemExit("diff-facets: %s" % exc)
    if (args.target_a, way_a) == (args.target_b, way_b):
        raise SystemExit("diff-facets: identical facets %s/%s; pass two "
                         "distinct target/way pairs" % (args.target_a,
                                                         way_a))
    a = facet_runs(runs_data["runs"], args.target_a, way_a)
    b = facet_runs(runs_data["runs"], args.target_b, way_b)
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
    try:
        catalog, runs_data = _load_both(args)
    except (OSError, ValueError) as exc:
        raise SystemExit("render-html: cannot load inputs, refusing to "
                         "render: %s" % exc)
    try:
        from analyze_pixel_clusters import analyze, MissingBaselineError
    except ImportError as exc:
        raise SystemExit("render-html: cannot load cluster analyzer: %s"
                         % exc)
    # Explicitly requested pairs fail closed on unknown facets; the
    # default renders the canonical pairs present in this store and
    # merely notes the skipped ones (e.g. jvm-graal on stores without
    # that facet).
    requested = list(getattr(args, "compare_facets", None) or ())
    if requested:
        specs, skipped = tuple(requested), ()
    else:
        specs, skipped = auto_cross_specs(runs_data)
    try:
        cluster_report = analyze(args.runs, args.catalog,
                                 compare_facets=specs)
        unavailable_reason = "no analysis payload"
        cross_facets = cluster_report.get("cross_facets", [])
        cross_reason = "no cross-facet comparison computed"
    except MissingBaselineError:
        # A well-formed store without a stock baseline still renders:
        # the pixel raster needs no baseline, and the cluster panel
        # names exactly what is missing instead of fabricating parity.
        # The cross-facet matrix needs no baseline either, so compute
        # it directly; unknown explicitly-requested facets still fail
        # closed here.
        cluster_report, unavailable_reason = None, \
            "missing stock baseline"
        try:
            from analyze_pixel_clusters import (load_store,
                                                compute_cross_facets)
            cross_facets = compute_cross_facets(
                load_store(args.runs)["runs"], specs)
        except ValueError as exc:
            raise SystemExit("render-html: refusing to render "
                             "cross-facet matrix: %s" % exc)
        cross_reason = "no analysis payload"
    except ValueError as exc:
        raise SystemExit("render-html: corrupt run store, refusing to "
                         "render clusters: %s" % exc)
    Path(args.out).write_text(render_html(
        catalog, runs_data, title=args.title,
        cluster_report=cluster_report,
        cluster_unavailable_reason=unavailable_reason,
        cross_facets=cross_facets,
        cross_unavailable_reason=cross_reason,
        cross_skipped=skipped), encoding="utf-8")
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


def cmd_reconcile_catalog(args):
    try:
        store = json.loads(Path(args.runs).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise SystemExit("reconcile-catalog: cannot load store %s: %s"
                         % (args.runs, exc))
    try:
        old_catalog, _old_by_id = _load_catalog_strict(args.old_catalog)
        new_catalog, _new_by_id = _load_catalog_strict(args.catalog)
    except ValueError as exc:
        raise SystemExit("reconcile-catalog: %s" % exc)
    old_sha, new_sha = _file_sha256(args.old_catalog), _file_sha256(args.catalog)
    try:
        result = reconcile_catalog_store(store, old_catalog, new_catalog,
                                         old_sha, new_sha)
    except ValueError as exc:
        raise SystemExit("reconcile-catalog: refusing to re-stamp: %s" % exc)
    Path(args.out).write_text(json.dumps(result["store"],
                                         separators=(",", ":")),
                              encoding="utf-8")
    report = result["report"]
    print("runs=%d referenced=%d added=%d scope_notes=%d enriched=%d "
          "stamped=%s out=%s"
          % (report["runs"], report["referenced"], len(report["added"]),
             len(report["notes"]["way_scope_changed"]),
             len(report["notes"]["runner_input_enriched"]),
             new_sha[:12], args.out))


# Note [ghc-ng artifact expectations]
# ADR 0034 is a read-only projection. It must never feed expectation
# classification, normalizers, ingest, raster colors or support counts.
_EXPECTATIONS = Path(__file__).resolve().parents[1] / "docs/testing/ghc-ng-expectations.json"


def _unique_members(pairs):
    result = {}
    for key, value in pairs:
        if key in result:
            raise ValueError(f"duplicate JSON member {key!r}")
        result[key] = value
    return result


def artifact_contracts(catalog_path, overlay_path=_EXPECTATIONS):
    """Validate the exact reviewed scope before looking at any run result."""
    spec = json.loads(Path(overlay_path).read_bytes(), object_pairs_hook=_unique_members)
    data = Path(catalog_path).read_bytes()
    digest = hashlib.sha256(data).hexdigest()
    if (not isinstance(spec, dict) or set(spec) != {
            "schema", "adr", "catalog_sha256", "source_sha256", "targets", "way", "contracts"}
            or type(spec["schema"]) is not int or spec["schema"] != 1
            or spec["adr"] != "0034" or spec["catalog_sha256"] != digest
            or spec["targets"] != ["temurin-jar", "graal-jar"] or spec["way"] != "normal"
            or not isinstance(spec["source_sha256"], str)
            or not re.fullmatch("[a-f0-9]{64}", spec["source_sha256"])):
        raise ValueError("stale catalog or invalid ADR 0034 overlay")
    catalog = json.loads(data, object_pairs_hook=_unique_members)
    if catalog.get("ghc_source") != "pinned-ghc-9.14":
        raise ValueError("wrong GHC source profile")
    eligible = {t["id"]: t for t in catalog["tests"]
                if t.get("s") == "perf/size" and t.get("e") == "upstream_perf_stat_only"
                and t.get("f") == "testsuite/tests/perf/size/all.T"}
    contracts = spec["contracts"]
    actions = {"module-jar": "compile", "executable-jar": "compile_artifact",
               "gzip-jar": "multimod_compile", "boot-archive": "static_stats",
               "package-archive": "static_stats"}
    if not isinstance(contracts, dict) or contracts.keys() != actions.keys():
        raise ValueError("unknown or missing artifact contract")
    by_id = {}
    for contract, ids in contracts.items():
        if not isinstance(ids, list) or not ids:
            raise ValueError(f"empty or malformed contract {contract}")
        for test_id in ids:
            if not isinstance(test_id, str) or test_id not in eligible or test_id in by_id:
                raise ValueError(f"duplicate or out-of-scope artifact ID {test_id!r}")
            if (eligible[test_id]["r"] != actions[contract]
                    or (test_id == "perf/size:libdir") != (contract == "boot-archive")):
                raise ValueError(f"wrong artifact contract for {test_id}")
            by_id[test_id] = contract
    if len(by_id) != 70 or by_id.keys() != eligible.keys():
        raise ValueError("incomplete ADR 0034 coverage")
    return spec, by_id


def artifact_report(catalog_path, runs_path, target, way, commit):
    spec, by_id = artifact_contracts(catalog_path)
    if target not in spec["targets"] or way != spec["way"]:
        raise ValueError("ADR 0034 does not cover this target and way")
    store = json.loads(Path(runs_path).read_bytes(), object_pairs_hook=_unique_members)
    if (not isinstance(store, dict) or type(store.get("schema")) is not int
            or store["schema"] != 1 or store.get("catalog_sha256") != spec["catalog_sha256"]
            or not isinstance(store.get("runs"), list)):
        raise ValueError("invalid or stale Pixel store")
    matches = [r for r in store["runs"] if isinstance(r, dict)
               and (r.get("target"), r.get("way"), r.get("commit")) == (target, way, commit)]
    if not commit or len(matches) != 1 or not isinstance(matches[0].get("outcomes"), dict):
        raise ValueError("need one exact target, way and commit with recorded outcomes")
    outcomes = matches[0]["outcomes"]
    entries = []
    for test_id, contract in sorted(by_id.items()):
        if test_id in outcomes:
            canonical_status(outcomes[test_id])  # Validate without dropping sub-statuses.
        entries.append({"id": test_id, "upstream": outcomes.get(test_id),
                        "artifact_contract": contract})
    return {"adr": spec["adr"], "catalog_sha256": spec["catalog_sha256"],
            "target": target, "way": way, "commit": commit, "entries": entries}


def cmd_expectations(args):
    try:
        result = artifact_report(args.catalog, args.runs, args.target, args.way, args.commit)
    except (ValueError, OSError) as exc:
        raise SystemExit(f"expectations: {exc}") from exc
    print(json.dumps(result, indent=2))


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
    p.add_argument("--merge-store", default=None, action="append",
                   metavar="RUNS_JSON",
                   help="already-built run-store JSON to merge in "
                        "(repeatable); schema and catalog revision must "
                        "match, runs deduplicate by run_id with "
                        "same-id evidence from this invocation winning")
    p.add_argument("--from-runtests", default=None, metavar="JUNIT_XML",
                   help="upstream runtests.py JUnit XML for one "
                        "(target, way) run (requires --target/--way)")
    p.add_argument("--from-runtests-shard", default=None, action="append",
                   metavar="JUNIT_XML",
                   help="shard JUnit XML from a --shard K/N run "
                        "(repeatable; shards merge deterministically via "
                        "merge_shard_junits and ingest as one full run; "
                        "requires --target/--way)")
    p.add_argument("--runtests-summary", default=None, metavar="SUMMARY_TXT",
                   help="upstream runtests.py --summary-file text "
                        "(requires --from-runtests)")
    p.add_argument("--no-runtests-summary", action="store_true",
                   help="disable sibling summary.txt auto-discovery so merged "
                        "shard ingests never inherit a stale summary")
    p.add_argument("--target", default=None,
                   help="matrix target label for --from-runtests")
    p.add_argument("--way", default=None,
                   help="matrix way label for --from-runtests")
    p.add_argument("--source-way", default=None, metavar="WAY",
                   help="evidence way label inside --from-runtests JUnit/"
                        "summary (default: --way; pass --source-way normal "
                        "with --way opt/O2 for single-way opt/O2 runs "
                        "whose evidence is labeled normal)")
    p.add_argument("--commit", default=None,
                   help="implementation commit for --from-runtests "
                        "(default: auto-resolved git HEAD; UNKNOWN refused)")
    p.add_argument("--out", required=True,
                   help="run store to write; when the file already holds "
                        "a compatible store, new runs merge in (same "
                        "run_id replaces, else appended chronologically)")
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
    p.add_argument("--compare-facets", action="append", default=None,
                   metavar="BASE=OTHER",
                   help="cross-facet differential pair as "
                   "target/way=target/way (repeatable; default: canonical "
                   "normal-vs-O2 and normal-vs-graal pairs present in the "
                   "store; unknown facets fail closed)")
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

    p = sub.add_parser("reconcile-catalog",
                       help="re-stamp a run store to a strictly additive "
                            "catalog revision (fail closed otherwise)")
    p.add_argument("--runs", required=True,
                   help="run store to re-stamp (read-only; written to --out)")
    p.add_argument("--catalog", required=True,
                   help="new (additive) catalog revision")
    p.add_argument("--old-catalog", required=True,
                   help="catalog revision the store was stamped with")
    p.add_argument("--out", required=True,
                   help="re-stamped run store to write; verdicts preserved "
                        "verbatim, only catalog_sha256 changes")
    p.set_defaults(func=cmd_reconcile_catalog)

    p = sub.add_parser("expectations", help="show ADR 0034 artifact contracts beside raw outcomes")
    for option in ("catalog", "runs", "target", "way", "commit"):
        p.add_argument("--" + option, required=True)
    p.set_defaults(func=cmd_expectations)

    p = sub.add_parser("stats", help="scoreboard per facet")
    p.add_argument("--catalog", required=True)
    p.add_argument("--runs", required=True)
    p.set_defaults(func=cmd_stats)

    args = parser.parse_args(argv)
    args.func(args)


if __name__ == "__main__":
    main()
