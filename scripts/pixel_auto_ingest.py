#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Automated remote-pixel ``junit.xml`` auto-ingest (Slice A2).

Pulls one upstream ``runtests.py`` JUnit file from a remote Mac pixel host
(via ``scripts/remote_ssh.py --rsync`` with an explicit timeout, or from a
local path when ``--host local``), validates it fail-closed (well-formed XML
with a non-zero testcase count for the requested way), ingests it into the
longitudinal pixel store (``scripts/testsuite_pixel_matrix.py ingest``),
runs the cluster analyzer when a baseline exists
(``scripts/analyze_pixel_clusters.py``), refreshes every cockpit dashboard
(``scripts/refresh_all_dashboards.py``), and emits one compact JSON document
on stdout plus a 3-line human summary on stderr.

Every subprocess call carries an explicit timeout; remote access always
goes through ``scripts/remote_ssh.py`` (never bare interactive ``ssh``).
"""

from __future__ import annotations

import argparse
import copy
import json
import os
import re
import shutil
import subprocess
import sys
import xml.etree.ElementTree as ET
from pathlib import Path
from typing import Dict, List, NoReturn, Optional

REPO = Path(__file__).resolve().parents[1]
REMOTE_SSH = REPO / "scripts" / "remote_ssh.py"
MATRIX = REPO / "scripts" / "testsuite_pixel_matrix.py"
CLUSTERS = REPO / "scripts" / "analyze_pixel_clusters.py"
REFRESH = REPO / "scripts" / "refresh_all_dashboards.py"
DEFAULT_CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
DEFAULT_STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"

FETCH_TIMEOUT_S = 600
INGEST_TIMEOUT_S = 1200
CLUSTER_TIMEOUT_S = 600
REFRESH_TIMEOUT_S = 1800

# Hermetic-test seams: point the run store / catalog at scratch files via
# the environment (production defaults stay the repo ground-truth paths).
STORE_ENV_VAR = "PIXEL_AUTO_INGEST_STORE"
CATALOG_ENV_VAR = "PIXEL_AUTO_INGEST_CATALOG"

CANONICAL_VARIANTS = frozenset({
    "stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
    "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
})
LEGACY_TARGETS = frozenset({
    "stock-ghc-oracle", "jvm", "jvm-temurin", "jvm-graal",
})
PIXEL_WAYS = frozenset({
    "normal", "optasm", "optllvm", "opt", "O1", "O2", "prof", "profasm",
    "profthreaded", "threaded1", "threaded2", "threaded2_O2",
    "ghci", "ghci-opt", "-O", "-O1",
})

# Note [W180 way normalization]: ``-O``/``-O1`` (raw GHC optimization
# flags) and ``O1`` all name the repo-level optimized way ``opt``
# (``-O1``); the ingestor stores the facet way verbatim, so passing a
# raw spelling through would fork a second ``-O``/``-O1``/``O1`` facet
# next to the ``opt`` facet measuring the same lane (deltas against the
# previous ``opt`` run read zero and the viewer renders two columns for
# one lane).  Mirror ``WAY_ALIASES``/``normalize_way`` in
# ``scripts/run_upstream_runtests.py``: accept every ``PIXEL_WAYS``
# spelling, then canonicalize before validating, tallying, ingesting,
# and reporting, so the stored facet always carries the canonical key.
WAY_ALIASES = {
    "-O": "opt",
    "-O1": "opt",
    "O1": "opt",
    "opt": "opt",
}

# Repo-level optimized/composite ways translated to an upstream primary
# evidence way by ``run_upstream_runtests.py`` (``REPO_LEVEL_DRIVER_WAY_TRANSLATION``):
# the driver passes ``-O1``/``-O2`` via ``ghc_compiler_always_flags`` while
# upstream ``runtests.py`` writes ``normal`` (or ``threaded2``) into JUnit.
REPO_LEVEL_EVIDENCE_WAYS = {
    "opt": "normal",
    "O2": "normal",
    "threaded2_O2": "threaded2",
}


def normalize_way(way: str) -> str:
    """Canonicalize a ``--way`` spelling to its stored facet key.

    ``-O``/``-O1``/``O1``/``opt`` all become ``opt``; every other token
    passes through unchanged for ``validate_args`` to accept or refuse.
    Non-string tokens pass through untouched (validation fails them
    closed).
    """
    if isinstance(way, str) and way in WAY_ALIASES:
        return WAY_ALIASES[way]
    return way


def resolve_source_way(way: str, explicit: Optional[str] = None) -> str:
    """Evidence way for *way*, auto-mapping repo-level ways up front.

    An explicit ``--source-way`` always wins (normalized).  Otherwise
    repo-level optimized ways whose upstream evidence is labeled
    ``normal`` (``O2``/``O1``/``opt`` via :data:`REPO_LEVEL_EVIDENCE_WAYS`,
    after :func:`normalize_way` folds ``O1`` to ``opt``) map to that
    evidence way cleanly -- before validation, tallying, ingest argv
    construction, and dry-run reporting -- instead of a post-hoc
    fallback that mutates the ingest command after the fact.  Every
    other way is its own evidence way.
    """
    if explicit is not None:
        return normalize_way(explicit)
    normalized = normalize_way(way)
    return REPO_LEVEL_EVIDENCE_WAYS.get(normalized, normalized)


def _is_same_file(src: Path, dest: Path) -> bool:
    """True when *src* and *dest* resolve to the same file.

    ``Path.resolve`` folds ``.``/``..`` spellings and symlinks (the
    production ``--host local`` re-ingest of ``--local-dir/junit.xml``
    in place); ``samefile`` additionally catches hardlinks when both
    paths exist.  Copying a file onto itself raises
    :class:`shutil.SameFileError`, so callers skip the copy instead.
    """
    try:
        if src.resolve() == dest.resolve():
            return True
    except (OSError, RuntimeError):
        pass
    try:
        return src.exists() and dest.exists() and os.path.samefile(src, dest)
    except OSError:
        return False


def canonical_variant(variant: str) -> str:
    """Canonical stored-matrix label for a ``--variant`` key.

    Mirrors ``canonical_matrix_target`` in
    ``scripts/testsuite_pixel_matrix.py``: the legacy
    ``"stock-ghc-oracle"`` label canonicalizes to ``"stock"`` (the
    ingestor stores it canonicalized), so pre/post facet lookups must
    compare canonical labels or deltas against a ``stock`` run read
    zero.  Every other key passes through unchanged.
    """
    if variant == "stock-ghc-oracle":
        return "stock"
    return variant


# Upstream JUnit testcase name: ``<testname>(<way>)``; the ``classname``
# attribute repeats the way, never the suite directory.  Mirrors
# ``_TESTCASE_NAME_RE`` in ``scripts/testsuite_pixel_matrix.py`` so the
# pre-ingest tally filters the same evidence population the ingestor
# stores for one facet.
_TESTCASE_NAME_RE = re.compile(r"^(?P<test>.+)\((?P<way>[^()]+)\)\s*$")

# Exactly the XML-1.0-illegal ASCII control bytes stripped by
# ``_read_sanitized_junit_bytes`` in
# ``scripts/testsuite_pixel_matrix.py`` (see Note [JUnit control-byte
# sanitization] there): upstream ``runtests.py`` embeds raw compiler
# output (e.g. ANSI color escapes re-enabled by a per-test
# ``-fdiagnostics-color=always``) verbatim in ``<failure>`` text, and a
# strict parse would fail-closed a whole 65k-test run for a few dirty
# bytes the ingestor itself accepts.  Sanitization never invents
# structure: it only deletes bytes no well-formed XML 1.0 document may
# contain, so truncated tags, mismatched tags, and wrong roots still
# fail closed below exactly as before.
_JUNIT_ILLEGAL_BYTES_RE = re.compile(rb"[\x00-\x08\x0b\x0c\x0e-\x1f]")


def _local(tag: object) -> str:
    """Local element name with any ``{namespace}`` prefix stripped.

    Upstream ``runtests.py`` emits bare tags, but a namespaced producer
    (``<testsuites xmlns=...>``) must validate on its local names, not
    fail closed as a wrong root or tally zero testcases.
    """
    text = tag if isinstance(tag, str) else ""
    return text.rsplit("}", 1)[-1] if "}" in text else text


def fail(message: str) -> NoReturn:
    raise SystemExit("pixel_auto_ingest: error: " + message)


def build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(
        description="Pull a remote pixel junit.xml and ingest it.")
    parser.add_argument("--from-queue-state", default=None,
                        help="remote_queue state JSON; auto-ingest every "
                             "complete N/N shard triple in it (W294)")
    parser.add_argument("--store", default=None,
                        help="run store override (default: "
                             "$PIXEL_AUTO_INGEST_STORE or the repo store)")
    parser.add_argument("--host", required=False, default=None,
                        help="'local' or a remote pixel host "
                             "(e.g. darwin-3, aarch64-darwin-4.lan)")
    parser.add_argument("--remote-junit", default=None,
                        help="junit.xml path on the host "
                             "(local path when --host local; required "
                             "unless --shard-xml is given)")
    parser.add_argument("--shard-xml", action="append", default=None,
                        metavar="JUNIT_XML",
                        help="shard junit.xml path on the host "
                             "(repeatable; local path when --host local; "
                             "shards merge deterministically with the "
                             "primary junit into one full run)")
    parser.add_argument("--variant", required=False, default=None,
                        help="canonical compiler variant key")
    parser.add_argument("--way", required=False, default=None,
                        help="testsuite way label")
    parser.add_argument("--source-way", default=None,
                        help="JUnit/summary evidence way filter when distinct "
                             "from --way (e.g. normal for opt/O2)")
    parser.add_argument("--commit", default=None,
                        help="implementation commit "
                             "(default: ingestor auto-resolves git HEAD)")
    parser.add_argument("--local-dir", default=None,
                        help="directory for the pulled junit.xml and "
                             "cluster summary (default: "
                             "pixel-out/<variant>)")
    parser.add_argument("--skip-dashboard-refresh", action="store_true",
                        help="skip scripts/refresh_all_dashboards.py")
    parser.add_argument("--dry-run", action="store_true",
                        help="print the planned fetch + ingest commands "
                             "without executing them")
    return parser


def validate_args(args: argparse.Namespace) -> None:
    if getattr(args, "from_queue_state", None):
        if not isinstance(args.from_queue_state, str) \
                or not args.from_queue_state.strip():
            fail("--from-queue-state must not be empty")
        return
    if not isinstance(args.host, str) or not args.host.strip():
        fail("--host must not be empty")
    shard_xml = list(getattr(args, "shard_xml", None) or [])
    remote_junit = getattr(args, "remote_junit", None)
    if not isinstance(remote_junit, str) or not remote_junit.strip():
        if not shard_xml:
            fail("--remote-junit must not be empty "
                 "(or pass at least one --shard-xml)")
        remote_junit = None
    for shard in shard_xml:
        if not isinstance(shard, str) or not shard.strip():
            fail("--shard-xml must not be empty")
    if args.variant not in CANONICAL_VARIANTS | LEGACY_TARGETS:
        fail("unknown --variant %r" % (args.variant,))
    if args.way not in PIXEL_WAYS:
        fail("unknown --way %r" % (args.way,))
    if getattr(args, "source_way", None) is not None \
            and args.source_way not in PIXEL_WAYS:
        fail("unknown --source-way %r" % (args.source_way,))


def fetch_junit(host: str, remote_junit: str, dest: Path) -> None:
    """Pull the JUnit file to *dest* with an explicit timeout."""
    dest.parent.mkdir(parents=True, exist_ok=True)
    if host == "local":
        src = Path(remote_junit)
        if not src.is_file():
            fail("local junit %s is not a file" % remote_junit)
        # Re-ingesting --local-dir/junit.xml in place: copying the file
        # onto itself raises SameFileError; it is already at dest.
        if _is_same_file(src, dest):
            return
        shutil.copyfile(str(src), str(dest))
        return
    if not REMOTE_SSH.is_file():
        fail("missing remote helper %s" % REMOTE_SSH)
    argv = [sys.executable, str(REMOTE_SSH),
            "--timeout", str(FETCH_TIMEOUT_S),
            "--rsync", "-az",
            host + ":" + remote_junit, str(dest)]
    try:
        proc = subprocess.run(argv, capture_output=True, text=True,
                              timeout=FETCH_TIMEOUT_S + 60)
    except subprocess.TimeoutExpired:
        fail("rsync pull from %s timed out after %ds"
             % (host, FETCH_TIMEOUT_S + 60))
    except OSError as exc:
        fail("cannot run remote_ssh.sh: %s" % exc)
    if proc.returncode != 0:
        tail = (proc.stderr or proc.stdout or "").strip().splitlines()
        tail_text = tail[-1] if tail else "exit %d" % proc.returncode
        fail("rsync pull from %s failed: %s" % (host, tail_text))


def _sibling_summary_path(remote_junit: str) -> str:
    """Return sibling ``summary.txt`` path next to *remote_junit*."""
    parent = os.path.dirname(remote_junit)
    return os.path.join(parent, "summary.txt") if parent else "summary.txt"


_SHARD_SUMMARY_METRICS = (
    ("total tests", "total tests, which gave rise to"),
    ("test cases", "test cases, of which"),
    ("skipped", "were skipped"),
    ("missing libraries", "had missing libraries"),
    ("expected passes", "expected passes"),
    ("expected failures", "expected failures"),
    ("framework failures", "caused framework failures"),
    ("framework warnings", "caused framework warnings"),
    ("unexpected passes", "unexpected passes"),
    ("unexpected failures", "unexpected failures"),
    ("unexpected stat failures", "unexpected stat failures"),
    ("fragile tests", "fragile tests"),
)

# Note [Exact shard-summary metric match]: "3 unexpected passes"
# endswith "expected passes", so suffix matching + break steals the
# unexpected counters (non-digit prefix, then skipped).  Require an
# exact "<digits> <suffix>" fullmatch per metric instead.
_SHARD_SUMMARY_PATTERNS = tuple(
    (key, re.compile(r"(\d+)\s+" + re.escape(suffix)))
    for key, suffix in _SHARD_SUMMARY_METRICS)

# Note [Inline test-cases summary line]: runtests.py also emits
# ``N test cases, of which M were skipped`` on ONE line.  The per-metric
# fullmatches above match neither counter there, so a shard in that
# form silently merged as 0 test cases / 0 skipped.  Match the combined
# form first and credit both counters (never double-counted: the
# per-metric loop is skipped for that line).
_INLINE_CASES_RE = re.compile(
    r"(\d+)\s+test cases, of which\s+(\d+)\s+were skipped")


def merge_shard_summaries(shard_summary_paths: List[Path],
                          out_path: Path) -> bool:
    """Sum complete runtests shard summaries into *out_path*; False if any missing."""
    if not shard_summary_paths:
        return False
    totals = {k: 0 for k, _ in _SHARD_SUMMARY_METRICS}
    starts: List[str] = []
    max_elapsed = ""
    for sp in shard_summary_paths:
        if not sp.is_file() or sp.stat().st_size == 0:
            return False
        lines = sp.read_text(encoding="utf-8", errors="replace").splitlines()
        start_idx = next(
            (i for i, ln in enumerate(lines)
             if ln.strip().startswith("SUMMARY for test run started at ")),
            None)
        if start_idx is None:
            return False
        starts.append(lines[start_idx].strip().removeprefix(
            "SUMMARY for test run started at ").strip())
        if start_idx + 1 < len(lines) and "spent to go through" in lines[start_idx + 1]:
            dur = lines[start_idx + 1].split("spent to go through", 1)[0].strip()
            if dur > max_elapsed:
                max_elapsed = dur
        matched_any = False
        seen_keys = set()
        for ln in lines[start_idx + 2:]:
            s = ln.strip()
            if s.endswith(":"):
                break
            inline = _INLINE_CASES_RE.fullmatch(s)
            if inline:
                if seen_keys & {"test cases", "skipped"}:
                    return False
                seen_keys.update(("test cases", "skipped"))
                totals["test cases"] += int(inline.group(1))
                totals["skipped"] += int(inline.group(2))
                matched_any = True
                continue
            for key, pattern in _SHARD_SUMMARY_PATTERNS:
                match = pattern.fullmatch(s)
                if match:
                    # A metric repeated within one shard summary is
                    # corrupt evidence: fail closed (no output written)
                    # rather than summing a fabricated double count.
                    if key in seen_keys:
                        return False
                    seen_keys.add(key)
                    totals[key] += int(match.group(1))
                    matched_any = True
                    break
        if not matched_any:
            return False
    out_path.parent.mkdir(parents=True, exist_ok=True)
    rendered = [
        "SUMMARY for test run started at %s (merged %d shards)"
        % (min(starts), len(shard_summary_paths)),
        "%s spent to go through (max shard wall)" % (max_elapsed or "0:00:00"),
    ]
    for key, suffix in _SHARD_SUMMARY_METRICS:
        rendered.append("%8d %s" % (totals[key], suffix))
    out_path.write_text("\n".join(rendered) + "\n", encoding="utf-8")
    return True


def _local_summary_candidates(local_junit: str) -> List[Path]:
    """Candidate summary paths for a local JUnit XML (per-shard stem first)."""
    p = Path(local_junit)
    stem_summary = p.with_suffix(".summary.txt")
    sibling = Path(_sibling_summary_path(local_junit))
    out: List[Path] = []
    for cand in (stem_summary, sibling):
        if cand not in out:
            out.append(cand)
    return out


def fetch_summary_optional(host: str, remote_junit: str, dest: Path) -> bool:
    """Best-effort pull of sibling ``summary.txt`` next to *remote_junit*.

    Returns ``True`` iff *dest* was populated with non-empty content.
    Missing remote ``summary.txt`` never fails ingest, so legacy runs
    without a summary file remain ingestible.
    """
    remote_summary = _sibling_summary_path(remote_junit)
    dest.parent.mkdir(parents=True, exist_ok=True)
    local_src: Optional[Path] = None
    if host == "local":
        for cand in _local_summary_candidates(remote_junit):
            if cand.is_file() and cand.stat().st_size > 0:
                local_src = cand
                break
        if local_src is None:
            local_src = Path(remote_summary)
    # When dest already is the sibling summary (local re-ingest in
    # place), unlinking/copying would destroy or refuse the source:
    # leave it untouched and report its content.
    same_file = local_src is not None and _is_same_file(local_src, dest)
    if dest.exists() and not same_file:
        try:
            dest.unlink()
        except OSError:
            pass
    if host == "local":
        src = local_src
        assert src is not None
        if not src.is_file() or src.stat().st_size == 0:
            return False
        if not same_file:
            shutil.copyfile(str(src), str(dest))
        return dest.is_file() and dest.stat().st_size > 0
    if not REMOTE_SSH.is_file():
        return False
    argv = [sys.executable, str(REMOTE_SSH),
            "--timeout", str(FETCH_TIMEOUT_S),
            "--rsync", "-az",
            host + ":" + remote_summary, str(dest)]
    try:
        proc = subprocess.run(argv, capture_output=True, text=True,
                              timeout=FETCH_TIMEOUT_S + 60)
    except (subprocess.TimeoutExpired, OSError):
        return False
    return (proc.returncode == 0 and dest.is_file()
            and dest.stat().st_size > 0)


def summarize_junit(path: Path, way: Optional[str] = None) -> Dict[str, int]:
    """Validate *path* fail-closed and tally testcase outcomes.

    Mirrors the ``type``-substring classification of
    ``testsuite_pixel_matrix.parse_runtests_junit``: ``<skipped/>`` is
    skipped, a ``<failure>``/``<error>`` whose ``type`` names an
    unexpected pass is an unexpected pass, expected/fragile failures are
    expected, any other failure is a failure, and a bare testcase is a
    pass.  Control bytes illegal in XML 1.0 are stripped before parsing
    (exactly like the ingestor), and namespaced tags compare by local
    name, so producer encodings the ingestor accepts validate here too.

    When *way* is given, only entries whose evidence way matches are
    tallied (the evidence way comes from ``name(<way>)``, falling back
    to ``classname`` exactly like the ingestor), so the tallies describe
    the same population the ingestor stores for one facet.  Corrupt XML,
    a wrong root, a nameless (or whitespace-only-named) testcase, a zero
    testcase count, or zero entries for the requested way raises
    ``ValueError``.
    """
    try:
        raw = Path(path).read_bytes()
    except OSError as exc:
        raise ValueError("cannot read JUnit XML %s: %s" % (path, exc))
    try:
        root = ET.fromstring(_JUNIT_ILLEGAL_BYTES_RE.sub(b"", raw))
    except ET.ParseError as exc:
        raise ValueError("malformed JUnit XML %s: %s" % (path, exc))
    if _local(root.tag) not in ("testsuite", "testsuites"):
        raise ValueError("malformed JUnit XML %s: root is <%s>, want "
                         "<testsuite> or <testsuites>"
                         % (path, _local(root.tag)))
    if way is not None:
        way = normalize_way(way)
    tallies = {"testcases": 0, "passed": 0, "failed": 0,
               "unexpected_pass": 0, "skipped": 0, "expected": 0}
    seen_ways: set = set()
    for testcase in root.iter():
        if _local(testcase.tag) != "testcase":
            continue
        name = testcase.get("name")
        if not name or not name.strip():
            raise ValueError("malformed JUnit XML %s: testcase without "
                             "a name" % (path,))
        match = _TESTCASE_NAME_RE.match(name)
        if match:
            entry_way = match.group("way")
        else:
            entry_way = testcase.get("classname") or "normal"
        seen_ways.add(entry_way)
        if way is not None and entry_way != way:
            continue
        tallies["testcases"] += 1
        outcome = "passed"
        for child in testcase:
            local = _local(child.tag)
            if local == "skipped":
                outcome = "skipped"
                break
            if local in ("failure", "error"):
                ftype = (child.get("type") or "").casefold()
                if "unexpected pass" in ftype:
                    outcome = "unexpected_pass"
                    break
                # "unexpected failure" contains "expected fail" as a
                # substring: match it first, exactly like the ingestor.
                if "unexpected failure" in ftype:
                    outcome = "failed"
                    break
                if "expected fail" in ftype or "fragile" in ftype:
                    outcome = "expected"
                    break
                # First failure/error child wins, mirroring
                # _testcase_outcome: without this break a later
                # sibling (unexpected-pass/skipped) would overwrite
                # a generic failure this tally already recorded.
                outcome = "failed"
                break
        tallies[outcome] += 1
    if tallies["testcases"] == 0:
        if way is not None and seen_ways:
            raise ValueError("no runtests entries for way %r in %s "
                             "(saw ways: %s)"
                             % (way, path, ", ".join(sorted(seen_ways))))
        raise ValueError("empty JUnit XML %s: zero testcases, refusing "
                         "ingest" % (path,))
    return tallies


# Note [Shard JUnit merge at ingest]: mirror
# ``merge_shard_junits`` in ``scripts/testsuite_pixel_matrix.py`` so the
# ingestor's merged document is the document the matrix ingestor would
# have built from the same shards: inputs in sorted-path order,
# duplicate ``(test, way)`` keys keep the FAIL-wins severity winner
# (failed > unexpected_pass > expected > passed > skipped; ties keep
# the first sorted input), winners sort by ``(test, way)``, and suite
# counters recompute from the winners.  All shards parse before any
# output is written, so merging onto an input path cannot truncate it.
_MERGE_SEVERITY = {"failed": 4, "unexpected_pass": 3, "expected": 2,
                   "passed": 1, "skipped": 0}


def _testcase_outcome(testcase) -> str:
    """Outcome label for one ``<testcase>`` (mirrors summarize_junit)."""
    for child in testcase:
        local = _local(child.tag)
        if local == "skipped":
            return "skipped"
        if local in ("failure", "error"):
            ftype = (child.get("type") or "").casefold()
            if "unexpected pass" in ftype:
                return "unexpected_pass"
            if "unexpected failure" in ftype:
                return "failed"
            if "expected fail" in ftype or "fragile" in ftype:
                return "expected"
            return "failed"
    return "passed"


def _dedup_paths(paths) -> List[Path]:
    """Paths deduped by resolved location, first spelling kept."""
    seen = set()
    out: List[Path] = []
    for p in paths:
        path = Path(p)
        try:
            key = str(path.resolve())
        except (OSError, RuntimeError):
            key = str(path)
        if key not in seen:
            seen.add(key)
            out.append(path)
    return out


def merge_shard_junits(junit_paths, out_path) -> Path:
    """Merge shard JUnit files into one deterministic JUnit document.

    ``junit_paths`` names at least one shard; ``out_path`` receives
    the merged ``<testsuites>`` document (returned as ``Path``).
    Raises ``ValueError`` on an empty input list, an unreadable or
    malformed shard, a wrong root, a nameless testcase, an empty
    merge, or an unwritable output -- never a partial merge: nothing
    is written unless every shard parsed cleanly.
    """
    inputs = _dedup_paths([str(p) for p in (junit_paths or [])])
    if not inputs:
        raise ValueError("merge-shard-junits: no shard JUnit files given")
    winners: Dict[tuple, tuple] = {}
    for shard in sorted(inputs, key=str):
        try:
            raw = shard.read_bytes()
        except OSError as exc:
            raise ValueError("merge-shard-junits: cannot read %s: %s"
                             % (shard, exc))
        try:
            root = ET.fromstring(_JUNIT_ILLEGAL_BYTES_RE.sub(b"", raw))
        except ET.ParseError as exc:
            raise ValueError("malformed JUnit XML %s: %s" % (shard, exc))
        if _local(root.tag) not in ("testsuite", "testsuites"):
            raise ValueError("malformed JUnit XML %s: root is <%s>, want "
                             "<testsuite> or <testsuites>"
                             % (shard, _local(root.tag)))
        for testcase in root.iter():
            if _local(testcase.tag) != "testcase":
                continue
            name = testcase.get("name")
            if not name or not name.strip():
                raise ValueError("malformed JUnit XML %s: testcase "
                                 "without a name" % (shard,))
            match = _TESTCASE_NAME_RE.match(name)
            if match:
                key = (match.group("test"), match.group("way"))
            else:
                key = (name, testcase.get("classname") or "normal")
            rank = _MERGE_SEVERITY[_testcase_outcome(testcase)]
            prev = winners.get(key)
            if prev is None or rank > prev[0]:
                winners[key] = (rank, copy.deepcopy(testcase))
    if not winners:
        raise ValueError("merge-shard-junits: %d shard file(s) hold no "
                         "testcases; refusing an empty merge"
                         % len(inputs))
    out = Path(out_path)
    suite = ET.Element("testsuite", {"name": "merged-shards"})
    failures = errors = skipped = 0
    for _test, _way in sorted(winners):
        _rank, clone = winners[(_test, _way)]
        suite.append(clone)
        for child in clone:
            local = _local(child.tag)
            if local == "failure":
                failures += 1
            elif local == "error":
                errors += 1
            elif local == "skipped":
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
        out.parent.mkdir(parents=True, exist_ok=True)
        ET.ElementTree(doc).write(str(out), encoding="utf-8",
                                  xml_declaration=True)
    except (OSError, ValueError, TypeError) as exc:
        raise ValueError("merge-shard-junits: cannot write %s: %s"
                         % (out_path, exc))
    return out


# Note [W294 shard-triple auto-ingest]: queue labels shard a campaign as
# ``pixel-<variant>-<way>-shard-K-N-<commit>`` (see
# ``scripts/pixel_3mac_orchestrator.shard_label``).  Only a complete N/N
# group -- every K in 1..N exactly once, each ``done``/``done_with_failures``
# with a junit path and a concrete host -- may auto-ingest, and only once:
# a group whose jobs already carry ``shard_triple_ingested`` is skipped so
# re-scans never double-ingest.  Every triple step runs with an explicit
# >=300s timeout and fails loudly on stderr + coordinator wake, never a
# silent pass.  ``remote_queue.find_complete_shard_triples`` mirrors the
# grouping below; keep the two in step.
SHARD_LABEL_RE = re.compile(
    r"^pixel-(?P<variant>stock-stable-ghc|stock-ghc-oracle|temurin-ncg|temurin-llvm|temurin-jar|graal-jar|ghc-ng-ncg|ghc-ng-llvm|stock|jvm-temurin|jvm-graal|jvm)-(?P<way>threaded2_O2|profthreaded|threaded1|threaded2|optllvm|optasm|profasm|ghci-opt|normal|opt|O2|O1|prof|ghci|-O1|-O)-shard-(?P<k>\d+)-(?P<n>\d+)-"
    r"(?P<commit>[0-9a-fA-F]{7,40})$")
TRIPLE_TIMEOUT_S = 600
TRIPLE_STEP_TIMEOUT_S = TRIPLE_TIMEOUT_S
COMPLETE_SHARD_STATUSES = frozenset({"done", "done_with_failures"})
TRIPLE_JUNIT_JOB_KEYS = ("pixel_junit_path", "pixel_junit", "remote_junit",
                         "junit_xml", "junit")
WAKE_COORDINATOR = REPO / "scripts" / "wake_coordinator.py"


def parse_shard_label(label: object) -> Optional[Dict[str, object]]:
    """Parse one ``pixel-<variant>-<way>-shard-K-N-<commit>`` label.

    Returns ``{"variant", "way", "k", "n", "commit"}`` (way normalized,
    SHA token verbatim) or ``None`` for anything malformed: wrong shape,
    unknown variant/way, ``K`` outside ``1..N``, or a non-hex commit.
    Total: non-string input yields ``None``, never an exception.
    """
    if not isinstance(label, str):
        return None
    match = SHARD_LABEL_RE.match(label.strip())
    if match is None:
        return None
    variant = match.group("variant")
    way = normalize_way(match.group("way"))
    if variant not in CANONICAL_VARIANTS | LEGACY_TARGETS \
            or way not in PIXEL_WAYS:
        return None
    k, n = int(match.group("k")), int(match.group("n"))
    if n < 1 or not 1 <= k <= n:
        return None
    return {"variant": variant, "way": way, "k": k, "n": n,
            "commit": match.group("commit")}


def _shard_junit_path(job: Dict[str, object]) -> Optional[str]:
    """Produced junit path for one shard job (metadata, else cmd --out-dir)."""
    for key in TRIPLE_JUNIT_JOB_KEYS:
        val = job.get(key)
        if isinstance(val, str) and val.strip():
            return val.strip()
    cmd = job.get("cmd")
    if isinstance(cmd, str):
        match = re.search(r"--out-dir[= ]+['\"]?([^\s'\"]+)", cmd)
        if match:
            return match.group(1).rstrip("/") + "/junit.xml"
    return None


def find_complete_shard_triples(jobs: object) -> List[Dict[str, object]]:
    """Complete N/N shard groups in *jobs* (pure, total, fail-closed).

    A group key is ``(commit, variant, way)``; it is complete iff every
    ``K`` in ``1..N`` appears exactly once (a duplicate K or a disagreeing
    N voids the group), every shard is ``done``/``done_with_failures``
    with a junit path on a concrete host, and no shard is already marked
    ``shard_triple_ingested``.
    """
    if not isinstance(jobs, list):
        return []
    groups: Dict[tuple, Dict[str, object]] = {}
    for job in jobs:
        if not isinstance(job, dict):
            continue
        parsed = parse_shard_label(job.get("label"))
        if parsed is None:
            continue
        key = (parsed["commit"], parsed["variant"], parsed["way"])
        group = groups.setdefault(
            key, {"n": parsed["n"], "by_k": {}, "bad": False})
        if group["n"] != parsed["n"] or parsed["k"] in group["by_k"]:
            group["bad"] = True
        group["by_k"][parsed["k"]] = job  # type: ignore[assignment]
    complete: List[Dict[str, object]] = []
    for (commit, variant, way), group in sorted(groups.items()):
        if group["bad"]:
            continue
        n = int(group["n"])  # type: ignore[arg-type]
        by_k = group["by_k"]  # type: ignore[assignment]
        if set(by_k) != set(range(1, n + 1)):
            continue
        shards: List[Dict[str, object]] = []
        usable = True
        for k in range(1, n + 1):
            job = by_k[k]
            host = job.get("assigned_host") or job.get("host_affinity")
            junit = _shard_junit_path(job)
            if job.get("status") not in COMPLETE_SHARD_STATUSES \
                    or not junit or not isinstance(host, str) \
                    or not host.strip() or host.strip() == "any" \
                    or job.get("shard_triple_ingested"):
                usable = False
                break
            shards.append({"k": k, "job_id": str(job.get("id") or ""),
                           "host": host.strip(), "remote_junit": junit,
                           "label": str(job.get("label") or "")})
        if not usable:
            continue
        complete.append({
            "commit": commit, "variant": variant, "way": way, "n": n,
            "label": "pixel-%s-%s-shard-%d-%d-%s" % (variant, way, 1, n, commit),
            "shards": shards,
            "job_ids": [s["job_id"] for s in shards]})
    return complete


def load_queue_jobs(state_path: Path) -> List[Dict[str, object]]:
    """Queue ``jobs`` list from a remote-queue state file (fail-closed)."""
    try:
        raw = json.loads(Path(state_path).read_text(encoding="utf-8"))
    except (OSError, ValueError) as exc:
        raise ValueError("cannot read queue state %s: %s" % (state_path, exc))
    if not isinstance(raw, dict) or not isinstance(raw.get("jobs"), list):
        raise ValueError("queue state %s: jobs list required" % (state_path,))
    return [j for j in raw["jobs"] if isinstance(j, dict)]


def store_has_triple_run(store_path: Path, variant: str, way: str,
                         commit_token: str) -> bool:
    """True when the store already holds this (variant, way, commit) run.

    The label pins a short SHA token while the store may carry the full
    commit, so either spelling matching the other counts as ingested.
    """
    try:
        raw = json.loads(Path(store_path).read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return False
    runs = raw.get("runs") if isinstance(raw, dict) else None
    if not isinstance(runs, list):
        return False
    for run in runs:
        if not isinstance(run, dict):
            continue
        stored = str(run.get("commit") or "")
        if canonical_variant(str(run.get("target") or "")) \
                == canonical_variant(variant) \
                and run.get("way") == way and stored \
                and (stored == commit_token
                     or stored.startswith(commit_token)
                     or commit_token.startswith(stored)):
            return True
    return False


def build_triple_ingest_argv(triple: Dict[str, object],
                             shard_dests: List[Path], store: Path,
                             catalog: Path) -> List[str]:
    """Matrix ingest argv merging all N shards as one full run."""
    argv = [sys.executable, str(MATRIX), "ingest",
            "--catalog", str(catalog)]
    for dest in shard_dests:
        argv += ["--from-runtests-shard", str(dest)]
    argv += ["--no-runtests-summary",
             "--target", str(triple["variant"]),
             "--way", str(triple["way"]),
             "--commit", str(triple["commit"]),
             "--out", str(store)]
    return argv


def build_triple_render_argv(store: Path, catalog: Path) -> List[str]:
    """``render-html`` argv refreshing the viewer next to the store."""
    return [sys.executable, str(MATRIX), "render-html",
            "--catalog", str(catalog), "--runs", str(store),
            "--out", str(Path(store).with_suffix(".html"))]


def build_triple_cluster_argv(store: Path) -> List[str]:
    """Strict cluster gate argv (``analyze_pixel_clusters.py --check``)."""
    return [sys.executable, str(CLUSTERS), "--store", str(store), "--check"]


def _default_triple_runner(argv: List[str],
                           timeout_s: int) -> tuple:
    """Run one triple step; ``(rc, output_tail)``, never raises."""
    try:
        proc = subprocess.run(argv, capture_output=True, text=True,
                              timeout=timeout_s)
    except subprocess.TimeoutExpired:
        return -1, "TIMEOUT after %ds: %s" % (timeout_s, " ".join(argv))
    except OSError as exc:
        return -2, "LAUNCH FAILED: %s" % (exc,)
    tail = ((proc.stderr or "") + "\n" + (proc.stdout or "")).strip()
    return proc.returncode, tail.splitlines()[-1] if tail.strip() else ""


def _default_wake(label: str, host: str, message: str) -> bool:
    """Wake the coordinator via ``wake_coordinator.py emit`` (never raises)."""
    if not WAKE_COORDINATOR.is_file():
        return False
    try:
        proc = subprocess.run(
            [sys.executable, str(WAKE_COORDINATOR), "emit",
             "--queue", "builders", "--slot", host or "pixel",
             "--rc", "1", "--job", label, "--pane",
             "jvm-ghc-hydrogen-coordinator"],
            capture_output=True, text=True, timeout=60)
        return proc.returncode == 0
    except (OSError, subprocess.SubprocessError):
        return False


def run_complete_shard_triples(jobs: object, local_root: Path, store: Path,
                               catalog: Path, runner=None, fetch_fn=None,
                               wake_fn=None) -> List[Dict[str, object]]:
    """Fetch + ingest + render + cluster-check every complete triple.

    Per triple: fetch all N ``junit.xml`` shards via ``remote_ssh.py``
    (the :func:`fetch_junit` default), validate each, then run matrix
    ingest / render-html / cluster ``--check`` -- each with an explicit
    >=300s timeout.  Any failure is logged on stderr, wakes the
    coordinator, and is recorded ``ok=False`` (never a silent pass);
    remaining triples still run.
    """
    run_step = runner or _default_triple_runner
    fetch = fetch_fn or fetch_junit
    wake = wake_fn or _default_wake
    results: List[Dict[str, object]] = []
    for triple in find_complete_shard_triples(jobs):
        label = str(triple["label"])
        host0 = str(triple["shards"][0]["host"])  # type: ignore[index]
        try:
            if store_has_triple_run(Path(store), str(triple["variant"]),
                                    str(triple["way"]),
                                    str(triple["commit"])):
                results.append({"label": label, "ok": True,
                                "skipped": "already in store"})
                continue
            group_dir = Path(local_root) / ("%s-%s-%s" % (
                triple["variant"], triple["way"], triple["commit"]))
            dests: List[Path] = []
            for shard in triple["shards"]:  # type: ignore[union-attr]
                dest = group_dir / ("shard-%d-of-%d.xml"
                                    % (shard["k"], triple["n"]))
                fetch(str(shard["host"]), str(shard["remote_junit"]), dest)
                summarize_junit(dest, resolve_source_way(str(triple["way"])))
                dests.append(dest)
            steps = [
                (build_triple_ingest_argv(triple, dests, Path(store),
                                          Path(catalog)), "ingest"),
                (build_triple_render_argv(Path(store), Path(catalog)),
                 "render-html"),
                (build_triple_cluster_argv(Path(store)), "cluster --check"),
            ]
            for argv, step_label in steps:
                rc, tail = run_step(argv, TRIPLE_STEP_TIMEOUT_S)
                if rc != 0:
                    raise RuntimeError("%s failed (rc=%s): %s"
                                       % (step_label, rc, str(tail)[:300]))
            results.append({"label": label, "ok": True,
                            "shards": [str(d) for d in dests]})
        except (Exception, SystemExit) as exc:  # fail loudly, keep going
            message = str(exc) or exc.__class__.__name__
            print("pixel_auto_ingest: ERROR shard-triple %s FAILED: %s"
                  % (label, message), file=sys.stderr)
            try:
                wake(label, host0, message)
            except Exception:
                pass
            results.append({"label": label, "ok": False, "error": message})
    return results


def run_checked(argv: List[str], timeout_s: int, label: str) -> str:
    """Run *argv* with an explicit timeout; fail closed on any error."""
    try:
        proc = subprocess.run(argv, capture_output=True, text=True,
                              timeout=timeout_s)
    except subprocess.TimeoutExpired:
        fail("%s timed out after %ds" % (label, timeout_s))
    except OSError as exc:
        fail("cannot run %s: %s" % (label, exc))
    if proc.returncode != 0:
        tail = (proc.stderr or proc.stdout or "").strip().splitlines()
        tail_text = tail[-1] if tail else "exit %d" % proc.returncode
        fail("%s failed: %s" % (label, tail_text))
    return proc.stdout or ""


def facet_counts(store_path: Path, variant: str,
                 way: str) -> Optional[Dict[str, int]]:
    """Tally the latest stored run for one facet; ``None`` when absent.

    Both the requested and the stored target compare canonicalized (see
    :func:`canonical_variant`): the ingestor stores the legacy
    ``stock-ghc-oracle`` evidence under ``stock``, so an uncanonicalized
    comparison would miss the previous run and report zero deltas.
    """
    variant = canonical_variant(variant)
    try:
        raw = json.loads(store_path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None
    runs = raw.get("runs") if isinstance(raw, dict) else None
    if not runs:
        return None
    best = None
    for run in runs:
        if not isinstance(run, dict):
            continue
        if canonical_variant(run.get("target") or "") != variant \
                or run.get("way") != way:
            continue
        key = (run.get("timestamp", ""), run.get("commit", ""),
               run.get("run_id", ""))
        if best is None or key >= best[0]:
            best = (key, run)
    if best is None:
        return None
    tallies = {"passed": 0, "failed": 0, "unexpected_pass": 0}
    outcomes = best[1].get("outcomes") or {}
    for status in outcomes.values():
        if status == "PASS":
            tallies["passed"] += 1
        elif status == "UNEXPECTED_PASS":
            tallies["unexpected_pass"] += 1
        elif isinstance(status, str) and status.split(":")[0] == "FAIL":
            tallies["failed"] += 1
    return tallies


def main(argv: Optional[List[str]] = None) -> int:
    args = build_parser().parse_args(argv)
    validate_args(args)
    if getattr(args, "from_queue_state", None):
        store = Path(getattr(args, "store", None)
                     or os.environ.get(STORE_ENV_VAR)
                     or str(DEFAULT_STORE))
        catalog = Path(os.environ.get(CATALOG_ENV_VAR)
                       or str(DEFAULT_CATALOG))
        local_root = Path(args.local_dir) if args.local_dir \
            else REPO / "pixel-out" / "shard-triples"
        try:
            jobs = load_queue_jobs(Path(args.from_queue_state))
        except ValueError as exc:
            fail(str(exc))
        results = run_complete_shard_triples(
            jobs, local_root, store, catalog)
        print(json.dumps({"triples": results}, sort_keys=True))
        failed = [r for r in results if not r.get("ok")]
        if failed:
            print("pixel_auto_ingest: ERROR %d shard-triple(s) FAILED "
                  "(see stderr above); refusing silent pass"
                  % len(failed), file=sys.stderr)
            return 1
        return 0
    # See Note [W180 way normalization]: the stored facet, the tally
    # filter, and every report carry the canonical key.
    way = normalize_way(args.way)
    # Auto-map --source-way up front (O2/O1/opt -> normal evidence)
    # unless explicitly overridden; see resolve_source_way.
    source_way = resolve_source_way(
        args.way, getattr(args, "source_way", None))
    shard_xml = list(getattr(args, "shard_xml", None) or [])
    local_dir = Path(args.local_dir) if args.local_dir \
        else REPO / "pixel-out" / args.variant
    dest = local_dir / "junit.xml"
    shard_dests = [local_dir / "shards" / ("shard-%02d.xml" % (i + 1))
                   for i in range(len(shard_xml))]
    store = Path(os.environ.get(STORE_ENV_VAR) or str(DEFAULT_STORE))
    catalog = Path(os.environ.get(CATALOG_ENV_VAR)
                   or str(DEFAULT_CATALOG))

    ingest_argv = [sys.executable, str(MATRIX), "ingest",
                   "--catalog", str(catalog),
                   "--from-runtests", str(dest),
                   "--target", args.variant, "--way", way,
                   "--out", str(store)]
    if source_way != way:
        ingest_argv += ["--source-way", source_way]
    if args.commit:
        ingest_argv += ["--commit", args.commit]
    cluster_summary = local_dir / "cluster-summary.json"
    cluster_argv = [sys.executable, str(CLUSTERS),
                    "--store", str(store),
                    "--summary", str(cluster_summary)]
    refresh_argv = [sys.executable, str(REFRESH)]

    def _fetch_line(remote: str, target: Path) -> str:
        if args.host == "local":
            return "FETCH: " + " ".join(["cp", remote, str(target)])
        argv = [os.path.basename(str(REMOTE_SSH)),
                "--timeout", str(FETCH_TIMEOUT_S),
                "--rsync", "-az",
                args.host + ":" + remote, str(target)]
        return "FETCH: " + " ".join(argv)

    if args.dry_run:
        print("HOST=%s" % args.host)
        print("REMOTE_JUNIT=%s" % (args.remote_junit or "(shards only)"))
        print("VARIANT=%s" % args.variant)
        print("WAY=%s" % way)
        print("SOURCE_WAY=%s" % source_way)
        for shard, shard_dest in zip(shard_xml, shard_dests):
            print("SHARD_XML=%s -> %s" % (shard, shard_dest))
        print("COMMIT=%s" % (args.commit or "(auto HEAD)"))
        print("LOCAL_DIR=%s" % local_dir)
        if args.remote_junit:
            print(_fetch_line(args.remote_junit, dest))
        for shard, shard_dest in zip(shard_xml, shard_dests):
            print(_fetch_line(shard, shard_dest))
        if shard_xml:
            print("MERGE: " + " ".join(
                ["merge-shard-junits"]
                + ([str(dest)] if args.remote_junit else [])
                + [str(d) for d in shard_dests] + ["->", str(dest)]))
        print("INGEST: " + " ".join(ingest_argv))
        print("CLUSTERS: " + " ".join(cluster_argv))
        if not args.skip_dashboard_refresh:
            print("REFRESH: " + " ".join(refresh_argv))
        return 0

    if not catalog.is_file():
        fail("missing catalog %s" % catalog)
    before = facet_counts(store, args.variant, way) \
        if store.is_file() else None

    fetched_shards: List[Path] = []
    if args.remote_junit:
        fetch_junit(args.host, args.remote_junit, dest)
    for shard, shard_dest in zip(shard_xml, shard_dests):
        fetch_junit(args.host, shard, shard_dest)
        fetched_shards.append(shard_dest)
    if fetched_shards:
        # Merge primary + shards into the single dest document the
        # matrix ingestor consumes; fails closed before any ingest.
        merge_inputs = ([dest] if args.remote_junit else []) \
            + fetched_shards
        try:
            merge_shard_junits(merge_inputs, dest)
        except ValueError as exc:
            fail(str(exc))
    summary_dest = local_dir / "summary.txt"
    if fetched_shards:
        # Never reuse a stale local summary.txt from an earlier run when
        # merging shards; sum shard summaries when all exist, else force
        # canonical synthesis via --no-runtests-summary.
        try:
            summary_dest.unlink()
        except OSError:
            pass
        shard_summaries: List[Path] = []
        for idx, shard in enumerate(shard_xml):
            sdest = local_dir / "shards" / ("shard-%02d.summary.txt" % (idx + 1))
            if fetch_summary_optional(args.host, shard, sdest):
                shard_summaries.append(sdest)
        if len(shard_summaries) == len(shard_xml) and merge_shard_summaries(
                shard_summaries, summary_dest):
            ingest_argv += ["--runtests-summary", str(summary_dest)]
        else:
            try:
                summary_dest.unlink()
            except OSError:
                pass
            ingest_argv += ["--no-runtests-summary"]
    elif args.remote_junit and fetch_summary_optional(
            args.host, args.remote_junit, summary_dest):
        ingest_argv += ["--runtests-summary", str(summary_dest)]
    else:
        ingest_argv += ["--no-runtests-summary"]
    try:
        tallies = summarize_junit(dest, source_way)
    except ValueError as exc:
        # Auto-mapped evidence way absent (e.g. evidence genuinely
        # labeled with the facet way itself): fall back to the facet
        # way and rewrite the ingest argv to match, unless the user
        # pinned --source-way explicitly.
        if getattr(args, "source_way", None) is not None \
                or source_way == way:
            fail(str(exc))
        try:
            tallies = summarize_junit(dest, way)
        except ValueError:
            fail(str(exc))
        source_way = way
        if "--source-way" in ingest_argv:
            idx = ingest_argv.index("--source-way")
            if source_way != way:
                ingest_argv[idx + 1] = source_way
            else:
                del ingest_argv[idx:idx + 2]

    run_checked(ingest_argv, INGEST_TIMEOUT_S, "pixel-matrix ingest")

    cluster_status = "ok"
    try:
        proc = subprocess.run(cluster_argv, capture_output=True, text=True,
                              timeout=CLUSTER_TIMEOUT_S)
    except subprocess.TimeoutExpired:
        fail("pixel-cluster analysis timed out after %ds"
             % CLUSTER_TIMEOUT_S)
    except OSError as exc:
        fail("cannot run pixel-cluster analysis: %s" % exc)
    if proc.returncode != 0:
        combined = ((proc.stderr or "") + (proc.stdout or "")).casefold()
        if "missing stock-oracle baseline" in combined:
            cluster_status = "not-applicable(no baseline yet)"
        else:
            tail = ((proc.stderr or proc.stdout or "")
                    .strip().splitlines())
            tail_text = tail[-1] if tail else "exit %d" % proc.returncode
            fail("pixel-cluster analysis failed: %s" % tail_text)

    refreshed = False
    if not args.skip_dashboard_refresh:
        run_checked(refresh_argv, REFRESH_TIMEOUT_S, "dashboard refresh")
        refreshed = True

    after = facet_counts(store, args.variant, way)
    if before is not None and after is not None:
        deltas = {key: after[key] - before[key] for key in after}
    else:
        deltas = {key: 0 for key in ("passed", "failed", "unexpected_pass")}

    result = {
        "clusters": cluster_status,
        "commit": args.commit or "HEAD",
        "dashboard_refreshed": refreshed,
        "deltas": deltas,
        "failed": tallies["failed"],
        "host": args.host,
        "ingested": True,
        "junit": str(dest),
        "passed": tallies["passed"],
        "remote_junit": args.remote_junit,
        "shard_xml": [str(p) for p in fetched_shards],
        "skipped": tallies["skipped"],
        "source_way": source_way,
        "store": str(store),
        "testcases": tallies["testcases"],
        "unexpected_pass": tallies["unexpected_pass"],
        "variant": args.variant,
        "way": way,
    }
    print(json.dumps(result, sort_keys=True))
    short_commit = result["commit"]
    if len(short_commit) > 12:
        short_commit = short_commit[:12]
    remote_label = args.remote_junit or (
        shard_xml[0] if shard_xml else "(shards only)")
    line1 = "pixel-ingest %s/%s@%s from %s:%s -> %s" % (
        args.variant, way, short_commit, args.host,
        remote_label, dest)
    line2 = "PASS %d FAIL %d UNEXPECTED_PASS %d (%d testcases, %d skipped)" % (
        tallies["passed"], tallies["failed"],
        tallies["unexpected_pass"], tallies["testcases"],
        tallies["skipped"])
    line3 = "deltas vs prev: PASS %+d FAIL %+d XPASS %+d | ingest ok, " % (
        deltas["passed"], deltas["failed"], deltas["unexpected_pass"])
    if cluster_status == "ok":
        line3 += "clusters ok, "
    else:
        line3 += "clusters %s, " % cluster_status
    line3 += "dashboard %s" % ("refreshed" if refreshed else "skipped")
    print(line1, file=sys.stderr)
    print(line2, file=sys.stderr)
    print(line3, file=sys.stderr)
    return 0


if __name__ == "__main__":
    sys.exit(main())
