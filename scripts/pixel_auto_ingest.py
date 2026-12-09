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
    parser.add_argument("--host", required=True,
                        help="'local' or a remote pixel host "
                             "(e.g. darwin-3, aarch64-darwin-4.lan)")
    parser.add_argument("--remote-junit", required=True,
                        help="junit.xml path on the host "
                             "(local path when --host local)")
    parser.add_argument("--variant", required=True,
                        help="canonical compiler variant key")
    parser.add_argument("--way", required=True,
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
    if not args.host.strip():
        fail("--host must not be empty")
    if not args.remote_junit.strip():
        fail("--remote-junit must not be empty")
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


def fetch_summary_optional(host: str, remote_junit: str, dest: Path) -> bool:
    """Best-effort pull of sibling ``summary.txt`` next to *remote_junit*.

    Returns ``True`` iff *dest* was populated with non-empty content.
    Missing remote ``summary.txt`` never fails ingest, so legacy runs
    without a summary file remain ingestible.
    """
    remote_summary = _sibling_summary_path(remote_junit)
    dest.parent.mkdir(parents=True, exist_ok=True)
    if dest.exists():
        try:
            dest.unlink()
        except OSError:
            pass
    if host == "local":
        src = Path(remote_summary)
        if not src.is_file() or src.stat().st_size == 0:
            return False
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
                outcome = "failed"
        tallies[outcome] += 1
    if tallies["testcases"] == 0:
        if way is not None and seen_ways:
            raise ValueError("no runtests entries for way %r in %s "
                             "(saw ways: %s)"
                             % (way, path, ", ".join(sorted(seen_ways))))
        raise ValueError("empty JUnit XML %s: zero testcases, refusing "
                         "ingest" % (path,))
    return tallies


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
    # See Note [W180 way normalization]: the stored facet, the tally
    # filter, and every report carry the canonical key.
    way = normalize_way(args.way)
    source_way = normalize_way(args.source_way) \
        if getattr(args, "source_way", None) is not None else way
    local_dir = Path(args.local_dir) if args.local_dir \
        else REPO / "pixel-out" / args.variant
    dest = local_dir / "junit.xml"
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

    if args.dry_run:
        print("HOST=%s" % args.host)
        print("REMOTE_JUNIT=%s" % args.remote_junit)
        print("VARIANT=%s" % args.variant)
        print("WAY=%s" % way)
        print("COMMIT=%s" % (args.commit or "(auto HEAD)"))
        print("LOCAL_DIR=%s" % local_dir)
        fetch_argv = [os.path.basename(str(REMOTE_SSH)),
                      "--timeout", str(FETCH_TIMEOUT_S),
                      "--rsync", "-az",
                      args.host + ":" + args.remote_junit, str(dest)]
        if args.host == "local":
            fetch_argv = ["cp", args.remote_junit, str(dest)]
        print("FETCH: " + " ".join(fetch_argv))
        print("INGEST: " + " ".join(ingest_argv))
        print("CLUSTERS: " + " ".join(cluster_argv))
        if not args.skip_dashboard_refresh:
            print("REFRESH: " + " ".join(refresh_argv))
        return 0

    if not catalog.is_file():
        fail("missing catalog %s" % catalog)
    before = facet_counts(store, args.variant, way) \
        if store.is_file() else None

    fetch_junit(args.host, args.remote_junit, dest)
    summary_dest = local_dir / "summary.txt"
    if fetch_summary_optional(args.host, args.remote_junit, summary_dest):
        ingest_argv += ["--runtests-summary", str(summary_dest)]
    try:
        tallies = summarize_junit(dest, source_way)
    except ValueError as exc:
        if getattr(args, "source_way", None) is None \
                and way in REPO_LEVEL_EVIDENCE_WAYS:
            fallback_way = REPO_LEVEL_EVIDENCE_WAYS[way]
            try:
                tallies = summarize_junit(dest, fallback_way)
            except ValueError:
                fail(str(exc))
            source_way = fallback_way
            ingest_argv += ["--source-way", source_way]
        else:
            fail(str(exc))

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
        "skipped": tallies["skipped"],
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
    line1 = "pixel-ingest %s/%s@%s from %s:%s -> %s" % (
        args.variant, way, short_commit, args.host,
        args.remote_junit, dest)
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
