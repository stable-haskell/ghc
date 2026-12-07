#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Automated remote-pixel ``junit.xml`` auto-ingest (Slice A2).

Pulls one upstream ``runtests.py`` JUnit file from a remote Mac pixel host
(via ``scripts/remote_ssh.sh --rsync`` with an explicit timeout, or from a
local path when ``--host local``), validates it fail-closed (well-formed XML
with a non-zero testcase count), ingests it into the longitudinal pixel
store (``scripts/testsuite_pixel_matrix.py ingest``), runs the cluster
analyzer when a baseline exists (``scripts/analyze_pixel_clusters.py``),
refreshes every cockpit dashboard (``scripts/refresh_all_dashboards.py``),
and emits one compact JSON document on stdout plus a 3-line human summary
on stderr.

Every subprocess call carries an explicit timeout; remote access always
goes through ``scripts/remote_ssh.sh`` (never bare interactive ``ssh``).
"""

from __future__ import annotations

import argparse
import json
import os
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


def summarize_junit(path: Path) -> Dict[str, int]:
    """Validate *path* fail-closed and tally testcase outcomes.

    Mirrors the ``type``-substring classification of
    ``testsuite_pixel_matrix.parse_runtests_junit``: ``<skipped/>`` is
    skipped, a ``<failure>``/``<error>`` whose ``type`` names an
    unexpected pass is an unexpected pass, expected/fragile failures are
    expected, any other failure is a failure, and a bare testcase is a
    pass. Corrupt XML, a wrong root, a nameless testcase, or a zero
    testcase count raises ``ValueError``.
    """
    try:
        root = ET.parse(str(path)).getroot()
    except ET.ParseError as exc:
        raise ValueError("malformed JUnit XML %s: %s" % (path, exc))
    except OSError as exc:
        raise ValueError("cannot read JUnit XML %s: %s" % (path, exc))
    if root.tag not in ("testsuite", "testsuites"):
        raise ValueError("malformed JUnit XML %s: root is <%s>, want "
                         "<testsuite> or <testsuites>" % (path, root.tag))
    tallies = {"testcases": 0, "passed": 0, "failed": 0,
               "unexpected_pass": 0, "skipped": 0, "expected": 0}
    for testcase in root.iter("testcase"):
        name = testcase.get("name")
        if not name:
            raise ValueError("malformed JUnit XML %s: testcase without "
                             "a name" % (path,))
        tallies["testcases"] += 1
        outcome = "passed"
        for child in testcase:
            if child.tag == "skipped":
                outcome = "skipped"
                break
            if child.tag in ("failure", "error"):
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
    """Tally the latest stored run for one facet; ``None`` when absent."""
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
        if run.get("target") != variant or run.get("way") != way:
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
    local_dir = Path(args.local_dir) if args.local_dir \
        else REPO / "pixel-out" / args.variant
    dest = local_dir / "junit.xml"
    store = Path(os.environ.get(STORE_ENV_VAR) or str(DEFAULT_STORE))
    catalog = Path(os.environ.get(CATALOG_ENV_VAR)
                   or str(DEFAULT_CATALOG))

    ingest_argv = [sys.executable, str(MATRIX), "ingest",
                   "--catalog", str(catalog),
                   "--from-runtests", str(dest),
                   "--target", args.variant, "--way", args.way,
                   "--out", str(store)]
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
        print("WAY=%s" % args.way)
        print("COMMIT=%s" % (args.commit or "(auto HEAD)"))
        print("LOCAL_DIR=%s" % local_dir)
        fetch_argv = ["scripts/remote_ssh.sh",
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
    before = facet_counts(store, args.variant, args.way) \
        if store.is_file() else None

    fetch_junit(args.host, args.remote_junit, dest)
    try:
        tallies = summarize_junit(dest)
    except ValueError as exc:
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

    after = facet_counts(store, args.variant, args.way)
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
        "way": args.way,
    }
    print(json.dumps(result, sort_keys=True))
    short_commit = result["commit"]
    if len(short_commit) > 12:
        short_commit = short_commit[:12]
    line1 = "pixel-ingest %s/%s@%s from %s:%s -> %s" % (
        args.variant, args.way, short_commit, args.host,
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
