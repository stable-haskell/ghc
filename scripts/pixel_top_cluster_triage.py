#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Deterministic top-cluster triage over live pixel JUnit runs.

Reads one or more upstream ``runtests.py`` JUnit documents
(``pixel-out/<variant>/junit.xml``) plus the testsuite catalog
(read-only; INV-TEST-001/003 -- this tool never mutates catalog or
golden expectations) and groups every failure and XPASS
(``unexpected pass``) testcase into a small set of normalized,
actionable buckets:

``xpass``, ``exit-code-N``, ``missing-foreign-op``,
``unsupported-flag``, ``package-refusal``, ``backpack-gated``,
``stderr-mismatch``, ``exception``.

Classification is deterministic and priority-ordered: an XPASS type
wins first; then the specific refusal reasons (backpack gating,
foreign operation, package refusal, unsupported flag) -- these are
what a bare ``bad exit code (3)`` wrapper usually hides -- then the
exit code itself, then stderr/stdout mismatch, then exceptions (any
remaining ``<error>`` or exception-shaped diagnostic).  Clusters are
keyed by ``(bucket, detail)`` where ``detail`` names the foreign op,
the package, the flag, or the exit-code number, sorted by
``(-count, bucket, detail)``; suites resolve through the catalog by
test name (ambiguous names land in ``unknown`` and are counted there
exactly, never guessed).

Fail-closed (mirroring ``analyze_pixel_clusters._junit_entries``):
unreadable files, malformed XML, a wrong root, a nameless testcase,
or a zero-testcase file raises :class:`TriageError` and no partial
output is written.  XML-1.0-illegal control bytes are stripped
before parsing exactly as the pixel ingestor does.

Usage::

    pixel_top_cluster_triage.py --junit pixel-out/temurin-jar/junit.xml \
        pixel-out/graal-jar/junit.xml --catalog docs/testing/testsuite-catalog.json \
        --json-out /tmp/triage.json --md-out /tmp/triage.md --top 20
"""

from __future__ import annotations

import argparse
import json
import re
import sys
import xml.etree.ElementTree as ET
from pathlib import Path

REPO = Path(__file__).resolve().parents[1]
DEFAULT_CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
SCHEMA = 1
REPRESENTATIVE_LIMIT = 5

_ILLEGAL_BYTES_RE = re.compile(rb"[\x00-\x08\x0b\x0c\x0e-\x1f]")
_TESTCASE_NAME_RE = re.compile(r"^(?P<test>.+)\((?P<way>[^()]+)\)\s*$")
_EXIT_CODE_RE = re.compile(r"bad exit code\s*\(?\s*(\d+)\s*\)?", re.IGNORECASE)
_FOREIGN_OP_RE = re.compile(
    r"foreign operation\s+([A-Za-z_][A-Za-z0-9_]*)", re.IGNORECASE)
_PACKAGE_RE = re.compile(
    r"(?:cannot find package|unknown package|no package|package)\s+"
    r"['\"]?([A-Za-z0-9_][A-Za-z0-9_.\-]*)['\"]?", re.IGNORECASE)
_PACKAGE_FLAG_RE = re.compile(
    r"-package\s+([A-Za-z0-9_][A-Za-z0-9_.\-]*)")
_FLAG_RE = re.compile(
    r"(?:unsupported flag|unknown flag|unrecognized (?:flag|option)|"
    r"flag\s+\S+\s+(?:is\s+)?not supported|unsupported option)\s*[:\s]*"
    r"(\S+)?", re.IGNORECASE)
_FLAG_TOKEN_RE = re.compile(r"(-[A-Za-z][-\w]+)")
_EXCEPTION_RE = re.compile(
    r"(Exception in thread|java\.lang\.\w+|\w*Exception\b|"
    r"StackOverflowError|\bError:)", re.IGNORECASE)


class TriageError(ValueError):
    """Unreadable/malformed input or a bad request (fails closed)."""


def _local(tag):
    text = tag if isinstance(tag, str) else ""
    return text.rsplit("}", 1)[-1] if "}" in text else text


def load_catalog(path):
    """Load the testsuite catalog read-only; index test name -> suites.

    Returns ``{test_name: sorted_suite_list}`` plus per-id runner info
    keyed by test name when unambiguous.  Raises :class:`TriageError`
    on a missing, unreadable, malformed, or empty catalog.
    """
    try:
        raw = json.loads(Path(path).read_text(encoding="utf-8"))
    except (OSError, json.JSONDecodeError) as exc:
        raise TriageError("cannot load catalog %s: %s" % (path, exc))
    tests = raw.get("tests") if isinstance(raw, dict) else None
    if not isinstance(tests, list) or not tests:
        raise TriageError("catalog %s has no tests" % (path,))
    by_name = {}
    for rec in tests:
        if not isinstance(rec, dict) or "id" not in rec:
            raise TriageError("catalog %s: malformed test record" % (path,))
        name = rec.get("n")
        suite = rec.get("s")
        if not isinstance(name, str) or not name or not isinstance(suite, str) or not suite:
            # Fall back to the canonical id's ``suite:name`` split.
            tid = str(rec["id"])
            suite, _, name = tid.partition(":")
            if not name:
                continue
        by_name.setdefault(name, []).append(suite)
    if not by_name:
        raise TriageError("catalog %s has no usable tests" % (path,))
    return {name: sorted(set(suites)) for name, suites in by_name.items()}


def parse_junit(path):
    """Parse one JUnit file into ``(test, outcome, detail)`` rows.

    Outcome is one of ``passed`` / ``failed`` / ``xpass`` / ``skipped``
    / ``expected`` (classification mirrors the pixel ingestor).
    ``detail`` concatenates failure type/message/text.  Raises
    :class:`TriageError` fail-closed on any malformed input.
    """
    try:
        raw = Path(path).read_bytes()
    except OSError as exc:
        raise TriageError("cannot read JUnit XML %s: %s" % (path, exc))
    raw = _ILLEGAL_BYTES_RE.sub(b"", raw)
    try:
        root = ET.fromstring(raw)
    except ET.ParseError as exc:
        raise TriageError("malformed JUnit XML %s: %s" % (path, exc))
    if _local(root.tag) not in ("testsuite", "testsuites"):
        raise TriageError("malformed JUnit XML %s: root is <%s>, want "
                          "<testsuite> or <testsuites>"
                          % (path, _local(root.tag)))
    entries = []
    for tc in root.iter():
        if _local(tc.tag) != "testcase":
            continue
        name = tc.get("name")
        if not name or not name.strip():
            raise TriageError("malformed JUnit XML %s: testcase without "
                              "a name" % (path,))
        match = _TESTCASE_NAME_RE.match(name)
        if match:
            test = match.group("test")
            if "(" in test or ")" in test:
                raise TriageError("malformed JUnit XML %s: testcase name %r "
                                  "carries parens" % (path, name))
        else:
            if "(" in name or ")" in name:
                raise TriageError("malformed JUnit XML %s: testcase name %r "
                                  "has a malformed way suffix" % (path, name))
            test = name.strip()
        outcome, detail, is_error = "passed", "", False
        for child in tc:
            tag = _local(child.tag)
            if tag == "skipped":
                outcome = "skipped"
                break
            if tag in ("failure", "error"):
                is_error = tag == "error"
                ftype = (child.get("type") or "")
                message = (child.get("message") or "")
                text = "".join(child.itertext())
                detail = ("%s %s %s" % (ftype, message, text)).strip()
                folded = ftype.casefold()
                if "unexpected pass" in folded:
                    outcome = "xpass"
                elif "unexpected failure" in folded:
                    outcome = "failed"
                elif "expected fail" in folded or "fragile" in folded:
                    outcome = "expected"
                else:
                    outcome = "failed"
                break
        entries.append((test, outcome, detail, is_error))
    if not entries:
        raise TriageError("empty JUnit XML %s: zero testcases, refusing "
                          "triage" % (path,))
    return entries


def classify(outcome, detail, is_error=False):
    """Map one failing/XPASS testcase to a normalized ``(bucket, detail)``."""
    if outcome == "xpass":
        return ("xpass", "")
    text = detail or ""
    folded = text.casefold()
    if "backpack" in folded or ".bkp" in folded:
        return ("backpack-gated", "")
    match = _FOREIGN_OP_RE.search(text)
    if match or "foreign operation" in folded or "foreign op" in folded:
        return ("missing-foreign-op", match.group(1) if match else "")
    match = _PACKAGE_FLAG_RE.search(text) or _PACKAGE_RE.search(text)
    if match and ("package" in folded):
        pkg = match.group(1).strip(".,:;'\"")
        if pkg and pkg.casefold() not in ("is", "refused"):
            return ("package-refusal", pkg)
    if "package" in folded and ("cannot find" in folded
                                or "unknown package" in folded
                                or "refused" in folded):
        return ("package-refusal", "")
    match = _FLAG_RE.search(text)
    if match:
        flag = (match.group(1) or "").strip(".,:;'\"")
        if not flag or not flag.startswith("-"):
            token = _FLAG_TOKEN_RE.search(text)
            flag = token.group(1) if token else ""
        return ("unsupported-flag", flag)
    if "unsupported" in folded and "flag" in folded:
        token = _FLAG_TOKEN_RE.search(text)
        return ("unsupported-flag", token.group(1) if token else "")
    match = _EXIT_CODE_RE.search(text)
    if match:
        return ("exit-code-%s" % match.group(1), match.group(1))
    if ("bad stderr" in folded or "bad stdout" in folded
            or "stderr mismatch" in folded or "stdout mismatch" in folded
            or "output mismatch" in folded):
        return ("stderr-mismatch", "")
    if is_error or _EXCEPTION_RE.search(text):
        return ("exception", "")
    return ("exception", "")


def _source_label(path):
    path = Path(path)
    return path.parent.name if path.parent.name else path.stem


def _cluster_rows(rows, by_name, top):
    """Group classified rows into deterministic cluster dicts."""
    groups = {}
    for test, _outcome, detail, is_error in rows:
        bucket, key = classify(_outcome, detail, is_error)
        groups.setdefault((bucket, key), []).append(test)
    clusters = []
    for (bucket, key), tests in groups.items():
        tests = sorted(set(tests))
        suites = {}
        for test in tests:
            candidates = by_name.get(test)
            suite = candidates[0] if candidates and len(candidates) == 1 else "unknown"
            suites[suite] = suites.get(suite, 0) + 1
        clusters.append({
            "bucket": bucket,
            "detail": key,
            "count": len(tests),
            "suites": dict(sorted(suites.items())),
            "representative_tests": tests[:REPRESENTATIVE_LIMIT],
            "tests": tests,
        })
    clusters.sort(key=lambda c: (-c["count"], c["bucket"], c["detail"]))
    return clusters[:top]


def build_report(junit_paths, catalog_path, top=20):
    """Build the deterministic triage report; fail closed on bad input."""
    if isinstance(top, bool) or not isinstance(top, int) or top < 1:
        raise TriageError("--top must be a positive integer, got %r" % (top,))
    paths = [str(p) for p in (junit_paths or [])]
    if not paths:
        raise TriageError("no JUnit files given, refusing triage")
    by_name = load_catalog(catalog_path)
    per_file = []
    all_clusters = {}
    totals = {"testcases": 0, "passed": 0, "failed": 0, "xpass": 0,
              "skipped": 0, "expected": 0}
    for path in sorted(paths):
        entries = parse_junit(path)
        file_totals = {"testcases": 0, "passed": 0, "failed": 0, "xpass": 0,
                       "skipped": 0, "expected": 0}
        actionable = []
        for test, outcome, detail, is_error in entries:
            file_totals["testcases"] += 1
            file_totals[outcome] += 1
            if outcome in ("failed", "xpass"):
                actionable.append((test, outcome, detail, is_error))
        for key in totals:
            totals[key] += file_totals[key]
        clusters = _cluster_rows(actionable, by_name, top)
        per_file.append({
            "source": _source_label(path),
            "path": path,
            "totals": file_totals,
            "clusters": clusters,
        })
        # Merge from the *untruncated* per-file clusters: merging the
        # top-truncated lists can drop the global top cluster entirely
        # (second in every file, first overall) and undercounts it.
        for cluster in _cluster_rows(actionable, by_name, len(actionable) + 1):
            gkey = (cluster["bucket"], cluster["detail"])
            merged = all_clusters.setdefault(gkey, {"tests": set()})
            merged["tests"].update(cluster["tests"])
    merged_clusters = []
    for (bucket, key), data in all_clusters.items():
        # Recount suites from the distinct merged tests so per-suite
        # counts always sum to ``count`` (summing per-file counts
        # double-counts tests present in several files).
        suites = {}
        for test in data["tests"]:
            candidates = by_name.get(test)
            suite = candidates[0] if candidates and len(candidates) == 1 else "unknown"
            suites[suite] = suites.get(suite, 0) + 1
        merged_clusters.append({
            "bucket": bucket,
            "detail": key,
            "count": len(data["tests"]),
            "suites": dict(sorted(suites.items())),
            "representative_tests": sorted(data["tests"])[:REPRESENTATIVE_LIMIT],
            "tests": sorted(data["tests"]),
        })
    merged_clusters.sort(key=lambda c: (-c["count"], c["bucket"], c["detail"]))
    return {
        "schema": SCHEMA,
        "meta": {
            "catalog": str(catalog_path),
            "junit": sorted(paths),
            "top": top,
        },
        "totals": totals,
        "clusters": merged_clusters[:top],
        "per_file": per_file,
    }


def render_markdown(report):
    """Render the report as deterministic Markdown."""
    lines = [
        "# Pixel top-cluster triage",
        "",
        "Totals: %(testcases)d testcases, %(passed)d passed, "
        "%(failed)d failed, %(xpass)d xpass, %(skipped)d skipped, "
        "%(expected)d expected." % report["totals"],
        "",
        "| bucket | detail | count | suites | representative tests |",
        "| --- | --- | --- | --- | --- |",
    ]
    for cluster in report["clusters"]:
        suites = ", ".join("%s=%d" % item for item in cluster["suites"].items())
        reps = ", ".join(cluster["representative_tests"])
        cells = [cluster["bucket"], cluster["detail"], str(cluster["count"]),
                 suites, reps]
        lines.append("| %s |" % " | ".join(c.replace("|", "\\|") for c in cells))
    lines.append("")
    return "\n".join(lines)


def main(argv=None):
    parser = argparse.ArgumentParser(
        description="Cluster pixel JUnit failures/XPASS into "
                    "deterministic remediation buckets (read-only).")
    parser.add_argument("--junit", nargs="+", required=True, metavar="PATH",
                        help="JUnit XML file(s), e.g. pixel-out/<variant>/junit.xml")
    parser.add_argument("--catalog", default=str(DEFAULT_CATALOG),
                        metavar="PATH",
                        help="testsuite catalog (default: %(default)s)")
    parser.add_argument("--json-out", metavar="PATH",
                        help="write the JSON report here")
    parser.add_argument("--md-out", metavar="PATH",
                        help="write the Markdown report here")
    parser.add_argument("--top", type=int, default=20, metavar="N",
                        help="top-N clusters to report (default: 20)")
    args = parser.parse_args(argv)
    try:
        report = build_report(args.junit, args.catalog, top=args.top)
    except TriageError as exc:
        print("pixel_top_cluster_triage: %s" % exc, file=sys.stderr)
        return 1
    text = json.dumps(report, sort_keys=True, indent=2) + "\n"
    if args.json_out:
        Path(args.json_out).write_text(text, encoding="utf-8")
    if args.md_out:
        Path(args.md_out).write_text(render_markdown(report), encoding="utf-8")
    if not args.json_out and not args.md_out:
        sys.stdout.write(text)
    return 0


if __name__ == "__main__":
    sys.exit(main())
