#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for ``scripts/pixel_top_cluster_triage.py`` (w262-04).

Regression leg reproduces the live pixel shapes from
``pixel-out/{temurin,graal}-jar/junit.xml``: XPASS tests (``ann01``,
``T14129``, ``th/`` suites), ``bad exit code (3)`` failures, grouped
foreign-op refusals (``calloc``, ``getpid``,
``setIOManagerControlFd``), ``-package`` refusals (``stm``,
``containers``), adapter-flag refusals and ``CheckBounds`` /
``CheckOverlap`` stderr mismatches.  Positive legs cover every bucket,
determinism and ``--top`` truncation end-to-end (module + CLI).
Negative legs fail closed on malformed XML, a wrong root, nameless or
zero testcases, a missing/malformed catalog, a missing JUnit file and
an invalid ``--top`` -- with no partial output files written.

The catalog and any golden are only ever read (INV-TEST-001/003):
nothing here mutates upstream expectations.
"""

import importlib.util
import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
SCRIPT = SCRIPTS / "pixel_top_cluster_triage.py"
LIVE_TEMURIN = REPO / "pixel-out" / "temurin-jar" / "junit.xml"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"


def _load():
    spec = importlib.util.spec_from_file_location(
        "pixel_top_cluster_triage", SCRIPT)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


triage = _load()


def _catalog(tmp, extra=()):
    tests = [
        {"id": "annotations/should_compile:ann01", "s": "annotations/should_compile", "n": "ann01", "r": "compile"},
        {"id": "annotations/should_compile:ann02", "s": "annotations/should_compile", "n": "ann02", "r": "compile"},
        {"id": "th/should_run:T14129", "s": "th/should_run", "n": "T14129", "r": "compile_and_run"},
        {"id": "th/should_run:T9999", "s": "th/should_run", "n": "T9999", "r": "compile_and_run"},
        {"id": "foreign:Tcalloc1", "s": "foreign", "n": "Tcalloc1", "r": "compile_and_run"},
        {"id": "foreign:Tgetpid1", "s": "foreign", "n": "Tgetpid1", "r": "compile_and_run"},
        {"id": "rts:TsetIOMgr", "s": "rts", "n": "TsetIOMgr", "r": "compile_and_run"},
        {"id": "stm:Tstm001", "s": "stm", "n": "Tstm001", "r": "compile_and_run"},
        {"id": "containers:Tcont001", "s": "containers", "n": "Tcont001", "r": "compile_and_run"},
        {"id": "codeGen/should_run:CheckBoundsOK", "s": "codeGen/should_run", "n": "CheckBoundsOK", "r": "compile"},
        {"id": "codeGen/should_run:CheckOverlapOK", "s": "codeGen/should_run", "n": "CheckOverlapOK", "r": "compile"},
        {"id": "backpack:Tbp001", "s": "backpack", "n": "Tbp001", "r": "backpack_compile"},
        {"id": "driver:Texc001", "s": "driver", "n": "Texc001", "r": "compile_and_run"},
        {"id": "numeric:Tbadexit3", "s": "numeric", "n": "Tbadexit3", "r": "compile_and_run"},
        {"id": "driver:Tflag001", "s": "driver", "n": "Tflag001", "r": "compile"},
        {"id": "driver:Tpass001", "s": "driver", "n": "Tpass001", "r": "compile_and_run"},
    ] + list(extra)
    path = tmp / "catalog.json"
    path.write_text(json.dumps({"schema": 1, "tests": tests}), encoding="utf-8")
    return path


def _tc(name, kind=None, type_="unexpected failure", message="", text=""):
    if kind is None:
        return '    <testcase classname="normal" name="%s(normal)"/>' % name
    return ('    <testcase classname="normal" name="%s(normal)">\n'
            '      <%s type="%s" message="%s">%s</%s>\n'
            "    </testcase>" % (name, kind, type_, message, text, kind))


def _junit(cases):
    return ("<testsuites>\n"
            '  <testsuite id="0" package="ghc" tests="%d">\n%s\n'
            "  </testsuite>\n</testsuites>\n" % (len(cases), "\n".join(cases)))


def _live_shape_junit():
    """Synthetic mirror of the live temurin/graal shapes from the task."""
    cases = [
        _tc("ann01", "failure", "unexpected pass", "unexpected pass"),
        _tc("ann02", "failure", "unexpected pass", "unexpected pass"),
        _tc("T14129", "failure", "unexpected pass", "unexpected pass"),
        _tc("T9999", "failure", "unexpected pass", "unexpected pass"),
        _tc("Tbadexit3", "failure", "unexpected failure",
            "bad exit code (3)", "Tbadexit3 [bad exit code (3)] (normal)"),
        _tc("Tcalloc1", "failure", "unexpected failure", "bad exit code (3)",
            "ghc-jvm-compiler: refused GHC.Internal.Foreign.Marshal.Alloc.calloc1: foreign operation calloc"),
        _tc("Tgetpid1", "failure", "unexpected failure", "bad exit code (3)",
            "refused: foreign operation getpid is not supported"),
        _tc("TsetIOMgr", "failure", "unexpected failure", "bad exit code (3)",
            "refused: foreign operation setIOManagerControlFd"),
        _tc("Tstm001", "failure", "unexpected failure", "bad exit code (3)",
            "cannot find package stm: -package stm is refused by the adapter"),
        _tc("Tcont001", "failure", "unexpected failure", "bad exit code (3)",
            "unknown package containers (-package containers)"),
        _tc("Tflag001", "failure", "unexpected failure", "bad exit code (3)",
            "adapter: unsupported flag -fcheck-prim-bounds"),
        _tc("CheckBoundsOK", "failure", "unexpected failure", "bad stderr",
            "CheckBoundsOK.hs stderr mismatch"),
        _tc("CheckOverlapOK", "failure", "unexpected failure", "bad stderr",
            "CheckOverlapOK stderr mismatch"),
        _tc("Tbp001", "failure", "unexpected failure", "bad exit code (3)",
            "backpack_compile gated: --backpack test is gated on this lane"),
        _tc("Texc001", "error", "java.lang.NullPointerException",
            "Exception in thread main", "java.lang.NullPointerException: boom"),
        _tc("Tpass001"),
    ]
    return _junit(cases)


def _cli(args):
    return subprocess.run(
        [sys.executable, str(SCRIPT)] + [str(a) for a in args],
        capture_output=True, text=True, timeout=120, cwd=str(REPO))


class RegressionLiveShapeTest(unittest.TestCase):
    """Regression: live-shaped XPASS/exit-3/foreign/package clusters."""

    def test_live_shape_clusters_exact(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            junit = tmp / "junit.xml"
            junit.write_text(_live_shape_junit(), encoding="utf-8")
            report = triage.build_report([junit], _catalog(tmp), top=20)
        by_bucket = {}
        for cluster in report["clusters"]:
            by_bucket.setdefault(cluster["bucket"], []).append(cluster)
        # XPASS: ann01, ann02, T14129, T9999.
        self.assertEqual(sum(c["count"] for c in by_bucket["xpass"]), 4)
        xpass = by_bucket["xpass"][0]
        self.assertEqual(xpass["tests"], ["T14129", "T9999", "ann01", "ann02"])
        self.assertEqual(xpass["suites"],
                         {"annotations/should_compile": 2, "th/should_run": 2})
        # Pure exit-code-3 wrapper (no specific refusal) stays exit-code-3.
        self.assertEqual([c["count"] for c in by_bucket["exit-code-3"]], [1])
        self.assertEqual(by_bucket["exit-code-3"][0]["tests"], ["Tbadexit3"])
        # Foreign ops split by op detail, package refusals by package.
        foreign = {c["detail"]: c["tests"] for c in by_bucket["missing-foreign-op"]}
        self.assertEqual(foreign, {"calloc": ["Tcalloc1"],
                                   "getpid": ["Tgetpid1"],
                                   "setIOManagerControlFd": ["TsetIOMgr"]})
        packages = sorted(c["detail"] for c in by_bucket["package-refusal"])
        self.assertEqual(packages, ["containers", "stm"])
        self.assertEqual(len(by_bucket["unsupported-flag"]), 1)
        self.assertEqual(by_bucket["unsupported-flag"][0]["tests"], ["Tflag001"])
        self.assertEqual(sum(c["count"] for c in by_bucket["stderr-mismatch"]), 2)
        self.assertEqual(len(by_bucket["backpack-gated"]), 1)
        self.assertEqual(len(by_bucket["exception"]), 1)
        totals = report["totals"]
        self.assertEqual(totals["testcases"], 16)
        self.assertEqual(totals["passed"], 1)
        self.assertEqual(totals["xpass"], 4)
        self.assertEqual(totals["failed"], 11)


class PositiveTriadTest(unittest.TestCase):
    """Positive (+): every bucket, determinism, --top, live-if-present."""

    def test_all_buckets_present_and_partition(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            junit = tmp / "junit.xml"
            junit.write_text(_live_shape_junit(), encoding="utf-8")
            report = triage.build_report([junit], _catalog(tmp), top=50)
        buckets = {c["bucket"] for c in report["clusters"]}
        self.assertEqual(buckets, {"xpass", "exit-code-3", "missing-foreign-op",
                                   "unsupported-flag", "package-refusal",
                                   "backpack-gated", "stderr-mismatch",
                                   "exception"})
        clustered = sum(c["count"] for c in report["clusters"])
        self.assertEqual(clustered, report["totals"]["failed"] + report["totals"]["xpass"])

    def test_deterministic_and_top_truncation(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            junit = tmp / "junit.xml"
            junit.write_text(_live_shape_junit(), encoding="utf-8")
            catalog = _catalog(tmp)
            first = triage.build_report([junit], catalog, top=2)
            again = triage.build_report([junit], catalog, top=2)
            full = triage.build_report([junit], catalog, top=50)
        self.assertEqual(json.dumps(first, sort_keys=True),
                         json.dumps(again, sort_keys=True))
        self.assertEqual(len(first["clusters"]), 2)
        self.assertLess(len(first["clusters"]), len(full["clusters"]))
        keys = [(-c["count"], c["bucket"], c["detail"]) for c in first["clusters"]]
        self.assertEqual(keys, sorted(keys))

    def test_cli_json_and_markdown_outputs(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            junit = tmp / "temurin-jar" / "junit.xml"
            junit.parent.mkdir()
            junit.write_text(_live_shape_junit(), encoding="utf-8")
            catalog = _catalog(tmp)
            json_out, md_out = tmp / "out.json", tmp / "out.md"
            proc = _cli(["--junit", junit, "--catalog", catalog,
                         "--json-out", json_out, "--md-out", md_out,
                         "--top", "5"])
            self.assertEqual(proc.returncode, 0, proc.stderr)
            doc = json.loads(json_out.read_text(encoding="utf-8"))
            self.assertEqual(doc["per_file"][0]["source"], "temurin-jar")
            self.assertEqual(doc["per_file"][0]["totals"]["xpass"], 4)
            md = md_out.read_text(encoding="utf-8")
            self.assertIn("xpass", md)
            self.assertIn("ann01", md)
            # Read-only: inputs untouched.
            self.assertIn("ann01(normal)", junit.read_text(encoding="utf-8"))

    def test_live_pixel_out_if_present(self):
        # Live--if-present verification without ever skipping: when the
        # real pixel-out artifact exists it must triage cleanly and
        # deterministically; otherwise the synthetic live shape stands in.
        if LIVE_TEMURIN.is_file() and CATALOG.is_file():
            one = triage.build_report([LIVE_TEMURIN], CATALOG, top=10)
            two = triage.build_report([LIVE_TEMURIN], CATALOG, top=10)
            self.assertEqual(json.dumps(one, sort_keys=True),
                             json.dumps(two, sort_keys=True))
            self.assertGreater(one["totals"]["testcases"], 0)
            self.assertLessEqual(len(one["clusters"]), 10)
        else:
            with tempfile.TemporaryDirectory() as td:
                tmp = Path(td)
                junit = tmp / "junit.xml"
                junit.write_text(_live_shape_junit(), encoding="utf-8")
                report = triage.build_report([junit], _catalog(tmp), top=10)
            self.assertEqual(report["totals"]["xpass"], 4)


class NegativeTriadTest(unittest.TestCase):
    """Negative (-): fail closed, no partial outputs."""

    def _expect_refused(self, files):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            catalog = _catalog(tmp)
            json_out, md_out = tmp / "out.json", tmp / "out.md"
            args = ["--catalog", catalog, "--json-out", json_out,
                    "--md-out", md_out]
            for junit in files:
                args += ["--junit", junit]
            proc = _cli(args)
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(json_out.exists())
            self.assertFalse(md_out.exists())
            return proc

    def test_malformed_xml_refused(self):
        with tempfile.TemporaryDirectory() as td:
            bad = Path(td) / "junit.xml"
            bad.write_text("<testsuites><testsuite><testcase", encoding="utf-8")
            proc = self._expect_refused([bad])
        self.assertIn("malformed", proc.stderr.casefold())

    def test_wrong_root_and_nameless_and_empty_refused(self):
        for body in ("<notjunit/>",
                     "<testsuites><testsuite><testcase/></testsuite></testsuites>",
                     "<testsuites><testsuite/></testsuites>"):
            with tempfile.TemporaryDirectory() as td:
                bad = Path(td) / "junit.xml"
                bad.write_text(body, encoding="utf-8")
                self._expect_refused([bad])

    def test_missing_catalog_and_missing_junit_refused(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            junit = tmp / "junit.xml"
            junit.write_text(_live_shape_junit(), encoding="utf-8")
            json_out = tmp / "out.json"
            proc = _cli(["--junit", junit, "--catalog", tmp / "nope.json",
                         "--json-out", json_out])
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(json_out.exists())
            proc = _cli(["--junit", tmp / "missing.xml",
                         "--catalog", _catalog(tmp),
                         "--json-out", json_out])
            self.assertNotEqual(proc.returncode, 0)
            self.assertFalse(json_out.exists())

    def test_malformed_catalog_and_bad_top_refused(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            junit = tmp / "junit.xml"
            junit.write_text(_live_shape_junit(), encoding="utf-8")
            badcat = tmp / "bad.json"
            badcat.write_text('{"tests": []}', encoding="utf-8")
            with self.assertRaises(triage.TriageError):
                triage.build_report([junit], badcat, top=5)
            with self.assertRaises(triage.TriageError):
                triage.build_report([junit], _catalog(tmp), top=0)
            proc = _cli(["--junit", junit, "--catalog", _catalog(tmp),
                         "--top", "0"])
            self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
