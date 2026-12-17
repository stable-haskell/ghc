#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for fail-only delta dispatch/collect in
``scripts/pixel_3mac_orchestrator.py``.

Regression (failing-first on the pre-slice orchestrator, which had
no ``--failures-from``/``--only``/``--fail-only`` surface at all):
leading ``--dry-run`` fail-only dispatch derives the selection,
prints distinct ``-failonly-`` labels with repeated ``--only`` +
``--shard k/3 --threads 6``, and enqueues with zero subprocesses;
fail-only collect previews into ``failonly-merged-junit.xml``
without touching the complete-run ``merged-junit.xml``.

Positive (+): exact unexpected-failure derivation (XPASS, expected,
fragile, framework, stat-bucket, skipped, other-way and absent
tests excluded), registered-names subset validation, explicit
``--only`` partitioning across shard slices, generic-failure and
classname-fallback parity with the ingestor.

Negative (-): malformed/incomplete/duplicate/wrong-shape
predecessors, empty selections, duplicate/unregistered/unsafe
(shell-meta, traversal, leading-dash) names, malformed registered
files, both selection sources at once, empty shard slices, and
``collect --fail-only`` without ``--no-ingest`` all refuse
fail-closed (exit 2) before any transport.  All side effects are
mocked; zero live calls.
"""

from __future__ import annotations

import importlib.util
import io
import subprocess
import sys
import tempfile
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
ORCH = REPO / "scripts" / "pixel_3mac_orchestrator.py"
spec = importlib.util.spec_from_file_location("orch_failonly", ORCH)
orch = importlib.util.module_from_spec(spec)
spec.loader.exec_module(orch)

REV = "0123456789abcdef0123456789abcdef01234567"
# (name, classname, kind) -- kind: None=PASS, "SKIPPED", (tag, type)
CASES = [
    ("Pass1(normal)", "normal", None),
    ("Bad1(normal)", "normal", ("failure", "unexpected failure")),
    ("Bad2(normal)", "normal", ("failure", "unexpected failure")),
    ("XPass1(normal)", "normal", ("failure", "unexpected pass")),
    ("Exp1(normal)", "normal", ("failure", "expected fail")),
    ("Frag1(normal)", "normal", ("failure", "fragile failure")),
    ("Stat1(normal)", "normal", ("failure", "stat failure")),
    ("Frame1(normal)", "normal", ("error", "framework failure")),
    ("Skip1(normal)", "normal", "SKIPPED"),
    ("OtherWay(opt)", "opt", ("failure", "unexpected failure")),
    ("Bad3", "normal", ("failure", "failure")),
    ("Bad4(normal)", "normal", ("failure", "Unexpected_Failure")),
]


def _write(path, cases=CASES, tests=None, root_tag="testsuites"):
    suite = ET.Element("testsuite", {"name": "merged-shards"})
    for name, classname, kind in cases:
        tc = ET.SubElement(suite, "testcase",
                           {"classname": classname, "name": name})
        if kind == "SKIPPED":
            ET.SubElement(tc, "skipped")
        elif kind:
            ET.SubElement(tc, kind[0], {"type": kind[1]}).text = "x"
    suite.set("tests", str(len(cases) if tests is None else tests))
    doc = ET.Element(root_tag)
    doc.append(suite)
    ET.ElementTree(doc).write(str(path), encoding="utf-8",
                              xml_declaration=True)
    return path


def _pred(td, **kw):
    return _write(Path(td) / "prior-merged-junit.xml", **kw)


def _args(**over):
    kw = {"target": "temurin-jar", "way": "normal", "rev": REV,
          "hosts": None, "remote_dir": "~/px", "priority": "P1",
          "timeout_s": 21600, "no_sync": False, "allow_dirty": True,
          "dry_run": True, "threads": "6", "failures_from": None,
          "only": None, "registered_names": None}
    kw.update(over)
    return type("Args", (), kw)()


def _collect_args(shards, out_dir, **over):
    kw = {"target": "temurin-jar", "way": "normal", "hosts": None,
          "remote_dir": None, "shard_xml": shards, "out_dir": out_dir,
          "commit": None, "no_ingest": True,
          "skip_dashboard_refresh": True, "dry_run": False,
          "fail_only": True}
    kw.update(over)
    return type("Args", (), kw)()


def _shards(td):
    out = []
    for k in (1, 2, 3):
        out.append(str(_write(Path(td) / ("s%d.xml" % k),
                              [("t%d(normal)" % k, "normal", None)])))
    return out


class Regression(unittest.TestCase):
    def test_leading_dry_run_failures_from_never_enqueues(self):
        with tempfile.TemporaryDirectory() as td:
            prior = _pred(td)
            argv = ["--dry-run", "dispatch", "--target", "temurin-jar",
                    "--way", "normal", "--allow-dirty", "--threads", "6",
                    "--failures-from", str(prior)]
            with mock.patch.object(orch, "resolve_rev", return_value=REV), \
                    mock.patch.object(orch, "check_tree_clean"), \
                    mock.patch.object(sys, "stdout", io.StringIO()) as out, \
                    mock.patch.object(subprocess, "run",
                                      side_effect=AssertionError("transport")):
                self.assertEqual(orch.main(argv), 0)
            plan = out.getvalue()
            self.assertEqual(plan.count("ENQUEUE:"), 3)
            labels = [line.split(" LABEL=")[1] for line in plan.splitlines()
                      if line.startswith("HOST=")]
            self.assertEqual(labels, [
                "pixel-temurin-jar-normal-failonly-shard-%d-3-%s" % (k, REV[:9])
                for k in range(1, 4)])
            for label in labels:
                self.assertEqual(plan.count(label), 2)  # HOST and ENQUEUE
            self.assertIn("mode=failonly only=4", plan)
            self.assertIn("--threads 6", plan)
            self.assertIn("failonly-out", plan)
            for name in ("Bad1", "Bad2", "Bad3", "Bad4"):
                self.assertIn("--only %s" % name, plan)
            self.assertNotIn("--only XPass1", plan)

    def test_fail_only_fetch_never_overwrites_complete_shard(self):
        with tempfile.TemporaryDirectory() as td:
            sentinel = Path(td) / "shard-1-junit.xml"
            sentinel.write_bytes(b"complete shard")
            argv = ["collect", "--dry-run", "--target", "temurin-jar",
                    "--way", "normal", "--fail-only", "--no-ingest",
                    "--out-dir", td, "--remote-dir", "~/campaign"]
            with mock.patch.object(sys, "stdout", io.StringIO()) as out, \
                    mock.patch.object(subprocess, "run",
                                      side_effect=AssertionError("transport")):
                self.assertEqual(orch.main(argv), 0)
            self.assertEqual(sentinel.read_bytes(), b"complete shard")
            for k in (1, 2, 3):
                self.assertIn(str(Path(td) / ("failonly-shard-%d-junit.xml" % k)),
                              out.getvalue())
            self.assertNotIn(str(sentinel), out.getvalue())

    def test_leading_dry_run_failonly_collect_keeps_merged(self):
        with tempfile.TemporaryDirectory() as td:
            out_dir = Path(td) / "out"
            out_dir.mkdir()
            sentinel = out_dir / "merged-junit.xml"
            sentinel.write_bytes(b"complete-run bytes")
            argv = ["--dry-run", "collect", "--target", "temurin-jar",
                    "--way", "normal", "--fail-only", "--no-ingest",
                    "--out-dir", str(out_dir),
                    "--shard-xml", *_shards(td)]
            with mock.patch.object(sys, "stdout", io.StringIO()) as out, \
                    mock.patch.object(subprocess, "run",
                                      side_effect=AssertionError("transport")):
                self.assertEqual(orch.main(argv), 0)
            self.assertEqual(sentinel.read_bytes(), b"complete-run bytes")
            self.assertIn("failonly-merged-junit.xml", out.getvalue())
            self.assertTrue((out_dir / "failonly-merged-junit.xml").is_file())


class Positive(unittest.TestCase):
    def test_exact_unexpected_failures_only(self):
        with tempfile.TemporaryDirectory() as td:
            self.assertEqual(
                orch.unexpected_failure_names(_pred(td), "normal"),
                ("Bad1", "Bad2", "Bad3", "Bad4"))

    def test_registered_subset_and_explicit_only_slices(self):
        with tempfile.TemporaryDirectory() as td:
            reg = Path(td) / "names"
            reg.write_text("Bad1\nBad2\nBad3\nBad4\nPass1\n",
                           encoding="utf-8")
            registered = orch.load_registered_names(reg)
            self.assertEqual(
                orch.unexpected_failure_names(_pred(td), "normal",
                                               registered=registered),
                ("Bad1", "Bad2", "Bad3", "Bad4"))
            slices = [orch.shard_slice(registered & {"Bad1", "Bad2",
                                                     "Bad3", "Bad4"}, k)
                      for k in (1, 2, 3)]
            self.assertEqual(sorted(n for s in slices for n in s),
                             ["Bad1", "Bad2", "Bad3", "Bad4"])

    def test_explicit_only_dispatch_plan_partitions(self):
        names = ["C1", "C2", "C3", "C4", "C5", "C6"]
        buf = io.StringIO()
        with mock.patch.object(orch, "check_tree_clean"), \
                mock.patch.object(sys, "stdout", buf):
            rc = orch.cmd_dispatch(_args(only=names))
        self.assertEqual(rc, 0)
        plan = buf.getvalue()
        self.assertEqual(plan.count("ENQUEUE:"), 3)
        for slice_line in [l for l in plan.splitlines()
                           if l.startswith("ONLY shard-")]:
            self.assertEqual(len(slice_line.split(": ", 1)[1].split()), 2)
        for name in names:
            self.assertIn("--only %s" % name, plan)

    def test_failonly_collect_writes_distinct_output_no_ingest(self):
        with tempfile.TemporaryDirectory() as td:
            out_dir = Path(td) / "out"
            out_dir.mkdir()
            sentinel = out_dir / "merged-junit.xml"
            sentinel.write_bytes(b"complete-run bytes")
            with mock.patch.object(subprocess, "run",
                                   side_effect=AssertionError("transport")):
                rc = orch.cmd_collect(_collect_args(_shards(td),
                                                    str(out_dir)))
            self.assertEqual(rc, 0)
            self.assertEqual(sentinel.read_bytes(), b"complete-run bytes")
            merged = ET.parse(out_dir / "failonly-merged-junit.xml")
            self.assertEqual(len(list(merged.iter("testcase"))), 3)


class Negative(unittest.TestCase):
    def assert_refuses(self, fn, *a, **kw):
        with self.assertRaises(SystemExit) as ctx:
            fn(*a, **kw)
        self.assertEqual(ctx.exception.code, 2)

    def test_bad_predecessors_refuse(self):
        with tempfile.TemporaryDirectory() as td:
            bad = Path(td) / "bad.xml"
            bad.write_text("<testsuites><testcase", encoding="utf-8")
            self.assert_refuses(orch.unexpected_failure_names,
                                bad, "normal")
            self.assert_refuses(orch.unexpected_failure_names,
                                _pred(td, tests=99), "normal")
            self.assert_refuses(orch.unexpected_failure_names,
                                _pred(td, root_tag="nope"), "normal")
            self.assert_refuses(orch.unexpected_failure_names,
                                _pred(td, cases=[]), "normal")
            passed = [("Ok1(normal)", "normal", None)]
            self.assert_refuses(orch.unexpected_failure_names,
                                _pred(td, cases=passed), "normal")
            dup = [CASES[1], CASES[1]] + CASES[2:]
            self.assert_refuses(orch.unexpected_failure_names,
                                _pred(td, cases=dup), "normal")
            malformed = [("Bad(normal", "normal",
                          ("failure", "unexpected failure"))]
            self.assert_refuses(orch.unexpected_failure_names,
                                _pred(td, cases=malformed), "normal")
            self.assert_refuses(orch.unexpected_failure_names,
                                Path(td) / "missing.xml", "normal")

    def test_unsafe_duplicate_unregistered_names_refuse(self):
        for names in (["A", "A"], ["A;rm"], ["$(x)"], ["a b"], ["-x"],
                      ["/abs"], ["../x"], ["a/b"], [""], ["ok", "nope"]):
            registered = {"A", "ok"} if names[-1] == "nope" else None
            self.assert_refuses(orch.validate_selection_names,
                                names, registered=registered)
        self.assert_refuses(
            orch.build_remote_cmd, "temurin-jar", "normal", REV, 1,
            "~/px", only_names=["A;rm"])

    def test_registered_file_defects_refuse(self):
        with tempfile.TemporaryDirectory() as td:
            for text in ("", "A\nA\n", "A\n\nB\n", "A \nB\n", "A;B\n"):
                reg = Path(td) / "names"
                reg.write_text(text, encoding="utf-8")
                self.assert_refuses(orch.load_registered_names, reg)
            self.assert_refuses(orch.load_registered_names,
                                Path(td) / "missing")

    def test_selection_source_conflicts_refuse_before_transport(self):
        with tempfile.TemporaryDirectory() as td, \
                mock.patch.object(subprocess, "run",
                                  side_effect=AssertionError("transport")):
            self.assert_refuses(
                orch.cmd_dispatch,
                _args(failures_from=str(_pred(td)), only=["Bad1"]))
            self.assert_refuses(orch.cmd_dispatch,
                                _args(only=["Only1", "Only2"]))
            self.assert_refuses(
                orch.cmd_dispatch,
                _args(failures_from=str(_pred(td)),
                      registered_names=str(Path(td) / "missing")))

    def test_local_delta_artifacts_cannot_be_relabelled_full(self):
        with tempfile.TemporaryDirectory() as td, \
                mock.patch.object(subprocess, "run",
                                  side_effect=AssertionError("transport")):
            shards = _shards(td)
            for rel in ("failonly-shard-1-junit.xml", "failonly-out/junit.xml",
                        "failonly-merged-junit.xml"):
                path = Path(td) / rel
                path.parent.mkdir(exist_ok=True)
                path.write_bytes(Path(shards[0]).read_bytes())
                self.assert_refuses(
                    orch.cmd_collect, _collect_args(
                        [str(path), *shards[1:]], td, fail_only=False))
                self.assertFalse((Path(td) / "merged-junit.xml").exists())

    def test_failonly_collect_without_no_ingest_refuses(self):
        with tempfile.TemporaryDirectory() as td, \
                mock.patch.object(subprocess, "run",
                                  side_effect=AssertionError("transport")):
            for dry in (False, True):
                self.assert_refuses(
                    orch.cmd_collect,
                    _collect_args(_shards(td), td, no_ingest=False,
                                  dry_run=dry))


if __name__ == "__main__":
    unittest.main()
