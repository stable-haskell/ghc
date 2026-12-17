#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Triad for raw upstream GHC JUnit shards in pixel_3mac_orchestrator.

Upstream ``testsuite/driver/junit.py`` emits ``tests=total_tests``
while only emitting rows for expected passes, unexpected
failures/passes, stat failures, fragile failures and framework
failures.  Expected failures, fragile passes and skipped ways are
summary counters without rows, so ``tests != rows`` on a complete
raw shard.  The narrow path must pair the exact upstream schema
with a sibling ``summary.txt`` whose counters and arithmetic
exactly account for every row; the generic ``tests == rows`` path
is unchanged.
"""

import hashlib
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


def _load_orch():
    spec = importlib.util.spec_from_file_location(
        "pixel_3mac_orchestrator", ORCH)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


orch = _load_orch()

# (kind, count) defaults: every emitted row kind plus the two
# counter-only buckets (expected failures, fragile passes).
KINDS = ("pass", "unexpfail", "unexppass", "stat", "fragilefail",
         "framework")


def _build(directory: Path, *, counts=None, exp_fail=0, fragile_pass=0,
           skipped=0, missing=0, warnings=0, total_tests=10,
           header_failures=None, header_errors=None, header_tests=None,
           summary_over=None, write_summary=True, sections=True,
           alt_name=None, tag=""):
    """Write one raw-GHC junit.xml + sibling summary.txt pair."""
    directory.mkdir(parents=True, exist_ok=True)
    merged = {k: 0 for k in KINDS}
    merged.update(counts or {})
    counts = merged
    cases = []  # (name, way, kind)
    for kind in KINDS:
        for i in range(counts[kind]):
            name = alt_name if (alt_name and i == 0 and
                                kind == "pass") else "%s%s%d" % (tag, kind, i)
            cases.append((name, "normal", kind))
    fragile_total = counts["fragilefail"] + fragile_pass
    # Upstream case identity: framework failures are additive
    # annotations, not case-consuming buckets (testlib.framework_fail).
    total_cases = (skipped + counts["pass"] + exp_fail
                   + counts["unexpfail"] + counts["unexppass"]
                   + counts["stat"] + fragile_total)
    suite = ET.Element("testsuite", {
        "id": "0", "package": "ghc",
        "tests": str(total_tests if header_tests is None else header_tests),
        "failures": str(counts["unexpfail"] + counts["unexppass"]
                        + counts["stat"]
                        if header_failures is None else header_failures),
        "errors": str(counts["framework"]
                      if header_errors is None else header_errors),
        "timestamp": "2026-12-17T05:31:55.831846"})
    type_of = {"unexpfail": "unexpected failure",
               "unexppass": "unexpected pass",
               "stat": "stat failure",
               "fragilefail": "fragile failure"}
    for name, way, kind in cases:
        tc = ET.SubElement(suite, "testcase",
                           {"classname": way, "name": "%s(%s)" % (name, way)})
        if kind in type_of:
            ET.SubElement(tc, "failure",
                          {"type": type_of[kind],
                           "message": "reason"}).text = "x"
        elif kind == "framework":
            ET.SubElement(tc, "error",
                          {"type": "framework failure",
                           "message": "reason"}).text = "x"
    doc = ET.Element("testsuites")
    doc.append(suite)
    xml_path = directory / "junit.xml"
    ET.ElementTree(doc).write(str(xml_path), encoding="utf-8")
    if not write_summary:
        return xml_path
    s = {"total_tests": total_tests, "total_cases": total_cases,
         "skipped": skipped, "missing": missing,
         "exp_pass": counts["pass"], "exp_fail": exp_fail,
         "framework": counts["framework"], "warnings": warnings,
         "unexp_pass": counts["unexppass"],
         "unexp_fail": counts["unexpfail"], "stat": counts["stat"],
         "fragile": fragile_total}
    s.update(summary_over or {})
    lines = [""]
    listed = [c for c in cases if c[2] in ("unexpfail", "unexppass",
                                           "stat", "framework")
              and not c[0].endswith(".T")]
    if listed:
        lines += ["Unexpected results from:",
                  'TEST="' + " ".join(sorted({c[0] for c in listed})) + '"',
                  ""]
    lines += [
        "SUMMARY for test run started at Wed Dec 16 23:17:55 2026 ",
        "6:13:59.957922 spent to go through",
        "%d total tests, which gave rise to" % s["total_tests"],
        "%d test cases, of which" % s["total_cases"],
        "%d were skipped" % s["skipped"],
        "%d had missing libraries" % s["missing"], "",
        "%d expected passes" % s["exp_pass"],
        "%d expected failures" % s["exp_fail"], "",
        "%d caused framework failures" % s["framework"],
        "%d caused framework warnings" % s["warnings"],
        "%d unexpected passes" % s["unexp_pass"],
        "%d unexpected failures" % s["unexp_fail"],
        "%d unexpected stat failures" % s["stat"],
        "%d fragile tests" % s["fragile"], ""]
    if sections:
        heads = {"unexppass": "Unexpected passes:\n",
                 "unexpfail": "Unexpected failures:\n",
                 "stat": "Unexpected stat failures:\n",
                 "framework": "Framework failures:\n"}
        for kind, head in heads.items():
            members = [c for c in cases if c[2] == kind]
            if members:
                lines.append(head.rstrip("\n"))
                for name, way, _k in sorted(members):
                    lines.append("   suite/tests/%s  %s [reason] (%s)"
                                 % (name, name, way))
                lines.append("")
    (directory / "summary.txt").write_text(
        "\n".join(lines) + "\n", encoding="utf-8")
    return xml_path


FULL = {"pass": 3, "unexpfail": 2, "unexppass": 1, "stat": 1,
        "fragilefail": 1, "framework": 1}


class RawGhcJunitTriad(unittest.TestCase):
    def test_regression_complete_raw_shard_validates(self):
        # tests (10) != emitted rows (9): expected failures are
        # counter-only, so the generic tests==rows check refuses
        # this complete upstream shard before the fix.
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            before = {}
            paths = []
            for k in range(3):
                p = _build(Path(td) / ("darwin-%d" % (k + 3)), counts=FULL,
                           exp_fail=2, fragile_pass=1, skipped=4,
                           missing=1, total_tests=11)
                paths.append(str(p))
                for f in (p, p.with_name("summary.txt")):
                    before[str(f)] = hashlib.sha256(f.read_bytes()).hexdigest()
            self.assertEqual(orch.validate_shard_xml(paths[0]), 9)
            checked = orch.check_shard_completeness(paths)
            self.assertEqual([n for _p, n in checked], [9, 9, 9])
            for f, digest in before.items():
                self.assertEqual(hashlib.sha256(
                    Path(f).read_bytes()).hexdigest(), digest)

    def test_positive_local_shard_xml_collect_dry_run(self):
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            paths = [str(_build(Path(td) / ("s%d" % k), counts=FULL,
                                exp_fail=1, fragile_pass=2, skipped=3,
                                total_tests=7, tag="s%d" % k))
                     for k in range(3)]
            out = Path(td) / "out"
            rc = orch.main(["--dry-run", "collect", "--target",
                            "temurin-jar", "--way", "normal",
                            "--no-ingest", "--out-dir", str(out),
                            "--shard-xml", *paths])
            self.assertEqual(rc, 0)
            self.assertEqual(
                len(list(ET.parse(out / "merged-junit.xml")
                         .iter("testcase"))), 27)

    def test_positive_generic_ordinary_junit_unchanged(self):
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "plain.xml"
            p.write_text(
                '<testsuites><testsuite tests="2" failures="1">'
                '<testcase classname="normal" name="a(normal)"/>'
                '<testcase classname="normal" name="b(normal)">'
                '<failure type="failure"/></testcase>'
                '</testsuite></testsuites>', encoding="utf-8")
            self.assertEqual(orch.validate_shard_xml(str(p)), 2)

    def test_negative_raw_mismatches_refuse(self):
        import tempfile
        variants = [
            ("missing summary", dict(write_summary=False)),
            ("exp_fail arithmetic", dict(summary_over={"exp_fail": 3})),
            ("skipped arithmetic", dict(summary_over={"skipped": 5})),
            ("fragile arithmetic", dict(summary_over={"fragile": 3})),
            ("header failures", dict(header_failures=99)),
            ("header errors", dict(header_errors=99)),
            ("header tests", dict(header_tests=99)),
            ("summary pass count", dict(summary_over={"exp_pass": 4})),
            ("summary unexp fail", dict(summary_over={"unexp_fail": 1})),
            ("summary total cases", dict(summary_over={"total_cases": 99})),
        ]
        for label, over in variants:
            with self.subTest(label), tempfile.TemporaryDirectory() as td:
                kw = dict(counts=FULL, exp_fail=2, fragile_pass=1,
                          skipped=4, total_tests=11)
                kw.update(over)
                p = _build(Path(td) / "d", **kw)
                with self.assertRaises(ValueError):
                    orch.validate_shard_xml(str(p))

    def test_negative_ambiguous_fake_and_schema_refuse(self):
        import tempfile
        with tempfile.TemporaryDirectory() as td:
            # Ambiguous summary: duplicate counter line.
            p = _build(Path(td) / "dup", counts=FULL, exp_fail=2,
                       fragile_pass=1, skipped=4, total_tests=11)
            sp = p.with_name("summary.txt")
            sp.write_text(sp.read_text(encoding="utf-8")
                          + "4 unexpected failures\n", encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(p))
            # Missing counter line.
            p = _build(Path(td) / "miss", counts=FULL, exp_fail=2,
                       fragile_pass=1, skipped=4, total_tests=11)
            sp = p.with_name("summary.txt")
            sp.write_text(sp.read_text(encoding="utf-8").replace(
                "2 expected failures\n", ""), encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(p))
            # Fake extra row: counters no longer account for rows.
            p = _build(Path(td) / "fake", counts=FULL, exp_fail=2,
                       fragile_pass=1, skipped=4, total_tests=11)
            tree = ET.parse(str(p))
            ET.SubElement(tree.getroot().find("testsuite"), "testcase",
                          {"classname": "normal", "name": "ghost(normal)"})
            tree.write(str(p), encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(p))
            # Duplicate (name, way) key.
            p = _build(Path(td) / "dupkey", counts=FULL, exp_fail=2,
                       fragile_pass=1, skipped=4, total_tests=11)
            tree = ET.parse(str(p))
            ET.SubElement(tree.getroot().find("testsuite"), "testcase",
                          {"classname": "normal", "name": "pass0(normal)"})
            tree.write(str(p), encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(p))
            # Section details disagreeing with emitted rows.
            p = _build(Path(td) / "sect", counts=FULL, exp_fail=2,
                       fragile_pass=1, skipped=4, total_tests=11)
            sp = p.with_name("summary.txt")
            sp.write_text(sp.read_text(encoding="utf-8").replace(
                "unexpfail0 [reason]", "ghost [reason]"), encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(p))
            # Truncated XML and generic truncated shard still refuse.
            p = Path(td) / "trunc.xml"
            p.write_text('<testsuites><testsuite tests="5">'
                         '<testcase name="a(normal)"/>', encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(p))
            p = Path(td) / "generic.xml"
            p.write_text(
                '<testsuites><testsuite tests="2">'
                '<testcase classname="normal" name="a(normal)"/>'
                '</testsuite></testsuites>', encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(p))


def _collect_args(**over):
    kw = {"target": "temurin-jar", "way": "normal", "hosts": None,
          "remote_dir": "~/campaign", "shard_xml": None,
          "out_dir": None, "commit": None, "no_ingest": True,
          "skip_dashboard_refresh": True, "dry_run": False,
          "fail_only": False}
    kw.update(over)
    return type("Args", (), kw)()


def _fake_run(remote_root, *, summary_mode="ok", calls=None):
    """Fake ``remote_ssh.sh --rsync`` copying from a fixture tree.

    ``summary_mode``: ``ok`` copy the shard's own summary, ``cross``
    copy the next shard's summary, ``missing`` fail like rsync on an
    absent remote file (rc 23, no destination written).
    """
    def run(argv, **_kw):
        if calls is not None:
            calls.append(list(argv))
        src, dest = argv[-2], argv[-1]
        remote_path = src.split(":", 1)[1]
        parts = Path(remote_path).parts
        shard = [p for p in parts if p.startswith("shard-")][0]
        segment = ("failonly-out" if "failonly-out" in parts
                   else "pixel-out")
        name = parts[-1]
        if name == "summary.txt" and summary_mode == "missing":
            return mock.Mock(returncode=23, stdout="",
                               stderr="rsync: no such file")
        fixture_dir = Path(remote_root) / shard / segment
        if name == "summary.txt" and summary_mode == "cross":
            k = int(shard.split("-")[1])
            fixture_dir = (Path(remote_root)
                           / ("shard-%d" % (k % 3 + 1)) / segment)
        src_file = fixture_dir / name
        if not src_file.is_file():
            return mock.Mock(returncode=23, stdout="",
                               stderr="rsync: no such file")
        Path(dest).parent.mkdir(parents=True, exist_ok=True)
        Path(dest).write_bytes(src_file.read_bytes())
        return mock.Mock(returncode=0, stdout="", stderr="")
    return run


def _raw_remote_tree(root: Path, segment: str = "pixel-out") -> None:
    for k in (1, 2, 3):
        _build(root / ("shard-%d" % k) / segment, counts=FULL,
               exp_fail=1, fragile_pass=1, skipped=2, total_tests=8,
               tag="s%d" % k)


def _generic_remote_tree(root: Path, segment: str = "pixel-out") -> None:
    for k in (1, 2, 3):
        d = root / ("shard-%d" % k) / segment
        d.mkdir(parents=True, exist_ok=True)
        suite = ET.Element("testsuite", {"name": "shard",
                                         "tests": "1"})
        ET.SubElement(suite, "testcase",
                      {"classname": "normal",
                       "name": "t%d(normal)" % k})
        doc = ET.Element("testsuites")
        doc.append(suite)
        ET.ElementTree(doc).write(str(d / "junit.xml"),
                                  encoding="utf-8")


class GenericPackageGate(unittest.TestCase):
    def test_regression_generic_other_package_not_raw(self):
        # All six raw attribute keys, tests==rows, package="other":
        # before the fix this entered the raw branch and was
        # rejected for id/package != 0/ghc despite being a valid
        # generic shard claiming exactly the rows it carries.
        xml = ('<testsuites><testsuite id="0" package="other" tests="1" '
               'failures="0" errors="0" '
               'timestamp="2026-12-17T05:31:55.831846">'
               '<testcase classname="normal" name="a(normal)"/>'
               '</testsuite></testsuites>')
        with tempfile.TemporaryDirectory() as td:
            p = Path(td) / "junit.xml"
            p.write_text(xml, encoding="utf-8")
            self.assertEqual(orch.validate_shard_xml(str(p)), 1)

    def test_positive_only_id0_package_ghc_enters_raw(self):
        with tempfile.TemporaryDirectory() as td:
            p = _build(Path(td) / "d", counts=FULL, exp_fail=1,
                       fragile_pass=1, skipped=2, total_tests=8)
            self.assertEqual(orch.validate_shard_xml(str(p)), 9)

    def test_negative_other_package_keeps_generic_equality(self):
        # A non-ghc suite must not use the raw path to explain a
        # tests/rows gap, even beside a summary.txt.
        with tempfile.TemporaryDirectory() as td:
            d = Path(td) / "d"
            _build(d, counts=FULL, exp_fail=1, fragile_pass=1,
                   skipped=2, total_tests=8)
            tree = ET.parse(str(d / "junit.xml"))
            tree.getroot().find("testsuite").set("package", "other")
            tree.write(str(d / "junit.xml"), encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(d / "junit.xml"))
            # id != 0 with package ghc is likewise generic-only.
            tree.getroot().find("testsuite").set("package", "ghc")
            tree.getroot().find("testsuite").set("id", "7")
            tree.write(str(d / "junit.xml"), encoding="utf-8")
            with self.assertRaises(ValueError):
                orch.validate_shard_xml(str(d / "junit.xml"))


class RemoteCollectRawPairing(unittest.TestCase):
    def test_positive_remote_raw_pairs_fetch_into_fresh_private_dir(self):
        with tempfile.TemporaryDirectory() as td:
            remote = Path(td) / "remote"
            _raw_remote_tree(remote)
            out = Path(td) / "out"
            out.mkdir()
            # Stale leftovers a naive flat fetch could pair against.
            (out / "summary.txt").write_text("stale", encoding="utf-8")
            (out / "shard-1-junit.xml").write_text("stale",
                                                   encoding="utf-8")
            calls = []
            with mock.patch.object(subprocess, "run",
                                   side_effect=_fake_run(
                                       remote, calls=calls)):
                rc = orch.cmd_collect(_collect_args(out_dir=str(out)))
            self.assertEqual(rc, 0)
            self.assertEqual(len(list(
                ET.parse(out / "merged-junit.xml").iter("testcase"))), 27)
            self.assertEqual((out / "summary.txt").read_text(
                encoding="utf-8"), "stale")
            dests = [a[-1] for a in calls]
            self.assertEqual(len(calls), 6)
            run_dirs = {Path(d).parents[1] for d in dests}
            self.assertEqual(len(run_dirs), 1)
            run_dir = run_dirs.pop()
            self.assertEqual(run_dir.parent, out)
            self.assertEqual(run_dir.stat().st_mode & 0o777, 0o700)
            for k in (1, 2, 3):
                self.assertTrue(
                    (run_dir / ("shard-%d" % k) / "junit.xml").is_file())
                self.assertTrue(
                    (run_dir / ("shard-%d" % k) / "summary.txt").is_file())
            for argv in calls:
                host = [a for a in argv if ":" in a][0].split(":", 1)[0]
                remote_path = argv[-2].split(":", 1)[1]
                self.assertEqual(
                    argv, orch.build_fetch_argv(host, remote_path,
                                                argv[-1]))

    def test_positive_remote_generic_tolerates_absent_summary(self):
        with tempfile.TemporaryDirectory() as td:
            remote = Path(td) / "remote"
            _generic_remote_tree(remote)
            out = Path(td) / "out"
            with mock.patch.object(subprocess, "run",
                                   side_effect=_fake_run(
                                       remote, summary_mode="missing")):
                rc = orch.cmd_collect(_collect_args(out_dir=str(out)))
            self.assertEqual(rc, 0)
            self.assertEqual(len(list(
                ET.parse(out / "merged-junit.xml").iter("testcase"))), 3)

    def test_positive_remote_dry_run_plans_pairs_without_creating(self):
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "out"
            buf = io.StringIO()
            with mock.patch.object(sys, "stdout", buf), \
                    mock.patch.object(
                        subprocess, "run",
                        side_effect=AssertionError("transport")):
                rc = orch.cmd_collect(_collect_args(
                    out_dir=str(out), dry_run=True))
            self.assertEqual(rc, 0)
            self.assertFalse(out.exists())
            plan = buf.getvalue()
            self.assertEqual(plan.count("FETCH shard-"), 6)
            self.assertIn("summary.txt", plan)

    def test_negative_remote_raw_cross_shard_summary_refuses(self):
        with tempfile.TemporaryDirectory() as td:
            remote = Path(td) / "remote"
            _raw_remote_tree(remote)
            out = Path(td) / "out"
            with mock.patch.object(subprocess, "run",
                                   side_effect=_fake_run(
                                       remote, summary_mode="cross")):
                with self.assertRaises(SystemExit) as ctx:
                    orch.cmd_collect(_collect_args(out_dir=str(out)))
            self.assertEqual(ctx.exception.code, 2)
            self.assertFalse((out / "merged-junit.xml").exists())

    def test_negative_remote_raw_missing_summary_refuses(self):
        with tempfile.TemporaryDirectory() as td:
            remote = Path(td) / "remote"
            _raw_remote_tree(remote)
            out = Path(td) / "out"
            with mock.patch.object(subprocess, "run",
                                   side_effect=_fake_run(
                                       remote, summary_mode="missing")):
                with self.assertRaises(SystemExit) as ctx:
                    orch.cmd_collect(_collect_args(out_dir=str(out)))
            self.assertEqual(ctx.exception.code, 2)
            self.assertFalse((out / "merged-junit.xml").exists())


class RemoteFailOnlyRawPairing(unittest.TestCase):
    def _args(self, out, **over):
        kw = dict(out_dir=str(out), fail_only=True)
        kw.update(over)
        return _collect_args(**kw)

    def test_positive_remote_failonly_raw_pairs_privately_publishes_flat(self):
        with tempfile.TemporaryDirectory() as td:
            remote = Path(td) / "remote"
            _raw_remote_tree(remote, segment="failonly-out")
            out = Path(td) / "out"
            out.mkdir()
            (out / "summary.txt").write_text("stale", encoding="utf-8")
            stale_flat = out / "failonly-shard-1-junit.xml"
            stale_flat.write_text("stale-flat", encoding="utf-8")
            complete = out / "shard-1-junit.xml"
            complete.write_text("complete shard", encoding="utf-8")
            calls = []
            with mock.patch.object(subprocess, "run",
                                   side_effect=_fake_run(
                                       remote, calls=calls)):
                rc = orch.cmd_collect(self._args(out))
            self.assertEqual(rc, 0)
            self.assertEqual(len(list(ET.parse(
                out / "failonly-merged-junit.xml").iter("testcase"))), 27)
            self.assertFalse((out / "merged-junit.xml").exists())
            # Legacy flat visible names published, complete shard kept.
            for k in (1, 2, 3):
                flat = out / ("failonly-shard-%d-junit.xml" % k)
                self.assertEqual(len(list(ET.parse(
                    str(flat)).iter("testcase"))), 9)
            self.assertEqual(complete.read_text(encoding="utf-8"),
                             "complete shard")
            self.assertNotEqual(stale_flat.read_text(encoding="utf-8"),
                                "stale-flat")
            # No flat summary published; stale sibling untouched.
            self.assertEqual((out / "summary.txt").read_text(
                encoding="utf-8"), "stale")
            self.assertEqual(len(calls), 6)
            run_dirs = {Path(a[-1]).parents[1] for a in calls}
            self.assertEqual(len(run_dirs), 1)
            run_dir = run_dirs.pop()
            self.assertEqual(run_dir.parent, out)
            self.assertEqual(run_dir.stat().st_mode & 0o777, 0o700)
            for k in (1, 2, 3):
                shard_dir = run_dir / ("shard-%d" % k)
                self.assertTrue(
                    (shard_dir / ("failonly-shard-%d-junit.xml" % k)
                     ).is_file())
                self.assertTrue((shard_dir / "summary.txt").is_file())
            for argv in calls:
                host = [a for a in argv if ":" in a][0].split(":", 1)[0]
                remote_path = argv[-2].split(":", 1)[1]
                self.assertIn("/failonly-out/", remote_path)
                self.assertEqual(argv, orch.build_fetch_argv(
                    host, remote_path, argv[-1]))

    def test_positive_remote_failonly_generic_tolerates_absent_summary(self):
        with tempfile.TemporaryDirectory() as td:
            remote = Path(td) / "remote"
            _generic_remote_tree(remote, segment="failonly-out")
            out = Path(td) / "out"
            with mock.patch.object(subprocess, "run",
                                   side_effect=_fake_run(
                                       remote, summary_mode="missing")):
                rc = orch.cmd_collect(self._args(out))
            self.assertEqual(rc, 0)
            self.assertEqual(len(list(ET.parse(
                out / "failonly-merged-junit.xml").iter("testcase"))), 3)
            for k in (1, 2, 3):
                self.assertTrue(
                    (out / ("failonly-shard-%d-junit.xml" % k)).is_file())

    def test_negative_remote_failonly_missing_or_cross_summary_refuses(self):
        for mode in ("missing", "cross"):
            with self.subTest(mode=mode), \
                    tempfile.TemporaryDirectory() as td:
                remote = Path(td) / "remote"
                _raw_remote_tree(remote, segment="failonly-out")
                out = Path(td) / "out"
                out.mkdir()
                (out / "summary.txt").write_text("stale",
                                                 encoding="utf-8")
                stale_flat = out / "failonly-shard-1-junit.xml"
                stale_flat.write_text("stale-flat", encoding="utf-8")
                with mock.patch.object(subprocess, "run",
                                       side_effect=_fake_run(
                                           remote, summary_mode=mode)):
                    with self.assertRaises(SystemExit) as ctx:
                        orch.cmd_collect(self._args(out))
                self.assertEqual(ctx.exception.code, 2)
                self.assertFalse((out / "failonly-merged-junit.xml")
                                 .exists())
                self.assertFalse((out / "merged-junit.xml").exists())
                # Unadmitted XML/summary never reaches the flat names.
                self.assertEqual(stale_flat.read_text(encoding="utf-8"),
                                 "stale-flat")
                self.assertEqual((out / "summary.txt").read_text(
                    encoding="utf-8"), "stale")

    def test_negative_full_collect_protects_partial_paths(self):
        with tempfile.TemporaryDirectory() as td:
            others = []
            for label in ("a", "b"):
                p = Path(td) / ("%s.xml" % label)
                p.write_text(
                    '<testsuites><testsuite tests="1">'
                    '<testcase classname="normal" name="t-%s(normal)"/>'
                    '</testsuite></testsuites>' % label, encoding="utf-8")
                others.append(str(p))
            generic = Path(others[0]).read_bytes()
            for rel in ("failonly-out/junit.xml",
                        "nested/failonly-shard-1-junit.xml",
                        "collect-x/shard-1/failonly-shard-1-junit.xml",
                        "failonly-shard-1-junit.xml",
                        "failonly-merged-junit.xml"):
                with self.subTest(rel=rel):
                    path = Path(td) / rel
                    path.parent.mkdir(parents=True, exist_ok=True)
                    path.write_bytes(generic)
                    with self.assertRaises(SystemExit) as ctx:
                        orch.cmd_collect(_collect_args(
                            out_dir=td, fail_only=False,
                            shard_xml=[str(path), *others]))
                    self.assertEqual(ctx.exception.code, 2)
                    self.assertFalse((Path(td) / "merged-junit.xml")
                                     .exists())

    def test_negative_full_remote_collect_leaves_failonly_flat(self):
        with tempfile.TemporaryDirectory() as td:
            remote = Path(td) / "remote"
            _generic_remote_tree(remote)
            out = Path(td) / "out"
            out.mkdir()
            sentinel = out / "failonly-shard-1-junit.xml"
            sentinel.write_text("partial", encoding="utf-8")
            with mock.patch.object(subprocess, "run",
                                   side_effect=_fake_run(remote)):
                rc = orch.cmd_collect(_collect_args(out_dir=str(out)))
            self.assertEqual(rc, 0)
            self.assertEqual(sentinel.read_text(encoding="utf-8"),
                             "partial")
            self.assertTrue((out / "merged-junit.xml").is_file())
            self.assertFalse((out / "failonly-merged-junit.xml").exists())

    def test_positive_remote_failonly_dry_run_safe_legacy_plan(self):
        with tempfile.TemporaryDirectory() as td:
            out = Path(td) / "out"
            buf = io.StringIO()
            with mock.patch.object(sys, "stdout", buf), \
                    mock.patch.object(
                        subprocess, "run",
                        side_effect=AssertionError("transport")):
                rc = orch.cmd_collect(self._args(out, dry_run=True))
            self.assertEqual(rc, 0)
            self.assertFalse(out.exists())
            plan = buf.getvalue()
            self.assertEqual(plan.count("FETCH shard-"), 6)
            self.assertIn("failonly-out/summary.txt", plan)
            for k in (1, 2, 3):
                self.assertIn(str(out / ("failonly-shard-%d-junit.xml"
                                         % k)), plan)


if __name__ == "__main__":
    unittest.main()
