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
import unittest
import xml.etree.ElementTree as ET
from pathlib import Path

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


if __name__ == "__main__":
    unittest.main()
