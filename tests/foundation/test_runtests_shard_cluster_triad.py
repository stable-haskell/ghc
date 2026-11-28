# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: shard resume/merge + opt mapping + cluster report.

Covers the standalone ``scripts/run_upstream_runtests.py`` shard protocol
(``--shard K/N`` over ``--only``, ``-O``/``-O1`` -> ``opt`` mapping, union
merge for resume, ``--cluster-report``) and the
``scripts/analyze_pixel_clusters.py`` compact summary (``summarize`` /
``--summary``):

* regression: ``-O``/``-O1``/``O1`` dry-run as ``--way opt`` with
  zero-Hadrian plumbing while ``normal``/``O2``/native-``optasm`` are
  unchanged; re-ingesting an identical shard is a byte-stable no-op;
  the cluster summary is deterministic across repeated analyses;
* positive (``+``): two disjoint shards merge into one run covering every
  test, the ``--cluster-report`` JSON summary matches the full report's
  parity tallies, and the ``opt`` facet labels honestly on managed
  targets;
* negative (``-``): empty shards, corrupt JUnit/summary inputs,
  mismatched target/way pairs, path-traversal selections, and corrupt
  merge/cluster inputs all fail closed with actionable errors.
"""

import importlib.util
import io
import json
import os
import tempfile
import types
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
runner = _load("run_upstream_runtests")
apc = _load("analyze_pixel_clusters")

MTIME = 1700000000

NAMES = ("SH001", "SH002", "SH003", "SH004")


def _triad_catalog():
    """Four columns: one taxonomy pixel per verdict under test."""
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "shard"}],
        "tests": [
            {"id": "sh/compile:SH001", "b": 1, "s": "sh/compile",
             "f": "testsuite/tests/sh/compile/all.T", "l": 1,
             "n": "SH001", "r": "compile", "col": 0},
            {"id": "sh/compile:SH002", "b": 1, "s": "sh/compile",
             "f": "testsuite/tests/sh/compile/all.T", "l": 2,
             "n": "SH002", "r": "compile", "col": 1},
            {"id": "sh/compile:SH003", "b": 1, "s": "sh/compile",
             "f": "testsuite/tests/sh/compile/all.T", "l": 3,
             "n": "SH003", "r": "compile",
             "g": ["expect_broken"], "xb": [4242], "col": 2},
            {"id": "sh/compile:SH004", "b": 1, "s": "sh/compile",
             "f": "testsuite/tests/sh/compile/all.T", "l": 4,
             "n": "SH004", "r": "compile", "col": 3},
        ],
    }


def _junit_for(way, failing=()):
    cases = []
    for name in NAMES:
        if name in failing:
            cases.append(
                '    <testcase classname="%(way)s" name="%(name)s(%(way)s)">'
                '<failure type="unexpected failure" message="exit code">out'
                "</failure></testcase>" % {"way": way, "name": name})
        else:
            cases.append(
                '    <testcase classname="%(way)s" name="%(name)s(%(way)s)"/>'
                % {"way": way, "name": name})
    return ("<testsuites>\n"
            '  <testsuite id="0" package="ghc" tests="%d">\n%s\n'
            "  </testsuite>\n</testsuites>\n" % (len(cases), "\n".join(cases)))


def _junit_names(way, names):
    cases = [
        '    <testcase classname="%(way)s" name="%(name)s(%(way)s)"/>'
        % {"way": way, "name": name} for name in names]
    return ("<testsuites>\n"
            '  <testsuite id="0" package="ghc" tests="%d">\n%s\n'
            "  </testsuite>\n</testsuites>\n" % (len(cases), "\n".join(cases)))


def _write_summary(root, way, failing):
    """Write the driver's verdict section backing junit ``<failure/>`` rows.

    Mirrors the real driver output (and the repo's established fixtures):
    junit unexpected-failure rows pair with an ``Unexpected failures:``
    summary section, which is the driver's final word at ingest.
    """
    summary = root / "summary.txt"
    lines = ["OVERALL SUMMARY for test run started at Thu Jan  1 00:00:00 2026",
             ""]
    if failing:
        lines.append("Unexpected failures:")
        lines.extend("   sh/compile  %s [exit code] (%s)" % (name, way)
                     for name in failing)
        lines.append("")
    summary.write_text("\n".join(lines), encoding="utf-8")
    os.utime(summary, (MTIME, MTIME))
    return summary


def _write_evidence(root, way, failing=(), names=None):
    junit = root / ("junit-%s.xml" % way.replace("/", "_"))
    junit.write_text(_junit_names(way, names) if names is not None
                     else _junit_for(way, failing), encoding="utf-8")
    os.utime(junit, (MTIME, MTIME))
    if names is None and failing:
        _write_summary(root, way, failing)
    return junit


def _ingest_args(root, **over):
    junit = over.pop("junit")
    catalog = root / "catalog.json"
    catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
    args = types.SimpleNamespace(
        junit=str(junit), summary_file=str(root / "summary.txt"),
        catalog=str(catalog), target="jvm", way="opt",
        commit="a" * 40, ingest_into=str(root / "runs.json"),
        cluster_report=None)
    for key, value in over.items():
        setattr(args, key, value)
    return args


_FACTS = {
    "platform": "aarch64-apple-darwin", "os": "darwin",
    "arch": "aarch64", "wordsize": "64", "windows": False,
    "darwin": True, "have_ncg": True, "have_interp": True,
    "unregisterised": False, "have_rts_linker": True,
    "ghc_dynamic": False, "compiler_profiled": False,
    "compiler_debugged": False, "debug_rts": True,
    "threaded_rts": True, "dynamic_rts": False,
    "target_has_smp": True, "tables_next_to_code": True,
    "leading_underscore": True,
    "libdir": "/tmp/fake-lib", "stage": "2",
}


def _stub_tree(root):
    ghc_src = root / "ghc-src"
    (ghc_src / "testsuite" / "driver").mkdir(parents=True)
    (ghc_src / "testsuite" / "driver" / "runtests.py").write_text(
        "# upstream driver\n", encoding="utf-8")
    (ghc_src / "testsuite" / "config").mkdir(parents=True)
    (ghc_src / "testsuite" / "config" / "ghc").write_text(
        "# upstream config\n", encoding="utf-8")
    return ghc_src


def _dry_run(argv):
    """Run the zero-Hadrian runner with probed plumbing stubbed."""
    with mock.patch.object(runner, "probe_compiler",
                           return_value=dict(_FACTS)), \
        mock.patch.object(runner, "resolve_ghc_pkg",
                          return_value="/tmp/fake-ghc-pkg"), \
        mock.patch.object(runner, "resolve_timeout_prog",
                          return_value="/tmp/fake-timeout"), \
        mock.patch.object(runner, "have_fast_bignum",
                          return_value=False), \
        mock.patch.object(runner, "have_gdb_readelf",
                          return_value=(False, False)):
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = runner.main(argv)
    return rc, buf.getvalue().strip().split()


class OptMappingRegressionTest(unittest.TestCase):
    """Regression: ``-O``/``-O1`` dry-run as ``--way opt``, else unchanged."""

    def _opt_dry_run(self, extra):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = _stub_tree(root)
            return _dry_run([
                "--ghc-src", str(ghc_src), "--hc", "/tmp/fake-hc",
                "--ghc-pkg", "/tmp/fake-ghc-pkg",
                "--junit", str(root / "j.xml"),
                "--summary-file", str(root / "s.txt"),
                "--only", "SH001", *extra, "--dry-run"])

    def test_o_spellings_forward_as_opt_zero_hadrian(self):
        # A bare ``-O1`` reads as a flag to argparse; the supported CLI
        # spelling is the ``--way=-O1`` equals form.
        for spelling in ("-O", "-O1", "O1", "opt"):
            with self.subTest(spelling=spelling):
                rc, printed = self._opt_dry_run(["--way=%s" % spelling])
                self.assertEqual(rc, 0)
                self.assertIn("--way", printed)
                self.assertIn("opt", printed)
                self.assertNotIn("-O", printed)
                self.assertNotIn("O1", printed)
                lowered = " ".join(printed).lower()
                self.assertNotIn("hadrian", lowered)
                self.assertNotIn("cabal", lowered)

    def test_normal_o2_and_native_optasm_unchanged(self):
        for way, target in (("normal", "jvm"), ("O2", "jvm"),
                            ("optasm", "stock-ghc-oracle")):
            with self.subTest(way=way, target=target):
                rc, printed = self._opt_dry_run(
                    ["--way", way, "--target", target])
                self.assertEqual(rc, 0)
                self.assertIn(way, printed)

    def test_only_way_alias_normalizes(self):
        rc, printed = self._opt_dry_run(["--only-way=-O1"])
        self.assertEqual(rc, 0)
        self.assertIn("opt", printed)
        self.assertNotIn("--only-way", printed)

    def test_reingest_identical_shard_is_byte_stable(self):
        # Resume of identical evidence is a strict no-op: same bytes.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit = _write_evidence(root, "opt")
            dest = root / "runs.json"
            for _ in range(2):
                args = _ingest_args(root, junit=junit,
                                    ingest_into=str(dest))
                self.assertEqual(runner.ingest_and_report(args), 0)
                first = dest.read_bytes()
            args = _ingest_args(root, junit=junit, ingest_into=str(dest))
            self.assertEqual(runner.ingest_and_report(args), 0)
            self.assertEqual(dest.read_bytes(), first)

    def test_cluster_summary_deterministic(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dest, catalog = self._two_facet_store(root)
            first = apc.summarize(apc.analyze(str(dest), str(catalog)))
            again = apc.summarize(apc.analyze(str(dest), str(catalog)))
            self.assertEqual(json.dumps(first, sort_keys=True),
                             json.dumps(again, sort_keys=True))

    @staticmethod
    def _two_facet_store(root):
        catalog = root / "catalog.json"
        catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
        dest = root / "runs.json"
        stock = _write_evidence(root, "normal")
        stock_args = _ingest_args(root, junit=stock, target="stock-ghc-oracle",
                                  way="normal", commit="b" * 40,
                                  ingest_into=str(dest))
        runner.ingest_and_report(stock_args)
        fjunit = _write_evidence(root, "opt", failing=("SH001",))
        jvm_args = _ingest_args(root, junit=fjunit, ingest_into=str(dest))
        runner.ingest_and_report(jvm_args)
        return dest, catalog


class ShardClusterPositiveTest(unittest.TestCase):
    """``+``: disjoint shards merge; cluster report matches the analysis."""

    MTIME2 = MTIME + 60

    def _shard_args(self, root, names, commit, way="opt", target="jvm"):
        junit = root / ("junit-%s.xml" % names[0])
        junit.write_text(_junit_names(way, names), encoding="utf-8")
        os.utime(junit, (MTIME, MTIME))
        return _ingest_args(root, junit=junit, target=target, way=way,
                            commit=commit,
                            ingest_into=str(root / "runs.json"))

    def test_two_shards_merge_into_full_coverage(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dest = root / "runs.json"
            first = runner.apply_shard(list(NAMES), "1/2")
            second = runner.apply_shard(list(NAMES), "2/2")
            self.assertEqual(first, ["SH001", "SH003"])
            self.assertEqual(second, ["SH002", "SH004"])
            commit = "c" * 40
            self.assertEqual(
                runner.ingest_and_report(
                    self._shard_args(root, first, commit)), 0)
            mid = json.loads(dest.read_text(encoding="utf-8"))
            self.assertEqual(len(mid["runs"]), 1)
            self.assertEqual(len(mid["runs"][0]["outcomes"]), 2)
            self.assertEqual(
                runner.ingest_and_report(
                    self._shard_args(root, second, commit)), 0)
            store = json.loads(dest.read_text(encoding="utf-8"))
            self.assertEqual(len(store["runs"]), 1)
            run = store["runs"][0]
            self.assertEqual((run["target"], run["way"]), ("jvm", "opt"))
            self.assertEqual(
                set(run["outcomes"]),
                {"sh/compile:%s" % n for n in NAMES})
            self.assertEqual(run["attempts"], 4)

    def test_cluster_report_matches_full_analysis(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
            dest = root / "runs.json"
            stock = _write_evidence(root, "normal")
            runner.ingest_and_report(
                _ingest_args(root, junit=stock, target="stock-ghc-oracle",
                             way="normal", commit="b" * 40,
                             ingest_into=str(dest)))
            failing = _write_evidence(root, "opt", failing=("SH001",))
            os.utime(failing, (self.MTIME2, self.MTIME2))
            os.utime(root / "summary.txt", (self.MTIME2, self.MTIME2))
            report_path = root / "cluster.json"
            runner.ingest_and_report(
                _ingest_args(root, junit=failing, ingest_into=str(dest),
                             cluster_report=str(report_path)))
            self.assertTrue(report_path.is_file())
            summary = json.loads(report_path.read_text(encoding="utf-8"))
            full = apc.analyze(str(dest), str(catalog))
            self.assertEqual(summary,
                             json.loads(json.dumps(apc.summarize(full),
                                                   sort_keys=True)))
            facet = [f for f in summary["facets"]
                     if (f["target"], f["way"]) == ("jvm", "opt")][0]
            self.assertEqual(facet["matched_pass"], 2)
            self.assertEqual(facet["regressed_fail"], 1)
            self.assertEqual(summary["open_cluster_count"], 1)
            cluster = summary["clusters"][0]
            self.assertEqual((cluster["suite_top"], cluster["runner"],
                              cluster["transition"], cluster["status"]),
                             ("sh", "compile", "PASS->FAIL", "open"))
            # The analyzer CLI --summary agrees byte-for-byte.
            cli_path = root / "cli-summary.json"
            self.assertEqual(
                apc.main(["--store", str(dest), "--catalog", str(catalog),
                          "--summary", str(cli_path)]), 0)
            self.assertEqual(cli_path.read_bytes(), report_path.read_bytes())

    def test_opt_facet_labels_honestly_on_managed_targets(self):
        self.assertEqual(tpm.way_display_label("opt", "jvm"), "opt (-O1)")
        self.assertEqual(tpm.way_display_label("opt", "stock-ghc-oracle"),
                         "opt (-O1)")
        self.assertEqual(tpm.facet_display_label("jvm", "opt"),
                         "jvm / opt (-O1)")


class ShardClusterRefusalNegativeTest(unittest.TestCase):
    """``-``: empty/corrupt/mismatched/traversal inputs fail closed."""

    def test_shard_requires_only_selection(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = _stub_tree(root)
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(ghc_src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--shard", "1/2",
                             "--dry-run"])
            self.assertIn("--shard requires --only", str(ctx.exception))

    def test_malformed_and_empty_shards_fail_closed(self):
        for bad in ("0/2", "3/2", "k/n", "1/0", ""):
            with self.subTest(spec=bad), self.assertRaises(ValueError):
                runner.apply_shard(list(NAMES), bad)
        # A legal spec over a singleton selection still yields an empty
        # shard for K=2: resuming it would ingest a zero-entry run.
        with self.assertRaises(ValueError) as ctx:
            runner.apply_shard(["SH001"], "2/2")
        self.assertIn("empty --shard", str(ctx.exception))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = _stub_tree(root)
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(ghc_src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--way", "opt",
                             "--only", "SH001", "--shard", "2/2",
                             "--dry-run"])
            self.assertIn("empty --shard", str(ctx.exception))

    def test_stale_optasm_on_jvm_fails_closed(self):
        self.assertEqual(
            runner.check_way_for_target("optasm", "stock-ghc-oracle"),
            "optasm")
        for target in ("jvm", "jvm-temurin25", "clr-net10", "llvm-bc"):
            with self.subTest(target=target), \
                    self.assertRaises(SystemExit) as ctx:
                runner.check_way_for_target("optasm", target)
            self.assertIn("--way opt", str(ctx.exception))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = _stub_tree(root)
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(ghc_src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--way", "optasm",
                             "--target", "jvm", "--dry-run"])
            self.assertIn("--way opt", str(ctx.exception))

    def test_only_traversal_fails_closed(self):
        for evil in ("../../etc/passwd", "/abs/path", "..\\win",
                     "sh/compile/../../SH001", ""):
            with self.subTest(evil=evil), \
                    self.assertRaises(SystemExit) as ctx:
                runner.validate_only_names([evil])
            self.assertIn("--only", str(ctx.exception))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = _stub_tree(root)
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(ghc_src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--only", "../evil",
                             "--dry-run"])
            self.assertIn("--only", str(ctx.exception))

    def test_corrupt_junit_summary_fail_closed_via_ingest(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
            dest = str(root / "runs.json")
            bad = root / "bad.xml"
            bad.write_text("<testsuites><testsuite><testcase",
                           encoding="utf-8")
            args = _ingest_args(root, junit=bad, ingest_into=dest)
            self.assertNotEqual(runner.ingest_and_report(args), 0)
            self.assertFalse(Path(dest).is_file())
            # Binary-garbage summaries are corrupt inputs, not evidence.
            junit = _write_evidence(root, "opt")
            evil = root / "summary.txt"
            evil.write_bytes(b"\xff\xfe\x00not-utf8\xff")
            args = _ingest_args(root, junit=junit, ingest_into=dest)
            self.assertNotEqual(runner.ingest_and_report(args), 0)

    def test_way_mismatch_against_evidence_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit = _write_evidence(root, "normal")
            args = _ingest_args(root, junit=junit, way="opt",
                                ingest_into=str(root / "runs.json"))
            self.assertNotEqual(runner.ingest_and_report(args), 0)

    def test_traversal_test_names_fail_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            junit = root / "evil.xml"
            junit.write_text(
                "<testsuites><testsuite id=\"0\">"
                "<testcase classname=\"opt\""
                " name=\"../../etc/passwd(opt)\"/>"
                "</testsuite></testsuite>", encoding="utf-8")
            args = _ingest_args(root, junit=junit,
                                ingest_into=str(root / "runs.json"))
            self.assertNotEqual(runner.ingest_and_report(args), 0)

    def test_corrupt_merge_inputs_fail_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_triad_catalog()), encoding="utf-8")
            junit = _write_evidence(root, "opt")
            shard = root / "shard.json"
            tpm.main(["ingest", "--catalog", str(catalog),
                      "--from-runtests", str(junit),
                      "--target", "jvm", "--way", "opt",
                      "--out", str(shard)])
            # Case 1: a corrupt destination store fails closed.
            dest = root / "runs.json"
            dest.write_text("{not json", encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                runner.merge_shard_store(str(dest), str(shard), str(catalog))
            self.assertIn("cannot merge into existing", str(ctx.exception))
            # Case 2: an empty shard store (nothing ingested) fails closed.
            empty = root / "empty.json"
            empty.write_text(json.dumps({"schema": 1, "runs": []}),
                             encoding="utf-8")
            dest.write_text(json.dumps({"schema": 1, "runs": []}),
                            encoding="utf-8")
            with self.assertRaises(SystemExit) as ctx:
                runner.merge_shard_store(str(dest), str(empty), str(catalog))
            self.assertIn("empty shard store", str(ctx.exception))
            # Case 3: a shard from a different catalog revision fails closed.
            catalog2 = dict(_triad_catalog())
            catalog2["tests"] = list(catalog2["tests"]) + [{
                "id": "sh/compile:SH999", "b": 1, "s": "sh/compile",
                "f": "testsuite/tests/sh/compile/all.T", "l": 9,
                "n": "SH999", "r": "compile", "col": 4}]
            catalog_b = root / "catalog-b.json"
            catalog_b.write_text(json.dumps(catalog2), encoding="utf-8")
            shard_b = root / "shard-b.json"
            tpm.main(["ingest", "--catalog", str(catalog_b),
                      "--from-runtests", str(junit),
                      "--target", "jvm", "--way", "opt",
                      "--out", str(shard_b)])
            dest.unlink()
            runner.merge_shard_store(str(dest), str(shard), str(catalog))
            with self.assertRaises(SystemExit) as ctx:
                runner.merge_shard_store(str(dest), str(shard_b), str(catalog))
            self.assertIn("different catalog revision", str(ctx.exception))

    def test_empty_outcome_runs_refused_by_analyzer(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            store = root / "store.json"
            store.write_text(json.dumps({
                "schema": 1,
                "runs": [{"run_id": "empty", "commit": "c",
                          "timestamp": "2026-01-01T00:00:00Z",
                          "target": "jvm", "way": "opt", "outcomes": {}}]}),
                encoding="utf-8")
            with self.assertRaises(apc.StoreError) as ctx:
                apc.analyze(str(store), None)
            self.assertIn("empty shard", str(ctx.exception))
            self.assertEqual(
                apc.main(["--store", str(store), "--no-catalog",
                          "--check"]), 2)

    def test_cluster_report_requires_ingest_and_check_writes_nothing(self):
        # main() enforces the --cluster-report/--ingest-into pairing.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            ghc_src = _stub_tree(root)
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(ghc_src), "--hc", "hc",
                             "--ghc-pkg", "pkg",
                             "--cluster-report", str(root / "c.json"),
                             "--dry-run"])
            self.assertIn("--cluster-report requires --ingest-into",
                          str(ctx.exception))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dest, catalog = OptMappingRegressionTest._two_facet_store(root)
            out = root / "must-not-exist.json"
            self.assertEqual(
                apc.main(["--store", str(dest), "--catalog", str(catalog),
                          "--check", "--summary", str(out)]), 2)
            self.assertFalse(out.exists())


if __name__ == "__main__":
    unittest.main()
