# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Runner tests for the full testsuite matrix (catalog x target x way).

Exercises ``scripts/run_full_testsuite_matrix.py`` with synthetic
catalogs, synthetic GHC source trees, and fake compilers under
temporary directories: way mapping, band/suite/runner selection,
only/omit SKIP discipline, sharding, resume, BLOCKED discipline,
EXPECTED_BROKEN classification, and the matrix-run schema.  The
way-applicability authority (``only_ways``/``omit_ways``/``wl``) lives
in ``scripts/testsuite_pixel_matrix.py`` and is covered here through
that module.  No real toolchain, pinned checkout, or committed report
is touched; no implementation code is edited.
"""

import importlib.util
import json
import os
import stat
import tempfile
import types
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
runner = _load("run_full_testsuite_matrix")

EXIT_ZERO_COMPILER = "#!/bin/sh\nexit 0\n"
EXIT_ONE_COMPILER = "#!/bin/sh\nexit 1\n"
# Fake compiler for run-runners: emits a program that exits 3.
EMIT_EXIT3_COMPILER = (
    "#!/bin/sh\n"
    "out=\"\"\nprev=\"\"\n"
    "for a in \"$@\"; do\n"
    "  if [ \"$prev\" = \"-o\" ]; then out=\"$a\"; fi\n"
    "  prev=\"$a\"\n"
    "done\n"
    "printf '#!/bin/sh\\nexit 3\\n' > \"$out\"\n"
    "chmod +x \"$out\"\n"
    "exit 0\n"
)


def _mini_catalog(specs, suite="s", band=1):
    """Build a synthetic catalog from ``(name, runnertype, gates, wl)``."""
    tests = []
    for i, (name, runnertype, gates, wl) in enumerate(specs):
        rec = {"id": "%s:%s" % (suite, name), "b": band, "s": suite,
               "f": "%s/all.T" % suite, "l": i + 1, "n": name,
               "r": runnertype, "col": i}
        if gates:
            rec["g"] = list(gates)
        if wl:
            rec["wl"] = dict(wl)
        tests.append(rec)
    return {"bands": [{"id": "band-%d" % band, "order": band}], "tests": tests}


def _write(path, text):
    p = Path(path)
    p.parent.mkdir(parents=True, exist_ok=True)
    p.write_text(text, encoding="utf-8")
    return p


def _write_json(path, payload):
    return _write(path, json.dumps(payload))


def _executable(path, text):
    p = _write(path, text)
    p.chmod(p.stat().st_mode | stat.S_IXUSR | stat.S_IXGRP | stat.S_IXOTH)
    return p


def _ghcsource_with(tmp, suite, names):
    """Create a synthetic GHC source tree with suite sources."""
    src = Path(tmp) / "ghcsource" / "testsuite" / "tests" / suite
    src.mkdir(parents=True, exist_ok=True)
    (src / "all.T").write_text("", encoding="utf-8")
    for name in names:
        (src / ("%s.hs" % name)).write_text("main = return ()\n",
                                            encoding="utf-8")
    return Path(tmp) / "ghcsource"


def _args(tmp, compiler, way="normal", target="jvm", ghcsource=None):
    return types.SimpleNamespace(
        way=way, target=target,
        ghcsource=str(ghcsource or (Path(tmp) / "ghcsource")),
        compiler=str(compiler), test_timeout=30)


def _out_dir(tmp):
    out = Path(tmp) / "out"
    (out / ".scratch").mkdir(parents=True, exist_ok=True)
    return out


class WayMappingTest(unittest.TestCase):
    def test_plain_compile_runs_everywhere(self):
        test = {"id": "s:a", "r": "compile", "g": []}
        for way in ("normal", "ghci", "ghci-opt", "optasm", "profasm"):
            excluded, reason = tpm.way_excluded(test, way)
            self.assertFalse(excluded, way)
            self.assertEqual(reason, "")

    def test_ghci_runner_confined_to_ghci_ways(self):
        test = {"id": "s:a", "r": "ghci_script", "g": []}
        excluded, reason = tpm.way_excluded(test, "normal")
        self.assertTrue(excluded)
        self.assertEqual(reason, "ghci-way-only")
        for way in ("ghci", "ghci-opt"):
            excluded, _ = tpm.way_excluded(test, way)
            self.assertFalse(excluded, way)

    def test_interp_gated_confined_to_ghci_ways(self):
        test = {"id": "s:a", "r": "compile", "g": ["req_interp"]}
        excluded, _ = tpm.way_excluded(test, "normal")
        self.assertTrue(excluded)
        excluded, _ = tpm.way_excluded(test, "ghci")
        self.assertFalse(excluded)

    def test_runner_records_way_and_target(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog = _mini_catalog([("A", "compile", [], None)])
            rec = runner.run_one(catalog["tests"][0],
                                 _args(tmp, comp, way="optasm", target="jvm",
                                       ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["way"], "optasm")
            self.assertEqual(rec["target"], "jvm")
            self.assertEqual(rec["status"], "PASS")

    def test_merge_run_id_encodes_target_and_way(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_path = _write_json(Path(tmp) / "catalog.json",
                                       _mini_catalog([("A", "compile", [], None)]))
            store_path = Path(tmp) / "runs.json"
            store = runner.merge_run_store(
                store_path, catalog_path,
                _args(tmp, "compiler", way="ghci", target="jvm"), [])
            self.assertEqual(store["runs"][0]["run_id"], "matrix:jvm:ghci")
            self.assertEqual(store["runs"][0]["way"], "ghci")


class SelectionTest(unittest.TestCase):
    def _catalog(self):
        cat = {"bands": [{"id": "b1", "order": 1}, {"id": "b2", "order": 2}],
               "tests": []}
        cat["tests"].append({"id": "s:A", "b": 1, "s": "s", "f": "s/all.T",
                             "l": 1, "n": "A", "r": "compile", "col": 0})
        cat["tests"].append({"id": "s:B", "b": 1, "s": "s", "f": "s/all.T",
                             "l": 2, "n": "B", "r": "compile_and_run", "col": 1})
        cat["tests"].append({"id": "t:C", "b": 2, "s": "t", "f": "t/all.T",
                             "l": 1, "n": "C", "r": "ghci_script", "col": 2})
        return cat

    def test_select_no_filters_returns_all(self):
        cat = self._catalog()
        self.assertEqual(len(runner.select_tests(cat, [], [], [])), 3)

    def test_band_zero_padded_and_csv_filters(self):
        cat = self._catalog()
        self.assertEqual([t["id"] for t in runner.select_tests(cat, ["01"], [], [])],
                         ["s:A", "s:B"])
        self.assertEqual([t["id"] for t in runner.select_tests(cat, ["1,2"], [], [])],
                         ["s:A", "s:B", "t:C"])
        self.assertEqual([t["id"] for t in runner.select_tests(cat, ["02"], ["t"], [])],
                         ["t:C"])

    def test_select_band_suite_runner_types(self):
        cat = self._catalog()
        self.assertEqual([t["id"] for t in runner.select_tests(cat, ["1"], [], [])],
                         ["s:A", "s:B"])
        self.assertEqual([t["id"] for t in runner.select_tests(cat, [], ["t"], [])],
                         ["t:C"])
        self.assertEqual([t["id"] for t in
                          runner.select_tests(cat, [], [], ["ghci_script"])],
                         ["t:C"])
        self.assertEqual(runner.select_tests(cat, ["2"], ["s"], []), [])

    def test_only_omit_skip_never_fail_or_not_run(self):
        catalog = _mini_catalog([
            ("plain", "compile", [], None),
            ("only_normal", "compile", [], {"only": ["normal"]}),
            ("omit_prof", "compile", [], {"omit": ["profasm"]}),
            ("interp", "compile", ["req_interp"], None),
            ("interactive", "ghci_script", [], None),
        ])
        for way, expected_skipped in (
                ("normal", {"interp", "interactive"}),
                ("profasm", {"only_normal", "omit_prof", "interp", "interactive"}),
                ("ghci", {"only_normal"})):
            with self.subTest(way=way):
                matrix = tpm.facet_matrix(
                    catalog, [{"run_id": "r", "source": "t", "commit": "c",
                               "timestamp": "", "target": "jvm", "way": way,
                               "outcomes": {}}])
                row = dict(zip([t["n"] for t in catalog["tests"]], matrix[0]))
                for name, status in row.items():
                    if name in expected_skipped:
                        self.assertEqual(status, "SKIPPED", (way, name))
                    else:
                        self.assertEqual(status, "NOT_RUN", (way, name))
                    self.assertNotIn(status, ("FAIL", "UNEXPECTED_PASS"))

    def test_recorded_outcome_beats_static_exclusion(self):
        catalog = _mini_catalog([("interactive", "ghci_script", [], None)])
        matrix = tpm.facet_matrix(
            catalog, [{"run_id": "r", "source": "t", "commit": "c",
                       "timestamp": "", "target": "jvm", "way": "normal",
                       "outcomes": {"s:interactive": "PASS"}}])
        self.assertEqual(matrix, [["PASS"]])


class ShardingTest(unittest.TestCase):
    def _tests(self, n=7):
        return [{"id": "s:t%02d" % i} for i in range(n)]

    def test_shards_partition_exactly_once(self):
        tests = self._tests()
        parts = [runner.apply_shard(tests, "%d/3" % i) for i in (1, 2, 3)]
        ids = [t["id"] for part in parts for t in part]
        self.assertEqual(sorted(ids), sorted(t["id"] for t in tests))
        self.assertEqual(len(ids), len(set(ids)))
        self.assertEqual([len(p) for p in parts], [3, 2, 2])

    def test_no_shard_passthrough(self):
        tests = self._tests(3)
        self.assertIs(runner.apply_shard(tests, None), tests)

    def test_bad_shard_rejected(self):
        tests = self._tests(3)
        for bad in ("0/3", "4/3", "1/0", "x", "1/", "/2", ""):
            if bad == "":
                continue  # empty means no sharding
            with self.subTest(shard=bad):
                with self.assertRaises(ValueError):
                    runner.apply_shard(tests, bad)

    def test_main_shard_selects_subset(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A", "B", "C", "D"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog_path = _write_json(
                Path(tmp) / "catalog.json",
                _mini_catalog([("A", "compile", [], None),
                               ("B", "compile", [], None),
                               ("C", "compile", [], None),
                               ("D", "compile", [], None)]))
            out = Path(tmp) / "out"
            rc = runner.main(["--catalog", str(catalog_path),
                              "--ghcsource", str(src),
                              "--target", "jvm", "--compiler", str(comp),
                              "--out-dir", str(out), "--jobs", "1",
                              "--shard", "1/2"])
            self.assertEqual(rc, 0)
            report = json.loads((out / "summary.json").read_text(encoding="utf-8"))
            self.assertEqual(report["tests"], 2)
            self.assertEqual(sorted(r["name"] for r in report["results"]),
                             ["A", "C"])


class ResumeTest(unittest.TestCase):
    def _main_catalog(self, tmp):
        return _write_json(
            Path(tmp) / "catalog.json",
            _mini_catalog([("A", "compile", [], None),
                           ("B", "ghci_script", [], None),
                           ("C", "compile", [], None)]))

    def _run_main(self, tmp, catalog_path, src, comp, extra=()):
        out = Path(tmp) / "out"
        rc = runner.main(["--catalog", str(catalog_path),
                          "--ghcsource", str(src),
                          "--target", "jvm", "--compiler", str(comp),
                          "--out-dir", str(out), "--jobs", "1", *extra])
        report = json.loads((out / "summary.json").read_text(encoding="utf-8"))
        return rc, report

    def test_result_roundtrip_missing_and_corrupt(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = _out_dir(tmp)
            rec = {"id": "s:A", "status": "PASS"}
            runner.write_result(out, rec)
            self.assertEqual(runner.read_result(out, "s:A")["status"], "PASS")
            self.assertIsNone(runner.read_result(out, "s:missing"))
            _write(out / "s__A" / "result.json", "not json{{{")
            self.assertIsNone(runner.read_result(out, "s:A"))

    def test_resume_reuses_results_without_reexecution(self):
        with tempfile.TemporaryDirectory() as tmp:
            # Only A.hs exists: C has no stageable source (-> SKIPPED),
            # B is a ghci_script (-> BLOCKED without execution).
            src = _ghcsource_with(tmp, "s", ["A"])
            good = _executable(Path(tmp) / "good-compiler", EXIT_ZERO_COMPILER)
            catalog_path = self._main_catalog(tmp)
            rc, first = self._run_main(tmp, catalog_path, src, good)
            self.assertEqual(rc, 0)
            self.assertEqual(first["resumed"], 0)
            self.assertEqual(first["summary"], {"PASS": 1, "BLOCKED": 1,
                                                "SKIPPED": 1})
            # Second run with a broken compiler: every record must come
            # from cache, so outcomes are unchanged and nothing re-executes.
            broken = _executable(Path(tmp) / "bad-compiler", EXIT_ONE_COMPILER)
            rc, second = self._run_main(tmp, catalog_path, src, broken,
                                        extra=("--resume",))
            self.assertEqual(rc, 0)
            self.assertEqual(second["resumed"], 3)
            self.assertEqual(second["summary"], first["summary"])
            self.assertEqual(
                sorted((r["id"], r["status"]) for r in second["results"]),
                sorted((r["id"], r["status"]) for r in first["results"]))

    def test_merge_replaces_same_run_id(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_path = _write_json(Path(tmp) / "catalog.json",
                                       _mini_catalog([("A", "compile", [], None)]))
            store_path = Path(tmp) / "runs.json"
            args = _args(tmp, "compiler")
            runner.merge_run_store(store_path, catalog_path, args,
                                   [{"id": "s:A", "status": "PASS"}])
            store = runner.merge_run_store(store_path, catalog_path, args,
                                           [{"id": "s:A", "status": "FAIL"}])
            self.assertEqual(len(store["runs"]), 1)
            self.assertEqual(store["runs"][0]["outcomes"], {"s:A": "FAIL"})

    def test_merge_recovers_from_corrupt_store(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog_path = _write_json(Path(tmp) / "catalog.json",
                                       _mini_catalog([("A", "compile", [], None)]))
            store_path = _write(Path(tmp) / "runs.json", "garbage{{{")
            store = runner.merge_run_store(store_path, catalog_path,
                                           _args(tmp, "compiler"),
                                           [{"id": "s:A", "status": "PASS"}])
            self.assertEqual(store["schema"], runner.SCHEMA)
            self.assertEqual(len(store["runs"]), 1)


class BlockedDisciplineTest(unittest.TestCase):
    def test_blocked_never_reclassified(self):
        gated = {"id": "s:t", "g": ["expect_broken"]}
        for raw in ("BLOCKED", "blocked"):
            self.assertEqual(runner.classify_result(raw, gated, "normal"),
                             "BLOCKED")

    def test_run_one_unsupported_runner_is_blocked_never_pass(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", [])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            for runnertype in ("ghci_script", "makefile_test", "frobnicate", ""):
                catalog = _mini_catalog([("X", runnertype, [], None)])
                rec = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                                                ghcsource=src),
                                     _out_dir(tmp))
                self.assertTrue(rec["status"].startswith("BLOCKED"),
                                runnertype)
                self.assertNotEqual(rec["status"], "PASS")

    def test_run_one_missing_suite_dir_is_skipped(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", [])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog = _mini_catalog([("X", "compile", [], None)])
            catalog["tests"][0]["f"] = "nosuch/all.T"
            rec = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                                             ghcsource=src),
                                 _out_dir(tmp))
            self.assertTrue(rec["status"].startswith("SKIPPED"))
            self.assertNotIn(rec["status"], ("PASS", "FAIL", "BLOCKED"))

    def test_run_one_spawn_failure_is_blocked(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            catalog = _mini_catalog([("A", "compile", [], None)])
            rec = runner.run_one(
                catalog["tests"][0],
                _args(tmp, Path(tmp) / "no-such-compiler", ghcsource=src),
                _out_dir(tmp))
            self.assertEqual(rec["status"], "BLOCKED")
            self.assertIn("SPAWN_FAILED", rec["detail"])

    def test_run_one_way_ineligible_skips_without_compiler(self):
        # only_ways must SKIP before any compiler invocation: even a
        # missing compiler binary must not turn this into BLOCKED.
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            catalog = _mini_catalog([("A", "compile", [], {"only": ["optasm"]})])
            rec = runner.run_one(
                catalog["tests"][0],
                _args(tmp, Path(tmp) / "no-such-compiler", ghcsource=src),
                _out_dir(tmp))
            self.assertEqual(rec["status"], "SKIPPED")
            self.assertIn("WAY_NA", rec["detail"])


class ExpectedBrokenTest(unittest.TestCase):
    def test_classify_result_gate_table(self):
        gated = {"id": "s:t", "n": "t", "g": ["expect_broken"]}
        self.assertEqual(runner.classify_result("FAIL", gated, "normal"),
                         "EXPECTED_BROKEN")
        self.assertEqual(runner.classify_result("PASS", gated, "normal"),
                         "UNEXPECTED_PASS")
        plain = {"id": "s:t", "n": "t"}
        self.assertEqual(runner.classify_result("FAIL", plain, "normal"), "FAIL")
        self.assertEqual(runner.classify_result("PASS", plain, "normal"), "PASS")
        for_gate = {"id": "s:t", "n": "t", "g": ["expect_broken_for"]}
        self.assertEqual(runner.classify_result("FAIL", for_gate, "ghci"),
                         "EXPECTED_BROKEN")

    def test_run_failure_on_gated_test_is_expected_broken(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["D"])
            comp = _executable(Path(tmp) / "compiler", EMIT_EXIT3_COMPILER)
            catalog = _mini_catalog([("D", "compile_and_run",
                                      ["expect_broken"], None)])
            rec = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                                             ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "EXPECTED_BROKEN")
            self.assertEqual(rec["raw_verdict"], "FAIL:RUNTIME")
            self.assertEqual(rec["actual_exit"], 3)

    def test_run_failure_on_plain_test_keeps_fail(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["D"])
            comp = _executable(Path(tmp) / "compiler", EMIT_EXIT3_COMPILER)
            catalog = _mini_catalog([("D", "compile_and_run", [], None)])
            rec = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                                             ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "FAIL:RUNTIME")
            self.assertNotIn("raw_verdict", rec)

    def test_compile_fail_rejected_is_pass_accepted_is_fail(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["F"])
            catalog = _mini_catalog([("F", "compile_fail", [], None)])
            ok = _executable(Path(tmp) / "ok-compiler", EXIT_ONE_COMPILER)
            rec = runner.run_one(catalog["tests"][0], _args(tmp, ok, ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS")
            ko = _executable(Path(tmp) / "ko-compiler", EXIT_ZERO_COMPILER)
            rec2 = runner.run_one(catalog["tests"][0], _args(tmp, ko, ghcsource=src),
                                  _out_dir(tmp))
            self.assertTrue(rec2["status"].startswith("FAIL"))
            self.assertNotEqual(rec2["status"], "PASS")

    def test_multi_compile_behaves_as_compile(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["M"])
            catalog = _mini_catalog([("M", "multi_compile", [], None)])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            rec = runner.run_one(catalog["tests"][0], _args(tmp, comp, ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS")

    def test_structured_xb_is_way_precise(self):
        # [ticket, ways] applies only to its listed ways; bare applies all.
        scoped = {"id": "s:t", "n": "t", "g": ["expect_broken_for"],
                  "xb": [[16543, ["hpc"]]]}
        self.assertEqual(runner.classify_result("FAIL", scoped, "hpc"),
                         "EXPECTED_BROKEN")
        self.assertEqual(runner.classify_result("FAIL", scoped, "normal"),
                         "FAIL")
        bare = {"id": "s:t", "n": "t", "g": ["expect_broken"], "xb": [10582]}
        self.assertEqual(runner.classify_result("FAIL", bare, "normal"),
                         "EXPECTED_BROKEN")

    def test_gated_compile_only_pass_is_unexpected_pass(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["E"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog = _mini_catalog([("E", "compile", ["expect_broken"], None)])
            rec = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                                             ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "UNEXPECTED_PASS")

    def test_compile_stderr_ignores_boot_package_versions(self):
        # Upstream covers oracle/source version skew per test with e.g.
        # normalise_version('ghc-internal', 'base') (T18406b -ddump-tc:
        # golden base-4.21.0.0 vs oracle base-4.22.0.0). The runner
        # canonicalizes boot-package versions the same way, so the
        # version-skewed dump still PASSes.
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["V"])
            suite_dir = src / "testsuite" / "tests" / "s"
            (suite_dir / "V.stderr").write_text(
                "Dependent packages: [(normal, base-4.21.0.0)]\n",
                encoding="utf-8")
            comp = _executable(
                Path(tmp) / "compiler",
                "#!/bin/sh\n"
                "echo 'Dependent packages: [(normal, base-9.99.9.9)]'\n"
                "exit 0\n")
            catalog = _mini_catalog([("V", "compile", [], None)])
            rec = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                                             ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS")

    def test_compile_stderr_matches_stdout_dump(self):
        # Upstream testlib.simple_build redirects compiler stdout+stderr to
        # the same comp.stderr file, so -ddump-* output on stdout is part
        # of the .stderr golden (e.g. T22155 -ddump-simpl, T18406b
        # -ddump-tc). A dump-only-on-stdout compile must PASS.
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["D"])
            suite_dir = src / "testsuite" / "tests" / "s"
            (suite_dir / "D.stderr").write_text(
                "==================== Simplified ====================\n",
                encoding="utf-8")
            comp = _executable(
                Path(tmp) / "compiler",
                "#!/bin/sh\n"
                "echo '==================== Simplified ===================='\n"
                "exit 0\n")
            catalog = _mini_catalog([("D", "compile", [], None)])
            rec = runner.run_one(catalog["tests"][0], _args(tmp, comp,
                                                             ghcsource=src),
                                 _out_dir(tmp))
            self.assertEqual(rec["status"], "PASS")


class MatrixRunSchemaTest(unittest.TestCase):
    REQUIRED_RUN_KEYS = {"run_id", "source", "commit", "timestamp",
                         "target", "way", "outcomes"}

    def test_merge_run_store_schema(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog = _mini_catalog([("A", "compile", [], None),
                                     ("B", "compile", [], None)])
            catalog_path = _write_json(Path(tmp) / "catalog.json", catalog)
            store_path = Path(tmp) / "runs.json"
            store = runner.merge_run_store(
                store_path, catalog_path, _args(tmp, "comp"),
                [{"id": "s:A", "status": "PASS"},
                 {"id": "s:B", "status": "SKIPPED"}])
            self.assertEqual(store["schema"], runner.SCHEMA)
            self.assertEqual(store["catalog_sha256"],
                             runner.file_sha256(catalog_path))
            self.assertEqual(len(store["runs"]), 1)
            run = store["runs"][0]
            self.assertTrue(self.REQUIRED_RUN_KEYS <= set(run))
            self.assertEqual(run["source"], "matrix")
            self.assertTrue(run["timestamp"])
            self.assertEqual(run["outcomes"], {"s:A": "PASS", "s:B": "SKIPPED"})

    def test_merged_store_renders_as_matrix_facet(self):
        with tempfile.TemporaryDirectory() as tmp:
            catalog = _mini_catalog([("A", "compile", [], None),
                                     ("B", "compile", [], None)])
            catalog_path = _write_json(Path(tmp) / "catalog.json", catalog)
            store_path = Path(tmp) / "runs.json"
            store = runner.merge_run_store(
                store_path, catalog_path, _args(tmp, "comp"),
                [{"id": "s:A", "status": "PASS"},
                 {"id": "s:B", "status": "BLOCKED"}])
            fruns = tpm.facet_runs(store["runs"], "jvm", "normal")
            self.assertEqual(len(fruns), 1)
            matrix = tpm.facet_matrix(catalog, fruns)
            self.assertEqual(matrix, [["PASS", "BLOCKED"]])
            blob = tpm.render_facet_png(catalog, fruns)
            w, h, rows = tpm.decode_png_rgb(blob)
            self.assertEqual((w, h), (2, 1))
            self.assertEqual(rows, [[tpm.RGB["PASS"], tpm.RGB["BLOCKED"]]])

    def test_main_summary_schema(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog_path = _write_json(Path(tmp) / "catalog.json",
                                       _mini_catalog([("A", "compile", [], None)]))
            out = Path(tmp) / "out"
            rc = runner.main(["--catalog", str(catalog_path),
                              "--ghcsource", str(src),
                              "--target", "jvm", "--compiler", str(comp),
                              "--out-dir", str(out), "--jobs", "1"])
            self.assertEqual(rc, 0)
            report = json.loads((out / "summary.json").read_text(encoding="utf-8"))
            self.assertEqual(report["schema"], runner.SCHEMA)
            for key in ("target", "way", "tests", "resumed", "summary", "results"):
                self.assertIn(key, report)
            self.assertEqual(report["summary"], {"PASS": 1})
            rec = report["results"][0]
            for key in ("id", "suite", "name", "runner", "target", "way",
                        "status", "detail", "elapsed_s"):
                self.assertIn(key, rec)

    def test_main_writes_matrix_run_and_jsonl(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog_path = _write_json(Path(tmp) / "catalog.json",
                                       _mini_catalog([("A", "compile", [], None)]))
            out = Path(tmp) / "out"
            rc = runner.main(["--catalog", str(catalog_path),
                              "--ghc-source", str(src),
                              "--target", "jvm", "--compiler", str(comp),
                              "--out-dir", str(out), "--jobs", "1"])
            self.assertEqual(rc, 0)
            shard = json.loads((out / "matrix-run.json").read_text(encoding="utf-8"))
            self.assertEqual(shard["target"], "jvm")
            self.assertEqual(shard["way"], "normal")
            self.assertIn("commit", shard)
            self.assertEqual(shard["outcomes"], {"s:A": "PASS"})
            # Crash-safe stream: one line per finished test, resumable.
            lines = (out / "outcomes.jsonl").read_text(encoding="utf-8").splitlines()
            self.assertEqual(len(lines), 1)
            self.assertEqual(json.loads(lines[0])["status"], "PASS")
            # --resume reuses both artifacts with zero wasted work.
            rc2 = runner.main(["--catalog", str(catalog_path),
                               "--ghc-source", str(src),
                               "--target", "jvm", "--compiler", str(comp),
                               "--out-dir", str(out), "--jobs", "1", "--resume"])
            self.assertEqual(rc2, 0)
            report = json.loads((out / "summary.json").read_text(encoding="utf-8"))
            self.assertEqual(report["resumed"], 1)

    def test_main_bad_shard_exit_code(self):
        with tempfile.TemporaryDirectory() as tmp:
            src = _ghcsource_with(tmp, "s", ["A"])
            comp = _executable(Path(tmp) / "compiler", EXIT_ZERO_COMPILER)
            catalog_path = _write_json(Path(tmp) / "catalog.json",
                                       _mini_catalog([("A", "compile", [], None)]))
            rc = runner.main(["--catalog", str(catalog_path),
                              "--ghcsource", str(src),
                              "--target", "jvm", "--compiler", str(comp),
                              "--out-dir", str(Path(tmp) / "out"),
                              "--shard", "9/2"])
            self.assertEqual(rc, 2)


if __name__ == "__main__":
    unittest.main()
