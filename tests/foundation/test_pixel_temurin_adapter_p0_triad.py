# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel/temurin adapter P0 cross-facet drain.

Owns the cross-facet seam between the testsuite compiler adapter, the
target wrapper, the exec route, and the pixel cluster analyzer across
``temurin-jar``, ``graal-jar``, ``ghc-ng-ncg``, and ``ghc-ng-llvm``:
version bindings agree on both seams, parity accounts every
stock-PASS cell, and malformed/foreign invocations fail closed.
"""

import json
import stat
import sys
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
STORE = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
# No catalog dependency: parity tallies never read runner metadata, so the
# live-store legs analyze catalog-free (the repo catalog is absent from
# minimal worktrees); synthetic legs carry their own catalogs.


if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))
import ghc_testsuite_compiler_adapter as adapter
import ghc_testsuite_target_wrapper as wrapper
import analyze_pixel_clusters as apc
import testsuite_exec_route as execroute

NATIVE_VARIANTS = ("ghc-ng-ncg", "ghc-ng-llvm", "temurin-ncg", "temurin-llvm")
JAR_VARIANTS = ("temurin-jar", "graal-jar")


def _synthetic_store(tmp):
    """Two-facet synthetic store with gated cells; return (store, catalog)."""
    catalog = {"tests": [{"id": "s:t%d" % i, "r": "compile_and_run"}
                         for i in range(4)]}
    cpath = tmp / "catalog.json"
    cpath.write_text(json.dumps(catalog), encoding="utf-8")

    def run(rid, commit, ts, target, way, outcomes):
        return {"run_id": rid, "commit": commit, "timestamp": ts,
                "target": target, "way": way, "outcomes": outcomes}

    stock = {t["id"]: "PASS" for t in catalog["tests"]}
    store = {"schema": 1, "runs": [
        run("stock:oracle:normal", "stock", "2026-01-01T00:00:00Z",
            "stock", "normal", dict(stock)),
        run("m:c1:temurin-jar:normal", "c1", "2026-01-02T00:00:00Z",
            "temurin-jar", "normal",
            {"s:t0": "PASS", "s:t1": "FAIL",
             "s:t2": "EXPECTED_BROKEN", "s:t3": "UNEXPECTED_PASS"}),
        run("m:c1:graal-jar:normal", "c1", "2026-01-02T00:00:00Z",
            "graal-jar", "normal",
            {"s:t0": "PASS", "s:t1": "PASS",
             "s:t2": "EXPECTED_BROKEN", "s:t3": "PASS"}),
        run("m:c1:temurin-jar:opt", "c1", "2026-01-02T00:00:00Z",
            "temurin-jar", "opt",
            {"s:t0": "PASS", "s:t1": "FAIL",
             "s:t2": "EXPECTED_BROKEN", "s:t3": "UNEXPECTED_PASS"}),
    ]}
    spath = tmp / "store.json"
    spath.write_text(json.dumps(store), encoding="utf-8")
    return spath, cpath


def _fake_install(tmp, version):
    """Fake installed compiler + JDK record; return env for resolve_java."""
    comp = tmp / "bin" / "jvm-unknown-java25-ghc"
    comp.parent.mkdir(parents=True, exist_ok=True)
    comp.write_bytes(b"\xcf\xfa\xed\xfe" + b"\x00" * 64)
    comp.chmod(comp.stat().st_mode | stat.S_IXUSR)
    jdk = tmp / "jdk25"
    (jdk / "bin").mkdir(parents=True, exist_ok=True)
    java = jdk / "bin" / "java"
    java.write_bytes(b"#!/bin/sh\nexit 0\n")
    java.chmod(java.stat().st_mode | stat.S_IXUSR)
    (jdk / "release").write_text(
        'JAVA_VERSION="%s"\nIMPLEMENTOR="Eclipse Adoptium"\n' % version,
        encoding="utf-8")
    (comp.parent.parent / "libexec" / "ghc-jvm").mkdir(
        parents=True, exist_ok=True)
    (comp.parent.parent / "libexec" / "ghc-jvm" / "jdk-home.txt").write_text(
        str(jdk), encoding="utf-8")
    return {"GHC_JVM_TEST_COMPILER": str(comp)}


class AdapterParityRegressionTest(unittest.TestCase):
    """Regression: live-store parity and seam grammars (fail before fix)."""

    @classmethod
    def setUpClass(cls):
        cls.report = apc.analyze(str(STORE), None)
        cls.by_facet = {(f["target"], f["way"]): f
                        for f in cls.report["parity"]}

    def test_every_stock_pass_cell_is_accounted_live(self):
        """No stock-PASS cell vanishes from any facet's tallies."""
        for (target, way), facet in sorted(self.by_facet.items()):
            for row in facet["runs"]:
                vs = row["vs_stock"]
                total = (vs["matched_pass"] + vs["regressed_fail"]
                         + vs["blocked"] + vs["skipped"]
                         + vs["expected_broken"] + vs["unexpected_pass"]
                         + vs["not_run"])
                self.assertEqual(total, vs["stock_pass"],
                                 "%s/%s %s" % (target, way, row["run_id"]))

    def test_temurin_jar_normal_uncovered_cells_pinned(self):
        """Live coverage: 662 stock-PASS cells never ran on the JVM facet."""
        facet = self.by_facet[("temurin-jar", "normal")]
        latest = facet["runs"][-1]["vs_stock"]
        self.assertEqual(latest["not_run"], 662)

    def test_temurin_jar_normal_gated_cells_pinned(self):
        """Live residual: 36 gated stock-PASS cells on temurin-jar/normal."""
        facet = self.by_facet[("temurin-jar", "normal")]
        latest = facet["runs"][-1]["vs_stock"]
        self.assertEqual(latest["expected_broken"], 36)
        self.assertEqual(latest["unexpected_pass"], 0)

    def test_graal_jar_normal_gated_cells_pinned(self):
        """Same 36-cell residual on the graal-jar/normal sibling facet."""
        facet = self.by_facet[("graal-jar", "normal")]
        latest = facet["runs"][-1]["vs_stock"]
        self.assertEqual(latest["expected_broken"], 36)
        self.assertEqual(latest["unexpected_pass"], 0)

    def test_wrapper_grammar_mirrors_adapter_grammar(self):
        """Both seams pin the identical strict JDK-25 grammar literal."""
        literal = r"25(?:\.[0-9]+)*(?:\+[0-9A-Za-z.-]+)?"
        asrc = (SCRIPTS / "ghc_testsuite_compiler_adapter.py").read_text(
            encoding="utf-8")
        wsrc = (SCRIPTS / "ghc_testsuite_target_wrapper.py").read_text(
            encoding="utf-8")
        self.assertIn(literal, asrc)
        self.assertIn(literal, wsrc)

    def test_wrapper_refuses_foreign_minor_spellings(self):
        """25.1-ea / 25.0.foo launch nowhere the compile seam admits."""
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            for bad in ("25.1-ea", "25.0.foo"):
                with self.assertRaises(wrapper.Refused, msg=bad):
                    wrapper.resolve_java(_fake_install(tmp, bad))


class ValidMultiwayExecutionTest(unittest.TestCase):
    """Positive: valid ways, variants, batches, and translations ride."""

    def test_all_three_harness_ways_parse(self):
        for way in ("normal", "opt", "O2"):
            self.assertEqual(adapter.parse_way(way), way)
        self.assertEqual(adapter.selected_way(["--way=opt"]), "opt")
        self.assertEqual(adapter.selected_way(["--way", "O2"]), "O2")
        self.assertEqual(adapter.selected_way([]), "normal")

    def test_all_six_harness_variants_select(self):
        env = {}
        self.assertEqual(adapter.select_variant(env), "")
        for variant in JAR_VARIANTS + NATIVE_VARIANTS:
            self.assertEqual(adapter.select_variant(
                {"GHC_JVM_TEST_VARIANT": variant}), variant)

    def test_wrapper_route_matches_variant_family(self):
        for variant in ("",) + JAR_VARIANTS:
            wrapper.check_variant_route({"GHC_JVM_TEST_VARIANT": variant})
            self.assertTrue(
                adapter.needs_target_wrapper_for_variant(variant))
        for variant in NATIVE_VARIANTS:
            with self.assertRaises(wrapper.Refused, msg=variant):
                wrapper.check_variant_route({"GHC_JVM_TEST_VARIANT": variant})
            self.assertFalse(
                adapter.needs_target_wrapper_for_variant(variant))

    def test_rts_translation_valid_shapes(self):
        opts, prog = wrapper.translate_rts_args(["+RTS", "-p", "-RTS", "foo"])
        self.assertEqual(opts, ["-Dghcjvm.rts.prof=true"])
        self.assertEqual(prog, ["foo"])
        opts, prog = wrapper.translate_rts_args(
            ["+RTS", "-xc", "-po", "out.prof", "-N2", "-RTS"])
        self.assertIn("-Dghcjvm.rts.xc=true", opts)
        self.assertIn("-Dghcjvm.rts.profOutput=out.prof", opts)
        self.assertEqual(prog, [])
        opts, prog = wrapper.translate_rts_args(["--", "+RTS", "x"])
        self.assertEqual(prog, ["--", "+RTS", "x"])
        self.assertEqual(opts, [])

    def test_jdk_variant_labels(self):
        temurin = 'JAVA_VERSION="25.0.2"\nIMPLEMENTOR="Eclipse Adoptium"\n'
        graal = 'JAVA_VERSION="25"\nIMPLEMENTOR="GraalVM Community"\n'
        plain = 'JAVA_VERSION="25.0.2"\nIMPLEMENTOR="Someone Else"\n'
        self.assertEqual(wrapper.jdk_variant(temurin), "temurin")
        self.assertEqual(wrapper.jdk_variant(graal), "graal")
        self.assertEqual(wrapper.jdk_variant(plain), "host-jdk")

    def test_resolve_java_accepts_real_releases(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            for good in ("25", "25.0.3", "25.0.3+1"):
                java = wrapper.resolve_java(_fake_install(tmp, good))
                self.assertTrue(java.name == "java")

    def test_detect_target_kind_routes(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            jar = tmp / "t.jar"
            with zipfile.ZipFile(jar, "w") as zf:
                zf.writestr("x", b"y")
            self.assertEqual(wrapper.detect_target_kind(str(jar)), "jar")
            elf = tmp / "t.elf"
            elf.write_bytes(b"\x7fELF\x02" + b"\x00" * 32)
            self.assertEqual(wrapper.detect_target_kind(str(elf)), "elf")
            pe = tmp / "t.exe"
            pe.write_bytes(b"MZ" + b"\x00" * 62)
            self.assertEqual(wrapper.detect_target_kind(str(pe)), "pe")

    def test_exec_route_batches_resolve(self):
        expect = {"original": 4, "provisional": 4, "normal2": 4,
                  "normal3": 4, "normal4": 4, "normal5": 4, "normal6": 2,
                  "normal7": 2, "normal8": 2, "normal9": 2, "normal10": 2,
                  "primops8": 2, "primops8arith": 2, "stdio": 1}
        for batch, size in expect.items():
            cases = execroute.resolve_cases(batch)
            self.assertEqual(len(cases), size, batch)
        self.assertEqual(len(execroute.resolve_cases()), 4)

    def test_cross_facet_normal_vs_graal_normal(self):
        with tempfile.TemporaryDirectory() as td:
            spath, _ = _synthetic_store(Path(td))
            store = apc.load_store(spath)
            (cross,) = apc.compute_cross_facets(
                store["runs"], ["temurin-jar/normal=graal-jar/normal"])
            self.assertEqual(cross["counts"]["pass_to_fail"], 0)
            self.assertEqual(cross["counts"]["fail_to_pass"], 1)
            self.assertEqual(cross["counts"]["diverged"], 2)

    def test_cross_facet_normal_vs_opt_same_target(self):
        with tempfile.TemporaryDirectory() as td:
            spath, _ = _synthetic_store(Path(td))
            store = apc.load_store(spath)
            (cross,) = apc.compute_cross_facets(
                store["runs"], ["temurin-jar/normal=temurin-jar/opt"])
            self.assertEqual(cross["counts"]["compared"], 4)
            self.assertEqual(cross["counts"]["diverged"], 0)

    def test_parity_gated_cells_accounted_synthetic(self):
        with tempfile.TemporaryDirectory() as td:
            spath, cpath = _synthetic_store(Path(td))
            report = apc.analyze(str(spath), str(cpath))
            facet = {(f["target"], f["way"]): f
                     for f in report["parity"]}[("temurin-jar", "normal")]
            vs = facet["runs"][0]["vs_stock"]
            self.assertEqual(
                (vs["matched_pass"], vs["regressed_fail"],
                 vs["expected_broken"], vs["unexpected_pass"]),
                (1, 1, 1, 1))
            self.assertEqual(vs["not_run"], 0)
            self.assertEqual(
                vs["matched_pass"] + vs["regressed_fail"] + vs["blocked"]
                + vs["skipped"] + vs["expected_broken"]
                + vs["unexpected_pass"] + vs["not_run"],
                vs["stock_pass"])

    def test_aggregate_case_needs_both_legs(self):
        native = execroute.CaseReport("c", execroute.NATIVE_WAY, "pass")
        installed = execroute.CaseReport("c", execroute.INSTALLED_LEG, "pass")
        self.assertEqual(
            execroute._aggregate_case([native, installed]), "pass")
        self.assertEqual(execroute._aggregate_case([native]),
                         "red-unverified")
        self.assertEqual(execroute._aggregate_case([]), "not-run")
        bad = execroute.CaseReport("c", execroute.INSTALLED_LEG,
                                   "compile-fail")
        self.assertEqual(execroute._aggregate_case([native, bad]),
                         "compile-fail")

    def test_leg_accepts_only_clean_golden_bytes(self):
        case = execroute.CASES[0]
        ok, _ = execroute._leg_accepts(case, case.expected, b"", 0)
        self.assertTrue(ok)
        ok, _ = execroute._leg_accepts(case, b"WRONG\n", b"", 0)
        self.assertFalse(ok)
        ok, _ = execroute._leg_accepts(case, case.expected, b"noise", 0)
        self.assertFalse(ok)
        ok, _ = execroute._leg_accepts(case, case.expected, b"", 1)
        self.assertFalse(ok)
        ok, _ = execroute._leg_accepts(case, case.expected, b"", 0,
                                       ended="timeout")
        self.assertFalse(ok)
        ok, _ = execroute._leg_accepts(case, case.expected, b"", 0,
                                       fatal="fatal report")
        self.assertFalse(ok)


class MalformedForeignRefusalTest(unittest.TestCase):
    """Negative: malformed or foreign invocations fail closed (exit 2)."""

    def test_adapter_refuses_unknown_flag_shapes(self):
        # ``-fno-full-laziness`` forwarded since batch6 (evidenced
        # simplifier spelling; see
        # test_pixel_cluster_drain_batch6_triad.py), so it left this
        # refused list; the remaining unlisted shapes still refuse.
        base = ["--make", "-o", "out", "Main.hs"]
        for bad in ("-Wfoo", "-dppr-cols=abc",
                    "-ddump-json=payload", "-fexternal-interpreter",
                    "-package", "-package-db", "-ignore-dot-ghci"):
            argv = base + [bad] if bad != "-package" else base + [bad, "base"]
            with self.assertRaises(adapter.AdapterError, msg=bad):
                adapter.compile_arguments(argv)

    def test_adapter_forwards_exact_ddump_json(self):
        # Exact -ddump-json rides since 087249ece (see
        # test_pixel_ddump_json_triad.py); the tuple above keeps
        # only its =payload form refused.
        forwarded = adapter.compile_arguments(
            ["--make", "-o", "out", "Main.hs", "-ddump-json"])
        self.assertIn("-ddump-json", forwarded)

    def test_adapter_refuses_structural_misuse(self):
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--make", "--make", "-o", "o",
                                       "Main.hs"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--make"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["-o", "o"])
        with self.assertRaises(adapter.AdapterError):
            adapter.compile_arguments(["--backpack", "recipe.bkp"])
        with self.assertRaises(adapter.AdapterError):
            adapter.parse_way("ghci")
        with self.assertRaises(adapter.AdapterError):
            adapter.parse_way("optasm")
        with self.assertRaises(adapter.AdapterError):
            adapter.selected_way(["--way=opt", "--way=O2"])
        with self.assertRaises(adapter.AdapterError):
            adapter.select_variant({"GHC_JVM_TEST_VARIANT": "jvm-bogus"})
        with self.assertRaises(adapter.AdapterError):
            adapter.common_flags({"ghc_compiler_always_flags": "-O1"},
                                 {"TEST_HC_OPTS": "-O1", "EXTRA_HC_OPTS": ""})

    def test_wrapper_refuses_rts_misuse(self):
        for argv in (["+RTS", "-p"], ["+RTS", "-N4", "-RTS"],
                     ["+RTS", "-hb", "-RTS"], ["+RTS", "-pxyz", "-RTS"],
                     ["-RTS"], ["+RTS", "-p", "--", "x", "-RTS"]):
            with self.assertRaises(wrapper.Refused, msg=" ".join(argv)):
                wrapper.translate_rts_args(argv)
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments(["ok"], {"GHCRTS": "-N2"})
        with self.assertRaises(wrapper.Refused):
            wrapper.check_arguments(["bad\0arg"], {})
        with self.assertRaises(wrapper.Refused):
            wrapper.detect_target_kind("#!/bin/sh\necho hi\n")
        with self.assertRaises(wrapper.Refused):
            wrapper.detect_target_kind("/nonexistent/target.jar")
        for bad in ("has/slash", "-dashled", "nul\0byte"):
            with self.assertRaises(wrapper.Refused, msg=bad):
                wrapper.check_variant_route({"GHC_JVM_TEST_VARIANT": bad})

    def test_wrapper_refuses_absent_or_multi_jdk_records(self):
        with tempfile.TemporaryDirectory() as td:
            tmp = Path(td)
            env = _fake_install(tmp, "25.0.3")
            (tmp / "jdk25" / "release").write_text(
                'JAVA_VERSION="25.0.3"\nJAVA_VERSION="25.0.3"\n',
                encoding="utf-8")
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_java(env)
            env2 = _fake_install(tmp, "21.0.4")
            with self.assertRaises(wrapper.Refused):
                wrapper.resolve_java(env2)

    def test_analyzer_refuses_malformed_specs(self):
        with tempfile.TemporaryDirectory() as td:
            spath, _ = _synthetic_store(Path(td))
            store = apc.load_store(spath)
            for bad in ("temurin-jar", "a/b=c/d=e", "=a/b", "a/b=",
                        "temurin-jar/normal=graal-jar/normal=extra"):
                with self.assertRaises(apc.StoreError, msg=bad):
                    apc.compute_cross_facets(store["runs"], [bad])
            with self.assertRaises(apc.StoreError):
                apc.compute_cross_facets(
                    store["runs"], ["temurin-jar/normal=ghc-ng-ncg/normal"])
            corrupt = {"schema": 1, "runs": [
                {"run_id": "r", "commit": "c",
                 "timestamp": "2026-01-01T00:00:00Z",
                 "target": "t", "way": "w",
                 "outcomes": {"s:t0": "BOGUS"}}]}
            cpath = Path(td) / "corrupt.json"
            cpath.write_text(json.dumps(corrupt), encoding="utf-8")
            with self.assertRaises(apc.StoreError):
                apc.load_store(cpath)
            with self.assertRaises(apc.MissingBaselineError):
                apc.pick_stock_baseline(store["runs"][1:])

    def test_exec_route_refuses_unknown_batch(self):
        with self.assertRaises(ValueError):
            execroute.resolve_cases("bogus-batch")
        with self.assertRaises(ValueError):
            execroute.resolve_cases("O2")


if __name__ == "__main__":
    unittest.main()
