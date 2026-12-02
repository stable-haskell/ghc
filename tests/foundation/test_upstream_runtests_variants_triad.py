#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: upstream runtests across the canonical 8 variants.

Covers ``scripts/run_upstream_runtests.py`` (``--target`` validation plus
``--config target_wrapper=`` forwarding for managed/cross targets) and
``scripts/testsuite_pixel_matrix.py`` (``ingest --from-runtests`` variant
mapping) across all 8 canonical compiler-variant keys from
``scripts/compiler_variants.py``, so SUMMARY + JUnit XML stay 100%
comparable on every variant:

* regression: the canonical key sets cannot drift (runner == matrix ==
  registry); ``optasm`` is refused for the jar-backend variants (it
  used to slip through because only ``jvm*``-style prefixes counted as
  managed); managed ``--dry-run`` argv carries the wrapper on both the
  ``--target-wrapper`` flag and the ``--config target_wrapper=``
  declaration while native variants stay wrapper-free;
* positive (``+``): every canonical variant key dry-runs (valid
  ``normal``/``opt``/``O2`` ways) and ingests the same sample JUnit +
  summary corpus to the identical ``SUMMARY`` shape; the active
  pre-canonical matrix labels keep ingesting verbatim (boundary
  compatibility for the stock-oracle and earlier JVM-lane baselines);
* negative (``-``): legacy/stale and unknown variant keys, a missing
  wrapper file, a missing compiler, and corrupt JUnit evidence all fail
  closed with actionable errors (no silent mislabel, no direct launch
  of managed bytecode, no all-``NOT_RUN`` row).
"""

import importlib.util
import io
import json
import os
import tempfile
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
variants = _load("compiler_variants")

CANONICAL_KEYS = (
    "stock", "stock-stable-ghc", "ghc-ng-ncg", "ghc-ng-llvm",
    "temurin-jar", "temurin-ncg", "temurin-llvm", "graal-jar",
)

FACTS = {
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
    # Compiler version identity for the Lane 113 foreign-testsuite
    # guard (stock 9.14.1, matching the configure.ac below).
    "ghc_numeric_version": "9.14.1", "project_version": "9.14.1",
    "project_commit": "",
}


def _stub_tree(root):
    ghc_src = root / "ghc-src"
    # Release identity for the Lane 113 foreign-testsuite guard
    # (stock 9.14.1, matching FACTS above).
    ghc_src.mkdir(parents=True, exist_ok=True)
    (ghc_src / "configure.ac").write_text(
        "AC_INIT([The Glorious Haskell Compilation System], [9.14.1],\n"
        "        [glasgow-haskell-bugs@haskell.org], [ghc])\n",
        encoding="utf-8")
    (ghc_src / "testsuite" / "driver").mkdir(parents=True)
    (ghc_src / "testsuite" / "driver" / "runtests.py").write_text(
        "# driver\n", encoding="utf-8")
    (ghc_src / "testsuite" / "config").mkdir(parents=True)
    (ghc_src / "testsuite" / "config" / "ghc").write_text(
        "# config\n", encoding="utf-8")
    return ghc_src


def _dry_run(extra):
    """Run the standalone runner to ``--dry-run`` with probing mocked out."""
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        ghc_src = _stub_tree(root)
        argv = ["--ghc-src", str(ghc_src), "--hc", "/tmp/fake-hc",
                "--ghc-pkg", "/tmp/fake-ghc-pkg",
                "--junit", str(root / "j.xml"),
                "--summary-file", str(root / "s.txt"),
                "--only", "T1789_2", *extra, "--dry-run"]
        with mock.patch.object(runner, "probe_compiler",
                               return_value=dict(FACTS)), \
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


def _catalog_doc():
    return {
        "schema": 1,
        "bands": [{"order": 1, "id": "rename"}],
        "tests": [
            {"id": "rename/should_compile:T1789_2", "b": 1,
             "s": "rename/should_compile",
             "f": "testsuite/tests/rename/should_compile/all.T", "l": 1,
             "n": "T1789_2", "r": "compile", "col": 0},
            {"id": "perf/compiler:T5313", "b": 1, "s": "perf/compiler",
             "f": "testsuite/tests/perf/compiler/all.T", "l": 2,
             "n": "T5313", "r": "compile", "col": 1},
        ],
    }


def _junit_for(way):
    return (
        "<testsuites>\n"
        "  <testsuite id=\"0\" package=\"ghc\" tests=\"2\" "
        "failures=\"1\" errors=\"0\">\n"
        "    <testcase classname=\"%s\" name=\"T1789_2(%s)\"/>\n"
        "    <testcase classname=\"%s\" name=\"T5313(%s)\">\n"
        "      <failure type=\"unexpected failure\" message=\"exit code\">"
        "out</failure>\n"
        "    </testcase>\n"
        "  </testsuite>\n"
        "</testsuites>\n" % (way, way, way, way))


def _summary_for(way):
    return (
        "OVERALL SUMMARY for test run started at Tue Jan  1 00:00:00 2030\n"
        " 0:00:00 spent to go through\n"
        "       2 total tests, which gave rise to\n"
        "       2 test cases, of which 0 were skipped\n"
        "\n"
        "Unexpected failures:\n"
        "   perf/compiler  T5313 [bad exit] (%s)\n" % way)


def _write_evidence(root, way="normal"):
    junit = root / ("junit-%s.xml" % way)
    junit.write_text(_junit_for(way), encoding="utf-8")
    summary = root / ("summary-%s.txt" % way)
    summary.write_text(_summary_for(way), encoding="utf-8")
    return junit, summary


class CanonicalKeysRegressionTest(unittest.TestCase):
    """Regression: variant keys, jar-way refusal, wrapper forwarding."""

    def test_key_sets_match_registry(self):
        # The single source of truth is scripts/compiler_variants.py;
        # runner and pixel matrix must track it exactly so no variant
        # silently ingests under a stale label.
        registry = set(variants.VARIANT_BY_KEY)
        self.assertEqual(set(CANONICAL_KEYS), registry)
        self.assertEqual(set(runner.CANONICAL_VARIANT_KEYS), registry)
        self.assertEqual(set(tpm.CANONICAL_VARIANT_KEYS), registry)
        self.assertEqual(set(runner.CANONICAL_VARIANT_KEYS),
                         set(tpm.CANONICAL_VARIANT_KEYS))
        # The mirrored active-label sets must agree as well.
        self.assertEqual(set(runner.FROM_RUNTTESTS_ACTIVE_TARGETS),
                         set(tpm.FROM_RUNTTESTS_ACTIVE_TARGETS))

    def test_optasm_refused_for_jar_variants(self):
        # Defect reproducer: temurin-jar/graal-jar used to pass the
        # managed-target gate (prefix-only check) so a native-assembly
        # way name leaked onto JVM bytecode runs.
        for key in ("temurin-jar", "graal-jar"):
            with self.subTest(target=key), \
                    self.assertRaises(SystemExit) as ctx:
                runner.check_way_for_target("optasm", key)
            self.assertIn("--way opt", str(ctx.exception))
        # Native variants keep the honest native way.
        for key in ("stock", "stock-stable-ghc", "ghc-ng-ncg",
                    "ghc-ng-llvm", "temurin-ncg", "temurin-llvm"):
            with self.subTest(target=key):
                self.assertEqual(
                    runner.check_way_for_target("optasm", key), "optasm")

    def test_jar_variant_dry_run_forwards_target_wrapper(self):
        # Defect reproducer: managed runs used to emit no wrapper at
        # all, so JVM bytecode would have launched directly.
        for key in ("temurin-jar", "graal-jar"):
            with self.subTest(target=key):
                rc, printed = _dry_run(["--target", key, "--way", "normal"])
                self.assertEqual(rc, 0)
                self.assertIn("--target-wrapper", printed)
                self.assertIn("--config", printed)
                joined = " ".join(printed)
                self.assertIn("target_wrapper=", joined)
                self.assertIn(runner.TARGET_WRAPPER_FILENAME, joined)
                self.assertIn("--way", printed)
                self.assertIn("normal", printed)

    def test_native_variant_dry_run_carries_no_wrapper(self):
        # Clean direct execution: native variants must not inherit a
        # launcher (no -o <exe> hacks, no wrapper indirection).
        for key in ("stock", "stock-stable-ghc", "ghc-ng-ncg",
                    "temurin-ncg", "temurin-llvm"):
            with self.subTest(target=key):
                rc, printed = _dry_run(["--target", key, "--way", "normal"])
                self.assertEqual(rc, 0)
                self.assertNotIn("--target-wrapper", printed)
                self.assertNotIn("target_wrapper=", " ".join(printed))


class VariantIngestPositiveTest(unittest.TestCase):
    """Positive (+): all 8 variants ingest valid evidence comparably."""

    def _ingest(self, root, target, way="normal", commit="abc123def456"):
        catalog = root / "catalog.json"
        catalog.write_text(json.dumps(_catalog_doc()), encoding="utf-8")
        junit, summary = _write_evidence(root, way)
        _, by_id = tpm.load_catalog(str(catalog))
        (run,) = tpm.ingest_runtests(str(junit), by_id,
                                     summary_path=str(summary),
                                     target=target, way=way, commit=commit)
        return run

    def test_all_eight_variants_ingest_sample_corpus(self):
        # Valid boundary corpus: the same JUnit + summary evidence
        # ingested under every canonical key yields identical outcomes
        # and an identical SUMMARY shape (modulo the target line).
        blocks = {}
        with tempfile.TemporaryDirectory() as tmp:
            for key in CANONICAL_KEYS:
                with self.subTest(target=key):
                    root = Path(tmp) / key.replace("-", "_")
                    root.mkdir()
                    run = self._ingest(root, key)
                    self.assertEqual(
                        (run["target"], run["way"]), (key, "normal"))
                    self.assertTrue(
                        run["run_id"].startswith(
                            "runtests:%s:normal:" % key))
                    self.assertEqual(run["outcomes"].get(
                        "rename/should_compile:T1789_2"), "PASS")
                    self.assertEqual(run["outcomes"].get(
                        "perf/compiler:T5313"), "FAIL")
                    block = tpm.format_uniform_summary_text(run)
                    self.assertTrue(block.startswith("SUMMARY"))
                    blocks[key] = block.replace(key, "<target>")
        first = blocks[CANONICAL_KEYS[0]]
        for key in CANONICAL_KEYS[1:]:
            with self.subTest(target=key):
                self.assertEqual(blocks[key], first)

    def test_active_matrix_labels_still_ingest_verbatim(self):
        # Boundary compatibility: the stock-oracle and earlier JVM-lane
        # baselines keep their exact stored labels.
        with tempfile.TemporaryDirectory() as tmp:
            for label in ("stock-ghc-oracle", "jvm", "jvm-temurin",
                          "jvm-graal"):
                with self.subTest(target=label):
                    root = Path(tmp) / label.replace("-", "_")
                    root.mkdir()
                    run = self._ingest(root, label)
                    self.assertEqual(run["target"], label)

    def test_valid_ways_dry_run_on_jar_and_native(self):
        # Valid ways per target class: opt/O2 ride the wrapper on jar
        # backends; optasm stays native-only.
        for key, ways in (("temurin-jar", ("normal", "opt", "O2")),
                          ("stock", ("normal", "opt", "O2", "optasm"))):
            for way in ways:
                with self.subTest(target=key, way=way):
                    rc, printed = _dry_run(["--target", key,
                                            "--way", way])
                    self.assertEqual(rc, 0)
                    self.assertIn(way, printed)
                    if key in ("temurin-jar",):
                        self.assertIn("target_wrapper=", " ".join(printed))
                    else:
                        self.assertNotIn("target_wrapper=",
                                         " ".join(printed))

    def test_cli_ingest_end_to_end_for_graal_jar(self):
        # The pixel-matrix CLI accepts a canonical key end to end and
        # writes a run store carrying it.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_catalog_doc()), encoding="utf-8")
            junit, summary = _write_evidence(root)
            store = root / "runs.json"
            tpm.main(["ingest", "--catalog", str(catalog),
                      "--from-runtests", str(junit),
                      "--runtests-summary", str(summary),
                      "--target", "graal-jar", "--way", "normal",
                      "--commit", "abc123", "--out", str(store)])
            doc = json.loads(store.read_text(encoding="utf-8"))
            self.assertEqual(len(doc["runs"]), 1)
            self.assertEqual(doc["runs"][0]["target"], "graal-jar")


class VariantRefusalNegativeTest(unittest.TestCase):
    """Negative (-): legacy/invalid inputs fail closed, never silently."""

    def test_unknown_target_refused_by_runner(self):
        with tempfile.TemporaryDirectory() as tmp:
            ghc_src = _stub_tree(Path(tmp))
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(ghc_src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--target",
                             "bogus-variant-xyz", "--dry-run"])
            self.assertIn("unknown --target", str(ctx.exception))

    def test_legacy_stale_target_refused_by_runner(self):
        # Adversarial stale label: the pre-canonical jvm-temurin25 must
        # not slip back in as a variant key.
        with tempfile.TemporaryDirectory() as tmp:
            ghc_src = _stub_tree(Path(tmp))
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", str(ghc_src), "--hc", "hc",
                             "--ghc-pkg", "pkg", "--target",
                             "jvm-temurin25", "--dry-run"])
            self.assertIn("unknown --target", str(ctx.exception))

    def test_legacy_and_unknown_targets_refused_by_ingest(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_catalog_doc()), encoding="utf-8")
            junit, _ = _write_evidence(root)
            _, by_id = tpm.load_catalog(str(catalog))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    target="bogus-variant-xyz",
                                    way="normal")
            self.assertIn("unknown", str(ctx.exception))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    target="jvm-temurin25", way="normal")
            self.assertIn("legacy", str(ctx.exception))
            with self.assertRaises(SystemExit):
                tpm.main(["ingest", "--catalog", str(catalog),
                          "--from-runtests", str(junit),
                          "--target", "temurin", "--way", "normal",
                          "--out", str(root / "runs.json")])

    def test_missing_wrapper_refused_for_managed_target(self):
        # Refusal, not direct launch: a managed target with no wrapper
        # file on disk must stop before any test executes.
        with self.assertRaises(SystemExit) as ctx:
            runner.resolve_target_wrapper(
                "temurin-jar", "/nonexistent/wrapper.py", "python3")
        self.assertIn("target wrapper", str(ctx.exception))
        with tempfile.TemporaryDirectory() as tmp:
            with self.assertRaises(SystemExit) as ctx:
                _dry_run(["--target", "temurin-jar", "--way", "normal",
                          "--target-wrapper",
                          str(Path(tmp) / "missing-wrapper.py")])
            self.assertIn("target wrapper", str(ctx.exception))

    def test_missing_compiler_refused_for_variant_run(self):
        # Invalid setup: no compiler under test stops a variant run
        # before probing, with the TEST_HC guidance intact.
        old = dict(os.environ)
        try:
            os.environ.pop("TEST_HC", None)
            with self.assertRaises(SystemExit) as ctx:
                runner.main(["--ghc-src", "/tmp/x", "--hc", "",
                             "--ghc-pkg", "pkg", "--target", "graal-jar",
                             "--way", "normal", "--dry-run"])
            self.assertIn("TEST_HC", str(ctx.exception))
        finally:
            os.environ.clear()
            os.environ.update(old)

    def test_corrupt_junit_refused_for_variant_target(self):
        # Corrupt evidence can never become an all-NOT_RUN row, on any
        # canonical variant target.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog = root / "catalog.json"
            catalog.write_text(json.dumps(_catalog_doc()), encoding="utf-8")
            bad = root / "bad.xml"
            bad.write_text("<not-xml", encoding="utf-8")
            _, by_id = tpm.load_catalog(str(catalog))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(bad), by_id,
                                    target="temurin-jar", way="normal")
            self.assertIn("malformed JUnit XML", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
