# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for ``--source-way`` ingest.

Single-way ``opt`` / ``O2`` upstream runs label their JUnit/summary
evidence with the primary way (``normal``) while the optimization level
travels via ``ghc_compiler_always_flags`` (``-O1`` / ``-O2``), so a
plain ``ingest --way opt`` (or ``O2``) fails closed with
``no runtests entries for way ...`` and the evidence could not land on
its honest ledger facet.  ``--source-way`` closes that gap: entries
filter on the evidence way (``normal``) while gate classification and
the recorded facet stay on ``--way`` (``opt`` / ``O2``), with
``source_way`` metadata stored exactly when it differs from ``way``.

* regression: ``--way opt/O2 --source-way normal`` ingests the real
  ``/tmp/d4-temurin-opt`` (``temurin-jar``/``opt``) and
  ``/tmp/d4-graal-opt`` (``graal-jar``/``O2``) artifacts into a TEMP
  store copy (``tempfile.TemporaryDirectory()``; tracked
  ``docs/reports/`` JSON/HTML are never touched) with verdicts
  identical to the plain ``--way normal`` ingest of the same evidence
  (pre-fix this failed: ``--source-way`` was an unrecognized CLI flag
  and an unexpected ``ingest_runtests`` keyword);
* positive (``+``): mixed-way evidence stays facet-clean (no
  multi-way corruption), ``source_way == way`` stores no metadata, and
  the runner forwards ``--source-way`` end to end through
  ``--ingest-into`` with byte-identical re-ingest;
* negative (``-``): omitted ``--source-way`` keeps the strict
  fail-closed contract, bogus/empty ``--source-way`` refuses, and a
  mismatched ``--source-way`` names the evidence filter.
"""

import importlib.util
import json
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

TEMURIN_OPT_JUNIT = Path("/tmp/d4-temurin-opt/junit.xml")
TEMURIN_OPT_SUMMARY = Path("/tmp/d4-temurin-opt/summary.txt")
GRAAL_OPT_JUNIT = Path("/tmp/d4-graal-opt/junit.xml")
GRAAL_OPT_SUMMARY = Path("/tmp/d4-graal-opt/summary.txt")


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


tpm = _load("testsuite_pixel_matrix")
runner = _load("run_upstream_runtests")


def _artifacts_present():
    return all(p.is_file() for p in (
        TEMURIN_OPT_JUNIT, TEMURIN_OPT_SUMMARY,
        GRAAL_OPT_JUNIT, GRAAL_OPT_SUMMARY))


def _synthetic_tree(root):
    catalog = {
        "schema": 1,
        "bands": [{"order": 1, "id": "sw"}],
        "tests": [
            {"id": "sw/compile:SW001", "b": 1, "s": "sw/compile",
             "f": "testsuite/tests/sw/compile/all.T", "l": 1,
             "n": "SW001", "r": "compile", "col": 0},
            {"id": "sw/compile:SW002", "b": 1, "s": "sw/compile",
             "f": "testsuite/tests/sw/compile/all.T", "l": 2,
             "n": "SW002", "r": "compile", "col": 1},
        ],
    }
    catalog_path = root / "catalog.json"
    catalog_path.write_text(json.dumps(catalog), encoding="utf-8")
    junit = root / "junit.xml"
    junit.write_text(
        "<testsuites><testsuite id=\"0\">"
        "<testcase classname=\"normal\" name=\"SW001(normal)\"/>"
        "<testcase classname=\"normal\" name=\"SW002(normal)\">"
        "<failure type=\"unexpected failure\" message=\"boom\">out</failure>"
        "</testcase>"
        "<testcase classname=\"optasm\" name=\"SW001(optasm)\"/>"
        "<testcase classname=\"optasm\" name=\"SW002(optasm)\"/>"
        "</testsuite></testsuites>", encoding="utf-8")
    summary = root / "summary.txt"
    summary.write_text(
        "Unexpected failures:\n"
        "   sw/compile  SW002 [boom] (normal)\n",
        encoding="utf-8")
    return catalog_path, junit, summary


@unittest.skipUnless(_artifacts_present(),
                     "real /tmp/d4-{temurin,graal}-opt artifacts absent")
class SourceWayRealArtifactRegressionTest(unittest.TestCase):
    """Regression: opt/O2 evidence labeled ``normal`` lands on its facet."""

    def _ingest(self, junit, summary, target, way, source_way, catalog):
        _, by_id = tpm.load_catalog(str(catalog))
        return tpm.ingest_runtests(
            str(junit), by_id, summary_path=str(summary), target=target,
            way=way, source_way=source_way, commit="d" * 40)[0]

    def test_temurin_opt_source_way_normal(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "runs.json"
            tpm.main(["ingest", "--catalog", str(CATALOG),
                      "--from-runtests", str(TEMURIN_OPT_JUNIT),
                      "--runtests-summary", str(TEMURIN_OPT_SUMMARY),
                      "--target", "temurin-jar", "--way", "opt",
                      "--source-way", "normal", "--commit", "d" * 40,
                      "--out", str(out)])
            store = json.loads(out.read_text(encoding="utf-8"))
            self.assertEqual(len(store["runs"]), 1)
            run = store["runs"][0]
            self.assertEqual(run["target"], "temurin-jar")
            self.assertEqual(run["way"], "opt")
            self.assertEqual(run.get("source_way"), "normal")
            self.assertEqual(run["run_id"],
                             "runtests:temurin-jar:opt:%s" % ("d" * 12))
            self.assertGreater(len(run["outcomes"]), 7000)
            # Same evidence ingested plainly as normal: identical verdicts,
            # only the facet label and metadata differ.
            plain = self._ingest(TEMURIN_OPT_JUNIT, TEMURIN_OPT_SUMMARY,
                                 "temurin-jar", "normal", None, CATALOG)
            self.assertEqual(run["outcomes"], plain["outcomes"])
            self.assertNotIn("source_way", plain)
            facet = tpm.facet_runs(store["runs"], "temurin-jar", "opt")
            self.assertEqual(len(facet), 1)

    def test_graal_o2_source_way_normal(self):
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "runs.json"
            tpm.main(["ingest", "--catalog", str(CATALOG),
                      "--from-runtests", str(GRAAL_OPT_JUNIT),
                      "--runtests-summary", str(GRAAL_OPT_SUMMARY),
                      "--target", "graal-jar", "--way", "O2",
                      "--source-way", "normal", "--commit", "e" * 40,
                      "--out", str(out)])
            store = json.loads(out.read_text(encoding="utf-8"))
            run = store["runs"][0]
            self.assertEqual((run["target"], run["way"]), ("graal-jar", "O2"))
            self.assertEqual(run.get("source_way"), "normal")
            self.assertGreater(len(run["outcomes"]), 7000)
            plain = self._ingest(GRAAL_OPT_JUNIT, GRAAL_OPT_SUMMARY,
                                 "graal-jar", "normal", None, CATALOG)
            self.assertEqual(run["outcomes"], plain["outcomes"])
            # Re-ingesting the same evidence is idempotent.
            before = out.read_bytes()
            tpm.main(["ingest", "--catalog", str(CATALOG),
                      "--from-runtests", str(GRAAL_OPT_JUNIT),
                      "--runtests-summary", str(GRAAL_OPT_SUMMARY),
                      "--target", "graal-jar", "--way", "O2",
                      "--source-way", "normal", "--commit", "e" * 40,
                      "--out", str(out)])
            self.assertEqual(out.read_bytes(), before)


class SourceWayPositiveTest(unittest.TestCase):
    """``+``: facet-clean mapping, quiet metadata, runner forwarding."""

    def test_mixed_way_evidence_stays_facet_clean(self):
        # One file carrying both normal and optasm entries: the
        # source-way ingest takes exactly the normal slice, and a plain
        # optasm ingest takes exactly the optasm slice -- neither leaks
        # into the other facet.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit, summary = _synthetic_tree(root)
            _, by_id = tpm.load_catalog(str(catalog_path))
            normal_slice = tpm.ingest_runtests(
                str(junit), by_id, summary_path=str(summary),
                target="jvm", way="opt", source_way="normal")[0]
            self.assertEqual(normal_slice["way"], "opt")
            self.assertEqual(normal_slice.get("source_way"), "normal")
            self.assertEqual(normal_slice["outcomes"],
                             {"sw/compile:SW001": "PASS",
                              "sw/compile:SW002": "FAIL"})
            optasm = tpm.ingest_runtests(
                str(junit), by_id, target="jvm", way="optasm")[0]
            self.assertEqual(optasm["outcomes"],
                             {"sw/compile:SW001": "PASS",
                              "sw/compile:SW002": "PASS"})
            self.assertNotIn("source_way", optasm)

    def test_source_way_equal_to_way_stores_no_metadata(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit, _summary = _synthetic_tree(root)
            _, by_id = tpm.load_catalog(str(catalog_path))
            run = tpm.ingest_runtests(str(junit), by_id, target="jvm",
                                      way="normal", source_way="normal")[0]
            self.assertEqual(run["way"], "normal")
            self.assertNotIn("source_way", run)

    def test_runner_forwards_source_way_end_to_end(self):
        # The runner accepts --source-way and forwards it to the pixel
        # matrix ingest, so --way opt evidence labeled normal lands on
        # the opt facet through --ingest-into.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit, summary = _synthetic_tree(root)
            store = root / "runs.json"
            args = runner.parse_args([
                "--ghc-src", str(root),
                "--target", "jvm", "--way", "opt",
                "--source-way", "normal",
                "--catalog", str(catalog_path),
                "--junit", str(junit), "--summary-file", str(summary),
                "--ingest-into", str(store), "--commit", "f" * 40])
            self.assertEqual(args.source_way, "normal")
            self.assertEqual(runner.ingest_and_report(args), 0)
            doc = json.loads(store.read_text(encoding="utf-8"))
            self.assertEqual(len(doc["runs"]), 1)
            run = doc["runs"][0]
            self.assertEqual((run["target"], run["way"]), ("jvm", "opt"))
            self.assertEqual(run.get("source_way"), "normal")
            self.assertEqual(run["outcomes"],
                             {"sw/compile:SW001": "PASS",
                              "sw/compile:SW002": "FAIL"})

    def test_runner_infers_source_way_normal_for_opt_o2(self):
        # --way opt/O2 with --ingest-into and no --source-way infers
        # normal (single-way opt/O2 evidence is labeled normal); the
        # -O1 spelling infers too, every other way stays strict, and a
        # plain run without --ingest-into infers nothing.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            base = ["--ghc-src", str(root),
                    "--ingest-into", str(root / "runs.json")]
            for way in ("opt", "O2"):
                with self.subTest(way=way):
                    self.assertEqual(
                        runner.parse_args(base + ["--way", way]).source_way,
                        "normal")
            self.assertEqual(
                runner.parse_args(base + ["--way=-O1"]).source_way,
                "normal")
            for way in ("normal", "prof", "profasm", "optasm",
                        "threaded1", "ghci"):
                with self.subTest(way=way):
                    self.assertIsNone(
                        runner.parse_args(base + ["--way", way]).source_way)
            self.assertIsNone(
                runner.parse_args(["--ghc-src", str(root),
                                   "--way", "opt"]).source_way)

    def test_runner_inferred_source_way_ingests_opt_facet(self):
        # End to end through --ingest-into with no explicit
        # --source-way: --way opt evidence labeled normal lands on the
        # opt facet with source_way metadata, verdicts identical to
        # the explicit --source-way ingest.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit, summary = _synthetic_tree(root)
            store = root / "runs.json"
            args = runner.parse_args([
                "--ghc-src", str(root),
                "--target", "jvm", "--way", "opt",
                "--catalog", str(catalog_path),
                "--junit", str(junit), "--summary-file", str(summary),
                "--ingest-into", str(store), "--commit", "f" * 40])
            self.assertEqual(args.source_way, "normal")
            self.assertEqual(runner.ingest_and_report(args), 0)
            doc = json.loads(store.read_text(encoding="utf-8"))
            self.assertEqual(len(doc["runs"]), 1)
            run = doc["runs"][0]
            self.assertEqual((run["target"], run["way"]), ("jvm", "opt"))
            self.assertEqual(run.get("source_way"), "normal")
            self.assertEqual(run["outcomes"],
                             {"sw/compile:SW001": "PASS",
                              "sw/compile:SW002": "FAIL"})


class SourceWayNegativeTest(unittest.TestCase):
    """``-``: strict fail-closed ingest and runner validation."""

    def test_omitted_source_way_keeps_strict_contract(self):
        # Without --source-way, a wrong --way still fails closed.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit, summary = _synthetic_tree(root)
            _, by_id = tpm.load_catalog(str(catalog_path))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    summary_path=str(summary),
                                    target="jvm", way="opt")
            self.assertIn("no runtests entries for way 'opt'",
                          str(ctx.exception))
            with self.assertRaises(SystemExit) as cli:
                tpm.main(["ingest", "--catalog", str(catalog_path),
                          "--from-runtests", str(junit),
                          "--runtests-summary", str(summary),
                          "--target", "jvm", "--way", "O2",
                          "--out", str(root / "runs.json")])
            self.assertIn("no runtests entries for way", str(cli.exception))

    def test_bogus_source_way_fails_closed(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit, _summary = _synthetic_tree(root)
            _, by_id = tpm.load_catalog(str(catalog_path))
            for bad in ("", "   ", 42, "no\0way"):
                with self.subTest(source_way=bad):
                    with self.assertRaises(ValueError) as ctx:
                        tpm.ingest_runtests(str(junit), by_id,
                                            target="jvm", way="opt",
                                            source_way=bad)
                    self.assertIn("bad --source-way", str(ctx.exception))
            with self.assertRaises(SystemExit) as cli:
                tpm.main(["ingest", "--catalog", str(catalog_path),
                          "--from-runtests", str(junit),
                          "--target", "jvm", "--way", "opt",
                          "--source-way", "",
                          "--out", str(root / "runs.json")])
            self.assertIn("bad --source-way", str(cli.exception))

    def test_mismatched_source_way_names_the_filter(self):
        # A source-way nothing in the evidence carries refuses and names
        # the filter, not the facet.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit, summary = _synthetic_tree(root)
            _, by_id = tpm.load_catalog(str(catalog_path))
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(str(junit), by_id,
                                    summary_path=str(summary),
                                    target="jvm", way="O2",
                                    source_way="prof")
            self.assertIn("no runtests entries for way 'prof'",
                          str(ctx.exception))

    def test_source_way_requires_from_runtests(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, _junit, _summary = _synthetic_tree(root)
            with self.assertRaises(SystemExit) as ctx:
                tpm.main(["ingest", "--catalog", str(catalog_path),
                          "--target", "jvm", "--way", "opt",
                          "--source-way", "normal",
                          "--out", str(root / "runs.json")])
            self.assertIn("--source-way requires --from-runtests",
                          str(ctx.exception))

    def test_runner_source_way_validation(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            catalog_path, junit, summary = _synthetic_tree(root)
            base = ["--ghc-src", str(root),
                    "--target", "jvm", "--way", "opt",
                    "--catalog", str(catalog_path),
                    "--junit", str(junit), "--summary-file", str(summary)]
            # --source-way without --ingest-into is refused.
            with self.assertRaises(SystemExit) as ctx:
                runner.main(base + ["--source-way", "normal",
                                    "--dry-run"])
            self.assertIn("--source-way requires --ingest-into",
                          str(ctx.exception))
            # Empty --source-way with --ingest-into is refused.
            store = root / "runs.json"
            with self.assertRaises(SystemExit) as ctx:
                runner.main(base + ["--source-way", "",
                                    "--ingest-into", str(store)])
            self.assertIn("bad --source-way", str(ctx.exception))

    def test_runner_only_way_alias_keeps_strict_contract(self):
        # The deprecated --only-way alias never infers: --only-way opt
        # with --ingest-into leaves source_way unset so the ingest
        # fails closed on normal-labeled evidence instead of silently
        # landing on the opt facet.
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            args = runner.parse_args([
                "--ghc-src", str(root),
                "--target", "jvm", "--only-way", "opt",
                "--catalog", str(root / "catalog.json"),
                "--junit", str(root / "junit.xml"),
                "--ingest-into", str(root / "runs.json")])
            self.assertIsNone(args.source_way)


if __name__ == "__main__":
    unittest.main()
