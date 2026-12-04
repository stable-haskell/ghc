# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: stock catalog IDs for ``libraries/array`` + ``libraries/stm``.

Covers the P0 ``testsuite-pixel`` slice in
``scripts/testsuite_pixel_matrix.py`` and
``docs/testing/testsuite-catalog.json``: live upstream ``runtests.py``
evidence from the d3 stock ``normal`` sweep (job-1196,
``/tmp/d3-pixel-8aec83822-stock-normal/{junit.xml,summary.txt}``) failed
closed with ``unknown runtests test IDs (17)`` because the catalog had
no ``libraries/array/tests`` or ``libraries/stm/tests`` suite at all
(the pinned vendor tree carries neither package).

* regression: the exact 17 evidence pairs (framework-failure suite
  directories from ``summary.txt`` plus bare JUnit basenames) resolve
  through :func:`normalize_runtests_test_id` to the 17 registered
  catalog IDs, and a synthetic stock run carrying them ingests with no
  ``unknown runtests test IDs`` error.
* positive (``+``): the revision is strictly additive (10801 old
  records field-identical with relative order preserved, dense
  ``0..10819`` columns, 19 whole-file ``array``/``stm`` records in
  global ``(band, suite, name)`` sorted position); ingest is
  deterministic; the known-commented ``rts_so`` exception path still
  parks in ``unmatched``; pre-existing ``libraries/`` resolution is
  untouched.
* negative (``-``): truly nonexistent test IDs (bare JUnit basename
  and directory-qualified summary entry) still fail closed loudly with
  ``unknown runtests test IDs``.
"""

import importlib.util
import json
import os
import tempfile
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

CATALOG = json.loads(
    (REPO / "docs" / "testing" / "testsuite-catalog.json").read_text(
        encoding="utf-8"))
BY_ID = {t["id"]: t for t in CATALOG["tests"]}

# The exact 17 (directory, test) pairs from the d3 stock ``normal``
# evidence: suite directories are the ``Framework failures:``
# ``<test>.run`` parents in ``summary.txt`` (``runtests.py`` records
# ``str(opts.testdir)``), JUnit carries bare basenames.  Upstream
# definitions live in ``libraries/array/tests/all.T`` (5 tests) and
# ``libraries/stm/tests/all.T`` (14 tests), byte-identical between the
# local GHC tree and upstream ``haskell/array`` / ``haskell/stm``.
EVIDENCE_PAIRS = (
    ("libraries/array/tests", "T2120"),
    ("libraries/array/tests", "T229"),
    ("libraries/array/tests", "array001"),
    ("libraries/stm/tests", "cloneTChan001"),
    ("libraries/array/tests", "largeArray"),
    ("libraries/stm/tests", "T15136"),
    ("libraries/stm/tests", "T16707"),
    ("libraries/stm/tests", "T2411"),
    ("libraries/stm/tests", "stm046"),
    ("libraries/stm/tests", "stm047"),
    ("libraries/stm/tests", "stm048"),
    ("libraries/stm/tests", "stm050"),
    ("libraries/stm/tests", "stm054"),
    ("libraries/stm/tests", "stm055"),
    ("libraries/stm/tests", "stm061"),
    ("libraries/stm/tests", "stm064"),
    ("libraries/stm/tests", "stm065"),
)

DIR_OF = {test: directory for directory, test in EVIDENCE_PAIRS}

EXPECTED_IDS = frozenset([
    "libraries/array/tests:T2120",
    "libraries/array/tests:T229",
    "libraries/array/tests:array001",
    "libraries/array/tests:largeArray",
    "libraries/stm/tests:T15136",
    "libraries/stm/tests:T16707",
    "libraries/stm/tests:T2411",
    "libraries/stm/tests:cloneTChan001",
    "libraries/stm/tests:stm046",
    "libraries/stm/tests:stm047",
    "libraries/stm/tests:stm048",
    "libraries/stm/tests:stm050",
    "libraries/stm/tests:stm054",
    "libraries/stm/tests:stm055",
    "libraries/stm/tests:stm061",
    "libraries/stm/tests:stm064",
    "libraries/stm/tests:stm065",
])


def _write(path, text):
    Path(path).write_text(text, encoding="utf-8")


def _synthetic_evidence(tmp, verdicts=None, summary_tests=(),
                        extra_junit=(), extra_summary=()):
    """Write a synthetic stock ``(junit.xml, summary.txt)`` pair.

    *verdicts* maps test name to ``"PASS"``/``"FAIL"`` for the 17
    catalog tests (default: all ``"PASS"``); *summary_tests* names the
    tests also listed as single-line ``Unexpected failures:`` entries
    with their real evidence directories (summary overrides JUnit).
    """
    verdicts = dict(verdicts) if verdicts else {}
    cases = []
    for _directory, test in EVIDENCE_PAIRS:
        if verdicts.get(test, "PASS") == "FAIL":
            cases.append(
                '  <testcase classname="normal" name="%s(normal)">'
                '<failure type="failure" message="boom">detail</failure>'
                "</testcase>" % test)
        else:
            cases.append(
                '  <testcase classname="normal" name="%s(normal)"/>'
                % test)
    cases.extend(extra_junit)
    junit_path = os.path.join(tmp, "junit.xml")
    _write(junit_path,
           '<?xml version="1.0"?>\n<testsuite>\n%s\n</testsuite>\n'
           % "\n".join(cases))
    lines = ["Unexpected failures:"]
    for test in summary_tests:
        lines.append("   %s %s [bad exit code (2)] (normal)"
                     % (DIR_OF[test], test))
    lines.extend(extra_summary)
    summary_path = os.path.join(tmp, "summary.txt")
    _write(summary_path, "\n".join(lines) + "\n")
    return junit_path, summary_path


class StockCatalogIdsRegressionTest(unittest.TestCase):
    """The exact 17 d3 stock entries resolve; ingest stops failing."""

    def test_evidence_pairs_resolve_to_catalog_ids(self):
        """Regression: all 17 (directory, test) pairs resolve."""
        by_name = {}
        for tid, test in BY_ID.items():
            by_name.setdefault(test.get("n", ""), []).append(tid)
        resolved = set()
        for directory, test in EVIDENCE_PAIRS:
            tid = tpm.normalize_runtests_test_id(
                directory, test, BY_ID, by_name)
            self.assertIsNotNone(tid, test)
            resolved.add(tid)
            self.assertIsNone(
                tpm._commented_test_id(test, BY_ID),
                "live test %r must not be a commented-twin park" % test)
        self.assertEqual(resolved, EXPECTED_IDS)

    def test_bare_junit_basenames_resolve_by_unique_name(self):
        """Regression: directory-less JUnit names hit the same IDs."""
        for _directory, test in EVIDENCE_PAIRS:
            tid = tpm.normalize_runtests_test_id(None, test, BY_ID)
            self.assertEqual(tid, "%s:%s" % (DIR_OF[test], test))

    def test_ingest_synthetic_stock_run_has_no_unknown_ids(self):
        """Regression: ingest carries all 17, summary overrides JUnit."""
        with tempfile.TemporaryDirectory() as tmp:
            junit_path, summary_path = _synthetic_evidence(
                tmp, summary_tests=("array001", "stm050"))
            runs = tpm.ingest_runtests(
                junit_path, BY_ID, summary_path=summary_path,
                target="stock", way="normal", commit="8aec83822abc")
        self.assertEqual(len(runs), 1)
        run = runs[0]
        self.assertEqual(run["run_id"], "runtests:stock:normal:8aec83822abc")
        self.assertTrue(EXPECTED_IDS <= set(run["outcomes"]),
                        sorted(EXPECTED_IDS - set(run["outcomes"])))
        self.assertEqual(run["outcomes"][
            "libraries/array/tests:array001"], "FAIL")
        self.assertEqual(run["outcomes"][
            "libraries/stm/tests:stm050"], "FAIL")
        passes = [tid for tid in EXPECTED_IDS
                  if run["outcomes"][tid] == "PASS"]
        self.assertEqual(len(passes), 15)


class StockCatalogIdsPositiveTest(unittest.TestCase):
    """Additive revision, determinism, untouched neighboring behavior."""

    def test_catalog_revision_strictly_additive(self):
        """Positive: 10801 old records intact, 19 sorted in, cols dense.

        The protected schema invariant is global ``(band, suite, name)``
        column order, so the mid-band ``libraries/array`` / ``libraries/stm``
        suites slot between ``lib/integer`` and ``libraries/base`` (cols
        ``10038..10042``) and between ``libraries/ghc-internal`` and
        ``libraries/template-haskell`` (cols ``10331..10344``); later
        columns shift right, relative order never changes.
        """
        self.assertEqual(len(CATALOG["tests"]), 10820)
        libs = [t for t in CATALOG["tests"]
                if t["id"].startswith("libraries/")]
        self.assertEqual(len(libs), 310)
        cols = [t["col"] for t in CATALOG["tests"]]
        self.assertEqual(cols, list(range(10820)))
        ids = [t["id"] for t in CATALOG["tests"]]
        self.assertEqual(len(set(ids)), len(ids))
        keys = [(t["b"], t["s"], t["n"]) for t in CATALOG["tests"]]
        self.assertEqual(keys, sorted(keys))
        # Long-standing records keep their identity and low columns.
        self.assertEqual(CATALOG["tests"][0]["col"], 0)
        for tid in ("driver:driver011", "rts:T23142",
                    "libraries/base/tests:addr001"):
            self.assertIn(tid, BY_ID)
        # The 19 whole-file array/stm records sit in sorted position
        # with the exact pre-existing neighbors on both edges.
        array_ids = ids[10038:10043]
        self.assertEqual(array_ids, [
            "libraries/array/tests:T2120",
            "libraries/array/tests:T229",
            "libraries/array/tests:T9220",
            "libraries/array/tests:array001",
            "libraries/array/tests:largeArray",
        ])
        self.assertEqual(ids[10037], "lib/integer:plusMinusInteger")
        self.assertEqual(ids[10043], "libraries/base/tests:AtomicModifyIORef")
        stm_ids = ids[10331:10345]
        self.assertEqual(stm_ids, [
            "libraries/stm/tests:T15136",
            "libraries/stm/tests:T16707",
            "libraries/stm/tests:T2411",
            "libraries/stm/tests:cloneTChan001",
            "libraries/stm/tests:stm046",
            "libraries/stm/tests:stm047",
            "libraries/stm/tests:stm048",
            "libraries/stm/tests:stm050",
            "libraries/stm/tests:stm054",
            "libraries/stm/tests:stm055",
            "libraries/stm/tests:stm056",
            "libraries/stm/tests:stm061",
            "libraries/stm/tests:stm064",
            "libraries/stm/tests:stm065",
        ])
        self.assertEqual(
            ids[10330],
            "libraries/ghc-internal/tests/stack-annotation:ann_frame004")
        self.assertEqual(
            ids[10345],
            "libraries/template-haskell/tests:dataToCodeQUnit")
        self.assertTrue(EXPECTED_IDS <= set(ids))

    def test_new_records_carry_sibling_fields(self):
        """Positive: gates/ways/goldens mirror shard conventions."""
        self.assertEqual(BY_ID["libraries/stm/tests:stm055"]["g"],
                         ["arch_specific"])
        self.assertEqual(BY_ID["libraries/stm/tests:stm055"]["ec"], 1)
        self.assertEqual(
            BY_ID["libraries/stm/tests:stm056"]["wl"],
            {"only": ["threaded1", "threaded2"]})
        self.assertEqual(BY_ID["libraries/stm/tests:stm050"]["ro"],
                         "10000")
        self.assertEqual(BY_ID["libraries/stm/tests:T2411"]["io"], "S")
        self.assertNotIn("go", BY_ID["libraries/stm/tests:T2411"])
        self.assertNotIn("go", BY_ID["libraries/stm/tests:stm050"])
        t9220 = BY_ID["libraries/array/tests:T9220"]
        self.assertEqual(t9220["r"], "ghci_script")
        self.assertEqual(t9220["e"], "gated_goal_0014_th_ghci")
        self.assertEqual(t9220["hc"], "T9220.script")

    def test_preexisting_libraries_resolution_untouched(self):
        """Positive: old libraries IDs still resolve exactly."""
        self.assertEqual(
            tpm.normalize_runtests_test_id(
                "libraries/base/tests", "addr001", BY_ID),
            "libraries/base/tests:addr001")

    def test_ingest_deterministic(self):
        """Positive: same evidence ingests byte-identically twice."""
        with tempfile.TemporaryDirectory() as tmp:
            junit_path, summary_path = _synthetic_evidence(
                tmp, summary_tests=("array001",))
            first = tpm.ingest_runtests(
                junit_path, BY_ID, summary_path=summary_path,
                target="stock", way="normal", commit="8aec83822abc")
            second = tpm.ingest_runtests(
                junit_path, BY_ID, summary_path=summary_path,
                target="stock", way="normal", commit="8aec83822abc")
        self.assertEqual(first[0]["outcomes"], second[0]["outcomes"])
        self.assertEqual(first[0]["run_id"], second[0]["run_id"])
        self.assertEqual(first[0]["unmatched"], second[0]["unmatched"])

    def test_known_commented_rts_so_still_parked(self):
        """Positive: the commented-twin exception path is undisturbed."""
        with tempfile.TemporaryDirectory() as tmp:
            junit_path = os.path.join(tmp, "junit.xml")
            _write(junit_path,
                   '<?xml version="1.0"?>\n<testsuite>\n'
                   '  <testcase classname="normal" name="rts_so(normal)"/>\n'
                   '  <testcase classname="normal" name="addr001(normal)"/>\n'
                   "</testsuite>\n")
            runs = tpm.ingest_runtests(
                junit_path, BY_ID, target="stock", way="normal",
                commit="8aec83822abc")
        run = runs[0]
        self.assertEqual(run["unmatched"], ["perf/size:rts_so"])
        self.assertIn("perf/size:rts_so", run["unmatched_outcomes"])
        self.assertNotIn("perf/size:rts_so", run["outcomes"])
        self.assertIn("libraries/base/tests:addr001", run["outcomes"])


class StockCatalogIdsNegativeTest(unittest.TestCase):
    """Genuinely unknown IDs still fail closed loudly."""

    def test_bogus_junit_basename_fails_closed(self):
        """Negative: a nonexistent test never invents a catalog ID."""
        with tempfile.TemporaryDirectory() as tmp:
            junit_path = os.path.join(tmp, "junit.xml")
            _write(junit_path,
                   '<?xml version="1.0"?>\n<testsuite>\n'
                   '  <testcase classname="normal" '
                   'name="fake_nonexistent_test_99999(normal)"/>\n'
                   "</testsuite>\n")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(
                    junit_path, BY_ID, target="stock", way="normal",
                    commit="8aec83822abc")
        self.assertIn("unknown runtests test IDs", str(ctx.exception))
        self.assertIn("fake_nonexistent_test_99999", str(ctx.exception))

    def test_bogus_summary_directory_fails_closed(self):
        """Negative: an unknown suite-qualified ID fails closed too."""
        with tempfile.TemporaryDirectory() as tmp:
            junit_path = os.path.join(tmp, "junit.xml")
            _write(junit_path,
                   '<?xml version="1.0"?>\n<testsuite>\n'
                   '  <testcase classname="normal" name="addr001(normal)"/>\n'
                   "</testsuite>\n")
            summary_path = os.path.join(tmp, "summary.txt")
            _write(summary_path,
                   "Unexpected failures:\n"
                   "   libraries/does-not-exist fake_test_zzz "
                   "[boom] (normal)\n")
            with self.assertRaises(ValueError) as ctx:
                tpm.ingest_runtests(
                    junit_path, BY_ID, summary_path=summary_path,
                    target="stock", way="normal", commit="8aec83822abc")
        self.assertIn("unknown runtests test IDs", str(ctx.exception))
        self.assertIn("libraries/does-not-exist:fake_test_zzz",
                      str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
