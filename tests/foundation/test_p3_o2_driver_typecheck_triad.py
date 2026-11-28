# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the typecheck/driver pixel triage (Slot 5).

Defect (regression repro): upstream ``expect_fail`` markers carried the
same expectation semantics as ``expect_broken`` in the pinned
``testlib`` (``opts.expect = 'fail'`` either way), but the matrix
pixel pipeline ignored ``expect_fail`` entirely. A compile-lane test
gated ``expect_fail`` that failed on the JVM lane -- e.g. the real
catalog row ``driver/should_fail:T12752`` (``compile`` runner) -- was
reported as an unexpected ``FAIL`` red pixel instead of the expected
``EXPECTED_BROKEN`` the upstream marker declares. The typecheck and
driver pixels therefore overstated unexpected regressions for tests
upstream already expects to fail.

Fix (``scripts/testsuite_pixel_matrix.py``,
``scripts/run_full_testsuite_matrix.py``): a shared
``_expect_fail_gated`` predicate honors ``expect_fail`` exactly where
it transfers -- compile-lane runners with no platform-conditional
co-gate -- in both ``classify_ingested`` and ``classify_result``.
Three fail-closed guards keep it from hiding genuine signals:

* platform-conditional co-gates (``arch_specific``/``os_specific``)
  stay loud: the flat catalog gate cannot resolve the upstream
  ``when``/``unless`` the marker is wrapped in;
* run lanes stay loud: run-lane ``expect_fail`` usually guards
  OS/process behaviour that does not transfer to the JVM lane;
* ``_fail``-lane unexpected compile success stays loud:
  ``run_one`` downgrades that path back to ``FAIL`` even though the
  bare ``expect_fail`` predicate fires there.

Regression leg: the exact failing-before reproducer (compile-lane
``expect_fail`` + ``FAIL`` mapping to ``FAIL``) now maps to
``EXPECTED_BROKEN`` in both modules, and the ``_fail``-lane
downgrade wiring is pinned by source inspection.

Positive (+) legs: valid boundary inputs -- every compile-lane shape
(``compile``, ``multimod_compile``, ``compile_fail``) with a bare
``expect_fail`` gate maps ``FAIL``/``FAIL:COMPILE`` to
``EXPECTED_BROKEN`` -- plus the real-corpus row
``driver/should_fail:T12752`` staged from the committed catalog.

Negative (-) legs: malformed / out-of-contract / adversarial inputs
fail closed deterministically -- run-lane ``expect_fail`` stays
``FAIL``, platform-conditional co-gates stay ``FAIL``, passes never
consult the predicate (``PASS`` stays ``PASS``), missing gates
refuse (predicate ``False``), and the ``_fail``-lane
unexpected-success downgrade keeps that pixel loud.
"""

import json
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
PIXEL_PY = REPO / "scripts" / "testsuite_pixel_matrix.py"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"


def _load(name, path):
    import importlib.util as _ilu
    import sys as _sys
    spec = _ilu.spec_from_file_location(name, str(path))
    mod = _ilu.module_from_spec(spec)
    _sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


def _compile_test(runner="compile", gates=None):
    return {"id": "driver/should_fail:T12752", "r": runner,
            "g": list(gates) if gates is not None else ["expect_fail"]}


class ExpectFailGatedRegressionTest(unittest.TestCase):
    """Regression repro: compile-lane ``expect_fail`` FAIL was a red pixel."""

    def test_regression_compile_expect_fail_fail_is_expected_broken(self):
        # Regression reproducer: before the fix both classifiers mapped
        # this to "FAIL" (unexpected red pixel); after the fix the
        # upstream expectation reproduces as EXPECTED_BROKEN.
        tpm = _load("tpm_p3o2_dt", PIXEL_PY)
        rftm = _load("rftm_p3o2_dt", MATRIX_PY)
        test = _compile_test()
        self.assertEqual(
            tpm.classify_ingested("FAIL", test, "normal"), "EXPECTED_BROKEN")
        self.assertEqual(
            rftm.classify_result("FAIL", test, "normal"), "EXPECTED_BROKEN")

    def test_regression_fail_lane_unexpected_success_stays_loud(self):
        # Regression: the _fail-lane downgrade must survive -- the bare
        # predicate fires for compile_fail runners, so run_one
        # downgrades that path back to FAIL (unexpected compile success
        # on a _fail lane is never expected-broken).
        rftm = _load("rftm_p3o2_dt2", MATRIX_PY)
        test = _compile_test(runner="compile_fail")
        self.assertTrue(rftm._expect_fail_gated(test))
        self.assertEqual(
            rftm.classify_result("FAIL", test, "normal"), "EXPECTED_BROKEN")
        text = MATRIX_PY.read_text(encoding="utf-8")
        self.assertIn("FAIL:UNEXPECTED_COMPILE_SUCCESS", text)
        anchor = text.index("FAIL:UNEXPECTED_COMPILE_SUCCESS")
        window = text[max(0, anchor - 1200):anchor]
        self.assertIn("_expect_broken(test, way)", window)
        self.assertIn('verdict = "FAIL"', window)


class ExpectFailGatedPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs map faithfully."""

    def test_positive_compile_lane_shapes_map_fail_to_expected_broken(self):
        # Positive (+): valid boundary -- every compile-lane runner shape
        # with a bare expect_fail gate reproduces the expectation.
        tpm = _load("tpm_p3o2_dt_pos", PIXEL_PY)
        rftm = _load("rftm_p3o2_dt_pos", MATRIX_PY)
        for runner in ("compile", "multimod_compile", "multi_compile",
                       "compile_fail", "backpack_compile"):
            with self.subTest(runner=runner):
                test = _compile_test(runner=runner)
                self.assertEqual(
                    tpm.classify_ingested("FAIL", test, "normal"),
                    "EXPECTED_BROKEN")
                self.assertEqual(
                    rftm.classify_result("FAIL", test, "normal"),
                    "EXPECTED_BROKEN")

    def test_positive_prefixed_fail_colon_also_gated(self):
        # Positive (+): valid boundary -- the FAIL:COMPILE prefixed form
        # the runner emits carries the same expectation.
        tpm = _load("tpm_p3o2_dt_pos2", PIXEL_PY)
        test = _compile_test()
        self.assertEqual(
            tpm.classify_ingested("FAIL:COMPILE", test, "normal"),
            "EXPECTED_BROKEN")

    def test_positive_real_corpus_driver_row(self):
        # Positive (+) corpus pin: the real catalog row
        # driver/should_fail:T12752 is a compile runner with a bare
        # expect_fail gate, so its JVM-lane failure is expected.
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        by_id = {t["id"]: t for t in catalog["tests"]}
        test = by_id["driver/should_fail:T12752"]
        self.assertEqual(test.get("r"), "compile")
        self.assertIn("expect_fail", test.get("g") or [])
        tpm = _load("tpm_p3o2_dt_pos3", PIXEL_PY)
        rftm = _load("rftm_p3o2_dt_pos3", MATRIX_PY)
        self.assertTrue(tpm._expect_fail_gated(test))
        self.assertTrue(rftm._expect_fail_gated(test))
        self.assertEqual(
            tpm.classify_ingested("FAIL", test, "normal"), "EXPECTED_BROKEN")
        self.assertEqual(
            rftm.classify_result("FAIL", test, "normal"), "EXPECTED_BROKEN")


class ExpectFailGatedNegativeTest(unittest.TestCase):
    """Negative (-): out-of-contract inputs fail closed, never laundered."""

    def test_negative_run_lane_expect_fail_stays_loud(self):
        # Negative (-): adversarial run-lane expect_fail (guards OS /
        # process behaviour that does not transfer to the JVM lane)
        # stays a loud FAIL in both modules.
        tpm = _load("tpm_p3o2_dt_neg", PIXEL_PY)
        rftm = _load("rftm_p3o2_dt_neg", MATRIX_PY)
        for runner in ("compile_and_run", "multimod_compile_and_run",
                       "warn_and_run", "run", "backpack_run"):
            with self.subTest(runner=runner):
                test = _compile_test(runner=runner)
                self.assertFalse(tpm._expect_fail_gated(test))
                self.assertFalse(rftm._expect_fail_gated(test))
                self.assertEqual(
                    tpm.classify_ingested("FAIL", test, "normal"), "FAIL")
                self.assertEqual(
                    rftm.classify_result("FAIL", test, "normal"), "FAIL")

    def test_negative_platform_conditional_co_gate_stays_loud(self):
        # Negative (-): malformed-from-the-flat-catalog view --
        # expect_fail beside arch_specific/os_specific means the marker
        # is wrapped in when/unless the catalog cannot resolve, so a
        # flat honor would bury failures on uncovered platforms.
        tpm = _load("tpm_p3o2_dt_neg2", PIXEL_PY)
        rftm = _load("rftm_p3o2_dt_neg2", MATRIX_PY)
        for co_gate in ("arch_specific", "os_specific"):
            with self.subTest(co_gate=co_gate):
                test = _compile_test(gates=["expect_fail", co_gate])
                self.assertFalse(tpm._expect_fail_gated(test))
                self.assertFalse(rftm._expect_fail_gated(test))
                self.assertEqual(
                    tpm.classify_ingested("FAIL", test, "normal"), "FAIL")
                self.assertEqual(
                    rftm.classify_result("FAIL", test, "normal"), "FAIL")

    def test_negative_pass_never_consults_predicate(self):
        # Negative (-): a passing expect_fail test stays PASS -- passes
        # never consult the expectation predicate.
        tpm = _load("tpm_p3o2_dt_neg3", PIXEL_PY)
        rftm = _load("rftm_p3o2_dt_neg3", MATRIX_PY)
        test = _compile_test()
        self.assertEqual(
            tpm.classify_ingested("PASS", test, "normal"), "PASS")
        self.assertEqual(
            rftm.classify_result("PASS", test, "normal"), "PASS")

    def test_negative_missing_gate_refuses(self):
        # Negative (-): corrupt / invalid inputs fail closed -- a test
        # with no expect_fail gate (empty or absent) never maps.
        tpm = _load("tpm_p3o2_dt_neg4", PIXEL_PY)
        rftm = _load("rftm_p3o2_dt_neg4", MATRIX_PY)
        for plain in ({"id": "s:t", "r": "compile", "g": []},
                      {"id": "s:t", "r": "compile"}):
            with self.subTest(plain=plain):
                self.assertFalse(tpm._expect_fail_gated(plain))
                self.assertFalse(rftm._expect_fail_gated(plain))
                self.assertEqual(
                    tpm.classify_ingested("FAIL", plain, "normal"), "FAIL")
                self.assertEqual(
                    rftm.classify_result("FAIL", plain, "normal"), "FAIL")


if __name__ == "__main__":
    unittest.main()
