# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 O2/Normal codeGen COMPILE_TIMEOUT triage (48-5).

``docs/reports/remediation-backlog.json`` carries
``ts-cluster-o2-codegen-fail-compile-timeout`` (161 rows, O2) and
``ts-cluster-normal-codegen-fail-compile-timeout`` (164 rows, normal):
stock-PASS link tests that burn the 30s per-test deadline on the JVM
lane. Staging the real catalog (``docs/testing/testsuite-catalog.json``)
against the pinned source splits the O2 cluster (164 rows in the pixel
store) into two causes:

* 12 rows carry staged C/Cmm companions the lane strips by contract
  (``CCallConv_c.c``, ``CallConv_<arch>.s``, ``MulMayOflo_full.cmm``,
  ``PopCnt_cmm.cmm``, ``T18527FFI.c`` x2, ``T19149_c.c``,
  ``T20137C.c`` + ``req_c``, ``T20735_c.c`` + ``req_c``,
  ``T23034_c.c``, ``T5149_cmm.cmm``, ``cgrun069_cmm.cmm``): the pinned
  frontend runs with ``-no-link``, so the missing native symbol is
  never caught at export, and the cold link recompiles the ~207
  boot-document closure before the program could ever fail at run
  time for the absent object -- deterministically unbuildable, yet
  the matrix burns the whole budget proving it (same shape as the
  Slot 4A concurrent/rts rows);
* the other 152 O2 (156 normal) rows -- plus every driver (9 O2),
  simplStg (1 O2), and numeric (68 O2) timeout -- stage
  companion-free: honest structural link-lane residual owned by the
  bound boot-archive reuse and the buffered assembly sink, never
  laundered into a refusal here.

The fix (``scripts/run_full_testsuite_matrix.py``): the suite leash
of the pure, property-based ``jvm_lane_c_inputs_refusal`` helper
(``_p3_concurrent_rts_suite`` -> ``_p3_c_inputs_scope``) admits
``codeGen`` alongside ``concurrent``/``rts``, so those 12 links
report ``BLOCKED:UNSUPPORTED_C_INPUTS`` with file attribution before
any compile spawns. ``deriving`` / ``indexed-types`` (Slots 2 & 10)
and ``dependent`` / ``annotations`` / ``cpranal`` (Slot 3) stay
outside the leash, byte-identical; native targets, compile-only
lanes, and per-test deadlines are untouched.

Regression leg: the renamed scope helper and its call-site wiring,
the still-admitted concurrent/rts/codeGen subtrees, the
``-no-link`` frontend masking the rule relies on, and the untouched
per-test/per-step deadlines.

Positive (+) legs: all twelve real C-carrying codeGen cluster rows
refuse with file attribution through real catalog staging; a
``req_c``-only codeGen link refuses; the Slot 4A concurrent/rts rows
still refuse after the rename.

Negative (-) legs: companion-free codeGen cluster rows (``compile``
and ``compile_and_run`` shapes), driver/simplStg/numeric O2 timeout
rows, native targets, compile-only lanes, foreign-arch companions,
and Slots 2/3/10 suites all proceed (``None``) -- the rule never
widens beyond unbuildable in-scope links.
"""

import os
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
DRIVER_PY = REPO / "scripts" / "ghc_jvm.py"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
PINNED_SRC = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))

# Catalog rows: the twelve C-carrying codeGen O2/normal timeouts.
# ``companion`` is the staged file the refusal must attribute (the
# arch-selected variant for CallConv on this host).
CODEGEN_C_ROWS = (
    ("codeGen/should_run:CCallConv", "CCallConv_c.c"),
    ("codeGen/should_run:CallConv", "CallConv_aarch64.s"),
    ("codeGen/should_run:MulMayOflo_full", "MulMayOflo_full.cmm"),
    ("codeGen/should_run:PopCnt", "PopCnt_cmm.cmm"),
    ("codeGen/should_run:T1852", "T18527FFI.c"),
    ("codeGen/should_run:T18527", "T18527FFI.c"),
    ("codeGen/should_run:T19149", "T19149_c.c"),
    ("codeGen/should_run:T20137", "T20137C.c"),
    ("codeGen/should_run:T20735", "T20735_c.c"),
    ("codeGen/should_run:T23034", "T23034_c.c"),
    ("codeGen/should_run:T5149", "T5149_cmm.cmm"),
    ("codeGen/should_run:cgrun069", "cgrun069_cmm.cmm"),
)

# Companion-free O2 timeout rows that must proceed: structural link
# cost, never a refused lane.
CODEGEN_STRUCTURAL_ROWS = (
    "codeGen/should_compile:T23002",
    "codeGen/should_compile:massive_array",
    "codeGen/should_run:CgStaticPointers",
    "codeGen/should_run:T10245",
)
OTHER_SCOPE_TIMEOUT_ROWS = (
    "driver:T10970",
    "simplStg/should_run:T23783",
    "numeric/should_run:CarryOverflow",
)


def _import_matrix():
    import importlib.util as _ilu
    import sys as _sys
    spec = _ilu.spec_from_file_location("matrix_o2_triage", str(MATRIX_PY))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["matrix_o2_triage"] = mod
    spec.loader.exec_module(mod)
    return mod


def _have_pinned_source():
    return (CATALOG.is_file() and PINNED_SRC.is_dir()
            and (PINNED_SRC / "testsuite" / "tests").is_dir())


class O2ScopeSourceTest(unittest.TestCase):
    """Regression legs: the extended leash is wired, scoped, and bounded."""

    def test_regression_scope_helper_admits_codegen(self):
        # Regression: the renamed scope admits concurrent/rts (Slot
        # 4A) and codeGen (48-5) subtrees, and nothing is matched by
        # test name.
        text = MATRIX_PY.read_text(encoding="utf-8")
        self.assertIn("def _p3_c_inputs_scope(", text)
        self.assertNotIn("_p3_concurrent_rts_suite", text)
        self.assertIn('suite.startswith("concurrent/")', text)
        self.assertIn('suite.startswith("rts/")', text)
        self.assertIn('suite.startswith("codeGen/")', text)
        start = text.index("def jvm_lane_c_inputs_refusal(")
        end = text.index("# Normalizers (same contract", start)
        body = text[start:end]
        for name in ("CCallConv", "T18527", "T20137", "cgrun069",
                     "CgStaticPointers", "T10245"):
            self.assertNotIn(name, body)

    def test_regression_call_site_precedes_compile(self):
        # Regression: the call site consults the helper after staging
        # and returns before any compile action runs.
        text = MATRIX_PY.read_text(encoding="utf-8")
        call = text.index("jvm_lane_c_inputs_refusal(")
        self.assertIn('return done("BLOCKED", c_refusal)', text[call:])
        self.assertLess(call, text.index("def backpack_recipe("))

    def test_regression_frontend_masks_c_symbols_with_no_link(self):
        # Regression: the mechanism the Note relies on -- the pinned
        # frontend runs with -no-link, so a missing C symbol cannot
        # fail the export fast and the matrix must refuse up front.
        text = DRIVER_PY.read_text(encoding="utf-8")
        self.assertIn('"-no-link"', text)

    def test_regression_deadlines_untouched(self):
        # Regression: the fix removes doomed work, it never relaxes a
        # deadline -- the 30s matrix bound and the 1800s driver step
        # budget that define FAIL:COMPILE_TIMEOUT stay exactly as is.
        matrix = MATRIX_PY.read_text(encoding="utf-8")
        self.assertRegex(matrix, r"--test-timeout[^\n]*default=30")
        driver = DRIVER_PY.read_text(encoding="utf-8")
        self.assertIn("TIMEOUT = 1800", driver)


class O2ScopePureTest(unittest.TestCase):
    """Positive/negative legs needing only the matrix module."""

    def test_positive_codegen_c_link_refuses_with_attribution(self):
        # Positive (+): a staged C companion on a JVM codeGen link
        # refuses with the file named.
        m = _import_matrix()
        detail = m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="codeGen/should_run", staged=[Path("/x/T19149.hs"),
                                                Path("/x/T19149_c.c")],
            gates=[])
        self.assertIsNotNone(detail)
        self.assertIn("BLOCKED:UNSUPPORTED_C_INPUTS", detail)
        self.assertIn("T19149_c.c", detail)

    def test_positive_codegen_req_c_only_refuses(self):
        # Positive (+): a C-toolchain gate with no staged file still
        # refuses -- the link needs objects the lane never builds.
        m = _import_matrix()
        detail = m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="codeGen/should_run", staged=[Path("/x/T20137.hs")],
            gates=["req_c"])
        self.assertIsNotNone(detail)
        self.assertIn("req_c", detail)

    def test_positive_slot4a_rows_still_refuse(self):
        # Positive (+): the Slot 4A rows keep refusing after the
        # rename -- the extension narrows nothing.
        m = _import_matrix()
        for suite, staged in (
                ("concurrent/should_run",
                 [Path("/x/x.hs"), Path("/x/hs_try_putmvar002_c.c")]),
                ("rts/linker",
                 [Path("/x/T21556b_c.c"), Path("/x/T21556_lib.c")]),
                ("rts/T21465", [Path("/x/T21465.hs")]),):
            with self.subTest(suite=suite):
                gates = ["req_c"] if suite == "rts/T21465" else []
                detail = m.jvm_lane_c_inputs_refusal(
                    runner="compile_and_run", native=False,
                    suite=suite, staged=staged, gates=gates)
                self.assertIsNotNone(detail)
                self.assertIn("BLOCKED:UNSUPPORTED_C_INPUTS", detail)

    def test_negative_plain_codegen_proceeds(self):
        # Negative (-): companion-free codeGen links proceed --
        # structural cost is reported honestly downstream, never
        # laundered into a refusal.
        m = _import_matrix()
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="codeGen/should_run",
            staged=[Path("/x/CgStaticPointers.hs")], gates=[]))
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile", native=False, suite="codeGen/should_run",
            staged=[Path("/x/T23002.hs")], gates=[]))

    def test_negative_native_target_proceeds(self):
        # Negative (-): native targets drive gcc/as for companions,
        # so the lane restriction never applies to them.
        m = _import_matrix()
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=True,
            suite="codeGen/should_run",
            staged=[Path("/x/T19149_c.c")], gates=[]))

    def test_negative_compile_only_proceeds(self):
        # Negative (-): ``-c`` never links, so a companion-carrying
        # codeGen row still compiles its lone ``.hs`` as before.
        m = _import_matrix()
        for runner in ("compile", "multimod_compile", "compile_fail"):
            self.assertIsNone(m.jvm_lane_c_inputs_refusal(
                runner=runner, native=False, suite="codeGen/should_run",
                staged=[Path("/x/T19149_c.c")], gates=[]))

    def test_negative_foreign_arch_companion_proceeds(self):
        # Negative (-): arch filtering matches the lane's own
        # ``c_inputs`` selection -- a lone foreign-arch ``.s`` never
        # stages on this host, so it can never trip the rule.
        import platform as _platform
        m = _import_matrix()
        machine = _platform.machine().lower()
        foreign = ("CallConv_x86_64.s"
                   if machine in ("arm64", "aarch64")
                   else "CallConv_aarch64.s")
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="codeGen/should_run",
            staged=[Path("/x/CallConv.hs"), Path("/x/" + foreign)],
            gates=[]))

    def test_negative_other_slots_proceed(self):
        # Negative (-): Slots 2/3/10 suites stay outside the leash --
        # an identical C shape there is untouched by this change.
        m = _import_matrix()
        for suite in ("deriving/should_compile",
                      "indexed-types/should_run",
                      "dependent/should_run",
                      "annotations/should_compile",
                      "cpranal/should_compile",
                      "numeric/should_run",
                      "driver",
                      "simplStg/should_run"):
            with self.subTest(suite=suite):
                self.assertIsNone(m.jvm_lane_c_inputs_refusal(
                    runner="compile_and_run", native=False, suite=suite,
                    staged=[Path("/x/a.hs"), Path("/x/a_c.c")],
                    gates=[]))


@unittest.skipUnless(_have_pinned_source(),
                     "live catalog legs need the catalog and pinned source")
class O2ScopeLiveTest(unittest.TestCase):
    """Live legs: real codeGen catalog rows through real staging."""

    def _refusal_for(self, tid):
        import json as _json
        m = _import_matrix()
        catalog = _json.loads(CATALOG.read_text(encoding="utf-8"))
        rows = {t["id"]: t for t in catalog["tests"]}
        test = rows[tid]
        runner = m.base_runner(str(test.get("r", "")))
        suite = str(test.get("s", test.get("suite", "")))
        suite_dir = m.suite_dir_of(PINNED_SRC, test)
        self.assertTrue(suite_dir.is_dir(), tid)
        with tempfile.TemporaryDirectory() as tmp:
            staged = m.stage_sources(suite_dir, test, Path(tmp),
                                     PINNED_SRC)
            return m.jvm_lane_c_inputs_refusal(
                runner=runner, native=False, suite=suite,
                staged=staged, gates=test.get("g") or [])

    def test_positive_real_c_rows_refuse(self):
        # Positive (+): every real C-carrying codeGen cluster row
        # refuses, naming its staged companion (the arch-selected
        # ``.s`` variant for CallConv, mirroring ``_arch_match``).
        import platform as _platform
        machine = _platform.machine().lower()
        arch = ("aarch64" if machine in ("arm64", "aarch64")
                else "x86_64" if machine in ("x86_64", "amd64")
                else machine)
        for tid, companion in CODEGEN_C_ROWS:
            with self.subTest(tid=tid):
                if tid == "codeGen/should_run:CallConv":
                    companion = "CallConv_%s.s" % arch
                detail = self._refusal_for(tid)
                self.assertIsNotNone(detail, tid)
                self.assertIn("BLOCKED:UNSUPPORTED_C_INPUTS", detail,
                              tid)
                self.assertIn(companion, detail, tid)

    def test_negative_real_structural_rows_proceed(self):
        # Negative (-): companion-free cluster rows pass the gate --
        # their timeouts are structural link cost, never a refused
        # lane, so the fix must not touch them.
        for tid in CODEGEN_STRUCTURAL_ROWS + OTHER_SCOPE_TIMEOUT_ROWS:
            with self.subTest(tid=tid):
                self.assertIsNone(self._refusal_for(tid), tid)

    def test_positive_samples_pinned_o2_timeout(self):
        # Positive (+) corpus pin: the twelve samples are the exact
        # O2 ``FAIL:COMPILE_TIMEOUT`` rows this slot drains.
        import json as _json
        if not PIXEL.is_file():
            self.skipTest("pixel report absent")
        report = _json.loads(PIXEL.read_text(encoding="utf-8"))
        runs = {run["run_id"]: run["outcomes"] for run in report["runs"]}
        o2 = runs["matrix:f57e700085:jvm-temurin:O2"]
        for tid, _companion in CODEGEN_C_ROWS:
            with self.subTest(tid=tid):
                self.assertEqual(o2[tid], "FAIL:COMPILE_TIMEOUT", tid)


if __name__ == "__main__":
    unittest.main()
