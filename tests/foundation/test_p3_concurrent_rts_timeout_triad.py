# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 concurrent/rts COMPILE_TIMEOUT triage (Slot 4A).

``docs/reports/testsuite-pixel-normal.json`` (run
``matrix:18550f0b55:jvm-temurin:normal`` vs stock) carries 60
``FAIL:COMPILE_TIMEOUT`` rows in ``concurrent`` and 23 in ``rts``,
all on link lanes (``compile_and_run`` / ``multimod_compile_and_run``).
Reproduced locally in wt-w31 against the real pipeline pieces:

* the trivial ``concurrent/should_run:T13330`` (two-line ``forkIO``
  program) burns ~76s in the cold link compile
  (``ghcjvm.compiler.Main --require-entry`` over the ~207-document
  boot closure: parse 3.6s + opt-jstg 40.7s + codegen 31.2s +
  write-jar 3.3s) against the 30s per-test deadline -- the timeout is
  structural link cost, zero test content;
* the same link with ``--opt-jstg=none`` takes ~95s (unoptimized
  docs double codegen 31s -> 64s), so the resident lane's ``-O0``
  optimizer bypass does NOT transfer to the link lane and is
  deliberately not forwarded by the cold driver;
* user-only probes (``--boot-docs`` resolution-only + ``--opt-jstg=none``,
  ~7-11s each) compile every named sample cleanly: ``T13330``,
  ``rts/T13287`` (``getArgs >>= print``), ``AtomicPrimops``
  (``GHC.Exts`` atomics), ``rts/continuations`` ``T23513`` /
  ``cont_exn_masking`` (``newPromptTag#``/``prompt#``/``control0#``
  via ``ContIO.hs``), IPE ``t24005`` (``-finfo-table-map``) and
  ``rts/flags`` ``T12870`` -- no primop-stub, continuation, or
  ``-threaded`` codegen defect exists in the samples;
* the C-companion tests are deterministically unbuildable instead:
  the pinned frontend runs with ``-no-link``, so ``rts/T21465.hs``
  alone exports JSTG with exit 0 in ~0.7s (the missing ``test_c``
  symbol is never caught), and the link then burns the full budget
  recompiling the boot closure before the program could ever fail at
  run time for the absent object.

Triage split of the 83 cluster timeouts, all verified by staging the
real catalog against the pinned source:

* 5 carry staged C/Cmm companions the JVM lane strips by contract
  (``hs_try_putmvar002_c.c``, ``T21465_c.c``, ``T21556_lib.c``,
  ``T21556b_c.c``, ``libfoo_T2615.c``): unbuildable links that now
  refuse fast with ``BLOCKED:UNSUPPORTED_C_INPUTS``;
* 78 are plain-Haskell structural victims (including every named
  sample): honest residual shared with the ~1300 run-lane timeouts
  across suites -- out of scope for this slot, no deadline touched.

The fix (``scripts/run_full_testsuite_matrix.py``): the pure,
property-based ``jvm_lane_c_inputs_refusal`` helper plus its
``run_one`` call site, leashed to concurrent/rts suites. It fires
only for JVM-lane link runners with staged native companions (or a
``req_c`` gate), before any compile spawns.

Regression leg: the helper/call-site wiring, the suite leash, the
link-runner set, the ``-no-link`` frontend masking the rule relies
on, and the untouched per-test/per-step deadlines.

Positive (+) legs: the five real C-carrying cluster rows refuse with
file attribution; a ``req_c``-only row refuses; multi-``.c`` rows
name every companion sorted.

Negative (-) legs: plain-Haskell cluster rows (``T13330``,
``T13287``, continuation + helper rows), native targets,
compile-only lanes, out-of-scope suites, prose ``c`` notes, and
non-list gates all proceed (``None``) -- the rule never widens.
"""

import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
DRIVER_PY = REPO / "scripts" / "ghc_jvm.py"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
PINNED_SRC = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))

# Catalog rows: the five C-carrying cluster timeouts plus structural
# rows that must proceed. ``s`` is the catalog suite key the leash
# matches on; ``extra`` stages extra suite-dir files the catalog
# ``ef``/``hc``/``cs`` rows already cover (kept empty here -- the
# helper reads the real catalog rows verbatim).
C_ROWS = (
    ("concurrent/should_run:hs_try_putmvar002", "hs_try_putmvar002_c.c"),
    ("rts/T21465:T21465", "T21465_c.c"),
    ("rts/linker/T21556:T21556a", "T21556_lib.c"),
    ("rts/linker/T21556:T21556b", "T21556_lib.c"),
    ("rts/linker:T2615", "libfoo_T2615.c"),
)
STRUCTURAL_ROWS = (
    "concurrent/should_run:AtomicPrimops",
    "concurrent/should_run:T13330",
    "concurrent/should_run:T1980",
    "concurrent/should_run:T2910",
    "rts/T13287:T13287",
    "rts/continuations:T23513",
    "rts/continuations:cont_exn_masking",
    "rts/continuations:cont_missing_prompt_err",
    "rts/continuations:cont_nondet_handler",
)


def _import_matrix():
    import importlib.util as _ilu
    import sys as _sys
    spec = _ilu.spec_from_file_location("matrix_c_triage", str(MATRIX_PY))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["matrix_c_triage"] = mod
    spec.loader.exec_module(mod)
    return mod


def _have_pinned_source():
    return (CATALOG.is_file() and PINNED_SRC.is_dir()
            and (PINNED_SRC / "testsuite" / "tests").is_dir())


class CInputsRefusalSourceTest(unittest.TestCase):
    """Regression legs: the fast-fail is wired, leashed, and bounded."""

    def test_regression_helper_and_link_set_present(self):
        # Regression: the property-based helper and its link-runner
        # set exist; the set covers every run runner plus the two
        # linking compile-only shapes. The executable logic matches
        # on the staged-companion shape and runner/suite properties
        # only -- the cluster names appear solely in the Note prose
        # as triage evidence, never in the matching logic below.
        text = MATRIX_PY.read_text(encoding="utf-8")
        start = text.index("def jvm_lane_c_inputs_refusal(")
        end = text.index("# Normalizers (same contract", start)
        body = text[start:end]
        self.assertIn("def jvm_lane_c_inputs_refusal(", text)
        self.assertIn("LINK_RUNNERS_NEEDING_C", text)
        self.assertIn('"compile_and_link"', text)
        self.assertIn('"compile_artifact"', text)
        for name in ("hs_try_putmvar002", "T21465", "T21556", "T2615",
                     "AtomicPrimops", "cont_exn_masking"):
            self.assertNotIn(name, body)

    def test_regression_call_site_precedes_compile(self):
        # Regression: the call site consults the helper after staging
        # and returns before any compile action runs.
        text = MATRIX_PY.read_text(encoding="utf-8")
        call = text.index("jvm_lane_c_inputs_refusal(")
        self.assertIn("return done(\"BLOCKED\", c_refusal)", text[call:])
        self.assertLess(call, text.index("def backpack_recipe("))

    def test_regression_suite_leash_is_concurrent_rts_only(self):
        # Regression: the leash admits concurrent/rts subtrees and
        # nothing else, so other slots' suites stay byte-identical.
        text = MATRIX_PY.read_text(encoding="utf-8")
        self.assertIn('suite.startswith("concurrent/")', text)
        self.assertIn('suite.startswith("rts/")', text)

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


class CInputsRefusalPureTest(unittest.TestCase):
    """Positive/negative legs needing only the matrix module."""

    def test_positive_c_companion_refuses_with_attribution(self):
        # Positive (+): a staged C companion on a JVM link lane
        # refuses with the file named.
        m = _import_matrix()
        detail = m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="rts/T21465", staged=[Path("/x/T21465.hs"),
                                        Path("/x/T21465_c.c")], gates=[])
        self.assertIsNotNone(detail)
        self.assertIn("BLOCKED:UNSUPPORTED_C_INPUTS", detail)
        self.assertIn("T21465_c.c", detail)

    def test_positive_multi_c_names_every_companion_sorted(self):
        # Positive (+): every staged companion is attributed in
        # sorted order, so the verdict is deterministic.
        m = _import_matrix()
        detail = m.jvm_lane_c_inputs_refusal(
            runner="multimod_compile_and_run", native=False,
            suite="rts/linker",
            staged=[Path("/x/T21556b_c.c"), Path("/x/T21556_lib.c")],
            gates=[])
        self.assertIsNotNone(detail)
        self.assertIn("T21556_lib.c,T21556b_c.c", detail)

    def test_positive_req_c_only_refuses(self):
        # Positive (+): a C-toolchain gate with no staged file still
        # refuses -- the link needs objects the lane never builds.
        m = _import_matrix()
        detail = m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="concurrent/should_run", staged=[Path("/x/a.hs")],
            gates=["req_c"])
        self.assertIsNotNone(detail)
        self.assertIn("req_c", detail)

    def test_negative_plain_haskell_proceeds(self):
        # Negative (-): a companion-free link in scope proceeds --
        # structural cost is reported honestly downstream, never
        # laundered into a refusal.
        m = _import_matrix()
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="concurrent/should_run", staged=[Path("/x/T13330.hs")],
            gates=[]))
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="multimod_compile_and_run", native=False,
            suite="rts/continuations",
            staged=[Path("/x/cont_exn_masking.hs"),
                    Path("/x/ContIO.hs")], gates=["extra_files"]))

    def test_negative_native_target_proceeds(self):
        # Negative (-): native targets drive gcc/as for companions,
        # so the lane restriction never applies to them.
        m = _import_matrix()
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=True, suite="rts/T21465",
            staged=[Path("/x/T21465_c.c")], gates=[]))

    def test_negative_compile_only_proceeds(self):
        # Negative (-): ``-c`` never links, so a companion-free
        # check of the lone ``.hs`` still compiles as before.
        m = _import_matrix()
        for runner in ("compile", "multimod_compile", "compile_fail"):
            self.assertIsNone(m.jvm_lane_c_inputs_refusal(
                runner=runner, native=False, suite="rts/T21465",
                staged=[Path("/x/T21465_c.c")], gates=[]))

    def test_negative_out_of_scope_suite_proceeds(self):
        # Negative (-): the Slot 4A leash holds -- an identical C
        # shape in another slot's suite is untouched by this change.
        m = _import_matrix()
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False, suite="ffi/should_run",
            staged=[Path("/x/CallConv_c.c")], gates=[]))
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False, suite="numeric/should_run",
            staged=[Path("/x/T21465_c.c")], gates=[]))

    def test_negative_prose_and_missing_inputs_proceed(self):
        # Negative (-): catalog ``c`` prose notes and foreign-arch
        # companions never stage, so they can never trip the rule;
        # non-list gates fail open exactly like the caller passes.
        m = _import_matrix()
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="rts/linker", staged=[Path("/x/T2615.hs")],
            gates="req_c"))
        self.assertIsNone(m.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="concurrent/should_run", staged=[], gates=[]))


@unittest.skipUnless(_have_pinned_source(),
                     "live catalog legs need the catalog and pinned GHC source")
class CInputsRefusalLiveTest(unittest.TestCase):
    """Live legs: real catalog rows through real staging plus helper."""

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
            staged = m.stage_sources(suite_dir, test, Path(tmp), PINNED_SRC)
            return m.jvm_lane_c_inputs_refusal(
                runner=runner, native=False, suite=suite,
                staged=staged, gates=test.get("g") or [])

    def test_positive_real_c_rows_refuse(self):
        # Positive (+): every real C-carrying cluster row refuses,
        # naming its staged companion.
        for tid, companion in C_ROWS:
            with self.subTest(tid=tid):
                detail = self._refusal_for(tid)
                self.assertIsNotNone(detail, tid)
                self.assertIn("BLOCKED:UNSUPPORTED_C_INPUTS", detail, tid)
                self.assertIn(companion, detail, tid)

    def test_negative_real_structural_rows_proceed(self):
        # Negative (-): every named plain-Haskell sample rows passes
        # the gate -- their timeouts are structural link cost, never
        # a refused lane, so the fix must not touch them.
        for tid in STRUCTURAL_ROWS:
            with self.subTest(tid=tid):
                self.assertIsNone(self._refusal_for(tid), tid)


@unittest.skipUnless(_have_pinned_source() and FRONTEND.is_file(),
                     "frontend legs need the built frontend and pinned source")
class FrontendNoLinkMaskingLiveTest(unittest.TestCase):
    """Live legs: the -no-link masking mechanism behind the Note."""

    def test_positive_bare_entry_fails_without_no_link(self):
        # Positive (+): without -no-link the pinned toolchain fails
        # the C-FFI entry fast at link time -- the symbol really is
        # missing; nothing about the test is slow.
        src = PINNED_SRC / "testsuite" / "tests" / "rts" / "T21465"
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            for name in ("T21465.hs", "T21465_c.c"):
                (root / name).write_bytes((src / name).read_bytes())
            proc = subprocess.run(
                [str(FRONTEND), "--jstg-out", "jstg", "T21465.hs"],
                cwd=str(root), capture_output=True, text=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("test_c", proc.stdout + proc.stderr)

    def test_negative_no_link_entry_exports_despite_missing_c(self):
        # Negative (-): with -no-link (the driver's exact spelling)
        # the same entry exports JSTG with exit 0 -- the missing
        # symbol is masked, so only the matrix fast-fail stops the
        # link lane from burning the deadline on it.
        src = PINNED_SRC / "testsuite" / "tests" / "rts" / "T21465"
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            (root / "T21465.hs").write_bytes(
                (src / "T21465.hs").read_bytes())
            proc = subprocess.run(
                [str(FRONTEND), "--jstg-out", "jstg", "-O0",
                 "-no-link", "-outputdir", ".", "-i.", "T21465.hs"],
                cwd=str(root), capture_output=True, text=True, timeout=300)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertTrue((root / "jstg").glob("*.jstg.json"))


if __name__ == "__main__":
    unittest.main()
