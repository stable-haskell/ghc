# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 5 driver/module -O2 remediation.

Cluster (``jvm-temurin/O2`` at ``matrix:7b48a7069a``, latest O2 facet in
``docs/reports/testsuite-pixel-normal.json``): 23 ``driver/`` FAIL rows
and 200 ``module/`` SKIPPED rows (plus 9 ``module/`` BLOCKED), with the
matching ``normal`` facet carrying the same shape minus the skips.

Failure analysis (reproduced at HEAD against the pinned GHC 9.14.1
source through the faithful matrix ``-c`` lane: way opt flag plus
``JVM_BASELINE_FLAGS`` plus the test's own flags, then the real
pipeline -- frontend, validator, compiler jar, ``LoaderCheck``):

* The genuine defect (fixed in ``scripts/ghc_jvm.py``): an explicit
  ``-o`` with no entry module sailed through the compile-only lane
  with exit 0, where upstream ``ghc --make`` fails the whole build
  (``GHC-95379``). The exact reproducer is
  ``driver/should_fail:T10895`` (``multimod_compile_fail``,
  ``-v0 -o dummy``, entry ``module NotMain``): oracle exit 1 with
  ``There is no module named 'Main'`` on stderr, wrapper exit 0 with
  a ``dummy`` jar before the fix. The rule is one general driver
  semantic (never per-test): compile-only lane plus caller-supplied
  ``-o`` plus exported documents plus no ``Main.jstg.json`` in the
  closure refuses with the byte-exact oracle diagnostic. ``-main-is``
  and ``-no-hs-main`` suppress it (GHC resolves those entries itself
  -- verified live against the oracle), the driver's own default
  ``<Stem>.jar`` never triggers it, and the ``-fno-code``
  typecheck-only lane returns before it (exactly like
  ``ghc --make -fno-code -o``).
* The second genuine defect (fixed in ``scripts/ghc_jvm.py``): GHC
  ``-v<n>`` (n > 0) armed driver-authored stderr chatter. A routine
  ``-v1`` multimod build printed ``jvm-unknown-java25-ghc: receipt:
  FRESH (207 docs)`` on stderr whenever the install carried a
  validation receipt, breaking exact-byte golden comparisons for
  every ``-v1`` test (``driver/T20030/test2`` fails on stderr alone:
  its ``[1 of 6]`` progress is otherwise byte-identical to the
  golden). Only the driver's own ``-v``/``--verbose`` now arms driver
  chatter; GHC ``-v<n>`` rides verbatim to the frontend as before.
* ``module/`` at ``O2`` is faithful, not failing: 200 rows carry
  ``only_ways: [normal]`` in the committed catalog, so the matrix
  ``way_ineligible`` gate reports ``SKIPPED:WAY_NA`` without compiling
  (``module:T11970A`` and 199 siblings PASS at ``normal`` at HEAD).
  The exec route (``scripts/testsuite_exec_route.py``) is likewise
  single-``normal``-way by contract (``INSTALLED_OPT == "-O0"``), so
  no O2 module row can originate there. Both contracts are pinned
  below so the skip cluster never becomes silent rot.
* Out of scope (recorded, not weakened -- identical on ``normal``, no
  O2 causation, or a different lane's contract): ``T20030`` multi-top
  progress totals (the wrapper lane compiles the single matrix entry;
  upstream ``--make`` builds both tops); ``T20696``/``fat015``
  ``.dyn_o`` objects and ``fat011`` file-stem objects plus its
  ``[4 of 4] Linking`` line (dynamic-link/packaging flavor of the
  oracle build); ``fat012`` bytecode ``interpreted`` selection (the
  pinned frontend decides it); ``main-is`` (the matrix
  ``_effective_hc_extra`` whitespace split mangles the quoted
  ``-main-is`` value before the wrapper ever sees it -- a matrix-side
  shape this slice must not touch).

Regression legs: the byte-exact upstream T10895 reproducer refuses
with exit 1, empty stdout, and oracle-identical stderr before any
downstream stage runs (no ``dummy`` artifact), and the ``-v1``
multimod build carries no driver-authored stderr line.

Positive (+) legs: valid boundary and real-corpus inputs across both
repaired paths -- ``Main`` plus explicit ``-o`` renames cleanly at
``-O2`` and ``-O0`` alike, ``NotMain`` without ``-o`` and the
``-no-hs-main`` / ``-main-is`` skips proceed, the receipt verdict
still reports under the driver's own ``-v``, and the real-corpus
``T20030/test2`` ``-v1`` build matches its golden.

Negative (-) legs: malformed or out-of-contract inputs fail closed
deterministically -- a hierarchical ``Foo.Main`` never counts as the
link entry, the ``-main-is=`` joined spelling suppresses without
misparsing, and the receipt verdict stays silent without
driver-verbose (receipt present or not).
"""

import contextlib
import importlib.util
import io
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"

# Upstream .T flag lines (kept next to the staged bytes they explain):
# T10895: multimod_compile_fail ['-v0 -o dummy'] mm T10895.hs
#   (module NotMain -- GHC-95379 shape);
# T20030_test2: multimod_compile ['-v1'] mm O.hs (single top, -v1
#   progress golden).
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]

MAIN_HS = "module Main where\nmain :: IO ()\nmain = putStrLn \"hi\"\n"
NOTMAIN_HS = "module NotMain where\nx :: Int\nx = 1\n"
FOO_HS = "module Foo where\nfoo :: Int\nfoo = 2\n"

# Byte-exact oracle GHC-95379 wording (verified live against the pinned
# oracle: `ghc --make T10895.hs -v0 -o dummy` -- exit 1, empty stdout).
# Quotes are U+2018/U+2019; the error ends with a blank line.
DIAG_95379_LINES = [
    "<no location info>: error: [GHC-95379]",
    "    Output was redirected with -o, but no output will be generated.",
    "    There is no module named \u2018Main\u2019.",
]


def _load(name, rel):
    import sys as _sys
    spec = importlib.util.spec_from_file_location(
        name, SCRIPTS / rel)
    mod = importlib.util.module_from_spec(spec)
    # Registered before exec so dataclass field types (PEP 563 string
    # annotations) resolve against the real module namespace.
    _sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


ghc_jvm = _load("ghc_jvm_p3o2_dm", "ghc_jvm.py")


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_jars(test):
    if not (COMPILER_JAR.is_file() and RTS_JAR.is_file()
            and BCPROV.is_file()):
        test.skipTest("compiled JVM jars missing "
                      "(make compiler-build-fast rts-build-fast)")
    if shutil.which("java") is None:
        test.skipTest("java not on PATH")


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def needs_prefix(test):
    """A usable Python-wrapper install prefix, else skip.

    Committed tests never depend on scratch state: the lane runs only
    when ``GHC_JVM_HOME`` names a prefix whose legacy Python launcher
    loads ``scripts/ghc_jvm.py``-shaped driver code.
    """
    home = Path(os.environ.get("GHC_JVM_HOME", ""))
    launcher = home / "bin" / "jvm-unknown-java25-ghc-legacy-py"
    driver = home / "libexec" / "ghc-jvm" / "ghc_jvm.py"
    if not (launcher.is_file() and driver.is_file()):
        test.skipTest("GHC_JVM_HOME names no legacy-py prefix "
                      "(full-lane legs need one)")
    return home, launcher


def _stage(tmp, files):
    stage = Path(tmp)
    for rel in files:
        src = PIN_TESTS / rel
        shutil.copy2(src, stage / Path(rel).name)
    return stage


def _write(path, text):
    path = Path(path)
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")
    return path


def _run(argv, cwd, timeout_s, env=None):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s,
            env=env)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def _frontend(stage, entry, opt, extras, jstg, timeout=300):
    return _run([str(FRONTEND), "--jstg-out", str(jstg), opt, *BASELINE,
                 *extras, "-no-link", "-outputdir", ".",
                 "-i" + str(stage), entry], stage, timeout)


def _docs(jstg):
    return sorted(p.name for p in Path(jstg).glob("*.jstg.json"))


def _wrapper_env():
    env = dict(os.environ)
    return env


def _wrapper(home_launcher, stage, opt, extras, entry, out_args,
             timeout=600):
    return _run([str(home_launcher), opt, *BASELINE, *extras, entry,
                 *out_args], stage, timeout, _wrapper_env())


class NoMainOutputContractTest(unittest.TestCase):
    """Always-run pins for the GHC-95379 parity rule."""

    def test_regression_diagnostic_is_oracle_byte_exact(self):
        # Regression: the refusal wording is byte-exact oracle GHC --
        # exit-1 text, U+2018/U+2019 quotes, trailing blank line -- so
        # the matrix stderr golden matches without normalization help.
        self.assertEqual(
            ghc_jvm.NO_MAIN_OUTPUT_DIAGNOSTIC,
            "\n".join(DIAG_95379_LINES) + "\n\n")

    def test_regression_predicate_fires_on_t10895_shape(self):
        # Regression: the exact failing-first shape -- compile-only
        # lane, caller-supplied -o, exported non-Main documents --
        # refuses (before the fix the lane exited 0 with a jar).
        self.assertEqual(
            ghc_jvm.compile_only_output_without_main(
                True, True, ["-v0"], ["stage/NotMain.jstg.json"]),
            ghc_jvm.NO_MAIN_OUTPUT_DIAGNOSTIC)

    def test_regression_driver_chatter_needs_bare_verbose(self):
        # Regression: only the driver's own -v/--verbose arms
        # driver-authored output. GHC -v<n> (including routine -v1)
        # rides to the frontend but must stay byte-silent, or -v1
        # golden comparisons break (driver/T20030/test2).
        text = Path(ghc_jvm.__file__).read_text(encoding="utf-8")
        anchor = text.index("a.driver_verbose = bool(a.verbose)")
        self.assertLess(
            anchor, text.index("a.verbose = bool(a.verbose or pass_verbose)"))
        window = text[max(0, anchor - 600):anchor]
        self.assertIn("driver's own -v/--verbose", window)

    def test_positive_main_doc_silent(self):
        # Positive (+): an entry Main module plus explicit -o is the
        # legal rename -- the rule stays silent.
        self.assertIsNone(
            ghc_jvm.compile_only_output_without_main(
                True, True, [], ["stage/Main.jstg.json"]))

    def test_positive_sibling_main_counts(self):
        # Positive (+): any Main document in the closure counts (GHC
        # links when a Main module is present, wherever it sits).
        self.assertIsNone(
            ghc_jvm.compile_only_output_without_main(
                True, True, ["-v0"],
                ["stage/NotMain.jstg.json", "stage/Main.jstg.json"]))

    def test_positive_no_explicit_o_silent(self):
        # Positive (+): without a caller-supplied -o there is nothing
        # to redirect -- the driver's own default never refuses.
        self.assertIsNone(
            ghc_jvm.compile_only_output_without_main(
                True, False, [], ["stage/NotMain.jstg.json"]))

    def test_positive_link_lane_untouched(self):
        # Positive (+): link lanes never consult the rule (the
        # compiler's --require-entry owns entry checks there).
        self.assertIsNone(
            ghc_jvm.compile_only_output_without_main(
                False, True, [], ["stage/NotMain.jstg.json"]))

    def test_positive_main_is_suppresses(self):
        # Positive (+): a custom -main-is entry is GHC's to resolve
        # (the pinned frontend already validated it loudly).
        for extras in (["-main-is", "Foo"], ["-main-is=Foo"]):
            with self.subTest(extras=extras):
                self.assertIsNone(
                    ghc_jvm.compile_only_output_without_main(
                        True, True, extras, ["stage/Foo.jstg.json"]))

    def test_positive_nohs_main_suppresses(self):
        # Positive (+): -no-hs-main asks GHC to attempt the foreign-main
        # link instead of refusing (verified against the oracle).
        self.assertIsNone(
            ghc_jvm.compile_only_output_without_main(
                True, True, ["-no-hs-main"], ["stage/NotMain.jstg.json"]))

    def test_negative_hierarchical_main_still_refuses(self):
        # Negative (-): a hierarchical Foo.Main is not the link entry
        # -- the near-miss name must not slip through.
        self.assertEqual(
            ghc_jvm.compile_only_output_without_main(
                True, True, [], ["stage/Foo.Main.jstg.json"]),
            ghc_jvm.NO_MAIN_OUTPUT_DIAGNOSTIC)

    def test_negative_empty_docs_silent(self):
        # Negative (-): no documents means the -fno-code typecheck-only
        # lane already returned success -- never refuse on nothing.
        self.assertIsNone(
            ghc_jvm.compile_only_output_without_main(
                True, True, [], []))

    def test_negative_receipt_silent_without_driver_verbose(self):
        # Negative (-): the receipt verdict never prints without
        # driver-verbose, receipt file or not -- quiet builds stay
        # byte-silent like ghc.
        with tempfile.TemporaryDirectory() as tmp:
            tools = {"bootlib_index": Path(tmp) / "bootlib.index.json",
                     "validator_pythonpath": Path(tmp) / "pp.txt",
                     "validator_home": Path(tmp)}
            Path(tmp, "pp.txt").write_text("", encoding="utf-8")
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                fresh, line = ghc_jvm.check_receipt(tools, False)
            self.assertFalse(fresh)
            self.assertEqual(line, "no receipt")
            self.assertEqual(out.getvalue(), "")
            self.assertEqual(err.getvalue(), "")

    def test_positive_receipt_reports_under_driver_verbose(self):
        # Positive (+): under the driver's own -v the verdict reports
        # (a present receipt file, even one the helper rejects, still
        # yields a verdict line).
        with tempfile.TemporaryDirectory() as tmp:
            index = Path(tmp) / "bootlib.index.json"
            index.write_text("not-json", encoding="utf-8")
            (Path(tmp) / "validation-receipt.json").write_text(
                "{}", encoding="utf-8")
            tools = {"bootlib_index": index,
                     "validator_pythonpath": Path(tmp) / "pp.txt",
                     "validator_home": Path(tmp),
                     "frontend": Path(tmp) / "frontend"}
            Path(tmp, "pp.txt").write_text("", encoding="utf-8")
            out, err = io.StringIO(), io.StringIO()
            with contextlib.redirect_stdout(out), \
                    contextlib.redirect_stderr(err):
                fresh, line = ghc_jvm.check_receipt(tools, True)
            self.assertFalse(fresh)
            self.assertTrue(line)
            self.assertIn(line, err.getvalue())


class ModuleExecRouteContractTest(unittest.TestCase):
    """Always-run pins for the module/ O2 skip and exec-route way contracts."""

    def test_positive_module_only_ways_skips_o2(self):
        # Positive (+): module rows carry only_ways normal, so the O2
        # facet skips them without compiling -- the 200-row SKIPPED
        # cluster is faithful gating, not failure.
        matrix = _load("run_full_testsuite_matrix_p3o2_dm",
                       "run_full_testsuite_matrix.py")
        catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
        rows = {t["id"]: t for t in catalog["tests"]}
        row = rows["module:T11970A"]
        self.assertEqual((row.get("wl") or {}).get("only"), ["normal"])
        ineligible, why = matrix.way_ineligible(row, "O2")
        self.assertTrue(ineligible, why)
        self.assertFalse(matrix.way_ineligible(row, "normal")[0])

    def test_positive_exec_route_is_single_normal_way(self):
        # Positive (+): the exec route compiles its installed leg at
        # -O0 by contract, so no O2 module row can originate there.
        route = _load("testsuite_exec_route_p3o2_dm",
                      "testsuite_exec_route.py")
        self.assertEqual(route.INSTALLED_OPT, "-O0")
        self.assertEqual(route.INSTALLED_LEG, "installed-jvm-O0")


class DriverModuleO2FrontendLiveTest(unittest.TestCase):
    """Live frontend legs over byte-exact upstream reproducers."""

    def test_regression_t10895_docs_fire_predicate(self):
        # Regression: driver/should_fail:T10895 (module NotMain,
        # '-v0 -o dummy'). The pinned frontend exports exactly the
        # non-Main document, so the rule fires.
        needs_frontend(self)
        needs_pinned(self, "driver/should_fail/T10895.hs")
        with tempfile.TemporaryDirectory(prefix="p3o2-dm-t10895-") as tmp:
            stage = _stage(tmp, ["driver/should_fail/T10895.hs"])
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T10895.hs", "-O2", ["-v0"], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            docs = _docs(jstg)
            self.assertEqual(docs, ["NotMain.jstg.json"])
            self.assertEqual(
                ghc_jvm.compile_only_output_without_main(
                    True, True, ["-v0"], docs),
                ghc_jvm.NO_MAIN_OUTPUT_DIAGNOSTIC)

    def test_positive_main_doc_stays_silent(self):
        # Positive (+): a Main entry exports Main.jstg.json, so an
        # explicit -o stays the legal rename.
        needs_frontend(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-dm-main-") as tmp:
            stage = Path(tmp)
            _write(stage / "Main.hs", MAIN_HS)
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "Main.hs", "-O2", [], jstg)
            self.assertEqual(rc, 0, (out + err)[-1500:])
            docs = _docs(jstg)
            self.assertEqual(docs, ["Main.jstg.json"])
            self.assertIsNone(
                ghc_jvm.compile_only_output_without_main(
                    True, True, [], docs))


class DriverModuleO2WrapperLiveTest(unittest.TestCase):
    """Prefix-gated end-to-end legs over the installed wrapper lane.

    These prove the remediated shapes through the real pipeline
    (frontend, validator, compiler jar, LoaderCheck) at ``-O2``; they
    run only where ``GHC_JVM_HOME`` names a legacy-py prefix, and skip
    everywhere else -- never faked.
    """

    def test_regression_t10895_refuses_end_to_end(self):
        # Regression: the exact matrix argv for T10895 at -O2 refuses
        # with exit 1, empty stdout, and oracle-identical stderr, and
        # publishes no `dummy` artifact (before the fix: exit 0 plus a
        # jar, i.e. FAIL:UNEXPECTED_COMPILE_SUCCESS).
        home, launcher = needs_prefix(self)
        needs_jars(self)
        needs_pinned(self, "driver/should_fail/T10895.hs")
        matrix = _load("run_full_testsuite_matrix_p3o2_dm3",
                       "run_full_testsuite_matrix.py")
        golden, oracle = matrix.expected_output(
            PIN_TESTS / "driver" / "should_fail", "T10895", "stderr")
        self.assertIsNotNone(oracle)
        with tempfile.TemporaryDirectory(prefix="p3o2-dm-e2e-") as tmp:
            stage = _stage(tmp, ["driver/should_fail/T10895.hs"])
            rc, out, err = _wrapper(
                launcher, stage, "-O2", ["-v0", "-o", "dummy"],
                "T10895.hs", ["-c"])
            self.assertEqual(rc, 1, (out + err)[-1500:])
            self.assertEqual(out, "")
            # Byte-exact oracle wording (the golden carries a leading
            # blank line the matrix whitespace normalizer absorbs, so
            # the verdict-level comparison mirrors the pixel gate).
            self.assertEqual(err, "\n".join(DIAG_95379_LINES) + "\n\n")
            self.assertTrue(matrix.stderr_match(out + err, golden),
                            (out + err)[-1500:])
            self.assertFalse((stage / "dummy").exists())
            self.assertFalse((stage / "dummy.jar").exists())

    def test_positive_main_o_rename_end_to_end(self):
        # Positive (+): Main plus explicit -o stays the legal rename
        # at -O2 -- exit 0 with the named artifact.
        home, launcher = needs_prefix(self)
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-dm-rename-") as tmp:
            stage = Path(tmp)
            _write(stage / "Main.hs", MAIN_HS)
            rc, out, err = _wrapper(
                launcher, stage, "-O2", ["-o", "named"], "Main", ["-c"])
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertTrue((stage / "named").is_file())

    def test_positive_o2_o0_refusal_parity(self):
        # Positive (+): the refusal is opt-level independent -- -O2 and
        # -O0 refuse the same shape with the same diagnostic.
        home, launcher = needs_prefix(self)
        needs_jars(self)
        needs_pinned(self, "driver/should_fail/T10895.hs")
        for opt in ("-O2", "-O0"):
            with self.subTest(opt=opt):
                with tempfile.TemporaryDirectory(
                        prefix="p3o2-dm-parity-") as tmp:
                    stage = _stage(tmp, ["driver/should_fail/T10895.hs"])
                    rc, out, err = _wrapper(
                        launcher, stage, opt, ["-o", "dummy"],
                        "T10895.hs", ["-c"])
                    self.assertEqual(rc, 1, (out + err)[-1500:])
                    self.assertEqual(out, "")
                    self.assertIn("GHC-95379", err)

    def test_positive_v1_stays_ghc_identical(self):
        # Positive (+): real-corpus -v1 multimod build
        # (driver/T20030/test2, single top O.hs) -- exit 0, stdout is
        # GHC's own progress, and stderr carries no driver-authored
        # line, so the combined streams match the golden exactly.
        home, launcher = needs_prefix(self)
        needs_jars(self)
        needs_pinned(self, "driver/T20030/test2/O.hs",
                     "driver/T20030/test2/O.hs-boot")
        matrix = _load("run_full_testsuite_matrix_p3o2_dm2",
                       "run_full_testsuite_matrix.py")
        with tempfile.TemporaryDirectory(prefix="p3o2-dm-v1-") as tmp:
            stage = _stage(tmp, ["driver/T20030/test2/L.hs",
                                 "driver/T20030/test2/L.hs-boot",
                                 "driver/T20030/test2/M.hs",
                                 "driver/T20030/test2/M.hs-boot",
                                 "driver/T20030/test2/O.hs",
                                 "driver/T20030/test2/O.hs-boot"])
            rc, out, err = _wrapper(
                launcher, stage, "-O2", ["-v1"], "O.hs", ["-c"])
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertNotIn("jvm-unknown-java25-ghc:", err)
            golden, oracle = matrix.expected_output(
                PIN_TESTS / "driver" / "T20030" / "test2",
                "T20030_test2", "stderr")
            self.assertIsNotNone(oracle)
            self.assertTrue(matrix.stderr_match(out + err, golden),
                            (out + err)[-1500:])

    def test_negative_no_o_compiles_cleanly(self):
        # Negative (-): without -o there is nothing to redirect -- the
        # non-Main compile succeeds with the default artifact.
        home, launcher = needs_prefix(self)
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-dm-noo-") as tmp:
            stage = Path(tmp)
            _write(stage / "NotMain.hs", NOTMAIN_HS)
            rc, out, err = _wrapper(
                launcher, stage, "-O2", [], "NotMain", ["-c"])
            self.assertEqual(rc, 0, (out + err)[-1500:])
            self.assertTrue((stage / "NotMain.jar").is_file())

    def test_negative_nohs_main_skip(self):
        # Negative (-): -no-hs-main asks for the foreign-main link, so
        # the rule stands down and the compile proceeds (oracle parity).
        home, launcher = needs_prefix(self)
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-dm-nohs-") as tmp:
            stage = Path(tmp)
            _write(stage / "NotMain.hs", NOTMAIN_HS)
            rc, out, err = _wrapper(
                launcher, stage, "-O2", ["-o", "dummy2", "-no-hs-main"],
                "NotMain", ["-c"])
            self.assertEqual(rc, 0, (out + err)[-1500:])

    def test_negative_main_is_skip(self):
        # Negative (-): -main-is names a caller-defined entry the
        # frontend already validated, so the rule stands down and the
        # compile proceeds.
        home, launcher = needs_prefix(self)
        needs_jars(self)
        with tempfile.TemporaryDirectory(prefix="p3o2-dm-mainis-") as tmp:
            stage = Path(tmp)
            _write(stage / "Foo.hs", FOO_HS)
            rc, out, err = _wrapper(
                launcher, stage, "-O2", ["-main-is", "Nope", "-o", "dummy3"],
                "Foo", ["-c"])
            self.assertEqual(rc, 0, (out + err)[-1500:])

if __name__ == "__main__":
    unittest.main()
