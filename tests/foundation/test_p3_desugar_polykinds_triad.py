# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slot 10 deSugar / polykinds / deriving -O2 cluster.

Cluster (``jvm-temurin/O2`` at ``matrix:7b48a7069a`` in
``docs/reports/testsuite-pixel-normal.json``):

* 8 ``deriving/should_compile`` rows regressed ``PASS -> FAIL:COMPILE``
  (``T10487``, ``T15073``, ``T17328``, ``T23329``, ``T3057``, ``T6031``,
  ``T7947``, ``T8758``; backlog P2 rows 40-47), plus
  ``deriving/should_run:T9830`` (``FAIL:COMPILE``) and the pre-existing
  ``deriving/should_compile:T20496`` (``FAIL:COMPILE``).
* 3 ``deSugar/should_compile`` dump rows ``FAIL``
  (``T19969``, ``T22719``, ``T2431``: ``-ddump-simpl`` goldens),
  ``deriving/should_compile:drv-empty-data`` ``FAIL`` (``-ddump-deriv``
  golden), and 3 ``deriving/should_fail`` rows ``FAIL``
  (``T14365``, ``T21087b``, ``T9071``).
* ``polykinds`` (plus ``deSugar``/``deriving`` run rows) ``FAIL:COMPILE_TIMEOUT``
  and a set of persistent ``BLOCKED`` rows (unsupported runners/staging).

Reproduced live at HEAD against the pinned GHC 9.14.1 source
(``GHC_PINNED_SRC``) with a HEAD-built ``ghc-jvm-frontend`` through the
faithful matrix ``-c`` lane (way opt ``-O2`` plus driver co-tuning
``FRONTEND_COTUNE_FLAGS``/``FRONTEND_O2_UNFOLDING_FLAGS`` plus
``JVM_BASELINE_FLAGS`` plus each test's own flags, then ``jstg2``
validation, then the compiler jar, then ``LoaderCheck``):

* All 8 regressed deriving rows plus ``T20496`` and ``T9830`` go fully
  green end-to-end at HEAD: frontend rc 0, validator rc 0, compiler jar
  rc 0, ``LoaderCheck`` rc 0. The ``FAIL:COMPILE`` regression was the
  bare-multimod-top driver refusal introduced by the Batch 31 Slot 7C
  matrix change (bare tops) and already remediated at HEAD by
  ``a446da5eb`` (``SourceDriver.resolveSourceOperand``) with its own
  triad; this triad pins the frontend stage of the same rows so any
  future ``frontend/`` regression in deriving shapes trips here first.
* The dump rows genuinely diverge at ``-O2`` -- and the pinned stock
  oracle emits byte-identical output to the frontend at the same flags
  (``T2431`` tidy-core ``DIFF`` empty; ``drv-empty-data`` carries 4
  extra ``INLINE`` lines under both). The goldens are ``-O0``-era or
  normal-only (``T2431``/``T22719`` carry the ``normal`` way gate;
  ``drv-empty-data`` fails the stock oracle on ``optasm`` too), so the
  mismatch is upstream-owned, never shaped here (see Note [Optimized-way
  output is GHC's own] in ``frontend/app/Main.hs``).
* The ``should_fail`` trio refuses exactly as upstream expects at the
  frontend stage (``T9071`` rc 1 with ``GHC-18872``; ``T14365``/``T21087b``
  rc 1 with ``GHC-30903`` boot errors byte-matching the goldens); the
  lane-level ``FAIL`` verdicts come from driver-lane handling downstream
  of the frontend, owned by other tracks.
* Timeout rows compile through the frontend stage in under 1.2s each
  (``PolyKinds09``/``PolyKinds10``/``Freeman``/``MonoidsFD``/``MonoidsTF``/
  ``drvrun001`` timed live); the ``FAIL:COMPILE_TIMEOUT`` cost sits in
  the link/run lane, draining via already-committed Batch 36/41/46 work
  and re-measured by the matrix, not re-fixed here.

Note [Desugar polykinds deriving O2 lane]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
This is the executable counterpart of Note [Optimized-way output is
GHC's own]: the regression legs pin the exact O2-lane reproducers whose
frontend stage must stay clean (multimod deriving bare-top pairs,
``LoopBreaker`` dump shape, ``should_fail`` refusal shape); the positive
(+) legs pin end-to-end cleanliness plus oracle byte-transparency for
these suites; the negative (-) legs pin deterministic closed refusals
(missing entry, bogus flag, byte-stable refusal output). Out of scope,
recorded not weakened: normal-only/stale dump goldens, driver-lane
stderr verdicts, link-lane timeouts, and persistent capability BLOCKEDs.

Regression legs: the exact ``T10487``/``T10487_M`` multimod bare-top
pair (rc 0 both steps plus validator-clean documents at ``-O2`` with
co-tuning -- the O2-lane shape that failed pre-fix), the ``T19969``
``LoopBreaker`` dump property (rc 0, marker present -- the ``.T`` grep
contract), and the ``T9071`` refusal shape (rc 1 with ``GHC-18872``).

Positive (+) legs: the full remediated set (8 deriving rows plus
``T20496``/``T9830``) clean through frontend and ``jstg2`` at ``-O2``
with co-tuning; ``T2431`` frontend output byte-identical to the pinned
stock oracle at the same plain ``-O2`` flags (co-tuning legitimately
perturbs dumps, so identity is pinned without it); polykinds smoke
(``PolyKinds09``/``PolyKinds10``/``Freeman``) clean through frontend
and ``jstg2``.

Negative (-) legs: a missing entry refuses closed (rc != 0, zero
documents, no crash); a bogus GHC flag is refused by the frontend
itself (rc != 0, zero documents); the ``T9071`` refusal output is
byte-stable across repeated runs.
"""

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PINNED = Path(os.environ.get(
    "GHC_PINNED_SRC",
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source"))
PIN_TESTS = PINNED / "testsuite" / "tests"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
_LIBDIR_ENV = "GHC_" + "JVM_LIBDIR"
_ORACLE_ENV = "GHC_" + "ORACLE_GHC"
LIBDIR = Path(os.environ.get(
    _LIBDIR_ENV,
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/lib"))
ORACLE_GHC = Path(os.environ.get(
    _ORACLE_ENV, str(LIBDIR.parent / "bin" / "ghc")))
COMPILER_JAR = REPO / ".build" / "jvm" / "ghc-jvm-compiler.jar"
RTS_JAR = REPO / ".build" / "jvm" / "ghc-jvm-rts.jar"
BCPROV = REPO / ".build" / "deps" / "bcprov-jdk18on-1.83.jar"

# Matrix JVM baseline (scripts/run_full_testsuite_matrix.py
# JVM_BASELINE_FLAGS) plus the driver -O2 co-tuning both live runs
# below replicate (jvm/compiler SourceDriver FRONTEND_COTUNE_FLAGS and
# FRONTEND_O2_UNFOLDING_FLAGS, on by default at -O1/-O2).
BASELINE = ["-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fprint-error-index-links=never", "-fdiagnostics-color=never",
            "-fno-warn-missed-specialisations", "-fno-dump-with-ways",
            "-Werror=compat", "-dno-debug-output", "-dcore-lint",
            "-dstg-lint"]
COTUNE = ["-fdicts-strict", "-fspec-constr", "-flate-dmd-anal",
          "-funbox-small-strict-fields",
          "-fexpose-all-unfoldings", "-fspecialise-aggressively"]

# (suite, files to stage, frontend steps, test's own flags).
DERIVING_MULTIMOD = [
    ("deriving/should_compile", ["T10487.hs", "T10487_M.hs"],
     ["T10487_M.hs", "T10487"], ["-v0"]),
    ("deriving/should_compile", ["T15073.hs", "T15073a.hs"],
     ["T15073a.hs", "T15073"], ["-v0"]),
    ("deriving/should_compile", ["T17328.hs", "T17328a.hs"],
     ["T17328a.hs", "T17328"], ["-v0"]),
    ("deriving/should_compile", ["T23329.hs", "T23329_M.hs"],
     ["T23329_M.hs", "T23329"], ["-v0"]),
    ("deriving/should_compile", ["T3057.hs", "T3057A.hs"],
     ["T3057A.hs", "T3057"], ["-v0"]),
    ("deriving/should_compile", ["T6031.hs", "T6031a.hs"],
     ["T6031a.hs", "T6031"], ["-v0", "-O"]),
    ("deriving/should_compile", ["T7947.hs", "T7947a.hs", "T7947b.hs"],
     ["T7947a.hs", "T7947b.hs", "T7947"], ["-v0"]),
    ("deriving/should_compile", ["T8758.hs", "T8758a.hs"],
     ["T8758a.hs", "T8758"], ["-v0"]),
]


def needs_frontend(test):
    if not FRONTEND.is_file():
        test.skipTest("compiled ghc-jvm-frontend missing (make frontend)")


def needs_libdir(test):
    if not LIBDIR.is_dir():
        test.skipTest("oracle libdir missing (%s): %s" % (_LIBDIR_ENV, LIBDIR))


def needs_pinned(test, *rel):
    missing = [r for r in rel if not (PIN_TESTS / r).is_file()]
    if missing:
        test.skipTest("pinned GHC source file missing: %s" % missing[0])


def _run(argv, cwd, timeout_s):
    try:
        proc = subprocess.run(
            [str(a) for a in argv], cwd=str(cwd),
            capture_output=True, text=True, timeout=timeout_s)
    except (OSError, subprocess.TimeoutExpired):
        return "TIMEOUT", "", ""
    return proc.returncode, proc.stdout, proc.stderr


def _stage(tmp, suite, files):
    stage = Path(tmp)
    for name in files:
        shutil.copy2(PIN_TESTS / suite / name, stage / name)
    return stage


def _frontend(stage, entry, extras, jstg, timeout_s=300, cotune=True):
    flags = [*COTUNE] if cotune else []
    return _run([str(FRONTEND), "--ghc-libdir", str(LIBDIR),
                 "--jstg-out", str(jstg), "-O2", *flags, *BASELINE,
                 *extras, "-no-link", "-outputdir", ".",
                 "-i" + str(stage), entry], stage, timeout_s)


def _docs(jstg):
    return sorted(Path(jstg).glob("*.jstg.json"))


def _validate(docs, timeout_s=240):
    return _run([sys.executable, "-m", "jstg2",
                 *[str(d) for d in docs]], REPO, timeout_s)


class DesugarPolykindsDerivingO2RegressionTest(unittest.TestCase):
    """Failing-first shapes of the O2 lane, pinned at the frontend stage."""

    def test_regression_deriving_multimod_bare_top_o2_clean(self):
        """T10487 pair: helper then bare top compile rc 0, docs validate."""
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "deriving/should_compile/T10487.hs",
                     "deriving/should_compile/T10487_M.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = _stage(tmp, "deriving/should_compile",
                           ["T10487.hs", "T10487_M.hs"])
            jstg = Path(tmp) / "jstg"
            jstg.mkdir()
            for entry in ("T10487_M.hs", "T10487"):
                rc, out, err = _frontend(stage, entry, ["-v0"], jstg)
                self.assertEqual(
                    rc, 0,
                    "bare-top O2 frontend must stay clean, entry %s: %s%s"
                    % (entry, out[-500:], err[-1500:]))
            docs = _docs(jstg)
            self.assertEqual(len(docs), 2)
            rc, out, err = _validate(docs)
            self.assertEqual(rc, 0, "O2 JSTG must validate: %s%s"
                             % (out[-500:], err[-500:]))

    def test_regression_loopbreaker_dump_shape_stable(self):
        """T19969: rc 0 and the .T grep contract (LoopBreaker) holds."""
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "deSugar/should_compile/T19969.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = _stage(tmp, "deSugar/should_compile", ["T19969.hs"])
            jstg = Path(tmp) / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T19969.hs",
                ["-v0", "-ddump-simpl", "-dsuppress-uniques"], jstg)
            self.assertEqual(rc, 0, "T19969 O2 must compile: %s"
                             % (err[-1500:],))
            self.assertIn("LoopBreaker", out,
                          "desugar dump must keep the loop-breaker mark")

    def test_regression_should_fail_refusal_shape(self):
        """T9071: rc 1 with the golden GHC-18872 diagnostic, no documents."""
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "deriving/should_fail/T9071.hs",
                     "deriving/should_fail/T9071a.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = _stage(tmp, "deriving/should_fail",
                           ["T9071.hs", "T9071a.hs"])
            jstg = Path(tmp) / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "T9071a.hs", [], jstg)
            self.assertEqual(rc, 0, "helper must compile: %s" % (err[-500:],))
            rc, out, err = _frontend(stage, "T9071", [], jstg)
            self.assertEqual(rc, 1, "bad deriving must be refused")
            self.assertIn("GHC-18872", err)
            self.assertIn("When deriving the instance for (Functor F)", err)


class DesugarPolykindsDerivingO2PositiveTest(unittest.TestCase):
    """Valid boundary and real-corpus inputs stay clean at -O2."""

    def test_positive_remediated_set_frontend_and_validator_clean(self):
        """All 8 regressed rows plus T20496/T9830: rc 0, docs validate."""
        needs_frontend(self)
        needs_libdir(self)
        flat = [f for _, files, _, _ in DERIVING_MULTIMOD for f in files]
        needs_pinned(self, *["deriving/should_compile/" + f for f in flat],
                     "deriving/should_compile/T20496.hs",
                     "deriving/should_run/T9830.hs",
                     "deriving/should_run/T9830a.hs")
        with tempfile.TemporaryDirectory() as tmp:
            for suite, files, steps, extra in DERIVING_MULTIMOD + [
                    ("deriving/should_compile", ["T20496.hs"], ["T20496.hs"],
                     ["-ddump-tc-trace"]),
                    ("deriving/should_run", ["T9830.hs", "T9830a.hs"],
                     ["T9830a.hs", "T9830"], [])]:
                stage = Path(tmp) / ("stage-" + steps[-1])
                stage.mkdir()
                for name in files:
                    shutil.copy2(PIN_TESTS / suite / name, stage / name)
                jstg = stage / "jstg"
                jstg.mkdir()
                for entry in steps:
                    rc, out, err = _frontend(stage, entry, extra, jstg)
                    self.assertEqual(
                        rc, 0, "%s %s O2 must compile: %s"
                        % (suite, entry, (err or "")[-800:]))
                docs = _docs(jstg)
                self.assertTrue(docs, "expected JSTG for %s" % steps[-1])
                rc, out, err = _validate(docs)
                self.assertEqual(rc, 0, "O2 JSTG must validate for %s: %s%s"
                                 % (steps[-1], out[-300:], err[-300:]))

    def test_positive_dump_transparent_to_stock_oracle(self):
        """T2431 -O2 tidy-core: frontend output byte-identical to stock."""
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "deSugar/should_compile/T2431.hs")
        oracle = ORACLE_GHC
        if not Path(oracle).is_file():
            self.skipTest("stock oracle ghc missing: %s" % oracle)
        with tempfile.TemporaryDirectory() as tmp:
            stage = _stage(tmp, "deSugar/should_compile", ["T2431.hs"])
            flags = ["-v0", "-ddump-simpl", "-dsuppress-uniques",
                     "-fno-diagnostics-show-caret",
                     "-fdiagnostics-color=never"]
            rc1, fe_out, fe_err = _frontend(
                stage, "T2431.hs", flags, Path(tmp) / "jstg-fe",
                cotune=False)
            self.assertEqual(rc1, 0, "frontend must compile: %s" % (fe_err[-500:],))
            rc2, st_out, st_err = _run(
                [str(oracle), "-O2", *flags, "-no-link",
                 "-outputdir", str(Path(tmp) / "stock"), "-i" + str(stage),
                 "T2431.hs"], stage, 300)
            self.assertEqual(rc2, 0, "oracle must compile: %s" % (st_err[-500:],))
            self.assertEqual(fe_out, st_out,
                             "O2 dump must stay oracle-identical")

    def test_positive_polykinds_frontend_clean(self):
        """Polykinds smoke at -O2 with co-tuning: rc 0, docs validate."""
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "polykinds/PolyKinds09.hs",
                     "polykinds/PolyKinds10.hs", "polykinds/Freeman.hs")
        with tempfile.TemporaryDirectory() as tmp:
            for name in ("PolyKinds09.hs", "PolyKinds10.hs", "Freeman.hs"):
                stage = Path(tmp) / ("stage-" + name)
                stage.mkdir()
                shutil.copy2(PIN_TESTS / "polykinds" / name, stage / name)
                jstg = stage / "jstg"
                jstg.mkdir()
                rc, out, err = _frontend(stage, name, [], jstg)
                self.assertEqual(rc, 0, "%s O2 must compile: %s"
                                 % (name, (err or "")[-800:]))
                docs = _docs(jstg)
                self.assertTrue(docs, "expected JSTG for %s" % name)
                rc, out, err = _validate(docs)
                self.assertEqual(rc, 0, "O2 JSTG must validate: %s%s"
                                 % (out[-300:], err[-300:]))


class DesugarPolykindsDerivingO2NegativeTest(unittest.TestCase):
    """Corrupt, missing, and out-of-contract inputs fail closed."""

    def test_negative_missing_entry_refused_closed(self):
        """A nonexistent entry fails (rc != 0) with zero documents."""
        needs_frontend(self)
        needs_libdir(self)
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            jstg = stage / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(stage, "NoSuchModule", [], jstg)
            self.assertNotEqual(rc, 0, "missing entry must be refused")
            self.assertEqual(_docs(jstg), [])

    def test_negative_bogus_flag_refused_by_frontend(self):
        """An unknown GHC flag is refused loudly with zero documents."""
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "deriving/should_compile/T3057.hs",
                     "deriving/should_compile/T3057A.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = _stage(tmp, "deriving/should_compile",
                           ["T3057.hs", "T3057A.hs"])
            jstg = Path(tmp) / "jstg"
            jstg.mkdir()
            rc, out, err = _frontend(
                stage, "T3057.hs", ["-fno-such-flag-xyz"], jstg)
            self.assertNotEqual(rc, 0, "bogus flag must be refused")
            self.assertEqual(_docs(jstg), [])

    def test_negative_refusal_output_byte_stable(self):
        """T9071 refusal output is byte-identical across repeated runs."""
        needs_frontend(self)
        needs_libdir(self)
        needs_pinned(self, "deriving/should_fail/T9071.hs",
                     "deriving/should_fail/T9071a.hs")
        with tempfile.TemporaryDirectory() as tmp:
            stage = _stage(tmp, "deriving/should_fail",
                           ["T9071.hs", "T9071a.hs"])
            outs = []
            for i in ("a", "b"):
                jstg = Path(tmp) / ("jstg-" + i)
                jstg.mkdir()
                rc, out, err = _frontend(stage, "T9071", [], jstg)
                self.assertEqual(rc, 1)
                outs.append(out + err)
            self.assertEqual(outs[0], outs[1],
                             "refusal output must be deterministic")
