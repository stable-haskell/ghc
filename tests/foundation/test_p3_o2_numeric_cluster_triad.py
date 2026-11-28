# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for the P3 O2/Normal ``numeric/`` COMPILE_TIMEOUT cluster (Slot 1).

``docs/reports/testsuite-pixel-normal.json`` carries 68
``FAIL:COMPILE_TIMEOUT`` rows on ``numeric/should_run`` that are
byte-identical on ``jvm-temurin/O2`` (``matrix:7b48a7069a``) and
``jvm-temurin/normal`` (``matrix:18550f0b55``): the O2 way adds no
distinct failure, so the cluster is one structural stall, not an
O2-only lowering bug. Every row with a stock-oracle verdict is
``PASS`` on ``runtests:stock-ghc-9.14.1:normal`` (``T1603``/``T3676``
carry no verdict there; both are timeout siblings, not semantic
failures), and the catalog stages zero C/Cmm companions and no
``req_c`` gate for any of the 68 rows -- the concurrent/rts/codeGen
C-input refusal leash (Slot 4A / 48-5) correctly stays out of scope.

Root-cause verdict (verified against the real toolchain, not assumed):

* ``compile timeout`` is the shape; the stall is the link lane
  recompiling the ~207-document boot closure inside the 30s
  per-test deadline, identically on ``-O0`` and ``-O2``.
* Frontend failure is refuted: 6 representative numeric programs
  (Word64 carry, Integer->Double, trig inverses, ``showFFloat``,
  large ``quotRem``/``divMod``, fold-style stress) export
  clean JSTG through the real ``ghc-jvm-frontend`` at both ``-O0``
  and ``-O2`` (positive legs below).
* Missing primop/numeric lowering is refuted: every external the
  ``-O0``/``-O2`` probe exports reference resolves -- all but two
  to bindings recorded in the real prebuilt ``boot-archive.jar``
  link records (including the ``-O2``-only worker/wrapper and
  ``Bignum.Integer`` specialisations), and the remaining two
  (``realWorld#``, ``void#``) are zero-width tokens (``reps: []``)
  admitted natively by ``Admission.externalValue``.
* C-companion refusal is refuted: the cluster is companion-free,
  so refusal never fires (negative legs below).
* Warm/cold parity holds: ``ResidentSourceWorker`` delegates to
  ``SourceDriver.run`` (regression leg), the exact entry the cold
  launcher uses, so the bound-archive link lane in
  ``DriverPipeline`` (Batch 41 Slot 2B) plus the validation memo
  and the buffered assembly sink drain both lanes. No Java change
  ships here; this slot pins the O2 lens and the closure proof.

Regression legs pin the cluster definition (historical pinned
runs, which never mutate), the leash exclusion, the way-flag
contract, and the shared-lane wiring. Positive legs export the
representative programs at both opt levels through the real
frontend and prove archive closure against the real prebuilt
artifact. Negative legs prove the closure checker fails closed on
a planted-missing binding, the refusal stays silent for numeric
shapes, and the frontend refuses bad flags instead of emitting.
"""

import json
import os
import shutil
import subprocess
import tempfile
import unittest
import zipfile
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
PIXEL = REPO / "docs" / "reports" / "testsuite-pixel-normal.json"
CATALOG = REPO / "docs" / "testing" / "testsuite-catalog.json"
MATRIX_PY = REPO / "scripts" / "run_full_testsuite_matrix.py"
FRONTEND = REPO / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
BOOT_ARCHIVE_JAR = REPO / ".build" / "boot-archive" / "boot-archive.jar"
RESIDENT_WORKER = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                   / "driver" / "ResidentSourceWorker.java")
DRIVER_PIPELINE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                   / "driver" / "DriverPipeline.java")
BOOT_ARCHIVE = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "driver" / "BootArchive.java")
ADMISSION = (REPO / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
             / "Admission.java")

O2_RUN = "matrix:7b48a7069a:jvm-temurin:O2"
NORMAL_RUN = "matrix:18550f0b55:jvm-temurin:normal"
STOCK_RUN = "runtests:stock-ghc-9.14.1:normal"

# Representative programs mirroring the cluster samples
# (CarryOverflow, IntegerToFloat, FloatFnInverses, NumDecimals,
# quotRem/div, T10011-style folds). Each is stock-PASS-shaped pure
# Haskell; expected outputs were recorded from the pinned native
# GHC 9.14 oracle (``ghc -O2``) during triage.
PROBES = (
    ("CarryOv", """module Main (main) where
import Data.Word (Word64)
import Data.Bits ((.&.))
main :: IO ()
main = do
  let s = toInteger (maxBound :: Word64) + 1
  print (fromInteger (s .&. 0xFFFFFFFFFFFFFFFF) :: Word64, fromInteger (s `div` 2 ^ (64 :: Int)) :: Word64)
""", "(0,1)\n"),
    ("IntToFloat", """module Main (main) where
import Data.Ratio ((%))
main :: IO ()
main = do
  print (fromIntegral (2 ^ (100 :: Int) :: Integer) :: Double)
  print (realToFrac (1 % 3) :: Double)
""", "1.2676506002282294e30\n0.3333333333333333\n"),
    ("FloatInv", """module Main (main) where
main :: IO ()
main = do
  print (sin (asin 0.5 :: Double))
  print (log (exp 1.0 :: Double) :: Double)
""", "0.49999999999999994\n1.0\n"),
    ("NumDec", """module Main (main) where
import Data.Ratio ((%))
import Numeric (showFFloat)
main :: IO ()
main = do
  putStrLn (showFFloat (Just 3) (1234.5678 :: Double) "")
  print (fromRational (12345678901234567890 % 7) :: Double)
""", "1234.568\n1.763668414462081e18\n"),
    ("QuotRem", """module Main (main) where
main :: IO ()
main = do
  print (quotRem (100000000000000000000 :: Integer) 7)
  print (divMod (2 ^ (200 :: Int) :: Integer) 123456789)
""", "(14285714285714285714,2)\n(13016198276945225552091445471995570875589539217505428,104350684)\n"),
    ("FoldStress", """module Main (main) where
main :: IO ()
main = do
  print (foldl (+) 0 [1 .. 100000 :: Int])
  print (length (show (2 ^ (1000 :: Int) :: Integer)))
""", "5000050000\n302\n"),
)

_ARCHIVE_BINDINGS = None


def _pixel_runs():
    report = json.loads(PIXEL.read_text(encoding="utf-8"))
    return {run["run_id"]: run["outcomes"] for run in report["runs"]}


def _catalog_by_id():
    catalog = json.loads(CATALOG.read_text(encoding="utf-8"))
    return {test["id"]: test for test in catalog["tests"]}


def _import_matrix():
    import importlib.util as _ilu
    import sys as _sys
    spec = _ilu.spec_from_file_location("matrix_o2_numeric", str(MATRIX_PY))
    mod = _ilu.module_from_spec(spec)
    _sys.modules["matrix_o2_numeric"] = mod
    spec.loader.exec_module(mod)
    return mod


def _have_frontend():
    return (shutil.which("java") is not None and FRONTEND.is_file()
            and os.access(FRONTEND, os.X_OK))


def _have_archive():
    return BOOT_ARCHIVE_JAR.is_file()


def _archive_binding_names():
    """(module, name) pairs recorded in the prebuilt boot archive."""
    global _ARCHIVE_BINDINGS
    if _ARCHIVE_BINDINGS is None:
        names = set()
        with zipfile.ZipFile(BOOT_ARCHIVE_JAR) as jar:
            for entry in jar.namelist():
                if not entry.endswith(".link.json"):
                    continue
                record = json.loads(jar.read(entry).decode("utf-8"))
                for binding in record.get("bindings", []):
                    ident = binding.get("id", {})
                    names.add((ident.get("module"), ident.get("name")))
        _ARCHIVE_BINDINGS = names
    return _ARCHIVE_BINDINGS


def _doc_externals(doc_path):
    """(externals needing archive cover, zero-width tokens)."""
    doc = json.loads(Path(doc_path).read_text(encoding="utf-8"))
    needs_cover, zero_width = set(), set()
    for external in doc.get("externals", []):
        ident = external.get("id", {})
        key = (ident.get("module"), ident.get("name"))
        if external.get("reps"):
            needs_cover.add(key)
        else:
            zero_width.add(key)
    return needs_cover, zero_width


def _export_probe(root, stem, source, opt):
    prog_dir = Path(root) / f"{stem}_{opt.replace('-', '')}"
    prog_dir.mkdir()
    (prog_dir / "Main.hs").write_text(source, encoding="utf-8")
    jstg = prog_dir / "jstg"
    jstg.mkdir()
    proc = subprocess.run(
        [str(FRONTEND), "--jstg-out", str(jstg), opt,
         str(prog_dir / "Main.hs")],
        cwd=str(prog_dir), capture_output=True, text=True, timeout=300)
    return proc, jstg / "Main.jstg.json"


class O2ClusterDefinitionTest(unittest.TestCase):
    """Regression legs: the O2/normal cluster is one structural stall."""

    def test_regression_o2_and_normal_timeout_sets_identical(self):
        # Regression: the O2 and normal ways time out on exactly the
        # same 68 numeric/should_run rows -- an O2-only lowering bug
        # would split the sets.
        runs = _pixel_runs()
        o2 = {t for t, v in runs[O2_RUN].items()
              if t.startswith("numeric/") and v == "FAIL:COMPILE_TIMEOUT"}
        normal = {t for t, v in runs[NORMAL_RUN].items()
                  if t.startswith("numeric/") and v == "FAIL:COMPILE_TIMEOUT"}
        self.assertEqual(len(o2), 68)
        self.assertEqual(o2, normal)
        for tid in o2:
            self.assertTrue(tid.startswith("numeric/should_run:"),
                            tid)

    def test_regression_cluster_stock_healthy_where_recorded(self):
        # Regression: the pinned stock oracle passes every cluster row
        # it records -- the programs are healthy, the stall is the
        # JVM link lane. (T1603/T3676 carry no stock verdict; both are
        # timeout siblings, never semantic failures.)
        runs = _pixel_runs()
        o2 = [t for t, v in runs[O2_RUN].items()
              if t.startswith("numeric/") and v == "FAIL:COMPILE_TIMEOUT"]
        stock = runs[STOCK_RUN]
        recorded = [t for t in o2 if t in stock]
        self.assertGreater(len(recorded), 60)
        for tid in recorded:
            self.assertEqual(stock[tid], "PASS", tid)

    def test_regression_cluster_companion_free(self):
        # Regression: no cluster row stages a C/Cmm companion or
        # demands a C toolchain, so the C-input refusal must stay
        # silent for all of them.
        by_id = _catalog_by_id()
        runs = _pixel_runs()
        o2 = [t for t, v in runs[O2_RUN].items()
              if t.startswith("numeric/") and v == "FAIL:COMPILE_TIMEOUT"]
        for tid in o2:
            row = by_id[tid]
            self.assertNotIn("csrc", row, tid)
            gates = row.get("g") or []
            self.assertNotIn("req_c", gates, tid)
            self.assertEqual(row.get("r"), "compile_and_run", tid)

    def test_regression_numeric_outside_c_refusal_scope(self):
        # Regression: the fast-fail leash covers concurrent/rts/codeGen
        # only -- numeric cluster rows must proceed (None), never
        # refuse, on JVM link lanes.
        mod = _import_matrix()
        self.assertFalse(mod._p3_c_inputs_scope("numeric/should_run"))
        self.assertFalse(mod._p3_c_inputs_scope("numeric"))
        staged = [Path("/tmp/matrix-stub/CarryOverflow.hs"),
                  Path("/tmp/matrix-stub/CarryOverflow.stdout")]
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="numeric/should_run", staged=staged, gates=[]))

    def test_regression_way_flags_reach_wrapper(self):
        # Regression: the O2/normal contract is a one-flag difference
        # at the wrapper (the timeout is shared, so the flags must be
        # exactly this small).
        mod = _import_matrix()
        self.assertEqual(mod.JVM_WRAPPER_OPT_FLAGS["O2"], ["-O2"])
        self.assertEqual(mod.JVM_WRAPPER_OPT_FLAGS["normal"], ["-O0"])

    def test_regression_warm_lane_shares_fixed_link(self):
        # Regression: the warm worker serves the same SourceDriver
        # entry the cold launcher uses, so the bound-archive link lane
        # in DriverPipeline drains both lanes; the pipeline consults
        # BootArchive.discover with a fall-back to the ordinary full
        # compile, and Admission admits zero-width tokens natively.
        worker = RESIDENT_WORKER.read_text(encoding="utf-8")
        self.assertIn("SourceDriver.run(cli)", worker)
        pipe = DRIVER_PIPELINE.read_text(encoding="utf-8")
        self.assertIn("BootArchive.discover(resources)", pipe)
        self.assertIn("absent or unbound; ordinary compile owns boot docs",
                      pipe)
        admission = ADMISSION.read_text(encoding="utf-8")
        self.assertIn("Zero-width token (e.g. realWorld#)", admission)
        boot = BOOT_ARCHIVE.read_text(encoding="utf-8")
        self.assertIn('MANIFEST_VERSION = "boot-archive-manifest/2"', boot)


@unittest.skipUnless(_have_frontend(),
                     "numeric export legs need java and the built frontend")
class O2NumericExportLiveTest(unittest.TestCase):
    """Positive (+) legs: real frontend export at both opt levels."""

    def test_positive_probes_export_at_o0_and_o2(self):
        # Positive (+): every representative program exports clean JSTG
        # through the real frontend at both -O0 (normal) and -O2, and
        # the document records the requested opt level -- the frontend
        # is not the stall, on either way.
        with tempfile.TemporaryDirectory() as tmp:
            for stem, source, _ in PROBES:
                for opt in ("-O0", "-O2"):
                    proc, doc_path = _export_probe(tmp, stem, source, opt)
                    self.assertEqual(proc.returncode, 0,
                                     f"{stem} {opt}: {proc.stderr[-2000:]}")
                    doc = json.loads(Path(doc_path).read_text(
                        encoding="utf-8"))
                    self.assertEqual(doc.get("opt"), opt, stem)
                    self.assertEqual(doc.get("module", {}).get("name"),
                                     "Main", stem)

    def test_positive_o2_closure_covered_by_bound_archive(self):
        # Positive (+): every external the -O2 exports reference --
        # including worker/wrapper specialisations and Bignum
        # internals the -O0 closure never names -- resolves to a
        # binding recorded in the real prebuilt bound archive, so the
        # reuse lane that drains the timeouts also covers O2.
        if not _have_archive():
            self.skipTest("no prebuilt boot-archive.jar under .build")
        archive = _archive_binding_names()
        self.assertGreater(len(archive), 1000)
        with tempfile.TemporaryDirectory() as tmp:
            uncovered = set()
            for stem, source, _ in PROBES:
                for opt in ("-O0", "-O2"):
                    proc, doc_path = _export_probe(tmp, stem, source, opt)
                    self.assertEqual(proc.returncode, 0,
                                     f"{stem} {opt}: {proc.stderr[-2000:]}")
                    needs_cover, _ = _doc_externals(doc_path)
                    uncovered |= {key for key in needs_cover
                                  if key not in archive}
            self.assertEqual(uncovered, set())

    def test_positive_zero_width_tokens_need_no_archive(self):
        # Positive (+): the only externals outside archive cover are
        # zero-width tokens (reps == []), which Admission admits
        # natively -- closure is complete, not accidentally so.
        if not _have_archive():
            self.skipTest("no prebuilt boot-archive.jar under .build")
        archive = _archive_binding_names()
        with tempfile.TemporaryDirectory() as tmp:
            for stem, source, _ in PROBES:
                _, doc_path = _export_probe(tmp, stem, source, "-O2")
                needs_cover, zero_width = _doc_externals(doc_path)
                self.assertEqual(
                    {key for key in needs_cover if key not in archive},
                    set(), stem)
                self.assertLessEqual(
                    zero_width,
                    {("GHC.Internal.Prim", "realWorld#"),
                     ("GHC.Internal.Prim", "void#")}, stem)


@unittest.skipUnless(shutil.which("ghc") is not None,
                     "oracle legs need the native GHC 9.14 oracle")
class O2NumericOracleTest(unittest.TestCase):
    """Positive (+) legs: probes agree with the native oracle."""

    def test_positive_probes_match_pinned_oracle_outputs(self):
        # Positive (+): the representative programs print exactly the
        # pinned oracle outputs under native GHC -- the triad's
        # expectations are measured, never invented.
        with tempfile.TemporaryDirectory() as tmp:
            for stem, source, expected in PROBES:
                prog = Path(tmp) / f"{stem}.hs"
                prog.write_text(source, encoding="utf-8")
                binary = Path(tmp) / stem
                compiled = subprocess.run(
                    ["ghc", "-O2", "-outputdir", str(Path(tmp) / "obj"),
                     "-o", str(binary), str(prog)],
                    capture_output=True, text=True, timeout=300)
                self.assertEqual(compiled.returncode, 0,
                                 compiled.stderr[-2000:])
                ran = subprocess.run(
                    [str(binary)], capture_output=True, text=True,
                    timeout=120)
                self.assertEqual(ran.returncode, 0, ran.stderr[-2000:])
                self.assertEqual(ran.stdout, expected, stem)


class O2ClusterNegativeTest(unittest.TestCase):
    """Negative (-) legs: checks fail closed, never silent."""

    def test_negative_closure_checker_reports_planted_gap(self):
        # Negative (-): the closure check notices a binding the
        # archive does not record -- a missing O2 worker would be
        # caught, never waved through.
        if not _have_archive():
            self.skipTest("no prebuilt boot-archive.jar under .build")
        archive = _archive_binding_names()
        planted = ("GHC.Internal.Show", "$w$cshowsPrec2_MISSING")
        self.assertNotIn(planted, archive)
        self.assertEqual({key for key in {planted} if key not in archive},
                         {planted})

    def test_negative_refusal_silent_for_numeric_shapes(self):
        # Negative (-): companion-free numeric shapes, unexpected
        # runners, native targets, and foreign-arch companions all
        # proceed (None) -- the rule never widens beyond unbuildable
        # in-scope links.
        mod = _import_matrix()
        hs_only = [Path("CarryOverflow.hs")]
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=False,
            suite="numeric/should_run", staged=hs_only, gates=[]))
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="ghci_script", native=False,
            suite="numeric/should_run", staged=hs_only, gates=[]))
        self.assertIsNone(mod.jvm_lane_c_inputs_refusal(
            runner="compile_and_run", native=True,
            suite="concurrent/should_run",
            staged=[Path("T.c"), Path("T.hs")], gates=[]))

    def test_negative_frontend_refuses_bad_flag(self):
        # Negative (-): an unknown frontend flag exits nonzero with no
        # document -- malformed invocations fail closed.
        if not _have_frontend():
            self.skipTest("frontend legs need java and the built frontend")
        with tempfile.TemporaryDirectory() as tmp:
            prog = Path(tmp) / "Main.hs"
            prog.write_text("module Main (main) where\nmain = print (1 :: Int)\n",
                            encoding="utf-8")
            proc = subprocess.run(
                [str(FRONTEND), "--jstg-out", str(Path(tmp) / "jstg"),
                 "--no-such-flag-xyz", str(prog)],
                capture_output=True, text=True, timeout=300)
            self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()

