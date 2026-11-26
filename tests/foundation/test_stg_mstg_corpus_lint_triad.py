# SPDX-License-Identifier: Apache-2.0
"""Real-corpus differential STG->MSTG seam linter (WO-B9-STG-MSTG-PARITY).

Drives a diverse multi-module corpus of real ``.hs`` files (boot-style
typeclasses, GADTs, ``BangPatterns``, ``UnboxedTuples``, CAFs, recursive
groups, ``Foreign`` import/export decls, multi-module imports) through:

* pinned GHC 9.14 with ``-dcore-lint -dstg-lint`` (GHC-side invariants), then
* ``ghc-stg-to-mstg`` with ``--verify-commute`` (direct in-memory lowering
  equals the JSON ``exportModule`` bridge) and ``-dmstg-lint`` (MSTG
  invariants before and after every ``MstgOpt`` pass via ``--opt-mstg``).

Layout follows the INV-QUAL-007 ``+`` / ``-`` / regression triad:

* regression pins: the verified Export<->StgToMstg identity agreement
  (internal top-level binders carry unit+module+ord on both paths) that a
  whole-corpus commute run confirmed on real GHC 9.14 STG;
* positives (``+``): every corpus module is GHC-lint-clean and
  commute+lint+opt clean end to end;
* negatives (``-``): driver usage errors and missing inputs fail closed
  instead of emitting artifacts.

No defect was found on this corpus: the first full run was green, so the
regression class pins verified-clean behavior rather than a fixed bug.
If a future run fails, the failing case is the reproducer.

Environment:

* ``PINNED_GHC`` overrides the pinned compiler (default: the Makefile
  ``PINNED_GHC`` path).
* ``STG_TO_MSTG_DRIVER`` points at a built ``ghc-stg-to-mstg`` binary
  (``make check-stg-to-mstg`` builds ``.build/native-cli/bin/stg-to-mstg``).
  Driver legs SKIP when no binary is found; the GHC-lint and static-pin
  legs always run.
"""

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]

DEFAULT_GHC = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
    "ghc-jvm-native-oracle-9.14/bin/ghc"
)

FIXTURES = {
    "W29Bang.hs": (
        "{-# LANGUAGE BangPatterns #-}\n"
        "module W29Bang (strictSum, bangPair) where\n"
        "strictSum :: [Int] -> Int\n"
        "strictSum = go 0\n"
        "  where\n"
        "    go :: Int -> [Int] -> Int\n"
        "    go !acc [] = acc\n"
        "    go !acc (x:xs) = go (acc + x) xs\n"
        "bangPair :: Int -> Int -> (Int, Int)\n"
        "bangPair !a !b = (a + 1, b + 2)\n"
    ),
    "W29Caf.hs": (
        "module W29Caf (cafList, cafSum, useCafs) where\n"
        "cafList :: [Int]\n"
        "cafList = [1 .. 10]\n"
        "cafSum :: Int\n"
        "cafSum = sum cafList\n"
        "useCafs :: IO ()\n"
        "useCafs = print (cafSum, length cafList)\n"
    ),
    "W29Class.hs": (
        "{-# LANGUAGE FlexibleInstances #-}\n"
        "{-# LANGUAGE MultiParamTypeClasses #-}\n"
        "module W29Class (Box(..), unboxSum, combine) where\n"
        "class Box a where\n"
        "  pack :: a -> [a]\n"
        "  unpack :: [a] -> a\n"
        "instance Box Int where\n"
        "  pack x = [x]\n"
        "  unpack (x:_) = x\n"
        "  unpack [] = 0\n"
        "unboxSum :: (Box a) => [a] -> a\n"
        "unboxSum = unpack\n"
        "combine :: (Box a) => a -> a -> [a]\n"
        "combine x y = pack x ++ pack y\n"
    ),
    "W29GadtUbx.hs": (
        "{-# LANGUAGE GADTs #-}\n"
        "{-# LANGUAGE MagicHash #-}\n"
        "{-# LANGUAGE UnboxedTuples #-}\n"
        "module W29GadtUbx (eval, qr) where\n"
        "import GHC.Exts (Int(..), quotRemInt#)\n"
        "data Expr where\n"
        "  Lit :: Int -> Expr\n"
        "  Add :: Expr -> Expr -> Expr\n"
        "eval :: Expr -> Int\n"
        "eval (Lit n) = n\n"
        "eval (Add a b) = eval a + eval b\n"
        "qr :: Int -> (# Int, Int #)\n"
        "qr (I# xi) = case quotRemInt# xi 7# of\n"
        "  (# q, r #) -> (# I# q, I# r #)\n"
    ),
    "W29Rec.hs": (
        "module W29Rec (evenN, oddN, main) where\n"
        "evenN :: Int -> Bool\n"
        "evenN 0 = True\n"
        "evenN n = oddN (n - 1)\n"
        "oddN :: Int -> Bool\n"
        "oddN 0 = False\n"
        "oddN n = evenN (n - 1)\n"
        "main :: IO ()\n"
        "main = print (evenN 42, oddN 42)\n"
    ),
    "W29Foreign.hs": (
        "{-# LANGUAGE ForeignFunctionInterface #-}\n"
        "module W29Foreign (c_add2_local, hsAdd, main) where\n"
        "import Foreign.C.Types (CInt(..))\n"
        "foreign import ccall unsafe \"static add_two_ints\""
        " c_add2 :: CInt -> CInt -> IO CInt\n"
        "foreign export ccall hsAdd :: CInt -> CInt -> IO CInt\n"
        "hsAdd :: CInt -> CInt -> IO CInt\n"
        "hsAdd (CInt a) (CInt b) = return (CInt (a + b))\n"
        "c_add2_local :: Int -> Int -> IO Int\n"
        "c_add2_local x y = do\n"
        "  CInt r <- c_add2 (fromIntegral x) (fromIntegral y)\n"
        "  return (fromIntegral r)\n"
        "main :: IO ()\n"
        "main = print =<< c_add2_local 20 22\n"
    ),
    "W29Lib.hs": (
        "module W29Lib (libVal, libGreet) where\n"
        "libVal :: Int\n"
        "libVal = 40\n"
        "libGreet :: String -> String\n"
        "libGreet who = \"hello \" ++ who\n"
    ),
    "W29Main.hs": (
        "module W29Main (main) where\n"
        "import W29Lib (libVal, libGreet)\n"
        "import W29Bang (strictSum)\n"
        "main :: IO ()\n"
        "main = do\n"
        "  print (strictSum [1 .. 10] + libVal)\n"
        "  putStrLn (libGreet \"mstg\")\n"
    ),
}

# (entry sources, expected MSTG modules) per driver run.
RUNS = [
    (["W29Bang.hs", "W29Caf.hs", "W29Class.hs", "W29GadtUbx.hs",
      "W29Rec.hs"],
     ["W29Bang", "W29Caf", "W29Class", "W29GadtUbx", "W29Rec"]),
    (["W29Main.hs", "W29Lib.hs", "W29Bang.hs"],
     ["W29Bang", "W29Lib", "W29Main"]),
    (["W29Foreign.hs"], ["W29Foreign"]),
]


def pinned_ghc():
    cand = os.environ.get("PINNED_GHC", DEFAULT_GHC)
    if Path(cand).is_file():
        return cand
    return None


def find_driver():
    cand = os.environ.get("STG_TO_MSTG_DRIVER")
    if cand and Path(cand).is_file():
        return cand
    build_root = os.environ.get("BUILD_ROOT", str(REPO / ".build"))
    cand = Path(build_root) / "native-cli" / "bin" / "stg-to-mstg"
    if cand.is_file():
        return str(cand)
    return None


def ghc_libdir(ghc):
    proc = subprocess.run(
        [ghc, "--print-libdir"], capture_output=True, text=True, timeout=60
    )
    if proc.returncode != 0:
        raise AssertionError("ghc --print-libdir failed: " + proc.stderr[-500:])
    return proc.stdout.strip()


class RegressionIdentityAgreementTest(unittest.TestCase):
    """Pin the verified Export<->StgToMstg identity agreement.

    A whole-corpus ``--verify-commute`` run on real GHC 9.14 STG confirmed
    the direct lowering agrees with the JSON bridge, including internal
    (non-exported) top-level binders: both paths emit unit+module+ord for
    them, which is also what ``MstgLint`` requires of every top-level
    binder. Either side regressing to unit/module-less top-level idents
    breaks commute and lint together.
    """

    def _read(self, rel):
        return (REPO / rel).read_text(encoding="utf-8")

    def test_export_internal_top_level_carries_unit_module_ord(self):
        src = self._read("frontend/src/GhcJvm/Frontend/Export.hs")
        internal = src[src.index("if isExternalName n"):]
        self.assertIn('"unit", JStr unit', internal)
        self.assertIn('"module", JStr modName', internal)
        self.assertIn('"ord", JNum k', internal)

    def test_direct_internal_top_level_carries_unit_module_ord(self):
        src = self._read("native-hs/stg-to-mstg/StgToMstg.hs")
        internal = src[src.index("if isExternalName n"):]
        branch = internal[: internal.index("recordCallee")]
        self.assertIn("MstgIdent (Just unit) (Just modName)", branch)
        self.assertIn("Just (fromIntegral k)", branch)

    def test_lint_requires_global_top_level_binders(self):
        src = self._read("native-hs/mstg/MstgLint.hs")
        self.assertIn("top-level binder must be global", src)


class PositiveGhcLintTest(unittest.TestCase):
    """Every corpus module passes pinned GHC ``-dcore-lint -dstg-lint``."""

    def test_corpus_modules_are_ghc_lint_clean(self):
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        with tempfile.TemporaryDirectory() as tmp:
            corpus = Path(tmp) / "corpus"
            out = Path(tmp) / "out"
            corpus.mkdir()
            out.mkdir()
            for name, content in FIXTURES.items():
                (corpus / name).write_text(content, encoding="utf-8")
            singles = [n for n in FIXTURES if n not in ("W29Main.hs", "W29Lib.hs")]
            for name in singles:
                proc = subprocess.run(
                    [ghc, "-O1", "-dcore-lint", "-dstg-lint", "-no-link",
                     "-outputdir", str(out), "-i" + str(corpus),
                     str(corpus / name)],
                    capture_output=True, text=True, timeout=240,
                    cwd=str(corpus),
                )
                self.assertEqual(
                    proc.returncode, 0,
                    "GHC lint failed for %s: %s" % (name, proc.stderr[-2000:]),
                )
            proc = subprocess.run(
                [ghc, "-O1", "-dcore-lint", "-dstg-lint", "-no-link",
                 "-outputdir", str(out), "-i" + str(corpus),
                 str(corpus / "W29Main.hs")],
                capture_output=True, text=True, timeout=240,
                cwd=str(corpus),
            )
            self.assertEqual(
                proc.returncode, 0,
                "GHC lint failed for multi-module W29Main: %s"
                % proc.stderr[-2000:],
            )


class PositiveDriverCommuteOptTest(unittest.TestCase):
    """Corpus commutes and stays lint-clean through the opt pipeline."""

    def _run_driver(self, driver, libdir, corpus, sources, extra):
        mstg = Path(tempfile.mkdtemp())
        bmstg = Path(tempfile.mkdtemp())
        proc = subprocess.run(
            [driver, "--verify-commute"] + extra
            + ["--mstg-out", str(mstg), "--bmstg-out", str(bmstg),
               "--ghc-libdir", libdir, "-no-link", "-O1",
               "-i" + str(corpus)]
            + [str(corpus / s) for s in sources],
            capture_output=True, text=True, timeout=280,
        )
        return proc, mstg, bmstg

    def _check_runs(self, extra):
        driver = find_driver()
        if driver is None:
            self.skipTest("stg-to-mstg driver not found")
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        libdir = ghc_libdir(ghc)
        with tempfile.TemporaryDirectory() as tmp:
            corpus = Path(tmp) / "corpus"
            corpus.mkdir()
            for name, content in FIXTURES.items():
                (corpus / name).write_text(content, encoding="utf-8")
            for sources, modules in RUNS:
                proc, mstg, bmstg = self._run_driver(
                    driver, libdir, corpus, sources, extra)
                self.assertEqual(
                    proc.returncode, 0,
                    "driver failed for %s: %s%s"
                    % (sources, proc.stdout[-1000:], proc.stderr[-2000:]),
                )
                for mod in modules:
                    for directory, ext in ((mstg, ".mstg"), (bmstg, ".bmstg")):
                        path = directory / (mod + ext)
                        self.assertTrue(
                            path.is_file(), "missing artifact %s" % path)
                        self.assertGreater(
                            path.stat().st_size, 8,
                            "empty artifact %s" % path)

    def test_verify_commute_is_lint_clean(self):
        self._check_runs([])

    def test_verify_commute_with_opt_pipeline(self):
        self._check_runs(["--opt-mstg"])


class NegativeDriverRefusalTest(unittest.TestCase):
    """Usage errors and missing inputs fail closed with no artifacts."""

    def test_bogus_flag_missing_input_and_no_output_refuse(self):
        driver = find_driver()
        if driver is None:
            self.skipTest("stg-to-mstg driver not found")
        ghc = pinned_ghc()
        if ghc is None:
            self.skipTest("pinned GHC not found")
        libdir = ghc_libdir(ghc)
        with tempfile.TemporaryDirectory() as tmp:
            corpus = Path(tmp) / "corpus"
            corpus.mkdir()
            (corpus / "W29Bang.hs").write_text(
                FIXTURES["W29Bang.hs"], encoding="utf-8")
            mstg = Path(tmp) / "m"
            bmstg = Path(tmp) / "b"
            mstg.mkdir()
            bmstg.mkdir()
            bogus = subprocess.run(
                [driver, "--verify-commute", "--bogus-w29-flag",
                 "--mstg-out", str(mstg), "--bmstg-out", str(bmstg),
                 "--ghc-libdir", libdir, "-no-link", "-O1",
                 "-i" + str(corpus), str(corpus / "W29Bang.hs")],
                capture_output=True, text=True, timeout=120,
            )
            self.assertNotEqual(bogus.returncode, 0, "bogus flag accepted")
            self.assertEqual(
                list(mstg.glob("*.mstg")) + list(bmstg.glob("*.bmstg")), [],
                "artifacts emitted on refused run",
            )
            missing = subprocess.run(
                [driver, "--verify-commute",
                 "--mstg-out", str(mstg), "--bmstg-out", str(bmstg),
                 "--ghc-libdir", libdir, "-no-link", "-O1",
                 "-i" + str(corpus), str(corpus / "W29Absent.hs")],
                capture_output=True, text=True, timeout=120,
            )
            self.assertNotEqual(missing.returncode, 0, "missing input accepted")
            no_out = subprocess.run(
                [driver, "--verify-commute",
                 "--ghc-libdir", libdir, "-no-link", "-O1",
                 "-i" + str(corpus), str(corpus / "W29Bang.hs")],
                capture_output=True, text=True, timeout=120,
            )
            self.assertNotEqual(
                no_out.returncode, 0, "output-less run accepted")


if __name__ == "__main__":
    unittest.main()
