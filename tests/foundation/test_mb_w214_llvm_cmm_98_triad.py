# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: CmmLlvmToBitcode GHC 9.8.4 build break (w214).

Subject (owned paths only): ``native-hs/llvm/CmmLlvmToBitcode.hs`` and
this triad file. (``Makefile`` lines 1385-1391 were inspected first:
no flag adjustment is needed there -- the version split is handled by
``{-# LANGUAGE CPP #-}`` inside the module, and the driver line keeps
building with the pinned GHC 9.14.)

Defect (regression, failing-first): ``make check-llvm-bitcode-build``
builds with ``$(PINNED_GHC)``, which falls back to ``ghc-9.8.4`` where
the pinned 9.14 toolchain is absent (job-1628 on ``x86_64-linux-9``,
clean devshells). ``CmmLlvmToBitcode.hs`` used 9.10+-only GHC APIs and
failed the strict build with six errors::

    Could not find module 'GHC.CmmToLlvm.Version'
    Module 'GHC.StgToCmm.CgUtils' does not export 'CgStream'
    Could not find module 'GHC.Types.Unique.DSM'
    Module 'GHC.Cmm.Dataflow.Label' does not export 'mapLookup'
    Module 'GHC.CmmToLlvm.Base' does not export 'liftUDSMT'
    Module 'GHC.CmmToLlvm.Base' does not export 'LiveGlobalRegUses'

plus, behind those, the 9.10+-only ``G.Shuffle`` constructor and an
unused-supply ``-Wunused-matches`` error under ``-Werror``.

Fix: a ``Note [W214 GHC 9.8/9.14 Compat]`` shim with
``#if __GLASGOW_HASKELL__ >= 910`` imports (version bounds from
``GHC.CmmToLlvm.Version`` vs ``GHC.CmmToLlvm.Config``,
``liftUDSMT`` vs Base ``liftIO``, ``LiveGlobalRegUses`` vs
``LiveGlobalRegs``, ``CgStream`` vs ``Stream IO``, ``DUniqSupply``
vs ``UniqSupply``, ``mapLookup`` vs ``lookupFact``), a supply-free
9.8 ``runLlvm`` call, a 9.8 ``Stream.consume`` hoist, a 9.10+-only
``G.Shuffle`` equation, and an underscore supply binder. Lowering
semantics are untouched: the module compiles ``-Wall -Werror``
clean on both compilers and ``make check-llvm-bitcode`` still passes
100% on the pinned 9.14 toolchain.

Triad (INV-QUAL-007), self-contained probe over hand-built literals
and conventions only (no benchmark emitters, INV-TEST-004 scope
discipline):

* regression: the owned module compiles strict-clean
  (``-O1 -Wall -Werror`` plus the ``-Wcompat``/``-Wincomplete-*``/
  ``-Widentities``/``-Wredundant-constraints``/
  ``-Wmissing-export-lists`` pins) on GHC 9.8.4 -- red pre-fix with
  the six errors above -- and still on GHC 9.14 when present. Every
  build uses a tempdir ``-outputdir`` and the suite asserts no new
  ``.hi``/``.o`` files appear under ``native-hs/``.
* positive (+): valid GHC conventions lower into the supported set,
  valid literals lower exactly (NaN/infinities preserved, in-range
  values round), and the ``Either``-valued validators accept valid
  inputs -- each checked on every available GHC.
* negative (-): exotic numeric conventions die at lowering and are
  refused by the checked validators, class-changing float narrowings
  and mismatched literal types are refused, absurd integer widths
  die instead of feeding ``2 ^ w`` denominators, and an empty
  ThinLTO label is refused.

Failing-first evidence: the pre-fix tree is red on GHC 9.8.4 with the
six import errors above (reproduced locally with
``ghc-9.8.4 -O1 -Wall -Werror -package ghc``); the fixed tree is
strict-clean on both GHC 9.8.4 and GHC 9.14.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = "CmmLlvmToBitcode.hs"

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300
CHECK_TIMEOUT = 1500

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Extra link flags by platform. The probe links the GHC API; on Linux
# the link needs libcrypto for the CAS/OpenSSL edge, while macOS
# frameworks need no such flag.
LINK_EXTRA = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "P1 named GHC conventions lower to supported set",
    "P2 valid literals lower exactly",
    "P3 validators accept valid inputs",
    "N1 exotic numeric convention refused at lowering",
    "N2 narrowing and mismatched literals refused",
    "N3 absurd widths and empty thin label refused",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W214 probe: CmmLlvmToBitcode fail-closed boundary triad.
--
-- Exercises only the compiler-agnostic lowering boundary (valid
-- lowerings and loud refusals). Every fixture is self-authored; the
-- module's GHC-API embedding differences (9.8 vs 9.14) are covered by
-- the strict-compilation leg, not by this probe.
module Main (main) where

import CmmLlvmToBitcode
  ( supportedCallConv, requireSupportedCallConv
  , lowerCallConv, lowerCallConvChecked
  , requireThinLabel, lowerLitChecked )
import LlvmBitcodeAst (CallConv (..), LlvmConst (..), LlvmType (..))
import qualified GHC.Llvm as G

import Control.Exception (SomeException, evaluate, try)
import Data.Either (isLeft, isRight)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

-- | Whether lowering dies on this GHC convention (fail-closed).
diesCC :: G.LlvmCallConvention -> IO Bool
diesCC gcc = do
  r <- try (evaluate (lowerCallConv gcc)) :: IO (Either SomeException CallConv)
  pure (isLeft r)

-- | Whether lowering dies on this integer width (fail-closed).
-- The 'asInt' match forces 'lowerType' past WHNF: a bare 'evaluate'
-- would stop at the 'Right' constructor and never reach the 'die'.
diesW :: Int -> IO Bool
diesW w = do
  r <- try (evaluate (asInt (lowerLitChecked False (G.LMIntLit 1 (G.LMInt w)))))
    :: IO (Either SomeException Integer)
  pure (isLeft r)
  where
    asInt (Right (ConstInt (TyInt _) i)) = i
    asInt _ = 0

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("P1 named GHC conventions lower to supported set", pure
      (lowerCallConv G.CC_Ccc == CCC
        && lowerCallConv G.CC_Fastcc == CCFast
        && lowerCallConv G.CC_Coldcc == CCOther 9
        && lowerCallConv G.CC_Ghc == CCGhc
        && lowerCallConv G.CC_X86_Stdcc == CCOther 64
        && lowerCallConv (G.CC_Ncc 9) == CCOther 9
        && lowerCallConv (G.CC_Ncc 64) == CCOther 64
        && all supportedCallConv
              (map lowerCallConv
                [G.CC_Ccc, G.CC_Fastcc, G.CC_Coldcc, G.CC_Ghc, G.CC_X86_Stdcc])
        && lowerCallConvChecked G.CC_Fastcc == Right CCFast
        && lowerCallConvChecked G.CC_Ccc == Right CCC))
  , ("P2 valid literals lower exactly", pure
      (lowerLitChecked False (G.LMIntLit 42 (G.LMInt 32))
        == Right (ConstInt (TyInt 32) 42)
        && lowerLitChecked False (G.LMFloatLit 0.5 G.LMFloat)
        == Right (ConstFloat 0.5)
        && isRight (lowerLitChecked False (G.LMFloatLit ((0/0) :: Double) G.LMFloat))
        && isRight (lowerLitChecked False (G.LMFloatLit ((1/0) :: Double) G.LMFloat))
        && isRight (lowerLitChecked False (G.LMFloatLit ((-1/0) :: Double) G.LMFloat))
        && isRight (lowerLitChecked False (G.LMFloatLit (1e300 :: Double) G.LMDouble))
        && isRight (lowerLitChecked False (G.LMVectorLit [G.LMIntLit 1 (G.LMInt 8)]))
        && lowerLitChecked False (G.LMUndefLit (G.LMInt 8)) == Right ConstUndef
        && isRight (lowerLitChecked True (G.LMUndefLit (G.LMInt 8)))))
  , ("P3 validators accept valid inputs", pure
      (requireSupportedCallConv CCC == Right ()
        && requireSupportedCallConv (CCOther 9) == Right ()
        && requireSupportedCallConv (CCOther 64) == Right ()
        && requireThinLabel False "" == Right ()
        && requireThinLabel True "Main" == Right ()
        && isRight (lowerCallConvChecked (G.CC_Ncc 9))))
  , ("N1 exotic numeric convention refused at lowering", do
      a <- diesCC (G.CC_Ncc 999)
      b <- diesCC (G.CC_Ncc (-7))
      pure (a && b
        && isLeft (lowerCallConvChecked (G.CC_Ncc 999))
        && isLeft (lowerCallConvChecked (G.CC_Ncc (-7)))
        && isLeft (requireSupportedCallConv (CCOther 999))
        && isLeft (requireSupportedCallConv (CCOther 0))))
  , ("N2 narrowing and mismatched literals refused", pure
      (isLeft (lowerLitChecked False (G.LMFloatLit (1e300 :: Double) G.LMFloat))
        && isLeft (lowerLitChecked False (G.LMFloatLit ((-1e300) :: Double) G.LMFloat))
        && isLeft (lowerLitChecked False (G.LMFloatLit 1.5 (G.LMInt 32)))
        && isLeft (lowerLitChecked False (G.LMFloatLit 1.5 G.LMFloat80))
        && isLeft (lowerLitChecked False
              (G.LMVectorLit [G.LMFloatLit (1e300 :: Double) G.LMFloat]))))
  , ("N3 absurd widths and empty thin label refused", do
      a <- diesW 0
      b <- diesW (-3)
      c <- diesW 1099511627776
      pure (a && b && c
        && isLeft (requireThinLabel True "")))
  ]

main :: IO ()
main = do
  results <- mapM runLeg legs
  if and results then exitSuccess else do
    hPutStrLn stderr "w214 probe legs failed"
    exitFailure
"""


def _which_all(*names: str) -> list[str]:
    found: list[str] = []
    for name in names:
        path = shutil.which(name)
        if path:
            found.append(path)
    ghcup = Path.home() / ".ghcup" / "bin"
    for name in names:
        cand = ghcup / name
        # job-1646: is_file() raises PermissionError when a candidate's
        # parent dir is unreadable; fail closed to the PATH results.
        try:
            if cand.is_file() and os.access(cand, os.X_OK):
                cand_s = str(cand)
                if cand_s not in found:
                    found.append(cand_s)
        except OSError:
            continue
    return found


def _version_of(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--version"], stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return ""
    return (proc.stdout or b"").decode("utf-8", "replace")


def _find_ghc98() -> str | None:
    cands: list[str] = []
    env = os.environ.get("GHC98_BIN")
    if env:
        cands.append(env)
    pinned = os.environ.get("PINNED_GHC")
    if pinned:
        cands.append(pinned)
    cands.extend(_which_all("ghc-9.8.4", "ghc-9.8"))
    for cand in cands:
        if "9.8.4" in _version_of(cand):
            return cand
    return None


def _find_ghc914() -> str | None:
    cands: list[str] = []
    pinned = os.environ.get("PINNED_GHC")
    if pinned:
        cands.append(pinned)
    oracle = sorted(Path("/nix/store").glob(
        "*-ghc-jvm-native-oracle-9.14/bin/ghc")) if Path(
            "/nix/store").is_dir() else []
    cands.extend(str(p) for p in oracle)
    cands.extend(_which_all("ghc-9.14", "ghc-9.14.1", "ghc"))
    for cand in cands:
        if "9.14" in _version_of(cand):
            return cand
    return None


def _build_root() -> Path:
    env = os.environ.get("BUILD_ROOT")
    if env:
        return Path(env)
    return ROOT / ".build"


def _pinned_oracles_present() -> bool:
    """Whether the pinned LLVM/GHC oracles the Check binary needs exist."""
    for var, default in (
            ("LLVM21_BIN",
             "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin"),
            ("LLVM16_BIN",
             "/nix/store/1hy3d8aydg0cvzzi8yvj976p7j9cbxpm-llvm-16.0.6/bin"),
            ("CLANG_BIN",
             "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"),
            ("GHC_BIN",
             "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")):
        path = Path(os.environ.get(var, default))
        if not path.exists():
            return False
    return True


def _run(argv: list[str], cwd: Path, timeout_s: int,
         extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd), env=env)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def _ghc_compile(ghc: str, objdir: Path, src: str, binary: Path | None,
                 link: bool) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + ["-package", "ghc", "-outputdir",
                                    str(objdir), "-inative-hs/llvm",
                                    "--make", src])
    if binary is not None:
        argv += ["-o", str(binary)] + LINK_EXTRA
    if not link:
        argv += ["-c"]
    return _run(argv, ROOT, BUILD_TIMEOUT)


def _native_hs_artifacts() -> set[str]:
    found: set[str] = set()
    for ext in ("*.hi", "*.o", "*.dyn_hi", "*.dyn_o"):
        for path in (ROOT / "native-hs").rglob(ext):
            found.add(str(path.relative_to(ROOT)))
    return found


class MbW214LlvmCmm98TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        assert (LLVM / OWNED).is_file(), "missing lane file: %s" % OWNED
        cls.ghc98 = _find_ghc98()
        cls.ghc914 = _find_ghc914()
        if cls.ghc98 is None and cls.ghc914 is None:
            raise unittest.SkipTest("no GHC 9.8.4 or 9.14 compiler found")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w214-llvm-cmm-98-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.artifacts_before = _native_hs_artifacts()

    def _compile_owned(self, ghc: str, tag: str) -> None:
        objdir = self.work / ("obj-owned-%s" % tag)
        objdir.mkdir(parents=True, exist_ok=True)
        proc = _ghc_compile(ghc, objdir, "native-hs/llvm/" + OWNED,
                            None, False)
        self.assertEqual(
            proc.returncode, 0,
            "%s is not strict-clean under %s:\n%s" % (
                OWNED, ghc, (proc.stdout or b"").decode(
                    "utf-8", "replace")[-4000:]))

    def test_01_owned_module_strict_clean(self) -> None:
        """Regression: the owned module is strict-clean on 9.8.4 (+9.14)."""
        if self.ghc98 is None:
            self.skipTest("no GHC 9.8.4 compiler found for the 9.8 leg")
        with self.subTest(ghc="9.8.4"):
            self._compile_owned(self.ghc98, "ghc98")
        if self.ghc914 is not None:
            with self.subTest(ghc="9.14"):
                self._compile_owned(self.ghc914, "ghc914")

    def test_02_probe_triad(self) -> None:
        """Positive (+) and negative (-) lowering legs on each GHC."""
        ghcs: list[tuple[str, str]] = []
        if self.ghc98 is not None:
            ghcs.append((self.ghc98, "ghc98"))
        if self.ghc914 is not None:
            ghcs.append((self.ghc914, "ghc914"))
        if not ghcs:
            self.skipTest("no GHC compiler found for the probe legs")
        for ghc, tag in ghcs:
            with self.subTest(ghc=tag):
                probe_dir = self.work / ("probe-%s" % tag)
                probe_dir.mkdir(parents=True, exist_ok=True)
                (probe_dir / "Main.hs").write_text(PROBE_SRC,
                                                  encoding="utf-8")
                probe_bin = self.work / ("bin-%s" % tag) / "w214-probe"
                probe_bin.parent.mkdir(parents=True, exist_ok=True)
                objdir = self.work / ("obj-probe-%s" % tag)
                objdir.mkdir(parents=True, exist_ok=True)
                proc = _ghc_compile(ghc, objdir, str(probe_dir / "Main.hs"),
                                    probe_bin, True)
                self.assertEqual(
                    proc.returncode, 0,
                    "probe build failed strict-clean under %s:\n%s" % (
                        ghc, (proc.stdout or b"").decode(
                            "utf-8", "replace")[-4000:]))
                run = _run([str(probe_bin)], ROOT, RUN_TIMEOUT)
                out = (run.stdout or b"").decode("utf-8", "replace")
                self.assertEqual(run.returncode, 0,
                                 "probe failed under %s:\n%s" % (ghc, out[-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg, out)
                self.assertNotIn("FAIL ", out)

    def test_03_check_binary_executes(self) -> None:
        """The phase-A Check binary executes green (or skips honestly)."""
        build_root = _build_root()
        check_bin = (build_root / "llvm-bitcode-check" / "bin"
                     / "CmmLlvmToBitcodeCheck")
        driver_bin = (build_root / "llvm-bitcode-check" / "bin"
                      / "llvm-bitcode-driver")
        if not check_bin.is_file() or not driver_bin.is_file():
            self.skipTest(
                "check-llvm-bitcode-build outputs absent; run "
                "make check-llvm-bitcode-build first")
        if not _pinned_oracles_present():
            self.skipTest(
                "pinned LLVM 21/clang/GHC oracles absent; the Check "
                "binary can only execute where make check-llvm-bitcode "
                "passes")
        proc = _run([str(check_bin)], ROOT, CHECK_TIMEOUT,
                    {"BITCODE_DRIVER_BIN": str(driver_bin)})
        out = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "CmmLlvmToBitcodeCheck failed:\n%s" % out[-4000:])

    def test_04_markers_and_tree_hygiene(self) -> None:
        """Compat markers present; no new .hi/.o under native-hs/."""
        src = (LLVM / OWNED).read_text(encoding="utf-8")
        for marker in (
                "Note [W214 GHC 9.8/9.14 Compat]",
                "__GLASGOW_HASKELL__ >= 910",
                "LANGUAGE CPP",
                "Data.List.foldl'"):
            with self.subTest(marker=marker):
                self.assertIn(marker, src)
        after = _native_hs_artifacts()
        added = sorted(after - self.artifacts_before)
        self.assertEqual(
            added, [],
            "build polluted native-hs/ with artifacts: %s" % added[:10])
        for artifact in ("CmmLlvmToBitcode.hi", "CmmLlvmToBitcode.o"):
            with self.subTest(artifact=artifact):
                self.assertFalse(
                    (LLVM / artifact).exists(),
                    "stray %s under native-hs/llvm" % artifact)

