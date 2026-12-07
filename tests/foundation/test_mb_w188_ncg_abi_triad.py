#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: NCG AArch64/x86_64 frame alignment, stack-spill bounds, ABI register checks (w188-09).

Defect (owned files ``native-hs/codegen/MstgToArm64Atoms.hs``,
``native-hs/codegen/MstgToX86_64Atoms.hs`` and
``native-hs/codegen/AArch64NcgAbiOps.hs``): the frame totals, spill
windows, and argument/scratch register sets were bare constants with no
fail-closed gates. A typo in any of them silently emitted a corrupt
frame (misaligned ``SP``/``RSP``, a spill slot outside the frame, or an
argument spilled from a register of the wrong class), and the module
assembly folds used lazy ``foldl``.

Fix: shared gates in ``AArch64NcgAbiOps`` (``checkFrameAlign``,
``checkSpSlot``, ``checkArgReg``, ``checkScratchReg`` plus the
``aapcsCalleeSaved`` classifier) and per-backend layout pins
(``checkArmFrame``/``checkArmSpill``/``checkArmFrameLayout``/
``checkArmArgReg``, ``checkX86Frame``/``checkX86Spill``/
``checkX86FrameLayout``/``checkX86Scratch``/``checkX86RegTables``) wired
into ``emitFunction``/``emitStub``/``allocSlots`` on both backends, with
every module-assembly fold migrated to ``Data.List.foldl'`` via
``import qualified Data.List (foldl')`` (GHC 9.8.4 + 9.14 clean).

Triad (INV-QUAL-007), self-contained Haskell probe over the pure slice:

* regression: the pinned frame totals (Arm ``320``, x86 ``336``) and
  whole-layout gates pass, the shared ``16``-byte alignment oracle
  agrees, and a trivial literal-body module compiles end to end on both
  backends (exercising the wired gates on the success path).
* positive (+): valid boundary inputs across the repaired paths --
  argument registers ``0..7``, staging/prim/user/tmp spill edges on both
  frames, scratch temps ``0..18``, the callee-saved shape, the reserved
  register shape, and the holding Darwin/ELF ``x18`` and stack-offset
  splits.
* negative (-): misaligned/non-positive frame totals, negative,
  misaligned and escaping spill offsets, out-of-class argument
  registers, reserved scratch registers, and a 9-argument entry refused
  end to end (all fail closed only after the fix).

Failing-first evidence: against the pre-fix sources the probe does not
build (the ``checkArm*``/``checkX86*``/``check*Slot``/``check*Reg``
symbols do not exist) and the corrupt inputs it covers were silently
accepted -- no gate named them (``grep`` for ``checkFrame``/
``checkSpill``/``checkArgReg``/``checkScratch`` over the three owned
files is empty pre-fix); after the fix every leg passes.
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

# Pinned GHC (Makefile ``PINNED_GHC ?= ...``); an explicit ``$PINNED_GHC``
# wins when present, then this oracle, then ``PATH``.
PINNED_GHC_DEFAULT = (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/bin/ghc"
)

PROBE = r"""-- SPDX-License-Identifier: Apache-2.0
-- | w188-09 probe: NCG frame alignment, stack-spill bounds, ABI register checks.
module Main (main) where

import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import Data.Word (Word8)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import AArch64NcgAbiOps
  ( NcgAbiProfile (..)
  , aapcsCalleeSaved
  , checkArgReg
  , checkFrameAlign
  , checkScratchReg
  , checkSpSlot
  , checkStackOffset
  , checkX18Use
  , frameAlignBytes
  , isCalleeSavedReg
  )
import CodeAtom (ArchABI (..))
import MstgAst
  ( MstgBind (..)
  , MstgBinder (..)
  , MstgExpr (..)
  , MstgIdent (..)
  , MstgItem (..)
  , MstgLit (..)
  , MstgModule (..)
  , MstgRhs (..)
  , localIdent
  )
import MstgToArm64Atoms
  ( checkArmArgReg
  , checkArmFrame
  , checkArmFrameLayout
  , checkArmSpill
  , compileMstgModuleWithEntry
  )
import MstgToX86_64Atoms
  ( checkX86Frame
  , checkX86FrameLayout
  , checkX86RegTables
  , checkX86Scratch
  , checkX86Spill
  , compileX86ModuleWithEntry
  , x86ReservedRegs
  )
import X86_64BinaryEncode (Reg (..))

mkFn :: String -> [MstgBinder] -> MstgExpr -> MstgModule
mkFn name args body =
  MstgModule
    { mstgUnit = "main", mstgName = "Main", mstgTarget = "native"
    , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
    , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
    , mstgItems =
        [ MBindGroup True
            [ MstgBind
                (MstgBinder (MstgIdent (Just "main") (Just "Main") "v" name Nothing Nothing) [] Nothing)
                (MClosure "updatable" "dont-care" [] args body Nothing Nothing)
            ]
        ]
    }

-- | Trivial literal-body entry: @main = 42@.
litMod :: MstgModule
litMod = mkFn "main" [] (MLit (NumberLit "int" "42"))

-- | Nine-argument entry: over the 8-register ABI on both backends.
arity9Mod :: MstgModule
arity9Mod =
  mkFn "main"
    [ MstgBinder (localIdent ("a" ++ show i) (fromIntegral i)) [] Nothing
    | i <- [1 :: Int .. 9]
    ]
    (MLit (NumberLit "int" "7"))

isRefusalWith :: Either String a -> String -> Bool
isRefusalWith res needle = case res of
  Left msg -> needle `isInfixOf` msg
  Right _ -> False

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ label)
  pure ok

main :: IO ()
main = do
  results <-
    sequence
      [ check "regression/arm-frame-total"
          (checkArmFrame == Right 320)
      , check "regression/arm-layout-ok"
          (checkArmFrameLayout == Right ())
      , check "regression/arm-spill-window"
          (checkArmSpill "probe" 80 == Right 80
            && checkArmSpill "probe" 280 == Right 280)
      , check "regression/x86-frame-total"
          (checkX86Frame == Right 336)
      , check "regression/x86-layout-ok"
          (checkX86FrameLayout == Right ())
      , check "regression/x86-reg-tables-ok"
          (checkX86RegTables == Right ())
      , check "regression/abi-frame-align"
          (checkFrameAlign "probe" 320 == Right 320
            && checkFrameAlign "probe" 336 == Right 336
            && frameAlignBytes == 16)
      , check "regression/e2e-arm64-lit"
          (isRight (compileMstgModuleWithEntry LinuxArm64 "main" litMod))
      , check "regression/e2e-x86_64-lit"
          (isRight (compileX86ModuleWithEntry LinuxX86_64 "main" litMod))
      , check "positive/arm-arg-regs"
          (all (\r -> checkArmArgReg r == Right r) [0 .. 7])
      , check "positive/arm-spill-edges"
          (all (\o -> checkArmSpill "probe" o == Right o)
            [0, 56, 64, 72, 80, 280, 296, 312])
      , check "positive/x86-spill-edges"
          (all (\o -> checkX86Spill "probe" o == Right o)
            [-8, -64, -72, -272, -288, -296, -336])
      , check "positive/abi-sp-slots"
          (checkSpSlot "probe" 320 0 == Right 0
            && checkSpSlot "probe" 320 312 == Right 312
            && checkSpSlot "probe" 16 8 == Right 8)
      , check "positive/abi-arg-regs"
          (all (\r -> checkArgReg "probe" r == Right r) ([0 .. 7] :: [Word8]))
      , check "positive/abi-scratch-temps"
          (all (\r -> checkScratchReg "probe" r == Right r) ([0 .. 18] :: [Word8]))
      , check "positive/abi-callee-saved-shape"
          (aapcsCalleeSaved == ([19 .. 28] :: [Word8])
            && all isCalleeSavedReg ([19 .. 28] :: [Word8])
            && not (isCalleeSavedReg 18)
            && not (isCalleeSavedReg 29))
      , check "positive/x86-reserved-shape"
          (x86ReservedRegs == [RBX, RSP, RBP, R12, R13, R14, R15]
            && all (isRight . checkX86Scratch)
              [RAX, RCX, RDX, RSI, RDI, R8, R9, R10, R11])
      , check "positive/abi-x18-split"
          (isLeft (checkX18Use AbiDarwin 18)
            && checkX18Use AbiElf64 18 == Right 18)
      , check "positive/abi-stack-offset-split"
          (checkStackOffset AbiDarwin 4 4 == Right 4
            && isLeft (checkStackOffset AbiElf64 4 4))
      , check "negative/abi-frame-misaligned"
          (all (isLeft . checkFrameAlign "probe") [312, 328, 8, 0, -16])
      , check "negative/abi-frame-message"
          (isRefusalWith (checkFrameAlign "probe" 312) "16-byte aligned")
      , check "negative/arm-spill-negative"
          (isLeft (checkArmSpill "probe" (-8)))
      , check "negative/arm-spill-misaligned"
          (all (isLeft . checkArmSpill "probe") [4, 84])
      , check "negative/arm-spill-escapes"
          (all (isLeft . checkArmSpill "probe") [320, 1024])
      , check "negative/arm-spill-escapes-message"
          (isRefusalWith (checkArmSpill "probe" 320) "escapes the frame")
      , check "negative/arm-arg-reg"
          (all (isLeft . checkArmArgReg) [8, -1, 28, 31])
      , check "negative/x86-spill-above-rbp"
          (all (isLeft . checkX86Spill "probe") [0, 8])
      , check "negative/x86-spill-misaligned"
          (all (isLeft . checkX86Spill "probe") [-4, -340])
      , check "negative/x86-spill-escapes"
          (isLeft (checkX86Spill "probe" (-344)))
      , check "negative/x86-spill-escapes-message"
          (isRefusalWith (checkX86Spill "probe" (-344)) "escapes the frame")
      , check "negative/x86-reserved"
          (all (isLeft . checkX86Scratch)
            [RBX, RSP, RBP, R12, R13, R14, R15])
      , check "negative/abi-sp-slot"
          (and
            [ isLeft (checkSpSlot "probe" 320 (-8))
            , isLeft (checkSpSlot "probe" 320 4)
            , isLeft (checkSpSlot "probe" 320 320)
            , isLeft (checkSpSlot "probe" 320 313)
            ])
      , check "negative/abi-arg-reg"
          (all (isLeft . checkArgReg "probe") [8, 28, 31])
      , check "negative/abi-scratch"
          (all (isLeft . checkScratchReg "probe") ([19, 28, 29, 30, 31] :: [Word8]))
      , check "negative/e2e-arity9-refused-arm"
          (isLeft (compileMstgModuleWithEntry LinuxArm64 "main" arity9Mod))
      , check "negative/e2e-arity9-refused-x86"
          (isLeft (compileX86ModuleWithEntry LinuxX86_64 "main" arity9Mod))
      ]
  if and results
    then exitSuccess
    else do
      hPutStrLn stderr "PROBE-FAIL: w188-09 ncg abi triad"
      exitFailure
"""


REGRESSION_LINES = (
    "PASS regression/arm-frame-total",
    "PASS regression/arm-layout-ok",
    "PASS regression/arm-spill-window",
    "PASS regression/x86-frame-total",
    "PASS regression/x86-layout-ok",
    "PASS regression/x86-reg-tables-ok",
    "PASS regression/abi-frame-align",
    "PASS regression/e2e-arm64-lit",
    "PASS regression/e2e-x86_64-lit",
)

POSITIVE_LINES = (
    "PASS positive/arm-arg-regs",
    "PASS positive/arm-spill-edges",
    "PASS positive/x86-spill-edges",
    "PASS positive/abi-sp-slots",
    "PASS positive/abi-arg-regs",
    "PASS positive/abi-scratch-temps",
    "PASS positive/abi-callee-saved-shape",
    "PASS positive/x86-reserved-shape",
    "PASS positive/abi-x18-split",
    "PASS positive/abi-stack-offset-split",
)

NEGATIVE_LINES = (
    "PASS negative/abi-frame-misaligned",
    "PASS negative/abi-frame-message",
    "PASS negative/arm-spill-negative",
    "PASS negative/arm-spill-misaligned",
    "PASS negative/arm-spill-escapes",
    "PASS negative/arm-spill-escapes-message",
    "PASS negative/arm-arg-reg",
    "PASS negative/x86-spill-above-rbp",
    "PASS negative/x86-spill-misaligned",
    "PASS negative/x86-spill-escapes",
    "PASS negative/x86-spill-escapes-message",
    "PASS negative/x86-reserved",
    "PASS negative/abi-sp-slot",
    "PASS negative/abi-arg-reg",
    "PASS negative/abi-scratch",
    "PASS negative/e2e-arity9-refused-arm",
    "PASS negative/e2e-arity9-refused-x86",
)


def _ghc() -> str | None:
    """Resolve the real pinned GHC, or None (real legs skip).

    An explicit ``$PINNED_GHC`` wins, then the repo-pinned 9.14 oracle,
    then ``PATH``: the shell's GHC 9.8.4 predates ``Prelude.foldl'``
    (base-4.19) and cannot compile the atoms closure (pre-existing
    ``AArch64NcgMovOpt.hs:118``, outside the w188-09 owned paths), so it
    stays the last resort.
    """
    candidates = [os.environ.get("PINNED_GHC"), PINNED_GHC_DEFAULT,
                  shutil.which("ghc")]
    for cand in candidates:
        if cand and Path(cand).is_file() and os.access(cand, os.X_OK):
            return cand
    return None


def _run_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the w188-09 probe ``-Wall -Werror`` clean and run it."""
    src = tmp / "MbW188NcgAbiProbe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "obj"
    objdir.mkdir()
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints",
         "-Wmissing-export-lists",
         "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers",
         "-inative-hs/codegen", "-inative-hs/mstg", "-inative-hs/jstg",
         *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=600, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
        cwd=str(ROOT),
    )
    return build, run


class MbW188NcgAbiTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = _ghc()
        if ghc is None:
            raise unittest.SkipTest("no GHC available (PINNED_GHC/PATH)")
        cls.ghc = ghc
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.probe_build, cls.probe_run = _run_probe(ghc, tmp)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- probe triad ---------------------------------------------

    def test_probe_builds_strict_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg=f"probe build failed:\n{self.probe_build.stderr}",
        )

    def test_probe_regression_lines(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         msg=f"probe failed:\n{self.probe_out}")
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_probe_positive_lines(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         msg=f"probe failed:\n{self.probe_out}")
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_probe_negative_lines(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         msg=f"probe failed:\n{self.probe_out}")
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_probe_no_fail_lines(self) -> None:
        self.assertEqual(self.probe_run.returncode, 0,
                         msg=f"probe failed:\n{self.probe_out}")
        self.assertNotIn("FAIL ", self.probe_out)

    def test_owned_foldl_prime_discipline(self) -> None:
        # Every ``.hs`` change calling ``foldl'`` uses
        # ``import qualified Data.List (foldl')`` + ``Data.List.foldl'``.
        for name in ("MstgToArm64Atoms.hs", "MstgToX86_64Atoms.hs",
                     "AArch64NcgAbiOps.hs"):
            src = (ROOT / "native-hs" / "codegen" / name).read_text(
                encoding="utf-8")
            with self.subTest(file=name):
                self.assertNotRegex(src, r"(?<![A-Za-z_.'])foldl(?![A-Za-z_'])")
                if "foldl'" in src:
                    self.assertIn("import qualified Data.List (foldl')", src)

    def test_triad_legs_match_probe(self) -> None:
        # The triad tuples name exactly the legs the probe emits
        # (the probe prints ``PASS <leg>`` for ``check "<leg>"``).
        for line in REGRESSION_LINES + POSITIVE_LINES + NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertTrue(line.startswith("PASS "))
                self.assertIn(f'check "{line[len("PASS "):]}"', PROBE)


if __name__ == "__main__":
    unittest.main()


