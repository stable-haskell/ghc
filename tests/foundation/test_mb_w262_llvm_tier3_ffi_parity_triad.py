# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: LLVM Tier-3 FFI parity (w262-05, completes w260-11).

Subject (owned file only): ``native-hs/llvm/MstgToLlvm.hs``.

* Regression: before this slice the module had no validated
  downcall/callback lowering at all (only the unvalidated
  ``foreignCall``), ``auditTier3`` accepted a foreign call with the
  wrong calling convention, wrong call class, wrong arity or a
  drifted prototype, and the w260-11 start (adding
  ``import Data.List (foldl')``) itself fails the requested
  ``-Wall -Werror`` gate on GHC 9.14 because ``foldl'`` is already
  in Prelude there (unused-import). The probe references the new
  total lowering, so it cannot compile against the pre-fix module,
  and its R-legs pin the previously-accepted bad shapes.
* Positive (+): ``unsafe-downcall``/``safe-downcall`` lower plain
  ``CCC``, callback/adjustor stubs forward args (adjustor threads
  the env pointer first), ``malloc``/``free`` prototypes are pinned,
  a well-formed ForeignPtr trace and a 3-arg ``catch#`` validate;
  every emitted module passes ``opt -passes=verify``,
  ``llvm-bcanalyzer`` and an ``llvm-dis``/``llvm-as`` round-trip,
  and ``run.bc`` executes to exit 42 via ``llc`` + ``clang``.
* Negative (-): empty label, non-value ABI types, arity drift,
  self-recursive/empty-target stubs, double-finalize / touch-after-
  finalize / finalize-without-alloc traces, and wrong ``catch#``
  arity all fail closed; ``auditTier3`` refuses foreign cc/class/
  arity/prototype drift; a truncated ``.bc`` is rejected by ``opt``.

No benchmark kernel is hand-emitted: modules are built from the
real ``MstgToLlvm`` lowering and checked by external LLVM tools
(INV-QUAL-002, INV-TEST-004). No ``git log -S`` is used.
"""

from __future__ import annotations

import glob as _glob
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = ["MstgToLlvm.hs"]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints", "-Wmissing-export-lists",
]

PROBE_LEGS = [
    "R1 downcall arity validated",
    "R2 callback stub forwards to target",
    "R3 audit refuses foreign cc class arity proto drift",
    "R4 safety maps to call class and variant",
    "P1 unsafe and safe downcalls lower plain ccc audit clean",
    "P2 adjustor threads env pointer first",
    "P3 malloc and free prototypes pinned and lower",
    "P4 foreignptr wellformed trace audits clean",
    "P5 catch arity three validates",
    "P6 fixtures lint clean",
    "P7 void callback stub lowers",
    "N1 empty label and nonvalue abi refused",
    "N2 self recursive and empty target stubs refused",
    "N3 foreignptr bad traces refused",
    "N4 catch arity drift refused",
]

CLEAN_BCS = ["run.bc", "downcall.bc", "callback.bc"]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import MstgToLlvm

import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)

mkFunc :: String -> CallConv -> [(LlvmType, [LlvmAttr])] -> LlvmType
       -> Maybe [LlvmBlock] -> LlvmFunc
mkFunc name cc params ret body = LlvmFunc
  { funName = name, funLinkage = LExternal, funVisibility = VDefault
  , funCallConv = cc, funRetType = ret, funParams = params
  , funRetAttrs = [], funAttrs = [], funSection = Nothing
  , funAlign = Nothing, funUnnamedAddr = UANone
  , funPrefixData = Nothing, funBody = body }

mkModule :: String -> [LlvmFunc] -> LlvmModule
mkModule name funcs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0", modDataLayout = ""
  , modSourceFile = name, modGlobals = [], modAliases = []
  , modFuncs = funcs, modThinLtoSummary = False }

unwrap :: Either String a -> a
unwrap (Right v) = v
unwrap (Left e) = error e

isLeft' :: Either String a -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False

isRight' :: Either String a -> Bool
isRight' (Right _) = True
isRight' (Left _) = False

refused :: Maybe String -> Bool
refused (Just _) = True
refused Nothing = False

ffiAdd :: ForeignCall
ffiAdd = ForeignCall "hs_ffi_add" FfiUnsafe i32 [i32, i32]

safeLen :: ForeignCall
safeLen = ForeignCall "hs_ffi_safe_len" FfiSafe i64 [TyPtr]

registry :: [ForeignCall]
registry = [ffiAdd, safeLen, mallocForeign, freeForeign]

ffiSite :: TailSite
ffiSite = TailSite True False CCC CCC True False i64

targetFunc :: LlvmFunc
targetFunc = mkFunc "hs_target" CCC [(i32, [])] i32 (Just
  [LlvmBlock "entry"
    [ IBinop BAdd [] i32 (ValArg 0) (c32 1)
    , IRet (Just (i32, ValTmp 0)) ]])

adjTargetFunc :: LlvmFunc
adjTargetFunc = mkFunc "hs_adj_target" CCC [(TyPtr, []), (i32, [])] i32
  (Just [LlvmBlock "entry"
    [ IBinop BAdd [] i32 (ValArg 1) (c32 1)
    , IRet (Just (i32, ValTmp 0)) ]])

voidTargetFunc :: LlvmFunc
voidTargetFunc = mkFunc "hs_void_target" CCC [(i32, [])] TyVoid (Just
  [LlvmBlock "entry" [IRet Nothing]])

ffiAddFunc :: LlvmFunc
ffiAddFunc = mkFunc "hs_ffi_add" CCC [(i32, []), (i32, [])] i32 (Just
  [LlvmBlock "entry"
    [ IBinop BAdd [] i32 (ValArg 0) (ValArg 1)
    , IRet (Just (i32, ValTmp 0)) ]])

cbSpec :: CallbackSpec
cbSpec = CallbackSpec "hs_cb_stub" "hs_target" i32 [i32]

adjSpec :: CallbackSpec
adjSpec = CallbackSpec "hs_adj_stub" "hs_adj_target" i32 [i32]

voidSpec :: CallbackSpec
voidSpec = CallbackSpec "hs_void_stub" "hs_void_target" TyVoid [i32]

cbStubF :: LlvmFunc
cbStubF = unwrap (callbackStub cbSpec)

adjStubF :: LlvmFunc
adjStubF = unwrap (adjustorStub adjSpec)

voidStubF :: LlvmFunc
voidStubF = unwrap (callbackStub voidSpec)

stubCallInfo :: LlvmFunc -> (CallConv, LlvmValue, [LlvmValue], TailKind)
stubCallInfo f = case funBody f of
  Just [LlvmBlock _ (ICall tk cc _ callee args _ : _)] ->
    (cc, callee, args, tk)
  _ -> (CCFast, ValGlobal "none", [], TailMustTail)

downcallMod :: LlvmModule
downcallMod = mkModule "downcall"
  [ foreignDecl mallocForeign
  , foreignDecl freeForeign
  , mkFunc "down_user" CCC [(i64, [])] TyPtr (Just
    [ LlvmBlock "entry"
      [ unwrap (lowerMalloc (ValArg 0))
      , unwrap (lowerFreeForeign (ValTmp 0))
      , IRet (Just (TyPtr, ValTmp 0)) ]])
  ]

callbackMod :: LlvmModule
callbackMod = mkModule "callback"
  [ targetFunc, adjTargetFunc, voidTargetFunc
  , cbStubF, adjStubF, voidStubF ]

callCb :: LlvmInst
callCb = ICall TailNone CCC (TyFun i32 [i32] False)
  (ValGlobal "hs_cb_stub") [c32 41] []

callAdj :: LlvmInst
callAdj = ICall TailNone CCC (TyFun i32 [TyPtr, i32] False)
  (ValGlobal "hs_adj_stub") [ValConst ConstNull, c32 9] []

callFfi :: LlvmInst
callFfi = unwrap (lowerDowncall ffiAdd [c32 20, c32 22])

runMod :: LlvmModule
runMod = mkModule "run"
  [ targetFunc, adjTargetFunc, ffiAddFunc
  , cbStubF, adjStubF
  , mkFunc "main" CCC [] i32 (Just
    [ LlvmBlock "entry"
      [ callCb, callAdj, callFfi
      , IRet (Just (i32, ValTmp 0)) ]])
  ]

runLeg :: (String, Bool) -> IO Bool
runLeg (name, ok) = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, Bool)]
legs =
  [ ("R1 downcall arity validated"
    , isLeft' (lowerDowncall ffiAdd [c32 1])
      && isRight' (lowerDowncall ffiAdd [c32 1, c32 2]))
  , ("R2 callback stub forwards to target"
    , stubCallInfo cbStubF
        == (CCC, ValGlobal "hs_target", [ValArg 0], TailNone)
      && funCallConv cbStubF == CCC
      && funLinkage cbStubF == LExternal)
  , ("R3 audit refuses foreign cc class arity proto drift"
    , refused (auditTier3 ffiSite CcForeignUnsafe registry
        (ICall TailNone CCFast (TyFun i32 [i32, i32] False)
          (ValGlobal "hs_ffi_add") [c32 1, c32 2] []))
      && refused (auditTier3 ffiSite CcForeignSafe registry callFfi)
      && refused (auditTier3 ffiSite CcForeignUnsafe registry
        (ICall TailNone CCC (TyFun i32 [i32, i32] False)
          (ValGlobal "hs_ffi_add") [c32 1] []))
      && refused (auditTier3 ffiSite CcForeignUnsafe registry
        (ICall TailNone CCC (TyFun i64 [i32, i32] False)
          (ValGlobal "hs_ffi_add") [c32 1, c32 2] [])))
  , ("R4 safety maps to call class and variant"
    , ffiCallClass FfiSafe == CcForeignSafe
      && ffiCallClass FfiUnsafe == CcForeignUnsafe
      && downcallVariant FfiSafe == "safe-downcall"
      && downcallVariant FfiUnsafe == "unsafe-downcall")
  , ("P1 unsafe and safe downcalls lower plain ccc audit clean"
    , isRight' (lowerDowncall ffiAdd [c32 1, c32 2])
      && auditTier3 ffiSite CcForeignUnsafe registry callFfi == Nothing
      && auditTier3 ffiSite CcForeignSafe registry
           (unwrap (lowerDowncall safeLen [ValArg 0])) == Nothing)
  , ("P2 adjustor threads env pointer first"
    , stubCallInfo adjStubF
        == (CCC, ValGlobal "hs_adj_target", [ValArg 0, ValArg 1], TailNone)
      && funParams adjStubF == [(TyPtr, []), (i32, [])])
  , ("P3 malloc and free prototypes pinned and lower"
    , mallocForeign == ForeignCall "malloc" FfiUnsafe TyPtr [i64]
      && freeForeign == ForeignCall "free" FfiUnsafe TyVoid [TyPtr]
      && isRight' (lowerMalloc (c64 16))
      && isRight' (lowerFreeForeign (ValTmp 0)))
  , ("P4 foreignptr wellformed trace audits clean"
    , auditForeignPtrTrace [FpAlloc, FpTouch, FpFinalize] == Nothing
      && auditForeignPtrTrace [] == Nothing
      && auditForeignPtrTrace [FpAlloc, FpTouch] == Nothing)
  , ("P5 catch arity three validates"
    , validateCatchArity 3 == Right ())
  , ("P6 fixtures lint clean"
    , null (lintModule runMod)
      && null (lintModule downcallMod)
      && null (lintModule callbackMod))
  , ("P7 void callback stub lowers"
    , stubCallInfo voidStubF
        == (CCC, ValGlobal "hs_void_target", [ValArg 0], TailNone)
      && funRetType voidStubF == TyVoid)
  , ("N1 empty label and nonvalue abi refused"
    , isLeft' (lowerDowncall
        (ForeignCall "" FfiUnsafe i32 [i32]) [c32 1])
      && isLeft' (lowerDowncall
        (ForeignCall "hs_bad" FfiUnsafe i32 [TyLabel]) [c32 1])
      && isLeft' (lowerDowncall
        (ForeignCall "hs_bad2" FfiSafe (TyFun i32 [] False) []) []))
  , ("N2 self recursive and empty target stubs refused"
    , isLeft' (callbackStub
        (CallbackSpec "hs_x" "hs_x" i32 [i32]))
      && isLeft' (adjustorStub
        (CallbackSpec "hs_adj_stub" "" i32 [i32]))
      && isLeft' (callbackStub
        (CallbackSpec "" "hs_target" i32 [i32])))
  , ("N3 foreignptr bad traces refused"
    , refused (auditForeignPtrTrace
        [FpAlloc, FpFinalize, FpFinalize])
      && refused (auditForeignPtrTrace
        [FpAlloc, FpFinalize, FpTouch])
      && refused (auditForeignPtrTrace [FpFinalize])
      && refused (auditForeignPtrTrace [FpTouch]))
  , ("N4 catch arity drift refused"
    , isLeft' (validateCatchArity 2)
      && isLeft' (validateCatchArity 4)
      && isLeft' (validateCatchArity 0))
  ]

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do putStrLn "usage: w262-probe OUTDIR"; exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "run.bc") (encodeModule runMod)
  BS.writeFile (outdir </> "downcall.bc") (encodeModule downcallMod)
  BS.writeFile (outdir </> "callback.bc") (encodeModule callbackMod)
  if and results then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    cands.extend(sorted(_glob.glob(
        "/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    cands.extend(sorted(_glob.glob("/nix/store/*-ghc-9.14.1/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise unittest.SkipTest("no GHC 9.14 available")
    return cands[0]


def _llvm_bin() -> Path | None:
    env = os.environ.get("LLVM_BIN")
    if env and Path(env).is_dir():
        return Path(env)
    for cand in sorted(_glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if all((Path(cand) / t).is_file()
               for t in ("llvm-bcanalyzer", "opt", "llvm-dis", "llvm-as", "llc")):
            return Path(cand)
    return None


def _run(argv: list[str], cwd: Path, timeout_s: int) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd))
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


class MbW262LlvmTier3FfiParityTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        for name in OWNED:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc = _find_ghc()
        out = _run([cls.ghc, "--version"], ROOT, 60).stdout.decode(
            "utf-8", "replace")
        assert "9.14" in out, "oracle is not pinned GHC 9.14: %s" % out
        cls.llvm_bin = _llvm_bin()
        assert cls.llvm_bin is not None, "LLVM 21 tools not found"
        cls._tmp = tempfile.TemporaryDirectory(prefix="test-mb-w262-llvm-")
        cls.addClassCleanup(cls._tmp.cleanup)
        cls.work = Path(cls._tmp.name)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        cls.probe_bin = cls.work / "bin" / "w262-probe"
        objdir = cls.work / "obj"
        objdir.mkdir(parents=True, exist_ok=True)
        argv = ([cls.ghc] + STRICT_FLAGS
                + ["-outputdir", str(objdir), "-inative-hs/llvm",
                   "--make", str(probe_dir / "Main.hs"),
                   "-o", str(cls.probe_bin)])
        proc = _run(argv, ROOT, BUILD_TIMEOUT)
        assert proc.returncode == 0, (
            "strict probe build failed:\n%s"
            % proc.stdout.decode("utf-8", "replace"))
        cls.outdir = cls.work / "bc"
        cls.outdir.mkdir(parents=True, exist_ok=True)
        proc = _run([str(cls.probe_bin), str(cls.outdir)], ROOT, RUN_TIMEOUT)
        cls.probe_out = proc.stdout.decode("utf-8", "replace")
        assert proc.returncode == 0, "probe legs failed:\n%s" % cls.probe_out
        for name in CLEAN_BCS:
            assert (cls.outdir / name).is_file(), "missing bc: %s" % name

    def _tool(self, name: str) -> str:
        cand = self.llvm_bin / name
        assert cand.is_file(), "missing LLVM tool: %s" % cand
        return str(cand)

    def test_regression_and_positive_legs(self) -> None:
        for leg in PROBE_LEGS:
            self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_strict_compile_of_owned_module(self) -> None:
        objdir = self.work / "obj-strict"
        objdir.mkdir(parents=True, exist_ok=True)
        argv = ([self.ghc] + STRICT_FLAGS
                + ["-outputdir", str(objdir), "-inative-hs/llvm",
                   "--make", "-fno-code",
                   str(LLVM / "MstgToLlvm.hs")])
        proc = _run(argv, ROOT, BUILD_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode("utf-8", "replace"))

    def test_new_lowering_exports_present(self) -> None:
        src = (LLVM / "MstgToLlvm.hs").read_text(encoding="utf-8")
        for sym in ("lowerDowncall", "callbackStub", "adjustorStub",
                    "lowerMalloc", "lowerFreeForeign",
                    "auditForeignPtrTrace", "validateCatchArity",
                    "ffiCallClass", "downcallVariant"):
            self.assertIn(sym, src)
        self.assertNotIn("fromJust", src)

    def test_external_verifiers_clean_modules(self) -> None:
        for name in CLEAN_BCS:
            bc = self.outdir / name
            proc = _run([self._tool("opt"), "-passes=verify", "-disable-output",
                         str(bc)], ROOT, RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             "%s opt verify: %s" % (
                                 name, proc.stdout.decode("utf-8", "replace")))
            proc = _run([self._tool("llvm-bcanalyzer"), str(bc)],
                        ROOT, RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             "%s bcanalyzer: %s" % (
                                 name, proc.stdout.decode("utf-8", "replace")))

    def test_llvm_dis_roundtrip_reverify(self) -> None:
        for name in CLEAN_BCS:
            bc = self.outdir / name
            ll = self.work / (name + ".ll")
            proc = _run([self._tool("llvm-dis"), str(bc), "-o", str(ll)],
                        ROOT, RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             proc.stdout.decode("utf-8", "replace"))
            bc2 = self.work / (name + ".rt.bc")
            proc = _run([self._tool("llvm-as"), str(ll), "-o", str(bc2)],
                        ROOT, RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             proc.stdout.decode("utf-8", "replace"))
            proc = _run([self._tool("opt"), "-passes=verify",
                         "-disable-output", str(bc2)], ROOT, RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             proc.stdout.decode("utf-8", "replace"))

    def test_run_bc_executes_to_42(self) -> None:
        obj = self.work / "run.o"
        proc = _run([self._tool("llc"), "-filetype=obj",
                     str(self.outdir / "run.bc"), "-o", str(obj)],
                    ROOT, RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode("utf-8", "replace"))
        clang = shutil.which("clang")
        self.assertIsNotNone(clang, "clang not found")
        exe = self.work / "run-exe"
        proc = _run([clang, str(obj), "-o", str(exe)], ROOT, RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         proc.stdout.decode("utf-8", "replace"))
        proc = _run([str(exe)], ROOT, RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 42,
                         "expected exit 42, got %s: %s" % (
                             proc.returncode,
                             proc.stdout.decode("utf-8", "replace")))

    def test_truncated_bc_refused_by_opt(self) -> None:
        data = (self.outdir / "run.bc").read_bytes()
        trunc = self.work / "trunc.bc"
        trunc.write_bytes(data[: max(1, len(data) // 3)])
        proc = _run([self._tool("opt"), "-passes=verify", "-disable-output",
                     str(trunc)], ROOT, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()

