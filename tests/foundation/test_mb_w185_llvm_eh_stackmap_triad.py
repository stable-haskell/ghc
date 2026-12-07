# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM EH/stackmap bitcode & closure checks (w185-09).

Subject (owned files ``native-hs/llvm/`` only): ``CmmLlvmToBitcode.hs``,
``LlvmTypedClosureBuilder.hs`` and ``LlvmIrQualityAudit.hs``.

Defect (regression legs R1-R6): the old lane silently accepted
malformed shapes that ``opt -passes=verify`` rejects. An exotic
calling convention (``CCOther 999``) passed the quality gate; a
non-power-of-two alignment (``Just 3``) on globals and on
``load``/``store`` accesses passed; an out-of-range ``getelementptr``
struct step passed; a negative constructor tag and a tag/payload
arity mismatch passed; and an exotic GHC numeric convention plus an
empty ThinLTO label reached the lowering boundary unchecked. The
pre-fix tree lets every one of these through (the R-leg probes fail
there); the fixed tree refuses each one (R-legs pass) while every
previously valid shape still passes (P-legs green on both trees,
pinning the ``LlvmProtoCheck`` contract byte for byte).

Positive (+) legs: all three owned modules compile ``-Wall -Werror``
clean under the full strict flag set; the self-authored probe
(hand-built modules only, never canonical kernels) runs green; the
pre-existing ``LlvmProtoCheck`` oracle runs green against the
tightened gate; emitted ``.bc`` passes ``llvm-bcanalyzer`` /
``opt -passes=verify`` / ``llvm-dis`` round-trip with re-verification
(offline fallback when the tools are absent: ``BC`` magic plus a
non-trivial size, documented here).

Negative (-) legs: checked smart constructors refuse empty names,
out-of-range tags/alignments/indices; a non-integer GEP pointer step
and a step past a scalar are refused by the audit; a truncated ``.bc``
is rejected by ``opt``.

No ``benchmarks/suite`` source is read, no kernel is hand-emitted, and
no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
OWNED = [
    "CmmLlvmToBitcode.hs",
    "LlvmTypedClosureBuilder.hs",
    "LlvmIrQualityAudit.hs",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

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

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 exotic convention refused",
    "R2 unaligned alignment refused",
    "R3 out-of-range struct step refused",
    "R4 negative tag refused",
    "R5 arity mismatch refused",
    "R6 checked lowering refuses exotic CC and empty thin label",
    "P1 convention allowlists agree",
    "P2 checked constructors accept valid inputs",
    "P3 good closure module audits clean",
    "P4 good closure module lints clean",
    "P5 valid GEP and tag shapes pass",
    "P6 supported conventions audit clean",
    "N1 checked builders refuse empty names",
    "N2 malformed GEP steps refused",
]

PROBE_BCS = [
    "good-closure.bc",
    "good-decls.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W185-09 probe: bitcode and closure layout refusals over hand-built modules.
--
-- Every fixture is self-authored (never a canonical kernel): small
-- 'LlvmModule' values exercising one refusal or one acceptance each.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import LlvmTypedClosureBuilder
import LlvmIrQualityAudit
import CmmLlvmToBitcode
  ( supportedCallConv, requireSupportedCallConv
  , lowerCallConvChecked, requireThinLabel )
import qualified GHC.Llvm as G

import Data.Either (isLeft, isRight)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

ptr :: LlvmType
ptr = TyPtr

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)

mkFunc :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])]
       -> [LlvmBlock] -> LlvmFunc
mkFunc name cc ret params blocks = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = ret
  , funParams = params
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just blocks
  }

mkDecl :: String -> CallConv -> LlvmFunc
mkDecl name cc = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = cc
  , funRetType = i64
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Nothing
  }

mkGlob :: String -> LlvmType -> Maybe LlvmConst -> Maybe Int -> LlvmGlobal
mkGlob name ty ini al = LlvmGlobal
  { globName = name
  , globLinkage = LInternal
  , globVisibility = VDefault
  , globIsConst = True
  , globType = ty
  , globInit = ini
  , globSection = Nothing
  , globAlign = al
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

mkModule :: String -> [LlvmGlobal] -> [LlvmFunc] -> LlvmModule
mkModule name globs funcs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = name
  , modGlobals = globs
  , modAliases = []
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

isBadCC :: QualityIssue -> Bool
isBadCC (BadCallConv _ _) = True
isBadCC _ = False

isBadAlign :: QualityIssue -> Bool
isBadAlign (BadAlign _ _) = True
isBadAlign _ = False

isBadGep :: QualityIssue -> Bool
isBadGep (BadFieldOffset _ _) = True
isBadGep _ = False

isBadTag :: QualityIssue -> Bool
isBadTag (BadTagPayload _ _) = True
isBadTag _ = False

hasIssue :: (QualityIssue -> Bool) -> Either [QualityIssue] () -> Bool
hasIssue p (Left issues) = any p issues
hasIssue _ (Right ()) = False

trivial :: String -> LlvmFunc
trivial name =
  mkFunc name CCC TyVoid [] [LlvmBlock "entry" [IRet Nothing]]

-- | Exotic convention the old gate passed silently.
badCC :: LlvmModule
badCC = mkModule "bad-cc" []
  [mkFunc "bad" (CCOther 999) TyVoid []
    [LlvmBlock "entry" [IRet Nothing]]]

-- | Non-power-of-two global alignment.
badAlignGlob :: LlvmModule
badAlignGlob = mkModule "bad-align"
  [mkGlob "g_al" i64 (Just (ConstInt i64 1)) (Just 3)] [trivial "t"]

-- | Non-power-of-two load access alignment.
badAlignAccess :: LlvmModule
badAlignAccess = mkModule "bad-access" []
  [mkFunc "ld" CCC i64 [(ptr, [])]
    [LlvmBlock "entry"
      [ ILoad i64 (ValArg 0) (Just 3) False
      , IRet (Just (i64, ValTmp 0)) ]]]

-- | Struct step past the last field of @conType 1 1@.
badGep :: LlvmModule
badGep = mkModule "bad-gep" []
  [mkFunc "gep" CCC ptr [(ptr, [])]
    [LlvmBlock "entry"
      [ IGetElementPtr True (conType 1 1) (ValArg 0) [c64 0, c32 5]
      , IRet (Just (ptr, ValTmp 0)) ]]]

-- | Negative constructor tag.
badTag :: LlvmModule
badTag = mkModule "bad-tag"
  [mkGlob "g_tag" (conType 0 1)
    (Just (ConstStruct [ConstInt i64 (-1), ConstInt i64 2])) (Just 8)]
  [trivial "t"]

-- | Payload arity mismatch: two payload words for one field.
badArity :: LlvmModule
badArity = mkModule "bad-arity"
  [mkGlob "g_ar" (conType 1 0)
    (Just (ConstStruct
      [ConstInt i64 1, ConstInt i64 2, ConstInt i64 3])) (Just 8)]
  [trivial "t"]

-- | Non-integer GEP pointer step.
badGepBase :: LlvmModule
badGepBase = mkModule "bad-gepbase" []
  [mkFunc "gb" CCC ptr [(ptr, [])]
    [LlvmBlock "entry"
      [ IGetElementPtr True (conType 1 0) (ValArg 0) [ValGlobal "g"]
      , IRet (Just (ptr, ValTmp 0)) ]]]

-- | Step past a scalar element type.
badGepScalar :: LlvmModule
badGepScalar = mkModule "bad-gepscalar" []
  [mkFunc "gs" CCC i64 [(ptr, [])]
    [LlvmBlock "entry"
      [ IGetElementPtr True i64 (ValArg 0) [c64 0, c64 1]
      , IRet (Just (i64, ValTmp 0)) ]]]

-- | The good closure: static con plus thunk, a @fastcc@ code symbol
-- and a worker built entirely from typed builder combinators.
goodCon :: LlvmGlobal
goodCon = mkConGlobal "con_entry" 1 ["code_sym"] [7]

goodThunk :: LlvmGlobal
goodThunk = mkThunkGlobal "thunk_entry" "code_sym" []

goodCode :: LlvmFunc
goodCode = mkCodeDecl "code_sym" 1

goodWork :: LlvmFunc
goodWork =
  let sty = conType 1 1
      (res, insts) = runCb $ do
        _fld <- loadField (ValArg 0) sty 1 ptr
        callDirect "code_sym" CCFast ptr [ptr] [ValArg 0]
  in mkFunc "work" CCFast ptr [(ptr, [])]
       [LlvmBlock "entry" (insts ++ [IRet (Just (ptr, res))])]

goodClosure :: LlvmModule
goodClosure =
  mkModule "good-closure" [goodCon, goodThunk] [goodCode, goodWork]

-- | One declaration per supported convention.
goodDecls :: LlvmModule
goodDecls = mkModule "good-decls" []
  [ mkDecl "d_ccc" CCC
  , mkDecl "d_fast" CCFast
  , mkDecl "d_ghc" CCGhc
  , mkDecl "d_tail" CCTail
  , mkDecl "d_cold" (CCOther 9)
  , mkDecl "d_std" (CCOther 64)
  ]

supported :: [CallConv]
supported = [CCC, CCFast, CCGhc, CCTail, CCOther 9, CCOther 64]

runLeg :: (String, Bool) -> IO Bool
runLeg (name, ok) = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, Bool)]
legs =
  [ ("R1 exotic convention refused"
    , hasIssue isBadCC (auditModuleQuality badCC)
      && isLeft (requireSupportedCallConv (CCOther 999)))
  , ("R2 unaligned alignment refused"
    , hasIssue isBadAlign (auditModuleQuality badAlignGlob)
      && hasIssue isBadAlign (auditModuleQuality badAlignAccess))
  , ("R3 out-of-range struct step refused"
    , hasIssue isBadGep (auditModuleQuality badGep))
  , ("R4 negative tag refused"
    , hasIssue isBadTag (auditModuleQuality badTag))
  , ("R5 arity mismatch refused"
    , hasIssue isBadTag (auditModuleQuality badArity))
  , ("R6 checked lowering refuses exotic CC and empty thin label"
    , isLeft (lowerCallConvChecked (G.CC_Ncc 999))
      && isLeft (requireThinLabel True "")
      && requireThinLabel True "m" == Right ()
      && requireThinLabel False "" == Right ()
      && lowerCallConvChecked G.CC_Fastcc == Right CCFast)
  , ("P1 convention allowlists agree"
    , all supportedCallConv supported
      && all auditSupportedCallConv supported
      && all (\f -> supportedCallConv f == auditSupportedCallConv f)
             (supported ++ [CCOther 999, CCOther 0, CCOther 255])
      && not (supportedCallConv (CCOther 999))
      && requireSupportedCallConv CCC == Right ())
  , ("P2 checked constructors accept valid inputs"
    , isRight (mkConGlobalChecked "c" 1 ["p"] [2])
      && isRight (mkThunkGlobalChecked "t" "code" ["x"])
      && isRight (gepFieldChecked (ValArg 0) (conType 1 0) 0)
      && isRight (loadFieldChecked (ValArg 0) (conType 1 0) 0 ptr)
      && isRight (storeFieldChecked (ValArg 0) (conType 1 0) 0 (c64 1))
      && checkAlignBytes (Just 8) == Right ()
      && checkAlignBytes Nothing == Right ()
      && checkPapArity 2 == Right ()
      && checkThunkPayload 1 == Right ())
  , ("P3 good closure module audits clean"
    , auditModuleQuality goodClosure == Right ())
  , ("P4 good closure module lints clean"
    , null (lintModule goodClosure))
  , ("P5 valid GEP and tag shapes pass"
    , gepStepsOk (conType 1 1) [c64 0, c32 1]
      && gepStepsOk (TyArray 3 i64) [c64 0, c64 2]
      && gepStepsOk (conType 0 0) []
      && conTagPayloadOk (mkGlob "plain" i64 (Just (ConstInt i64 5)) (Just 8))
      && conTagPayloadOk (mkGlob "decl" (conType 1 0) Nothing (Just 8)))
  , ("P6 supported conventions audit clean"
    , auditModuleQuality goodDecls == Right ())
  , ("N1 checked builders refuse empty names"
    , isLeft (mkConGlobalChecked "" 1 [] [])
      && isLeft (mkThunkGlobalChecked "t" "" [])
      && isLeft (checkAlignBytes (Just 3))
      && isLeft (checkAlignBytes (Just 0))
      && isLeft (checkConPayload (-1) 0 0)
      && isLeft (checkConPayload (2 ^ (64 :: Int)) 0 0)
      && isLeft (checkFieldIndex (conType 1 0) 5)
      && isLeft (checkFieldIndex (TyInt 64) 0)
      && isLeft (checkPapArity (-1))
      && isLeft (checkThunkPayload (-1)))
  , ("N2 malformed GEP steps refused"
    , hasIssue isBadGep (auditModuleQuality badGepBase)
      && hasIssue isBadGep (auditModuleQuality badGepScalar))
  ]

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do
      hPutStrLn stderr "usage: w185-09-probe OUTDIR"
      exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "good-closure.bc") (encodeModule goodClosure)
  BS.writeFile (outdir </> "good-decls.bc") (encodeModule goodDecls)
  if and results then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    cands.extend(
        sorted(_glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise unittest.SkipTest("no pinned GHC 9.14 oracle on PATH")
    return cands[0]


def _llvm_bin() -> Path | None:
    env = os.environ.get("LLVM_BIN")
    if env and Path(env).is_dir():
        return Path(env)
    cands = sorted(_glob.glob("/nix/store/*-llvm-21.1.8/bin"))
    for cand in cands:
        if all((Path(cand) / t).is_file()
               for t in ("llvm-bcanalyzer", "opt", "llvm-dis")):
            return Path(cand)
    return None


def _tool(name: str, llvm_bin: Path | None) -> str | None:
    if llvm_bin is not None:
        cand = llvm_bin / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    found = shutil.which(name)
    return found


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


def _ghc_build(ghc: str, srcs: list[str], objdir: Path,
               binary: Path | None, work: Path,
               extra: list[str] | None = None) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + (extra or []) + ["-outputdir", str(objdir),
                                                   "-inative-hs/llvm",
                                                   "--make"] + srcs)
    if binary is not None:
        argv += ["-o", str(binary)]
    return _run(argv, ROOT, BUILD_TIMEOUT)


class MbW185LlvmEhStackmapTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED + ["LlvmProtoCheck.hs"]:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.llvm_bin = _llvm_bin()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w185-llvm-eh-stackmap-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w185-09-probe"
        cls.proto_bin = cls.work / "bin" / "proto-check"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        env: dict[str, str] = {}
        if cls.llvm_bin is not None:
            env["LLVM_BIN"] = str(cls.llvm_bin)
            env["LLVM21_BIN"] = str(cls.llvm_bin)
        # Compile every Haskell entry point strict-clean. A failure
        # here errors the suite loudly instead of masking the legs.
        # The probe needs -package ghc: it exercises the Cmm lowering
        # boundary (checked convention lowering) directly.
        builds = [
            ("probe", ["probe/Main.hs"], cls.probe_bin, ["-package", "ghc"]),
            ("proto-check", ["native-hs/llvm/LlvmProtoCheck.hs"],
             cls.proto_bin, []),
        ]
        for tag, srcs, binary, extra in builds:
            objdir = cls.work / ("obj-" + tag)
            objdir.mkdir(parents=True, exist_ok=True)
            proc = _ghc_build(cls.ghc,
                              [str(cls.work / s) if s.startswith("probe/")
                               else s for s in srcs],
                              objdir, binary, cls.work, extra)
            assert proc.returncode == 0, (
                "%s build failed strict-clean:\n%s"
                % (tag, (proc.stdout or b"").decode("utf-8",
                                                    "replace")[-4000:]))
        cls.bc_dir = cls.work / "bc"
        cls.bc_dir.mkdir(parents=True, exist_ok=True)
        cls.probe_proc = _run([str(cls.probe_bin), str(cls.bc_dir)],
                              ROOT, RUN_TIMEOUT, env)
        cls.probe_out = (cls.probe_proc.stdout or b"").decode("utf-8",
                                                               "replace")
        for name in PROBE_BCS:
            assert (cls.bc_dir / name).is_file(), (
                "probe did not emit %s:\n%s" % (name, cls.probe_out[-2000:]))
        cls.check_env = env
        cls.proto_proc = _run(
            [str(cls.proto_bin)], ROOT, RUN_TIMEOUT,
            {**env, "PROTO_OUT": str(cls.work / "proto-out")})
        cls.proto_out = (cls.proto_proc.stdout or b"").decode("utf-8",
                                                              "replace")

    def test_01_owned_modules_strict_clean(self) -> None:
        """All three owned modules compile -Wall -Werror clean standalone."""
        objdir = self.work / "obj-owned"
        objdir.mkdir(parents=True, exist_ok=True)
        for name in OWNED:
            extra = ["-package", "ghc"] if name == "CmmLlvmToBitcode.hs" else []
            with self.subTest(module=name):
                proc = _ghc_build(self.ghc, ["native-hs/llvm/" + name],
                                  objdir, None, self.work, extra)
                self.assertEqual(
                    proc.returncode, 0,
                    "%s is not strict-clean:\n%s" % (
                        name, (proc.stdout or b"").decode("utf-8",
                                                          "replace")[-4000:]))

    def test_02_probe_legs_green(self) -> None:
        """The self-authored probe runs green: every R/P/N leg passes."""
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_03_existing_checks_green(self) -> None:
        """LlvmProtoCheck stays green against the tightened gate (contract)."""
        self.assertEqual(
            self.proto_proc.returncode, 0,
            "LlvmProtoCheck failed:\n%s" % self.proto_out[-4000:])
        self.assertIn("ALL CHECKS PASSED", self.proto_out)

    def test_04_oracles_verify_bitcode(self) -> None:
        """Emitted .bc verifies externally (offline magic check fallback)."""
        bcanalyzer = _tool("llvm-bcanalyzer", self.llvm_bin)
        opt = _tool("opt", self.llvm_bin)
        dis = _tool("llvm-dis", self.llvm_bin)
        for name in PROBE_BCS:
            with self.subTest(bc=name):
                data = (self.bc_dir / name).read_bytes()
                self.assertTrue(data.startswith(b"BC\xc0\xde"),
                                "%s has a bad bitcode signature" % name)
                self.assertGreater(len(data), 32,
                                   "%s is suspiciously small" % name)
                if bcanalyzer is None or opt is None or dis is None:
                    self.skipTest(
                        "documented offline check for %s: no LLVM 21 "
                        "oracle tools on PATH (magic + size asserted, "
                        "lint-clean asserted by probe leg P4)" % name)
                proc = _run([bcanalyzer, str(self.bc_dir / name)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "bcanalyzer refused %s" % name)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(self.bc_dir / name)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused %s" % name)
                ll = self.bc_dir / (name + ".ll")
                proc = _run([dis, str(self.bc_dir / name), "-o", str(ll)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "llvm-dis refused %s" % name)
                text = ll.read_text(encoding="utf-8", errors="replace")
                if name == "good-closure.bc":
                    self.assertIn("define ", text)
                else:
                    self.assertIn("declare ", text)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(ll)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused round-tripped %s" % name)

    def test_05_negative_truncated_refused(self) -> None:
        """A truncated .bc is rejected by opt (no silent acceptance)."""
        opt = _tool("opt", self.llvm_bin)
        if opt is None:
            self.skipTest("no opt oracle on PATH for the refusal leg")
        full = (self.bc_dir / "good-closure.bc").read_bytes()
        cut = self.work / "cut.bc"
        cut.write_bytes(full[:max(1, len(full) // 4)])
        proc = _run([opt, "-passes=verify", "-o", os.devnull, str(cut)],
                    ROOT, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            "opt accepted truncated bitcode")

    def test_06_regression_markers_present(self) -> None:
        """The w185-09 refusal guards are present in the owned sources."""
        cmm = (LLVM / "CmmLlvmToBitcode.hs").read_text(encoding="utf-8")
        for marker in (
                "W185-09",
                "supportedCallConv",
                "requireSupportedCallConv",
                "lowerCallConvChecked",
                "requireThinLabel",
                "CCOther n) = n == 9 || n == 64"):
            with self.subTest(marker=marker):
                self.assertIn(marker, cmm)
        builder = (LLVM / "LlvmTypedClosureBuilder.hs").read_text(
            encoding="utf-8")
        for marker in (
                "W185-09",
                "checkConPayload",
                "checkThunkPayload",
                "checkPapArity",
                "checkFieldIndex",
                "checkAlignBytes",
                "mkConGlobalChecked",
                "mkThunkGlobalChecked",
                "gepFieldChecked",
                "loadFieldChecked",
                "storeFieldChecked"):
            with self.subTest(marker=marker):
                self.assertIn(marker, builder)
        audit = (LLVM / "LlvmIrQualityAudit.hs").read_text(encoding="utf-8")
        for marker in (
                "W185-09",
                "BadCallConv",
                "BadAlign",
                "BadFieldOffset",
                "BadTagPayload",
                "auditSupportedCallConv",
                "validAlignBytes",
                "gepStepsOk",
                "conTagPayloadOk"):
            with self.subTest(marker=marker):
                self.assertIn(marker, audit)
        for name, src in (("CmmLlvmToBitcode.hs", cmm),
                          ("LlvmTypedClosureBuilder.hs", builder),
                          ("LlvmIrQualityAudit.hs", audit)):
            with self.subTest(module=name):
                self.assertNotIn("error (", src)

    def test_07_no_partial_prelude(self) -> None:
        """No partial Prelude remains in the owned files (INV-QUAL-004)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|fromLeft|fromRight|read|error"
            r"|undefined)\b")
        for name in OWNED:
            with self.subTest(module=name):
                hits = []
                for num, line in enumerate(
                        (LLVM / name).read_text(
                            encoding="utf-8").splitlines(), 1):
                    code = line.split("--", 1)[0]
                    for found in banned.finditer(code):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])


if __name__ == "__main__":
    unittest.main()


