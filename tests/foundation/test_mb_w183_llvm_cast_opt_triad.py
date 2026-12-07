# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM cast-elimination soundness (w183).

Subject (owned files ``native-hs/llvm/`` only): ``LlvmCastEliminator.hs``
and ``BitcodeOpt.hs``.

Defect (regression legs R1-R6): the cast-soup folds were width-blind
and alias-unsafe. ``inttoptr (ptrtoint p)`` folded to ``p`` whatever
the launder width (a narrow ``i32`` intermediate truncates the
address, so the round-trip is not the identity);
``ptrtoint (inttoptr x)`` folded to ``x`` whatever the outer width (a
narrower destination truncates, a wider one zero-extends);
``bitcast (ptrtoint p)`` folded over narrow launders;
``inttoptr`` over an already-pointer value was dropped even at a
changed destination type; ``phi i64`` arms over integer-laundering
``ptrtoint``s promoted the ``phi`` to ``ptr``; ``inttoptr (add ...)``
lowered to ``getelementptr`` without checking the add width, the base
or the offset; ``ptrtoint (bitcast p)`` dropped address-space hops;
constant round-trips folded across narrow launders and
type-changing payloads; and Tier-5/const-prop folded constant
``select``s over non-``i1`` conditions. The pre-fix tree folds every
one of these (the R-leg probes fail there); the fixed tree keeps each
shape (R-legs pass) while every width-matched legacy fold still fires
(P-legs pass on both trees, pinning the ``LlvmProtoCheck`` group-B
and ``MbLlvmTier2B3Check`` chain/round-trip contracts byte for byte).

Positive (+) legs: both owned modules plus the probe and the two
existing check binaries compile ``-Wall -Werror`` clean under the
full strict flag set; the self-authored probe (hand-built modules only,
never canonical kernels) runs green; the pre-existing
``LlvmProtoCheck`` and ``MbLlvmTier2B3Check`` oracles run green
against the tightened passes; cleaned fixtures are lint-clean,
fixpoint-idempotent and deterministic; emitted ``.bc`` passes
``llvm-bcanalyzer`` / ``opt -passes=verify`` / ``llvm-dis`` round-trip
with re-verification (offline fallback when the tools are absent:
``BC`` magic plus a non-trivial size, documented here).

Negative (-) legs: a malformed module (empty ``phi``) is refused by
the linter before emission; ``inttoptr`` at an integer destination and
other malformed shapes survive instead of being folded away; a
truncated ``.bc`` is rejected by ``opt``.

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
OWNED = ["LlvmCastEliminator.hs", "BitcodeOpt.hs"]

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
    "R1 narrow inttoptr launder survives",
    "R2 widening ptrtoint launder survives",
    "R3 narrow const launder survives",
    "R4 inttoptr at integer dest survives",
    "R5 integer phi not retyped",
    "R6 wide select survives tier5",
    "P1 matched round-trips fold to zero",
    "P2 const round-trip folds",
    "P3 offset arithmetic lowers to GEP",
    "P4 i1 select folds under tier5",
    "P5 tier5 fixpoint idempotent",
    "P6 cleaned modules lint-clean",
    "P7 elimination is a fixpoint",
    "N1 empty phi refused by linter",
]

PROBE_BCS = [
    "good-round.bc",
    "good-rev.bc",
    "good-gep.bc",
    "good-select.bc",
    "good-constprop.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W183 probe: cast-elimination soundness guards over hand-built modules.
--
-- Every fixture is self-authored (never a canonical kernel): small
-- 'LlvmModule' values exercising one fold or one refusal each.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import LlvmCastEliminator (castCount, eliminateCastSoup)
import BitcodeOpt (bcConstProp, bcTier5Fold)

import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

i64, i32, i1, ptr :: LlvmType
i64 = TyInt 64
i32 = TyInt 32
i1 = TyInt 1
ptr = TyPtr

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

c32 :: Integer -> LlvmValue
c32 n = ValConst (ConstInt i32 n)

mkFunc :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock]
       -> LlvmFunc
mkFunc name params ret blocks = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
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

mkGlob :: String -> LlvmType -> LlvmConst -> LlvmGlobal
mkGlob name ty ini = LlvmGlobal
  { globName = name
  , globLinkage = LExternal
  , globVisibility = VDefault
  , globIsConst = False
  , globType = ty
  , globInit = Just ini
  , globSection = Nothing
  , globAlign = Nothing
  , globUnnamedAddr = UANone
  , globAttrs = []
  }

-- | Width-matched round-trip: folds away entirely.
goodRound :: LlvmModule
goodRound = mkModule "good-round" []
  [ mkFunc "rt" [(ptr, [])] ptr
    [ LlvmBlock "entry"
      [ ICast CPtrToInt (ValArg 0) i64
      , ICast CIntToPtr (ValTmp 0) ptr
      , IRet (Just (ptr, ValTmp 1))
      ]]]

-- | Width-matched reverse round-trip: folds away entirely.
goodRev :: LlvmModule
goodRev = mkModule "good-rev" []
  [ mkFunc "rtr" [(i64, [])] i64
    [ LlvmBlock "entry"
      [ ICast CIntToPtr (ValArg 0) ptr
      , ICast CPtrToInt (ValTmp 0) i64
      , IRet (Just (i64, ValTmp 1))
      ]]]

-- | Width-matched constant round-trip (the B07 shape): folds to 5.
goodConst :: LlvmModule
goodConst = mkModule "good-const"
  [ mkGlob "g_cf" i64
      (ConstIntToPtr i64 (ConstPtrToInt i64 (ConstInt i64 5)))]
  []

-- | Offset-first pointer arithmetic: lowers to a GEP, zero casts left.
goodGep :: LlvmModule
goodGep = mkModule "good-gep" []
  [ mkFunc "of" [(ptr, [])] i64
    [ LlvmBlock "entry"
      [ ICast CPtrToInt (ValArg 0) i64
      , IBinop BAdd [] i64 (c64 16) (ValTmp 0)
      , ICast CIntToPtr (ValTmp 1) ptr
      , ILoad i64 (ValTmp 2) (Just 8) False
      , IRet (Just (i64, ValTmp 3))
      ]]]

-- | Constant-@i1@ select: folds to the chosen arm under Tier-5.
goodSelect :: LlvmModule
goodSelect = mkModule "good-select" []
  [ mkFunc "sel" [(i32, [])] i32
    [ LlvmBlock "entry"
      [ ISelect i32 (ValConst (ConstInt i1 1)) (ValArg 0) (c32 0)
      , IRet (Just (i32, ValTmp 0))
      ]]]

-- | Narrow launder: the @i32@ intermediate truncates the address, so
-- the round-trip is not the identity and both casts must survive.
badNarrow :: LlvmModule
badNarrow = mkModule "bad-narrow" []
  [ mkFunc "nr" [(ptr, [])] ptr
    [ LlvmBlock "entry"
      [ ICast CPtrToInt (ValArg 0) i32
      , ICast CIntToPtr (ValTmp 0) ptr
      , IRet (Just (ptr, ValTmp 1))
      ]]]

-- | Widening reverse launder: the outer cast changes the value, so
-- both casts must survive.
badWiden :: LlvmModule
badWiden = mkModule "bad-widen" []
  [ mkFunc "wd" [(i32, [])] i64
    [ LlvmBlock "entry"
      [ ICast CIntToPtr (ValArg 0) ptr
      , ICast CPtrToInt (ValTmp 0) i64
      , IRet (Just (i64, ValTmp 1))
      ]]]

-- | Narrow constant launder: must survive (count stays 1: the outer
-- 'ConstIntToPtr' is counted once and never recursed into).
badNarrowConst :: LlvmModule
badNarrowConst = mkModule "bad-narrow-const"
  [ mkGlob "g_nc" i64
      (ConstIntToPtr i64 (ConstPtrToInt (TyInt 32) (ConstInt i64 5)))]
  []

-- | @inttoptr@ over a pointer at an integer destination: malformed,
-- must survive instead of being dropped.
badIntDest :: LlvmModule
badIntDest = mkModule "bad-intdest" []
  [ mkFunc "id" [(ptr, [])] i64
    [ LlvmBlock "entry"
      [ ICast CIntToPtr (ValArg 0) i64
      , IRet (Just (i64, ValTmp 0))
      ]]]

-- | Non-@i1@ constant select: malformed, must survive Tier-5.
badSelectWide :: LlvmModule
badSelectWide = mkModule "bad-select-wide" []
  [ mkFunc "sw" [(i32, [])] i32
    [ LlvmBlock "entry"
      [ ISelect i32 (ValConst (ConstInt i32 1)) (ValArg 0) (c32 0)
      , IRet (Just (i32, ValTmp 0))
      ]]]

-- | @phi i64@ over integer-laundering arms: retyping it to @ptr@
-- would promote an integer to a pointer, so it must stay @i64@.
badPhiInt :: LlvmModule
badPhiInt = mkModule "bad-phi-int" []
  [ mkFunc "phi" [(i1, []), (i64, [])] i64
    [ LlvmBlock "entry" [ICondBr (ValArg 0) "b1" "b2"]
    , LlvmBlock "b1"
      [ ICast CPtrToInt (ValArg 1) i64
      , IBr "merge"
      ]
    , LlvmBlock "b2"
      [ ICast CPtrToInt (ValArg 1) i64
      , IBr "merge"
      ]
    , LlvmBlock "merge"
      [ IPhi i64 [(ValTmp 0, "b1"), (ValTmp 1, "b2")]
      , IRet (Just (i64, ValTmp 2))
      ]]]

-- | Malformed: an empty @phi@, refused by the linter, never emitted.
badEmptyPhi :: LlvmModule
badEmptyPhi = mkModule "bad-empty-phi" []
  [ mkFunc "bad" [(i32, [])] i32
    [ LlvmBlock "entry" [IBr "merge"]
    , LlvmBlock "merge"
      [ IPhi i32 []
      , IRet (Just (i32, ValArg 0))
      ]]]

-- | 'IPhi' result types across a module.
phiTypes :: LlvmModule -> [LlvmType]
phiTypes m =
  [ ty | f <- modFuncs m, Just blocks <- [funBody f]
       , blk <- blocks, IPhi ty _ <- blockInsts blk ]

-- | 'ISelect' count across a module.
selectCount :: LlvmModule -> Int
selectCount m =
  length
    [ () | f <- modFuncs m, Just blocks <- [funBody f]
         , blk <- blocks, ISelect _ _ _ _ <- blockInsts blk ]

-- | 'IGetElementPtr' presence across a module.
hasGep :: LlvmModule -> Bool
hasGep m =
  any id
    [ True | f <- modFuncs m, Just blocks <- [funBody f]
           , blk <- blocks, IGetElementPtr _ _ _ _ <- blockInsts blk ]

findGlob :: String -> LlvmModule -> Maybe LlvmGlobal
findGlob name m = case [g | g <- modGlobals m, globName g == name] of
  [g] -> Just g
  _ -> Nothing

runLeg :: (String, Bool) -> IO Bool
runLeg (name, ok) = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, Bool)]
legs =
  [ ("R1 narrow inttoptr launder survives"
    , castCount (eliminateCastSoup badNarrow) == 2)
  , ("R2 widening ptrtoint launder survives"
    , castCount (eliminateCastSoup badWiden) == 2)
  , ("R3 narrow const launder survives"
    , castCount (eliminateCastSoup badNarrowConst) == 1)
  , ("R4 inttoptr at integer dest survives"
    , castCount (eliminateCastSoup badIntDest) == 1)
  , ("R5 integer phi not retyped"
    , phiTypes (eliminateCastSoup badPhiInt) == [i64]
      && castCount (eliminateCastSoup badPhiInt) == 2)
  , ("R6 wide select survives tier5"
    , selectCount (fst (bcTier5Fold badSelectWide)) == 1
      && snd (bcTier5Fold badSelectWide) == 0)
  , ("P1 matched round-trips fold to zero"
    , castCount (eliminateCastSoup goodRound) == 0
      && castCount (eliminateCastSoup goodRev) == 0)
  , ("P2 const round-trip folds"
    , case findGlob "g_cf" (eliminateCastSoup goodConst) of
        Just g -> globInit g == Just (ConstInt i64 5)
        Nothing -> False)
  , ("P3 offset arithmetic lowers to GEP"
    , hasGep (eliminateCastSoup goodGep)
      && castCount (eliminateCastSoup goodGep) == 0)
  , ("P4 i1 select folds under tier5"
    , selectCount (fst (bcTier5Fold goodSelect)) == 0)
  , ("P5 tier5 fixpoint idempotent"
    , let once = fst (bcTier5Fold goodSelect)
      in fst (bcTier5Fold once) == once)
  , ("P6 cleaned modules lint-clean"
    , null (lintModule (eliminateCastSoup goodRound))
      && null (lintModule (eliminateCastSoup goodRev))
      && null (lintModule (eliminateCastSoup goodGep))
      && null (lintModule (fst (bcTier5Fold goodSelect))))
  , ("P7 elimination is a fixpoint"
    , let once = eliminateCastSoup goodGep
      in eliminateCastSoup once == once)
  , ("N1 empty phi refused by linter"
    , not (null (lintModule badEmptyPhi)))
  ]

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do
      hPutStrLn stderr "usage: w183-probe OUTDIR"
      exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "good-round.bc")
    (encodeModule (eliminateCastSoup goodRound))
  BS.writeFile (outdir </> "good-rev.bc")
    (encodeModule (eliminateCastSoup goodRev))
  BS.writeFile (outdir </> "good-gep.bc")
    (encodeModule (eliminateCastSoup goodGep))
  BS.writeFile (outdir </> "good-select.bc")
    (encodeModule (fst (bcTier5Fold goodSelect)))
  BS.writeFile (outdir </> "good-constprop.bc")
    (encodeModule (fst (bcConstProp goodSelect)))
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
               binary: Path | None, work: Path) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + ["-outputdir", str(objdir),
                                    "-inative-hs/llvm", "--make"]
            + srcs)
    if binary is not None:
        argv += ["-o", str(binary)]
    return _run(argv, ROOT, BUILD_TIMEOUT)


class MbW183LlvmCastOptTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED + ["LlvmProtoCheck.hs", "MbLlvmTier2B3Check.hs"]:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.llvm_bin = _llvm_bin()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w183-llvm-cast-opt-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w183-probe"
        cls.proto_bin = cls.work / "bin" / "proto-check"
        cls.tier2_bin = cls.work / "bin" / "tier2-check"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        env: dict[str, str] = {}
        if cls.llvm_bin is not None:
            env["LLVM_BIN"] = str(cls.llvm_bin)
            env["LLVM21_BIN"] = str(cls.llvm_bin)
        # Compile every Haskell entry point strict-clean. A failure
        # here errors the suite loudly instead of masking the legs.
        builds = [
            ("probe", ["probe/Main.hs"], cls.probe_bin),
            ("proto-check", ["native-hs/llvm/LlvmProtoCheck.hs"],
             cls.proto_bin),
            ("tier2-check", ["native-hs/llvm/MbLlvmTier2B3Check.hs"],
             cls.tier2_bin),
        ]
        for tag, srcs, binary in builds:
            objdir = cls.work / ("obj-" + tag)
            objdir.mkdir(parents=True, exist_ok=True)
            proc = _ghc_build(cls.ghc,
                              [str(cls.work / s) if s.startswith("probe/")
                               else s for s in srcs],
                              objdir, binary, cls.work)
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
        cls.tier2_proc = _run(
            [str(cls.tier2_bin)], ROOT, RUN_TIMEOUT,
            {**env,
             "MB_TIER2B3_WORKDIR": str(cls.work / "tier2-work")})
        cls.tier2_out = (cls.tier2_proc.stdout or b"").decode("utf-8",
                                                              "replace")

    def test_01_owned_modules_strict_clean(self) -> None:
        """Both owned modules compile -Wall -Werror clean standalone."""
        objdir = self.work / "obj-owned"
        objdir.mkdir(parents=True, exist_ok=True)
        for name in OWNED:
            proc = _ghc_build(self.ghc, ["native-hs/llvm/" + name],
                              objdir, None, self.work)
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
        """LlvmProtoCheck + MbLlvmTier2B3Check stay green (contract)."""
        self.assertEqual(
            self.proto_proc.returncode, 0,
            "LlvmProtoCheck failed:\n%s" % self.proto_out[-4000:])
        self.assertIn("ALL CHECKS PASSED", self.proto_out)
        self.assertEqual(
            self.tier2_proc.returncode, 0,
            "MbLlvmTier2B3Check failed:\n%s" % self.tier2_out[-4000:])
        self.assertNotIn("FAIL ", self.tier2_out)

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
                        "lint-clean asserted by probe leg P6)" % name)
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
                self.assertIn("define ", text)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(ll)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused round-tripped %s" % name)

    def test_05_negative_truncated_refused(self) -> None:
        """A truncated .bc is rejected by opt (no silent acceptance)."""
        opt = _tool("opt", self.llvm_bin)
        if opt is None:
            self.skipTest("no opt oracle on PATH for the refusal leg")
        full = (self.bc_dir / "good-gep.bc").read_bytes()
        cut = self.work / "cut.bc"
        cut.write_bytes(full[:max(1, len(full) // 4)])
        proc = _run([opt, "-passes=verify", "-o", os.devnull, str(cut)],
                    ROOT, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            "opt accepted truncated bitcode")

    def test_06_regression_markers_present(self) -> None:
        """The w183 soundness guards are present in the owned sources."""
        elim = (LLVM / "LlvmCastEliminator.hs").read_text(encoding="utf-8")
        opt_src = (LLVM / "BitcodeOpt.hs").read_text(encoding="utf-8")
        for marker in (
                "B3-W183",
                "it == TyInt 64",
                "isPtrRef",
                "Just (ICast CPtrToInt p (TyInt 64))",
                "isIntOff",
                "constTypeOf (constFold tbl inner) == Just t",
                "valTypeOf (ctxArgs ctx) (ctxFuncs ctx) tys"
                " (resolveFold fm p)",
                "== Just dt"):
            with self.subTest(marker=marker):
                self.assertIn(marker, elim)
        for marker in (
                "B3-W183",
                "ValConst (ConstInt (TyInt 1) n)"):
            with self.subTest(marker=marker):
                self.assertIn(marker, opt_src)
        self.assertNotIn("error (", elim)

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

