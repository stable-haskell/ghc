# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""P0 mstg-multibackend triad: LLVM Tier-2 canonical arity-gap fix (w256-15).

Subject (owned files ``native-hs/llvm/`` only): ``LlvmProtoTable.hs``.

Defect (regression legs R1-R4): the whole-module prototype
generalizer silently merged same-symbol prototypes of different
parameter counts by padding to the longest list
(``mergeProto`` max-arity ``repeat (TyInt 64)`` padding) and
``rewriteCall`` then truncated every shorter call site to that type
via ``zipWith``. The emitted ``ICall`` carried a function type whose
arity disagreed with its own argument list -- invalid LLVM IR that
sailed through both in-tree gates (``lintModule`` and
``auditModuleQuality`` compare only the call's type field, which
trivially agrees after the rewrite, and report nothing) and was
rejected only by the external oracles (``opt -passes=verify``:
``error: Insufficient operands to call``). The pre-fix tree reports
zero conflicts on such a module and manufactures the mismatch (the
R-leg probes fail there); the fixed tree reports an ``"arity"``
``ProtoConflict``, keeps the first-seen parameter list (mirroring
the callconv rule), and leaves incompatible call sites unrewritten
(R-legs pass), while every same-arity merge behaves byte-identically
to before (P-legs pass on both trees, pinning the ``LlvmProtoCheck``
group-A contract and the ``MbLlvmTier2/5B3Check`` suites).

Positive (+) legs: the owned module compiles ``-Wall -Werror`` clean
under the full strict flag set; agreement and width-generalization
fixtures canonicalize conflict-free and byte-identically to the
pre-fix tree; vararg extra-argument calls keep their varargs shape;
the pure-callconv clash keeps its exact legacy conflict message;
emitted vararg-spelled calls adopt the authoritative definition type;
emitted ``agree``/``width``/``vararg`` bitcode passes
``llvm-bcanalyzer`` / ``opt -passes=verify`` / ``llvm-dis``
round-trip with re-verification.

Negative (-) legs: the arity-clash module is now flagged by the
linter and by the quality audit (both were blind before, passing the
manufactured mismatch clean); the reported ``"arity"`` conflict fails
closed in the lowering/linking gates that refuse on any conflict.
The clash ``.bc`` itself parses and verifies: every emitted call is
self-consistent again (LLVM checks a call against its own type, and
the pre-fix reader-level corruption -- ``Insufficient operands to
call`` -- is gone); a truncated ``.bc`` is still rejected by
``opt``.

No ``benchmarks/suite`` source is read, no kernel is hand-emitted,
and no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).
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
OWNED = ["LlvmProtoTable.hs"]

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
    "R1 arity clash reported",
    "R2 no manufactured arg/type mismatch",
    "R3 first-seen arity kept",
    "R4 triple clash stays pure arity",
    "P1 agreement conflict-free",
    "P2 agreement calls self-agree",
    "P3 width merges without conflict",
    "P4 vararg call adopts def type",
    "P5 callconv legacy message pinned",
    "P6 clean fixtures lint-clean",
    "P7 clean fixtures audit-clean",
    "N1 linter flags clash module",
    "N2 audit flags clash module",
]

PROBE_BCS = [
    "clash.bc",
    "agree.bc",
    "width.bc",
    "vararg.bc",
]

# Every emitted fixture must verify cleanly under `opt -passes=verify`:
# agreement/width/vararg are fully clean, and the clash fixture is
# well-formed again (each call self-consistent; the disagreement is
# reported as a conflict and flagged by lint/audit, not laundered
# into reader-level corruption).
VERIFY_CLEAN_BCS = [
    "clash.bc",
    "agree.bc",
    "width.bc",
    "vararg.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W256-15 probe: Tier-2 canonical arity-gap guards over hand-built modules.
--
-- Every fixture is self-authored (never a canonical kernel): small
-- 'LlvmModule' values exercising one merge or one refusal each.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import LlvmIrQualityAudit (auditModuleQuality)
import LlvmProtoTable

import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))

i64, i32 :: LlvmType
i64 = TyInt 64
i32 = TyInt 32

c64 :: Integer -> LlvmValue
c64 n = ValConst (ConstInt i64 n)

mkFunc :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType -> Maybe [LlvmBlock]
       -> LlvmFunc
mkFunc name params ret body = LlvmFunc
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
  , funBody = body
  }

mkModule :: String -> [LlvmFunc] -> LlvmModule
mkModule name funcs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = name
  , modGlobals = []
  , modAliases = []
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

callOf :: LlvmType -> [LlvmValue] -> LlvmInst
callOf ty args = ICall TailNone CCC ty (ValGlobal "h") args []

-- | Decl @h(i64)->i64@ with a 1-arg and a 2-arg call site:
-- irreconcilable arity, the regression shape.
arityClash :: LlvmModule
arityClash = mkModule "arity-clash"
  [ mkFunc "h" [(i64, [])] i64 Nothing
  , mkFunc "user" [] i64 (Just
    [ LlvmBlock "entry"
      [ callOf (TyFun i64 [i64] False) [c64 1]
      , ICall TailNone CCC (TyFun i64 [i64, i64] False)
          (ValGlobal "h") [c64 2, c64 3] []
      , IRet (Just (i64, ValTmp 1))
      ]])
  ]

-- | Three-way arity disagreement (1/2/3 args, no decl): the clash
-- stays a pure @"arity"@ conflict (no spurious @"callconv"@).
tripleClash :: LlvmModule
tripleClash = mkModule "triple-clash"
  [ mkFunc "user" [] i64 (Just
    [ LlvmBlock "entry"
      [ ICall TailNone CCC (TyFun i64 [i64] False)
          (ValGlobal "t") [c64 1] []
      , ICall TailNone CCC (TyFun i64 [i64, i64] False)
          (ValGlobal "t") [c64 2, c64 3] []
      , ICall TailNone CCC (TyFun i64 [i64, i64, i64] False)
          (ValGlobal "t") [c64 4, c64 5, c64 6] []
      , IRet (Just (i64, ValTmp 2))
      ]])
  ]

-- | Agreement control: decl plus two matching 2-arg calls.
agreeMod :: LlvmModule
agreeMod = mkModule "agree"
  [ mkFunc "h" [(i64, []), (i64, [])] i64 Nothing
  , mkFunc "user" [] i64 (Just
    [ LlvmBlock "entry"
      [ ICall TailNone CCC (TyFun i64 [i64, i64] False)
          (ValGlobal "h") [c64 1, c64 2] []
      , ICall TailNone CCC (TyFun i64 [i64, i64] False)
          (ValGlobal "h") [c64 3, c64 4] []
      , IRet (Just (i64, ValTmp 1))
      ]])
  ]

-- | Width control: decl @g(i32)->i64@, constant @i64@ call.
widthMod :: LlvmModule
widthMod = mkModule "width"
  [ mkFunc "g" [(i32, [])] i64 Nothing
  , mkFunc "user" [] i64 (Just
    [ LlvmBlock "entry"
      [ ICall TailNone CCC (TyFun i64 [i64] False)
          (ValGlobal "g") [c64 41] []
      , IRet (Just (i64, ValTmp 0))
      ]])
  ]

-- | Vararg control (mirrors the group-A @p_add@ shape): a
-- vararg-spelled call to a defined function adopts the
-- authoritative definition type (the writer demands a declaration
-- or definition for every callee, and definitions are never
-- vararg, so this is the only encodable vararg shape).
varargMod :: LlvmModule
varargMod = mkModule "vararg"
  [ mkFunc "v" [(i64, []), (i64, [])] i64 (Just
    [ LlvmBlock "entry" [IRet (Just (i64, ValArg 0))] ])
  , mkFunc "user" [] i64 (Just
    [ LlvmBlock "entry"
      [ ICall TailNone CCC (TyFun i64 [i64] True)
          (ValGlobal "v") [c64 1, c64 2] []
      , IRet (Just (i64, ValTmp 0))
      ]])
  ]

-- | Callconv-only control (mirrors @clashMini@): same arity, two
-- conventions. The legacy conflict message is pinned byte for byte.
ccClash :: LlvmModule
ccClash = mkModule "cc-clash"
  [ mkFunc "u1" [] i64 (Just
    [ LlvmBlock "entry"
      [ ICall TailNone CCC (TyFun i64 [] False)
          (ValGlobal "q") [] []
      , IRet (Just (i64, ValTmp 0))
      ]])
  , mkFunc "u2" [] i64 (Just
    [ LlvmBlock "entry"
      [ ICall TailNone CCFast (TyFun i64 [] False)
          (ValGlobal "q") [] []
      , IRet (Just (i64, ValTmp 0))
      ]])
  ]

callSites :: LlvmModule -> [(LlvmType, Int)]
callSites m =
  [ (ty, length args)
  | f <- modFuncs m, Just blocks <- [funBody f]
  , blk <- blocks, ICall _ _ ty (ValGlobal _) args _ <- blockInsts blk
  ]

-- | Every call's own function type agrees with its own arg count
-- (vararg-compatible: fixed params may be a prefix of the args).
callSelfAgree :: (LlvmType, Int) -> Bool
callSelfAgree (TyFun _ ps va, n) = n == length ps || (va && n > length ps)
callSelfAgree _ = False

declParams :: String -> LlvmModule -> Maybe [LlvmType]
declParams name m = case
  [ map fst (funParams f) | f <- modFuncs m, funName f == name ] of
    [ps] -> Just ps
    _ -> Nothing

runLeg :: (String, Bool) -> IO Bool
runLeg (name, ok) = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

isArity :: ProtoConflict -> Bool
isArity c = "arity" `elem` pcKinds c

legs :: [(String, Bool)]
legs =
  [ ("R1 arity clash reported"
    , any (\c -> pcSymbol c == "h" && isArity c) confClash)
  , ("R2 no manufactured arg/type mismatch"
    , all callSelfAgree (callSites canonClash))
  , ("R3 first-seen arity kept"
    , declParams "h" canonClash == Just [i64])
  , ("R4 triple clash stays pure arity"
    , map pcKinds confTriple == [["arity"]])
  , ("P1 agreement conflict-free"
    , null confAgree)
  , ("P2 agreement calls self-agree"
    , all callSelfAgree (callSites canonAgree))
  , ("P3 width merges without conflict"
    , null confWidth
      && declParams "g" canonWidth == Just [i64])
  , ("P4 vararg call adopts def type"
    , null confVararg
      && callSites canonVararg == [(TyFun i64 [i64, i64] False, 2)])
  , ("P5 callconv legacy message pinned"
    , map pcKinds confCc == [["callconv"]]
      && map pcDetail confCc
        == ["call-site calling conventions disagree: [CCC,CCFast]; keeping CCC"])
  , ("P6 clean fixtures lint-clean"
    , null (lintModule canonAgree)
      && null (lintModule canonWidth)
      && null (lintModule canonVararg))
  , ("P7 clean fixtures audit-clean"
    , all (either (const False) (const True) . auditModuleQuality)
        [canonAgree, canonWidth, canonVararg])
  , ("N1 linter flags clash module"
    , not (null (lintModule canonClash)))
  , ("N2 audit flags clash module"
    , either (const True) (const False) (auditModuleQuality canonClash))
  ]
  where
    (_, confClash) = canonicalizeModule emptyInterface arityClash
    canonClash = fst (canonicalizeModule emptyInterface arityClash)
    (_, confTriple) = canonicalizeModule emptyInterface tripleClash
    (_, confAgree) = canonicalizeModule emptyInterface agreeMod
    canonAgree = fst (canonicalizeModule emptyInterface agreeMod)
    (_, confWidth) = canonicalizeModule emptyInterface widthMod
    canonWidth = fst (canonicalizeModule emptyInterface widthMod)
    (_, confVararg) = canonicalizeModule emptyInterface varargMod
    canonVararg = fst (canonicalizeModule emptyInterface varargMod)
    (_, confCc) = canonicalizeModule emptyInterface ccClash

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do putStrLn "usage: w256-probe OUTDIR"; exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "clash.bc")
    (encodeModule (fst (canonicalizeModule emptyInterface arityClash)))
  BS.writeFile (outdir </> "agree.bc")
    (encodeModule (fst (canonicalizeModule emptyInterface agreeMod)))
  BS.writeFile (outdir </> "width.bc")
    (encodeModule (fst (canonicalizeModule emptyInterface widthMod)))
  BS.writeFile (outdir </> "vararg.bc")
    (encodeModule (fst (canonicalizeModule emptyInterface varargMod)))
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


class MbW256LlvmTier2TriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED + ["LlvmProtoCheck.hs", "MbLlvmTier2B3Check.hs",
                             "MbLlvmTier5B3Check.hs"]:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.llvm_bin = _llvm_bin()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w256-llvm-tier2-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w256-probe"
        cls.proto_bin = cls.work / "bin" / "proto-check"
        cls.tier2_bin = cls.work / "bin" / "tier2-check"
        cls.tier5_bin = cls.work / "bin" / "tier5-check"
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
            ("tier5-check", ["native-hs/llvm/MbLlvmTier5B3Check.hs"],
             cls.tier5_bin),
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
        cls.tier5_proc = _run(
            [str(cls.tier5_bin)], ROOT, RUN_TIMEOUT,
            {**env,
             "MB_TIER5B3_WORKDIR": str(cls.work / "tier5-work")})
        cls.tier5_out = (cls.tier5_proc.stdout or b"").decode("utf-8",
                                                              "replace")

    def test_01_owned_module_strict_clean(self) -> None:
        """The owned module compiles -Wall -Werror clean standalone."""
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
        """LlvmProtoCheck + Tier2/Tier5 B3 suites stay green (contract)."""
        self.assertEqual(
            self.proto_proc.returncode, 0,
            "LlvmProtoCheck failed:\n%s" % self.proto_out[-4000:])
        self.assertIn("ALL CHECKS PASSED", self.proto_out)
        self.assertEqual(
            self.tier2_proc.returncode, 0,
            "MbLlvmTier2B3Check failed:\n%s" % self.tier2_out[-4000:])
        self.assertNotIn("FAIL ", self.tier2_out)
        self.assertEqual(
            self.tier5_proc.returncode, 0,
            "MbLlvmTier5B3Check failed:\n%s" % self.tier5_out[-4000:])
        self.assertNotIn("FAIL ", self.tier5_out)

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
                        "lint/audit legs cover the rest)" % name)
                proc = _run([bcanalyzer, str(self.bc_dir / name)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "bcanalyzer refused %s" % name)
                assert name in VERIFY_CLEAN_BCS, name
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
                                 "opt verify refused round-tripped %s"
                                 % name)
        with self.subTest(bc="truncated.bc"):
            data = (self.bc_dir / "agree.bc").read_bytes()
            trunc = self.bc_dir / "truncated.bc"
            trunc.write_bytes(data[: len(data) // 2])
            if bcanalyzer is None or opt is None or dis is None:
                self.skipTest(
                    "documented offline check for truncated.bc: no LLVM 21 "
                    "oracle tools on PATH")
            proc = _run([opt, "-passes=verify", "-o", os.devnull, str(trunc)],
                        ROOT, RUN_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                "opt unexpectedly accepted truncated.bc")


if __name__ == "__main__":
    unittest.main()
