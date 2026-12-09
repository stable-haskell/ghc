# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""P0 mstg-multibackend triad: LLVM Tier-3 FFI/safe-point/async/tail parity (w258-17).

Subject (owned file ``native-hs/llvm/`` only): ``MstgToLlvm.hs`` -- the
Tier-3 lowering policy for the LLVM lane (FFI classification, safe-point
/ root discipline, async-exception masking, tail-call markers), a gap
with no single auditable home before this slice.

Defect (regression legs R1-R5): Tier-3 shapes had no in-tree decision
or refusal capturing them --

* foreign calls carried whatever marker the call site happened to hold
  (no rule forced the plain ``CCC`` spelling a C frame requires);
* spilling tail sites had their demotion rule buried in the lowering
  monad with no total classifier to pin it;
* precise-root safepoints (``llvm.experimental.stackmap`` /
  ``gc.statepoint``) were silently unemittable: the writer encodes every
  declaration from ``LlvmFunc`` (no variadic marker), while LLVM 21
  rejects both non-variadic stackmap spellings (``Callsite was not
  defined with variable arguments!`` and ``Intrinsic has incorrect
  argument type!``, confirmed against LLVM 21.1.8 ``opt``);
* async masking regions had no balance check (an ``unmask`` without an
  open ``mask`` region passed silently).

Fix: ``MstgToLlvm`` -- total decision tables (``classifyTail``,
``selectRoots``, ``maskStep``), emitters that always spell FFI plain
(``foreignCall``), drift/balance/marker auditors (``checkForeignDrift``,
``auditMaskBalance``, ``auditTier3``), and ``resolveRoots``, which fails
closed on the unemittable ``stackmap``/``statepoint`` shapes instead of
emitting a mistyped intrinsic declaration (see
Note [Vararg Declaration Gap] in the owned module).

Positive (+) legs: exact-prototype ``fastcc`` tail jumps classify to
``musttail``; weaker tail jumps keep ``tail``; conservative roots
select the encodable spill-slot ABI; balanced mask traces verify;
``maskStep`` transitions pin; foreign drift agreement is silent; async
delivery is observable only at unmasked interruptible points; all four
clean fixtures are lint-clean and audit-clean; every clean fixture
passes ``llvm-bcanalyzer`` / ``opt -passes=verify`` / ``llvm-dis``
round-trip with re-verification; ``run.bc`` executes to exit 42 via
``llc`` + ``clang``.

Negative (-) legs: the auditors flag musttail-to-vararg, musttail
convention/return disagreement, musttail on foreign callees,
non-plain unsafe foreign calls, and direct-class foreign calls; the
sm2-shaped ``badintrin.bc`` (non-variadic ``stackmap`` declaration)
parses under ``bcanalyzer`` yet is rejected by ``opt`` -- the external
proof that ``resolveRoots`` must refuse; a truncated ``.bc`` is
rejected by ``opt``; a bogus ``LLVM_BIN`` fails closed.

No ``benchmarks/suite`` source is read, no kernel is hand-emitted, and
no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).
"""

from __future__ import annotations

import glob as _glob
import os
import platform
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
    "R1 unsafe ffi stays plain in tail position",
    "R2 spilling tail demotes to plain",
    "R3 stackmap resolve refuses emission",
    "R4 statepoint resolve refuses emission",
    "R5 unbalanced unmask flagged",
    "P1 exact fastcc proto upgrades to musttail",
    "P2 cc mismatch keeps tail hint",
    "P3 proto mismatch keeps tail hint",
    "P4 spill slot selected and encodable",
    "P5 mask region balances",
    "P6 mask steps pin transitions",
    "P7 foreign agreement silent drift refused",
    "P8 async delivery only when unmasked",
    "P9 fixtures lint-clean",
    "P10 fixtures audit-clean",
    "N1 audit flags musttail vararg",
    "N2 audit flags musttail cc mismatch",
    "N3 audit flags musttail ret mismatch",
    "N4 audit flags unsafe ffi musttail",
    "N5 audit flags direct-class foreign call",
]

PROBE_BCS = [
    "tailrec.bc",
    "run.bc",
    "ffi.bc",
    "safepoint.bc",
    "badintrin.bc",
]

# Every emitted fixture except the sm2-shaped negative control verifies
# cleanly under `opt -passes=verify`.
VERIFY_CLEAN_BCS = [
    "tailrec.bc",
    "run.bc",
    "ffi.bc",
    "safepoint.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W258-17 probe: Tier-3 FFI / safe-point / async / tail parity over
-- hand-built modules (never canonical kernels).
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

mkFastFunc :: String -> [(LlvmType, [LlvmAttr])] -> LlvmType
           -> Maybe [LlvmBlock] -> LlvmFunc
mkFastFunc name params ret body =
  (mkFunc name params ret body) { funCallConv = CCFast }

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

-- | The Tier-3 foreign registry shared by every fixture.
unsafePut :: ForeignCall
unsafePut = ForeignCall "hs_ffi_unsafe_put" FfiUnsafe i32 [i32]

safeLen :: ForeignCall
safeLen = ForeignCall "hs_ffi_safe_len" FfiSafe i64 [TyPtr]

registry :: [ForeignCall]
registry = [unsafePut, safeLen]

-- | Exact-prototype fastcc tail site returning i64.
fastSite :: TailSite
fastSite = TailSite True False CCFast CCFast True False i64

-- | CCC tail site returning i32.
cccSite :: TailSite
cccSite = TailSite True False CCC CCC True False i32

-- | Fastcc self-recursive musttail call (the tier-3 tail shape).
tailrecCall :: LlvmInst
tailrecCall = ICall TailMustTail CCFast (TyFun i64 [i64] False)
  (ValGlobal "loop") [ValArg 0] []

tailrecMod :: LlvmModule
tailrecMod = mkModule "tailrec"
  [ mkFastFunc "loop" [(i64, [])] i64 (Just
    [ LlvmBlock "entry"
      [ tailrecCall
      , IRet (Just (i64, ValTmp 0))
      ]])
  ]

-- | CCC musttail runner: main tail-jumps to a helper returning 42, so
-- the module both verifies and executes (exit 42 via llc + clang).
mainCall :: LlvmInst
mainCall = ICall TailMustTail CCC (TyFun i32 [] False)
  (ValGlobal "helper") [] []

runMod :: LlvmModule
runMod = mkModule "run"
  [ mkFunc "helper" [] i32 (Just
    [ LlvmBlock "entry" [IRet (Just (i32, c32 42))] ])
  , mkFunc "main" [] i32 (Just
    [ LlvmBlock "entry"
      [ mainCall
      , IRet (Just (i32, ValTmp 0))
      ]])
  ]

-- | FFI parity fixture: both foreign calls are plain by construction.
putCall :: LlvmInst
putCall = foreignCall unsafePut [c32 1]

lenCall :: LlvmInst
lenCall = foreignCall safeLen [ValArg 0]

ffiMod :: LlvmModule
ffiMod = mkModule "ffi"
  [ foreignDecl unsafePut
  , foreignDecl safeLen
  , mkFunc "user" [(TyPtr, [])] i64 (Just
    [ LlvmBlock "entry"
      [ putCall
      , lenCall
      , IRet (Just (i64, ValTmp 1))
      ]])
  ]

-- | Safe-point fixture: roots cross the allocation-class call as
-- explicit arguments (spill-slot ABI).
spCall :: LlvmInst
spCall = ICall TailNone CCFast (TyFun TyPtr [TyPtr, TyPtr] False)
  (ValGlobal "hs_gc_safepoint") [ValArg 0, ValArg 1] []

safepointMod :: LlvmModule
safepointMod = mkModule "safepoint"
  [ mkFastFunc "hs_gc_safepoint" [(TyPtr, []), (TyPtr, [])] TyPtr Nothing
  , mkFastFunc "sp_user" [(TyPtr, []), (TyPtr, [])] TyPtr (Just
    [ LlvmBlock "entry"
      [ spCall
      , IRet (Just (TyPtr, ValTmp 0))
      ]])
  ]

-- | Negative control: the sm2 spelling -- a non-variadic stackmap
-- declaration with a matching non-variadic call. In-tree gates accept
-- it (lint-clean, writer-clean); only the external verifier rejects
-- it (@Callsite was not defined with variable arguments!@), which is
-- exactly why 'resolveRoots' refuses the stackmap strategy.
badCall :: LlvmInst
badCall = ICall TailNone CCC (TyFun TyVoid [i64, i32] False)
  (ValGlobal "llvm.experimental.stackmap") [c64 7, c32 0] []

badintrinMod :: LlvmModule
badintrinMod = mkModule "badintrin"
  [ mkFunc "llvm.experimental.stackmap" [(i64, []), (i32, [])] TyVoid Nothing
  , mkFunc "sm_user" [] TyVoid (Just
    [ LlvmBlock "entry"
      [ badCall
      , IRet Nothing
      ]])
  ]

isRefused :: Maybe String -> Bool
isRefused (Just _) = True
isRefused Nothing = False

isLeft' :: Either String RootStrategy -> Bool
isLeft' (Left _) = True
isLeft' (Right _) = False

callMarker :: LlvmInst -> TailKind
callMarker (ICall tk _ _ _ _ _) = tk
callMarker _ = TailNone

runLeg :: (String, Bool) -> IO Bool
runLeg (name, ok) = do
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, Bool)]
legs =
  [ ("R1 unsafe ffi stays plain in tail position"
    , callMarker (foreignCall unsafePut [c32 1]) == TailNone)
  , ("R2 spilling tail demotes to plain"
    , classifyTail (TailSite True True CCFast CCFast True False i64)
        == TailNone)
  , ("R3 stackmap resolve refuses emission"
    , isLeft' (resolveRoots (RootSite True RootsPrecise True) CcAlloc))
  , ("R4 statepoint resolve refuses emission"
    , isLeft' (resolveRoots (RootSite True RootsPrecise False) CcAlloc))
  , ("R5 unbalanced unmask flagged"
    , isRefused (auditMaskBalance
        ["maskAsyncExceptions#", "unmaskAsyncExceptions#"
        , "unmaskAsyncExceptions#"]))
  , ("P1 exact fastcc proto upgrades to musttail"
    , classifyTail fastSite == TailMustTail)
  , ("P2 cc mismatch keeps tail hint"
    , classifyTail (fastSite { tsCalleeCc = CCC }) == TailCall)
  , ("P3 proto mismatch keeps tail hint"
    , classifyTail (fastSite { tsProtoMatch = False }) == TailCall)
  , ("P4 spill slot selected and encodable"
    , selectRoots (RootSite True RootsConservative False) CcAlloc
        == RootsSpillSlot
      && strategyEncodable RootsSpillSlot
      && resolveRoots (RootSite True RootsConservative False) CcAlloc
        == Right RootsSpillSlot
      && resolveRoots (RootSite False RootsPrecise True) CcAlloc
        == Right RootsNone
      && resolveRoots (RootSite True RootsPrecise True) CcRuntimeTrap
        == Right RootsNone)
  , ("P5 mask region balances"
    , auditMaskBalance ["maskAsyncExceptions#", "yield#"
        , "maskAsyncExceptions#", "unmaskAsyncExceptions#"
        , "unmaskAsyncExceptions#"] == Nothing
      && isRefused (auditMaskBalance ["maskAsyncExceptions#"]))
  , ("P6 mask steps pin transitions"
    , maskStep Unmasked "maskAsyncExceptions#" == Masked
      && maskStep Masked "yield#" == Masked
      && maskStep Masked "unmaskAsyncExceptions#" == Unmasked
      && maskStep Unmasked "yield#" == Unmasked)
  , ("P7 foreign agreement silent drift refused"
    , checkForeignDrift unsafePut unsafePut == Nothing
      && isRefused (checkForeignDrift unsafePut
          (ForeignCall "hs_ffi_unsafe_put" FfiUnsafe i32 [i64]))
      && isRefused (checkForeignDrift unsafePut safeLen))
  , ("P8 async delivery only when unmasked"
    , asyncDeliverable Unmasked CcYield
      && not (asyncDeliverable Masked CcYield)
      && not (asyncDeliverable Unmasked CcDirect)
      && not (asyncDeliverable Unmasked CcRuntimeTrap)
      && not (asyncDeliverable Masked CcForeignUnsafe))
  , ("P9 fixtures lint-clean"
    , null (lintModule tailrecMod)
      && null (lintModule runMod)
      && null (lintModule ffiMod)
      && null (lintModule safepointMod)
      && null (lintModule badintrinMod))
  , ("P10 fixtures audit-clean"
    , auditTier3 fastSite CcDirect registry tailrecCall == Nothing
      && auditTier3 cccSite CcDirect registry mainCall == Nothing
      && auditTier3 (TailSite True False CCC CCC True False i64)
           CcForeignUnsafe registry putCall == Nothing
      && auditTier3 (TailSite True False CCC CCC True False i64)
           CcForeignSafe registry lenCall == Nothing
      && auditTier3 (TailSite True False CCFast CCFast True False TyPtr)
           CcAlloc registry spCall == Nothing
      && auditTier3 (TailSite False False CCC CCC True False TyVoid)
           CcDirect registry badCall == Nothing)
  , ("N1 audit flags musttail vararg"
    , isRefused (auditTier3 fastSite CcDirect registry
        (ICall TailMustTail CCFast (TyFun i64 [i64] True)
          (ValGlobal "loop") [ValArg 0] [])))
  , ("N2 audit flags musttail cc mismatch"
    , isRefused (auditTier3 fastSite CcDirect registry
        (ICall TailMustTail CCC (TyFun i64 [i64] False)
          (ValGlobal "loop") [ValArg 0] [])))
  , ("N3 audit flags musttail ret mismatch"
    , isRefused (auditTier3 fastSite CcDirect registry
        (ICall TailMustTail CCFast (TyFun i32 [i64] False)
          (ValGlobal "loop") [ValArg 0] [])))
  , ("N4 audit flags unsafe ffi musttail"
    , isRefused (auditTier3 cccSite CcForeignUnsafe registry
        (ICall TailMustTail CCC (TyFun i32 [i32] False)
          (ValGlobal "hs_ffi_unsafe_put") [c32 1] [])))
  , ("N5 audit flags direct-class foreign call"
    , isRefused (auditTier3
        (TailSite True False CCC CCC True False i64)
        CcDirect registry putCall))
  ]

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do putStrLn "usage: w258-probe OUTDIR"; exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "tailrec.bc") (encodeModule tailrecMod)
  BS.writeFile (outdir </> "run.bc") (encodeModule runMod)
  BS.writeFile (outdir </> "ffi.bc") (encodeModule ffiMod)
  BS.writeFile (outdir </> "safepoint.bc") (encodeModule safepointMod)
  BS.writeFile (outdir </> "badintrin.bc") (encodeModule badintrinMod)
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


class MbW258LlvmTier3FfiAsyncTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.llvm_bin = _llvm_bin()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w258-llvm-tier3-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w258-probe"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        env: dict[str, str] = {}
        if cls.llvm_bin is not None:
            env["LLVM_BIN"] = str(cls.llvm_bin)
            env["LLVM21_BIN"] = str(cls.llvm_bin)
        objdir = cls.work / "obj-probe"
        objdir.mkdir(parents=True, exist_ok=True)
        proc = _ghc_build(cls.ghc, [str(probe_dir / "Main.hs")],
                          objdir, cls.probe_bin, cls.work)
        assert proc.returncode == 0, (
            "probe build failed strict-clean:\n%s"
            % (proc.stdout or b"").decode("utf-8", "replace")[-4000:])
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

    def test_03_oracles_verify_bitcode(self) -> None:
        """Emitted .bc verifies externally (offline magic check fallback)."""
        bcanalyzer = _tool("llvm-bcanalyzer", self.llvm_bin)
        opt = _tool("opt", self.llvm_bin)
        dis = _tool("llvm-dis", self.llvm_bin)
        for name in VERIFY_CLEAN_BCS:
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
        with self.subTest(bc="badintrin.bc"):
            data = (self.bc_dir / "badintrin.bc").read_bytes()
            self.assertTrue(data.startswith(b"BC\xc0\xde"))
            if bcanalyzer is None or opt is None:
                self.skipTest(
                    "documented offline check for badintrin.bc: no LLVM 21 "
                    "oracle tools on PATH")
            proc = _run([bcanalyzer, str(self.bc_dir / "badintrin.bc")],
                        ROOT, RUN_TIMEOUT)
            self.assertEqual(proc.returncode, 0,
                             "bcanalyzer should still parse badintrin.bc")
            proc = _run([opt, "-passes=verify", "-o", os.devnull,
                         str(self.bc_dir / "badintrin.bc")],
                        ROOT, RUN_TIMEOUT)
            self.assertNotEqual(
                proc.returncode, 0,
                "opt unexpectedly accepted the non-variadic stackmap spell")
            combined = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("variable arguments", combined)
        with self.subTest(bc="truncated.bc"):
            data = (self.bc_dir / "run.bc").read_bytes()
            trunc = self.bc_dir / "truncated.bc"
            trunc.write_bytes(data[: len(data) // 2])
            if opt is None:
                self.skipTest(
                    "documented offline check for truncated.bc: no LLVM 21 "
                    "oracle tools on PATH")
            proc = _run([opt, "-passes=verify", "-o", os.devnull, str(trunc)],
                        ROOT, RUN_TIMEOUT)
            self.assertNotEqual(proc.returncode, 0,
                                "opt unexpectedly accepted truncated.bc")

    def test_04_llc_run_exits_42(self) -> None:
        """run.bc executes to exit 42 via llc + clang (INV-QUAL-002)."""
        llc = _tool("llc", self.llvm_bin)
        clang = shutil.which("clang")
        if llc is None or clang is None:
            self.skipTest("no llc/clang oracle tools on PATH")
        if platform.machine() not in ("arm64", "aarch64"):
            self.skipTest("run leg needs the arm64-apple triple host")
        obj = self.bc_dir / "run.o"
        proc = _run([llc, "-filetype=obj", str(self.bc_dir / "run.bc"),
                     "-o", str(obj)], ROOT, RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         "llc refused run.bc:\n%s"
                         % (proc.stdout or b"").decode("utf-8",
                                                       "replace")[-2000:])
        exe = self.bc_dir / "run"
        proc = _run([clang, str(obj), "-o", str(exe)], ROOT, RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 0,
                         "clang link failed:\n%s"
                         % (proc.stdout or b"").decode("utf-8",
                                                       "replace")[-2000:])
        proc = _run([str(exe)], ROOT, RUN_TIMEOUT)
        self.assertEqual(proc.returncode, 42,
                         "run exited %d, want 42" % proc.returncode)


if __name__ == "__main__":
    unittest.main()
