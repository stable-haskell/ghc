# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w282-s10a triad: LLVM fastcc musttail + unboxed-tuple struct returns.
Regression: lowerCcTailSeq never checked the site vararg flag (a variadic
site graded TailNone by classifyTail still emitted musttail fastcc), and
the Cmm lane's struct-return/tail helpers (lowerType LMStructU, tailOf)
were unexported so the Cmm-shaped fastcc tuple-tail module was unprobeable.
Positive (+): harness emits (a) a musttail fastcc {i64,i64} self-tail module
via lowerFastccSeq and (b) a Cmm-shaped `tail call fastcc {i64,i64}` module
via CmmLlvmToBitcode.lowerType/tailOf/lowerCallConv; both pass
llvm-bcanalyzer + opt -passes=verify, (a) clang-links and runs 100k tail
laps O(1)-stack returning the tuple sum.
Negative (-): vararg site/ft, ret drift, packed/unpacked drift and proto
drift refuse at seq/audit/encode; truncated/garbage .bc fails the tools.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w282-s10a"
HARNESS_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import Control.Exception (ErrorCall, evaluate, try)
import CmmLlvmToBitcode (lowerCallConv, lowerType, tailOf)
import qualified GHC.Llvm as G
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvm (TailSite(..), auditFloatWideTail, classifyTail, lowerFastccSeq)
import System.Environment (getArgs)
import System.Exit (exitFailure)
failWith :: String -> IO a; failWith e = putStrLn e >> exitFailure
i64 :: LlvmType; i64 = TyInt 64
pairT :: LlvmType; pairT = TyStruct False [i64, i64]
ftPair :: LlvmType; ftPair = TyFun pairT [i64, i64] False
siteGood :: TailSite; siteGood = TailSite True False CCFast CCFast True False pairT
mkF :: String -> CallConv -> LlvmType -> [(LlvmType, [LlvmAttr])] -> LlvmType -> [LlvmBlock] -> LlvmFunc
mkF n cc r ps _ft b = LlvmFunc n LExternal VDefault cc r ps [] [] Nothing Nothing UANone Nothing (Just b)
mkM :: String -> [LlvmFunc] -> LlvmModule; mkM nm fs = LlvmModule "arm64-apple-macosx14.0.0" "" nm [] [] fs False
selfFn :: LlvmFunc
selfFn = case lowerFastccSeq siteGood ftPair (ValGlobal "self") [ValTmp 3, ValTmp 4] 5 of
  Right tailSeq -> mkF "self" CCFast pairT [(i64, []), (i64, [])] ftPair
    [ LlvmBlock "entry" [ICmp ICmpEq i64 (ValArg 0) (ValConst (ConstInt i64 0)), ICondBr (ValTmp 0) "base" "rec"]
    , LlvmBlock "base" [IInsertValue (ValConstTy pairT ConstUndef) (ValArg 1) [0], IInsertValue (ValTmp 1) (ValArg 1) [1], IRet (Just (pairT, ValTmp 2))]
    , LlvmBlock "rec" ([IBinop BSub [] i64 (ValArg 0) (ValConst (ConstInt i64 1)), IBinop BAdd [] i64 (ValArg 1) (ValArg 0)] ++ tailSeq) ]
  Left e -> error e
entryFn :: LlvmFunc
entryFn = mkF "hs_entry" CCC i64 [] ftPair [LlvmBlock "entry" [ICall TailNone CCFast ftPair (ValGlobal "self") [ValConst (ConstInt i64 100000), ValConst (ConstInt i64 0)] [], IExtractValue (ValTmp 0) [0], IExtractValue (ValTmp 0) [1], IBinop BAdd [] i64 (ValTmp 1) (ValTmp 2), IRet (Just (i64, ValTmp 3))]]
goodMod :: LlvmModule; goodMod = mkM "t" [selfFn, entryFn]
retPair :: LlvmValue -> [LlvmInst]
retPair v = [IInsertValue (ValConstTy pairT ConstUndef) v [0], IInsertValue (ValTmp 0) v [1], IRet (Just (pairT, ValTmp 1))]
cmmPairT :: LlvmType; cmmPairT = lowerType (G.LMStructU [G.LMInt 64, G.LMInt 64])
cmmFt :: LlvmType; cmmFt = TyFun cmmPairT [lowerType (G.LMInt 64), lowerType (G.LMInt 64)] False
cmmMod :: LlvmModule
cmmMod = mkM "c" [ mkF "gc" CCFast pairT [(i64, []), (i64, [])] cmmFt [LlvmBlock "entry" (retPair (ValArg 0))]
                 , mkF "caller" CCFast pairT [(i64, []), (i64, [])] cmmFt [LlvmBlock "entry" [ICall (tailOf G.TailCall) (lowerCallConv G.CC_Fastcc) cmmFt (ValGlobal "gc") [ValArg 0, ValArg 1] [], IRet (Just (pairT, ValTmp 0))]] ]
badRetMod, badPackedMod :: LlvmModule
badRetMod = mkM "t" [mkF "caller" CCFast i64 [(i64, []), (i64, [])] ftPair [LlvmBlock "entry" [ICall TailMustTail CCFast ftPair (ValGlobal "gc") [ValArg 0, ValArg 1] [], IRet (Just (i64, ValTmp 0))]], mkF "gc" CCFast pairT [(i64, []), (i64, [])] ftPair [LlvmBlock "entry" (retPair (ValArg 0))]]
badPackedMod = mkM "t" [mkF "caller" CCFast (TyStruct True [i64, i64]) [(i64, []), (i64, [])] ftPair [LlvmBlock "entry" [ICall TailMustTail CCFast ftPair (ValGlobal "gc") [ValArg 0, ValArg 1] [], IRet (Just (TyStruct True [i64, i64], ValTmp 0))]], mkF "gc" CCFast pairT [(i64, []), (i64, [])] ftPair [LlvmBlock "entry" (retPair (ValArg 0))]]
tryEnc :: String -> LlvmModule -> IO ()
tryEnc nm m = do { r <- try (evaluate (BS.length (encodeModule m))) :: IO (Either ErrorCall Int); case r of { Left e -> putStrLn (nm ++ "-REFUSED: " ++ show e); Right n -> putStrLn (nm ++ "-ACCEPTED len=" ++ show n) } }
seqProbe :: String -> TailSite -> LlvmType -> IO ()
seqProbe nm site ft = case lowerFastccSeq site ft (ValGlobal "gc") [ValArg 0, ValArg 1] 0 of { Left e -> putStrLn (nm ++ "-REFUSED: " ++ e); Right is -> putStrLn (nm ++ "-ACCEPTED " ++ show (length is)) }
probe :: IO ()
probe = do
  putStrLn ("CMMTY: " ++ show cmmPairT ++ " / " ++ show (lowerType (G.LMStruct [G.LMInt 64])))
  putStrLn ("CMMTAIL: " ++ show (tailOf G.TailCall) ++ " / " ++ show (tailOf G.StdCall) ++ " / " ++ show (lowerCallConv G.CC_Fastcc))
  putStrLn ("CLASSGOOD: " ++ show (classifyTail siteGood) ++ " / CLASSVARARG: " ++ show (classifyTail siteGood { tsVararg = True }))
  seqProbe "SEQGOOD" siteGood ftPair
  seqProbe "SEQVARARGSITE" siteGood { tsVararg = True } ftPair
  seqProbe "SEQVARARGFT" siteGood (TyFun pairT [i64, i64] True)
  seqProbe "SEQBADRET" siteGood { tsCallerRet = i64 } ftPair
  seqProbe "SEQBADPROTO" siteGood { tsProtoMatch = False } ftPair
  seqProbe "SEQSPILL" siteGood { tsSpillsStack = True } ftPair
  seqProbe "SEQCCDRIFT" siteGood { tsCallerCc = CCTail } ftPair
  putStrLn ("AUDITGOOD: " ++ show (auditFloatWideTail goodMod))
  tryEnc "BADRET" badRetMod; tryEnc "BADPACKED" badPackedMod
main :: IO ()
main = do { args <- getArgs; case args of { ["emit", o] -> BS.writeFile o (encodeModule goodMod) >> putStrLn "GOOD-WROTE"; ["emitcmm", o] -> BS.writeFile o (encodeModule cmmMod) >> putStrLn "CMM-WROTE"; ["probe"] -> probe; _ -> failWith "usage: emit|emitcmm|probe" } }'''
SHIM_C = '#include <stdio.h>\nextern long hs_entry(void);\nint main(void) { printf("%ld\\n", hs_entry()); return 0; }\n'
_BUILT: dict[str, str] = {}
def _run(a, t=600): return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, timeout=t, cwd=str(ROOT))
def _ghc() -> str:
    for c in [os.environ.get("PINNED_GHC")] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + sorted(glob.glob("/nix/store/*-ghc-9.14*/bin/ghc")) + [shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _build() -> Path:
    if "low" not in _BUILT:
        CACHE.mkdir(parents=True, exist_ok=True); (CACHE / "obj").mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        src = CACHE / "Harness.hs"; src.write_text(HARNESS_HS); out = CACHE / "bin" / "low"
        p = _run([_ghc(), "--make", "-O0", "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded", "-package", "ghc", "-package", "bytestring", "-inative-hs/llvm", "-main-is", "Main", "-outputdir", str(CACHE / "obj"), "-o", str(out), str(src)])
        assert p.returncode == 0, f"harness build failed:\n{p.stdout.decode()[-3000:]}"; _BUILT["low"] = str(out)
    return Path(_BUILT["low"])
class W282LlvmFastccTailTupleTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.low = _build(); cls.work = Path(tempfile.mkdtemp(prefix="w282-s10a-")); cls.bc = cls.work / "fastcc.bc"; cls.cmm = cls.work / "cmm.bc"
        for mode, dst in (("emit", cls.bc), ("emitcmm", cls.cmm)):
            p = _run([str(cls.low), mode, str(dst)], 120); assert p.returncode == 0, p.stdout.decode()[-2000:]
    def test_regression_vararg_site_and_cmm_helpers(self):
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("SEQVARARGSITE-REFUSED", "MstgToLlvm: fastcc musttail call to a variadic function type", "CLASSVARARG: TailNone", "CMMTY: TyStruct False [TyInt 64,TyInt 64]", "CMMTAIL: TailCall / TailNone / CCFast"): self.assertIn(needle, p)
    def test_positive_verify_tools_and_exec_parity(self):
        irs = {}
        for tag, bc in (("m", self.bc), ("c", self.cmm)):
            self.assertTrue(bc.read_bytes().startswith(b"BC\xc0\xde"))
            for argv in ([_tool("opt"), "-passes=verify", "-disable-output"], [_tool("llvm-bcanalyzer")]):
                p = _run(argv + [str(bc)], 180); self.assertEqual(p.returncode, 0, f"{argv}:\n{p.stdout.decode()[-2000:]}")
            d = _run([_tool("llvm-dis"), str(bc), "-o", "-"], 120); self.assertEqual(d.returncode, 0, d.stdout.decode()[-2000:]); irs[tag] = d.stdout.decode()
        self.assertIn("musttail call fastcc { i64, i64 }", irs["m"]); self.assertIn("tail call fastcc { i64, i64 }", irs["c"])
        self.assertIn("ret { i64, i64 }", irs["m"]); bc2 = self.work / "fastcc2.bc"; self.assertEqual(_run([str(self.low), "emit", str(bc2)], 120).returncode, 0); self.assertEqual(bc2.read_bytes(), self.bc.read_bytes())
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("SEQGOOD-ACCEPTED 2", "CLASSGOOD: TailMustTail", "AUDITGOOD: Nothing"): self.assertIn(needle, p)
        clang = shutil.which("clang") or self.skipTest("no clang"); (self.work / "shim.c").write_text(SHIM_C); exe = self.work / "target"
        p = _run([clang, "-O0", "-w", str(self.bc), str(self.work / "shim.c"), "-o", str(exe)], 300); self.assertEqual(p.returncode, 0, p.stdout.decode()[-2000:])
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stdout.decode()[-1000:]); self.assertEqual(got.stdout, b"10000100000\n")
    def test_negative_refusals(self):
        p = _run([str(self.low), "probe"], 120).stdout.decode()
        for needle in ("SEQVARARGFT-REFUSED", "SEQBADRET-REFUSED", "musttail return type disagrees with caller", "SEQBADPROTO-REFUSED", "without exact prototype agreement", "SEQSPILL-REFUSED", "caller-stack spill", "SEQCCDRIFT-REFUSED", "needs a fastcc caller", "BADRET-REFUSED", "BADPACKED-REFUSED"): self.assertIn(needle, p)
        bad = self.work / "trunc.bc"; bad.write_bytes(self.bc.read_bytes()[:64]); self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)]).returncode, 0)
        garb = self.work / "garb.bc"; garb.write_bytes(b"not bitcode at all"); self.assertNotEqual(_run([_tool("llvm-bcanalyzer"), str(garb)]).returncode, 0)
if __name__ == "__main__": unittest.main()
