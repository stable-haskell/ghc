#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w282-s10c: cross-module CAF/closure linkage + sorted metadata.

Regressions: (1) LPrivate CAF/closure referenced cross-module sealed
unpromoted behind an external declaration; (2) seal order followed argv
order, permuting GOT/info rows; (3) llvm.used metadata refused as a
duplicate export, entries unsorted. Positive (+): private CAF+closure
promote to LExternal, reversed orders seal byte-identically, llvm.used
sorted+deduped, driver --link-bc deterministic+runnable. Negative (-):
duplicate exports, missing symbols, driver misuse refuse.
"""
from __future__ import annotations
import glob, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / ".build" / "w282-s10c"; BIN = CACHE / "bin"; OBJ = CACHE / "obj"
LINK = ROOT / "native-hs/llvm/MstgLlvmMultiLink.hs"
DRV_SRC = ROOT / "native-hs/llvm/LlvmBitcodeDriver.hs"
LIB = "module Lib (cafVal, cafStr) where\ncafVal :: Int\ncafVal = 40 + 2\ncafStr :: String\ncafStr = \"w282-caf\"\n"
MAIN = "module Main (main) where\nimport Lib (cafVal, cafStr)\nmain :: IO ()\nmain = print (cafVal, cafStr, cafVal)\n"
PROBE = r'''
module Main (main) where
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import MstgLlvmMultiLink (LinkMember(..), sealLinkUnit)
i32,i64 :: LlvmType; i32=TyInt 32; i64=TyInt 64
fn :: String -> Linkage -> Maybe [LlvmBlock] -> LlvmFunc
fn n l b = LlvmFunc n l VDefault CCC i32 [] [] [] Nothing Nothing UANone Nothing b
ret0 :: [LlvmBlock]; ret0=[LlvmBlock "entry" [IRet (Just (i32, ValConst (ConstInt i32 0)))]]
mainRef :: LlvmFunc
mainRef = fn "main" LExternal (Just [LlvmBlock "entry"
  [ ILoad i64 (ValGlobal "Lib_caf") (Just 8) False
  , ICall TailNone CCC (TyFun i32 [] False) (ValGlobal "lib_closure") [] []
  , IBinop BAdd [] i64 (ValTmp 0) (ValConst (ConstInt i64 0))
  , ICast CTrunc (ValTmp 2) i32, IRet (Just (i32, ValTmp 3)) ]])
glob :: String -> Linkage -> LlvmType -> Maybe LlvmConst -> LlvmGlobal
glob n l t i = LlvmGlobal n l VDefault False t i Nothing (Just 8) UANone []
got :: String -> LlvmConst -> LlvmGlobal
got n c = glob n LExternal (TyArray 1 TyPtr) (Just (ConstArray [c]))
info :: Integer -> LlvmGlobal
info h = glob "__ghc_info_table" LExternal (TyArray 1 (TyStruct False [i64,i64])) (Just (ConstArray [ConstStruct [ConstInt i64 h, ConstInt i64 0]]))
used :: [String] -> LlvmGlobal
used ns = LlvmGlobal { globName="llvm.used", globLinkage=LAppending, globVisibility=VDefault,
  globIsConst=True, globType=TyArray (fromIntegral (length ns)) TyPtr, globSection=Just "llvm.metadata",
  globInit=Just (ConstArray [ConstGlobalAddr n|n<-ns]), globAlign=Nothing, globUnnamedAddr=UANone, globAttrs=[] }
mkMod :: String -> [LlvmGlobal] -> [LlvmFunc] -> LlvmModule
mkMod s gs fs = LlvmModule "" "" s gs [] fs False
libMod :: LlvmModule
libMod = mkMod "Lib" [glob "Lib_caf" LPrivate i64 (Just (ConstInt i64 7)), got "__ghc_entry_got" (ConstGlobalAddr "Lib_caf"), info 111, used ["main","Lib_caf","main"]]
  [fn "lib_closure" LPrivate (Just ret0)]
mainMod :: LlvmModule
mainMod = mkMod "Main" [got "__ghc_entry_got" (ConstGlobalAddr "main"), info 222, used ["main"]] [mainRef]
unit :: [LinkMember]
unit = [LinkMember "Main" mainMod, LinkMember "Lib" libMod]
lk :: String -> String -> [LinkMember] -> Maybe (Linkage,Linkage)
lk md nm ms = case [lmModule m|m<-ms,lmName m==md] of
  [m] -> case ([globLinkage g|g<-modGlobals m,globName g==nm], [funLinkage f|f<-modFuncs m,funName f==nm]) of
           ([l],_) -> Just (l,l); ([], [l]) -> Just (l,l); _ -> Nothing
  _ -> Nothing
usedList :: [LinkMember] -> Maybe [String]
usedList ms = Just [s | m <- ms, g <- modGlobals (lmModule m), globName g == "llvm.used", Just (ConstArray es) <- [globInit g], ConstGlobalAddr s <- es]
findM :: String -> [LinkMember] -> Maybe LlvmModule; findM n ms = case [lmModule m|m<-ms,lmName m==n] of [x]->Just x; _->Nothing
isLeft :: Either a b -> Bool; isLeft (Left _) = True; isLeft (Right _) = False
dupLib :: LlvmModule; dupLib = mkMod "Lib" [glob "dupx" LExternal i64 (Just (ConstInt i64 1))] []
dupMain :: LlvmModule; dupMain = mkMod "Main" [glob "dupx" LExternal i64 (Just (ConstInt i64 1)), got "__ghc_entry_got" (ConstGlobalAddr "main"), info 222] [fn "main" LExternal (Just ret0)]
ordOk :: Either String [LinkMember] -> Either String [LinkMember] -> Bool
ordOk (Right ams) (Right bms) = case (findM "Lib" ams, findM "Lib" bms, findM "Main" ams, findM "Main" bms) of (Just x,Just y,Just u,Just v) -> encodeModule x == encodeModule y && encodeModule u == encodeModule v; _ -> False
ordOk _ _ = False
main :: IO (); main = do
  let a = sealLinkUnit "Main" unit; b = sealLinkUnit "Main" (reverse unit)
  print ("POS-PRIVATE", case a of Right ms -> lk "Lib" "Lib_caf" ms == Just (LExternal,LExternal) && lk "Lib" "lib_closure" ms == Just (LExternal,LExternal); Left _ -> False)
  print ("POS-ORDER", a == b && ordOk a b)
  print ("POS-USED", case a of Right ms -> usedList ms == Just ["Lib_caf","main","main"]; Left _ -> False)
  print ("NEG-DUP", isLeft (sealLinkUnit "Main" [LinkMember "Main" dupMain, LinkMember "Lib" dupLib]))
  print ("NEG-MISSING", isLeft (sealLinkUnit "Main" [LinkMember "Main" ((mainMod) {modFuncs=[fn "main" LExternal (Just [LlvmBlock "entry" [ICall TailNone CCC (TyFun i32 [] False) (ValGlobal "ghost_caf") [] [], IRet (Just (i32, ValTmp 0))]])]}), LinkMember "Lib" libMod]))
'''
PKGS = [x for p in "ghc ghc-boot base bytestring containers directory filepath process unix array".split() for x in ("-package", p)]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, timeout=900):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc, src, out, watch, extra=()):
    if not out.is_file() or out.stat().st_mtime < max(p.stat().st_mtime for p in watch):
        outdir = OBJ / out.name; outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O1", *STRICT, *PKGS, f"-i{ROOT/'native-hs'/'llvm'}", f"-i{ROOT/'native-hs'/'mstg'}",
                 f"-i{ROOT/'native-hs'/'jstg'}", "-main-is", "Main", str(src), *extra, "-outputdir", str(outdir), "-o", str(out)], timeout=1500)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
def find_opt():
    return shutil.which("opt") or next((str(Path(d) / "opt") for d in sorted(glob.glob("/nix/store/*-llvm-21*/bin")) if (Path(d) / "opt").is_file()), None)
class W282LlvmMultiModBcLinkTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (use pinned PATH)"
        cls.ghc = ghc
        cls.clang = shutil.which("clang") or "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"
        assert Path(cls.clang).is_file(), "no clang for native smoke"
        ld = run([ghc, "--print-libdir"], timeout=120); assert ld.returncode == 0
        cls.libdir = ld.stdout.decode().strip()
        cls.tmpd = tempfile.TemporaryDirectory(prefix="w282-s10c-"); cls.addClassCleanup(cls.tmpd.cleanup); cls.tmp = Path(cls.tmpd.name)
        build(ghc, DRV_SRC, BIN / "llvm-bitcode-driver", [DRV_SRC, LINK])
        (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        build(ghc, cls.tmp / "Probe.hs", BIN / "multilink-probe", [cls.tmp / "Probe.hs", LINK])
        cls.src = cls.tmp / "src"; cls.src.mkdir()
        (cls.src / "Lib.hs").write_text(LIB, encoding="utf-8"); (cls.src / "Main.hs").write_text(MAIN, encoding="utf-8")
        cls.drv = str(BIN / "llvm-bitcode-driver"); cls.probe_out = run([str(BIN / "multilink-probe")], timeout=120)
        assert cls.probe_out.returncode == 0, cls.probe_out.stderr.decode(errors="ignore")[-1000:]
    def drive(self, out, linked, names, extra=()):
        return run([self.drv, "-O2", "--ghc-libdir", self.libdir, "--ghc-bin", self.ghc, "--clang-bin", self.clang, *extra,
                    "--bitcode-out", str(out), "--link-bc", str(linked), *[str(self.src / n) for n in names]], timeout=900)
    def test_positive_probe_and_driver_link(self):
        out = self.probe_out.stdout.decode()
        for tag in ("POS-PRIVATE", "POS-ORDER", "POS-USED"):
            self.assertIn(f'("{tag}",True)', out, tag)
        l1, l2 = self.tmp / "linked1.bc", self.tmp / "linked2.bc"; app = self.tmp / "app1"
        r1 = self.drive(self.tmp / "out1", l1, ("Main.hs", "Lib.hs"), ["--link-exe", str(app)])
        self.assertEqual(r1.returncode, 0, r1.stderr.decode(errors="ignore")[-2000:])
        r2 = self.drive(self.tmp / "out2", l2, ("Lib.hs", "Main.hs"))
        self.assertEqual(r2.returncode, 0, r2.stderr.decode(errors="ignore")[-2000:])
        bc = l1.read_bytes(); self.assertEqual(bc[:4], b"BC\xc0\xde"); self.assertGreater(len(bc), 1000)
        self.assertEqual(l2.read_bytes(), bc, "linked .bc not deterministic / order-dependent")
        for m in ("Lib", "Main"): self.assertTrue((self.tmp / "out1" / f"{m}.bc").is_file(), m)
        got = run([str(app)], timeout=120); self.assertEqual((got.returncode, got.stdout), (0, b'(42,"w282-caf",42)\n'))
        opt = find_opt()
        if opt:
            v = run([opt, "-passes=verify,default<O2>", "-disable-output", str(l1)], timeout=300)
            self.assertEqual(v.returncode, 0, v.stderr.decode(errors="ignore")[-1000:])
    def test_regression_surface_wired(self):
        for path, needles in ((LINK, ("Note [W282 Private CAF Promotion]", "Note [W282 Canonical Member Order]",
                                      "Note [W282 Sorted Used Metadata]", "isUsedGlobal", "LPrivate")),
                              (DRV_SRC, ("Note [W282 Sorted Link Input]", "sort (Map.keys mmap)", "mergeModules", "encodeModuleChecked", "dropAliasShadowedDecls"))):
            src = path.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, path.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_refusals(self):
        out = self.probe_out.stdout.decode()
        for tag in ("NEG-DUP", "NEG-MISSING"): self.assertIn(f'("{tag}",True)', out, tag)
        linked = self.tmp / "neg-linked.bc"
        pre = [self.drv, "-O2", "--ghc-libdir", self.libdir, "--ghc-bin", self.ghc, "--clang-bin", self.clang]
        for cmd in (pre + ["--bitcode-out", str(self.tmp / "n1"), "--link-bc", str(linked), str(self.tmp / "nope.hs")],
                    pre + ["--link-bc", str(linked), str(self.src / "Main.hs")]):
            self.assertNotEqual(run(cmd, timeout=300).returncode, 0, cmd); self.assertFalse(linked.exists(), cmd)
if __name__ == "__main__":
    unittest.main()
