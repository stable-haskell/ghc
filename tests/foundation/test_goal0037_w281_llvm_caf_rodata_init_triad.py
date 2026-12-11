#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w281-s10c: deterministic atomic once-init CAFs (INV-RTS-003).

Regression: the Cmm lane wrote a single encodeModule's bytes straight to
disk, bypassing the double-encode determinism gate the other lanes use,
so a multi-CAF module (many mutable closure globals + const rodata)
could ship nondeterministic/unchecked bitcode. Positive (+): driver
compiles a multi-CAF program twice byte-identically (name-sorted
globals), the linked exe runs with shared CAF values, writer probe
shows permuted globals/funcs/aliases encode identically via
encodeModuleChecked/writeBitcodeFile. Negative (-): duplicate symbol
names fail closed in the writer, conflicting merged definitions are
refused, and driver misuse (missing source, no --bitcode-out) writes
no .bc.
"""
from __future__ import annotations
import glob, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / ".build" / "w281-s10c"; BIN = CACHE / "bin"; OBJ = CACHE / "obj"
DRV_SRC = ROOT / "native-hs/llvm/LlvmBitcodeDriver.hs"
WTR_SRC = ROOT / "native-hs/llvm/LlvmBitcodeWriter.hs"
MAIN = ("module Main (main) where\n"
        "cafA :: [Int]\ncafA = [1..10]\n"
        "cafB :: String\ncafB = \"w281-caf-rodata\"\n"
        "cafC :: Int\ncafC = sum cafA + length cafB\n"
        "main :: IO ()\nmain = print (cafC, cafB, cafC)\n")
PROBE = r'''
module Main (main) where
import qualified Data.ByteString as BS
import Control.Exception (ErrorCall, evaluate, try)
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule, encodeModuleChecked, mergeModules)
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
fn :: String -> Maybe [LlvmBlock] -> LlvmFunc
fn n b = LlvmFunc n LExternal VDefault CCC (TyInt 32) [] [] [] Nothing Nothing UANone Nothing b
blk :: Integer -> LlvmBlock
blk v = LlvmBlock "entry" [IRet (Just (TyInt 32, ValConst (ConstInt (TyInt 32) v)))]
glob :: String -> Bool -> LlvmType -> LlvmConst -> LlvmGlobal
glob n c t i = LlvmGlobal n LExternal VDefault c t (Just i) Nothing Nothing UANone []
cafGlob, rodGlob, midGlob :: LlvmGlobal
cafGlob = glob "zzz_caf" False (TyInt 64) (ConstInt (TyInt 64) 0)
rodGlob = glob "aaa_rodata" True (TyArray 3 (TyInt 8))
  (ConstArray [ConstInt (TyInt 8) 65, ConstInt (TyInt 8) 66, ConstInt (TyInt 8) 67])
midGlob = glob "mmm_int" True (TyInt 32) (ConstInt (TyInt 32) 7)
mkMod :: [LlvmGlobal] -> [LlvmFunc] -> [LlvmAlias] -> LlvmModule
mkMod gs fs as = LlvmModule "" "" "Probe" gs as fs False
alias1 :: LlvmAlias
alias1 = LlvmAlias "alias1" LExternal VDefault (TyInt 32) "beta_fn" UANone
m1, m2 :: LlvmModule
m1 = mkMod [cafGlob, rodGlob, midGlob] [fn "zeta_fn" Nothing, fn "beta_fn" (Just [blk 3])] [alias1]
m2 = mkMod [midGlob, cafGlob, rodGlob] [fn "beta_fn" (Just [blk 3]), fn "zeta_fn" Nothing] [alias1]
dupMod :: LlvmModule
dupMod = mkMod [glob "beta_fn" True (TyInt 32) (ConstInt (TyInt 32) 0)] [fn "beta_fn" Nothing] []
main :: IO (); main = do
  print ("POS-SORT", encodeModule m1 == encodeModule m2)
  print ("POS-CHECKED", encodeModuleChecked m1 == encodeModule m1 && encodeModuleChecked m2 == encodeModule m1)
  r <- try (evaluate (encodeModule dupMod)) :: IO (Either ErrorCall BS.ByteString)
  print ("NEG-DUP", case r of Left _ -> True; Right _ -> False)
  print ("NEG-MERGE", isLeft (mergeModules [mkMod [] [fn "f" (Just [blk 0])] [], mkMod [] [fn "f" (Just [blk 1])] []]))
'''
PKGS = [x for p in "ghc ghc-boot base bytestring containers directory filepath process unix array".split()
        for x in ("-package", p)]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]

def run(cmd, timeout=900):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc, src, out, watch, strict=True):
    if not out.is_file() or out.stat().st_mtime < max(p.stat().st_mtime for p in watch):
        outdir = OBJ / out.name; outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O1", *(STRICT if strict else ["-Wall", "-Werror"]), *PKGS,
                 f"-i{ROOT/'native-hs'/'llvm'}", "-main-is", "Main", str(src),
                 "-outputdir", str(outdir), "-o", str(out)], timeout=1500)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
def find_opt():
    return shutil.which("opt") or next((str(Path(d) / "opt") for d in sorted(glob.glob("/nix/store/*-llvm-21*/bin")) if (Path(d) / "opt").is_file()), None)
class W281LlvmCafTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (use pinned PATH)"
        cls.ghc = ghc
        cls.clang = shutil.which("clang") or "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"
        assert Path(cls.clang).is_file(), "no clang for native smoke"
        ld = run([ghc, "--print-libdir"], timeout=120); assert ld.returncode == 0
        cls.libdir = ld.stdout.decode().strip()
        cls.tmpd = tempfile.TemporaryDirectory(prefix="w281-s10c-")
        cls.addClassCleanup(cls.tmpd.cleanup); cls.tmp = Path(cls.tmpd.name)
        build(ghc, DRV_SRC, BIN / "llvm-bitcode-driver", [DRV_SRC, WTR_SRC])
        (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        build(ghc, cls.tmp / "Probe.hs", BIN / "caf-probe", [cls.tmp / "Probe.hs"], strict=False)
        (cls.tmp / "Main.hs").write_text(MAIN, encoding="utf-8")
        cls.drv = str(BIN / "llvm-bitcode-driver")
        cls.probe_out = run([str(BIN / "caf-probe")], timeout=120)
        assert cls.probe_out.returncode == 0, cls.probe_out.stderr.decode(errors="ignore")[-1000:]
    def drive(self, out, extra=()):
        return run([self.drv, "-O2", "--ghc-libdir", self.libdir, "--ghc-bin", self.ghc,
                    "--clang-bin", self.clang, *extra, "--bitcode-out", str(out),
                    str(self.tmp / "Main.hs")], timeout=900)
    def test_positive_multi_caf_deterministic_and_runnable(self):
        app = self.tmp / "app"
        r1 = self.drive(self.tmp / "out1", ["--link-exe", str(app)])
        self.assertEqual(r1.returncode, 0, r1.stderr.decode(errors="ignore")[-2000:])
        r2 = self.drive(self.tmp / "out2")
        self.assertEqual(r2.returncode, 0, r2.stderr.decode(errors="ignore")[-2000:])
        bc = (self.tmp / "out1" / "Main.bc").read_bytes()
        self.assertEqual(bc[:4], b"BC\xc0\xde"); self.assertGreater(len(bc), 1000)
        self.assertEqual((self.tmp / "out2" / "Main.bc").read_bytes(), bc, "multi-CAF .bc not deterministic")
        # Packed CAF literal lives in a bytes global unpacked at once-init, not plain text.
        self.assertIn(b"stg_unpack_cstring_info", bc, "packed CAF string global missing")
        self.assertIn(b"_bytes", bc, "CAF rodata bytes global missing")
        got = run([str(app)], timeout=120)
        self.assertEqual((got.returncode, got.stdout), (0, b'(70,"w281-caf-rodata",70)\n'))  # 55 + 15
        opt = find_opt()
        if opt:
            v = run([opt, "-passes=verify,default<O2>", "-disable-output", str(self.tmp / "out1" / "Main.bc")], timeout=300)
            self.assertEqual(v.returncode, 0, v.stderr.decode(errors="ignore")[-1000:])
    def test_regression_surface_wired(self):
        for path, needles in ((WTR_SRC, ("canonicalModule", "checkDuplicateSymbols", "encodeModuleChecked",
                                         "Note [W281 Checked File Emission]", "writeBitcodeFile")),
                              (DRV_SRC, ("Note [W281 Checked Per-Module Emission]", "encodeModuleChecked",
                                         "bsChecked", "compileBitcodeObjs"))):
            src = path.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, path.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_writer_probe_refusals(self):
        out = self.probe_out.stdout.decode()
        for tag in ("POS-SORT", "POS-CHECKED", "NEG-DUP", "NEG-MERGE"):
            self.assertIn(f'("{tag}",True)', out, tag)
    def test_negative_driver_fail_closed(self):
        pre = [self.drv, "-O2", "--ghc-libdir", self.libdir, "--ghc-bin", self.ghc, "--clang-bin", self.clang]
        out3 = self.tmp / "neg3"
        cases = [pre + ["--bitcode-out", str(self.tmp / "neg1"), str(self.tmp / "nope.hs")],
                 pre + [str(self.tmp / "Main.hs")]]
        for i, cmd in enumerate(cases):
            with self.subTest(case=i):
                self.assertNotEqual(run(cmd, timeout=300).returncode, 0, cmd)
        self.assertFalse((self.tmp / "neg1" / "Main.bc").exists())
        self.assertFalse(out3.exists())

if __name__ == "__main__":
    unittest.main()
