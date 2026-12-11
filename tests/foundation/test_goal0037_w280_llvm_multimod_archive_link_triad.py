#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w280-s10c: deterministic linked .bc over LibA+LibB+Main.

Regression: driver emitted only per-module .bc and writer had no merge, so
no single linked .bc existed (--link-bc died as a GHC flag). Positive (+):
--link-bc merges hook-lowered modules via mergeModules (definition beats
agreeing declaration, llvm.used unioned), byte-identical across runs and
reversed arg order, opt-verified, runnable via clang+GHC link (42).
Negative (-): merge refuses conflicting defs/triple mismatch/proto
disagreement; dangling --link-bc, no --bitcode-out, missing source, -o in
Cmm mode and --link-bc in --from-bmstg mode fail closed, no linked file.
"""
from __future__ import annotations
import glob, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / ".build" / "w280-s10c"; BIN = CACHE / "bin"; OBJ = CACHE / "obj"
DRV_SRC = ROOT / "native-hs/llvm/LlvmBitcodeDriver.hs"
WTR_SRC = ROOT / "native-hs/llvm/LlvmBitcodeWriter.hs"
LIBA = "module LibA (inc1) where\ninc1 :: Int -> Int\ninc1 x = x + 1\n"
LIBB = "module LibB (dblInc) where\nimport LibA (inc1)\ndblInc :: Int -> Int\ndblInc x = 2 * inc1 x\n"
MAIN = "module Main (main) where\nimport LibB (dblInc)\nmain :: IO ()\nmain = print (dblInc 20)\n"
PROBE = r'''
module Main (main) where
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeLinkedModulesChecked, mergeModules)
isLeft :: Either a b -> Bool
isLeft (Left _) = True; isLeft (Right _) = False
fn :: String -> Maybe [LlvmBlock] -> LlvmFunc
fn n b = LlvmFunc n LExternal VDefault CCC (TyInt 32) [] [] [] Nothing Nothing UANone Nothing b
blk :: Integer -> LlvmBlock
blk v = LlvmBlock "entry" [IRet (Just (TyInt 32, ValConst (ConstInt (TyInt 32) v)))]
mkMod :: String -> [LlvmFunc] -> [LlvmGlobal] -> LlvmModule
mkMod src fs gs = LlvmModule "" "" src gs [] fs False
usedGlob :: [String] -> LlvmGlobal
usedGlob ns = LlvmGlobal { globName = "llvm.used", globLinkage = LAppending, globVisibility = VDefault,
  globIsConst = True, globType = TyArray (fromIntegral (length ns)) TyPtr, globSection = Just "llvm.metadata",
  globInit = Just (ConstArray [ConstBitCast TyPtr (ConstGlobalAddr n) | n <- ns]),
  globAlign = Nothing, globUnnamedAddr = UANone, globAttrs = [] }
main :: IO (); main = do
  let mDef = mkMod "LibA" [fn "f" (Just [blk 0])] []
      mDecl = mkMod "Main" [fn "f" Nothing, fn "main" (Just [blk 1])] []
      a1 = mergeModules [mDef, mDecl]; a2 = mergeModules [mDecl, mDef]
      u1 = mkMod "A" [fn "a" Nothing] [usedGlob ["a"]]; u2 = mkMod "B" [fn "a" Nothing, fn "b" Nothing] [usedGlob ["b", "a"]]
      enc ms = encodeLinkedModulesChecked ms
      uOk = case (mergeModules [u1, u2], mergeModules [u2, u1]) of
        (Right _, Right _) -> enc [u1, u2] == enc [u2, u1]
        _ -> False
  print ("POS-ORDER", a1 == a2)
  print ("POS-ENCODE", case (a1, a2) of (Right _, Right _) -> enc [mDef, mDecl] == enc [mDecl, mDef]; _ -> False)
  print ("POS-USED", uOk)
  print ("NEG-CONFLICT", isLeft (mergeModules [mDef, mkMod "LibB" [fn "f" (Just [blk 1])] []]))
  print ("NEG-TRIPLE", isLeft (mergeModules [(mkMod "LibA" [] []) {modTriple = "aarch64-apple-darwin"}, (mkMod "LibB" [] []) {modTriple = "x86_64-unknown-linux-gnu"}]))
  print ("NEG-PROTO", isLeft (mergeModules [mDef, mkMod "Main" [((fn "f" Nothing) {funRetType = TyInt 64})] []]))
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
class W280MultiModLinkTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (use pinned PATH)"
        cls.ghc = ghc
        cls.clang = shutil.which("clang") or "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"
        assert Path(cls.clang).is_file(), "no clang for native smoke"
        ld = run([ghc, "--print-libdir"], timeout=120); assert ld.returncode == 0
        cls.libdir = ld.stdout.decode().strip()
        cls.tmpd = tempfile.TemporaryDirectory(prefix="w280-s10c-")
        cls.addClassCleanup(cls.tmpd.cleanup); cls.tmp = Path(cls.tmpd.name)
        build(ghc, DRV_SRC, BIN / "llvm-bitcode-driver", [DRV_SRC, WTR_SRC])
        (cls.tmp / "Probe.hs").write_text(PROBE, encoding="utf-8")
        build(ghc, cls.tmp / "Probe.hs", BIN / "merge-probe", [cls.tmp / "Probe.hs"], strict=False)
        cls.src = cls.tmp / "src"; cls.src.mkdir()
        for name, text in (("LibA.hs", LIBA), ("LibB.hs", LIBB), ("Main.hs", MAIN)):
            (cls.src / name).write_text(text, encoding="utf-8")
        cls.drv = str(BIN / "llvm-bitcode-driver"); cls.probe_out = run([str(BIN / "merge-probe")], timeout=120)
        assert cls.probe_out.returncode == 0, cls.probe_out.stderr.decode(errors="ignore")[-1000:]

    def drive(self, out, linked, names, extra=()):
        return run([self.drv, "-O2", "--ghc-libdir", self.libdir, "--ghc-bin", self.ghc,
                    "--clang-bin", self.clang, *extra, "--bitcode-out", str(out),
                    "--link-bc", str(linked), *[str(self.src / n) for n in names]], timeout=900)
    def test_positive_linked_bc_deterministic_and_runnable(self):
        l1, l2 = self.tmp / "linked1.bc", self.tmp / "linked2.bc"; app = self.tmp / "app1"
        r1 = self.drive(self.tmp / "out1", l1, ("Main.hs", "LibB.hs", "LibA.hs"), ["--link-exe", str(app)])
        self.assertEqual(r1.returncode, 0, r1.stderr.decode(errors="ignore")[-2000:])
        r2 = self.drive(self.tmp / "out2", l2, ("LibA.hs", "LibB.hs", "Main.hs"))
        self.assertEqual(r2.returncode, 0, r2.stderr.decode(errors="ignore")[-2000:])
        bc = l1.read_bytes(); self.assertEqual(bc[:4], b"BC\xc0\xde"); self.assertGreater(len(bc), 1000)
        self.assertEqual(l2.read_bytes(), bc, "linked .bc not deterministic / order-dependent")
        for m in ("LibA", "LibB", "Main"): self.assertTrue((self.tmp / "out1" / f"{m}.bc").is_file(), m)
        got = run([str(app)], timeout=120); self.assertEqual((got.returncode, got.stdout), (0, b"42\n"))
        opt = find_opt()
        if opt:
            v = run([opt, "-passes=verify,default<O2>", "-disable-output", str(l1)], timeout=300)
            self.assertEqual(v.returncode, 0, v.stderr.decode(errors="ignore")[-1000:])
        obj = self.tmp / "linked.o"
        c = run([self.clang, "-O2", "-Wno-override-module", "-c", str(l1), "-o", str(obj)], timeout=300)
        self.assertEqual(c.returncode, 0, c.stderr.decode(errors="ignore")[-1000:])
        lk = run([self.ghc, "-O2", str(obj), "-o", str(self.tmp / "linked-app")], timeout=600)
        self.assertEqual(lk.returncode, 0, lk.stderr.decode(errors="ignore")[-1000:])
        got = run([str(self.tmp / "linked-app")], timeout=120)
        self.assertEqual((got.returncode, got.stdout), (0, b"42\n"))
    def test_regression_surface_wired(self):
        for path, needles in ((WTR_SRC, ("mergeModules", "encodeLinkedModulesChecked", "Note [W280 Deterministic Multi-Module Link]", "llvm.used")),
                              (DRV_SRC, ("--link-bc", "optLinkBc", "mergeModules", "heModules", "encodeModuleChecked"))):
            src = path.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, path.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_writer_probe_refusals(self):
        out = self.probe_out.stdout.decode()
        for tag in ("POS-ORDER", "POS-ENCODE", "POS-USED", "NEG-CONFLICT", "NEG-TRIPLE", "NEG-PROTO"):
            self.assertIn(f'("{tag}",True)', out, tag)

    def test_negative_driver_fail_closed(self):
        linked = self.tmp / "neg-linked.bc"
        pre = [self.drv, "-O2", "--ghc-libdir", self.libdir, "--ghc-bin", self.ghc, "--clang-bin", self.clang]
        main_hs = str(self.src / "Main.hs")
        cases = [pre + ["--bitcode-out", str(self.tmp / "n1"), "--link-bc", str(linked), str(self.tmp / "nope.hs")],
                 pre + ["--link-bc", str(linked), main_hs],
                 pre + ["--bitcode-out", str(self.tmp / "n3"), "-o", str(self.tmp / "neg-o.bc"), "--link-bc", str(linked), main_hs],
                 [self.drv, "--from-bmstg", str(self.tmp / "x.bmstg"), "--target=llvm", "-o", str(self.tmp / "neg-b.bc"), "--link-bc", str(linked)]]
        for i, cmd in enumerate(cases):
            with self.subTest(case=i):
                self.assertNotEqual(run(cmd, timeout=300).returncode, 0, cmd); self.assertFalse(linked.exists(), cmd)
        r = run([self.drv, "--bitcode-out", str(self.tmp / "n5"), "--link-bc"], timeout=120)
        self.assertEqual(r.returncode, 2); self.assertFalse(linked.exists())

if __name__ == "__main__":
    unittest.main()
