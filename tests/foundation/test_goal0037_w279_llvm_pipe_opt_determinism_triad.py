#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w279-s10c triad: LLVM pipe `-O2` determinism (driver+writer).

Regression: `LlvmBitcodeDriver --from-bmstg --target=llvm -O2` was refused
(`-O2` fell into optRest -> "takes no GHC flags"), so the
`-emit-bmstg | --from-bmstg --target=llvm -O2` pipe composition could not
run, and no test pinned .bc identity across optimisation spellings.
Positive (+): stg-to-mstg|opt-mstg .bmstg lowers via driver+writer
(`encodeModuleChecked`) to byte-identical .bc for no flag / -O0 / -O1 /
-O2 / -O / repeated last-wins spellings, `opt` verifies, linked exe
prints 82; Cmm mode `-O2` repeats bit-identically.
Negative (-): -O3/-O9/-Os, --target=jvm with -O2, garbage .bmstg with
-O2 all fail closed leaving no .bc. Builds (plain + WITH_MSTG_PIPE)
run ghc --make -Wall -Werror strict (Makefile check-llvm-bitcode-build
shape; no .cabal in native-hs/llvm). No Java.
"""
from __future__ import annotations
import glob, shutil, subprocess, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w279-s10c"
PIPE_SRC = ROOT / "native-hs/mstg/ResumableIrPipeMain.hs"
DRV_SRC = ROOT / "native-hs/llvm/LlvmBitcodeDriver.hs"; WTR_SRC = ROOT / "native-hs/llvm/LlvmBitcodeWriter.hs"
PRODUCER = ('module Main (main) where\nimport qualified Data.ByteString as BS\n'
            'import DualWireCodec (freezeBin)\nimport PhaseIrs\n'
            'intT :: CoreType; intT = TyConApp intTyCon []\n'
            'mkU :: String -> Int -> PrimRep -> CoreType -> UstgId; mkU n i r t = UstgId n (Unique "v" i) t r stdIdInfo\n'
            'cv :: UstgId; cv = mkU "computeVal" 90 LiftedRep (FunTy intT (FunTy intT intT))\n'
            'xId :: UstgId; xId = mkU "x" 1 IntRep intT\n'
            'mMod :: UstgModule; mMod = UstgModule "Main" [] [UstgNonRec cv (UstgFun (UstgClosure ReEntrant []) [xId] '
            '(UOp "+#" [UstgVarArg xId, UstgLitArg (MachInt 42 IntRep)])), '
            'UstgNonRec (mkU "main" 1 IntRep intT) (UstgThunk (UstgClosure Updatable []) '
            '(UApp cv [UstgLitArg (MachInt 40 IntRep)]))]\n'
            'main :: IO (); main = BS.putStr (freezeBin mMod)\n')
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("llvm", "mstg", "jstg", "codegen", "clr", "wasmgc")]
PKGS = [x for p in "ghc ghc-boot base bytestring containers directory filepath process unix array".split() for x in ("-package", p)]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
def run(cmd, data=None, timeout=900):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc, src, out, watch, extra=()):
    if not out.is_file() or out.stat().st_mtime < max(p.stat().st_mtime for p in watch):
        od = CACHE / "obj" / out.name; od.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O1", *STRICT, *extra, "-threaded", "-rtsopts", *PKGS, *INCS,
                 "-main-is", "Main", str(src), "-outputdir", str(od), "-o", str(out)], timeout=1500)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
def tool(name):
    hit = shutil.which(name)
    if hit: return hit
    for d in sorted(glob.glob("/nix/store/*-llvm-21*/bin")):
        if (Path(d) / name).is_file(): return str(Path(d) / name)
    return None
class W279LlvmPipeOptDeterminismTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (use pinned PATH)"; cls.ghc = ghc
        cls.clang = shutil.which("clang") or "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"
        assert Path(cls.clang).is_file(), "no clang"
        cls.tmpd = tempfile.TemporaryDirectory(prefix="w279-s10c-"); cls.addClassCleanup(cls.tmpd.cleanup); cls.tmp = Path(cls.tmpd.name)
        build(ghc, PIPE_SRC, CACHE / "bin" / "ghc-ir-pipe", [PIPE_SRC])
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        build(ghc, cls.tmp / "Producer.hs", CACHE / "bin" / "bust-producer", [cls.tmp / "Producer.hs"])
        build(ghc, DRV_SRC, CACHE / "bin" / "llvm-bitcode-driver", [DRV_SRC, WTR_SRC], extra=("-DWITH_MSTG_PIPE",))
        build(ghc, DRV_SRC, CACHE / "bin" / "llvm-bitcode-driver-plain", [DRV_SRC, WTR_SRC])  # plain -Wall -Werror build
        bust = run([str(CACHE / "bin" / "bust-producer")], timeout=120); assert bust.returncode == 0 and bust.stdout[:4] == b"BUST", bust.stderr[-500:]
        cur = bust.stdout
        for stage in ("stg-to-mstg", "opt-mstg"):  # the -emit-bmstg leg
            r = run([str(CACHE / "bin" / "ghc-ir-pipe"), f"--phase={stage}", "--target=llvm"], data=cur, timeout=300)
            assert r.returncode == 0, r.stderr.decode(errors="ignore")[-1500:]; cur = r.stdout
        assert cur[:8] == b"BMSTG\x03\x00\x00", cur[:8]
        cls.bmstg = cls.tmp / "Main.bmstg"; cls.bmstg.write_bytes(cur); cls.drv = str(CACHE / "bin" / "llvm-bitcode-driver")
    def emit(self, bc, extra=(), srcflag=None, target="--target=llvm"):
        src = srcflag or ["--from-bmstg", str(self.bmstg)]
        return run([self.drv, *src, target, "-o", str(bc), "--clang-bin", self.clang, *extra], timeout=300)
    def test_regression_from_bmstg_O2_identical_bc(self):
        ref = self.tmp / "ref.bc"; r = self.emit(ref); self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[-1500:])
        want = ref.read_bytes(); self.assertEqual(want[:4], b"BC\xc0\xde"); self.assertGreater(len(want), 100)
        for name, extra, kw in (("O2", ["-O2"], {}), ("O0", ["-O0"], {}), ("O1", ["-O1"], {}), ("O", ["-O"], {}),
                                ("lastwins", ["-O0", "-O2"], {}), ("O2pre", ["-O2"], {"srcflag": [f"--from-bmstg={self.bmstg}"], "target": "--target=llvm"})):
            with self.subTest(case=name):
                out = self.tmp / f"{name}.bc"; rr = self.emit(out, extra, **kw) if name != "O2pre" else \
                    run([self.drv, "-O2", *kw["srcflag"], kw["target"], "-o", str(out), "--clang-bin", self.clang], timeout=300)
                self.assertEqual(rr.returncode, 0, rr.stderr.decode(errors="ignore")[-1200:])
                self.assertEqual(out.read_bytes(), want, f"{name} .bc differs")
        opt = tool("opt")
        if opt:
            v = run([opt, "-passes=verify,default<O2>", "-disable-output", str(ref)], timeout=180)
            self.assertEqual(v.returncode, 0, v.stderr.decode(errors="ignore")[-1000:])
    def test_positive_runs_and_cmm_O2_repeat(self):
        exe = self.tmp / "app.exe"; r = self.emit(self.tmp / "run.bc", ["-O2", "--compile-obj", str(self.tmp / "run.o"), "--link-exe", str(exe)])
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[-1500:])
        got = run([str(exe)], timeout=120); self.assertEqual((got.returncode, got.stdout), (82, b"82\n"))
        tiny = self.tmp / "Tiny.hs"; tiny.write_text("module Tiny (main) where\nmain :: IO (); main = print (40 + 42 :: Int)\n", encoding="utf-8")
        bcs = []
        for i in (1, 2):
            od = self.tmp / f"cmm{i}"; libdir = run([self.ghc, "--print-libdir"], timeout=60).stdout.decode().strip()
            r = run([self.drv, "-O2", "--ghc-libdir", libdir, "--ghc-bin", self.ghc, "--clang-bin", self.clang, "--bitcode-out", str(od), str(tiny)], timeout=900)
            self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[-1500:]); bcs.append((od / "Tiny.bc").read_bytes())
        self.assertEqual(bcs[0], bcs[1], "Cmm -O2 repeat not bit-identical"); self.assertEqual(bcs[0][:4], b"BC\xc0\xde")
    def test_negative_refusals(self):
        for path, needles in ((DRV_SRC, ("optOptLevel", "Note [W279 LLVM Pipe -O Determinism]", "encodeModuleChecked")),
                              (WTR_SRC, ("encodeModuleChecked", "Note [W278 Deterministic Re-encode]"))):
            src = path.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, path.name)
        for name, extra, src, tgt in (("O3", ["-O3"], None, "--target=llvm"), ("O9", ["-O9"], None, "--target=llvm"),
                                      ("Os", ["-Os"], None, "--target=llvm"), ("jvmO2", ["-O2"], None, "--target=jvm")):
            with self.subTest(case=name):
                out = self.tmp / f"neg-{name}.bc"; r = self.emit(out, extra, srcflag=src, target=tgt)
                self.assertNotEqual(r.returncode, 0, name); self.assertFalse(out.exists(), name)
        bad = self.tmp / "bad.bmstg"; bad.write_bytes(b"not a bmstg")
        out = self.tmp / "neg-garbage.bc"; r = self.emit(out, ["-O2"], srcflag=["--from-bmstg", str(bad)])
        self.assertNotEqual(r.returncode, 0); self.assertFalse(out.exists())
if __name__ == "__main__":
    unittest.main()
