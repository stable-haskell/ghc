#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w278-s10c: LlvmBitcodeDriver --from-bmstg --target=llvm.

Regression: LlvmBitcodeDriver only drove the GHC Cmm hook; no
--from-bmstg mode existed, so a .bmstg could not reach deterministic
.bc + native object/exe through driver+writer, unchecked at encode.
Positive (+): BUST Main (computeVal x = x+42; main = computeVal 40
Int thunk) flows stg-to-mstg|opt-mstg to .bmstg, then driver
--from-bmstg --target=llvm emits byte-identical .bc across runs, a
real object, and a runnable exe (rc=82, cf. w273); opt verify and
llc legs run when LLVM tools are present. Negative (-): garbage/
truncated/bad-header/missing .bmstg, --target=jvm, no --target,
-o - fail closed with no .bc left. No Java; ghc --make build.
"""
from __future__ import annotations
import glob, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / ".build" / "w278-s10c"; BIN = CACHE / "bin"; OBJ = CACHE / "obj"
PIPE_SRC = ROOT / "native-hs/mstg/ResumableIrPipeMain.hs"
DRV_SRC = ROOT / "native-hs/llvm/LlvmBitcodeDriver.hs"
WTR_SRC = ROOT / "native-hs/llvm/LlvmBitcodeWriter.hs"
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
PKGS = [x for p in "ghc ghc-boot base bytestring containers directory filepath process unix array".split()
        for x in ("-package", p)]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]


def run(cmd, data=None, timeout=900, cwd=None):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(cwd or ROOT))
def build(ghc, src, out, watch, extra=(), strict=True):
    stale = (not out.is_file() or out.stat().st_mtime < max(p.stat().st_mtime for p in watch))
    if stale:
        outdir = OBJ / out.name; outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
        flags = STRICT if strict else ["-Wall", "-Werror"]
        r = run([ghc, "--make", "-O1", *flags, *extra, "-threaded", "-rtsopts", *PKGS, *INCS,
                 "-main-is", "Main", str(src), "-outputdir", str(outdir), "-o", str(out)], timeout=1500)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
def tool(name):
    hit = shutil.which(name)
    if hit: return hit
    for d in sorted(glob.glob("/nix/store/*-llvm-21*/bin")):
        if (Path(d) / name).is_file(): return str(Path(d) / name)
    return None
class W278BmstgNativeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (use pinned PATH)"
        cls.clang = shutil.which("clang") or "/nix/store/2yfrcmkvspsrjhj283gdawqp37aghxva-clang-wrapper-21.1.8/bin/clang"
        assert Path(cls.clang).is_file(), "no clang for native smoke"
        cls.tmpd = tempfile.TemporaryDirectory(prefix="w278-s10c-")
        cls.addClassCleanup(cls.tmpd.cleanup); cls.tmp = Path(cls.tmpd.name)
        build(ghc, PIPE_SRC, BIN / "ghc-ir-pipe", [PIPE_SRC])
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        build(ghc, cls.tmp / "Producer.hs", BIN / "bust-producer", [cls.tmp / "Producer.hs"], strict=False)
        build(ghc, DRV_SRC, BIN / "llvm-bitcode-driver", [DRV_SRC, WTR_SRC], extra=("-DWITH_MSTG_PIPE",))
        bust = run([str(BIN / "bust-producer")], timeout=120)
        assert bust.returncode == 0 and bust.stdout[:4] == b"BUST", bust.stderr[-500:]
        cur = bust.stdout
        for stage in ("stg-to-mstg", "opt-mstg"):
            r = run([str(BIN / "ghc-ir-pipe"), f"--phase={stage}", "--target=llvm"], data=cur, timeout=300)
            assert r.returncode == 0, r.stderr.decode(errors="ignore")[-1500:]
            cur = r.stdout
        assert cur[:8] == b"BMSTG\x03\x00\x00", cur[:8]
        cls.bmstg = cls.tmp / "Main.bmstg"; cls.bmstg.write_bytes(cur); cls.raw = cur
        cls.drv = str(BIN / "llvm-bitcode-driver")

    def emit(self, bc, extra=(), eq=False):
        src = [f"--from-bmstg={self.bmstg}"] if eq else ["--from-bmstg", str(self.bmstg)]
        return run([self.drv, *src, "--target=llvm", "-o", str(bc),
                    "--clang-bin", self.clang, *extra], timeout=300)

    def test_positive_deterministic_bc_obj_and_runnable_exe(self):
        bc1, bc2 = self.tmp / "a.bc", self.tmp / "b.bc"
        obj, exe = self.tmp / "a.o", self.tmp / "a.exe"
        r = self.emit(bc1, ["--compile-obj", str(obj), "--link-exe", str(exe)])
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[-1500:])
        bc = bc1.read_bytes(); self.assertEqual(bc[:4], b"BC\xc0\xde"); self.assertGreater(len(bc), 100)
        r2 = self.emit(bc2, eq=True)
        self.assertEqual(r2.returncode, 0, r2.stderr.decode(errors="ignore")[-1500:])
        self.assertEqual(bc2.read_bytes(), bc, "bmstg->bc not deterministic")
        self.assertGreater(obj.stat().st_size, 0)
        opt = tool("opt")
        if opt:
            v = run([opt, "-passes=verify", "-disable-output", str(bc1)], timeout=180)
            self.assertEqual(v.returncode, 0, v.stderr.decode(errors="ignore")[-1000:])
        llc = tool("llc")
        if llc:
            lo, lexe = self.tmp / "llc.o", self.tmp / "llc.exe"
            c = run([llc, "-filetype=obj", str(bc1), "-o", str(lo)], timeout=180)
            self.assertEqual(c.returncode, 0, c.stderr.decode(errors="ignore")[-1000:])
            lk = run([self.clang, str(lo), "-lm", "-o", str(lexe)], timeout=180)
            self.assertEqual(lk.returncode, 0, lk.stderr.decode(errors="ignore")[-1000:])
            got = run([str(lexe)], timeout=120)
            self.assertEqual((got.returncode, got.stdout), (82, b"82\n"))
        got = run([str(exe)], timeout=120)
        self.assertEqual((got.returncode, got.stdout), (82, b"82\n"))  # Int main: prints + rc

    def test_regression_surface_wired(self):
        for path, needles in ((DRV_SRC, ("--from-bmstg", "--target=llvm", "runFromBmstg",
                                         "encodeModuleChecked", "WITH_MSTG_PIPE", "bmstgHeader278",
                                         "annotateThunkReps278")),
                              (WTR_SRC, ("encodeModuleChecked", "Note [W278 Deterministic Re-encode]"))):
            src = path.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, path.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_negative_fail_closed(self):
        cases = []
        for name, data in (("garbage", b"not a bmstg"), ("empty", b""),
                           ("truncated", self.raw[:-3]), ("badver", self.raw[:5] + b"\x02" + self.raw[6:])):
            f = self.tmp / f"{name}.bmstg"; f.write_bytes(data); cases.append((name, f, ["--target=llvm"]))
        cases.append(("missing", self.tmp / "nope.bmstg", ["--target=llvm"]))
        cases.append(("jvm", self.bmstg, ["--target=jvm"]))
        cases.append(("notarget", self.bmstg, []))
        for name, src, tgt in cases:
            with self.subTest(case=name):
                out = self.tmp / f"neg-{name}.bc"
                r = run([self.drv, "--from-bmstg", str(src), *tgt, "-o", str(out),
                         "--clang-bin", self.clang], timeout=120)
                self.assertNotEqual(r.returncode, 0, name); self.assertEqual(r.stdout, b"", name)
                self.assertFalse(out.exists(), name)
        out = self.tmp / "neg-dash.bc"
        r = run([self.drv, "--from-bmstg", str(self.bmstg), "--target=llvm", "-o", "-",
                 "--clang-bin", self.clang], timeout=120)
        self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")


if __name__ == "__main__":
    unittest.main()
