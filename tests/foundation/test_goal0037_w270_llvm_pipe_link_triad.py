#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w270-10 LLVM pipe triad (INV-QUAL-007).
Regression: mstg-llvm-driver took only --from-jstg files; no
--from-mstg stdin/stdout stage, no stdin multi-module member, and
ghc-ir-pipe had no mstg phase, so --dump-mstg | --from-mstg could
not reach verified LLVM bitcode.
Positive (+): producer --dump-mstg/.bmstg | ghc-ir-pipe --from-mstg
--lint | mstg-llvm-driver --from-mstg - -o - byte-equals direct
file mode; multi-module (--from-mstg-mod, one stdin member) .bc
passes llvm-bcanalyzer + opt -passes=verify, clang-links, and the
native exe stdout byte-equals pinned GHC (cross-module + closure
PAP applyTwice + Float#/Double# primops converted to Int).
Negative (-): empty/garbage/truncated/trailing streams, two stdin
members, missing entry, --lower-next and -o -+--link-exe refusals
fail closed with empty stdout where a stream was expected.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w270-10"
LIB_HS = """{-# LANGUAGE MagicHash #-}
module Lib (computeVal, applyTwice, floatSteps, doubleSteps) where
import GHC.Exts (Int(..), float2Int#, double2Int#, plusFloat#, (+##))
computeVal :: Int -> Int; computeVal x = x * 2 + 2
applyTwice :: (Int -> Int) -> Int -> Int; applyTwice f x = f (f x)
floatSteps :: Int; floatSteps = I# (float2Int# (plusFloat# 1.5# (plusFloat# 2.25# 0.5#)))
doubleSteps :: Int; doubleSteps = I# (double2Int# (1.5## +## 2.25##))
"""
MAIN_HS = """module Main (main) where
import Lib (computeVal, applyTwice, floatSteps, doubleSteps)
main :: IO (); main = do print (computeVal 40); print (applyTwice (+ 1) 10)
                         print (applyTwice computeVal 1); print floatSteps; print doubleSteps
"""
NATIVE_OUT = b"82\n12\n10\n4\n3\n"
_BUILT: dict[str, str] = {}
def _run(a, t=600, inp=None, cwd=None):
    return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                          timeout=t, input=inp, cwd=str(cwd or ROOT))
def _ghc() -> str:
    tip = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
    pinned = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    # StgToMstgDriver needs the oracle GHC's DynFlags (prelinkCacheDir);
    # stock 9.14.1 cannot build the producer, so oracle comes first.
    for c in [os.environ.get("PINNED_GHC"), pinned] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + [tip, shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-21*/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _ghc_fast(fallback: str) -> str:
    tip = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
    return tip if Path(tip).is_file() and "9.14" in _run([tip, "--version"], 60).stdout.decode() else fallback
def _build(k: str, argv: list[str], obj: str, t: int = 600) -> Path:
    if k not in _BUILT:
        od = CACHE / "obj" / obj; od.mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        out = CACHE / "bin" / k; p = _run(argv + ["-outputdir", str(od), "-o", str(out)], t=t)
        assert p.returncode == 0, f"build {k} failed:\n{(p.stdout + p.stderr).decode(errors='ignore')[-3000:]}"
        _BUILT[k] = str(out)
    return Path(_BUILT[k])
def _bins() -> tuple[Path, Path, Path]:
    g = _ghc(); CACHE.mkdir(parents=True, exist_ok=True)
    prod = _build("stg-to-mstg", [g, "--make", "-O0", "-Wall", "-Werror", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs")], "prod")
    f = _ghc_fast(g)  # driver/pipe stages need no oracle DynFlags; stock 9.14 builds them faster
    drv = _build("mstg-llvm-driver", [f, "--make", "-O1", "-Wall", "-Werror", "-threaded", "-DWITH_MSTG_PIPE", "-inative-hs/llvm", "-inative-hs/jstg", "-inative-hs/mstg", "-inative-hs/codegen", "-main-is", "Main", str(ROOT / "native-hs/llvm/MstgLlvmDriver.hs")], "drv", t=900)
    pipe = _build("ghc-ir-pipe", [f, "--make", "-O1", "-Wall", "-Werror", "-threaded", "-inative-hs/mstg", "-inative-hs/clr", "-inative-hs/jstg", "-main-is", "Main", str(ROOT / "native-hs/mstg/ResumableIrPipeMain.hs")], "pipe", t=900)
    return prod, drv, pipe
class W270LlvmPipeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.drv, cls.pipe = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w270-10-"))
        (cls.work / "Lib.hs").write_text(LIB_HS); (cls.work / "Main.hs").write_text(MAIN_HS)
        mstg, bmstg = cls.work / "mstg", cls.work / "bmstg"; mstg.mkdir(); bmstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), "Main.hs", "--target", "llvm-phaseB", "--mstg-out", str(mstg), "--bmstg-out", str(bmstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300, cwd=cls.work)
        assert p.returncode == 0, (p.stdout + p.stderr).decode(errors="ignore")[-2000:]
        cls.lib = next(mstg.glob("Lib*.mstg")); cls.main = next(mstg.glob("Main*.mstg"))
        cls.lib_b = next(bmstg.glob("Lib*.bmstg")); cls.main_b = next(bmstg.glob("Main*.bmstg"))
    def ok(self, a, inp=None, t=300):
        p = _run(a, t, inp=inp); self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:]); return p
    def refused(self, a, inp=None):
        p = _run(a, 120, inp=inp); self.assertNotEqual(p.returncode, 0, a); return p
    def verify_bc(self, bc: Path):
        self.assertTrue(bc.read_bytes().startswith(b"BC\xc0\xde"), bc)
        self.ok([_tool("opt"), "-passes=verify", "-disable-output", str(bc)], t=180)
        self.ok([_tool("llvm-bcanalyzer"), str(bc)], t=180)
    def test_regression_pipe_surface_wired(self):
        for f, needles in ((ROOT / "native-hs/llvm/MstgLlvmDriver.hs", ("--from-mstg", "--from-mstg-mod", "--dump-mstg", "readMstgDoc", "validatePipeMembers", "WITH_MSTG_PIPE")),
                           (ROOT / "native-hs/llvm/MstgToLlvm.hs", ("validatePipeMembers", "checkPipeStreamBytes")),
                           (ROOT / "native-hs/llvm/MstgToLlvmBitcode.hs", ("readAstDocBytes",)),
                           (ROOT / "native-hs/mstg/ResumableIrPipeMain.hs", ('"mstg"', "--from-mstg", "thawAny", "lintModule"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_single_pipe_parity_and_multi_exec(self):
        r = _run([str(self.pipe), "--from-mstg", "--lint", "--out-fmt=sexpr"], 120, inp=self.lib.read_bytes())
        self.assertEqual(r.returncode, 0, r.stderr[-2000:]); self.assertIn(b'"Lib"', r.stdout)
        d = _run([str(self.pipe), "--from-mstg", "--dump-mstg"], 120, inp=self.lib.read_bytes())
        self.assertEqual(d.returncode, 0, d.stderr[-2000:]); self.assertTrue(d.stderr.startswith(b"(mstg"), d.stderr[:80])
        p = _run([str(self.drv), "--from-mstg", "-", "-o", "-"], 300, inp=r.stdout)
        self.assertEqual(p.returncode, 0, p.stderr[-2000:]); via = self.work / "via.bc"; via.write_bytes(p.stdout)
        direct = self.work / "direct.bc"; self.ok([str(self.drv), "--from-mstg=" + str(self.lib), "-o", str(direct)])
        sp = self.ok([str(self.drv), "--from-mstg", str(self.lib), "-o", "-"]); self.assertEqual(sp.stdout, direct.read_bytes())
        self.assertEqual(via.read_bytes(), direct.read_bytes(), "pipe != direct bitcode")
        self.verify_bc(via)
        binp = self.ok([str(self.drv), "--from-mstg", "-"], inp=self.lib_b.read_bytes())
        self.assertEqual(binp.stdout, direct.read_bytes(), "bmstg pipe != direct")
        outdir = self.work / "multi-bc"; exe = self.work / "target"
        p = _run([str(self.drv), "--from-mstg-mod", "Lib=" + str(self.lib), "--from-mstg-mod", "Main=-", "--entry-module", "Main", "--out-dir", str(outdir), "--link-exe", str(exe)], 600, inp=self.main.read_bytes())
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-3000:])
        for bc in sorted(outdir.glob("*.bc")): self.verify_bc(bc)
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stderr[-1000:]); self.assertEqual(got.stdout, NATIVE_OUT)
        nat = self.work / "native"
        p = _run([_ghc(), "-O2", "-main-is", "Main", "-o", str(nat), "Main.hs", "-outputdir", str(self.work / "ghc-obj")], 300, cwd=self.work)
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:])
        self.assertEqual(_run([str(nat)], 60).stdout, NATIVE_OUT)
    def test_negative_corrupt_and_refusals(self):
        good = self.lib.read_bytes(); good_b = self.lib_b.read_bytes()
        for name, data in (("empty", b""), ("garbage", b"not mstg\n"), ("truncated-text", good[:80]), ("truncated-bin", good_b[:-3]), ("trailing-bin", good_b + b"\x00"), ("bad-magic", b"XXXX" + good_b[4:])):
            with self.subTest(case=name):
                p = self.refused([str(self.drv), "--from-mstg", "-", "-o", "-"], inp=data); self.assertEqual(p.stdout, b"", name)
                q = self.refused([str(self.pipe), "--from-mstg", "--lint"], inp=data); self.assertEqual(q.stdout, b"", name)
        outdir = self.work / "neg-bc"
        self.refused([str(self.drv), "--from-mstg-mod", "Lib=-", "--from-mstg-mod", "Main=-", "--entry-module", "Main", "--out-dir", str(outdir)], inp=good)
        self.refused([str(self.drv), "--from-mstg-mod", "Lib=" + str(self.lib), "--entry-module", "Nope", "--out-dir", str(outdir)])
        self.refused([str(self.pipe), "--phase=mstg", "--lower-next"], inp=good)
        self.refused([str(self.pipe), "--phase=mstg", "--opt=bogus"], inp=good)
        p = self.refused([str(self.drv), "--from-mstg", "-", "-o", "-", "--link-exe", str(self.work / "x")], inp=good); self.assertEqual(p.stdout, b"")
        p = self.refused([str(self.drv), "--from-mstg=" + str(self.lib), "--from-mstg", "-", "-o", "-"], inp=good); self.assertEqual(p.stdout, b"")
        bad = self.work / "trunc.bc"; bad.write_bytes(b"BC\xc0\xde" + b"\x00" * 8)
        self.assertNotEqual(_run([_tool("opt"), "-passes=verify", "-disable-output", str(bad)], 60).returncode, 0)
if __name__ == "__main__":
    unittest.main()
