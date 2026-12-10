#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271-s10d LLVM corrupt-IR fuzz triad (INV-QUAL-003/007).
Regression: w270 wired pipe/driver happy paths with six named corrupt
cases; a truncated/bit-flipped MSTG stage or a corrupt multi-module
stdin member could still slip a torn .bc/exe past the link seal.
Positive (+): --dump-mstg/pipe parity (pipe bytes == direct .bc),
multi-module stdin-member unit verifies (opt+bcanalyzer), clang-links,
exe stdout == pinned arithmetic (Lib symbols resolved into Main).
Negative (-): >=100 structural mutations (binary/text truncations at
sampled offsets, every header bit flip, trailing appends, '('->')'
flips) refused by pipe AND sampled through the driver with rc!=0 and
empty stdout; corrupt stdin member / two stdin members / entry without
main / missing entry refused with no .bc written.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; CACHE = ROOT / ".build" / "w271-s10d"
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
NATIVE_OUT = b"82\n12\n10\n4\n3\n"; _BUILT: dict[str, str] = {}
def _run(a, t=600, inp=None, cwd=None):
    return subprocess.run(a, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=t, input=inp, cwd=str(cwd or ROOT))
def _ghc() -> str:
    tip = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
    pinned = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
    for c in [os.environ.get("PINNED_GHC"), pinned] + sorted(glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")) + [tip, shutil.which("ghc")]:
        if c and Path(c).is_file() and "9.14" in _run([c, "--version"], 60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def _tool(n: str) -> str:
    for d in sorted(glob.glob("/nix/store/*-llvm-2*/bin")) + sorted(glob.glob("/nix/store/*-llvm*/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def _build(k, argv, obj, t=900) -> Path:
    if k not in _BUILT:
        od = CACHE / "obj" / obj; od.mkdir(parents=True, exist_ok=True); (CACHE / "bin").mkdir(parents=True, exist_ok=True)
        out = CACHE / "bin" / k; p = _run(argv + ["-outputdir", str(od), "-o", str(out)], t=t)
        assert p.returncode == 0, f"build {k} failed:\n{(p.stdout + p.stderr).decode(errors='ignore')[-3000:]}"
        _BUILT[k] = str(out)
    return Path(_BUILT[k])
def _bins() -> tuple[Path, Path, Path]:
    g = _ghc(); CACHE.mkdir(parents=True, exist_ok=True)
    w = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
    prod = _build("stg-to-mstg", [g, "--make", "-O0", "-threaded", "-rtsopts", "-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src", "-main-is", "Main", str(ROOT / "native-hs/mstg/StgToMstgDriver.hs")], "prod")
    tip = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"; f = tip if Path(tip).is_file() else g
    drv = _build("mstg-llvm-driver", [f, "--make", "-O1", *w, "-threaded", "-DWITH_MSTG_PIPE", "-inative-hs/llvm", "-inative-hs/jstg", "-inative-hs/mstg", "-inative-hs/codegen", "-main-is", "Main", str(ROOT / "native-hs/llvm/MstgLlvmDriver.hs")], "drv")
    pipe = _build("ghc-ir-pipe", [f, "--make", "-O1", *w, "-threaded", "-inative-hs/mstg", "-inative-hs/clr", "-inative-hs/jstg", "-main-is", "Main", str(ROOT / "native-hs/mstg/ResumableIrPipeMain.hs")], "pipe")
    return prod, drv, pipe
def _mutations(good_b: bytes, good_t: bytes) -> list[tuple[str, bytes]]:
    out: list[tuple[str, bytes]] = []
    sb, st = max(1, len(good_b) // 50), max(1, len(good_t) // 40)
    out += [(f"bin-trunc@{n}", good_b[:n]) for n in range(0, len(good_b), sb)]
    lim = len(good_t.rstrip(b"\n"))
    out += [(f"text-trunc@{n}", good_t[:n]) for n in range(0, lim, st)]
    for i in range(7):
        for bit in (1, 2, 4, 8, 16, 32, 64, 128):
            m = bytearray(good_b); m[i] ^= bit; out.append((f"hdr@{i}^{bit}", bytes(m)))
    out += [(f"trailing+{k}", good_b + b"\x00" * k) for k in range(1, 9)]
    opens = [i for i, c in enumerate(good_t) if c == 40]
    for i in opens[::max(1, len(opens) // 15)][:15]:
        m = bytearray(good_t); m[i] = 41; out.append((f"paren@{i}", bytes(m)))
    return out
class W271CorruptIrFuzzTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.prod, cls.drv, cls.pipe = _bins(); cls.work = Path(tempfile.mkdtemp(prefix="w271-s10d-"))
        (cls.work / "Lib.hs").write_text(LIB_HS); (cls.work / "Main.hs").write_text(MAIN_HS)
        mstg, bmstg = cls.work / "mstg", cls.work / "bmstg"; mstg.mkdir(); bmstg.mkdir()
        lib = str(Path(_ghc()).parent.parent / "lib")
        p = _run([str(cls.prod), "Main.hs", "--target", "llvm-phaseB", "--mstg-out", str(mstg), "--bmstg-out", str(bmstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], 300, cwd=cls.work)
        assert p.returncode == 0, (p.stdout + p.stderr).decode(errors="ignore")[-2000:]
        cls.lib = next(mstg.glob("Lib*.mstg")); cls.main = next(mstg.glob("Main*.mstg"))
        cls.lib_b = next(bmstg.glob("Lib*.bmstg")); cls.main_b = next(bmstg.glob("Main*.bmstg"))
    def ok(self, a, inp=None, t=300):
        p = _run(a, t, inp=inp); self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-2000:]); return p
    def refused(self, a, inp=None, t=120):
        p = _run(a, t, inp=inp); self.assertNotEqual(p.returncode, 0, a); return p
    def verify_bc(self, bc: Path):
        self.assertTrue(bc.read_bytes().startswith(b"BC\xc0\xde"), bc)
        self.ok([_tool("opt"), "-passes=verify", "-disable-output", str(bc)], t=180)
        self.ok([_tool("llvm-bcanalyzer"), str(bc)], t=180)
    def test_regression_surface_and_mutation_budget(self):
        for f, needles in ((ROOT / "native-hs/llvm/MstgLlvmDriver.hs", ("--from-mstg-mod", "readMstgDoc", "validatePipeMembers", "checkPipeStreamBytes", "sealLinkUnit")),
                           (ROOT / "native-hs/llvm/MstgToLlvm.hs", ("validatePipeMembers", "checkPipeStreamBytes")),
                           (ROOT / "native-hs/mstg/ResumableIrPipeMain.hs", ('"mstg"', "thawAny", "lintModule"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertGreaterEqual(len(_mutations(self.lib_b.read_bytes(), self.lib.read_bytes())), 100)
    def test_positive_pipe_parity_and_multimodule_linkage(self):
        r = self.ok([str(self.pipe), "--from-mstg", "--lint", "--out-fmt=sexpr"], inp=self.lib.read_bytes())
        self.assertIn(b'"Lib"', r.stdout)
        via = self.ok([str(self.drv), "--from-mstg", "-", "-o", "-"], inp=r.stdout)
        direct_p = self.work / "direct.bc"; self.ok([str(self.drv), "--from-mstg=" + str(self.lib), "-o", str(direct_p)])
        self.assertEqual(via.stdout, direct_p.read_bytes(), "pipe != direct bitcode"); self.verify_bc(direct_p)
        self.assertEqual(self.ok([str(self.drv), "--from-mstg", "-"], inp=self.lib_b.read_bytes()).stdout, via.stdout)
        outdir = self.work / "multi-bc"; exe = self.work / "target"
        p = _run([str(self.drv), "--from-mstg-mod", "Lib=" + str(self.lib), "--from-mstg-mod", "Main=-", "--entry-module", "Main", "--out-dir", str(outdir), "--clang-bin", _tool("clang"), "--link-exe", str(exe)], 600, inp=self.main.read_bytes())
        self.assertEqual(p.returncode, 0, (p.stdout + p.stderr)[-3000:])
        self.assertEqual({b.name for b in outdir.glob("*.bc")}, {"Lib.bc", "Main.bc"})
        for bc in sorted(outdir.glob("*.bc")): self.verify_bc(bc)
        got = _run([str(exe)], 60); self.assertEqual(got.returncode, 0, got.stderr[-1000:]); self.assertEqual(got.stdout, NATIVE_OUT)
    def test_negative_corrupt_ir_fuzz(self):
        muts = _mutations(self.lib_b.read_bytes(), self.lib.read_bytes())
        self.assertGreaterEqual(len(muts), 100)
        for idx, (name, data) in enumerate(muts):
            with self.subTest(case=name):
                q = self.refused([str(self.pipe), "--from-mstg", "--lint"], inp=data, t=60)
                self.assertEqual(q.stdout, b"", name)
                if idx % 15 == 0:  # sampled driver leg: same fail-closed contract at the LLVM stage
                    d = self.refused([str(self.drv), "--from-mstg", "-", "-o", "-"], inp=data, t=120)
                    self.assertEqual(d.stdout, b"", name)
    def test_negative_multimodule_link_refusals_write_no_bc(self):
        outdir = self.work / "neg-bc"; clang = _tool("clang")
        torn = self.main_b.read_bytes()[:-5]
        p = self.refused([str(self.drv), "--from-mstg-mod", "Lib=" + str(self.lib), "--from-mstg-mod", "Main=-", "--entry-module", "Main", "--out-dir", str(outdir), "--clang-bin", clang], inp=torn)
        self.assertEqual(list(outdir.glob("*.bc")) if outdir.exists() else [], [])
        self.refused([str(self.drv), "--from-mstg-mod", "Lib=-", "--from-mstg-mod", "Main=-", "--entry-module", "Main", "--out-dir", str(outdir)], inp=self.main.read_bytes())
        self.refused([str(self.drv), "--from-mstg-mod", "Lib=" + str(self.lib), "--from-mstg-mod", "Main=" + str(self.main), "--entry-module", "Lib", "--out-dir", str(outdir), "--clang-bin", clang])
        self.assertEqual(list(outdir.glob("*.bc")) if outdir.exists() else [], [])
        self.refused([str(self.drv), "--from-mstg-mod", "Lib=" + str(self.lib), "--entry-module", "Nope", "--out-dir", str(outdir)])
if __name__ == "__main__":
    unittest.main()
