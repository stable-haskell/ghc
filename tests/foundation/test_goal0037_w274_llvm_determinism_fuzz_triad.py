#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w274-s10d: deterministic LLVM .bc + corrupt .bmstg refusal triad.
Regression: no test pinned byte-identical .bc across stdin/file, bin/text
and -O spellings, nor >=100-mutation refusal through BOTH the pipe
(emit-target) and mstg-llvm-driver stdin doors with empty stdout.
Positive (+): driver hash identical over repeats/stdin/file/bin/text/-O
spellings/-o file and pipe-mstg|opt-mstg -> driver chains; pipe
emit-target internally deterministic; BC magic on every emission.
Negative (-): >=120 structural mutations (bin/text truncations, header
bitflips, sampled payload bitflips, trailing bytes, paren flips, empty/
garbage/magic-only) refuse rc!=0 + empty stdout at driver AND pipe;
corrupt file leg writes no .bc. Pure Haskell: no Java (n/a)."""
from __future__ import annotations
import glob, hashlib, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]; BASE = ROOT / ".build/w274-s10d"
DRV_SRC, PIPE_SRC, PROD_SRC = ROOT / "native-hs/llvm/MstgLlvmDriver.hs", ROOT / "native-hs/mstg/ResumableIrPipeMain.hs", ROOT / "native-hs/mstg/StgToMstgDriver.hs"
WARN = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
TIP = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
ORACLE = "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc"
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
def run(cmd, data=None, timeout=600, cwd=None):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(cwd or ROOT))
def sha(b): return hashlib.sha256(b).hexdigest()
def ghc():
    for c in (shutil.which("ghc"), TIP, ORACLE):
        if c and Path(c).is_file() and "9.14" in run([c, "--version"], timeout=60).stdout.decode(): return c
    raise unittest.SkipTest("no GHC 9.14 on PATH")
def libdir():
    for c in (ORACLE, TIP):
        base = Path(c).parent.parent
        for cand in [base / "lib", *sorted((base / "lib").glob("ghc-*/lib"))]:
            if (cand / "settings").is_file(): return str(cand)
    raise unittest.SkipTest("no ghc libdir settings")
def build(name, src, extra, warn=True):
    g = ORACLE if (name == "stg-to-mstg" and Path(ORACLE).is_file()) else ghc(); stamp = BASE / (name + ".sha256")
    digest = sha(DRV_SRC.read_bytes() + PIPE_SRC.read_bytes() + PROD_SRC.read_bytes())
    out, obj = BASE / "bin" / name, BASE / ("obj-" + name)
    if out.is_file() and stamp.is_file() and stamp.read_text().strip() == digest: return out
    shutil.rmtree(obj, ignore_errors=True); obj.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
    if name == "stg-to-mstg":
        ic = next((str(Path(p).parent) for p in sorted(glob.glob("/nix/store/*libiconv*/lib/libiconv.dylib"))), None)
        if ic: extra = [*extra, "-L" + ic]
    r = run([g, "--make", "-O1", "-j2", *(WARN if warn else []), "-threaded", *extra, "-main-is", "Main", str(src), "-outputdir", str(obj), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, (name, (r.stdout + r.stderr)[-3000:].decode(errors="ignore"))
    stamp.write_text(digest + "\n", encoding="utf-8"); return out
def mutations(b, t):
    out = []
    out += [(f"btrunc@{n}", b[:n]) for n in range(0, len(b), max(1, len(b) // 45))]
    lim = len(t.rstrip(b"\n")); out += [(f"ttrunc@{n}", t[:n]) for n in range(0, lim, max(1, len(t) // 30))]
    for i in range(8):
        for bit in (1, 128):
            m = bytearray(b); m[i] ^= bit; out.append((f"hdr@{i}^{bit}", bytes(m)))
    for i in range(8, len(b), max(1, len(b) // 40)):
        m = bytearray(b); m[i] ^= 0xFF; out.append((f"flip@{i}", bytes(m)))
    out += [(f"btrail{k}", b + b"\x00" * k) for k in (1, 2, 8)] + [("btrail-magic", b + b"BMSTG\x03\x00\x00"), ("btrail-junk", b + b"junk")]
    out += [("ttrail-junk", t + b" junk"), ("ttrail-paren", t.rstrip(b"\n") + b")"), ("ttrail-nul", t + b"\x00")]
    out += [("empty", b""), ("garbage", b"not mstg " * 8), ("magic-only", b"BMSTG"), ("hdr-only", b"BMSTG\x03\x00\x00"), ("short-magic", b"BMST")]
    opens = [i for i, c in enumerate(t) if c == 40]
    for i in opens[::max(1, len(opens) // 12)][:12]:
        m = bytearray(t); m[i] = 41; out.append((f"paren@{i}", bytes(m)))
    return out
class LlvmDeterminismFuzzTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.drv = build("mstg-llvm-driver", DRV_SRC, ["-DWITH_MSTG_PIPE", "-inative-hs/llvm", "-inative-hs/jstg", "-inative-hs/mstg", "-inative-hs/codegen"])
        cls.pipe = build("ghc-ir-pipe", PIPE_SRC, ["-inative-hs/mstg", "-inative-hs/clr", "-inative-hs/jstg", "-inative-hs/codegen", "-inative-hs/llvm"])
        cls.prod = build("stg-to-mstg", PROD_SRC, ["-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring", "-package", "containers", "-package", "directory", "-package", "filepath", "-inative-hs/mstg", "-inative-hs/jstg", "-ifrontend/src"], warn=False)
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s10d-")); cls.addClassCleanup(shutil.rmtree, cls.tmp, True)
        (cls.tmp / "Lib.hs").write_text(LIB_HS); (cls.tmp / "Main.hs").write_text(MAIN_HS)
        mstg, bmstg = cls.tmp / "mstg", cls.tmp / "bmstg"; mstg.mkdir(); bmstg.mkdir()
        r = run([str(cls.prod), "Main.hs", "--target", "llvm-phaseB", "--mstg-out", str(mstg), "--bmstg-out", str(bmstg), "-no-link", "--no-dmstg-lint", "--ghc-libdir", libdir(), "-O2"], timeout=300, cwd=cls.tmp)
        assert r.returncode == 0, r.stderr[-2000:]
        cls.lib_t, cls.lib_b = next(mstg.glob("Lib*.mstg")), next(bmstg.glob("Lib*.bmstg"))
        cls.tb, cls.bb = cls.lib_t.read_bytes(), cls.lib_b.read_bytes(); assert cls.bb[:8] == b"BMSTG\x03\x00\x00"
    def drv_bc(self, args, data=None):
        r = run([str(self.drv), *args], data=data, timeout=120)
        self.assertEqual(r.returncode, 0, (args, r.stderr[-500:])); self.assertEqual(r.stdout[:4], b"BC\xc0\xde", args); return r.stdout
    def pipe_bc(self, data):
        r = run([str(self.pipe), "--phase=emit-target", "--target=llvm", "--entry=main"], data=data, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr[-500:]); self.assertEqual(r.stdout[:4], b"BC\xc0\xde"); return r.stdout
    def test_regression_surface_wired(self):
        for f, needles in ((DRV_SRC, ("checkBmstgHeader", "bmstgMagicBytes", "Note [W274 LLVM determinism", "thawAny")),
                           (PIPE_SRC, ("checkBmstgHeader", "thawMstgPipe", "Note [W274 LLVM determinism", "encodeModule"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertGreaterEqual(len(mutations(self.bb, self.tb)), 120)
    def test_positive_byte_identical_bc(self):
        seen = set()
        for _ in range(3): seen.add(sha(self.drv_bc(["--from-mstg", "-", "-o", "-"], self.bb)))
        seen.add(sha(self.drv_bc(["--from-mstg", "-", "-o", "-"], self.tb)))
        seen.add(sha(self.drv_bc(["--from-mstg=" + str(self.lib_b), "-o", "-"])))
        seen.add(sha(self.drv_bc(["--from-mstg=" + str(self.lib_t), "-o", "-"])))
        for form in (["-O0"], ["-O1"], ["-O2"], ["-O"], ["--opt-mstg"], ["--opt-mstg=all"], ["--opt-mstg=none"]):
            seen.add(sha(self.drv_bc([*form, "--from-mstg", "-"], self.bb)))
        outp = self.tmp / "det.bc"; r = run([str(self.drv), "--from-mstg", "-", "-o", str(outp)], data=self.bb, timeout=120)
        self.assertEqual(r.returncode, 0, r.stderr[-500:]); seen.add(sha(outp.read_bytes()))
        self.assertEqual(len(seen), 1, seen); expect = next(iter(seen))
        for phase, extra in (("--phase=mstg", []), ("--phase=opt-mstg", ["--target=llvm", "-O0"])):
            r = run([str(self.pipe), phase, *extra], data=self.bb, timeout=120); self.assertEqual(r.returncode, 0, r.stderr[-500:])
            self.assertEqual(sha(self.drv_bc(["--from-mstg", "-", "-o", "-"], r.stdout)), expect)
        pseen = {sha(self.pipe_bc(self.bb)), sha(self.pipe_bc(self.tb)), sha(self.pipe_bc(self.bb))}
        self.assertEqual(len(pseen), 1, pseen)
        opt = shutil.which("opt") or next((p for p in glob.glob("/nix/store/*-llvm-2*/bin/opt") if Path(p).is_file()), None)
        if opt:
            bc = self.tmp / "verify.bc"; bc.write_bytes(self.drv_bc(["--from-mstg", "-", "-o", "-"], self.bb))
            r = run([opt, "-passes=verify", "-disable-output", str(bc)], timeout=180); self.assertEqual(r.returncode, 0, r.stderr[-500:])
    def test_negative_mutations_refused_both_doors(self):
        muts = mutations(self.bb, self.tb); self.assertGreaterEqual(len(muts), 120)
        for idx, (name, data) in enumerate(muts):
            with self.subTest(case=name):
                r = run([str(self.drv), "--from-mstg", "-", "-o", "-"], data=data, timeout=120)
                self.assertNotEqual(r.returncode, 0, name); self.assertEqual(r.stdout, b"", name)
                r = run([str(self.pipe), "--phase=emit-target", "--target=llvm", "--entry=main"], data=data, timeout=120)
                self.assertNotEqual(r.returncode, 0, name); self.assertEqual(r.stdout, b"", name)
                if idx % 10 == 0:
                    r = run([str(self.pipe), "--phase=mstg"], data=data, timeout=120)
                    self.assertNotEqual(r.returncode, 0, name); self.assertEqual(r.stdout, b"", name)
        print(f"w274 llvm mutations={len(muts)} refused at driver+pipe-emit (sampled pipe-mstg)")
    def test_negative_corrupt_file_writes_no_bc(self):
        for name, data in mutations(self.bb, self.tb)[:3] + mutations(self.bb, self.tb)[-3:]:
            bad, outp = self.tmp / f"bad-{name}.bmstg", self.tmp / f"bad-{name}.bc"
            bad.write_bytes(data); r = run([str(self.drv), "--from-mstg=" + str(bad), "-o", str(outp)], timeout=120)
            self.assertNotEqual(r.returncode, 0, name); self.assertEqual(r.stdout, b"", name); self.assertFalse(outp.exists(), name)
if __name__ == "__main__": unittest.main()
