#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w280-s10d: LLVM VALUE_SYMTAB_BLOCK + forward operand-id triad.
Regression: block 14 refused only as a misnamed METADATA_BLOCK with no
record validation (truncated FNENTRY offsets, huge ENTRY value ids and
name bytes passed unchecked), and forward operand ids up to maxBound
Int were accepted at decode (10^9 ahead of the next instruction).
Positive (+): writer round-trip; a valid forward reference to the next
instruction still thaws.
Negative (-): malformed ENTRY/FNENTRY symtab records (module and
function level), nested subblocks, unknown codes, blob records, and
absurd forward/PHI operand ids refuse by name -- never crash/hang."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]; LLVM = ROOT / "native-hs" / "llvm"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
HARNESS = r'''
module Main (main) where
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import qualified Data.ByteString as BS
import Control.Exception (SomeException, try, evaluate)
import Control.Monad (unless)
import System.Environment (getArgs)
import System.Exit (exitFailure)
i64 :: LlvmType
i64 = TyInt 64
mainF :: LlvmFunc
mainF = LlvmFunc "main" LExternal VDefault CCC i64 [(i64,[])] [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" [IRet (Just (i64,ValConst (ConstInt i64 3)))]])
seed :: LlvmModule
seed = LlvmModule "x86_64-pc-linux-gnu" "" "e.c" [] [] [mainF] False
force :: BS.ByteString -> Either String LlvmModule -> String
force _orig (Left e) = "LEFT " ++ e
force orig (Right m2) = "RIGHT eqBytes=" ++ show (encodeModule m2 == orig)
tryF :: BS.ByteString -> BS.ByteString -> IO String
tryF orig bs = do r <- try (evaluate (length (force orig (thawBitcode bs)))) :: IO (Either SomeException Int); return (either (\e -> "EXCEPTION " ++ show e) (\_ -> force orig (thawBitcode bs)) r)
die :: String -> IO ()
die m = putStrLn ("FAIL " ++ m) >> exitFailure
main :: IO ()
main = do
  args <- getArgs
  case args of
    (f:_) -> do bs <- BS.readFile f; tryF bs bs >>= putStrLn . ("file " ++)
    [] -> do
      let bs = encodeModule seed
      s <- tryF bs bs
      md <- case thawBitcode bs of Right m2 -> return (m2 == seed); Left _ -> return False
      putStrLn ("seed " ++ s ++ " model=" ++ show md)
      unless ("RIGHT eqBytes=True" == s && md) (die "roundtrip")
      BS.writeFile "seed.bc" bs
'''
def ghc_bin():
    p = shutil.which("ghc")
    if p: return p
    hits = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc")); assert hits; return str(hits[0])
class BW:
    def __init__(self): self.bits = []
    def put(self, v, w): self.bits.extend((v >> i) & 1 for i in range(w))
    def vbr(self, v, w):
        p, m = w - 1, (1 << (w - 1)) - 1
        while True:
            g, v = v & m, v >> p; self.put(g | ((1 << p) if v else 0), w)
            if not v: break
    def align(self):
        while len(self.bits) % 32: self.bits.append(0)
    def tobytes(self):
        while len(self.bits) % 8: self.bits.append(0)
        return bytes(sum(b << j for j, b in enumerate(self.bits[i:i+8])) for i in range(0, len(self.bits), 8))
def blk(bw, bid, width, fill, ow):
    bw.put(1, ow); bw.vbr(bid, 8); bw.vbr(width, 4); bw.align(); pos = len(bw.bits); bw.put(0, 32)
    fill(bw); bw.put(0, width); bw.align(); n = (len(bw.bits) - pos - 32) // 32
    for i in range(32): bw.bits[pos + i] = (n >> i) & 1
def urec(c, code, vals, w=2):
    c.put(3, w); c.vbr(code, 6); c.vbr(len(vals), 6)
    for v in vals: c.vbr(v, 6)
def sub(c, bid, fill, iw=2): blk(c, bid, iw, fill, 2)
def strtab_fill(data):
    def f(c):
        c.put(2, 3); c.vbr(2, 5); c.put(1, 1); c.vbr(1, 8); c.put(0, 1); c.put(5, 3); c.put(4, 3); c.vbr(len(data), 6); c.align()
        for byte in data: c.put(byte, 8)
        c.align()
    return f
def skeleton(extra=lambda c: None, func=None, stab=b"f"):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    funrec = [0, 1, 1, 0, 0 if func else 1] + [0] * 16
    def types(c): urec(c, 1, [2], 2); urec(c, 7, [64], 2); urec(c, 21, [0, 0, 0], 2)
    def mod(c):
        urec(c, 1, [2], 2); sub(c, 17, types); urec(c, 8, funrec, 2); extra(c)
        if func: sub(c, 12, func)
    blk(bw, 8, 2, mod, 2); blk(bw, 23, 3, strtab_fill(stab), 2)
    return bw.tobytes()
def func_fill(lhs):
    def f(c):
        urec(c, 1, [1], 2); urec(c, 2, [lhs, 0, 1, 0], 2); urec(c, 2, [2, 2, 0], 2); urec(c, 10, [2], 2)
    return f
def phi_fill(c):
    urec(c, 1, [1], 2); urec(c, 16, [0, 2000000001, 0], 2); urec(c, 10, [1], 2)
def vst(recs): return lambda c: sub(c, 14, lambda x: [urec(x, code, vals, 2) for code, vals in recs])
class W280Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w280-s10d-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=900, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-2000:]
        cls.exe = str(cls.work / "probe"); r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
        cls.seed = (cls.work / "seed.bc").read_bytes()
    def thaw(self, data):
        f = self.work / "case.bc"; f.write_bytes(data)
        r = subprocess.run([self.exe, str(f)], capture_output=True, timeout=120, cwd=self.work)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:200]); return r.stdout.decode()
    def test_regression_surface_present(self):
        src = (LLVM / "LlvmBitcodeReader.hs").read_text(encoding="utf-8")
        for n in ("W280", "VALUE_SYMTAB_BLOCK", "decValueSymtab", "truncated VST offset", "forward value id out of range"): self.assertIn(n, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_roundtrip_and_valid_forward(self):
        self.assertIn("seed RIGHT eqBytes=True model=True", self.out)
        self.assertTrue(self.thaw(skeleton(func=func_fill(0xFFFFFFFFFFFFFFFF))).startswith("file RIGHT"))
        self.assertTrue(self.thaw(skeleton()).startswith("file RIGHT"))
    def test_negative_value_symtab_crafted(self):
        U = 0xFFFFFFFFFFFFFFFF
        cases = [("entry-ok", skeleton(vst([(1, [0, 97])])), "VALUE_SYMTAB_BLOCK is not supported"), ("fnentry-ok", skeleton(vst([(2, [0, 16])])), "VALUE_SYMTAB_BLOCK is not supported"), ("entry-trunc", skeleton(vst([(1, [3])])), "truncated ENTRY"), ("entry-vid", skeleton(vst([(1, [U, 97])])), "VST value id"), ("entry-name", skeleton(vst([(1, [0, 256])])), "string byte out of range"), ("fnentry-trunc", skeleton(vst([(2, [1])])), "truncated VST offset"), ("fnentry-arity", skeleton(vst([(2, [1, 2, 3])])), "bad FNENTRY"), ("fnentry-off", skeleton(vst([(2, [1, U])])), "VST offset"), ("vst-unknown", skeleton(vst([(9, [0])])), "VALUE_SYMTAB_BLOCK: unknown record code 9"), ("vst-nested", skeleton(lambda c: sub(c, 14, lambda x: sub(x, 11, lambda y: None))), "unexpected subblock 11")]
        for label, data, mark in cases:
            o = self.thaw(data); self.assertTrue(o.startswith("file LEFT"), f"{label}: {o[:160]!r}"); self.assertIn(mark, o, label)
            for bad in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(bad, o, label)
    def test_negative_forward_ids_and_func_symtab(self):
        def fun_vst(c):
            urec(c, 1, [1], 2); sub(c, 14, lambda x: urec(x, 2, [1], 2)); urec(c, 10, [1], 2)
        cases = [("fwd-huge", skeleton(func=func_fill(0xFFFFFFFFFFFFFFFF - 999999999)), "forward value id out of range"), ("phi-huge", skeleton(func=phi_fill), "PHI value id out of range"), ("func-vst-trunc", skeleton(func=fun_vst), "truncated VST offset")]
        for label, data, mark in cases:
            o = self.thaw(data); self.assertTrue(o.startswith("file LEFT"), f"{label}: {o[:160]!r}"); self.assertIn(mark, o, label)
            for bad in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(bad, o, label)
if __name__ == "__main__": unittest.main()
