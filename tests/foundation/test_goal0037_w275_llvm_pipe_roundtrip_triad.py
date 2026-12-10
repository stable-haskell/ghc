#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w275-s10d: LLVM .bc pipe round-trip + reader fuzz triad.
Regression: zero-bit array elements expanded a 40-byte input to 1.3 GB.
Positive (+): seed -> pipe thaw/freeze byte-identical, twice.
Negative (-): truncations, bad magic, corrupt abbrevs, zero-bit bomb
all refuse cleanly (rc=1 decode error, no crash/hang)."""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, time, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s  # noqa: E402
ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns", "-Wincomplete-record-updates"]
EMIT = """
module Main (main) where
import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import LlvmBitcodeReader (thawBitcode)
import qualified Data.ByteString as BS
i64, i32 :: LlvmType
i64 = TyInt 64; i32 = TyInt 32
f :: LlvmFunc
f = LlvmFunc "main" LExternal VDefault CCC i32 [] [] [] Nothing Nothing UANone Nothing
    (Just [LlvmBlock "entry" [IRet (Just (i32, ValConst (ConstInt i32 42)))]])
m :: LlvmModule
m = LlvmModule "arm64-apple-macosx14.0.0" "" "probe"
  [LlvmGlobal "g" LInternal VDefault False i64 (Just (ConstInt i64 7)) Nothing (Just 8) UANone []]
  [] [f] False
main :: IO ()
main = do
  let bs = encodeModule m
  BS.writeFile "seed.bc" bs
  case thawBitcode bs of
    Left e -> putStrLn ("LEFT " ++ e)
    Right m2 -> putStrLn ("OK eq=" ++ show (encodeModule m2 == bs))
"""
def ghc_bin():
    p = shutil.which("ghc")
    if p: return p
    hits = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc")); assert hits
    return str(hits[0])
def run(args, inp=None, timeout=600, cwd=None):
    return subprocess.run(args, input=inp, capture_output=True, timeout=timeout, cwd=cwd)
class BW:
    def __init__(self): self.bits = []
    def put(self, v, w):
        for i in range(w): self.bits.append((v >> i) & 1)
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
def block(bid, width, fill):
    c = BW(); fill(c); c.put(0, width); c.align()
    h = BW(); h.put(1, 2); h.vbr(bid, 8); h.vbr(width, 4); h.align(); h.put(len(c.bits) // 32, 32)
    return h.bits + c.bits
def lit(c, v): c.put(1, 1); c.vbr(v, 8)
def crafted(fill, width=3):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    bw.bits += block(8, width, fill); return bw.tobytes()
def bomb(nrec):
    def mod(c):
        c.put(3, 3); c.vbr(1, 6); c.vbr(1, 6); c.vbr(2, 6)
        c.put(2, 3); c.vbr(2, 5); lit(c, 2); c.put(0, 1); c.put(3, 3); lit(c, 97)
        for _ in range(nrec): c.put(4, 3); c.vbr(16777216, 6)
    def stab(c):
        c.put(2, 3); c.vbr(2, 5); lit(c, 1); c.put(0, 1); c.put(5, 3); c.put(4, 3); c.vbr(0, 6)
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    bw.bits += block(8, 3, mod); bw.bits += block(23, 3, stab); return bw.tobytes()
class PipeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w275-s10d-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); ghc = ghc_bin()
        (cls.work / "Emit.hs").write_text(EMIT, encoding="utf-8")
        for src, out, extra in [("BitcodePipeMain.hs", "bc-pipe", []), ("Emit.hs", "emit", []),
                                ("LlvmBitcodeDriver.hs", "llvm-bitcode-driver", ["-package", "ghc"])]:
            r = run([ghc, "-O1", *STRICT, *extra, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}",
                     "--make", str(LLVM / src) if src != "Emit.hs" else str(cls.work / src), "-o", str(cls.work / out)], timeout=900, cwd=ROOT)
            assert r.returncode == 0, (src, r.stderr.decode(errors="ignore")[-2000:])
        r = run([str(cls.work / "emit")], timeout=60, cwd=cls.work)
        assert r.returncode == 0 and b"OK eq=True" in r.stdout, r.stdout + r.stderr
        cls.seed = (cls.work / "seed.bc").read_bytes(); cls.pipe = str(cls.work / "bc-pipe")
    def thaw(self, data, timeout=10):
        t = time.time(); r = run([self.pipe, "--thaw-freeze-check"], inp=data, timeout=timeout); return r, time.time() - t
    def assert_refused(self, data, label):
        r, _ = self.thaw(data); err = r.stderr.decode(errors="ignore")
        self.assertEqual(r.returncode, 1, f"{label}: rc={r.returncode} err={err[:160]!r}")
        self.assertTrue(err.startswith("decode error:"), f"{label}: {err[:160]!r}")
        for mark in ("CallStack", "Non-exhaustive", "Prelude.", "Segmentation"): self.assertNotIn(mark, err, label)
    def test_regression_zero_bit_bomb_refused_fast(self):
        text = (LLVM / "LlvmBitcodeReader.hs").read_text(encoding="utf-8")
        for n in ("zeroBitCap", "Note [W275 zero-bit operand bound]", "zero-bit operand count"): self.assertIn(n, text)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        for nrec in (1, 5):
            data = bomb(nrec); self.assertLess(len(data), 100)
            r, dt = self.thaw(data, timeout=15)
            self.assertEqual(r.returncode, 1, r.stderr[:200]); self.assertIn("zero-bit", r.stderr.decode(errors="ignore"))
            self.assertLess(dt, 15, f"bomb nrec={nrec} took {dt:.1f}s")
    def test_positive_pipe_roundtrip_deterministic(self):
        self.assertGreater(len(self.seed), 100)
        r = run([self.pipe], inp=self.seed, timeout=60); self.assertEqual(r.returncode, 0, r.stderr[:200]); self.assertEqual(r.stdout, self.seed)
        r2 = run([self.pipe], inp=r.stdout, timeout=60); self.assertEqual(r2.returncode, 0, r2.stderr[:200]); self.assertEqual(r2.stdout, self.seed)
        chk, _ = self.thaw(self.seed); self.assertEqual(chk.returncode, 0, chk.stderr[:200])
        self.assertIn(f"thaw-freeze-check OK: {len(self.seed)} bytes", chk.stdout.decode())
    def test_negative_truncated_bad_magic_corrupt_abbrev(self):
        s = self.seed
        for n in [0, 1, 3, 4, 5, len(s) // 2, len(s) - 1]: self.assert_refused(s[:n], f"trunc{n}")
        for i in range(4):
            d = bytearray(s); d[i] ^= 0xFF; self.assert_refused(bytes(d), f"badmagic{i}")
        for label, hdr in [("wrapper", bytes([0xDE, 0xC0, 0x17, 0x0B])), ("macho64", bytes([0xCF, 0xFA, 0xED, 0xFE])), ("elf", b"\x7fELF"), ("bmstg", b"BMSTG\x03\x00\x00")]:
            self.assert_refused(hdr + s[8:], label)
        def bad_enc(c): c.put(2, 3); c.vbr(2, 5); lit(c, 1); c.put(0, 1); c.put(6, 3)
        def count_ovf(c): c.put(2, 3); c.vbr(16777217, 5); lit(c, 1)
        def nested(c): c.put(2, 3); c.vbr(2, 5); lit(c, 1); c.put(0, 1); c.put(3, 3); c.put(0, 1); c.put(1, 3); c.vbr(8, 5)
        def unknown_id(c): c.put(4, 3)
        def no_lit(c): c.put(2, 3); c.vbr(1, 5); c.put(0, 1); c.put(1, 3); c.vbr(8, 5)
        for label, fn in [("bad-enc", bad_enc), ("count-overflow", count_ovf), ("nested-array", nested), ("unknown-abbrev", unknown_id), ("no-leading-lit", no_lit)]:
            self.assert_refused(crafted(fn), label)
        for wdt in (0, 65):
            bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
            c = BW(); c.put(0, 2); c.align()
            h = BW(); h.put(1, 2); h.vbr(8, 8); h.vbr(wdt, 4); h.align(); h.put(len(c.bits) // 32, 32)
            bw.bits += h.bits + c.bits; self.assert_refused(bw.tobytes(), f"width{wdt}")
        for i in range(0, len(s), 17):
            for x in (0xFF, 0x01):
                d = bytearray(s); d[i] ^= x; r, _ = self.thaw(bytes(d)); err = r.stderr.decode(errors="ignore")
                self.assertIn(r.returncode, (0, 1), f"flip{i}^{x:02x} rc={r.returncode}")
                if r.returncode == 1: self.assertTrue(err.startswith("decode error:") or "MISMATCH" in err, f"flip{i}: {err[:120]!r}")
if __name__ == "__main__":
    unittest.main()
