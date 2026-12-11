#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w279-s10d: LLVM bitcode type-cycle / GEP / truncation triad.
Regression: self/forward struct type refs, exponential/deep type DAGs,
and OOB or past-scalar GEP indices (instruction + constexpr) thawed
and re-encoded into verifier-invalid bitcode (expdag hung outright).
Positive (+): valid struct GEPs (inst + CE) round-trip byte-exact;
moderately deep types still decode.
Negative (-): crafted type cycles, expansion/depth bombs, OOB/negative
GEP indices, past-scalar GEPs and every truncated prefix of a
function-body seed refuse as LEFT errors -- never exceptions/hangs."""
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
import System.Environment (getArgs)
import System.Exit (exitFailure)
i64,i32,ptr,st :: LlvmType
i64=TyInt 64; i32=TyInt 32; ptr=TyPtr; st=TyStruct False [i64,i64]
gepF :: Int -> LlvmFunc
gepF k0=LlvmFunc "f" LExternal VDefault CCC ptr [(ptr,[])] [] [] Nothing Nothing UANone Nothing (Just [LlvmBlock "entry" [IGetElementPtr False st (ValArg 0) [ValConst (ConstInt i64 0),ValConst (ConstInt i32 (toInteger k0))],IRet (Just (ptr,ValTmp 0))]])
gepMod :: Int -> LlvmModule
gepMod k=LlvmModule "" "" "" [] [] [gepF k] False
ceMod :: Int -> LlvmModule
ceMod k0=LlvmModule "" "" "" [LlvmGlobal "buf" LInternal VDefault True st Nothing Nothing Nothing UANone [],LlvmGlobal "p" LInternal VDefault True ptr (Just (ConstGep False st (ConstGlobalAddr "buf") [ConstInt i64 0,ConstInt i32 (toInteger k0)])) Nothing Nothing UANone []] [] [] False
ceScalar :: LlvmModule
ceScalar=LlvmModule "" "" "" [LlvmGlobal "buf" LInternal VDefault True i64 Nothing Nothing Nothing UANone [],LlvmGlobal "p" LInternal VDefault True ptr (Just (ConstGep False i64 (ConstGlobalAddr "buf") [ConstInt i64 0,ConstInt i64 0])) Nothing Nothing UANone []] [] [] False
force :: BS.ByteString -> Either String LlvmModule -> String
force _orig (Left e) = "LEFT " ++ e
force orig (Right m2) = "RIGHT eqBytes=" ++ show (encodeModule m2 == orig)
tryE :: IO String -> IO String
tryE io = do r <- try io :: IO (Either SomeException String); return (either (\e -> "EXCEPTION " ++ show e) id r)
tryS :: String -> BS.ByteString -> IO String
tryS nm bs = tryE (evaluate (force bs (thawBitcode bs))) >>= \s -> return (nm ++ " " ++ s)
die :: String -> IO ()
die m = putStrLn ("FAIL " ++ m) >> exitFailure
main :: IO ()
main = do
  args <- getArgs
  case args of
    (f:_) -> do bs <- BS.readFile f; tryS "file" bs >>= putStrLn
    _ -> mapM_ (\(nm,m) -> do
          r <- tryE (show . BS.length <$> evaluate (encodeModule m))
          case r of
            ('E':'X':_) -> die (nm ++ " encode " ++ r)
            _ -> BS.writeFile (nm ++ ".bc") (encodeModule m) >> tryS nm (encodeModule m) >>= putStrLn)
          [("gep-good",gepMod 1),("gep-oob",gepMod 5),("gep-neg",gepMod (-1)),("ce-good",ceMod 1),("ce-oob",ceMod 5),("ce-scalar",ceScalar)]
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
def skeleton(type_recs, stab=b"g"):
    bw = BW(); bw.bits = [b for byte in b"BC\xc0\xde" for b in [(byte >> i) & 1 for i in range(8)]]
    def types(c):
        urec(c, 1, [len(type_recs)], 2)
        for code, vals in type_recs: urec(c, code, vals, 2)
    def mod(c): urec(c, 1, [2], 2); sub(c, 17, types)
    blk(bw, 8, 2, mod, 2); blk(bw, 23, 3, strtab_fill(stab), 2)
    return bw.tobytes()
class W279Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.td = tempfile.TemporaryDirectory(prefix="w279-s10d-"); cls.addClassCleanup(cls.td.cleanup)
        cls.work = Path(cls.td.name); (cls.work / "Main.hs").write_text(HARNESS, encoding="utf-8")
        r = subprocess.run([ghc_bin(), "-O1", *STRICT, "-outputdir", str(cls.work / "obj"), f"-i{LLVM}", "--make", str(cls.work / "Main.hs"), "-o", str(cls.work / "probe")], capture_output=True, timeout=900, cwd=ROOT)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-2000:]
        cls.exe = str(cls.work / "probe"); r = subprocess.run([cls.exe], capture_output=True, timeout=300, cwd=cls.work)
        cls.out = r.stdout.decode(); assert r.returncode == 0, cls.out[-2000:] + r.stderr.decode(errors="ignore")[-500:]
        cls.seed = (cls.work / "gep-good.bc").read_bytes()
    def thaw(self, data):
        f = self.work / "case.bc"; f.write_bytes(data)
        r = subprocess.run([self.exe, str(f)], capture_output=True, timeout=120, cwd=self.work)
        self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[:200]); return r.stdout.decode()
    def test_regression_surface_present(self):
        src = (LLVM / "LlvmBitcodeReader.hs").read_text(encoding="utf-8")
        for n in ("W279 type cycles", "W279 GEP index bounds", "cyclic type reference", "maxTypeDepth", "maxTypeSize", "checkGepIdxsE", "checkConstGepIdxs"): self.assertIn(n, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_valid_geps_roundtrip(self):
        self.assertIn("gep-good RIGHT eqBytes=True", self.out); self.assertIn("ce-good RIGHT eqBytes=True", self.out)
        self.assertTrue(self.thaw(skeleton([(7, [64]), (18, [0, 0, 0])])).startswith("file RIGHT"))
        deep_ok = [(7, [64])] + [(12, [1, i - 1]) for i in range(1, 41)]
        self.assertTrue(self.thaw(skeleton(deep_ok)).startswith("file RIGHT"), "depth-40 chain refused")
    def test_negative_gep_and_type_cases(self):
        for nm, mark in [("gep-oob", "GEP struct index out of range: 5"), ("gep-neg", "GEP struct index out of range: -1"), ("ce-oob", "constexpr GEP struct index out of range: 5"), ("ce-scalar", "constexpr GEP index past scalar type")]:
            line = [ln for ln in self.out.splitlines() if ln.startswith(nm + " ")]
            self.assertTrue(line, nm + ": " + self.out[-400:]); self.assertIn("LEFT", line[0], nm); self.assertIn(mark, line[0], nm)
        expdag = [(7, [64])] + [(18, [0, i - 1, i - 1]) for i in range(1, 31)]
        deep = [(7, [64])] + [(12, [1, i - 1]) for i in range(1, 5000)]
        cases = [("selfref", [(18, [0, 0])], "cyclic type reference"), ("forward", [(7, [64]), (18, [0, 2]), (18, [0, 1])], "cyclic type reference"), ("oobtype", [(11, [3, 9])], "type id out of range: 9"), ("expdag", expdag, "expanded type size exceeds bound"), ("deepvec", deep, "type nesting depth exceeds bound")]
        for label, recs, mark in cases:
            o = self.thaw(skeleton(recs)); self.assertTrue(o.startswith("file LEFT"), f"{label}: {o[:160]!r}"); self.assertIn(mark, o, label)
            for bad in ("EXCEPTION", "CallStack", "Segmentation"): self.assertNotIn(bad, o, label)
    def test_negative_truncated_function_bodies(self):
        for n in range(len(self.seed)):
            o = self.thaw(self.seed[:n])
            self.assertTrue(o.startswith("file LEFT"), f"prefix {n}: {o[:160]!r}")
            self.assertNotIn("EXCEPTION", o, f"prefix {n}")
if __name__ == "__main__":
    unittest.main()
