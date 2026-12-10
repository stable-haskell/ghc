#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0  # Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w274-s10c triad: packed CString/UTF-8 literals + puts/write IO via the pipe.

Regression: a real .hs calling unpackCString#/unpackCStringUtf8#/
unpackAppendCString#/unpackAppendCStringUtf8# on packed Addr#
literals and foreign "puts"/"write" through withCString failed the
ResumableIrPipeMain --from-mstg LLVM leg with "unknown callee:
getForeignEncoding" (no $wwithCString/packCStringUtf8 lowering);
the spine sinks also truncated codepoints to one byte.
Positive (+): StgToMstg -> --from-mstg -> emit-target --target=llvm
passes opt -passes=verify, clang-links, and stdout/stderr match
native GHC byte-for-byte (puts last on stdout, write on stderr).
Negative (-): truncated .bmstg, garbage .bc and a bogus --target
all fail closed with empty stdout / nonzero opt.
No Java is compiled (the LLVM leg emits bitcode itself): cached_javac n/a.
"""
from __future__ import annotations
import glob, os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CACHE = ROOT / ".build" / "w274-s10c"
PIPE_SRC = ROOT / "native-hs/mstg/ResumableIrPipeMain.hs"
LLVM_SRC = ROOT / "native-hs/llvm/MstgToLlvmBitcode.hs"
SAMPLE_HS = r"""{-# LANGUAGE MagicHash #-}
{-# LANGUAGE ForeignFunctionInterface #-}
module Sample (main) where
import GHC.CString (unpackCString#, unpackCStringUtf8#, unpackAppendCString#, unpackAppendCStringUtf8#)
import Foreign.C.String (CString, withCString)
import Foreign.C.Types (CInt (..), CSize (..), CLong (..))
foreign import ccall unsafe "puts" c_puts :: CString -> IO CInt
foreign import ccall unsafe "write" c_write :: CInt -> CString -> CSize -> IO CLong
main :: IO ()
main = do
  _n <- withCString "via-write\n" (\cs -> c_write 2 cs 10)
  putStrLn (unpackCString# "packed-latin"#)
  putStrLn (unpackCStringUtf8# "packed-utf8-\xce\xbb"#)
  putStrLn (unpackAppendCString# "app-"# (unpackCStringUtf8# "tail-\xce\xbb"#))
  putStrLn (unpackAppendCStringUtf8# "u8-\xce\xbb-"# (unpackCString# "end"#))
  r1 <- withCString "via-puts" c_puts
  _m <- withCString ("puts-ret=" ++ show r1 ++ "\n") (\cs -> c_write 2 cs 11)
  return ()
"""
ENV = dict(os.environ, PATH="/usr/bin:/bin:" + os.environ["PATH"])
def run(a, data=None, t=600):
    return subprocess.run(a, input=data, stdout=subprocess.PIPE, stderr=subprocess.PIPE, timeout=t, cwd=str(ROOT), env=ENV)
def ghc():
    for pat in ("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc", "/nix/store/*-ghc-9.14*/bin/ghc"):
        for c in sorted(glob.glob(pat)):
            if "9.14" in run([c, "--version"], t=60).stdout.decode(): return c
    c = shutil.which("ghc")
    if c and "9.14" in run([c, "--version"], t=60).stdout.decode(): return c
    raise unittest.SkipTest("no pinned GHC 9.14")
def tool(n):
    for d in sorted(glob.glob("/nix/store/*-llvm-21.1.8/bin")):
        if (Path(d) / n).is_file(): return str(Path(d) / n)
    return shutil.which(n) or (_ for _ in ()).throw(unittest.SkipTest(n))
def build(g, name, srcs, argv, strict=True):
    out = CACHE / "bin" / name; obj = CACHE / "obj" / name
    if not out.is_file() or out.stat().st_mtime < max(s.stat().st_mtime for s in srcs):
        obj.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
        wflags = ["-Wall", "-Werror"] + (["-Wcompat", "-Wincomplete-uni-patterns",
            "-Wincomplete-record-updates"] if strict else [])
        p = run([g, "--make", "-O0", *wflags, "-threaded", "-rtsopts", *argv, "-outputdir", str(obj), "-o", str(out)], t=1500)
        assert p.returncode == 0, p.stderr.decode(errors="ignore")[-3000:]
    return out
class W274LlvmStringsUtf8Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        g = ghc(); cls.g = g
        incs = lambda *ds: [f"-i{ROOT/'native-hs'/d}" for d in ds]
        pkgs = ["-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring",
                "-package", "containers", "-package", "directory", "-package", "filepath",
                "-package", "process", "-package", "unix", "-package", "array"]
        cls.pipe = build(g, "ghc-ir-pipe", [PIPE_SRC, LLVM_SRC],
            [*pkgs, *incs("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc"), "-main-is", "Main", str(PIPE_SRC)])
        prod_src = ROOT / "native-hs/mstg/StgToMstgDriver.hs"
        cls.prod = build(g, "stg-to-mstg", [prod_src],
            ["-package", "ghc", "-package", "ghc-boot", "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "directory", "-package", "filepath",
             *incs("mstg", "jstg"), f"-i{ROOT/'frontend/src'}", "-main-is", "Main", str(prod_src)], strict=False)
        cls.work = Path(tempfile.mkdtemp(prefix="w274-s10c-"))
        (cls.work / "Sample.hs").write_text(SAMPLE_HS, encoding="utf-8")
        mstg = cls.work / "mstg-out"; mstg.mkdir()
        lib = str(Path(g).parent.parent / "lib")
        p = run([str(cls.prod), str(cls.work / "Sample.hs"), "--target", "llvm-phaseB", "--mstg-out", str(mstg),
                 "-no-link", "--no-dmstg-lint", "--ghc-libdir", lib, "-O2"], t=300)
        assert p.returncode == 0, p.stderr.decode(errors="ignore")[-2000:]
        cls.mstg = mstg / "Sample.mstg"; assert cls.mstg.is_file()
        p = run([str(cls.pipe), "--from-mstg"], data=cls.mstg.read_bytes(), t=300)
        assert p.returncode == 0 and p.stdout[:5] == b"BMSTG", f"from-mstg: {p.stderr[-500:]!r}"
        cls.bmstg = p.stdout
        p = run([str(cls.pipe), "--phase=emit-target", "--target=llvm", "--entry=main"], data=cls.bmstg, t=300)
        assert p.returncode == 0, p.stderr.decode(errors="ignore")[-2000:]
        cls.bc = cls.work / "sample.bc"; cls.bc.write_bytes(p.stdout)
    def emit(self, data, *extra):
        return run([str(self.pipe), "--phase=emit-target", "--target=llvm", "--entry=main", *extra], data=data, t=300)
    def test_regression_from_mstg_lowering_and_verify(self):
        self.assertTrue(self.bc.read_bytes().startswith(b"BC\xc0\xde"))
        p = run([tool("opt"), "-passes=verify", "-disable-output", str(self.bc)], t=180)
        self.assertEqual(p.returncode, 0, p.stderr.decode(errors="ignore")[-2000:])
        ir = run([tool("llvm-dis"), str(self.bc), "-o", "-"], t=120).stdout.decode()
        for needle in ("packed-latin", "@puts(", "@write(", "mstg.packCStringUtf8",
                       "mstg.mkForeignTextEncoder", 'c"UTF-8\\00"'):
            self.assertIn(needle, ir)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_native_stdout_stderr_parity(self):
        nat = self.work / "native"
        p = run([self.g, "-O2", "-main-is", "Sample", "-o", str(nat), str(self.work / "Sample.hs"),
                 "-outputdir", str(self.work / "ghc-obj")], t=300)
        self.assertEqual(p.returncode, 0, p.stderr.decode(errors="ignore")[-2000:])
        n = run([str(nat)], t=60); self.assertEqual(n.returncode, 0)
        clang = shutil.which("clang") or self.skipTest("no clang")
        exe = self.work / "target"
        p = run([clang, "-O0", "-w", str(self.bc), "-o", str(exe)], t=300)
        self.assertEqual(p.returncode, 0, p.stderr.decode(errors="ignore")[-2000:])
        t = run([str(exe)], t=60)
        self.assertEqual((t.returncode, t.stdout, t.stderr), (0, n.stdout, n.stderr),
                         f"target={t.stdout!r}/{t.stderr!r} native={n.stdout!r}/{n.stderr!r}")
        p2 = self.emit(self.bmstg)
        self.assertEqual(p2.returncode, 0); self.assertEqual(p2.stdout, self.bc.read_bytes(), "not deterministic")
    def test_negative_fail_closed(self):
        trunc = self.bmstg[:len(self.bmstg) // 2]
        r = run([str(self.pipe), "--from-mstg"], data=trunc, t=120)
        self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
        r = run([str(self.pipe), "--phase=emit-target", "--target=bogus", "--entry=main"], data=self.bmstg, t=120)
        self.assertNotEqual(r.returncode, 0); self.assertEqual(r.stdout, b"")
        bad = self.work / "garbage.bc"; bad.write_bytes(b"not bitcode at all")
        self.assertNotEqual(run([tool("opt"), "-passes=verify", "-disable-output", str(bad)], t=60).returncode, 0)
        short = self.work / "short.bc"; short.write_bytes(self.bc.read_bytes()[:64])
        self.assertNotEqual(run([tool("opt"), "-passes=verify", "-disable-output", str(short)], t=60).returncode, 0)
if __name__ == "__main__":
    unittest.main()
