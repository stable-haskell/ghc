#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271-s7d: CLR resumable --from-mstg / .bmstg emission triad.
Regression: ClrCompilerMain refused -x bmstg / .bmstg inputs and had no
--from-mstg door, so CLR emission could not resume from serialized IR.
Positive (+): .bmstg, .mstg text, stdin, separate-arg and -x bmstg forms
all emit byte-identical verified PE32+/CIL DLLs (fixed zero timestamp);
--bmstg-out re-freezes the resumed module canonically.
Negative (-): truncated/trailing/bad-magic/empty IR, format mismatches,
unknown extensions, missing --from-mstg/--emit-dll refuse closed with
no DLL written. No Java compiled here: cached_javac n/a.
"""
from __future__ import annotations
import shutil, struct, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
CLR = ROOT / "native-hs/clr"
BIN = ROOT / ".build/w271-s7d/bin/clr-ghc"
OBJ = ROOT / ".build/w271-s7d/obj"
PRODUCER = ROOT / ".build/w271-s7d/bin/ir-producer"
POBJ = ROOT / ".build/w271-s7d/producer-obj"
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc", "declscc")]
PKGS = [x for p in ("base", "bytestring", "containers", "directory", "filepath", "unix", "process") for x in ("-package", p)]
PRODUCER_SRC = ('module Main (main) where\n'
  'import qualified Data.ByteString as BS\nimport ClrBenchCorpus (kernelEntry, lookupKernel)\n'
  'import MstgAst (MstgModule)\nimport MstgCodec (freezeBinary, freezeText)\nimport System.Environment (getArgs)\n'
  'fibEntry :: MstgModule\nfibEntry = case lookupKernel "fib20" of\n  Just ks -> kernelEntry ks\n  Nothing -> error "fib20 kernel missing"\n'
  'main :: IO ()\nmain = do\n  [b, m] <- getArgs\n  BS.writeFile b (freezeBinary fibEntry)\n  BS.writeFile m (freezeText fibEntry)\n')
def run(cmd, data=None, timeout=600):
    return subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, cwd=str(ROOT))
def build(ghc, src, outdir, out, main_is):
    owned = [CLR / n for n in ("ClrCompilerMain.hs", "ClrFromMstg.hs", "ClrFromMstgMain.hs")]
    if out.is_file() and all(out.stat().st_mtime >= p.stat().st_mtime for p in owned + [src]): return
    outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
    r = run([ghc, "--make", "-j2", "-O1", "-Wall", "-Werror", "-Wcompat",
             "-Wincomplete-uni-patterns", "-Wincomplete-record-updates", "-threaded",
             "-hide-all-packages", *PKGS, *INCS, "-main-is", main_is, str(src),
             "-outputdir", str(outdir), "-o", str(out)], timeout=1800)
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
class ClrFromMstgTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "pinned GHC 9.14 not on PATH"
        build(ghc, CLR / "ClrFromMstgMain.hs", OBJ, BIN, "ClrFromMstgMain")
        psrc = cls._src = POBJ / "Producer.hs"; POBJ.mkdir(parents=True, exist_ok=True)
        psrc.write_text(PRODUCER_SRC, encoding="utf-8")
        build(ghc, psrc, POBJ, PRODUCER, "Main")
        cls.tmp = Path(tempfile.mkdtemp(prefix="w271-s7d-"))
        cls.bm = cls.tmp / "Fib20.bmstg"; cls.tx = cls.tmp / "Fib20.mstg"
        r = run([str(PRODUCER), str(cls.bm), str(cls.tx)], timeout=120)
        assert r.returncode == 0 and cls.bm.read_bytes()[:5] == b"BMSTG", r.stderr[-500:]
        cls.bm_bytes = cls.bm.read_bytes(); cls.tx_bytes = cls.tx.read_bytes()
    def emit(self, args, data=None, outname="out.dll"):
        out = self.tmp / outname
        if out.exists(): out.unlink()
        r = run([str(BIN), *args], data=data, timeout=300)
        return r, out
    def dll(self, tag, args, data=None):
        r, out = self.emit(args, data, tag + ".dll")
        self.assertEqual(r.returncode, 0, (args, r.stderr[-1000:]))
        return out.read_bytes()
    def assert_deterministic_layout(self, dll):
        self.assertEqual(dll[:2], b"MZ")
        pe = struct.unpack_from("<I", dll, 0x3C)[0]
        self.assertEqual(dll[pe:pe + 4], b"PE\0\0")
        self.assertEqual(struct.unpack_from("<I", dll, pe + 8)[0], 0)  # TimeDateStamp
        self.assertGreater(len(dll), 512)
    def test_positive_bmstg_deterministic_dll(self):
        a = self.dll("a", [f"--from-mstg={self.bm}", f"--emit-dll={self.tmp/'a.dll'}"])
        b = self.dll("b", ["--from-mstg", str(self.bm), "-o", str(self.tmp / "b.dll")])
        self.assertEqual(a, b); self.assert_deterministic_layout(a)
    def test_positive_mstg_stdin_and_x_bmstg_commute(self):
        base = self.dll("base", [f"--from-mstg={self.bm}", f"--emit-dll={self.tmp/'base.dll'}"])
        tx = self.dll("tx", [f"--from-mstg={self.tx}", f"--emit-dll={self.tmp/'tx.dll'}"])
        self.assertEqual(tx, base)
        r, out = self.emit(["--from-mstg", "-", f"--emit-dll={self.tmp/'stdin.dll'}"], self.bm_bytes, "stdin.dll")
        self.assertEqual(r.returncode, 0, r.stderr[-1000:]); self.assertEqual(out.read_bytes(), base)
        odd = self.tmp / "odd.bin"; odd.write_bytes(self.bm_bytes)
        x = self.dll("x", ["-x", "bmstg", f"--from-mstg={odd}", f"--emit-dll={self.tmp/'x.dll'}"])
        self.assertEqual(x, base)
    def test_positive_bmstg_out_refreeze_resumes_identical(self):
        outdir = self.tmp / "refrozen"
        got = self.dll("re", [f"--from-mstg={self.tx}", f"--bmstg-out={outdir}", f"--emit-dll={self.tmp/'re.dll'}"])
        refrozen = outdir / "Fib20.bmstg"
        self.assertEqual(refrozen.read_bytes(), self.bm_bytes)
        again = self.dll("again", [f"--from-mstg={refrozen}", f"--emit-dll={self.tmp/'again.dll'}"])
        self.assertEqual(again, got)
    def test_regression_flags_registered_no_banned_patterns(self):
        main_src = (CLR / "ClrCompilerMain.hs").read_text(encoding="utf-8")
        for n in ("optFromMstg", "optEmitDll", "optBmstgOut", '"--from-mstg="', '"--emit-dll="', '"bmstg"', '".bmstg"'):
            self.assertIn(n, main_src)
        emit_src = (CLR / "ClrFromMstg.hs").read_text(encoding="utf-8")
        for n in ("decodeBmstgBytesCheckedSafe", "decodeBmstgStreamCheckedSafe", "mstgToDll", "freezeBinary"):
            self.assertIn(n, emit_src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_corrupt_ir_refused_no_dll(self):
        bm = self.bm_bytes
        corrupt = {"empty": b"", "trunc-quarter": bm[:len(bm)//4], "trunc-half": bm[:len(bm)//2],
                   "trunc-last": bm[:-1], "trailing": bm + b"\x00", "bad-magic": b"XMSTG" + bm[5:],
                   "bad-version": bm[:5] + b"\x09" + bm[6:], "garbage": b"not ir at all"}
        for name, data in corrupt.items():
            p = self.tmp / (name + ".bmstg"); p.write_bytes(data)
            r, out = self.emit([f"--from-mstg={p}", f"--emit-dll={self.tmp/'neg.dll'}"], outname="neg.dll")
            self.assertNotEqual(r.returncode, 0, name); self.assertFalse(out.exists(), name)
    def test_negative_format_and_flag_refusals(self):
        # .bmstg bytes under a .mstg name, and vice versa
        wrong_tx = self.tmp / "wrong.mstg"; wrong_tx.write_bytes(self.bm_bytes)
        wrong_bm = self.tmp / "wrong.bmstg"; wrong_bm.write_bytes(self.tx_bytes)
        odd = self.tmp / "odd.txt"; odd.write_bytes(self.bm_bytes)
        argsets = [
            [f"--from-mstg={wrong_tx}", "--emit-dll=" + str(self.tmp / "n1.dll")],
            [f"--from-mstg={wrong_bm}", "--emit-dll=" + str(self.tmp / "n2.dll")],
            [f"--from-mstg={odd}", "--emit-dll=" + str(self.tmp / "n3.dll")],
            ["-x", "jstg", f"--from-mstg={self.bm}", "--emit-dll=" + str(self.tmp / "n4.dll")],
            [f"--from-mstg={self.bm}"],                                  # no output door
            [f"--emit-dll={self.tmp/'n5.dll'}"],                         # no --from-mstg
            ["--from-mstg=", f"--emit-dll={self.tmp/'n6.dll'}"],         # empty argument
            [f"--from-mstg={self.tmp/'missing.bmstg'}", "--emit-dll=" + str(self.tmp / "n7.dll")],
        ]
        for i, args in enumerate(argsets, 1):
            r, out = self.emit(args, outname=f"n{i}.dll")
            self.assertNotEqual(r.returncode, 0, args); self.assertFalse(out.exists(), args)
if __name__ == "__main__": unittest.main()
