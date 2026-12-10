#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w271-s10c: multi-stage pipe composition in ghc-ir-pipe.

Regression: --phase=stg-to-mstg / opt-mstg / emit-target were unknown
phases (exitFailure "unknown phase") before this slice.
Positive: a real BUST fixture (entry = 40 + 2, built from the real
PhaseIrs types) flows stg-to-mstg | opt-mstg | emit-target for BOTH
--target=jvm (jar runs on HotSpot printing 42) and --target=llvm
(BC magic, plus external opt -passes=verify when available), over
both binary and S-expression MSTG streams.
Negative: missing/bogus --target, unknown --opt pass, garbage input,
and a missing entry binder all fail closed with empty stdout.
No Java is compiled by this triad (the pipe emits the jar itself,
verified by running it under HotSpot): cached_javac n/a.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s

ROOT = Path(__file__).resolve().parents[2]
PIPE_SRC = ROOT / "native-hs/mstg/ResumableIrPipeMain.hs"
BIN = ROOT / ".build/w271-s10c/bin/ghc-ir-pipe"
OBJ = ROOT / ".build/w271-s10c/obj"
POBJ = ROOT / ".build/w271-s10c/producer-obj"
PBIN = ROOT / ".build/w271-s10c/bin/bust-producer"
PRODUCER = ('module Main (main) where\n'
            'import qualified Data.ByteString as BS\n'
            'import DualWireCodec (freezeBin)\nimport PhaseIrs\n'
            'mkU :: String -> Int -> PrimRep -> UstgId\n'
            'mkU n i r = UstgId n (Unique "v" i) (TyConApp intTyCon []) r stdIdInfo\n'
            'main :: IO ()\nmain = BS.putStr (freezeBin pipeMod)\n'
            '  where pipeMod = UstgModule "PipeMain" []\n'
            '          [ UstgNonRec (mkU "entry" 1 IntRep)\n'
            '              (UstgThunk (UstgClosure Updatable [])\n'
            '                (UOp "+#" [ UstgLitArg (MachInt 40 IntRep)\n'
            '                          , UstgLitArg (MachInt 2 IntRep) ])) ]\n')
INCS = [f"-i{ROOT/'native-hs'/d}" for d in
        ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc")]
PKGS = ["-package", "ghc", "-package", "ghc-boot", "-package", "base",
        "-package", "bytestring", "-package", "containers", "-package",
        "directory", "-package", "filepath", "-package", "process",
        "-package", "unix", "-package", "array"]


def run(cmd, data=None, timeout=900):
    return subprocess.run(cmd, input=data, capture_output=True,
                          timeout=timeout, cwd=str(ROOT))


def build(ghc, src, outdir, out, extra=()):
    stale = (not out.is_file() or out.stat().st_mtime <
             max(src.stat().st_mtime, PIPE_SRC.stat().st_mtime))
    if stale:
        outdir.mkdir(parents=True, exist_ok=True)
        out.parent.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O0", "-Wall", "-Werror", "-Wcompat",
                 "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                 "-threaded", "-rtsopts", *PKGS, *INCS, *extra,
                 "-main-is", "Main", str(src), "-outputdir", str(outdir),
                 "-o", str(out)], timeout=1500)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]


class PipePhaseComposeTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc")
        assert ghc, "ghc not found (use the pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w271-s10c-"))
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        build(ghc, PIPE_SRC, OBJ, BIN)
        build(ghc, cls.tmp / "Producer.hs", POBJ, PBIN)
        r = run([str(PBIN)], timeout=120)
        assert r.returncode == 0 and r.stdout[:4] == b"BUST", r.stderr[-500:]
        cls.bust = r.stdout

    def pipe(self, stages, data):
        cur = data
        for args in stages:
            r = run([str(BIN), *args], data=cur, timeout=300)
            self.assertEqual(r.returncode, 0, r.stderr.decode(errors="ignore")[-1500:])
            cur = r.stdout
        return cur

    def chain(self, target, sexpr=False):
        fmt = ["--out-fmt=sexpr"] if sexpr else []
        return self.pipe([
            ["--phase=stg-to-mstg", f"--target={target}", "--lint", *fmt],
            ["--phase=opt-mstg", f"--target={target}"],  # bridge spellings: no strict lint
            ["--phase=emit-target", f"--target={target}", "--entry=entry"],
        ], self.bust)

    def test_positive_jvm_jar_runs_42(self):
        for sexpr in (False, True):
            jar = self.chain("jvm", sexpr)
            self.assertEqual(jar[:4], b"PK\x03\x04")
            path = self.tmp / ("prog-jvm" + ("-s" if sexpr else "") + ".jar")
            path.write_bytes(jar)
            java = shutil.which("java"); self.assertIsNotNone(java)
            r = run([java, "-jar", str(path)], timeout=120)
            self.assertEqual((r.returncode, r.stdout), (0, b"42\n"),
                             r.stderr.decode(errors="ignore")[-1000:])

    def test_positive_llvm_bc_magic_and_verify(self):
        bc = self.chain("llvm")
        self.assertEqual(bc[:4], b"BC\xc0\xde")
        self.assertGreater(len(bc), 100)
        opt = shutil.which("opt")
        if opt:
            path = self.tmp / "prog.bc"; path.write_bytes(bc)
            v = run([opt, "-passes=verify", str(path), "-o", "/dev/null"], timeout=120)
            self.assertEqual(v.returncode, 0, v.stderr.decode(errors="ignore")[-1000:])

    def test_regression_phases_registered_no_banned_patterns(self):
        src = PIPE_SRC.read_text(encoding="utf-8")
        for needle in ('"stg-to-mstg"', '"opt-mstg"', '"emit-target"',
                       '"jvm"', '"llvm"', "thawAny", "freezeBinary",
                       "lowerDocWith", "jvmAssembleJar"):
            self.assertIn(needle, src)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_negative_fail_closed(self):
        cases = [
            (["--phase=emit-target", "--entry=entry"], None),  # no --target
            (["--phase=emit-target", "--target=bogus", "--entry=entry"], None),
            (["--phase=opt-mstg", "--opt=boguspass"], None),
            (["--phase=stg-to-mstg", "--target=jvm"], b"garbage-not-bust"),
            (["--phase=emit-target", "--target=jvm", "--entry=noSuch"], None),
        ]
        bmstg = self.pipe([["--phase=stg-to-mstg", "--target=jvm"]], self.bust)
        for args, data in cases:
            data = bmstg if data is None else data
            r = run([str(BIN), *args], data=data, timeout=120)
            self.assertNotEqual(r.returncode, 0, args)
            self.assertEqual(r.stdout, b"", args)


if __name__ == "__main__":
    unittest.main()
