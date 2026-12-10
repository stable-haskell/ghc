#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w272-s10c: ``ghc | ghc | ghc`` pipe composition across -O levels.

Regression: ``ghc-ir-pipe`` silently ignored ``-O*`` (so ``-O0`` still
optimized and ``-O3`` was accepted) and ``mstg-llvm-driver`` refused
``-O1/-O2`` as unknown flags, breaking ``--dump-mstg | --from-mstg``
chains that carry an optimization level on every stage.
Positive (+): BUST fixture (entry = 40 + 2) flows stg-to-mstg |
--from-mstg --dump-mstg | opt-mstg | emit-target at each of
-O0/-O1/-O2 (jar prints 42); -O0/--opt-mstg=none is the identity on
.bmstg bytes, -O1 == -O2 == no-flag (default pipeline); the LLVM
driver accepts -O0/-O1/-O2 on --from-mstg stdin and emits identical
BC-magic bitcode. Strict header: every MSTG stage demands the exact
``BMSTG\\x03\\x00\\x00`` header before thaw.
Negative (-): bad version byte, truncated header, empty stream and
-O3/-Ox refuse fail-closed with empty stdout at every stage.
No Java is compiled here (the pipe emits the jar; HotSpot runs it).
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
PIPE_SRC = ROOT / "native-hs/mstg/ResumableIrPipeMain.hs"
DRV_SRC = ROOT / "native-hs/llvm/MstgLlvmDriver.hs"
BIN = ROOT / ".build/w272-s10c/bin/ghc-ir-pipe"
DBIN = ROOT / ".build/w272-s10c/bin/mstg-llvm-driver"
OBJ = ROOT / ".build/w272-s10c/obj"; DOBJ = ROOT / ".build/w272-s10c/dobj"
POBJ = ROOT / ".build/w272-s10c/pobj"; PBIN = ROOT / ".build/w272-s10c/bin/bust-producer"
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
INCS = [f"-i{ROOT/'native-hs'/d}" for d in ("mstg", "clr", "codegen", "jstg", "llvm", "wasmgc")]
PKGS = ["-package", "ghc", "-package", "ghc-boot", "-package", "base",
        "-package", "bytestring", "-package", "containers", "-package",
        "directory", "-package", "filepath", "-package", "process",
        "-package", "unix", "-package", "array"]
STRICT = ["-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
          "-Wincomplete-record-updates"]


def run(cmd, data=None, timeout=900):
    return subprocess.run(cmd, input=data, capture_output=True,
                          timeout=timeout, cwd=str(ROOT))
def build(ghc, src, outdir, out, pkgs=PKGS, extra=()):
    stale = (not out.is_file() or out.stat().st_mtime <
             max(src.stat().st_mtime, PIPE_SRC.stat().st_mtime,
                 DRV_SRC.stat().st_mtime))
    if stale:
        outdir.mkdir(parents=True, exist_ok=True); out.parent.mkdir(parents=True, exist_ok=True)
        r = run([ghc, "--make", "-O1", *STRICT, "-threaded", "-rtsopts", *pkgs,
                 *INCS, *extra, "-main-is", "Main", str(src),
                 "-outputdir", str(outdir), "-o", str(out)], timeout=1800)
        assert r.returncode == 0, r.stderr.decode(errors="ignore")[-3000:]
class PipeOptLevelsTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        ghc = shutil.which("ghc"); assert ghc, "ghc not found (use pinned fast PATH)"
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272-s10c-"))
        (cls.tmp / "Producer.hs").write_text(PRODUCER, encoding="utf-8")
        build(ghc, PIPE_SRC, OBJ, BIN)
        build(ghc, DRV_SRC, DOBJ, DBIN, pkgs=(), extra=("-DWITH_MSTG_PIPE",))
        build(ghc, cls.tmp / "Producer.hs", POBJ, PBIN)
        r = run([str(PBIN)], timeout=120)
        assert r.returncode == 0 and r.stdout[:4] == b"BUST", r.stderr[-500:]
        cls.bust = r.stdout
        cls.raw = run([str(BIN), "--phase=stg-to-mstg", "--target=jvm"],
                      data=cls.bust, timeout=300).stdout
        assert cls.raw[:8] == b"BMSTG\x03\x00\x00", cls.raw[:8]

    def stage(self, args, data):
        r = run([str(BIN), *args], data=data, timeout=300)
        self.assertEqual(r.returncode, 0, (args, r.stderr.decode(errors="ignore")[-1200:]))
        return r

    def refused(self, cmd, args, data):
        r = run([str(cmd), *args], data=data, timeout=300)
        self.assertNotEqual(r.returncode, 0, args); self.assertEqual(r.stdout, b"", args)

    def chain(self, level):
        bm = self.stage(["--phase=opt-mstg", "--target=jvm", level], self.raw).stdout
        jar = self.stage(["--phase=emit-target", "--target=jvm", "--entry=entry"], bm).stdout
        return bm, jar

    def test_regression_surface_wired(self):
        for src in (PIPE_SRC, DRV_SRC):
            text = src.read_text(encoding="utf-8")
            for needle in ("checkBmstgHeader", '"-O0"', '"-O1"', '"-O2"',
                           '"--opt-mstg"', "bad .bmstg magic/version"):
                self.assertIn(needle, text, (src.name, needle))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])

    def test_positive_opt_levels_parity_and_dump(self):
        off, _ = self.chain("-O0"); on1, _ = self.chain("-O1"); on2, jar = self.chain("-O2")
        plain = self.stage(["--phase=opt-mstg", "--target=jvm"], self.raw).stdout
        none = self.stage(["--phase=opt-mstg", "--target=jvm", "--opt-mstg=none"], self.raw).stdout
        self.assertEqual(off, self.raw)          # -O0: identity re-freeze
        self.assertEqual(none, off)
        self.assertEqual(on1, on2); self.assertEqual(on1, plain)  # -O1 == -O2 == default
        for lvl in ("-O0", "-O1", "-O2"):        # middle --dump-mstg/--from-mstg stage
            r = run([str(BIN), "--from-mstg", "--dump-mstg", lvl], data=self.raw, timeout=300)
            self.assertEqual(r.returncode, 0, r.stderr[-800:])
            self.assertTrue(r.stderr.startswith(b"(mstg"), r.stderr[:60])
            self.assertEqual(r.stdout[:8], b"BMSTG\x03\x00\x00")
        path = self.tmp / "prog.jar"; path.write_bytes(jar)
        java = shutil.which("java"); self.assertIsNotNone(java)
        r = run([java, "-jar", str(path)], timeout=120)
        self.assertEqual((r.returncode, r.stdout), (0, b"42\n"), r.stderr[-800:])

    def test_positive_llvm_driver_pipe_levels(self):
        bcs = set(); opt_bm = self.chain("-O2")[0]  # LLVM lowering needs the optimized form
        for lvl in ("-O0", "-O1", "-O2"):
            r = run([str(DBIN), "--from-mstg", "-", lvl, "-o", "-"], data=opt_bm, timeout=600)
            self.assertEqual(r.returncode, 0, (lvl, r.stderr.decode(errors="ignore")[-1200:]))
            self.assertEqual(r.stdout[:4], b"BC\xc0\xde"); bcs.add(r.stdout)
        self.assertEqual(len(bcs), 1)  # lowering unchanged by accepted -O spelling

    def test_negative_header_and_opt_fail_closed(self):
        bad_ver = self.raw[:5] + b"\x02\x00\x00" + self.raw[8:]
        for data in (bad_ver, b"BMSTG\x03\x00", b""):
            self.refused(BIN, ["--phase=opt-mstg", "--target=jvm"], data)
            self.refused(BIN, ["--from-mstg"], data)
            self.refused(DBIN, ["--from-mstg", "-", "-o", "-"], data)
        for lvl in ("-O3", "-Ox"):
            self.refused(BIN, ["--phase=opt-mstg", "--target=jvm", lvl], self.raw)
            self.refused(BIN, ["--from-mstg", lvl], self.raw)
            self.refused(DBIN, ["--from-mstg", "-", lvl, "-o", "-"], self.raw)


if __name__ == "__main__":
    unittest.main()
