#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Goal 0037 w269-05 unified-CLI multi-target triad (INV-QUAL-007).
Regression: exe:ghc only printed registry rows for --target and refused
--dump-bmstg/--from-mstg/--to-target; no in-process multi-target compile
lived in the single stage1/stage2 ghc binary (INV-COMP-007).
Positive (+): --target={jvm,clr,llvm-bc,wasmgc,all,-o,-} over a real
.bmstg/.mstg fixture emits verified artifacts byte-identical to the
--dump-bmstg - | --from-mstg - --to-target=T pipe; legacy probes and
--daemon ping still answer.
Negative (-): bogus/empty targets, missing/truncated/flipped inputs,
--to-target=all, ambiguous dump+target, -o/--out-dir conflicts and
multi-target -o all fail closed with empty stdout.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
BUILD = ROOT / ".build/w269-05"
BIN = ROOT / ".build/goal0037/stage1/ghc"
PINNED = Path("/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14/bin/ghc")
GEN_HS = r'''
module Main (main) where
import qualified Data.ByteString as BS
import MstgAst
import MstgCodec (freezeBinary, freezeText)
entryB :: MstgBinder; entryB = MstgBinder (MstgIdent (Just "probe") (Just "Main") "v" "entry" Nothing Nothing) [MstgRep "int"] (Just False)
bind1 :: MstgBind; bind1 = MstgBind entryB (MClosure "updatable" "dont-care" [] [] (MLit (NumberLit "int" "42")) (Just [MstgRep "int"]) Nothing)
mod1 :: MstgModule; mod1 = MstgModule "probe" "Main" "jvm25" "3.0" [] [] [] [] [] [MBindGroup False [bind1]]
main :: IO (); main = BS.writeFile "probe.bmstg" (freezeBinary mod1) >> BS.writeFile "probe.mstg" (freezeText mod1)
'''
OWNED = [ROOT / n for n in ("native-hs/ghcd/GhcdMain.hs", "native-hs/ghcd/ghcd.cabal",
         "native-hs/mstg/StgMultiTargetPipeline.hs", "native-hs/mstg/UnifiedMstgPhasePipe.hs",
         "cabal.project.stage1", "mk/goal0037-stage12.mk")]
MAGIC = {"jvm": b"PK\x03\x04", "clr": b"MZ", "llvm-bc": b"BC\xc0\xde", "wasmgc": b"\x00asm"}
def run(cmd, timeout=1200, inp=None):
    return subprocess.run(cmd, capture_output=True, timeout=timeout, input=inp)
def ghc_bin():
    return str(PINNED) if PINNED.is_file() else shutil.which("ghc")
def build_unified():
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in OWNED):
        return
    r = run(["make", "-f", "mk/goal0037-stage12.mk", "stage1"], timeout=3600)
    assert r.returncode == 0 and BIN.is_file(), (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
def build_fixture(work):
    src = BUILD / "Gen.hs"; BUILD.mkdir(parents=True, exist_ok=True); src.write_text(GEN_HS)
    gen = BUILD / "gen"
    if not (gen.is_file() and gen.stat().st_mtime >= src.stat().st_mtime):
        dirs = [ROOT / "native-hs" / d for d in ("mstg", "jstg")]
        pkgs = [x for p in ("base", "bytestring", "containers") for x in ("-package", p)]
        r = run([ghc_bin(), "--make", "-O1", "-Wall", "-Werror", "-hide-all-packages", *pkgs,
                 *[f"-i{d}" for d in dirs], "-main-is", "Main", str(src),
                 "-outputdir", str(BUILD / "obj"), "-o", str(gen)], timeout=1800)
        assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
    r = subprocess.run([str(gen)], cwd=work, capture_output=True, timeout=300)
    assert r.returncode == 0, r.stderr[-2000:]
    return work / "probe.bmstg", work / "probe.mstg"
class UnifiedCliMultiTargetTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        assert ghc_bin(), "pinned GHC 9.14 not found"
        build_unified()
        cls.tmp = Path(tempfile.mkdtemp(prefix="w269-05-"))
        cls.bm, cls.mstg = build_fixture(cls.tmp)
        cls.bmb = cls.bm.read_bytes()
    def ghc(self, *a, inp=None):
        return run([str(BIN), *a], timeout=900, inp=inp)
    def ok(self, *a, inp=None):
        r = self.ghc(*a, inp=inp)
        self.assertEqual(r.returncode, 0, (a, r.stderr[-2000:]))
        return r
    def refused(self, *a, inp=None):
        r = self.ghc(*a, inp=inp)
        self.assertNotEqual(r.returncode, 0, a)
        self.assertEqual(r.stdout, b"", a)
    def test_positive_target_all_pipe_and_stdout_parity(self):
        dump = self.ok("--dump-bmstg", "-", str(self.mstg)).stdout
        self.assertTrue(dump.startswith(b"BMSTG\x03\x00\x00"))
        dump_text = self.ok("--dump-mstg", "-", str(self.mstg)).stdout
        self.assertFalse(dump_text.startswith(b"BMSTG"))
        self.assertEqual(dump_text, self.ok("--dump-mstg", "-", str(self.bm)).stdout)
        self.assertEqual(self.ok("--from-mstg", "-", "--to-target=jvm", inp=dump_text).stdout,
                         self.ok("--target=jvm", str(self.bm)).stdout)
        self.assertEqual(self.ok("--target=jvm", "-o", "-", str(self.bm)).stdout,
                         self.ok("--target=jvm", str(self.bm)).stdout)
        for tgt, magic in MAGIC.items():
            direct = self.ok(f"--target={tgt}", str(self.bm)).stdout
            self.assertTrue(direct.startswith(magic), tgt)
            piped = self.ok("--from-mstg", "-", f"--to-target={tgt}", inp=dump).stdout
            self.assertEqual(piped, direct, tgt)
            via_stdin = self.ok(f"--target={tgt}", "-", inp=self.bmb).stdout
            self.assertEqual(via_stdin, direct, tgt)
            outf = self.tmp / f"out-{tgt}.bin"
            self.ok(f"--target={tgt}", "-o", str(outf), str(self.bm))
            self.assertEqual(outf.read_bytes(), direct, tgt)
        alldir = self.tmp / "all"; alldir.mkdir(exist_ok=True)
        self.ok("--target=all", "--out-dir", str(alldir), str(self.bm))
        expect = {"entry.jar": MAGIC["jvm"], "entry.dll": MAGIC["clr"], "entry.bc": MAGIC["llvm-bc"],
                  "entry.macho": b"\xcf\xfa\xed\xfe", "entry.arm64.elf": b"\x7fELF",
                  "entry.x86_64.elf": b"\x7fELF", "entry.x86_64.exe": b"MZ"}
        for name, magic in expect.items():
            data = (alldir / name).read_bytes()
            self.assertTrue(data.startswith(magic), name)
        self.assertEqual((alldir / "entry.jar").read_bytes(),
                         self.ok("--target=jvm", str(self.bm)).stdout)
    def test_regression_legacy_probes_and_daemon_intact(self):
        self.assertIn(b"jvm", self.ok("--backend", "jvm").stdout)
        self.assertIn(b"jvm", self.ok("--target=jvm").stdout)
        self.assertIn(b"wasmgc", self.ok("--target=all").stdout)
        self.assertIn(b"--dump-bmstg", self.ok("--info").stdout)
        self.assertIn(b"ghc", self.ok("--version").stdout)
        self.assertIn(b"pong", self.ok("--daemon", inp=b"ping\nquit\n").stdout)
        for f, needles in ((ROOT / "native-hs/ghcd/GhcdMain.hs",
                            ("compileModulesToTargets", "parseStagePipeArgs", "dumpBmstgStdout", "parsePipeTarget")),
                           (ROOT / "native-hs/ghcd/ghcd.cabal", ("StgMultiTargetPipeline", "UnifiedMstgPhasePipe", "directory"))):
            src = f.read_text(encoding="utf-8")
            for n in needles:
                self.assertIn(n, src, f.name)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_negative_fail_closed(self):
        bad = self.tmp / "bad.bmstg"; bad.write_bytes(b"XXXX" + self.bmb[4:])
        trunc = self.tmp / "trunc.bmstg"; trunc.write_bytes(self.bmb[:-3])
        self.refused("--target=bogus", str(self.bm))
        self.refused("--target=", str(self.bm))
        self.refused("--target=jvm", str(self.tmp / "missing.bmstg"))
        self.refused("--target=jvm", str(bad))
        self.refused("--target=jvm", str(trunc))
        self.refused("--from-mstg", "-", "--to-target=all", inp=self.bmb)
        self.refused("--from-mstg", "-", "--to-target=", inp=self.bmb)
        self.refused("--from-mstg", "-", "--to-target=jvm", inp=b"")
        self.refused("--dump-bmstg", "-")
        self.refused("--dump-bmstg", "-", "--to-target=jvm", str(self.mstg))
        self.refused("--target=all", "-o", str(self.tmp / "x.out"), str(self.bm))
        self.refused("--target=jvm", "--out-dir", str(self.tmp / "d"), "-o", str(self.tmp / "y"), str(self.bm))
        self.refused("--backend", "bogus")
        self.refused("--backend", "jvm", "--target=jvm", str(self.bm))
        self.refused("--target=jvm", "-o", str(self.tmp), str(self.bm))
        self.refused("--target=jvm", "--out-dir", str(self.bm), str(self.bm))
if __name__ == "__main__":
    unittest.main()
