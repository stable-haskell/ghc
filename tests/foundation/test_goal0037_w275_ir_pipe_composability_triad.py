#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 w275-s5b resumable-IR pipe triad (INV-QUAL-007).
Regression: exe:ghc knew --dump-*/--from-mstg only; --emit-mstg,
--emit-bmstg, --from-bmstg and -ddump-mstg first-token were refused,
so `ghc | ghc | ghc` over .bmstg could not compose via emit doors.
Positive (+): --emit-bmstg/- == --dump-bmstg -, --emit-mstg/- ==
--dump-mstg - == -ddump-mstg, and emit|from-bmstg/--to-target == direct
--target for jvm plus text re-entry via --from-mstg.
Negative (-): empty/garbage/text/truncated/trailing/bad-magic/
bad-version .bmstg on --from-bmstg stdin (and text =FILE) refuse
rc!=0 with empty stdout; empty =operands and ambiguous doors too.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"
DAEMON = ROOT / "native-hs/ghcd/GHC/Driver/Daemon.hs"
CABAL = ROOT / "native-hs/ghcd/ghcd.cabal"
BIN = ROOT / ".build/w275-s5b/bin/ghc"
OBJ = ROOT / ".build/w275-s5b/obj"
FAST = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"
DIRS = ("ghcd", "codegen", "declscc", "mstg", "jstg", "clr", "llvm", "wasmgc")
STRICT = ("-Wall -Werror -Wcompat -Wincomplete-uni-patterns "
          "-Wincomplete-record-updates -Widentities -Wredundant-constraints "
          "-Wmissing-export-lists -Wno-name-shadowing -Wno-identities").split()
# -Wno-identities/-Wno-name-shadowing mirror ghcd.cabal common warnings:
# two imported closure modules outside this slice trip those two warnings.
SRC = "module Hello where\nentry = 40 + 2\n"
MAGIC = b"BMSTG\x03\x00\x00"
def ghc_bin():
    for c in (FAST, shutil.which("ghc") or ""):
        if c and Path(c).is_file(): return c
    raise unittest.SkipTest("no GHC 9.14 available")
def build():
    owned = [MAIN, DAEMON, CABAL]
    if BIN.is_file() and all(BIN.stat().st_mtime >= p.stat().st_mtime for p in owned):
        return
    BIN.parent.mkdir(parents=True, exist_ok=True); OBJ.mkdir(parents=True, exist_ok=True)
    ghc = ghc_bin(); lib = BIN.parent.parent / "lib"
    if not lib.exists():
        lib.symlink_to(subprocess.run([ghc, "--print-libdir"], capture_output=True,
                                      text=True, check=True).stdout.strip())
    pkgs = [x for p in ("base", "bytestring", "containers", "directory",
                        "filepath", "unix", "ghc", "ghc-boot") for x in ("-package", p)]
    cmd = [ghc, "--make", "-O1", *STRICT, "-threaded", "-rtsopts",
           "-hide-all-packages", *pkgs,
           *[f"-i{ROOT / 'native-hs' / d}" for d in DIRS],
           str(MAIN), "-outputdir", str(OBJ), "-o", str(BIN)]
    r = subprocess.run(cmd, capture_output=True, timeout=3600, cwd=str(ROOT))
    assert r.returncode == 0, (r.stdout + r.stderr)[-4000:].decode(errors="ignore")
def run(args, inp=None, cwd=None):
    return subprocess.run([str(BIN), *args], capture_output=True, timeout=300,
                          input=inp, cwd=str(cwd or ROOT))
class IrPipeComposabilityTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        build(); cls.tmp = Path(tempfile.mkdtemp(prefix="w275-s5b-"))
        (cls.tmp / "Hello.hs").write_text(SRC, encoding="utf-8")
    def ok(self, args, inp=None):
        r = run(args, inp=inp, cwd=self.tmp)
        self.assertEqual(r.returncode, 0, (args, r.stderr[-2000:])); return r
    def refused(self, args, inp=None):
        r = run(args, inp=inp, cwd=self.tmp)
        self.assertNotEqual(r.returncode, 0, args); self.assertEqual(r.stdout, b"", args)
        self.assertNotEqual(r.stderr, b"", args); return r
    def test_regression_spellings_wired(self):
        for f, needles in ((MAIN, ("--emit-bmstg", "--emit-mstg", "--from-bmstg",
                                   "normaliseIrPipeArgs", "irPipeStrictBmstg",
                                   "decodeStrictBmstgBytes", "readStrictBmstgStdin",
                                   "Note [W275 --from-bmstg strict stdin]")),
                           (DAEMON, ("normaliseIrPipeArgs", "irPipeStrictBmstg",
                                     "isStagePipeFlag",
                                     "Note [W275 resumable IR pipe spellings]")),
                           (CABAL, ("-Wall", "-Werror", "-Wcompat",
                                    "-Wincomplete-uni-patterns",
                                    "-Wincomplete-record-updates"))):
            src = f.read_text(encoding="utf-8")
            for n in needles: self.assertIn(n, src, f.name)
        self.assertIn(b"--emit-bmstg", self.ok(["--help"]).stdout)
        self.assertIn(b"--from-bmstg", self.ok(["--info"]).stdout)
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
    def test_positive_emit_dump_and_pipe_roundtrip(self):
        bm = self.ok(["--emit-bmstg", "-", "Hello.hs"]).stdout
        self.assertTrue(bm.startswith(MAGIC))
        self.assertEqual(bm, self.ok(["--dump-bmstg", "-", "Hello.hs"]).stdout)
        self.assertEqual(bm, self.ok(["--emit-bmstg=-", "Hello.hs"]).stdout)
        tx = self.ok(["--emit-mstg", "-", "Hello.hs"]).stdout
        self.assertFalse(tx.startswith(b"BMSTG"))
        self.assertEqual(tx, self.ok(["--dump-mstg", "-", "Hello.hs"]).stdout)
        self.assertEqual(tx, self.ok(["-ddump-mstg", "Hello.hs"]).stdout)
        self.assertEqual(tx, self.ok(["-ddump-mstg", "-", "Hello.hs"]).stdout)
        direct = self.ok(["--target=jvm", "Hello.hs"]).stdout
        self.assertTrue(direct.startswith(b"PK\x03\x04"))
        self.assertEqual(self.ok(["--from-bmstg", "-", "--to-target=jvm"], bm).stdout, direct)
        self.assertEqual(self.ok(["--from-bmstg", "--to-target=jvm"], bm).stdout, direct)
        self.assertEqual(self.ok(["--from-mstg", "-", "--to-target=jvm"], bm).stdout, direct)
        self.assertEqual(self.ok(["--from-mstg", "-", "--to-target=jvm"], tx).stdout, direct)
        self.assertEqual(self.ok(["--from-bmstg", "-", "-ddump-mstg"], bm).stdout, tx)
        f = self.tmp / "Hello.bmstg"; f.write_bytes(bm)
        self.assertEqual(self.ok([f"--from-bmstg={f}", "--to-target=jvm"]).stdout, direct)
        self.assertEqual(self.ok(["--target=jvm", "-"], bm).stdout, direct)
    def test_negative_malformed_bmstg_stdin_refused(self):
        bm = self.ok(["--emit-bmstg", "-", "Hello.hs"]).stdout
        tx = self.ok(["--emit-mstg", "-", "Hello.hs"]).stdout
        badver = bytearray(bm); badver[5] = 4
        cases = {"empty": b"", "garbage": b"not a stream\n", "text": tx,
                 "truncated": bm[:-3], "trailing": bm + b"\x00",
                 "bad-magic": b"XXXX" + bm[4:], "bad-version": bytes(badver)}
        for name, data in cases.items():
            with self.subTest(case=name):
                self.refused(["--from-bmstg", "-", "--to-target=jvm"], data)
                self.refused(["--from-mstg", "-", "--to-target=jvm"], data
                             if name != "text" else bm[:-3])
        tf = self.tmp / "Hello.mstg"; tf.write_bytes(tx)
        self.refused([f"--from-bmstg={tf}", "--to-target=jvm"])
        self.refused(["--from-bmstg="], bm)
        self.refused(["--emit-bmstg="], bm)
        self.refused(["--emit-bmstg=x", "Hello.hs"])
        self.refused(["--emit-bmstg", "-", "--to-target=jvm", "Hello.hs"])
        self.refused(["--emit-bmstg", "-"])
        self.refused(["--from-bmstg", "-"], bm)
if __name__ == "__main__":
    unittest.main()
