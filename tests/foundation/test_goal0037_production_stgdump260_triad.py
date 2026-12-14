#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 stgdump260: -ddump-stg-final is the pinned frontend's dump.

Regression: both compile doors intercepted -ddump-stg-final and
synthesised it as MSTG (fake STG FINAL header + freezeText), so the
upstream T24124 golden (Final STG from doCodeGen) could never match;
the stage door also hid a STG->MSTG alias in normaliseIrPipeArgs.
Positive (+): the exact pinned core-to-stg T24124.hs (via GHC_SRC,
else the pinned raw-src store path; never a copied golden) with
-O -ddump-stg-final -dno-typeable-binds -dsuppress-uniques yields
the exact pinned T24124.stderr block once on stderr; repeated
spellings dump once per module on every door; -ddump-to-file lands
in a .dump-stg-final file; standalone stays dump-only; --dump-bmstg -
--entry testFun (stage doors have no default entry) keeps stdout
binary-clean (BMSTG magic) while Final STG rides stderr, the captured
stdout replaying through --from-bmstg - as a library. A closed
entry also replays through --to-target=jvm to a jar. The multi-root Main fixture carries a real
typed main beside its typed entry (pinned frontend: GHC-67120).
Negative (-): =-forms (also combined with --dump-bmstg -),
near-miss spellings, serialized standalone inputs, --to-target on
the standalone door, and missing imports refuse fail-closed.
"""
from __future__ import annotations
import glob, os, subprocess, sys, tempfile, unittest
from pathlib import Path
sys.path.insert(0, str(Path(__file__).resolve().parent))
from _jvm_test_cache import find_banned_git_log_s
import test_goal0037_w280_unified_cli_hi_dump_triad as _w280
ROOT = Path(__file__).resolve().parents[2]
MAIN = ROOT / "native-hs/ghcd/GhcdMain.hs"; MK = ROOT / "mk/goal0037-stage12.mk"
DAEMON = ROOT / "native-hs/ghcd/GHC/Driver/Daemon.hs"

def pinned_t24124() -> tuple[str, str]:
    roots = [Path(os.environ["GHC_SRC"])] if os.environ.get("GHC_SRC") else []
    roots += [Path(p) for p in sorted(glob.glob("/nix/store/*ghc-9.14.1-raw-src"))]
    for root in roots:
        hs = root / "testsuite/tests/core-to-stg/T24124.hs"; err = root / "testsuite/tests/core-to-stg/T24124.stderr"
        if hs.is_file() and err.is_file(): return hs.read_text(encoding="utf-8"), err.read_text(encoding="utf-8").strip()
    raise unittest.SkipTest("pinned T24124 fixtures not found (set GHC_SRC)")

class ProductionStgDump260Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.src, cls.golden = pinned_t24124()
        _w280.build(); cls.bin = _w280.BIN
        cls.tmp = Path(tempfile.mkdtemp(prefix="stgdump260-"))
        (cls.tmp / "poison").mkdir()
        (cls.tmp / "T24124.hs").write_text(cls.src, encoding="utf-8")
        (cls.tmp / "LibA.hs").write_text("module LibA where\nbaseVal :: Int\nbaseVal = 40\n", encoding="utf-8")
        (cls.tmp / "LibB.hs").write_text("module LibB where\nimport LibA\nmidVal :: Int\nmidVal = LibA.baseVal + 2\n", encoding="utf-8")
        (cls.tmp / "Main.hs").write_text("module Main where\nimport LibB\nentry :: Int\nentry = LibB.midVal\nmain :: IO ()\nmain = putStrLn (show entry)\n", encoding="utf-8")

    def go(self, args, inp=None):
        e = dict(os.environ); e["PATH"] = str(self.tmp / "poison")
        return subprocess.run([str(self.bin), *args], input=inp, capture_output=True, timeout=300, cwd=str(self.tmp), env=e)

    def ok(self, args, inp=None):
        p = self.go(args, inp); self.assertEqual(p.returncode, 0, (args, p.stderr[-2000:])); return p

    def refused(self, args, out=None, inp=None) -> None:
        if out and (self.tmp / out).exists(): (self.tmp / out).unlink()
        p = self.go(args, inp)
        self.assertNotEqual(p.returncode, 0, args); self.assertEqual(p.stdout, b"", args)
        if out: self.assertFalse((self.tmp / out).exists(), args)

    def test_regression_wired(self) -> None:
        text = MAIN.read_text(encoding="utf-8")
        for needle in ("withStgFinalFrontendFlag", "extractStgFinalFlags", "emitDumpMstg"):
            self.assertIn(needle, text, needle)
        self.assertIn('"-ddump-stg-final"', text); self.assertNotIn("ccDumpStgFinal", text)
        self.assertNotIn("STG FINAL", text); self.assertNotIn("emitDumpStgMstg", text)
        daemon = DAEMON.read_text(encoding="utf-8")
        self.assertNotIn('x == "-ddump-stg-final" || x == "--ddump-stg-final" = "-ddump-mstg"', daemon)
        self.assertNotIn("STG FINAL", daemon); self.assertIn("normaliseIrPipeArgs", daemon)
        self.assertIn("G37_INSTALLED_GHC", Path(_w280.__file__).read_text(encoding="utf-8"))
        self.assertIn("Final STG:", MK.read_text(encoding="utf-8"))
        self.assertEqual(find_banned_git_log_s([Path(__file__)]), [])
        self.assertLessEqual(len(Path(__file__).read_text(encoding="utf-8").splitlines()), 150)

    def test_regression_t24124_exact_golden(self) -> None:
        p = self.ok(["--make", "-c", "-O", "-ddump-stg-final", "-dno-typeable-binds",
                     "-dsuppress-uniques", "--target=jvm", "-odir", "od24", "T24124.hs"])
        self.assertEqual(p.stdout, b""); self.assertEqual(p.stderr.count(b"Final STG:"), 1); self.assertNotIn(b"STG FINAL", p.stderr)
        self.assertIn(self.golden.encode(), p.stderr)
        self.assertTrue((self.tmp / "od24/T24124.jar").exists())

    def test_plus_doors_dump_to_file_and_standalone(self) -> None:
        # --target door: double-dash spelling + repeat still dump once/module.
        p = self.ok(["--target=jvm", "--ddump-stg-final", "-ddump-stg-final", "-o", "d.jar",
                     "Main.hs", "LibB.hs", "LibA.hs"])
        self.assertEqual(p.stdout, b""); self.assertEqual(p.stderr.count(b"Final STG:"), 3); self.assertTrue((self.tmp / "d.jar").read_bytes().startswith(b"PK"))
        # -ddump-to-file: dump leaves stderr for the .dump-stg-final file.
        p = self.ok(["--make", "-c", "-ddump-stg-final", "-ddump-to-file", "--target=jvm",
                     "-odir", "odf", "LibB.hs"])
        self.assertNotIn(b"Final STG:", p.stderr)
        files = [f for f in self.tmp.rglob("*.dump-stg-final") if f.read_bytes()]; self.assertTrue(files, list(self.tmp.rglob("*")))
        self.assertTrue(any(b"Final STG:" in f.read_bytes() and b"midVal" in f.read_bytes() for f in files))
        # Standalone door forwards sibling frontend flags, dump-only.
        p = self.ok(["-ddump-stg-final", "-O", "-dno-typeable-binds", "-dsuppress-uniques", "T24124.hs"])
        self.assertEqual(p.stdout, b""); self.assertEqual(p.stderr.count(b"Final STG:"), 1)
        self.assertIn(self.golden.encode(), p.stderr)

    def test_plus_bmstg_binary_stdout_and_replay(self) -> None:
        # Stage door: --dump-bmstg - rides stdout binary-clean while the
        # repeated -ddump-stg-final forwards (deduped) to the pinned
        # frontend; sibling ppr flags follow pinned ppr exactly.
        p = self.ok(["--dump-bmstg", "-", "--entry", "testFun", "-ddump-stg-final", "--ddump-stg-final",
                     "-O", "-dno-typeable-binds", "-dsuppress-uniques", "T24124.hs"])
        self.assertTrue(p.stdout.startswith(b"BMSTG"), p.stdout[:16])
        self.assertEqual(p.stderr.count(b"Final STG:"), 1); self.assertNotIn(b"STG FINAL", p.stderr)
        self.assertIn(self.golden.encode(), p.stderr)
        # Replay: the captured stdout is parseable by the next stage.
        # testFun takes arguments. Re-enter it as a library, then check
        # the JVM executable route with a real zero-argument entry.
        lib = self.ok(["--from-bmstg", "-", "--entry", "testFun", "--dump-mstg", "-"], inp=p.stdout)
        self.assertTrue(lib.stdout.startswith(b"(mstg"), lib.stdout[:16])
        self.assertIn(b"testFun", lib.stdout)
        (self.tmp / "Closed.hs").write_text("module Closed where\nentry :: Int\nentry = 42\n")
        closed = self.ok(["--dump-bmstg", "-", "-ddump-stg-final", "Closed.hs"])
        self.assertTrue(closed.stdout.startswith(b"BMSTG"))
        self.assertEqual(closed.stderr.count(b"Final STG:"), 1)
        r = self.ok(["--from-bmstg", "-", "--to-target=jvm"], inp=closed.stdout)
        self.assertTrue(r.stdout.startswith(b"PK"), r.stdout[:16])
        # Standalone repeated spellings still dump once per module.
        q = self.ok(["-ddump-stg-final", "--ddump-stg-final", "-ddump-stg-final", "LibA.hs"])
        self.assertEqual(q.stdout, b""); self.assertEqual(q.stderr.count(b"Final STG:"), 1)

    def test_negative_fail_closed(self) -> None:
        self.refused(["--make", "-ddump-stg-final=x", "--target=jvm", "-o", "neg.jar", "LibB.hs"], out="neg.jar")
        self.refused(["--make", "-ddump-stg-finalx", "--target=jvm", "-o", "neg.jar", "LibB.hs"], out="neg.jar")
        self.refused(["-ddump-stg-final", "-ddump-stg-final=x", "LibA.hs"])
        self.refused(["--dump-bmstg", "-", "-ddump-stg-final=x", "LibA.hs"])
        self.refused(["-ddump-stg-final", "--to-target=jvm", "LibA.hs"])
        bmstg = self.ok(["--dump-bmstg", "-", "--entry", "baseVal", "LibA.hs"]).stdout; self.assertTrue(bmstg); (self.tmp / "LibA.bmstg").write_bytes(bmstg)
        self.refused(["-ddump-stg-final", "LibA.bmstg"])
        (self.tmp / "NoImp.hs").write_text("module NoImp where\nimport NoSuchModuleXYZ\nentry = 1\n", encoding="utf-8")
        self.refused(["--make", "-v0", "-ddump-stg-final", "--target=jvm", "-o", "neg.jar", "NoImp.hs"], out="neg.jar")

if __name__ == "__main__":
    unittest.main()
