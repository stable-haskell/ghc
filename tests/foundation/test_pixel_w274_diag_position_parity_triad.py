#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, 2026 zw3rk pte. ltd.
"""INV-QUAL-007 triad (w274-s4e): joined diagnostic flag tokens.

Regression: ContextStack1 (``-freduction-depth=10``), Completesig03 and
valid_hole_fits (``-fdefer-type-errors -fno-max-valid-hole-fits``) still
diffed on source-span (caret block) and warning-group (``(in -Wdefault)``)
rendering: the harness diagnostic pair ``-fshow-warning-groups`` +
``-fno-diagnostics-show-caret`` arrives as ONE whitespace-joined argv
token, which SourceDriver rode whole to the frontend (stock GHC banners
it unrecognised) or worse: ``-px <pair>`` bannered by the -p gate and
``-vfoo <pair>`` named the whole token in the malformed banner.
Whitespace-joined dash tokens whose every part is dash-led now expand
to separate frontend tokens before parsing, exactly as the testsuite
harness splits its way flags.
Positive (+): joined pair / joined row flags forward to the pipeline;
stock GHC 9.14 byte-shape per row (caret suppressed, ``(in -Wdefault)``
group shown, reduction-depth span header) with the split pair.
Negative (-): joined unknown/malformed tokens keep GHC's exact banner
naming only the bad part; a joined token with a non-dash part and a
spaced source spelling are never split; Main banners joined tokens
whole, byte-identical to stock.
"""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
PAIR = "-fshow-warning-groups -fno-diagnostics-show-caret"
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "public class Probe{public static void main(String[]a){"
         "boolean m=a[0].equals(\"M\");String[]x=java.util.Arrays.copyOfRange(a,1,a.length);"
         "var o=new ByteArrayOutputStream();var old=System.err;"
         "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));int rc;"
         "try{rc=m?Main.run(x):SourceDriver.run(x);}finally{System.setErr(old);}"
         "System.out.println(rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
         ".replace(\"\\n\",\"\\\\n\"));}}")
CTX = ("{-# LANGUAGE UndecidableInstances, FlexibleInstances, FlexibleContexts #-}\n"
       "\nmodule ContextStack1 where\n\nclass Cls a where meth :: a\n"
       "\ninstance Cls [a] => Cls a\n\nt :: ()\nt = meth\n")
HOLE = ("module Foo where\nimport Prelude hiding (putStrLn)\n"
        "ps :: String -> IO ()\nps = putStrLn\n")


def _ghc():
    for n in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        f = shutil.which(n)
        if f and subprocess.run([f, "--numeric-version"], capture_output=True,
                                text=True, timeout=60).stdout.strip().startswith("9.14"):
            return f
    return None


class W274DiagPositionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        from _jvm_test_cache import cached_javac
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s4e-"))
        (cls.tmp / "T.hs").write_text("module T where\nx = 1\n")
        (cls.tmp / "my file.hs").write_text("module T where\nx = 1\n")
        p = cls.tmp / "Probe.java"; p.write_text(PROBE)
        src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
        built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
        cls.cls = cached_javac([p, src / "SourceDriver.java", src / "Main.java"],
                               classpath=built, timeout_s=600)
        cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}

    def probe(self, mode: str, *args: str) -> tuple[int, str]:
        argv = (["java", "-cp", self.cp, "Probe", mode, "-c", *args, "T.hs"]
                if mode == "S" else ["java", "-cp", self.cp, "Probe", mode, *args])
        r = subprocess.run(argv, capture_output=True, text=True, timeout=180,
                           cwd=str(self.tmp), env=self.env)
        self.assertEqual(r.returncode, 0, r.stderr[-2000:])
        rc, _, err = r.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")

    def test_regression_joined_tokens_expand(self) -> None:
        for tok in (PAIR, "-px " + PAIR, "-fdefer-type-errors -fno-max-valid-hole-fits",
                    "-freduction-depth=10 " + PAIR, PAIR.replace(" ", "\t")):
            with self.subTest(tok=tok):
                rc, err = self.probe("S", tok)
                self.assertEqual(rc, 1, err)
                self.assertIn("resource discovery", err, err)
                self.assertNotIn("unrecognised flag", err, err)

    @unittest.skipUnless(_ghc() is not None, "no genuine GHC 9.14 oracle bound")
    def test_positive_native_row_shapes(self) -> None:
        ghc = _ghc(); pair = PAIR.split()
        with tempfile.TemporaryDirectory() as d:
            Path(d, "ContextStack1.hs").write_text(CTX)
            r = subprocess.run([ghc, "-c", "ContextStack1.hs", "-freduction-depth=10",
                                *pair, "-v0", "-outputdir", d + "/o"],
                               capture_output=True, text=True, timeout=120, cwd=d)
            self.assertEqual(r.returncode, 1, r.stderr)
            self.assertTrue(r.stderr.startswith("ContextStack1.hs:10:5: error:"), r.stderr)
            self.assertIn("size = 11", r.stderr)
            self.assertNotIn("\n10 |", r.stderr)  # caret/source-span suppressed
        with tempfile.TemporaryDirectory() as d:
            Path(d, "Foo.hs").write_text(HOLE)
            r = subprocess.run([ghc, "-c", "Foo.hs", "-fdefer-type-errors",
                                "-fno-max-valid-hole-fits", *pair, "-v0",
                                "-outputdir", d + "/o"],
                               capture_output=True, text=True, timeout=120, cwd=d)
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertIn("[-Wdeferred-out-of-scope-variables (in -Wdefault)]", r.stderr)
            self.assertNotIn("\n4 |", r.stderr)

    def test_negative_exact_banners_and_no_split(self) -> None:
        rc, err = self.probe("S", "-Zfoo " + PAIR)
        self.assertEqual((rc, err), (1, "ghc: unrecognised flag: -Zfoo\n\n" + TRAILER))
        rc, err = self.probe("S", "-vfoo " + PAIR)
        self.assertEqual((rc, err), (1, "ghc: on the commandline: malformed integer "
                                        "argument in -vfoo\n" + TRAILER))
        rc, err = self.probe("S", "-fshow-warning-groups banana")
        self.assertIn("resource discovery", err, err)  # non-dash part: never split
        r = subprocess.run(["java", "-cp", self.cp, "Probe", "S", "-c", "my file.hs"],
                           capture_output=True, text=True, timeout=180,
                           cwd=str(self.tmp), env=self.env)
        self.assertIn("resource discovery", r.stdout, r.stdout)  # spaced source intact
        rc, err = self.probe("M", PAIR)
        self.assertEqual((rc, err), (1, f"ghc: unrecognised flag: {PAIR}\n\n" + TRAILER))


if __name__ == "__main__":
    unittest.main()
