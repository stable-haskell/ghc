#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w274-s4a): malformed-integer flag banners.

Top STDERR_DIFF cluster (Check01/02, Completesig03, ContextStack1,
valid_hole_fits, WarningCategory2/5): the named rows' own flags ride
(``-trust``/``-distrust``, ``-freduction-depth=10``, ``-Wwarn=x-...``,
``-fdefer-type-errors``), but driver-intercepted malformed-integer
spellings still wore the wrong GHC header. Stock GHC 9.14 reports
``-vx``/``-vfoo``/``-v1x``/``-version`` as ``on the commandline:
malformed integer argument in X`` + Usage trailer directly (no blank
line, exit 1), accepts ``-v=1``/``-v-1``/``-v=-1``, and reports
``-j0`` as ``Syntax: -j[n] where n > 0``. SourceDriver bannered every
bad ``-v`` suffix as ``unrecognised flag`` (blank-line form) and
Main bannered ``-Ofoo``/``-vx``/``-jx``/``-j0`` likewise instead of
the malformed/Syntax banners.

Regression: bad ``-v`` suffixes (SourceDriver) and bad ``-O``/``-v``/
``-j`` suffixes (Main) earn the exact stock malformed banners.
Positive (+): ``-v0``/``-v2``/``-v=1``/``-v-1``/``-v=-1`` forward to
discovery (no banner); SourceDriver's existing ``-Ofoo`` malformed
lane holds; Main keeps the unrecognised banner for valid-int ``-O2``.
Negative (-): unknown flags keep the exact unrecognised banner;
forwarded ``-Werror``/``-freduction-depth=10`` never banner; Main's
lone ``-`` stays a document operand (usage exit 2, no banner).
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
SRC = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
       "public class Probe274{static String run(String[]a,boolean m){"
       "var o=new ByteArrayOutputStream();var old=System.err;"
       "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
       "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
       "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
       ".replace(\"\\n\",\"\\\\n\");}"
       "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
       "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")


class W274StderrCheck01Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        from _jvm_test_cache import cached_javac
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-s4a-"))
        (cls.tmp / "T.hs").write_text("module T where\nx = 1\n")
        probe = cls.tmp / "Probe274.java"; probe.write_text(SRC)
        cls.cls = cached_javac([probe], [ROOT / ".build/jvm/compiler",
                                         ROOT / ".build/jvm/rts",
                                         ROOT / ".build/jvm/validator"])
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        cls.cp = ":".join([str(cls.tmp), str(cls.cls)] +
                          [str(ROOT / ".build/jvm" / d) for d in
                           ("compiler", "rts", "validator")])

    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        argv = (["java", "-cp", self.cp, "Probe274", mode, "-c", *args, "T.hs"]
                if mode == "S" else
                ["java", "-cp", self.cp, "Probe274", mode, *args])
        proc = subprocess.run(argv, capture_output=True, text=True,
                              timeout=120, cwd=str(self.tmp), env=self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        rc, _, err = proc.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")

    @staticmethod
    def malformed(flag: str) -> str:
        return (f"ghc: on the commandline: malformed integer argument "
                f"in {flag}\n" + TRAILER)

    @staticmethod
    def unrecognised(flag: str) -> str:
        return f"ghc: unrecognised flag: {flag}\n\n" + TRAILER

    # -- regression ------------------------------------------------------
    def test_regression_source_driver_bad_v_suffixes(self) -> None:
        for flag in ("-vx", "-vfoo", "-v1x", "-version", "-v=foo", "-v-foo",
                     "-v=", "-v=+1"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("S", flag)
                self.assertEqual((rc, err), (1, self.malformed(flag)))

    def test_regression_main_bad_int_suffixes(self) -> None:
        for flag in ("-Ofoo", "-O1x", "-vx", "-jx", "-j=foo"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag)
                self.assertEqual((rc, err), (1, self.malformed(flag)))
        for flag in ("-j0", "-j-1", "-j00"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag)
                self.assertEqual(
                    (rc, err),
                    (1, "ghc: on the commandline: Syntax: -j[n] where "
                        f"n > 0\n" + TRAILER))

    # -- positive (+) ----------------------------------------------------
    def test_positive_valid_v_spellings_forward(self) -> None:
        for flag in ("-v0", "-v2", "-v=1", "-v-1", "-v=-1", "-v"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("S", flag)
                self.assertEqual(rc, 1, err)
                self.assertIn("GHC_JVM_HOME is not set", err)
                self.assertNotIn("unrecognised flag", err)
                self.assertNotIn("malformed integer", err)
        rc, err = self.run_probe("S", "-Ofoo")
        self.assertEqual((rc, err), (1, self.malformed("-Ofoo")))

    # -- negative (-) ----------------------------------------------------
    def test_negative_unknown_and_forwarded_flags(self) -> None:
        rc, err = self.run_probe("S", "-Zfrobnicate")
        self.assertEqual((rc, err), (1, self.unrecognised("-Zfrobnicate")))
        for flag in ("-Werror", "-freduction-depth=10"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("S", flag)
                self.assertIn("GHC_JVM_HOME is not set", err)
                self.assertNotIn("unrecognised flag", err)
        rc, err = self.run_probe("M", "-O2")
        self.assertEqual((rc, err), (1, self.unrecognised("-O2")))
        rc, err = self.run_probe("M", "--frobnicate")
        self.assertEqual((rc, err), (1, self.unrecognised("--frobnicate")))
        rc, err = self.run_probe("M", "-")
        self.assertEqual(rc, 2, err)
        self.assertNotIn("unrecognised flag", err)
        self.assertNotIn("malformed integer", err)


if __name__ == "__main__":
    unittest.main()
