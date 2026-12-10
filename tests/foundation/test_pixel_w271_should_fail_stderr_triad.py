# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w271-s4b): should_fail STDERR_DIFF driver lane.

Regression: driver-owned refusals polluted stderr for GHC-valid
spellings in should_fail goldens (exit 2 + ~40-line usage dump, or
exit 1 ``unrecognised flag`` for flags GHC 9.14 accepts):
``-no-keep-o-files``/``-keep-o-files``, ``-single-threaded``,
``-hisuf`` (separate and joined), and joined ``-optlcfoo`` /
``-optcfoo`` (the driver ate the source operand as the flag value).
The unknown-flag banner also lacked GHC's blank line before Usage.

Positive (+): those spellings forward to the frontend (here: fail
closed at install discovery, exit 1, single line, no usage dump);
the separate ``-optc -O2`` form still consumes its value.

Negative (-): genuinely unknown flags refuse exit 1 with GHC's
exact banner (blank line before Usage); malformed ``-Ofoo`` keeps
GHC's no-blank-line banner; ``Main`` mirrors the unknown banner.
"""
from __future__ import annotations
import os
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
SRC = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
       "public class Probe271b{static String run(String[]a,boolean m){"
       "var o=new ByteArrayOutputStream();var old=System.err;"
       "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
       "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
       "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
       ".replace(\"\\n\",\"\\\\n\");}"
       "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
       "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")


class W271ShouldFailStderrTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        from _jvm_test_cache import cached_javac
        cls.tmp = Path(tempfile.mkdtemp(prefix="w271-sf-"))
        (cls.tmp / "T.hs").write_text("module T where\nx = 1\n")
        probe = cls.tmp / "Probe271b.java"
        probe.write_text(SRC)
        cls.cls = cached_javac(
            [probe], [ROOT / ".build/jvm/compiler",
                      ROOT / ".build/jvm/rts",
                      ROOT / ".build/jvm/validator"])
        cls.env = {k: v for k, v in os.environ.items()
                   if k != "GHC_JVM_HOME"}
        cls.cp = ":".join([str(cls.tmp), str(cls.cls)] +
                          [str(ROOT / ".build/jvm" / d) for d in
                           ("compiler", "rts", "validator")])

    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        proc = subprocess.run(
            ["java", "-cp", self.cp, "Probe271b", mode,
             "-c", *args, "T.hs"] if mode == "S" else
            ["java", "-cp", self.cp, "Probe271b", mode, *args],
            capture_output=True, text=True, timeout=120,
            cwd=str(self.tmp), env=self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        rc, _, err = proc.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")

    def assert_forwarded(self, *args: str) -> None:
        rc, err = self.run_probe("S", *args)
        self.assertNotIn("usage:", err, err)
        self.assertNotIn("unrecognised flag", err, err)
        self.assertNotIn("need one existing .hs file", err, err)

    # -- regression ------------------------------------------------------
    def test_regression_opt_joined_keeps_source(self) -> None:
        for flag in ("-optlcfoo", "-optcfoo", "-optP-Qunused-arguments"):
            with self.subTest(flag=flag):
                self.assert_forwarded(flag)

    def test_regression_ghc_valid_bools_and_hisuf_forward(self) -> None:
        for argv in (("-no-keep-o-files",), ("-keep-o-files",),
                     ("-single-threaded",), ("-hisuf", "hs"),
                     ("-hisufhs",), ("-hiesuf", "hs")):
            with self.subTest(argv=argv):
                self.assert_forwarded(*argv)

    # -- positive (+) ----------------------------------------------------
    def test_positive_separate_opt_and_warning_lane(self) -> None:
        self.assert_forwarded("-optc", "-O2")
        self.assert_forwarded("-keep-o-files", "-dynamic", "-Werror")

    # -- negative (-) ----------------------------------------------------
    def test_negative_unknown_flag_banner_exact(self) -> None:
        rc, err = self.run_probe("S", "-Zfrobnicate")
        self.assertEqual(rc, 1)
        self.assertEqual(err, "ghc: unrecognised flag: -Zfrobnicate\n\n"
                         + TRAILER)

    def test_negative_malformed_opt_banner_exact(self) -> None:
        rc, err = self.run_probe("S", "-Ofoo")
        self.assertEqual(rc, 1)
        self.assertEqual(err, "ghc: on the commandline: malformed integer "
                         "argument in -Ofoo\n" + TRAILER)

    def test_negative_main_unknown_flag_banner_exact(self) -> None:
        rc, err = self.run_probe("M", "--frobnicate")
        self.assertEqual(rc, 1)
        self.assertEqual(err, "ghc: unrecognised flag: --frobnicate\n\n"
                         + TRAILER)


if __name__ == "__main__":
    unittest.main()
