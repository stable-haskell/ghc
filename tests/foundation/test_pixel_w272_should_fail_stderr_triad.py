# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w272-s4a): should_fail STDERR_DIFF driver lane.

Regression: GHC-valid boolean/value spellings the pinned frontend
accepts were driver-refused with the unrecognised-flag banner (or,
for ``-d``-led value flags, leaked their value as a bogus source
operand behind the ~50-line usage dump): ``-keep-hi-files``,
``-no-link``, ``-shared``, ``-user/-no-global/-clear-package-db``,
``-hide-all-plugin-packages``, ``-trust-all-packages``,
``-ticky``/``-eventlog``/``-pie``/``-rdynamic``, separate/joined
``-pgmc``, ``-F``/``-n``/``-H``, and the package/module value flags
(``-package-name``, ``-hidden-module``, ``-dep-suffix``, ...).
``Main`` also answered single-dash unknowns with its own usage
banner (exit 2) instead of GHC's banner (exit 1).

Positive (+): the always-lane diagnostic flags
(``-fshow-warning-groups``, ``-fno-diagnostics-show-caret``,
``-Werror``/``-Werror=compat``) and the spellings above forward to
the frontend (here: fail closed at install discovery, exit 1,
single line, no usage dump, source operand intact).

Negative (-): genuinely unknown and near-miss flags keep GHC's
exact banner (exit 1, blank line before Usage) in both drivers.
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
       "public class Probe272{static String run(String[]a,boolean m){"
       "var o=new ByteArrayOutputStream();var old=System.err;"
       "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
       "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
       "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
       ".replace(\"\\n\",\"\\\\n\");}"
       "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
       "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")


class W272ShouldFailStderrTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        from _jvm_test_cache import cached_javac
        cls.tmp = Path(tempfile.mkdtemp(prefix="w272-sf-"))
        (cls.tmp / "T.hs").write_text("module T where\nx = 1\n")
        probe = cls.tmp / "Probe272.java"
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
            ["java", "-cp", self.cp, "Probe272", mode,
             "-c", *args, "T.hs"] if mode == "S" else
            ["java", "-cp", self.cp, "Probe272", mode, *args],
            capture_output=True, text=True, timeout=120,
            cwd=str(self.tmp), env=self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        rc, _, err = proc.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")

    def assert_forwarded(self, *args: str) -> None:
        rc, err = self.run_probe("S", *args)
        self.assertEqual(rc, 1, err)
        self.assertNotIn("unrecognised flag", err, err)
        self.assertNotIn("usage:", err, err)
        self.assertNotIn("need one existing .hs file", err, err)

    # -- regression ------------------------------------------------------
    def test_regression_ghc_valid_bools_forward(self) -> None:
        for flag in ("-keep-hi-files", "-no-link", "-shared",
                     "-staticlib", "-split-sections", "-user-package-db",
                     "-no-global-package-db", "-clear-package-db",
                     "-hide-all-plugin-packages", "-trust-all-packages",
                     "-ticky", "-eventlog", "-rdynamic",
                     "-syslib", "-no-user-package-conf", "-dep-makefile"):
            with self.subTest(flag=flag):
                self.assert_forwarded(flag)

    def test_regression_ghc_valid_values_keep_source(self) -> None:
        for argv in (("-dep-suffix", ".hi"), ("-package-name", "foo"),
                     ("-this-package-name", "foo"),
                     ("-package-conf", "pkg.conf"),
                     ("-plugin-package", "foo"), ("-base-unit-id", "foo"),
                     ("-hidden-module", "Foo"), ("-exclude-module", "Foo"),
                     ("-reexported-module", "Foo"),
                     ("-this-component-id", "abc"),
                     ("-pgmc", "gcc"), ("-pgmlc", "ld"),
                     ("-F", "filter"), ("-n", "5"), ("-H", "100m"),
                     ("-H100m",)):
            with self.subTest(argv=argv):
                self.assert_forwarded(*argv)

    # -- positive (+) ----------------------------------------------------
    def test_positive_always_lane_diagnostic_flags_forward(self) -> None:
        self.assert_forwarded(
            "-fshow-warning-groups", "-fno-diagnostics-show-caret",
            "-fdiagnostics-color=never", "-fprint-error-index-links=never",
            "-Werror", "-Werror=compat", "-dno-debug-output",
            "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts")

    # -- negative (-) ----------------------------------------------------
    def test_negative_unknown_and_near_miss_banner_exact(self) -> None:
        # -pie/-pgmcgcc stay bannered: the profiling gate owns -p*
        # tokens downstream and would misread them (see SourceDriver).
        for flag in ("-Zfrobnicate", "-keep-hi-filez", "-pie", "-pgmcgcc"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("S", flag)
                self.assertEqual(rc, 1)
                self.assertEqual(
                    err, f"ghc: unrecognised flag: {flag}\n\n" + TRAILER)

    def test_negative_main_single_dash_banner_exact(self) -> None:
        for flag in ("-Werror", "-fshow-warning-groups", "--frobnicate"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag)
                self.assertEqual(rc, 1)
                self.assertEqual(
                    err, f"ghc: unrecognised flag: {flag}\n\n" + TRAILER)
                self.assertNotIn("usage: ghcjvm", err)


if __name__ == "__main__":
    unittest.main()
