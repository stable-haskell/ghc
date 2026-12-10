# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w272-s4a + w273-s4a): should_fail STDERR_DIFF lane.

Regression (w272): GHC-valid spellings driver-refused/bannered or
value leaked as source operand (``-keep-hi-files``, ``-no-link``,
package-db bools, ``-pgmc``, ``-F``/``-n``/``-H``, package value
flags); ``Main`` usage banner (exit 2) instead of GHC's (exit 1).
Regression (w273): remaining ``ghc --show-options`` spellings in the
top STDERR_DIFF cluster (Check01/02, Completesig03, WarningCategory
2/5, valid_hole_fits, ``-Werror`` banners): keep-*-file(s),
``-recomp``, ``-ticky-*``, deprecated ``-auto*``/``-caf-all``,
``-no-rtsopts*``, ``-#include``, ``-Rghc-timing``, ``-haddock-opts``,
``-l``, joined ``-L<dir>``/``-l<lib>``.
Positive (+): always-lane diagnostics and warning-group payloads
(``-Wwarn=x-mostly-harmless``, ``-Werror=x-dangerous``, ...) forward.
Negative (-): unknown/near-miss flags keep GHC's exact banner
(exit 1); ``-Rfoo`` banners in GHC itself; ``-pie`` stays bannered
(profiling gate owns ``-p*`` downstream).
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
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
        probe = cls.tmp / "Probe272.java"; probe.write_text(SRC)
        cls.cls = cached_javac([probe], [ROOT / ".build/jvm/compiler",
                                         ROOT / ".build/jvm/rts",
                                         ROOT / ".build/jvm/validator"])
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        cls.cp = ":".join([str(cls.tmp), str(cls.cls)] +
                          [str(ROOT / ".build/jvm" / d) for d in
                           ("compiler", "rts", "validator")])

    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        argv = (["java", "-cp", self.cp, "Probe272", mode, "-c", *args, "T.hs"]
                if mode == "S" else
                ["java", "-cp", self.cp, "Probe272", mode, *args])
        proc = subprocess.run(argv, capture_output=True, text=True,
                              timeout=120, cwd=str(self.tmp), env=self.env)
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
    def test_regression_w272_bools_forward(self) -> None:
        for flag in ("-keep-hi-files", "-no-link", "-shared", "-staticlib",
                     "-split-sections", "-user-package-db",
                     "-no-global-package-db", "-clear-package-db",
                     "-hide-all-plugin-packages", "-trust-all-packages",
                     "-ticky", "-eventlog", "-rdynamic", "-syslib",
                     "-no-user-package-conf", "-dep-makefile"):
            with self.subTest(flag=flag):
                self.assert_forwarded(flag)

    def test_regression_w272_values_keep_source(self) -> None:
        for argv in (("-dep-suffix", ".hi"), ("-package-name", "foo"),
                     ("-this-package-name", "foo"), ("-package-conf", "x"),
                     ("-plugin-package", "foo"), ("-base-unit-id", "foo"),
                     ("-hidden-module", "Foo"), ("-exclude-module", "Foo"),
                     ("-reexported-module", "Foo"), ("-this-component-id", "x"),
                     ("-pgmc", "gcc"), ("-pgmlc", "ld"), ("-F", "filter"),
                     ("-n", "5"), ("-H", "100m"), ("-H100m",)):
            with self.subTest(argv=argv):
                self.assert_forwarded(*argv)

    def test_regression_w273_bools_forward(self) -> None:
        for flag in ("-keep-hc-file", "-keep-hc-files", "-keep-hi-file",
                     "-keep-hscpp-file", "-keep-hscpp-files", "-keep-llvm-file",
                     "-keep-llvm-files", "-keep-o-file", "-keep-s-file",
                     "-keep-s-files", "-keep-tmp-files", "-no-keep-hi-file",
                     "-no-keep-o-file", "-recomp", "-no-recomp", "-ticky-allocd",
                     "-ticky-ap-thunk", "-ticky-dyn-thunk", "-ticky-LNE",
                     "-ticky-tag-checks", "-no-auto-link-packages",
                     "-no-rtsopts", "-no-rtsopts-suggestions", "-auto",
                     "-auto-all", "-caf-all", "-no-auto", "-no-auto-all",
                     "-no-caf-all", "-#include", "-Rghc-timing",
                     "-relative-dynlib-paths", "-copy-libs-when-linking"):
            with self.subTest(flag=flag):
                self.assert_forwarded(flag)

    def test_regression_w273_values_and_prefixes_keep_source(self) -> None:
        for argv in (("-haddock-opts", "--foo"), ("-haddock-opts=--foo",),
                     ("-l", "foo"), ("-lfoo",), ("-L/tmp",), ("-L",)):
            with self.subTest(argv=argv):
                self.assert_forwarded(*argv)

    # -- positive (+) ----------------------------------------------------
    def test_positive_always_lane_and_warning_payloads(self) -> None:
        self.assert_forwarded("-fshow-warning-groups", "-fno-diagnostics-show-caret",
                              "-fdiagnostics-color=never", "-fprint-error-index-links=never",
                              "-Werror", "-Werror=compat", "-dno-debug-output",
                              "-fno-dump-with-ways", "-no-user-package-db", "-rtsopts")
        self.assert_forwarded("-Wall", "-Werror", "-Wno-x-harmless",
                              "-Wwarn=x-mostly-harmless", "-Werror=x-dangerous",
                              "-Wno-deprecations", "-Wwarnings-deprecations")

    # -- negative (-) ----------------------------------------------------
    def test_negative_unknown_banner_exact(self) -> None:
        # -pie/-pgmcgcc stay bannered: the profiling gate owns -p*.
        # -Rfoo banners in stock GHC itself (only -Rghc-timing exists).
        for flag in ("-Zfrobnicate", "-keep-hi-filez", "-pie", "-pgmcgcc",
                     "-Rfoo"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("S", flag)
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: unrecognised flag: {flag}\n\n" + TRAILER)

    def test_negative_main_single_dash_banner_exact(self) -> None:
        for flag in ("-Werror", "-fshow-warning-groups", "--frobnicate"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag)
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: unrecognised flag: {flag}\n\n" + TRAILER)
                self.assertNotIn("usage: ghcjvm", err)


if __name__ == "__main__":
    unittest.main()
