# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w273-s4e): UnsafeReenter/TH/WarningCategory diags.

Regression: ffi/should_fail UnsafeReenter's C companion operand
(``UnsafeReenter.hs UnsafeReenterC.c``) tripped SourceDriver's
single-source usage banner (exit 2) instead of riding to the frontend
as a typed target, so the frontend never owned its diagnostic;
th/TH_NestedSplicesFail* (``-v0`` plus the harness diagnostic-format
flags) and warnings WarningCategory2/4/5/6 payloads
(``-Wwarn=x-...``, ``-Werror=x-...``, ``-Wx-...``,
``-Wwarnings-deprecations``) must likewise forward verbatim.
Positive (+): combined WarningCategory/always-flag argv forwards.
Negative (-): unknown flags keep GHC's exact banner (exit 1); a
missing ``.c`` companion fails closed with the usage error (exit 2).
Forwarded legs run with GHC_JVM_HOME unset: a forwarded argv reaches
resource discovery (rc 1, no driver banner), a bannered one does not.
"""
from __future__ import annotations
import os, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
SRC = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
       "public class Probe273{static String run(String[]a,boolean m){"
       "var o=new ByteArrayOutputStream();var old=System.err;"
       "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
       "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
       "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
       ".replace(\"\\n\",\"\\\\n\");}"
       "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
       "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")


class W273ThShouldFailDiagTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        from _jvm_test_cache import cached_javac
        cls.tmp = Path(tempfile.mkdtemp(prefix="w273-s4e-"))
        (cls.tmp / "T.hs").write_text("module T where\nx = 1\n")
        (cls.tmp / "TC.c").write_text("void hello(void) {}\n")
        probe = cls.tmp / "Probe273.java"; probe.write_text(SRC)
        cls.cls = cached_javac([probe], [ROOT / ".build/jvm/compiler",
                                         ROOT / ".build/jvm/rts",
                                         ROOT / ".build/jvm/validator"])
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        cls.cp = ":".join([str(cls.tmp), str(cls.cls)] +
                          [str(ROOT / ".build/jvm" / d) for d in
                           ("compiler", "rts", "validator")])

    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        argv = (["java", "-cp", self.cp, "Probe273", mode, "-c", *args, "T.hs"]
                if mode == "S" else
                ["java", "-cp", self.cp, "Probe273", mode, *args])
        proc = subprocess.run(argv, capture_output=True, text=True,
                              timeout=120, cwd=str(self.tmp), env=self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        rc, _, err = proc.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")

    def assert_forwarded(self, *args: str) -> None:
        rc, err = self.run_probe("S", *args)
        self.assertEqual(rc, 1, err)
        self.assertIn("GHC_JVM_HOME is not set", err, err)
        self.assertNotIn("unrecognised flag", err, err)
        self.assertNotIn("usage:", err, err)
        self.assertNotIn("need one existing .hs file", err, err)
        self.assertNotIn("only one source file", err, err)

    # -- regression ------------------------------------------------------
    def test_regression_c_companion_rides(self) -> None:
        # UnsafeReenter shape: existing .c companion before the .hs entry.
        self.assert_forwarded("TC.c")

    def test_regression_th_diag_flags_forward(self) -> None:
        for flag in ("-v0", "-fno-diagnostics-show-caret",
                     "-fdiagnostics-color=never",
                     "-fprint-error-index-links=never", "-dno-debug-output"):
            with self.subTest(flag=flag):
                self.assert_forwarded(flag)

    def test_regression_warningcategory_payloads_forward(self) -> None:
        for flag in ("-Wno-x-harmless", "-Wwarn=x-mostly-harmless",
                     "-Werror=x-dangerous", "-Wx-mostly-harmless",
                     "-Wx-dangerous", "-Wwarn=extended-warnings",
                     "-Wno-extended-warnings", "-Wwarnings-deprecations",
                     "-Wno-deprecations", "-Wdeprecations",
                     "-Werror=warnings-deprecations", "-Werror", "-w"):
            with self.subTest(flag=flag):
                self.assert_forwarded(flag)

    # -- positive (+) ----------------------------------------------------
    def test_positive_combined_argvs_forward(self) -> None:
        self.assert_forwarded("-Wall", "-Werror", "-Wno-x-harmless",
                              "-Wwarn=x-mostly-harmless",
                              "-Werror=x-dangerous")
        self.assert_forwarded("-w", "-Wx-mostly-harmless",
                              "-Wwarn=extended-warnings",
                              "-Werror=x-dangerous", "-Wx-dangerous")
        self.assert_forwarded("-dcore-lint", "-fshow-warning-groups",
                              "-fno-diagnostics-show-caret",
                              "-Werror=compat", "-rtsopts", "TC.c")

    # -- negative (-) ----------------------------------------------------
    def test_negative_unknown_banner_exact(self) -> None:
        for flag in ("-Zfrobnicate", "-pie"):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("S", flag)
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: unrecognised flag: {flag}\n\n"
                                      + TRAILER)

    def test_negative_missing_companion_fails_closed(self) -> None:
        rc, err = self.run_probe("S", "Missing.c")
        self.assertEqual(rc, 2)
        self.assertIn("need one existing .hs file, got: Missing.c", err)
        self.assertNotIn("GHC_JVM_HOME is not set", err)

    def test_negative_main_banner_exact(self) -> None:
        rc, err = self.run_probe("M", "-Werror=x-dangerous")
        self.assertEqual(rc, 1)
        self.assertEqual(err, "ghc: unrecognised flag: -Werror=x-dangerous\n\n"
                              + TRAILER)
        self.assertNotIn("usage: ghcjvm", err)


if __name__ == "__main__":
    unittest.main()
