#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w274-s4b): diagnostic flags, exact native stderr.

Regression: ``-Werror``, ``-fshow-warning-groups``,
``-fno-diagnostics-show-caret``, ``-Wwarnings-deprecations`` shape
diagnostics (error promotion, ``(in -Wall)``, caret suppression)
only when verbatim to the pinned frontend; a banner/dropped token
changes stderr bytes/rc vs stock. They now ride the exact-match
``FRONTEND_BOOL_FLAGS`` lane (``ghc --show-options`` verified;
bare ``-Wno-error`` is not a GHC flag).
Positive (+): stock GHC 9.14 byte-exact stderr/rc per flag, and
SourceDriver forwarding of every spelling past driver validation.
Negative (-): ``Main`` banners the four exactly; unknown flags
banner exactly in SourceDriver; ``-Wno-error`` keeps GHC's exact
GHC-93741 refusal natively."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
FLAGS = ("-Werror", "-fshow-warning-groups", "-fno-diagnostics-show-caret", "-Wwarnings-deprecations")
ALL = FLAGS + ("-Wno-warnings-deprecations", "-fno-show-warning-groups", "-fdiagnostics-show-caret")
SRC = ("module T where\nf :: Bool -> Int\nf True = 1\n")
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "public class Probe274{static String run(String[]a,boolean m){"
         "var o=new ByteArrayOutputStream();var old=System.err;"
         "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
         "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
         "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
         ".replace(\"\\n\",\"\\\\n\");}"
         "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
         "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")
HEAD = ("T.hs:3:1: {kind}: [GHC-62161] [-Wincomplete-patterns{tag}]\n"
        "    Pattern match(es) are non-exhaustive\n"
        "    In an equation for \u2018f\u2019: Patterns of type \u2018Bool\u2019 not matched: False\n")
CARET = "  |\n3 | f True = 1\n  | ^^^^^^^^^^\n\n"
NATIVE = (
    (("-Werror", "-Wall"), 1,
     HEAD.format(kind="error", tag=", Werror=incomplete-patterns") + CARET),
    (("-fshow-warning-groups", "-Wall"), 0,
     HEAD.format(kind="warning", tag=" (in -Wextra)") + CARET),
    (("-fno-diagnostics-show-caret", "-Wall"), 0,
     HEAD.format(kind="warning", tag="") + "\n"),
    (("-Wwarnings-deprecations", "-Wall"), 0,
     HEAD.format(kind="warning", tag="") + CARET),
    (("-Wno-error",), 0,
     "on the commandline: warning: [GHC-93741] [-Wunrecognised-warning-flags]\n"
     "    unrecognised warning flag: -Wno-error\n\n"),
)


def _ghc():
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if not found:
            continue
        try:
            proc = subprocess.run([found, "--numeric-version"], capture_output=True,
                                  text=True, timeout=60, check=False)
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.strip().startswith("9.14"):
            return found
    return None


def _built() -> bool:
    return all((ROOT / ".build/jvm" / d / "ghcjvm").is_dir() for d in ("compiler", "rts", "validator"))


class W274Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w274-"))
        (cls.tmp / "T.hs").write_text(SRC, encoding="utf-8")
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        cls.cp = None
        if _built():
            from _jvm_test_cache import cached_javac
            probe = cls.tmp / "Probe274.java"
            probe.write_text(PROBE, encoding="utf-8")
            src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
            built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
            cls.cls = cached_javac([probe, src / "SourceDriver.java", src / "Main.java"],
                                   classpath=built, timeout_s=600)
            cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])

    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        if self.cp is None:
            self.skipTest("built compiler classes unavailable")
        argv = (["java", "-cp", self.cp, "Probe274", mode, "-c", *args, "T.hs"]
                if mode == "S" else ["java", "-cp", self.cp, "Probe274", mode, *args])
        proc = subprocess.run(argv, capture_output=True, text=True, timeout=180,
                              cwd=str(self.tmp), env=self.env)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        rc, _, err = proc.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")

    def test_regression_flags_forward_verbatim(self) -> None:
        text = (ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java").read_text(encoding="utf-8")
        for flag in ALL:
            with self.subTest(flag=flag):
                self.assertTrue(f'"{flag}"' in text, flag)
                rc, err = self.run_probe("S", flag)
                self.assertEqual(rc, 1, err)  # reaches pipeline (no install here)
                self.assertIn("resource discovery", err, err)
                self.assertNotIn("unrecognised flag", err, err)
                self.assertNotIn("usage:", err, err)

    @unittest.skipUnless(_ghc() is not None, "no genuine GHC 9.14 oracle bound")
    def test_positive_native_stderr_exact(self) -> None:
        ghc = _ghc()
        self.assertIsNotNone(ghc)
        for flags, rc, err in NATIVE:
            with self.subTest(flags=flags), tempfile.TemporaryDirectory() as tmp:
                Path(tmp, "T.hs").write_text(SRC, encoding="utf-8")
                proc = subprocess.run([ghc, "-c", "T.hs", *flags, "-v0",
                                       "-outputdir", tmp + "/out"],
                                      capture_output=True, text=True, timeout=120,
                                      cwd=tmp, check=False)
                self.assertEqual(proc.returncode, rc, proc.stderr)
                self.assertEqual(proc.stderr, err)
                self.assertEqual(proc.stdout, "")

    def test_negative_main_and_unknown_banner_exact(self) -> None:
        for flag in FLAGS:
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag)
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: unrecognised flag: {flag}\n\n" + TRAILER)
        for argv, bad in ((("-Zfrobnicate",), "-Zfrobnicate"),
                          (("-Werror", "-Zfrobnicate"), "-Zfrobnicate")):
            with self.subTest(argv=argv):
                rc, err = self.run_probe("S", *argv)
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: unrecognised flag: {bad}\n\n" + TRAILER)


if __name__ == "__main__":
    unittest.main()
