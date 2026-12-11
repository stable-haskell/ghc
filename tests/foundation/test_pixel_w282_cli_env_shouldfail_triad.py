#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w282-s1b): CLI/env + extension-mismatch banners.

Regression: ``-package-env -`` (all spellings) and ``-hide-all-packages``
must ride to the frontend verbatim, and ``-x <ext>`` (stock GHC's
separate-value extension flag, governing only following operands) must
not die as an unrecognised flag. An operand whose extension matches
neither ``.hs``/``.lhs`` nor the in-effect ``-x`` extension is a linker
input in stock GHC, never this driver's usage banner.
Positive (+): pinned-GHC byte-exact stderr/rc for the env/hide/-x legs;
SourceDriver forwards every spelling to the pipeline.
Negative (-): extension-mismatch operands earn stock's linker-input /
no-input-files banner (rc 1); missing ``.hs-boot`` earns
``<command line>: does not exist``; bare ``-x`` and
``-show-all-packages`` earn the did-you-mean banner in both
SourceDriver and Main's unknown-flag lanes.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
SUG_X = "did you mean one of:\n  -D\n  -F\n  -H\n\n"
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "public class Probe282{static String run(String[]a,boolean m){"
         "var o=new ByteArrayOutputStream();var old=System.err;"
         "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
         "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
         "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
         ".replace(\"\\n\",\"\\\\n\");}"
         "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
         "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")
def _ghc():
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if not found: continue
        try: proc = subprocess.run([found, "--numeric-version"], capture_output=True, text=True, timeout=60, check=False)
        except (OSError, subprocess.SubprocessError): continue
        if proc.returncode == 0 and proc.stdout.strip().startswith("9.14"): return found
    return None
def _built() -> bool: return all((ROOT / ".build/jvm" / d / "ghcjvm").is_dir() for d in ("compiler", "rts", "validator"))
LINK = ("Warning: the following files would be used as linker inputs, but linking "
        "is not being done: {f}\n")
NOINPUT = "ghc: no input files\n" + TRAILER
PARSE_X = ("M.txt:1:1: error: [GHC-25277]\n    Parse error: module header, import declaration\n"
           "    or top-level declaration expected.\n  |\n1 | x\n  | ^\n\n")
HIDE_HEAD = ("M.hs:1:8: error: [GHC-87110]\n    Could not load module \u2018Prelude\u2019.\n")
NATIVE = (
    (("-c", "M.hs", "-package-env", "-"), 0, ""),
    (("-c", "M.hs", "-package-env=-"), 0, ""),
    (("-c", "M.hs", "-package-env-"), 0, ""),
    (("-x", "hs", "-c", "M.hs"), 0, ""),
    (("-x", "hs", "-c", "M.txt"), 1, PARSE_X),
    (("-c", "M.txt"), 1, LINK.format(f="M.txt") + "ghc-9.14.1: no input files\n" + TRAILER),
    (("-c", "Nope.hs-boot"), 1, "<command line>: does not exist: Nope.hs-boot\n"),
    (("-c", "M.hs", "-x"), 1, "ghc-9.14.1: unrecognised flag: -x\n" + SUG_X + TRAILER),
)
REACH = (("-c", "M.hs", "-package-env", "-"), ("-c", "M.hs", "-package-env=-"),
         ("-c", "M.hs", "-package-env-"), ("-c", "M.hs", "-hide-all-packages"),
         ("-x", "hs", "-c", "M.hs"), ("-x", "hs", "-c", "M.txt"))
class W282Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w282-"))
        (cls.tmp / "M.hs").write_text("module M where\nx = 1\n", encoding="utf-8")
        (cls.tmp / "M.txt").write_text("x\n", encoding="utf-8")
        cls.cp = None
        if _built():
            from _jvm_test_cache import cached_javac
            probe = cls.tmp / "Probe282.java"; probe.write_text(PROBE, encoding="utf-8")
            src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
            built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
            cls.cls = cached_javac([probe, src / "SourceDriver.java", src / "Main.java"], classpath=built, timeout_s=600)
            cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])
    @classmethod
    def tearDownClass(cls) -> None: shutil.rmtree(cls.tmp, ignore_errors=True)
    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        if self.cp is None: self.skipTest("built compiler classes unavailable")
        proc = subprocess.run(["java", "-cp", self.cp, "Probe282", mode, *args],
                              capture_output=True, text=True, timeout=180, cwd=str(self.tmp), check=False)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        rc, _, err = proc.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")
    def test_regression_env_hide_x_reach_pipeline(self) -> None:
        for args in REACH:
            with self.subTest(args=args):
                rc, err = self.run_probe("S", *args)
                self.assertEqual(rc, 1, err)  # reaches pipeline (no install here)
                self.assertIn("resource discovery", err, err)
                self.assertNotIn("unrecognised", err, err)
    @unittest.skipUnless(_ghc() is not None, "no genuine GHC 9.14 oracle bound")
    def test_positive_native_stderr_exact(self) -> None:
        ghc = _ghc(); self.assertIsNotNone(ghc)
        for args, rc, err in NATIVE:
            with self.subTest(args=args):
                proc = subprocess.run([ghc, "-fforce-recomp", *args, "-v0", "-outputdir", str(self.tmp / "out")],
                                      capture_output=True, text=True, timeout=120, cwd=str(self.tmp), check=False)
                self.assertEqual(proc.returncode, rc, proc.stderr)
                self.assertEqual(proc.stderr, err)
                self.assertEqual(proc.stdout, "")
        proc = subprocess.run([ghc, "-fforce-recomp", "-c", "M.hs", "-hide-all-packages",
                               "-v0", "-outputdir", str(self.tmp / "out")],
                              capture_output=True, text=True, timeout=120, cwd=str(self.tmp), check=False)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertTrue(proc.stderr.startswith(HIDE_HEAD), proc.stderr[:300])
    def test_negative_mismatch_and_suggestion_banners(self) -> None:
        rc, err = self.run_probe("S", "-c", "M.txt")
        self.assertEqual((rc, err), (1, LINK.format(f="M.txt") + NOINPUT))
        rc, err = self.run_probe("S", "-c", "Nope.hs-boot")
        self.assertEqual((rc, err), (1, "<command line>: does not exist: Nope.hs-boot\n"))
        rc, err = self.run_probe("S", "-c", "M.hs", "-x")
        self.assertEqual((rc, err), (1, "ghc: unrecognised flag: -x\n" + SUG_X + TRAILER))
        rc, err = self.run_probe("S", "-c", "M.hs", "-show-all-packages")
        self.assertEqual((rc, err), (1, "ghc: unrecognised flag: -show-all-packages\n"
                                        "did you mean one of:\n  -hide-all-packages\n\n" + TRAILER))
        for flag, sug in (("-package-env", ""), ("-hide-all-packages", ""), ("-x", SUG_X), ("-xhs", "")):
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag, "-")
                self.assertEqual((rc, err), (1, f"ghc: unrecognised flag: {flag}\n" + ("\n" + TRAILER if not sug else sug + TRAILER)))
if __name__ == "__main__":
    unittest.main()
