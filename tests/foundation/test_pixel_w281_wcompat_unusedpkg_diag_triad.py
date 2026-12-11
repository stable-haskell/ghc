#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w281-s1c): WCompatDefault/default+everything lane.

Regression: ``WCompatDefault`` (``-Wcompat`` vs ``-Wdefault`` group
disjointness), ``UnusedPackages``, ``WarningCategory6`` and
``TH_ExplicitForAllRules`` ride warning/extension spellings the driver
must forward verbatim. The compat/unused-packages/deprecations-category/
TH families are exact-matched (w277/w280); the sibling ``default`` and
``everything`` supergroups (stock ghc 9.14 ``--show-options``) were the
last cluster families absent from the exact-match ``FRONTEND_BOOL_FLAGS``
lane, riding only the generic ``-W`` prefix lane.
Positive (+): pinned-GHC byte-exact stderr/rc for default/everything
legs; SourceDriver forwards every spelling to the pipeline.
Negative (-): near-miss ``-Wcompat-default``/``-Wno-warn=compat`` earn
stock's unrecognised-warning-flag warning (rc 0); ``Main`` banners the
family spellings exactly; unknown flags banner exactly in SourceDriver.
"""
from __future__ import annotations
import shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
ALL = ("-Wdefault", "-Wno-default", "-Werror=default", "-Wno-error=default", "-Wwarn=default",
       "-Weverything", "-Wno-everything", "-Werror=everything", "-Wno-error=everything",
       "-Wwarn=everything")
BANNER = ("-Wdefault", "-Werror=default", "-Weverything", "-Werror=everything")
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "public class Probe281{static String run(String[]a,boolean m){"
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
UNREC = ("on the commandline: warning: [GHC-93741] [-Wunrecognised-warning-flags]\n"
         "    unrecognised warning flag: {flag}\n\n")
NATIVE = (
    (("-c", "M.hs", "-Wdefault"), 0, ""),
    (("-c", "M.hs", "-Wno-default"), 0, ""),
    (("-c", "M.hs", "-Werror=default"), 0, ""),
    (("-c", "M.hs", "-Wwarn=default"), 0, ""),
    (("-c", "M.hs", "-Wno-everything"), 0, ""),
    (("-c", "M.hs", "-Weverything", "-Wno-everything"), 0, ""),
    (("-c", "M.hs", "-Wno-error=everything"), 0, ""),
    (("-c", "M.hs", "-Wwarn=everything"), 0, ""),
    (("-c", "M.hs", "-Wcompat-default"), 0, UNREC.format(flag="-Wcompat-default")),
    (("-c", "M.hs", "-Wno-warn=compat"), 0, UNREC.format(flag="-Wno-warn=compat")),
)
ERR_HEAD = ("M.hs:1:1: error: [GHC-29747] [-Wmissing-safe-haskell-mode,"
            " Werror=missing-safe-haskell-mode]\n    main:M is missing Safe Haskell mode\n"
            "  |\n1 | module M where\n  | ^\n\n")
class W281Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w281-"))
        (cls.tmp / "M.hs").write_text("module M where\nx = 1\n", encoding="utf-8")
        cls.cp = None
        if _built():
            from _jvm_test_cache import cached_javac
            probe = cls.tmp / "Probe281.java"; probe.write_text(PROBE, encoding="utf-8")
            src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
            built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
            cls.cls = cached_javac([probe, src / "SourceDriver.java", src / "Main.java"], classpath=built, timeout_s=600)
            cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])
    @classmethod
    def tearDownClass(cls) -> None: shutil.rmtree(cls.tmp, ignore_errors=True)
    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        if self.cp is None: self.skipTest("built compiler classes unavailable")
        argv = (["java", "-cp", self.cp, "Probe281", mode, "-c", *args, "M.hs"]
                if mode == "S" else ["java", "-cp", self.cp, "Probe281", mode, *args])
        proc = subprocess.run(argv, capture_output=True, text=True, timeout=180, cwd=str(self.tmp), check=False)
        self.assertEqual(proc.returncode, 0, proc.stderr[-2000:])
        rc, _, err = proc.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")
    def test_regression_default_everything_exact_lane(self) -> None:
        text = (ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java").read_text(encoding="utf-8")
        for flag in ALL:
            with self.subTest(flag=flag):
                self.assertIn(f'"{flag}"', text, flag)
                rc, err = self.run_probe("S", flag)
                self.assertEqual(rc, 1, err)  # reaches pipeline (no install here)
                self.assertIn("resource discovery", err, err)
                self.assertNotIn("unrecognised flag", err, err)
                self.assertNotIn("usage:", err, err)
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
        proc = subprocess.run([ghc, "-fforce-recomp", "-c", "M.hs", "-Werror=everything",
                               "-v0", "-outputdir", str(self.tmp / "out")],
                              capture_output=True, text=True, timeout=120, cwd=str(self.tmp), check=False)
        self.assertEqual(proc.returncode, 1, proc.stderr)
        self.assertTrue(proc.stderr.startswith(ERR_HEAD), proc.stderr[:400])
    def test_negative_main_and_unknown_banner_exact(self) -> None:
        for flag in BANNER:
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag)
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: unrecognised flag: {flag}\n\n" + TRAILER)
        rc, err = self.run_probe("S", "-Zfrobnicate")
        self.assertEqual(rc, 1)
        self.assertEqual(err, "ghc: unrecognised flag: -Zfrobnicate\n\n" + TRAILER)
if __name__ == "__main__":
    unittest.main()
