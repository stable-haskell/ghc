#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w277-s4a): -Wcompat/-Wunused-packages/category/TH parity.

Regression: ``WCompatDefault [bad exit code (3)]``, ``WarningCategory6``,
``UnusedPackages`` and ``TH_ExplicitForAllRules``/``TH_tuple1``/
``TH_spliceE5`` (darwin-4 ada174bf9) ride warning/TH spellings the driver
must forward verbatim to the pinned frontend: compat group + payloads,
unused-packages group + payloads, deprecations/extended-warnings category
spellings, and TemplateHaskell/ExplicitForAll/TH-splice flags. They ride
the exact-match ``FRONTEND_BOOL_FLAGS`` lane (stock ghc 9.14
``--show-options``/``-c`` verified) so frontend stderr/rc stay honest.
Positive (+): stock GHC 9.14 byte-exact stderr/rc for compat (incl. the
deprecated-flag warning), deprecation-category promotion, unused-package
warning, and TH splice error/enabled/disabled legs; SourceDriver forwards
every spelling to the pipeline.
Negative (-): ``Main`` banners the flags exactly; unknown flags banner
exactly in SourceDriver."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
ALL = ("-Wcompat", "-Wno-compat", "-Wcompat-unqualified-imports", "-Wno-compat-unqualified-imports",
       "-Werror=compat", "-Wno-error=compat", "-Wwarn=compat",
       "-Wunused-packages", "-Wno-unused-packages", "-Werror=unused-packages",
       "-Wno-error=unused-packages", "-Wwarn=unused-packages",
       "-Wdeprecations", "-Wno-deprecations", "-Werror=warnings-deprecations",
       "-Wno-error=warnings-deprecations", "-Wwarn=warnings-deprecations",
       "-Wextended-warnings", "-Wno-extended-warnings", "-Werror=extended-warnings",
       "-Wno-error=extended-warnings", "-Wwarn=extended-warnings",
       "-XTemplateHaskell", "-XNoTemplateHaskell", "-XExplicitForAll", "-XNoExplicitForAll",
       "-XTemplateHaskellQuotes", "-XNoTemplateHaskellQuotes",
       "-fenable-th-splice-warnings", "-fno-enable-th-splice-warnings")
BANNER_FLAGS = ("-Wcompat", "-Wunused-packages", "-Wdeprecations", "-XTemplateHaskell")
SRCS = {"M.hs": "module M where\nx = 1\n",
        "Dep.hs": "module Dep where\n{-# DEPRECATED old \"use new instead\" #-}\nold = 1\nnew = 2\n",
        "D2.hs": "module D2 where\nimport Dep (old)\ny = old\n",
        "U.hs": "module U where\nx = 1\n",
        "S.hs": "module S where\nx :: Int\nx = $( [| \"hi\" |] )\n",
        "T.hs": "module T where\nf :: forall a. a -> a\nf x = x\nx :: Int\nx = $( [| (1 :: Int) |] )\n"}
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "public class Probe277{static String run(String[]a,boolean m){"
         "var o=new ByteArrayOutputStream();var old=System.err;"
         "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
         "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
         "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
         ".replace(\"\\n\",\"\\\\n\");}"
         "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
         "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")
DEPR_BODY = ("    In the use of \u2018old\u2019 (imported from Dep):\n    Deprecated: \"use new instead\"\n"
             "  |\n3 | y = old\n  |     ^^^\n\n")
COMPAT_DEPR = ("on the commandline: warning: [GHC-53692] [-Wdeprecated-flags]\n"
               "    -Wcompat-unqualified-imports is deprecated: This warning no longer does anything; see GHC #24904\n\n")
UNUSED = ("<no location info>: warning: [GHC-42258] [-Wunused-packages]\n"
          "    The following packages were specified via -package or -package-id flags,\n"
          "    but were not needed for compilation:\n"
          "      - bytestring-0.12.2.0 (exposed by flag -package bytestring)\n\n")
SPLICE_ERR = ("S.hs:3:6: error: [GHC-83865]\n    \u2022 Couldn't match type \u2018[Char]\u2019 with \u2018Int\u2019\n"
              "      Expected: Int\n        Actual: String\n    \u2022 In the expression: \"hi\"\n"
              "      In an equation for \u2018x\u2019: x = (\"hi\")\n  |\n3 | x = $( [| \"hi\" |] )\n  |      ^^^^^^^^^^^^^^\n\n")
NO_TH = ("T.hs:5:5: warning: [GHC-47082] [-Woperator-whitespace-ext-conflict]\n"
         "    The prefix use of a \u2018$\u2019 would denote an untyped splice\n"
         "      were the TemplateHaskell extension enabled.\n"
         "    Suggested fix: Add whitespace after the \u2018$\u2019.\n  |\n5 | x = $( [| (1 :: Int) |] )\n  |     ^\n\n"
         "T.hs:5:5: error: [GHC-58481]\n    parse error on input \u2018$\u2019\n    Suggested fix:\n"
         "      Perhaps you intended to use the \u2018TemplateHaskell\u2019 extension\n  |\n5 | x = $( [| (1 :: Int) |] )\n  |     ^\n\n")
NATIVE = (
    (("-c", "M.hs", "-Wcompat"), 0, ""),
    (("-c", "M.hs", "-Wcompat-unqualified-imports"), 0, COMPAT_DEPR),
    (("--make", "D2.hs", "-Wdeprecations"), 0, "D2.hs:3:5: warning: [GHC-68441] [-Wdeprecations]\n" + DEPR_BODY),
    (("--make", "D2.hs", "-Wno-extended-warnings", "-Wdeprecations", "-Werror=warnings-deprecations"), 1,
     "D2.hs:3:5: error: [GHC-68441] [-Wdeprecations, -Werror=deprecations]\n" + DEPR_BODY),
    (("--make", "U.hs", "-package", "bytestring", "-Wunused-packages"), 0, UNUSED),
    (("-c", "S.hs", "-XTemplateHaskell"), 1, SPLICE_ERR),
    (("-c", "T.hs", "-XTemplateHaskell", "-XExplicitForAll"), 0, ""),
    (("-c", "T.hs"), 1, NO_TH),
)
def _ghc():
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if not found: continue
        try: proc = subprocess.run([found, "--numeric-version"], capture_output=True, text=True, timeout=60, check=False)
        except (OSError, subprocess.SubprocessError): continue
        if proc.returncode == 0 and proc.stdout.strip().startswith("9.14"): return found
    return None
def _built() -> bool: return all((ROOT / ".build/jvm" / d / "ghcjvm").is_dir() for d in ("compiler", "rts", "validator"))
class W277Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w277-"))
        for name, text in SRCS.items(): (cls.tmp / name).write_text(text, encoding="utf-8")
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        cls.cp = None
        if _built():
            from _jvm_test_cache import cached_javac
            probe = cls.tmp / "Probe277.java"; probe.write_text(PROBE, encoding="utf-8")
            src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
            built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
            cls.cls = cached_javac([probe, src / "SourceDriver.java", src / "Main.java"], classpath=built, timeout_s=600)
            cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])
    @classmethod
    def tearDownClass(cls) -> None: shutil.rmtree(cls.tmp, ignore_errors=True)
    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        if self.cp is None: self.skipTest("built compiler classes unavailable")
        argv = (["java", "-cp", self.cp, "Probe277", mode, "-c", *args, "M.hs"]
                if mode == "S" else ["java", "-cp", self.cp, "Probe277", mode, *args])
        proc = subprocess.run(argv, capture_output=True, text=True, timeout=180, cwd=str(self.tmp), env=self.env)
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
        ghc = _ghc(); self.assertIsNotNone(ghc)
        for args, rc, err in NATIVE:
            with self.subTest(args=args):
                proc = subprocess.run([ghc, "-fforce-recomp", *args, "-v0", "-outputdir", str(self.tmp / "out")],
                                      capture_output=True, text=True, timeout=120, cwd=str(self.tmp), check=False)
                self.assertEqual(proc.returncode, rc, proc.stderr)
                self.assertEqual(proc.stderr, err)
                self.assertEqual(proc.stdout, "")
    def test_negative_main_and_unknown_banner_exact(self) -> None:
        for flag in BANNER_FLAGS:
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag)
                self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: unrecognised flag: {flag}\n\n" + TRAILER)
        rc, err = self.run_probe("S", "-Zfrobnicate")
        self.assertEqual(rc, 1)
        self.assertEqual(err, "ghc: unrecognised flag: -Zfrobnicate\n\n" + TRAILER)
if __name__ == "__main__":
    unittest.main()
