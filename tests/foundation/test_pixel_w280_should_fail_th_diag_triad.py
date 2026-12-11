#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w280-s1c): should_fail -Werror/deprecation/TH parity.

Regression: remaining diagnostic families rode driver banners instead of
the pinned frontend: the ``deprecations`` category promotion
(``-Werror=deprecations``), ``deprecated-flags``/``deprecated-pragmas``
groups, missing-local/exported-signatures payloads and negations,
incomplete/deferred payload completions, ``-Werror=all``, typed-holes,
``-ferror-spans``, operator-whitespace groups; plus empty-payload
prefixes (``-Werror=`` etc.), which stock GHC answers with its
missing-argument banner (exit 1, no blank line) in both drivers.
Positive (+): stock GHC 9.14 byte-exact stderr/rc (category and
deprecated-flag promotion, exported-signature warning/error, deferred
typed-hole warning/promotion, missing-local suppression); SourceDriver
forwards every spelling. Negative (-): ``Main`` banners flags and
empty payloads exactly; SourceDriver empty payload banners exactly."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
ALL = ("-Werror=deprecations", "-Wno-error=deprecations", "-Wwarn=deprecations", "-Wdeprecated-flags", "-Wno-deprecated-flags", "-Werror=deprecated-flags", "-Wno-error=deprecated-flags", "-Wwarn=deprecated-flags", "-Wdeprecated-pragmas", "-Wno-deprecated-pragmas", "-Werror=deprecated-pragmas", "-Wno-error=deprecated-pragmas", "-Wwarn=deprecated-pragmas", "-Werror=compat-unqualified-imports", "-Wno-error=compat-unqualified-imports", "-Wwarn=compat-unqualified-imports", "-Wno-missing-local-signatures", "-Wno-missing-exported-signatures", "-Werror=missing-local-signatures", "-Wno-error=missing-local-signatures", "-Wwarn=missing-local-signatures", "-Werror=missing-exported-signatures", "-Wno-error=missing-exported-signatures", "-Wwarn=missing-exported-signatures", "-Wno-error=incomplete-record-updates", "-Wno-error=incomplete-uni-patterns", "-Wwarn=incomplete-patterns", "-Wwarn=incomplete-record-updates", "-Wwarn=incomplete-uni-patterns", "-Werror=deferred-out-of-scope-variables", "-Wno-error=deferred-out-of-scope-variables", "-Wwarn=deferred-out-of-scope-variables", "-Werror=all", "-Wno-error=all", "-Wwarn=all", "-Wwarn", "-Wtyped-holes", "-Wno-typed-holes", "-Werror=typed-holes", "-Wno-error=typed-holes", "-Wwarn=typed-holes", "-ferror-spans", "-fno-error-spans", "-Woperator-whitespace", "-Wno-operator-whitespace", "-Werror=operator-whitespace", "-Wno-error=operator-whitespace", "-Wwarn=operator-whitespace", "-Woperator-whitespace-ext-conflict", "-Wno-operator-whitespace-ext-conflict", "-Werror=operator-whitespace-ext-conflict", "-Wno-error=operator-whitespace-ext-conflict", "-Wwarn=operator-whitespace-ext-conflict")
BANNER = ("-Werror=deprecations", "-Wtyped-holes", "-Werror=missing-local-signatures", "-ferror-spans")
EMPTY_EQ = ("-Werror=", "-Wwarn=", "-Wno-error=", "-W=")
SRCS = {"M.hs": "module M where\nx = 1\n", "Dep.hs": "module Dep where\n{-# DEPRECATED old \"use new instead\" #-}\nold = 1\nnew = 2\n", "D2.hs": "module D2 where\nimport Dep (old)\ny = old\n", "X.hs": "module X (f) where\nf = 1\ng :: Int\ng = 2\n", "H.hs": "module H where\nh :: Int\nh = _\n"}
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "public class Probe280{static String run(String[]a,boolean m){"
         "var o=new ByteArrayOutputStream();var old=System.err;"
         "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
         "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
         "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
         ".replace(\"\\n\",\"\\\\n\");}"
         "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
         "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")
DEPR_BODY = ("    In the use of \u2018old\u2019 (imported from Dep):\n    Deprecated: \"use new instead\"\n  |\n3 | y = old\n  |     ^^^\n\n")
X_BODY = "    Top-level binding with no type signature: f :: Integer\n  |\n2 | f = 1\n  | ^\n\n"
HOLE_BODY = ("    \u2022 Found hole: _ :: Int\n    \u2022 In an equation for \u2018h\u2019: h = _\n    \u2022 Relevant bindings include h :: Int (bound at H.hs:3:1)\n      Valid hole fits include\n        h :: Int (bound at H.hs:3:1)\n        maxBound :: forall a. Bounded a => a\n          with maxBound @Int\n          (imported from \u2018Prelude\u2019 at H.hs:1:8\n           (and originally defined in \u2018GHC.Internal.Enum\u2019))\n        minBound :: forall a. Bounded a => a\n          with minBound @Int\n          (imported from \u2018Prelude\u2019 at H.hs:1:8\n           (and originally defined in \u2018GHC.Internal.Enum\u2019))\n  |\n3 | h = _\n  |     ^\n\n")
def hole(kind, tag): return f"H.hs:3:5: {kind}: [GHC-88464]{tag}\n" + HOLE_BODY
NATIVE = (
    (("-c", "M.hs", "-Wcompat-unqualified-imports", "-Werror=deprecated-flags"), 1,
     "on the commandline: error: [GHC-53692] [-Wdeprecated-flags, Werror=deprecated-flags]\n    -Wcompat-unqualified-imports is deprecated: This warning no longer does anything; see GHC #24904\n\n"),
    (("-c", "X.hs", "-Wmissing-exported-signatures"), 0, "X.hs:2:1: warning: [GHC-38417] [-Wmissing-exported-signatures]\n" + X_BODY),
    (("-c", "X.hs", "-Werror=missing-exported-signatures"), 1, "X.hs:2:1: error: [GHC-38417] [-Wmissing-exported-signatures, Werror=missing-exported-signatures]\n" + X_BODY),
    (("--make", "D2.hs", "-Wdeprecations", "-Werror=deprecations"), 1, "D2.hs:3:5: error: [GHC-68441] [-Wdeprecations, -Werror=deprecations]\n" + DEPR_BODY),
    (("-c", "H.hs", "-fdefer-typed-holes"), 0, hole("warning", " [-Wtyped-holes]")),
    (("-c", "H.hs", "-fdefer-typed-holes", "-Werror=typed-holes"), 1, hole("error", " [-Wtyped-holes, Werror=typed-holes]")),
    (("-c", "M.hs", "-Wmissing-local-signatures", "-Wno-missing-local-signatures", "-Werror"), 0, ""),
    (("-c", "M.hs", "-Werror="), 1, None),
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
class W280Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w280-"))
        for name, text in SRCS.items(): (cls.tmp / name).write_text(text, encoding="utf-8")
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        cls.cp = None
        if _built():
            from _jvm_test_cache import cached_javac
            probe = cls.tmp / "Probe280.java"; probe.write_text(PROBE, encoding="utf-8")
            src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
            built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
            cls.cls = cached_javac([probe, src / "SourceDriver.java", src / "Main.java"], classpath=built, timeout_s=600)
            cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])
    @classmethod
    def tearDownClass(cls) -> None: shutil.rmtree(cls.tmp, ignore_errors=True)
    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        if self.cp is None: self.skipTest("built compiler classes unavailable")
        argv = (["java", "-cp", self.cp, "Probe280", mode, "-c", *args, "M.hs"] if mode == "S" else ["java", "-cp", self.cp, "Probe280", mode, *args])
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
                self.assertEqual(rc, 1, err); self.assertIn("resource discovery", err, err); self.assertNotIn("unrecognised flag", err, err)
    @unittest.skipUnless(_ghc() is not None, "no genuine GHC 9.14 oracle bound")
    def test_positive_native_stderr_exact(self) -> None:
        ghc = _ghc(); self.assertIsNotNone(ghc)
        for args, rc, err in NATIVE:
            with self.subTest(args=args):
                proc = subprocess.run([ghc, "-fforce-recomp", *args, "-v0", "-outputdir", str(self.tmp / "out")], capture_output=True, text=True, timeout=120, cwd=str(self.tmp), check=False)
                self.assertEqual(proc.returncode, rc, proc.stderr)
                if err is None: self.assertTrue(proc.stderr.endswith("missing argument for flag: -Werror=\n" + TRAILER), proc.stderr)
                else: self.assertEqual(proc.stderr, err)
                self.assertEqual(proc.stdout, "")
    def test_negative_main_banners_and_empty_payload_exact(self) -> None:
        for flag in BANNER:
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag); self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: unrecognised flag: {flag}\n\n" + TRAILER)
        for flag in EMPTY_EQ:
            with self.subTest(flag=flag):
                rc, err = self.run_probe("M", flag); self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: on the commandline: missing argument for flag: {flag}\n" + TRAILER)
                rc, err = self.run_probe("N", flag); self.assertEqual(rc, 1)
                self.assertEqual(err, f"ghc: on the commandline: missing argument for flag: {flag}\n" + TRAILER)
        rc, err = self.run_probe("S", "-Zfrobnicate"); self.assertEqual(rc, 1)
        self.assertEqual(err, "ghc: unrecognised flag: -Zfrobnicate\n\n" + TRAILER)
if __name__ == "__main__":
    unittest.main()
