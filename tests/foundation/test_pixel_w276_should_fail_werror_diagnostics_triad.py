#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w276-s4b): should_fail diagnostic-flag parity.

Regression: ``-Werror``, ``-fdefer-type-errors``, ``-Wmissing-signatures``
and pattern/typechecker spellings (deferred errors/holes, missing
signatures, incomplete patterns/record updates, ``-Werror=``/``-Wwarn=``
groups) shape diagnostics only verbatim to the pinned frontend; a driver
banner/dropped token changes stderr/rc vs stock. They ride the
exact-match ``FRONTEND_BOOL_FLAGS`` lane (``ghc --show-options`` verified).
Positive (+): stock GHC 9.14 byte-exact stderr/rc (deferred warning rc0,
``-Werror`` promotion rc1, ``-fno-defer-*`` immediate error, ``-Wno-``
suppression) and SourceDriver forwarding of every spelling.
Negative (-): ``Main`` banners flags exactly; unknown flags banner
exactly in SourceDriver."""
from __future__ import annotations
import os, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "tests" / "foundation"))
TRAILER = "Usage: For basic information, try the `--help' option.\n"
ALL = ("-fdefer-type-errors", "-fno-defer-type-errors", "-fdefer-typed-holes", "-fno-defer-typed-holes",
       "-fdefer-out-of-scope-variables", "-fno-defer-out-of-scope-variables", "-fdefer-diagnostics", "-fno-defer-diagnostics",
       "-Wmissing-signatures", "-Wno-missing-signatures", "-Wmissing-local-signatures", "-Wmissing-exported-signatures",
       "-Wdeferred-type-errors", "-Wno-deferred-type-errors", "-Wdeferred-out-of-scope-variables", "-Wno-deferred-out-of-scope-variables",
       "-Wincomplete-patterns", "-Wno-incomplete-patterns", "-Wincomplete-record-updates", "-Wno-incomplete-record-updates",
       "-Wincomplete-uni-patterns", "-Wno-incomplete-uni-patterns", "-Werror=missing-signatures", "-Wno-error=missing-signatures",
       "-Werror=deferred-type-errors", "-Wno-error=deferred-type-errors", "-Werror=incomplete-patterns", "-Wno-error=incomplete-patterns",
       "-Werror=incomplete-record-updates", "-Werror=incomplete-uni-patterns", "-Wwarn=missing-signatures", "-Wwarn=deferred-type-errors", "-Werror")
BANNER_FLAGS = ("-Werror", "-fdefer-type-errors", "-fno-defer-type-errors", "-Wmissing-signatures", "-Werror=missing-signatures", "-Wincomplete-patterns")
SRCS = {"T.hs": "module T where\nf :: Bool -> Int\nf True = 1\n", "M.hs": "module M where\nx = 1\n", "E.hs": "module E where\ne :: Int\ne = True\n"}
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "public class Probe276{static String run(String[]a,boolean m){"
         "var o=new ByteArrayOutputStream();var old=System.err;"
         "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
         "int rc;try{rc=m?Main.run(a):SourceDriver.run(a);}finally{"
         "System.setErr(old);}return rc+\"|\"+o.toString(StandardCharsets.UTF_8)"
         ".replace(\"\\n\",\"\\\\n\");}"
         "public static void main(String[]a){boolean m=a[0].equals(\"M\");"
         "System.out.println(run(java.util.Arrays.copyOfRange(a,1,a.length),m));}}")
E_BODY = ("    \u2022 Couldn't match expected type \u2018Int\u2019 with actual type \u2018Bool\u2019\n"
          "    \u2022 In the expression: True\n      In an equation for \u2018e\u2019: e = True\n  |\n3 | e = True\n  |     ^^^^\n\n")
M_BODY = "    Top-level binding with no type signature: x :: Integer\n  |\n2 | x = 1\n  | ^\n\n"
T_ERR = ("T.hs:3:1: error: [GHC-62161] [-Wincomplete-patterns, Werror=incomplete-patterns]\n"
         "    Pattern match(es) are non-exhaustive\n"
         "    In an equation for \u2018f\u2019: Patterns of type \u2018Bool\u2019 not matched: False\n"
         "  |\n3 | f True = 1\n  | ^^^^^^^^^^\n\n")
DEFER_TAG = " [-Wdeferred-type-errors, Werror=deferred-type-errors]"
MISS_TAG = " [-Wmissing-signatures, Werror=missing-signatures]"
def e_diag(kind, tag): return f"E.hs:3:5: {kind}: [GHC-83865]{tag}\n" + E_BODY
def m_diag(kind, tag): return f"M.hs:2:1: {kind}: [GHC-38417]{tag}\n" + M_BODY
NATIVE = (
    ("E.hs", ("-fdefer-type-errors",), 0, e_diag("warning", " [-Wdeferred-type-errors]")),
    ("E.hs", ("-fdefer-type-errors", "-Werror"), 1, e_diag("error", DEFER_TAG)),
    ("E.hs", ("-fdefer-type-errors", "-Werror=deferred-type-errors"), 1, e_diag("error", DEFER_TAG)),
    ("E.hs", ("-fno-defer-type-errors",), 1, e_diag("error", "")),
    ("M.hs", ("-Wmissing-signatures",), 0, m_diag("warning", " [-Wmissing-signatures]")),
    ("M.hs", ("-Wmissing-signatures", "-Werror"), 1, m_diag("error", MISS_TAG)),
    ("M.hs", ("-Werror=missing-signatures",), 1, m_diag("error", MISS_TAG)),
    ("M.hs", ("-Wno-missing-signatures", "-Werror"), 0, ""),
    ("T.hs", ("-Wincomplete-patterns", "-Werror"), 1, T_ERR),
    ("T.hs", ("-Werror=incomplete-patterns",), 1, T_ERR),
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
class W276Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w276-"))
        for name, text in SRCS.items(): (cls.tmp / name).write_text(text, encoding="utf-8")
        cls.env = {k: v for k, v in os.environ.items() if k != "GHC_JVM_HOME"}
        cls.cp = None
        if _built():
            from _jvm_test_cache import cached_javac
            probe = cls.tmp / "Probe276.java"; probe.write_text(PROBE, encoding="utf-8")
            src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
            built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
            cls.cls = cached_javac([probe, src / "SourceDriver.java", src / "Main.java"], classpath=built, timeout_s=600)
            cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])
    def run_probe(self, mode: str, *args: str) -> tuple[int, str]:
        if self.cp is None: self.skipTest("built compiler classes unavailable")
        argv = (["java", "-cp", self.cp, "Probe276", mode, "-c", *args, "T.hs"]
                if mode == "S" else ["java", "-cp", self.cp, "Probe276", mode, *args])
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
        for src_name, flags, rc, err in NATIVE:
            with self.subTest(src=src_name, flags=flags), tempfile.TemporaryDirectory() as tmp:
                Path(tmp, src_name).write_text(SRCS[src_name], encoding="utf-8")
                proc = subprocess.run([ghc, "-fforce-recomp", "-c", src_name, *flags, "-v0", "-outputdir", tmp + "/out"],
                                      capture_output=True, text=True, timeout=120, cwd=tmp, check=False)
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
