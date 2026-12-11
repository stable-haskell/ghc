#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w285-s1c): SafeHaskell/DefaultImport stderr parity.

Regression: warm-worker forwarding skipped ``_align_make_progress``
(cold route only), so socket-served multimod goldens
(``DefaultImportFail*``, ``overloadedrecfldsfail04``) kept module-count
totals, ``Main.o``, and lost the ``Linking`` line. ``_diag_first``
matched any ``<no location info>:`` head, inverting the post-progress
package-trust error (GHC-08674, ``Check08``) ahead of progress.
``SourceDriver`` split ``-distrust-all-packages`` at the ``-distrust``
prefix (stock: its own NoArg flag) and refused sourceless
``--make -unit @<file>`` lanes (``multipleHomeUnits_warnings``).
Positive (+): worker aligns like cold; depanal codes stay diag-first;
pinned GHC accepts ``-distrust-all-packages`` silently (rc 0).
Negative (-): non-depanal no-location heads stay progress-first;
``-c`` lanes never align; missing/escaping ``@unit`` files and
near-miss spellings keep fail-closed banners.
"""
from __future__ import annotations
import importlib.util as _ilu, io, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts")); sys.path.insert(0, str(ROOT / "tests" / "foundation"))
def _load(name, fn):
    spec = _ilu.spec_from_file_location(name, str(ROOT / "scripts" / fn))
    mod = _ilu.module_from_spec(spec); sys.modules[name] = mod
    spec.loader.exec_module(mod); return mod
adapter = _load("w285_adapter", "ghc_testsuite_compiler_adapter.py")
TRAILER = "Usage: For basic information, try the `--help' option.\n"
NOINPUT = "ghc: no input files\n" + TRAILER
FAIL_OUT = (b"[1 of 2] Compiling NonExportMonoidSum ( NonExportMonoidSum.hs, NonExportMonoidSum.o )\n"
            b"[2 of 2] Compiling Main             ( DefaultImportFail01.hs, Main.o )\n")
FAIL_ERR = b"DefaultImportFail01.hs:5:8: error: [GHC-39999]\n    boom\n"
TRUST_ERR = b"<no location info>: error: [GHC-08674]\n    required to be trusted\n\n"
DEPANAL_ERR = b"\n<no location info>: error: [GHC-38189]\n    hidden\n"
PROBE = ("import ghcjvm.compiler.*;import java.io.*;import java.nio.charset.*;"
         "public class Probe285{static String run(String[]a){"
         "var o=new ByteArrayOutputStream();var old=System.err;"
         "System.setErr(new PrintStream(o,true,StandardCharsets.UTF_8));"
         "int rc;try{rc=SourceDriver.run(a);}finally{System.setErr(old);}"
         "return rc+\"|\"+o.toString(StandardCharsets.UTF_8).replace(\"\\n\",\"\\\\n\");}"
         "public static void main(String[]a){System.out.println(run(a));}}")
def _ghc():
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if not found: continue
        try: p = subprocess.run([found, "--numeric-version"], capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.SubprocessError): continue
        if p.returncode == 0 and p.stdout.strip().startswith("9.14"): return found
    return None
def _worker(out, err, rc, argv):
    o, e = io.BytesIO(), io.BytesIO()
    ns_o, ns_e = SimpleNamespace(buffer=o), SimpleNamespace(buffer=e)
    with mock.patch.object(sys, "stdout", ns_o), mock.patch.object(sys, "stderr", ns_e):
        got = adapter.forward_worker_result((rc, out.decode(), err.decode()), argv)
    return got, o.getvalue(), e.getvalue()
class W285Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="w285-"))
        (cls.tmp / "M.hs").write_text("module M where\nx = 1\n", encoding="utf-8")
        (cls.tmp / "A.hs").write_text("module A where\na = 1\n", encoding="utf-8")
        (cls.tmp / "unitWarnings").write_text(
            "-i -i. A -reexported-module B -hidden-module C -this-unit-id unit-warnings\n", encoding="utf-8")
        cls.cp = None
        built = [ROOT / ".build/jvm" / d for d in ("compiler", "rts", "validator")]
        if all((b / "ghcjvm").is_dir() for b in built):
            from _jvm_test_cache import cached_javac
            probe = cls.tmp / "Probe285.java"; probe.write_text(PROBE, encoding="utf-8")
            src = ROOT / "jvm/compiler/src/ghcjvm/compiler"
            cls.cls = cached_javac([probe, src / "SourceDriver.java", src / "Main.java"],
                                   classpath=built, timeout_s=600)
            cls.cp = ":".join([str(cls.cls)] + [str(b) for b in built])
    @classmethod
    def tearDownClass(cls) -> None: shutil.rmtree(cls.tmp, ignore_errors=True)
    def probe(self, *args: str) -> tuple[int, str]:
        if self.cp is None: self.skipTest("built compiler classes unavailable")
        p = subprocess.run(["java", "-cp", self.cp, "Probe285", *args], capture_output=True,
                           text=True, timeout=180, cwd=str(self.tmp), check=False)
        self.assertEqual(p.returncode, 0, p.stderr[-2000:])
        rc, _, err = p.stdout.strip().partition("|")
        return int(rc), err.replace("\\n", "\n")
    def test_regression_worker_aligns_and_trust_order(self) -> None:
        rc, out, err = _worker(FAIL_OUT, FAIL_ERR, 1, ["--make", "DefaultImportFail01"])
        self.assertEqual(rc, 1)
        self.assertIn(b"[1 of 3]", out); self.assertIn(b"[2 of 3]", out)
        self.assertIn(b"DefaultImportFail01.o", out); self.assertNotIn(b"Main.o", out)
        self.assertNotIn(b"Linking", out + err)
        rc, out, err = _worker(FAIL_OUT, b"", 0, ["--make", "DefaultImportFail01"])
        self.assertEqual(rc, 0); self.assertIn(b"[3 of 3] Linking DefaultImportFail01\n", out + err)
        chk_out = b"[1 of 3] Compiling Check08_A ( Check08_A.hs, Check08_A.o )\n"
        shared = io.BytesIO(); ns = SimpleNamespace(buffer=shared)
        with mock.patch.object(sys, "stdout", ns), mock.patch.object(sys, "stderr", ns):
            adapter.forward_worker_result((1, chk_out.decode(), TRUST_ERR.decode()), ["--make", "Check08"])
        merged = shared.getvalue()
        self.assertLess(merged.index(b"Compiling"), merged.index(b"no location"))
        self.assertTrue(adapter._diag_first(DEPANAL_ERR))
        self.assertFalse(adapter._diag_first(TRUST_ERR))
    def test_regression_driver_distrust_and_unit_lanes(self) -> None:
        text = (ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java").read_text(encoding="utf-8")
        self.assertIn('"-distrust-all-packages"', text)
        for args in (("-c", "M.hs", "-distrust-all-packages"),
                     ("--make", "-unit", "@unitWarnings", "-fhide-source-paths")):
            with self.subTest(args=args):
                rc, err = self.probe(*args)
                self.assertEqual(rc, 1, err)  # reaches pipeline (no install here)
                self.assertIn("resource discovery", err, err)
                self.assertNotIn("no input files", err, err)
                self.assertNotIn("unrecognised", err, err)
    @unittest.skipUnless(_ghc() is not None, "no genuine GHC 9.14 oracle bound")
    def test_positive_native_distrust_all_exact(self) -> None:
        ghc = _ghc(); self.assertIsNotNone(ghc)
        p = subprocess.run([ghc, "-c", "M.hs", "-distrust-all-packages", "-v0", "-fforce-recomp"],
                           capture_output=True, text=True, timeout=120, cwd=str(self.tmp))
        self.assertEqual((p.returncode, p.stdout, p.stderr), (0, "", ""))
        p = subprocess.run([ghc, "-c", "M.hs", "-package-trust", "-v0", "-fforce-recomp"],
                           capture_output=True, text=True, timeout=120, cwd=str(self.tmp))
        self.assertEqual(p.returncode, 1)
        self.assertEqual(p.stderr, "<command line>: cannot satisfy -package -trust\n"
                                   "    (use -v for more information)\n")
    def test_negative_fail_closed_lanes(self) -> None:
        rc, out, err = _worker(FAIL_OUT, FAIL_ERR, 1, ["-c", "DefaultImportFail01.hs"])
        self.assertEqual(out, b"")  # quiet -c: progress stripped, never aligned
        for args in (("--make", "-unit", "@missingUnit"), ("--make", "-unit", "@../outside")):
            with self.subTest(args=args):
                rc, err = self.probe(*args)
                self.assertEqual((rc, err), (1, NOINPUT))
        self.assertFalse(adapter._diag_first(b"File.hs:1:1: error: [GHC-39999]\n"))
        self.assertFalse(adapter._diag_first(b"<no location info>: error: [GHC-49196] x\n"))
if __name__ == "__main__":
    unittest.main()
