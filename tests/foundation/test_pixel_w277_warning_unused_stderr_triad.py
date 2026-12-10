#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad (w277-s2a): WarningCategory6/UnusedPackages stderr.

Regression: ``WarningCategory6`` carries ``-Wdeprecations`` (the
``deprecations`` warning *category* -- pinned ``validWarningCategory``
default, Session ``customOrUnrecognisedWarning "W"``; not the
``warnings-deprecations`` group), which the adapter refused exit-2, so
the golden compare saw adapter chrome. ``UnusedPackages``: stock
``--make`` emits the depanal-phase ``<no location info>`` warning
(``Make.hs depanalE``, before compilation) ahead of ``[N of M]``
progress in the merged ``comp.stderr``; the seam wrote stdout first,
inverting token order. Fix: category pair rides the custom-category
lane; depanal-shape diagnostics forward first, ``Linking`` stays
after progress. Oracle checks untouched (INV-TEST-001/003).
Positive (+): ``-Wno-deprecations`` (WC5 shape), BadFam/SplicesUsed
progress-first shapes unchanged, pinned-GHC accepts the category.
Negative (-): unknown/near-miss/payload spellings still refuse;
regular location diagnostics never reorder. ``trace001`` leg pins the
wrapper guarantees governing guest stderr (trap-banner env stripped,
args/fds verbatim): no wrapper-owned byte can pollute run stderr.
"""
from __future__ import annotations
import importlib.util as _ilu, io, shutil, subprocess, sys, tempfile, unittest
from pathlib import Path
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

def _load(name, fn):
    spec = _ilu.spec_from_file_location(name, str(ROOT / "scripts" / fn))
    mod = _ilu.module_from_spec(spec); sys.modules[name] = mod
    spec.loader.exec_module(mod); return mod

adapter = _load("w277_adapter", "ghc_testsuite_compiler_adapter.py")
wrapper = _load("w277_wrapper", "ghc_testsuite_target_wrapper.py")
WC6 = ["--make", "WarningCategory1", "-v0", "-Wno-extended-warnings",
       "-Wdeprecations", "-Werror=warnings-deprecations"]
UP_OUT = b"[1 of 1] Compiling Main             ( UnusedPackages.hs, Main.o )\n"
UP_ERR = (b"<no location info>: warning: [GHC-42258] [-Wunused-packages]\n"
          b"    The following packages were specified via -package or"
          b" -package-id flags,\n    but were not needed for compilation:\n"
          b"      - bytestring-0.12.2.0 (exposed by flag -package"
          b" bytestring)\n\n")
BADFAM_OUT = (b"[1 of 2] Compiling BadFamInstDecl_aux "
              b"( BadFamInstDecl_aux.hs, BadFamInstDecl_aux.o )\n")
BADFAM_ERR = b"BadFamInstDecl.hs:4:1: error: [GHC-06206]\n"


def _fake_hc(tmp, out, err, rc):
    fake = Path(tmp) / "hc"; q = lambda b: b.decode().replace("'", "'\\''")
    fake.write_text("#!/bin/sh\nprintf '%s' '" + q(out) + "'\n"
                    "printf '%s' '" + q(err) + "' >&2\nexit " + str(rc) + "\n",
                    encoding="utf-8"); fake.chmod(0o755); return str(fake)


def _merged(fake, argv):
    shared = io.BytesIO()
    ns = SimpleNamespace(buffer=shared)
    with mock.patch.object(sys, "stdout", ns), \
            mock.patch.object(sys, "stderr", ns):
        rc = adapter.run_compiler_and_forward([fake, *argv], {})
    return rc, shared.getvalue()


class W277Triad(unittest.TestCase):
    def test_regression_wc6_category_flag_forwards(self):
        self.assertEqual(adapter.compile_arguments(WC6, {}),
                         ["-O0", "WarningCategory1", "-v0",
                          "-Wno-extended-warnings", "-Wdeprecations",
                          "-Werror=warnings-deprecations"])

    def test_regression_unused_packages_merged_order(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, merged = _merged(_fake_hc(tmp, UP_OUT, UP_ERR, 0),
                                 ["--make", "UnusedPackages.hs",
                                  "-package=bytestring", "-Wunused-packages"])
        self.assertEqual(rc, 0)
        toks = merged.split()
        self.assertLess(toks.index(b"[-Wunused-packages]"),
                        toks.index(b"Compiling"))
        self.assertLess(toks.index(b"Compiling"), toks.index(b"Linking"))
        self.assertIn(b"[2 of 2] Linking UnusedPackages", merged)
        self.assertIn(b"UnusedPackages.o", merged)

    def test_positive_wc5_pair_and_native_oracle_accepts(self):
        fwd = adapter.compile_arguments(
            ["--make", "WarningCategory1", "-Wwarnings-deprecations",
             "-Wno-deprecations"], {})
        self.assertIn("-Wno-deprecations", fwd)
        ghc = shutil.which("ghc-9.14.1") or shutil.which("ghc")
        if ghc and subprocess.run([ghc, "--numeric-version"],
                                  capture_output=True, text=True,
                                  timeout=60).stdout.startswith("9.14"):
            with tempfile.TemporaryDirectory() as tmp:
                Path(tmp, "M.hs").write_text("module M where\nx = 1\n")
                for flag in ("-Wdeprecations", "-Wno-deprecations"):
                    p = subprocess.run([ghc, "-c", "M.hs", flag, "-v0"],
                                       capture_output=True, text=True,
                                       cwd=tmp, timeout=120)
                    self.assertEqual(p.returncode, 0, p.stderr)

    def test_positive_badfam_and_regular_warning_order_unchanged(self):
        with tempfile.TemporaryDirectory() as tmp:
            rc, merged = _merged(_fake_hc(tmp, BADFAM_OUT, BADFAM_ERR, 1),
                                 ["--make", "BadFamInstDecl"])
        self.assertEqual(rc, 1)
        self.assertLess(merged.index(b"Compiling"), merged.index(b"error:"))

    def test_positive_trace001_wrapper_guest_stderr_guarantees(self):
        clean = wrapper.child_environment(
            {"JAVA_TOOL_OPTIONS": "-Xmx1g", "jdk_java_options": "-Xmx1g",
             "_JAVA_OPTIONS": "-Xmx1g", "TRACE_TEST_BENIGN": "1"})
        self.assertEqual(clean, {"TRACE_TEST_BENIGN": "1"})
        self.assertEqual(wrapper.translate_rts_args([]), ([], []))
        self.assertEqual(wrapper.translate_rts_args(["a", "b c"]),
                         ([], ["a", "b c"]))
        wrapper.check_arguments([], {})

    def test_negative_near_miss_and_payload_spellings_refuse(self):
        for flag in ("-Wfoo", "-Wbar", "-Wdeprecation", "-Wdeprecationss",
                     "-Werror=deprecations", "-Wwarnings-deprecations=x",
                     "-Wdeprecations\n"):
            with self.subTest(flag=flag), self.assertRaises(adapter.AdapterError):
                adapter.compile_arguments(["-c", "M.hs", flag])

    def test_negative_diagnostics_pass_byte_identical(self):
        diag = (b"\nWarningCategory1.hs:7:23: error: [GHC-63394] "
                b"[-Wdeprecations (in -Wextended-warnings),"
                b" -Werror=deprecations]\n    \"quux has no category\"\n")
        self.assertEqual(adapter.forward_compiler_stderr(diag), diag)


if __name__ == "__main__":
    unittest.main()
