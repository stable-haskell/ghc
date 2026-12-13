#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 jcheck87 triad: NativeMath library provenance + FFM restricted sites.

Regression: ``make rts-test-build-fast`` failed under ``-Werror`` on
``NativeMath.LIBRARY_PATH`` (removed public field) in NativeMathCheck
and on direct JDK restricted-FFM warnings in ErrnoIsolation76Check.
Positive (+): the winning provider recorded by the real bind is
retained via a package-private ``boundLibraryPath()`` diagnostic,
asserted non-empty and among ``PosixLibcLookup.libmCandidates()``
after selection, and null in the pure profile.
Negative (-): no public field/method is restored, the confinement
check still refuses reflective public access to both spellings, and
``restricted`` suppression stays method-narrow (never class-wide).
Behavioural execution is the Java checks themselves, run by the
integrator's ``rts-test-build-fast``; this triad pins their contract
without any build of its own.
"""
from __future__ import annotations
import re, unittest
from pathlib import Path
ROOT = Path(__file__).resolve().parents[2]
def _read(rel: str) -> str:
    return (ROOT / rel).read_text(encoding="utf-8")
NATIVE_MATH = "jvm/rts/src/ghcjvm/rts/NativeMath.java"
CHECK = "jvm/rts/test/ghcjvm/rts/NativeMathCheck.java"
ERRNO = "jvm/rts/test/ghcjvm/rts/ErrnoIsolation76Check.java"
ANNOTATED = ("initLoc", "nativeCell", "controls")

class RegressionTest(unittest.TestCase):
    def test_no_removed_library_path_access(self):
        prod, check = _read(NATIVE_MATH), _read(CHECK)
        self.assertNotRegex(prod, r"\bLIBRARY_PATH\b")
        self.assertNotRegex(check, r"NativeMath\.LIBRARY_PATH")
    def test_no_stale_reflection_to_public_path(self):
        check = _read(CHECK)
        self.assertIn('publicLookup("field", "LIBRARY_PATH")', check)
        self.assertIn('publicLookup("method", "boundLibraryPath")', check)

class PositiveTest(unittest.TestCase):
    def test_package_private_diagnostic_retains_bound_path(self):
        prod = _read(NATIVE_MATH)
        self.assertRegex(prod, r"(?m)^  static String boundLibraryPath\(\) \{")
        self.assertIn("return binding == null ? null : binding.libraryPath;", prod)
        self.assertIn("this.libraryPath = libraryPath;", prod)
        self.assertIn("return new Binding(addresses, candidate);", prod)
    def test_check_asserts_pure_null_and_selected_provenance(self):
        check = _read(CHECK)
        self.assertIn('"pure.library-unbound"', check)
        self.assertIn("NativeMath.boundLibraryPath() == null", check)
        self.assertIn('"select.library-provenance"', check)
        self.assertIn("PosixLibcLookup.libmCandidates().contains(library)", check)
        self.assertIn('System.out.println("info library=" + library);', check)

class NegativeTest(unittest.TestCase):
    def test_no_public_path_surface(self):
        # Limit the visibility check to declarations. NativeMathCheck
        # separately probes public lookup on the compiled class.
        prod = re.sub(r"/\*.*?\*/|//[^\n]*", "", _read(NATIVE_MATH), flags=re.S)
        self.assertNotRegex(prod, r"\bpublic\b[^;{]*\bLIBRARY_PATH\b")
        self.assertNotRegex(prod, r"\bpublic\b[^;{]*\bboundLibraryPath\b")
    def test_restricted_suppression_is_method_narrow(self):
        errno = _read(ERRNO)
        self.assertEqual(errno.count('@SuppressWarnings("restricted")'), 3)
        for name in ANNOTATED:
            self.assertRegex(
                errno, r'@SuppressWarnings\("restricted"\)\s+'
                       r'private static [\w<>\[\] ]*' + name + r"\(")
        self.assertNotRegex(errno, r'@SuppressWarnings\("restricted"\)\s+public')
        # Every restricted call site sits in one of the annotated methods.
        for call in ("link.downcallHandle(", ".reinterpret("):
            self.assertGreaterEqual(errno.count(call), 1)
        self.assertEqual(errno.count("link.downcallHandle("), 3)
        self.assertEqual(errno.count(".reinterpret("), 1)
    def test_no_other_suppression_or_flag_weakening(self):
        for rel in (NATIVE_MATH, CHECK, ERRNO):
            text = _read(rel)
            self.assertNotIn("@SuppressWarnings(\"all\")", text)
            self.assertNotIn("-Xlint:-restricted", text)
            self.assertNotIn("--enable-preview", text)

if __name__ == "__main__":
    unittest.main()
