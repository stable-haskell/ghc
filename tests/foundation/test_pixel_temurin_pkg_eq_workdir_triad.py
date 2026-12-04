#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: pixel/temurin ``-package=`` and ``-working-dir`` lanes.

Failing-first shape (live ``temurin-jar@d4`` ``normal`` on the pinned
GHC 9.14 testsuite):

* ``warnings/should_compile:UnusedPackages`` dies in
  ``scripts/ghc_testsuite_compiler_adapter.py`` with
  ``unsupported compiler flag '-package=bytestring'``: the row carries
  ``-package=bytestring`` (``=``-joined ``HasArg`` spelling) while the
  adapter only accepts the space form ``-package <unit>``.
* ``warnings/should_compile:T23212`` dies the same way on
  ``-package=ghc-prim`` (``-v0 -package=ghc-prim -Werror
  -Wunused-packages``).
* ``driver:T22676`` (``multimod_compile ['src.hs', '-working-dir src
  -Wmissing-home-modules -v0']``) dies on ``unsupported compiler
  flag '-working-dir'``: the adapter has no working-directory lane
  at all.

This triad pins the repair end to end:

* regression: the exact failing-first reproducers -- the
  ``UnusedPackages`` / ``T23212`` / ``T22676`` argv shapes must
  forward (they raised ``AdapterError`` before the fix), and each
  ``=``-joined package spelling must resolve under the exact same
  allowlist as its space-form twin;
* positive (+): valid boundary corpus -- every blessed boot unit in
  both spellings, ``-working-dir`` in both spellings (bare, nested
  ``t25150/dir``, hyphenated ``cpp-import``), coexistence with
  sources / ``-i`` dirs / ``-o`` / ``-c`` / ``--make`` lanes, and
  repeat preservation;
* negative (-): unknown ``-package=boguspkg`` (both spellings),
  empty payloads, missing values, flag-eating values, absolute
  paths, ``..`` traversal, blank/whitespace/NUL inputs, and the
  neighboring ``-package-db`` / ``-package-id`` / ``-hide-package``
  namespace all fail closed with exit 2, never a silent drop or a
  forward.
"""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter


def _forwarded(extra: list[str], sources: list[str],
               output: str | None = "t-out") -> list[str]:
    """Run the adapter over one synthetic upstream invocation."""
    argv: list[str] = []
    if "-c" in extra:
        argv.append("-c")
    if "--make" in extra:
        argv.append("--make")
    argv.extend(a for a in extra if a not in ("-c", "--make"))
    if output is not None:
        argv.extend(["-o", output])
    argv.extend(sources)
    return adapter.compile_arguments(argv)


class PackageEqRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first pixel reproducers now ride."""

    def test_regression_unused_packages_bytestring_eq_rides(self):
        # warnings/should_compile:UnusedPackages carries
        # '-package=bytestring -package=base -package=process
        # -package=ghc -Wunused-packages'; the bytestring leg (the
        # first refusal) must ride. base/process/ghc stay refused
        # (owned by a later slice with its own pin updates).
        forwarded = _forwarded(
            ["--make", "-package=bytestring", "-Wunused-packages"],
            ["UnusedPackages.hs"])
        self.assertIn("-package=bytestring", forwarded)

    def test_regression_t23212_ghc_prim_eq_rides(self):
        # warnings/should_compile:T23212 carries '-v0
        # -package=ghc-prim -Werror -Wunused-packages'.
        forwarded = _forwarded(
            ["--make", "-v0", "-package=ghc-prim", "-Werror",
             "-Wunused-packages"],
            ["T23212.hs"])
        self.assertIn("-package=ghc-prim", forwarded)
        self.assertIn("-v0", forwarded)
        self.assertIn("-Werror", forwarded)

    def test_regression_t22676_working_dir_space_rides(self):
        # driver:T22676 multimod_compile carries '-working-dir src
        # -Wmissing-home-modules -v0' beside 'src.hs'.
        forwarded = _forwarded(
            ["--make", "-working-dir", "src", "-Wmissing-home-modules",
             "-v0"],
            ["src.hs"])
        self.assertIn("-working-dir", forwarded)
        self.assertIn("src", forwarded)
        self.assertIn("src.hs", forwarded)

    def test_regression_eq_and_space_share_one_allowlist(self):
        # The '='/space pair for one blessed unit resolves
        # identically: neither spelling widens the allowlist.
        for unit in ("template-haskell", "bytestring", "ghc-prim"):
            with self.subTest(unit=unit):
                space = _forwarded(["--make", "-package", unit],
                                   ["T1.hs"])
                eq = _forwarded(["--make", "-package=" + unit],
                                ["T1.hs"])
                self.assertIn("-package", space)
                self.assertIn(unit, space)
                self.assertIn("-package=" + unit, eq)


class PackageEqPositiveTest(unittest.TestCase):
    """Positive (+): valid boundary corpus rides verbatim."""

    def test_positive_every_blessed_unit_rides_both_spellings(self):
        for unit in ("template-haskell", "bytestring", "ghc-prim"):
            with self.subTest(unit=unit):
                self.assertIn(
                    "-package=" + unit,
                    _forwarded(["-c", "-package=" + unit], ["T1.hs"],
                               output=None))
                self.assertIn(
                    unit,
                    _forwarded(["-c", "-package", unit], ["T1.hs"],
                               output=None))

    def test_positive_working_dir_values_ride_both_spellings(self):
        # Evidenced live values: bare ('src'), nested
        # ('t25150/dir'), hyphenated ('cpp-import'), dotted
        # ('T21349'-style alphanumerics).
        for value in ("src", "t25150/dir", "cpp-import", "T21349",
                      "th", "p1"):
            with self.subTest(value=value):
                space = _forwarded(["--make", "-working-dir", value],
                                   ["M.hs"])
                at = space.index("-working-dir")
                self.assertEqual(space[at:at + 2], ["-working-dir", value])
                eq = _forwarded(["--make", "-working-dir=" + value],
                                ["M.hs"])
                self.assertIn("-working-dir=" + value, eq)

    def test_positive_working_dir_coexists_with_paths(self):
        # The directory scopes sources, -i dirs, and -o without
        # consuming them: everything rides in order.
        forwarded = _forwarded(
            ["--make", "-working-dir", "src", "-iT17045", "-v0"],
            ["src.hs"])
        for token in ("-working-dir", "src", "-iT17045", "-v0",
                      "src.hs"):
            self.assertIn(token, forwarded)

    def test_positive_repeats_preserved(self):
        forwarded = _forwarded(
            ["--make", "-package=bytestring", "-working-dir", "src",
             "-package=bytestring"],
            ["T1.hs"])
        self.assertEqual(forwarded.count("-package=bytestring"), 2)


class PackageEqNegativeTest(unittest.TestCase):
    """Negative (-): malformed and foreign inputs fail closed."""

    def test_negative_unknown_packages_refused_both_spellings(self):
        for argv in (["--make", "-o", "o", "T1.hs", "-package=boguspkg"],
                     ["--make", "-o", "o", "T1.hs", "-package", "boguspkg"],
                     ["--make", "-o", "o", "T1.hs", "-package=foo"],
                     ["--make", "-o", "o", "T1.hs", "-package", "foo"],
                     ["--make", "-o", "o", "T1.hs", "-package=containers"],
                     ["--make", "-o", "o", "T1.hs", "-package", "containers"],
                     ["--make", "-o", "o", "T1.hs", "-package="],
                     ["--make", "-o", "o", "T1.hs", "-package"],
                     ["-c", "-package=Znörk", "T1.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))

    def test_negative_package_neighbors_still_refused(self):
        # No '-package' prefix escape: sibling namespaces refuse.
        for argv in (["--make", "-o", "o", "T1.hs", "-package-db=db"],
                     ["--make", "-o", "o", "T1.hs", "-package-id=p-0.1"],
                     ["--make", "-o", "o", "T1.hs", "-package-db", "db"],
                     ["--make", "-o", "o", "T1.hs", "-hide-package", "p"],
                     ["--make", "-o", "o", "T1.hs", "-hide-all-packages"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))

    def test_negative_space_form_never_eats_a_flag_or_source(self):
        # A following flag is a missing value, never the unit; a
        # following source is never eaten either (only an allowlisted
        # unit rides in value position).
        for argv in (["--make", "-o", "o", "T1.hs", "-package", "-v0"],
                     ["-c", "-package", "T1.hs"],
                     ["-c", "-package=bytestring extra", "T1.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))

    def test_negative_working_dir_missing_and_flag_values_refused(self):
        # A flag in value position is a missing value (exactly like
        # the '-unit'/'-main-is' pair lane); a source-looking token
        # is consumed as the value exactly like GHC (cf. the
        # '-with-rtsopts' lane), so only genuinely missing/flagled
        # values refuse here.
        for argv in (["--make", "-o", "o", "T1.hs", "-working-dir"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "-v0"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir="],
                     ["-c", "-working-dir", "-package=bytestring",
                      "T1.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))

    def test_negative_working_dir_traversal_and_absolute_refused(self):
        for argv in (["--make", "-o", "o", "T1.hs", "-working-dir", ".."],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "../escape"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "a/../../b"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "/tmp/x"],
                     ["--make", "-o", "o", "T1.hs",
                      "-working-dir=../x"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir=/abs"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "a//b"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "src/"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      ".hidden"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))

    def test_negative_working_dir_blank_and_control_inputs_refused(self):
        for argv in (["--make", "-o", "o", "T1.hs", "-working-dir", ""],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "a b"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "a\nb"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir",
                      "a\x00b"],
                     ["--make", "-o", "o", "T1.hs", "-working-dir=",
                      "T1.hs"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))


if __name__ == "__main__":
    unittest.main()
