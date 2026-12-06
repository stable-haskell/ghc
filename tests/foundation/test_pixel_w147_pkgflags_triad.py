# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: Wave-1 cluster w147 CLI/package flag handling (P0).

Failing-first shape: the testsuite compiler adapter refused four valid
GHC flag families before any frontend stage ran, even though the pinned
real-GHC frontend accepts each loudly and the upstream oracle runs them
on every matrix:

* ``-package ghc`` (space and ``=`` spellings): the ``cmm`` family,
  ``wcompat-warnings``, ``determinism``, ``regalloc``,
  ``unboxedsums`` and the ``ghc-api`` rows carry it; the adapter
  allowlist stopped at ``template-haskell`` / ``bytestring`` /
  ``ghc-prim``. The ``hide-all-packages`` row additionally exposes
  ``ghc-bignum`` beside ``ghc-prim``.
* ``-hide-all-packages``: the ``rename`` custom-warning row scopes
  visibility through it, the ``package`` suite rows combine it with
  explicit ``-package`` values, and several ``driver``/``cabal``
  Makefiles pass it to direct ``TEST_HC`` invocations.
* ``-Wx-custom``: five ``rename/should_compile`` rows carry it beside
  ``-Wno-duplicate-exports``. GHC accepts any user-defined category
  spelled ``x-`` plus letters, digits, apostrophes and dashes
  (``Warnings.hs`` ``validWarningCategory``), in both the ``-W`` and
  ``-Wno-`` polarities.
* ``-fhpc``: the ``hpc`` coverage rows and one ``typecheck`` row
  compile with it. GHC defines it as an ordinary general flag and
  itself warns ``Ignoring -fhpc`` on backends without HPC support.

Fix (general, zero per-test special-casing): ``ghc`` and
``ghc-bignum`` join the shared ``_BLESSED_PACKAGES`` boot-unit
allowlist (both ``-package`` spellings ride the existing shared
branch); ``-hide-all-packages`` and ``-fhpc`` ride as exact
single-spelling lanes (see Note [Adapter explicit package
visibility flag] and Note [Adapter HPC coverage flag]); custom
categories ride via the ``validWarningCategory`` grammar (see Note
[Adapter custom warning categories]); and the driver pins ``-fhpc``
in ``_FRONTEND_BOOL_FLAGS`` (see Note [HPC coverage is
backend-transparent] in ``scripts/ghc_jvm.py``), completing its
documented profiling/HPC lane. The pinned frontend remains the loud
validator of every forwarded spelling. Deliberately unchanged:
version-qualified units (``ghc-9.14``), thinning/renaming values
(``ghc (...)``), the custom-category ``=``-payload family
(``-Werror=x-...`` / ``-Wwarn=x-...`` / ``-Wno-error=x-...``), the
warning-group spellings (``deprecations`` / ``extended-warnings``),
``-package-db`` / ``-hide-package`` / ``-trust`` and every other
unblessed unit or malformed shape still refuse fail-closed.

* regression: the exact failing-first argv shapes forward through
  the adapter (``-c`` and ``--make`` lanes), and ``-fhpc`` moves
  into the driver passthrough extras;
* positive (+): repeats, both polarities, ``=`` spellings, lane
  combinations, driver end-to-end parity, and genuine GHC 9.14
  acceptance of each family (skipped when no oracle is present);
* negative (-): missing/dash-led/foreign/thinned/versioned
  ``-package`` values, ``=``-joined visibility/coverage shapes,
  degenerate/``=``-payload custom categories, group spellings and
  NUL/newline smuggling refuse loudly on the adapter, while the
  driver still fails closed on genuinely unknown options.

Supersession note: forwarding these four families supersedes the
older refusal pins that predate the Wave-1 evidence, owned by other
slices and left untouched here: ``test_negative_package_values_refuse``
in ``test_pixel_adapter_batch2_triad.py`` (``-package ghc``),
``test_negative_neighbor_families_stay_closed`` in
``test_pixel_cluster_adapter_batch2_triad.py`` and
``test_pixel_cluster_drain_batch3/4/5/6/7_triad.py`` (the
``-package ghc`` subtest),
``test_negative_package_neighbors_still_refused`` in
``test_pixel_temurin_pkg_eq_workdir_triad.py`` (the
``-hide-all-packages`` subtest),
``test_negative_package_db_trust_spellings_refuse`` in
``test_pixel_adapter_batch3_triad.py`` (``-hide-all-packages``), the
``T23864`` / ``json_warn`` mixed legs and the warning-refusal loop in
``test_pixel_adapter_batch4_triad.py`` (``-package ghc``,
``-Wx-partial``, ``-Wx-custom`` and siblings), the ``STILL_REFUSED``
/ package-value / taxonomy legs in
``test_pixel_adapter_residual_triad.py`` (``-fhpc``,
``-hide-all-packages``, ``-Wx-custom``, ``-Wno-x-harmless``,
``-package ghc``), and the adapter-refusal parity leg in
``test_pixel_temurin_cli_flags_triad.py`` (``-fhpc``,
``-hide-all-packages``). The ``=``-payload and warning-group pins in
those files are unaffected and stay green.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_jvm
import ghc_testsuite_compiler_adapter as adapter

ADAPTER_PATH = SCRIPTS / "ghc_testsuite_compiler_adapter.py"

# Row identities cited by this triad: none of them may appear in the
# adapter source (INV-QUAL-006: grammar and allowlists, never
# per-test carving).
CLUSTER_ROW_IDS = (
    "T20725", "T3103", "T19667", "T13604a", "ExportWarnings",
    "WCompatDefault", "package10", "T12099",
)


def _genuine_ghc() -> Path | None:
    """A genuine GHC 9.14 frontend binary, else None (leg skips).

    Caller-bound ``PINNED_GHC`` wins, then the pinned oracle install,
    then PATH ``ghc-9.14*``; the candidate must report
    ``--numeric-version`` 9.14.* or it is not the oracle this lane
    mirrors.
    """
    candidates: list[str] = []
    pinned = os.environ.get("PINNED_GHC", "")
    if pinned:
        candidates.append(pinned)
    candidates.append(
        "/nix/store/0rrzas9hvjkyh0qm7aqimc4ks6sxk03x-"
        "ghc-jvm-native-oracle-9.14/bin/ghc")
    for name in ("ghc-9.14.1", "ghc-9.14", "ghc"):
        found = shutil.which(name)
        if found:
            candidates.append(found)
    for candidate in candidates:
        try:
            proc = subprocess.run(
                [candidate, "--numeric-version"],
                capture_output=True, text=True, timeout=60,
                env={"PATH": "/usr/bin:/bin"}, check=False)
        except (OSError, subprocess.SubprocessError):
            continue
        if proc.returncode == 0 and proc.stdout.strip().startswith("9.14"):
            return Path(candidate)
    return None


HELLO = "module M where\nx = (1 :: Int)\n"


def _ghc_c(ghc: Path, work: Path, *flags: str) -> subprocess.CompletedProcess:
    (work / "M.hs").write_text(HELLO, encoding="utf-8")
    return subprocess.run(
        [str(ghc), "-c", "M.hs", *flags, "-outputdir", "out"],
        cwd=work, capture_output=True, text=True, timeout=180,
        env={"PATH": "/usr/bin:/bin"}, check=False)


class PkgFlagsRegressionTest(unittest.TestCase):
    """Regression: the exact failing-first argv shapes forward."""

    def test_regression_package_ghc_rides_both_spellings(self):
        # Pre-fix: ``unsupported -package value 'ghc'`` on both.
        self.assertEqual(
            adapter.compile_arguments(["-c", "M.hs", "-O0",
                                       "-package", "ghc"]),
            ["-c", "M.hs", "-O0", "-package", "ghc"])
        self.assertEqual(
            adapter.compile_arguments(["-c", "M.hs", "-O0",
                                       "-package=ghc"]),
            ["-c", "M.hs", "-O0", "-package=ghc"])
        self.assertEqual(
            adapter.compile_arguments(["--make", "-o", "t", "T19667",
                                       "-O0", "-package", "ghc"]),
            ["-o", "t", "T19667", "-O0", "-package", "ghc"])

    def test_regression_hide_all_packages_rides(self):
        # Pre-fix: ``unsupported compiler flag '-hide-all-packages'``.
        argv = ["-c", "M.hs", "-O0", "-hide-all-packages"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv)

    def test_regression_hide_all_row_combines_boot_units(self):
        # The hide-all row shape: explicit visibility plus two boot
        # units and a home-unit identity under ``-v0``.
        argv = ["--make", "Foreign.Ptr", "-O0", "-v0",
                "-hide-all-packages",
                "-package", "ghc-prim", "-package", "ghc-bignum",
                "-this-unit-id", "base"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv[1:])

    def test_regression_custom_warning_rides_multimod_lane(self):
        # Pre-fix: ``unsupported compiler flag '-Wx-custom'``.
        argv = ["--make", "ExportWarnings1", "-O0",
                "-v0", "-Wno-duplicate-exports", "-Wx-custom"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv[1:])
        argv = ["-c", "M.hs", "-O0", "-Wx-custom"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv)

    def test_regression_fhpc_rides_compile_and_make_lanes(self):
        # Pre-fix: ``unsupported compiler flag '-fhpc'`` on both.
        argv = ["-c", "M.hs", "-O0", "-fhpc"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv)
        argv = ["--make", "-o", "t", "T19667", "-O0", "-fhpc"]
        self.assertEqual(adapter.compile_arguments(list(argv)), argv[1:])

    def test_regression_driver_pins_fhpc_passthrough(self):
        # The driver used to leave ``-fhpc`` in the cleaned argv for
        # the generic ``-f`` fallback; it is now a pinned bool extra.
        cleaned, extra, verbose, err = ghc_jvm.extract_frontend_passthrough(
            ["-O0", "-fhpc", "Foo.hs"])
        self.assertIsNone(err)
        self.assertFalse(verbose)
        self.assertEqual(cleaned, ["-O0", "Foo.hs"])
        self.assertEqual(extra, ["-fhpc"])

    def test_regression_no_per_test_special_casing(self):
        # INV-QUAL-006: the fix is allowlists, tables and grammars --
        # no cited row identity appears in the adapter source.
        text = ADAPTER_PATH.read_text(encoding="utf-8")
        for token in CLUSTER_ROW_IDS:
            with self.subTest(token=token):
                self.assertNotIn(token, text,
                                 "per-test special-casing: %r" % token)


class PkgFlagsPositiveTest(unittest.TestCase):
    """Positive (+): the repaired lanes in general shapes."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = adapter

    def test_positive_package_units_combine_and_repeat(self):
        argv = ["-c", "M.hs", "-O0",
                "-package", "ghc", "-package", "ghc-prim",
                "-package=ghc-bignum", "-package=bytestring"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv)
        # The harness default still prepends exactly when no -O rides.
        self.assertEqual(
            self.adapter.compile_arguments(["-c", "M.hs",
                                            "-package", "ghc"]),
            ["-O0", "-c", "M.hs", "-package", "ghc"])

    def test_positive_hide_all_combines_with_units_and_hpc(self):
        argv = ["--make", "-o", "t", "M", "-O2",
                "-hide-all-packages", "-package", "ghc",
                "-fhpc", "-Wx-custom"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)),
                         argv[1:])

    def test_positive_custom_category_grammar_is_open(self):
        # Grammar, never a list: valid ``x-`` spellings ride in both
        # polarities; the pinned frontend validates each loudly.
        for flag in ("-Wx-custom", "-Wno-x-custom",
                     "-Wx-partial", "-Wno-x-partial",
                     "-Wx-a1", "-Wx-a-b'c9", "-Wx-x",
                     "-Wno-x-dangerous", "-Wno-x-harmless"):
            with self.subTest(flag=flag):
                argv = ["-c", "M.hs", "-O0", flag]
                self.assertEqual(
                    self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_fhpc_combines_and_preserves_order(self):
        argv = ["-c", "M.hs", "-O2", "-fhpc", "-v0", "-dcore-lint"]
        self.assertEqual(self.adapter.compile_arguments(list(argv)), argv)

    def test_positive_driver_parity_end_to_end(self):
        # Every family reaches the real frontend through the driver:
        # bools/values via passthrough, -W via the GHC-namespaced lane.
        cleaned, extra, _, err = ghc_jvm.extract_frontend_passthrough(
            ["-hide-all-packages", "-package", "ghc",
             "-package=ghc-bignum", "-fhpc", "Foo.hs"])
        self.assertIsNone(err)
        self.assertEqual(cleaned, ["Foo.hs"])
        self.assertEqual(extra, ["-hide-all-packages", "-package", "ghc",
                                 "-package=ghc-bignum", "-fhpc"])
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\n", encoding="utf-8")
            args = ghc_jvm.parse_build_argv(
                ["build", "--out", tmp, "--entry", "Foo.foo",
                 "-hide-all-packages", "-package", "ghc",
                 "-fhpc", "-Wx-custom", str(src)])
            self.assertEqual(args.extra_frontend_args,
                             ["-hide-all-packages", "-package", "ghc",
                              "-fhpc", "-Wx-custom"])

    def test_positive_genuine_ghc_accepts_each_family(self):
        ghc = _genuine_ghc()
        if ghc is None:
            self.skipTest("no genuine GHC 9.14 frontend available")
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp)
            for flags in (("-package", "ghc"),
                          ("-package=ghc",),
                          ("-hide-all-packages", "-package", "base"),
                          ("-Wx-custom",),
                          ("-Wno-x-custom",),
                          ("-fhpc",)):
                with self.subTest(flags=flags):
                    proc = _ghc_c(ghc, work, *flags)
                    self.assertEqual(proc.returncode, 0, proc.stderr)
                    self.assertNotIn("unrecognised", proc.stderr)


class PkgFlagsNegativeTest(unittest.TestCase):
    """Negative (-): malformed and out-of-contract shapes fail closed."""

    @classmethod
    def setUpClass(cls):
        cls.adapter = adapter

    def test_negative_package_values_refuse(self):
        cases = (
            ["-o", "p", "M.hs", "-package"],
            ["-o", "p", "M.hs", "-package", "-O0"],
            ["-o", "p", "M.hs", "-package", ""],
            ["-o", "p", "M.hs", "-package", "foo"],
            ["-o", "p", "M.hs", "-package", "boguspkg"],
            ["-o", "p", "M.hs", "-package", "containers"],
            ["-o", "p", "M.hs", "-package", "base"],
            ["-o", "p", "M.hs", "-package", "directory"],
            ["-o", "p", "M.hs", "-package", "ghc-9.14"],
            ["-o", "p", "M.hs", "-package", "ghc (M as N)"],
            ["-o", "p", "M.hs", "-package", "ghc\n"],
            ["-o", "p", "M.hs", "-package=ghc-9.14"],
            ["-o", "p", "M.hs", "-package="],
            ["-o", "p", "M.hs", "-package=foo"],
            ["-o", "p", "M.hs", "-package=containers"],
        )
        for argv in cases:
            with self.subTest(argv=argv[-1:]):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_visibility_and_coverage_spellings_refuse(self):
        for argv in (["-o", "p", "M.hs", "-hide-all-packages="],
                     ["-o", "p", "M.hs", "-hide-all-packages=x"],
                     ["-c", "M.hs", "-O0", "-hide-all-package"],
                     ["-o", "p", "M.hs", "-package-db", "pkg.conf"],
                     ["-o", "p", "M.hs", "-hide-package", "base"],
                     ["-o", "p", "M.hs", "-trust", "base"],
                     ["-c", "M.hs", "-O0", "-fhpc=x"],
                     ["-c", "M.hs", "-O0", "-fhpc-foo"],
                     ["-c", "M.hs", "-O0", "-fprof-auto"],
                     ["-c", "M.hs", "-O0", "-prof"],
                     ["-c", "M.hs", "-O0", "-threaded"]):
            with self.subTest(argv=argv[-1:]):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_custom_category_boundaries_refuse(self):
        for argv in (["-c", "M.hs", "-O0", "-Wx-"],
                     ["-c", "M.hs", "-O0", "-Wx"],
                     ["-c", "M.hs", "-O0", "-Wno-x-"],
                     ["-c", "M.hs", "-O0", "-Wx-custom\n"],
                     ["-c", "M.hs", "-O0", "-Wx-custom\0"],
                     ["-c", "M.hs", "-O0", "-Wx-custom=x"],
                     ["-c", "M.hs", "-O0", "-Wx-custom x"],
                     ["-c", "M.hs", "-O0", "-WX-custom"],
                     ["-c", "M.hs", "-O0", "-Werror=x-custom"],
                     ["-c", "M.hs", "-O0", "-Wwarn=x-custom"],
                     ["-c", "M.hs", "-O0", "-Wno-error=x-custom"],
                     ["-c", "M.hs", "-O0", "-Werror=x-dangerous"],
                     ["-c", "M.hs", "-O0", "-Wwarn=extended-warnings"],
                     ["-c", "M.hs", "-O0", "-Wdeprecations"],
                     ["-c", "M.hs", "-O0", "-Wextended-warnings"],
                     ["-c", "M.hs", "-O0", "-Wno-extended-warnings"],
                     ["-c", "M.hs", "-O0",
                      "-Wwarnings-deprecations"],
                     ["-c", "M.hs", "-O0", "-Wfoo"],
                     ["-c", "M.hs", "-O0", "-Wbar"]):
            with self.subTest(argv=argv[-1:]):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError, "unsupported"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_link_profile_still_strict(self):
        # Forwarding never relaxes the lane profiles: a blessed unit
        # without a source, or a sourceless --make, still refuses.
        for argv in (["-package", "ghc"],
                     ["--make", "-package", "ghc"],
                     ["-c", "-fhpc"],
                     ["--make", "-hide-all-packages"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        self.adapter.AdapterError,
                        "link profile|source"):
                    self.adapter.compile_arguments(list(argv))

    def test_negative_driver_still_fails_closed_on_unknown(self):
        # Genuinely unknown options die in argparse (exit 2), while
        # driver-owned spellings with GHC-owned payloads (``-fhpc=x``)
        # ride to the real frontend, which reports GHC's own error.
        with self.assertRaises(SystemExit) as raised:
            ghc_jvm.parse_build_argv(
                ["build", "--out", "d", "--entry", "M.m",
                 "-Zbogus-flag", "M.hs"])
        self.assertEqual(raised.exception.code, 2)
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "Foo.hs"
            src.write_text("module Foo where\n", encoding="utf-8")
            args = ghc_jvm.parse_build_argv(
                ["build", "--out", tmp, "--entry", "Foo.foo",
                 "-fhpc=x", str(src)])
            self.assertIn("-fhpc=x", args.extra_frontend_args)

    def test_negative_genuine_ghc_flags_unknown_warning(self):
        # Corroboration: GHC itself only warns (never errors) on a
        # genuinely unknown -W flag, so the adapter staying
        # fail-closed there is strictly conservative, never looser
        # than the oracle.
        ghc = _genuine_ghc()
        if ghc is None:
            self.skipTest("no genuine GHC 9.14 frontend available")
        with tempfile.TemporaryDirectory() as tmp:
            proc = _ghc_c(ghc, Path(tmp), "-Wfoo")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("unrecognised", proc.stderr)


if __name__ == "__main__":
    unittest.main()
