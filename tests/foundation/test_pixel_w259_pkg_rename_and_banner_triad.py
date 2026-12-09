#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Pixel w259 pkg rename/banner.

Failing-first: Pixel ``junit.xml`` shows ``~50+`` failures rooted in
``scripts/pixel_pkg_and_banner_compat.py``:

* ``PackageRefusal: cannot satisfy -package containers (Data.Map as
  Map, Data.Set)`` (``4x``) and ``cannot satisfy -package ghc
  (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)`` (``3x``): the
  ``-package <unit> (<mod-rename-or-thin-list>)`` shape GHC's
  ``parsePackageFlag`` parses as ``pkg_arg [with] [(renamings)]``;
* ``-package ghc-prim`` (``2x``) / ``-package bytestring`` (``1x``) /
  ``-package template-haskell`` / ``-package ghc`` refused although
  installed in the configured package-db / compiler adapter profile;
* ``~44x`` ``should_fail`` stderr rows differing around
  ``forwards to the real frontend with the other compiler flags.``:
  audited here with no owned-byte change (that sentence matches no
  owned ``scripts/`` seam string) and locked by adapter-parity pins.

Fix (owned paths only): ``scripts/pixel_pkg_and_banner_compat.py``
splits the renaming/thinning suffix (bare unit feeds staging, the
suffix never reaches the env), resolves the blessed boot units
(``ghc-prim``, ``bytestring``, ``template-haskell``, ``ghc``,
``ghc-bignum``) exactly when present in the configured package-db /
adapter profile evidence, and keeps every banner byte-identical to
the pinned GHC ground truth. The adapter is deliberately untouched
(another lane owns it): this triad asserts live read-only parity
with it instead.

Triad mapping:

* regression: the helper at the pre-change commit refuses the
  renaming values and the blessed bare units with ``cannot satisfy``
  and has no ``split_package_value`` / blessed-mirror surface, while
  its banners already match byte-identical old-vs-new (audit locks
  no banner churn);
* positive (``+``): renaming values parse to bare units (both
  ``-package`` spellings, ``with`` keyword, order and repeats kept),
  blessed units resolve (verbatim clauses, real exposed modules,
  reverse owner lookup, sorted-colon-joined staging), narrowed
  ``installed`` evidence (iterable or ``INSTALLED_PACKAGES_ENV``
  snapshot) is honored, and the adapter's live ``compile_arguments``
  / ``GhcCliError`` / ``render_cli_error`` agree exactly (banner
  bytes, exit 1, no adapter prefix);
* negative (``-``): genuinely missing base units
  (``boguspkg``/``base``/``array`` even with a suffix), malformed
  suffixes (unbalanced parens, ``with`` without parens, lowercase
  modules, ``As``, missing alias, trailing comma, NUL smuggling),
  un-evidenced blessed units, and fabricated evidence names all fail
  closed with ``cannot satisfy`` -- never a banner, never silent
  staging, never an invented unit.

Stdlib only, no toolchain: the compat module (live plus loaded at
the pre-change commit by content) and the adapter are exercised
in-process with synthetic argv/env.
"""

from __future__ import annotations

import importlib.util as _ilu
import subprocess
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter
import pixel_pkg_and_banner_compat as compat

#: The pre-fix commit: the helper below it knows neither the
#: renaming suffix nor the blessed boot units (failing-first proof
#: loads it by content, never by hash).
_PRE_FIX_COMMIT = "4b1ce7210"

TRAILER = "Usage: For basic information, try the `--help' option."

CONTAINERS_RENAMED = "containers (Data.Map as Map, Data.Set)"
GHC_RENAMED = "ghc (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)"


def _compat_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/pixel_pkg_and_banner_compat.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w259_pre_compat"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/pixel_pkg_and_banner_compat.py"
    exec(compile(src, "scripts/pixel_pkg_and_banner_compat.py", "exec"),
         mod.__dict__)
    return mod


class PkgRenameRegressionTest(unittest.TestCase):
    def test_regression_renaming_values_refused_before_fix(self):
        try:
            old = _compat_at(_PRE_FIX_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for value in (CONTAINERS_RENAMED, GHC_RENAMED,
                      "ghc (GHC.Types.Unique.FM as Prelude)",
                      "containers with (Data.Map)"):
            for argv in (["-package", value], ["-package=" + value]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(
                            old.PackageRefusal, "cannot satisfy"):
                        old.parse_package_argv(["-c", *argv, "M.hs"])

    def test_regression_blessed_units_refused_before_fix(self):
        try:
            old = _compat_at(_PRE_FIX_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for unit in ("ghc-prim", "bytestring", "template-haskell",
                     "ghc", "ghc-bignum"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(
                            old.PackageRefusal, "cannot satisfy"):
                        old.parse_package_argv(["-c", *argv, "M.hs"])
                    with self.assertRaisesRegex(
                            old.PackageRefusal, "cannot satisfy"):
                        old.exposed_modules(unit)
            with self.subTest(unit=unit):
                self.assertFalse(old.is_pinned_package(unit))

    def test_regression_new_surface_absent_before_fix(self):
        try:
            old = _compat_at(_PRE_FIX_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for name in ("split_package_value", "is_blessed_boot_unit",
                     "is_resolvable_unit", "ADAPTER_BLESSED_UNITS",
                     "INSTALLED_PACKAGES_ENV"):
            with self.subTest(name=name):
                self.assertFalse(hasattr(old, name),
                                 "new surface must postdate the fix")

    def test_regression_banners_byte_identical_old_vs_new(self):
        # The w259 banner audit changes no owned byte: both banners
        # render identically at the pre-fix commit and now.
        try:
            old = _compat_at(_PRE_FIX_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        self.assertEqual(old.unknown_flag_banner("--frobnicate"),
                         compat.unknown_flag_banner("--frobnicate"))
        self.assertEqual(old.missing_arg_banner("-I"),
                         compat.missing_arg_banner("-I"))
        self.assertEqual(old.GHC_USAGE_TRAILER, compat.GHC_USAGE_TRAILER)


class PkgRenamePositiveTest(unittest.TestCase):
    def test_positive_renaming_values_parse_to_bare_units(self):
        self.assertEqual(
            compat.parse_package_argv(
                ["-c", "-package", CONTAINERS_RENAMED, "M.hs"]),
            ["containers"])
        self.assertEqual(
            compat.parse_package_argv(
                ["-c", "-package=" + GHC_RENAMED, "M.hs"]),
            ["ghc"])
        self.assertEqual(
            compat.parse_package_argv(
                ["-c", "-package", "ghc (GHC.Types.Unique.FM as Prelude)",
                 "-package", "containers with (Data.Map)",
                 "-package", "ghc(GHC.Hs.Type as T)", "M.hs"]),
            ["ghc", "containers", "ghc"])
        # Order and repeats kept, mixed with bare units.
        self.assertEqual(
            compat.parse_package_argv(
                ["-c", "-package", "stm", "-package=" + CONTAINERS_RENAMED,
                 "-package", "stm", "M.hs"]),
            ["stm", "containers", "stm"])
        # Suffix split is exact.
        self.assertEqual(
            compat.split_package_value(CONTAINERS_RENAMED),
            ("containers", " (Data.Map as Map, Data.Set)"))
        self.assertEqual(compat.split_package_value("ghc-prim"),
                         ("ghc-prim", ""))

    def test_positive_blessed_units_resolve_when_installed(self):
        for unit in ("ghc-prim", "bytestring", "template-haskell",
                     "ghc", "ghc-bignum"):
            with self.subTest(unit=unit):
                self.assertTrue(compat.is_blessed_boot_unit(unit))
                self.assertTrue(compat.is_resolvable_unit(unit))
                self.assertEqual(compat.package_clauses(unit),
                                 ["-package", unit])
                self.assertEqual(
                    compat.parse_package_argv(["-package", unit]), [unit])
                self.assertEqual(
                    compat.parse_package_argv(["-package=" + unit]), [unit])
        # Verbatim clauses keep the whole shell word for the frontend.
        self.assertEqual(compat.package_clauses(GHC_RENAMED),
                         ["-package", GHC_RENAMED])
        self.assertEqual(compat.package_clauses(CONTAINERS_RENAMED),
                         ["-package", CONTAINERS_RENAMED])

    def test_positive_exposed_modules_evidence_resolution(self):
        self.assertIn("GHC.Prim", compat.exposed_modules("ghc-prim"))
        self.assertIn("GHC.Types", compat.exposed_modules("ghc-prim"))
        self.assertIn("Data.ByteString",
                      compat.exposed_modules("bytestring"))
        self.assertIn("Language.Haskell.TH",
                      compat.exposed_modules("template-haskell"))
        ghc_mods = compat.exposed_modules("ghc")
        self.assertIn("GHC.Hs.Type", ghc_mods)
        self.assertIn("GHC.Hs.Utils", ghc_mods)
        self.assertIn("GHC.Num.BigNat",
                      compat.exposed_modules("ghc-bignum"))
        # Renaming values evidence their base unit, suffix ignored.
        self.assertEqual(compat.exposed_modules(GHC_RENAMED),
                         compat.exposed_modules("ghc"))
        self.assertEqual(compat.module_owner("GHC.Hs.Type"), "ghc")
        self.assertEqual(compat.module_owner("GHC.Prim"), "ghc-prim")
        self.assertEqual(compat.module_owner("Data.ByteString"),
                         "bytestring")
        self.assertEqual(compat.module_owner("Language.Haskell.TH"),
                         "template-haskell")
        # Pinned evidence is intact.
        self.assertIn("Data.Map", compat.exposed_modules("containers"))
        self.assertEqual(compat.module_owner("Data.Map"), "containers")

    def test_positive_staging_records_bare_units(self):
        staged = compat.stage_package_env(
            compat.parse_package_argv(
                ["-c", "-package", CONTAINERS_RENAMED,
                 "-package", "ghc-prim", "M.hs"]),
            {"HOME": "/owned/home"})
        self.assertEqual(staged, {"HOME": "/owned/home",
                                  compat.STAGED_PACKAGES_ENV:
                                  "containers:ghc-prim"})
        # Narrowed evidence is honored both directly and via env snapshot.
        self.assertEqual(
            compat.parse_package_argv(["-package", "ghc-prim"],
                                      installed={"bytestring", "ghc-prim"}),
            ["ghc-prim"])
        self.assertEqual(
            compat.parse_package_argv(
                ["-package", "ghc-prim"],
                installed={compat.INSTALLED_PACKAGES_ENV:
                           "bytestring:ghc-prim"}),
            ["ghc-prim"])
        self.assertTrue(compat.is_resolvable_unit(
            "ghc-prim", installed={"ghc-prim"}))

    def test_positive_adapter_parity_live(self):
        # Read-only parity: the adapter (owned by another lane) rides
        # the same values verbatim and renders identical banners.
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-package", CONTAINERS_RENAMED]),
            ["-O0", "-c", "M.hs", "-package", CONTAINERS_RENAMED])
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-package", GHC_RENAMED]),
            ["-O0", "-c", "M.hs", "-package", GHC_RENAMED])
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-package", "ghc-prim",
                 "-package=bytestring"]),
            ["-O0", "-c", "M.hs", "-package", "ghc-prim",
             "-package=bytestring"])

    def test_positive_banner_parity_with_adapter(self):
        with self.assertRaises(adapter.GhcCliError) as ctx:
            adapter.compile_arguments(["-c", "M.hs", "--frobnicate"])
        self.assertEqual(str(ctx.exception),
                         compat.unknown_flag_banner("--frobnicate"))
        with self.assertRaises(adapter.GhcCliError) as ctx:
            adapter.compile_arguments(["-c", "M.hs", "-I"])
        self.assertEqual(str(ctx.exception),
                         compat.missing_arg_banner("-I"))
        code, text = adapter.render_cli_error(
            adapter.GhcCliError(compat.unknown_flag_banner("--frobnicate")))
        self.assertEqual(code, 1)
        self.assertEqual(text,
                         compat.unknown_flag_banner("--frobnicate") + "\n")
        self.assertNotIn("adapter", text)


class PkgRenameNegativeTest(unittest.TestCase):
    def test_negative_missing_base_never_resolves(self):
        for value in ("boguspkg (Data.Map as Map)",
                      "base (Data.Map)",
                      "array (Data.Array)",
                      "boguspkg",
                      "base",
                      "Stm",
                      "GHC-PRIM",
                      "containers-0.8"):
            for argv in (["-package", value], ["-package=" + value]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(
                            compat.PackageRefusal, "cannot satisfy"):
                        compat.parse_package_argv(["-c", *argv, "M.hs"])
                    with self.assertRaisesRegex(
                            compat.PackageRefusal, "cannot satisfy"):
                        compat.exposed_modules(value)
            with self.subTest(value=value):
                self.assertFalse(compat.is_resolvable_unit(value))
                self.assertFalse(compat.is_blessed_boot_unit(value))

    def test_negative_malformed_suffixes_refuse(self):
        for value in ("containers (Data.Map",      # unbalanced open
                      "containers Data.Map)",      # unbalanced close
                      "containers ((Data.Map))",   # doubled paren
                      "containers with Data.Map",  # with without parens
                      "containers (data.Map)",     # lowercase module
                      "containers (Data.map)",     # lowercase component
                      "containers (Data.Map As M)",  # capital As
                      "containers (Data.Map as)",  # missing alias
                      "containers (Data.Map,)",   # trailing comma
                      "containers (,Data.Map)",   # leading comma
                      "containers (Data.Map as  )",  # alias dropped
                      "containers\t(Data.Map)",  # TAB smuggling
                      "containers (Data.Map\n)",  # newline smuggling
                      "containers\0(Data.Map)",   # NUL smuggling
                      "",
                      " ",
                      "(Data.Map)",
                      " containers",
                      "stm "):
            for argv in (["-package", value], ["-package=" + value]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(
                            compat.PackageRefusal, "cannot satisfy"):
                        compat.parse_package_argv(["-c", *argv, "M.hs"])
            with self.subTest(value=value):
                self.assertFalse(compat.is_resolvable_unit(value))

    def test_negative_unenvidenced_blessed_refuses(self):
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "cannot satisfy"):
            compat.parse_package_argv(["-package", "ghc-prim"],
                                      installed={"bytestring"})
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "cannot satisfy"):
            compat.parse_package_argv(
                ["-package", "ghc-prim"],
                installed={compat.INSTALLED_PACKAGES_ENV: "bytestring"})
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "cannot satisfy"):
            compat.exposed_modules("ghc", installed=set())
        self.assertFalse(compat.is_resolvable_unit(
            "template-haskell", installed=set()))
        # Fabricated evidence names are dropped, never honored.
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "cannot satisfy"):
            compat.parse_package_argv(["-package", "boguspkg"],
                                      installed={"boguspkg"})
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "cannot satisfy"):
            compat.stage_package_env(["boguspkg"], {},
                                     installed={"boguspkg"})

    def test_negative_missing_value_and_lane_neighbors(self):
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "missing argument for flag"):
            compat.parse_package_argv(["-c", "-package"])
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "cannot satisfy"):
            compat.parse_package_argv(["-c", "-package="])
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "cannot satisfy"):
            compat.stage_package_env(["boguspkg"], {})
        # Package-db neighbors still never match the exact prefix.
        self.assertEqual(
            compat.parse_package_argv(
                ["-c", "-package-db", "d", "-package-id", "ghc-prim",
                 "-hide-package", "ghc-prim", "M.hs"]), [])

    def test_negative_banner_spellings_and_refusal_shape(self):
        banner = compat.unknown_flag_banner("--frobnicate")
        self.assertIn("unrecognised flag: --frobnicate", banner)
        self.assertNotIn("unrecognized", banner)
        self.assertIn("Usage:", compat.missing_arg_banner("-I"))
        # The pinned trio keeps its exact meaning: blessed units are
        # resolvable but never pinned (the adapter stages pinned only).
        for unit in ("ghc-prim", "bytestring", "template-haskell",
                     "ghc", "ghc-bignum"):
            with self.subTest(unit=unit):
                self.assertFalse(compat.is_pinned_package(unit))
        for unit in ("stm", "containers", "text"):
            with self.subTest(unit=unit):
                self.assertTrue(compat.is_pinned_package(unit))
                self.assertFalse(compat.is_blessed_boot_unit(unit))


if __name__ == "__main__":
    unittest.main()
