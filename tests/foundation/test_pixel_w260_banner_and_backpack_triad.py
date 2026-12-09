#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Pixel w260 banner parity.

Failing-first: ``pixel-out/temurin-jar/junit.xml`` (temurin-jar) shows
``should_fail`` stderr rows differing on four owned shapes in
``scripts/pixel_pkg_and_banner_compat.py``:

* ``44x`` rows ending in ``forwards to the real frontend with the
  other compiler flags.`` -- the frontend's own usage banner
  (``unknown or incomplete flag: -g3`` + lowercase ``usage: ...``,
  e.g. ``T21152`` / ``multipleHomeUnits*``) is seam chrome, yet no
  owned helper names it: ``wrapper_refusal_suffix`` returns ``None``
  (no GHC ``Usage:`` trailer) and nothing guards it out of the
  real-diagnostic classifiers;
* ``-Wfoobar`` (``driver:T11429a/b/c``): GHC's genuine
  ``on the commandline: warning:/error: [GHC-93741] ...``
  ``unrecognised warning flag: -Wfoobar`` diagnostic classifies
  ``False`` on every owned helper, so a consumer can mistake a real
  GHC bytes for seam chrome (the adapter's ``unsupported compiler
  flag '-Wfoobar'`` exit-2 refusal stands in for exit 0/1);
* ``-trust`` / ``-fpackage-trust`` (``safeHaskell/check`` /
  ``flags`` rows): bare ``-trust``/``-distrust`` missing-argument
  shape and the ``[GHC-83552] -fpackage-trust ignored`` warning are
  genuine ``on the commandline:`` diagnostics -- the latter also
  classifies ``False`` today;
* ``-package pkg (Mod as Alias)`` edges (``package01*``/``package09e``):
  no owned helper exposes the validated alias bindings, so the
  duplicate-alias ambiguity (``Data.Map as M, Data.Set as M``) and
  the frontend's ``Can't parse package flag:`` refusal (prime
  aliases, w258-admitted at the seam) have no classification.

Fix (owned paths only): command-line-located GHC diagnostics
(``[GHC-93741]`` unrecognised warning flags, any ``on the
commandline: [GHC-NNNNN]`` line, ``Can't parse package flag:``)
classify as real diagnostics that pass through byte-identical; a
genuine ``unrecognised_warning_flag_banner`` renderer matches the
pinned GHC bytes; the frontend usage banner is named
(:data:`FRONTEND_USAGE_MARKER` / :func:`is_frontend_usage_banner`),
never a real diagnostic, and earns the GHC ``Usage:`` trailer via
:func:`wrapper_refusal_suffix`; :func:`package_alias_bindings` /
:func:`duplicate_package_aliases` expose the renaming surface
(the frontend still owns the genuine ambiguity/parse verdicts).
Genuine errors keep failing closed: partial banners, American
spellings, non-``-W`` renderer inputs, malformed package values and
transport refusals never classify, never earn a trailer, never stage.

Triad mapping:

* regression: the helper at the pre-fix commit classifies the
  ``-Wfoobar`` / ``-fpackage-trust ignored`` / ``Can't parse package
  flag`` texts ``False``, has none of the new surface, and returns
  no trailer for the frontend usage banner (loaded by content via
  ``git show``, never ``git log -S``);
* positive (``+``): exact GHC banner bytes (warning and ``-Werror``
  variants, junit-normalised severity-less shape accepted),
  command-line diagnostics and package-parse refusals pass through
  byte-identical, trust missing-argument banners render, alias
  bindings extract (renames, thins, primes, ``with``) and staging
  still records bare units;
* negative (``-``): severity-less fragments without the code/body,
  American ``unrecognized``, partial frontend banners (missing any
  of flag line / ``usage:`` / marker), transport refusals, non-``-W``
  or whitespace-smuggling renderer flags, and malformed package
  values all fail closed.

Stdlib only, no toolchain: the compat module (live plus loaded at
the pre-fix commit by content) is exercised in-process.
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

import pixel_pkg_and_banner_compat as compat

#: The pre-fix commit: the helper below it classifies the w260
#: shapes ``False`` and has none of the new surface.
_PRE_FIX_COMMIT = "e2f0e1748b2323ca8271c57f5a785e1c9040919e"

TRAILER = "Usage: For basic information, try the `--help' option."
MARKER = "forwards to the real frontend with the other compiler flags."

WFOOBAR_WARNING = (
    "on the commandline: warning: [GHC-93741] "
    "[-Wunrecognised-warning-flags]\n"
    "    unrecognised warning flag: -Wfoobar"
)
WFOOBAR_ERROR = (
    "on the commandline: error: [GHC-93741] "
    "[-Wunrecognised-warning-flags, Werror=unrecognised-warning-flags]\n"
    "    unrecognised warning flag: -Wfoobar"
)
# junit-normalised T11429c golden shape (severity word stripped).
WFOOBAR_NORMALISED = (
    "on the commandline: [GHC-93741] "
    "[-Wunrecognised-warning-flags, Werror=unrecognised-warning-flags]\n"
    "    unrecognised warning flag: -Wfoobar"
)
TRUST_IGNORED = (
    "on the commandline: warning: [GHC-83552]\n"
    "    -fpackage-trust ignored; must be specified with a Safe "
    "Haskell flag\ncompilation IS NOT required"
)
CANT_PARSE_PACKAGE = (
    "<command line>: Can't parse package flag: "
    "containers (Data.Map as Map')"
)
FRONTEND_USAGE = (
    "unknown or incomplete flag: -g3\n"
    "usage: jvm-unknown-java25-ghc [SRC] [-o OUT] [GHC-FLAGS] "
    "[--help] [--version]\n"
    "  -global-package-db, -user-package-db and -hide-all-packages "
    "are\n  forwards to the real frontend with the other compiler "
    "flags.\n"
)


def _compat_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/pixel_pkg_and_banner_compat.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w260_pre_compat"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/pixel_pkg_and_banner_compat.py"
    exec(compile(src, "scripts/pixel_pkg_and_banner_compat.py", "exec"),
         mod.__dict__)
    return mod


class BannerRegressionTest(unittest.TestCase):
    def test_regression_w260_shapes_misclassified_before_fix(self):
        try:
            old = _compat_at(_PRE_FIX_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for text in (WFOOBAR_WARNING, WFOOBAR_ERROR, TRUST_IGNORED,
                     CANT_PARSE_PACKAGE):
            with self.subTest(text=text[:40]):
                self.assertFalse(old.is_real_ghc_diagnostic(text))
        with self.subTest(shape="frontend-usage-trailer"):
            self.assertIsNone(
                old.wrapper_refusal_suffix(FRONTEND_USAGE))

    def test_regression_new_surface_absent_before_fix(self):
        try:
            old = _compat_at(_PRE_FIX_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for name in ("unrecognised_warning_flag_banner",
                     "is_unrecognised_warning_flag_text",
                     "is_commandline_diagnostic_text",
                     "is_package_flag_parse_error_text",
                     "is_frontend_usage_banner", "FRONTEND_USAGE_MARKER",
                     "package_alias_bindings",
                     "duplicate_package_aliases", "TRUST_FLAG_NAMES"):
            with self.subTest(name=name):
                self.assertFalse(hasattr(old, name),
                                 "new surface must postdate the fix")


class BannerPositiveTest(unittest.TestCase):
    def test_positive_wfoobar_banner_bytes(self):
        self.assertEqual(
            compat.unrecognised_warning_flag_banner("-Wfoobar"),
            WFOOBAR_WARNING)
        self.assertEqual(
            compat.unrecognised_warning_flag_banner("-Wfoobar",
                                                    error=True),
            WFOOBAR_ERROR)
        for text in (WFOOBAR_WARNING, WFOOBAR_ERROR, WFOOBAR_NORMALISED):
            with self.subTest(text=text[:40]):
                self.assertTrue(
                    compat.is_unrecognised_warning_flag_text(text))
                self.assertTrue(compat.is_commandline_diagnostic_text(text))
                self.assertTrue(compat.is_real_ghc_diagnostic(text))
                self.assertEqual(
                    compat.passthrough_stderr(text.encode("utf-8")),
                    text.encode("utf-8"))

    def test_positive_trust_and_package_parse_diagnostics(self):
        self.assertTrue(compat.is_commandline_diagnostic_text(TRUST_IGNORED))
        self.assertTrue(compat.is_real_ghc_diagnostic(TRUST_IGNORED))
        self.assertTrue(
            compat.is_package_flag_parse_error_text(CANT_PARSE_PACKAGE))
        self.assertTrue(compat.is_real_ghc_diagnostic(CANT_PARSE_PACKAGE))
        for flag in ("-trust", "-distrust"):
            with self.subTest(flag=flag):
                banner = compat.missing_arg_banner(flag)
                self.assertEqual(
                    banner,
                    "ghc: on the commandline: missing argument for "
                    "flag: %s\n%s" % (flag, TRAILER))
                self.assertTrue(compat.is_ghc_cli_banner_text(banner))
                self.assertIn(flag, compat.TRUST_FLAG_NAMES)
        self.assertFalse(
            compat.is_unrecognised_warning_flag_text(TRUST_IGNORED))

    def test_positive_frontend_usage_banner_named_not_real(self):
        self.assertEqual(compat.FRONTEND_USAGE_MARKER, MARKER)
        self.assertTrue(compat.is_frontend_usage_banner(FRONTEND_USAGE))
        self.assertTrue(compat.is_frontend_usage_banner(
            FRONTEND_USAGE.encode("utf-8")))
        # Seam chrome: never a real GHC diagnostic, even though the
        # banner carries a usage body.
        self.assertFalse(compat.is_real_ghc_diagnostic(FRONTEND_USAGE))
        # ...but the wrapper refusal earns GHC's Usage trailer.
        self.assertEqual(compat.wrapper_refusal_suffix(FRONTEND_USAGE),
                         TRAILER)
        self.assertEqual(compat.wrapper_refusal_suffix(
            "usage: ghc_testsuite_target_wrapper.py TARGET ..."),
            TRAILER)

    def test_positive_package_alias_bindings(self):
        self.assertEqual(
            compat.package_alias_bindings(
                "containers (Data.Map as Map, Data.Set)"),
            (("Data.Map", "Map"), ("Data.Set", "Data.Set")))
        self.assertEqual(
            compat.package_alias_bindings(
                "ghc (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)"),
            (("GHC.Hs.Type", "GHC.Hs.MyTypes"),
             ("GHC.Hs.Utils", "GHC.Hs.Utils")))
        self.assertEqual(
            compat.package_alias_bindings(
                "containers with (Data.Map' as Prelude)"),
            (("Data.Map'", "Prelude"),))
        self.assertEqual(compat.package_alias_bindings("containers ()"), ())
        self.assertEqual(compat.package_alias_bindings("ghc-prim"), ())
        self.assertEqual(
            compat.duplicate_package_aliases(
                "containers (Data.Map as M, Data.Set as M)"), ("M",))
        self.assertEqual(
            compat.duplicate_package_aliases(
                "containers (Data.Map as Map, Data.Set)"), ())
        # Staging still records only the bare unit.
        self.assertEqual(
            compat.parse_package_argv(
                ["-package=containers (Data.Map as M, Data.Set as M)"]),
            ["containers"])


class BannerNegativeTest(unittest.TestCase):
    def test_negative_fragments_never_classify(self):
        for text in (
                "unrecognised warning flag: -Wfoobar",
                "on the commandline: warning: [GHC-93741]",
                "on the commandline: warning: [GHC-93741] "
                "[-Wunrecognised-warning-flags]\n"
                "    something else entirely",
                "on the commandline: warning: [GHC-93741] "
                "[-Wunrecognised-warning-flags]\n"
                "    unrecognized warning flag: -Wfoobar",
                "on the commandline: [GHC-99999]\n    hello",
                "Can't parse package flag",
                "<command line>: Can't parse package flags: x",
                "",
        ):
            with self.subTest(text=text[:50]):
                self.assertFalse(
                    compat.is_unrecognised_warning_flag_text(text))
                self.assertFalse(
                    compat.is_package_flag_parse_error_text(text))
                self.assertFalse(compat.is_real_ghc_diagnostic(text))
        # A bare commandline code line alone is not 93741-shaped.
        self.assertFalse(compat.is_unrecognised_warning_flag_text(
            TRUST_IGNORED))

    def test_negative_partial_frontend_usage_never_named(self):
        for text in (
                "unknown or incomplete flag: -g3\n"
                "usage: jvm-ghc [SRC]\n  no trailing marker here\n",
                "usage: jvm-ghc [SRC]\n  forwards to the real "
                "frontend with the other compiler flags.\n",
                "unknown or incomplete flag: -g3\n"
                "  forwards to the real frontend with the other "
                "compiler flags.\n",
                "unknown or incomplete flag: -g3\n"
                "Usage: For basic information, try the `--help' "
                "option.\n  forwards to the real frontend with "
                "the other compiler flags.\n",
        ):
            with self.subTest(text=text[:40]):
                self.assertFalse(compat.is_frontend_usage_banner(text))
                # A leading ``usage:`` keeps the pre-existing wrapper
                # trailer lane; every other partial shape earns none.
                if text.startswith("usage:"):
                    self.assertEqual(
                        compat.wrapper_refusal_suffix(text), TRAILER)
                else:
                    self.assertIsNone(compat.wrapper_refusal_suffix(text))
        # Transport/JDK refusals keep the bare UNSUPPORTED line.
        for msg in ("no java home", "target jar missing",
                    compat.format_wrapper_refusal("nope")):
            with self.subTest(msg=msg[:30]):
                self.assertIsNone(compat.wrapper_refusal_suffix(msg))

    def test_negative_renderer_inputs_fail_closed(self):
        for flag in ("-foobar", "--frobnicate", "-W", "-Wfoo bar",
                     "-Wfoo\nbar", "-Wfoo\0bar", "", "Wfoobar", 42):
            with self.subTest(flag=flag):
                with self.assertRaises(ValueError):
                    compat.unrecognised_warning_flag_banner(flag)  # type: ignore[arg-type]

    def test_negative_package_bindings_malformed_refuse(self):
        for value in ("containers (Data.Map", "containers (data.Map)",
                      "containers (Data.Map as)", "boguspkg (Data.Map)",
                      "", " containers", None):
            with self.subTest(value=value):
                with self.assertRaisesRegex(compat.PackageRefusal,
                                            "cannot satisfy"):
                    compat.package_alias_bindings(value)
        # Duplicate aliases extract exactly; the frontend verdict is
        # never invented here (no cannot-satisfy staging refusal).
        self.assertEqual(
            compat.package_alias_bindings(
                "containers (Data.Map as M, Data.Set as M)"),
            (("Data.Map", "M"), ("Data.Set", "M")))


if __name__ == "__main__":
    unittest.main()
