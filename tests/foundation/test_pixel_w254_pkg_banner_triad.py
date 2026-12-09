#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for Pixel Item 3(c) (w254).

Failing-first: ``~49`` pixel tests die as ``compiler adapter:
unsupported compiler flag ... -package stm`` (likewise
``-package containers`` / ``-package text``), surfacing downstream as
``Could not load module Data.Map`` / ``Data.IntMap`` (containers) and
unresolved STM/Text imports, plus ``should_fail`` CLI stderr
mismatches where the seam refusal (``... unsupported compiler flag
...``, exit 2) stands in for GHC's own CLI banners
(``unrecognised flag``, ``on the commandline: missing argument for
flag: -I`` with the ``Usage:`` trailer, exit 1; e.g.
``driver:T12625``).

Fix (owned paths only): new ``scripts/pixel_pkg_and_banner_compat.py``
owns the pinned ``stm``/``containers``/``text`` table with the real
exposed modules evidencing resolution, clean staging into the
package-db env (``stage_package_env``), and genuine GHC-matching CLI
banners; ``scripts/ghc_testsuite_target_wrapper.py`` consults it so
its ``UNSUPPORTED`` first line stays byte-identical while
usage-shaped refusals additionally carry GHC's ``Usage:`` trailer.
The adapter is deliberately untouched (slot-02/03 own it): the
regression leg pins its historical refusal at the pre-change commit
as the seam boundary.

Triad mapping:

* regression: the helper module is absent at the pre-change commit
  (failing-first proof) and the historical adapter refuses
  ``-package stm`` / ``containers`` / ``text`` with ``unsupported``;
  the wrapper's ``UNSUPPORTED`` marker and exit-2 contract are intact.
* positive (+): pinned units resolve (clauses, exposed modules incl.
  ``Data.Map``/``Data.IntMap``/``Control.Concurrent.STM``/``Data.Text``,
  reverse owner lookup, argv parsing, env staging) and the banners
  match GHC byte for byte, live through the wrapper seam.
* negative (-): every unpinned/malformed package (``boguspkg``,
  ``base``, ``Stm``, ``containers-0.8``, missing value, ``-package-db``
  neighbors) and every non-usage wrapper refusal fails closed with
  GHC's ``cannot satisfy`` wording / single-line ``UNSUPPORTED`` and
  no invented acceptance.
"""

from __future__ import annotations

import importlib.util as _ilu
import io
import subprocess
import sys
import unittest
from contextlib import redirect_stderr
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_target_wrapper as wrapper
import pixel_pkg_and_banner_compat as compat

_PRE_CHANGE_COMMIT = "6d9448030"

TRAILER = "Usage: For basic information, try the `--help' option."


def _adapter_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w254_pre_adapter"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(src, "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


class PkgBannerRegressionTest(unittest.TestCase):
    def test_regression_helper_absent_before_fix(self):
        try:
            proc = subprocess.run(
                ["git", "show",
                 "%s:scripts/pixel_pkg_and_banner_compat.py" % _PRE_CHANGE_COMMIT],
                capture_output=True, cwd=str(REPO))
        except OSError as exc:
            self.skipTest("git unavailable: %s" % exc)
        self.assertNotEqual(
            proc.returncode, 0,
            "helper must be new in this slice (failing-first proof)")

    def test_regression_adapter_refused_pkgs_before_fix(self):
        try:
            old = _adapter_at(_PRE_CHANGE_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for unit in ("stm", "containers", "text"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(old.AdapterError, "unsupported"):
                        old.compile_arguments(["-c", "M.hs", *argv])

    def test_regression_wrapper_marker_and_exit_intact(self):
        stderr = io.StringIO()
        with redirect_stderr(stderr):
            self.assertEqual(wrapper.main([], {}), 2)
        first = stderr.getvalue().splitlines()[0]
        self.assertEqual(
            first,
            "ghc-testsuite-target-wrapper: UNSUPPORTED: "
            "usage: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]")
        self.assertEqual(
            first,
            compat.format_wrapper_refusal(
                "usage: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]"))


class PkgBannerPositiveTest(unittest.TestCase):
    def test_positive_pinned_units_resolve(self):
        self.assertEqual(
            {u for u in ("stm", "containers", "text")
             if compat.is_pinned_package(u)},
            {"stm", "containers", "text"})
        for unit in ("stm", "containers", "text"):
            with self.subTest(unit=unit):
                self.assertEqual(compat.package_clauses(unit),
                                 ["-package", unit])

    def test_positive_exposed_modules_evidencing_resolution(self):
        mods = compat.exposed_modules("containers")
        self.assertIn("Data.Map", mods)
        self.assertIn("Data.IntMap", mods)
        self.assertIn("Control.Concurrent.STM",
                      compat.exposed_modules("stm"))
        self.assertIn("Control.Concurrent.STM.TVar",
                      compat.exposed_modules("stm"))
        self.assertIn("Data.Text", compat.exposed_modules("text"))
        self.assertEqual(compat.module_owner("Data.Map"), "containers")
        self.assertEqual(compat.module_owner("Data.IntMap"), "containers")
        self.assertEqual(compat.module_owner("Control.Concurrent.STM"), "stm")
        self.assertEqual(compat.module_owner("Data.Text"), "text")
        self.assertIsNone(compat.module_owner("Data.Map.Foo"))

    def test_positive_argv_parsing_keeps_order_and_repeats(self):
        self.assertEqual(
            compat.parse_package_argv(
                ["-c", "-package", "stm", "-package=containers",
                 "-package", "stm", "M.hs"]),
            ["stm", "containers", "stm"])
        self.assertEqual(compat.parse_package_argv(["-c", "M.hs"]), [])

    def test_positive_stage_package_env(self):
        env = {"HOME": "/owned/home"}
        staged = compat.stage_package_env(["stm", "containers"], env)
        self.assertEqual(staged,
                         {"HOME": "/owned/home",
                          compat.STAGED_PACKAGES_ENV: "containers:stm"})
        self.assertEqual(env, {"HOME": "/owned/home"})
        cleared = compat.stage_package_env(
            [], {**staged, compat.STAGED_PACKAGES_ENV: "stm"})
        self.assertNotIn(compat.STAGED_PACKAGES_ENV, cleared)
        kept = wrapper.child_environment(
            {"HOME": "/h", compat.STAGED_PACKAGES_ENV: "containers:stm"})
        self.assertEqual(kept[compat.STAGED_PACKAGES_ENV], "containers:stm")

    def test_positive_banners_match_ghc_byte_for_byte(self):
        self.assertEqual(
            compat.unknown_flag_banner("--frobnicate"),
            "ghc: unrecognised flag: --frobnicate\n" + TRAILER)
        self.assertEqual(
            compat.missing_arg_banner("-I"),
            "ghc: on the commandline: missing argument for flag: -I\n"
            + TRAILER)
        self.assertEqual(
            compat.unknown_flag_banner("--frobnicate", suggestions=("x",)),
            "ghc: unrecognised flag: --frobnicate\n"
            "did you mean one of:\n  x\n" + TRAILER)

    def test_positive_wrapper_usage_refusal_carries_trailer(self):
        stderr = io.StringIO()
        with redirect_stderr(stderr):
            self.assertEqual(wrapper.main([], {}), 2)
        lines = stderr.getvalue().splitlines()
        self.assertEqual(len(lines), 2)
        self.assertIn("UNSUPPORTED", lines[0])
        self.assertEqual(lines[1], TRAILER)
        self.assertEqual(
            compat.wrapper_refusal_suffix(
                "usage: ghc_testsuite_target_wrapper.py TARGET [PROGRAM_ARG ...]"),
            TRAILER)


class PkgBannerNegativeTest(unittest.TestCase):
    def test_negative_unpinned_packages_refuse(self):
        for unit in ("boguspkg", "base", "process", "Stm", "stm ",
                     "", "-stm", "containers-0.8", "containers\n"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(
                            compat.PackageRefusal, "cannot satisfy"):
                        compat.parse_package_argv(["-c", *argv, "M.hs"])
                    with self.assertRaisesRegex(
                            compat.PackageRefusal, "cannot satisfy"):
                        compat.exposed_modules(unit)
            with self.subTest(unit=unit):
                self.assertFalse(compat.is_pinned_package(unit))
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "missing argument for flag"):
            compat.parse_package_argv(["-c", "-package"])
        with self.assertRaisesRegex(compat.PackageRefusal,
                                    "cannot satisfy"):
            compat.stage_package_env(["boguspkg"], {})

    def test_negative_package_db_neighbors_not_staged(self):
        self.assertEqual(
            compat.parse_package_argv(
                ["-c", "-package-db", "d", "-package-id", "stm",
                 "-hide-package", "stm", "M.hs"]), [])

    def test_negative_banner_spellings_never_american(self):
        banner = compat.unknown_flag_banner("--frobnicate")
        self.assertIn("unrecognised flag: --frobnicate", banner)
        self.assertNotIn("unrecognized", banner)
        self.assertIn("Usage:", compat.missing_arg_banner("-I"))
        self.assertIsNone(compat.wrapper_refusal_suffix(
            "target is not a readable produced executable: ./missing"))
        self.assertIsNone(compat.wrapper_refusal_suffix(
            "effective -M control is unsupported by the packaged runtime"))

    def test_negative_non_usage_refusal_stays_single_line(self):
        stderr = io.StringIO()
        with redirect_stderr(stderr):
            self.assertEqual(wrapper.main(["./missing"], {}), 2)
        lines = stderr.getvalue().splitlines()
        self.assertEqual(len(lines), 1)
        self.assertIn("UNSUPPORTED", lines[0])
        self.assertNotIn("Usage:", stderr.getvalue())
        with self.assertRaises(wrapper.Refused):
            wrapper.translate_rts_args(["+RTS", "-M", "-RTS"])


if __name__ == "__main__":
    unittest.main()
