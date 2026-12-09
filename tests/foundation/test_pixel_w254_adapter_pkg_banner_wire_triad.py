#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: wire pkg/banner compat into the adapter.

Strategic Pivot Item 3(c): ``~49`` pixel tests die as ``compiler
adapter: unsupported compiler flag ... -package stm`` (likewise
``-package containers`` / ``-package text``), plus ``should_fail``
CLI stderr mismatches where the seam refusal (exit 2) stands in for
GHC's own CLI banners (``unrecognised flag`` / ``on the
commandline: missing argument for flag: -I`` with the ``Usage:``
trailer, exit 1; e.g. ``driver:T12625``).

Fix (adapter seam only; the wrapper seam was wired by w254-06 and the
resident pool/``-Xmx4g`` lanes are untouched):
``scripts/ghc_testsuite_compiler_adapter.py`` consults
``scripts/pixel_pkg_and_banner_compat.py`` so exactly ``stm`` /
``containers`` / ``text`` ride both ``-package`` spellings verbatim
and stage into the package-db env (``GHC_JVM_STAGED_PACKAGES``),
a trailing bare ``-I`` emits GHC's missing-argument banner, and any
otherwise-unknown ``--long`` flag emits GHC's unrecognised-flag
banner -- both via ``GhcCliError`` (exact banner bytes, exit 1, no
adapter prefix). Genuinely unpinned packages, ``-I`` with a value,
joined ``-I<dir>``, bare ``--``, and single-dash unknowns keep the
byte-identical exit-2 lane refusals.

Triad map (INV-QUAL-007):

* regression: the pre-wire adapter (loaded at the pre-wire commit by
  ``git show``, never by hash) refuses the pinned trio with
  ``unsupported``, refuses trailing ``-I`` / ``--frobnicate`` without
  GHC wording, and has no ``GhcCliError`` seam; genuinely-unpinned
  refusal bytes are identical old-vs-new;
* positive (``+``): the pinned trio rides both spellings (order and
  repeats kept, mixed with blessed units), stages sorted-colon-joined
  into the child env (``compiler_environment`` preserves the key),
  banners match GHC byte for byte (British spelling, ``Usage:``
  trailer), and ``render_cli_error`` / ``main`` map them to exit 1
  with no adapter prefix;
* negative (``-``): every unpinned/malformed package (``boguspkg``,
  ``base``, ``Stm``, ``stm ``, missing value, ``-package-db``
  neighbors), every lane refusal (``-bogus-new-flag``, ``-Wfoo``,
  ``-fasm``, ``-M``, ``--backpack``, ``-I`` with a value, bare
  ``--``), and every staging-smuggling shape fail closed with the
  exact old ``unsupported`` refusal or ``cannot satisfy`` wording --
  never a banner, never silent staging, never a mutated input.

Stdlib only, no toolchain: the adapter and compat modules are
exercised in-process with synthetic argv/env.
"""

from __future__ import annotations

import importlib.util as _ilu
import io
import subprocess
import sys
import unittest
from contextlib import redirect_stderr
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter
import pixel_pkg_and_banner_compat as compat

#: The pre-wire commit: the adapter below it knows neither the pinned
#: trio nor the banner seam (failing-first proof loads it by content).
_PRE_WIRE_COMMIT = "4dbe636bb"

TRAILER = "Usage: For basic information, try the `--help' option."

MISSING_I_BANNER = (
    "ghc: on the commandline: missing argument for flag: -I\n" + TRAILER)
UNKNOWN_FROBNICATE_BANNER = (
    "ghc: unrecognised flag: --frobnicate\n" + TRAILER)


def _adapter_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w254_pre_wire_adapter"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(src, "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


def _fake_target():
    return adapter.InstalledTarget(
        compiler=Path("/nonexistent-bin/bin/jvm-unknown-java25-ghc"),
        prefix=Path("/nonexistent-bin"),
        java_home=Path("/nonexistent-jdk"),
        ghc_version="9.14", compiler_sha256="0" * 64,
        index_sha256="0" * 64, java_version="25.0.0")


class WireRegressionTest(unittest.TestCase):
    """Pre-wire contract witness plus byte-identical fallback proof."""

    def test_regression_pinned_trio_refused_before_wire(self):
        try:
            old = _adapter_at(_PRE_WIRE_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        for unit in ("stm", "containers", "text"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(old.AdapterError, "unsupported"):
                        old.compile_arguments(["-c", "M.hs", *argv])

    def test_regression_no_banner_seam_before_wire(self):
        try:
            old = _adapter_at(_PRE_WIRE_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        self.assertFalse(hasattr(old, "GhcCliError"))
        self.assertFalse(hasattr(old, "render_cli_error"))
        with self.assertRaisesRegex(
                old.AdapterError, r"unsupported compiler flag '-I'"):
            old.compile_arguments(["-c", "M.hs", "-I"])
        with self.assertRaisesRegex(
                old.AdapterError, r"unsupported compiler flag '--frobnicate'"):
            old.compile_arguments(["-c", "M.hs", "--frobnicate"])

    def test_regression_genuinely_unpinned_refusals_byte_identical(self):
        # The fallback contract is frozen: every refusal below must
        # read byte-identical old-vs-new (the trio is the ONLY
        # behavior delta in this slice).
        try:
            old = _adapter_at(_PRE_WIRE_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        cases = [
            ["-c", "M.hs", "-package", "foo"],
            ["-c", "M.hs", "-package=boguspkg"],
            ["-c", "M.hs", "-package", "base"],
            ["-c", "M.hs", "-package", "array"],
            ["-c", "M.hs", "-package", "containers-0.8"],
            ["-c", "M.hs", "-package", "Stm"],
            ["-c", "M.hs", "-package"],
            ["-c", "M.hs", "-package="],
            ["-c", "M.hs", "-package-db", "d"],
            ["-c", "M.hs", "-package-id", "stm"],
            ["-c", "M.hs", "-hide-package", "stm"],
            ["-c", "M.hs", "-bogus-new-flag"],
            ["-c", "M.hs", "-Wfoo"],
            ["-c", "M.hs", "-fasm"],
            ["-o", "prog", "Main.hs", "-I", "include"],
            ["-c", "M.hs", "--backpack"],
        ]
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaises(old.AdapterError) as old_ctx:
                    old.compile_arguments(list(argv))
                with self.assertRaises(adapter.AdapterError) as new_ctx:
                    adapter.compile_arguments(list(argv))
                self.assertEqual(str(new_ctx.exception), str(old_ctx.exception))


class WirePositiveTest(unittest.TestCase):
    """Pinned units ride and stage; banners match GHC byte for byte."""

    def test_positive_pinned_trio_rides_both_spellings(self):
        for unit in ("stm", "containers", "text"):
            with self.subTest(unit=unit):
                self.assertEqual(
                    adapter.compile_arguments(["-c", "M.hs", "-package", unit]),
                    ["-O0", "-c", "M.hs", "-package", unit])
                self.assertEqual(
                    adapter.compile_arguments(["-c", "M.hs", "-package=" + unit]),
                    ["-O0", "-c", "M.hs", "-package=" + unit])

    def test_positive_trio_order_repeats_and_blessed_mix(self):
        forwarded = adapter.compile_arguments(
            ["-c", "M.hs", "-package", "stm", "-package=containers",
             "-package", "stm", "-package", "template-haskell",
             "-package=text"])
        self.assertEqual(
            forwarded,
            ["-O0", "-c", "M.hs", "-package", "stm",
             "-package=containers", "-package", "stm",
             "-package", "template-haskell", "-package=text"])

    def test_positive_staged_env_sorted_colon_joined(self):
        forwarded = adapter.compile_arguments(
            ["-c", "M.hs", "-package", "stm", "-package=containers",
             "-package", "text", "-package", "stm"])
        env = {"HOME": "/owned/home"}
        staged = compat.stage_package_env(
            compat.parse_package_argv(forwarded), env)
        self.assertEqual(
            staged,
            {"HOME": "/owned/home",
             compat.STAGED_PACKAGES_ENV: "containers:stm:text"})
        self.assertEqual(env, {"HOME": "/owned/home"})
        cleared = compat.stage_package_env(
            compat.parse_package_argv(["-c", "M.hs"]), staged)
        self.assertNotIn(compat.STAGED_PACKAGES_ENV, cleared)

    def test_positive_compiler_environment_preserves_staged_key(self):
        staged = {compat.STAGED_PACKAGES_ENV: "containers:stm:text"}
        clean = adapter.compiler_environment(dict(staged), _fake_target())
        self.assertEqual(clean[compat.STAGED_PACKAGES_ENV],
                         "containers:stm:text")

    def test_positive_banners_match_ghc_byte_for_byte(self):
        with self.assertRaises(adapter.GhcCliError) as ctx:
            adapter.compile_arguments(["-c", "M.hs", "-I"])
        self.assertEqual(str(ctx.exception), MISSING_I_BANNER)
        self.assertEqual(str(ctx.exception),
                         compat.missing_arg_banner("-I"))
        with self.assertRaises(adapter.GhcCliError) as ctx:
            adapter.compile_arguments(["-c", "M.hs", "--frobnicate"])
        self.assertEqual(str(ctx.exception), UNKNOWN_FROBNICATE_BANNER)
        self.assertEqual(str(ctx.exception),
                         compat.unknown_flag_banner("--frobnicate"))
        self.assertIn("unrecognised flag", str(ctx.exception))
        self.assertNotIn("unrecognized", str(ctx.exception))

    def test_positive_error_mapping_exit_codes(self):
        self.assertTrue(issubclass(adapter.GhcCliError, adapter.AdapterError))
        code, text = adapter.render_cli_error(
            adapter.GhcCliError(UNKNOWN_FROBNICATE_BANNER))
        self.assertEqual(code, 1)
        self.assertEqual(text, UNKNOWN_FROBNICATE_BANNER + "\n")
        self.assertNotIn("adapter", text)
        code, text = adapter.render_cli_error(
            adapter.AdapterError("unsupported compiler flag '-Wfoo'"))
        self.assertEqual(code, 2)
        self.assertEqual(
            text, "ghc-testsuite compiler adapter: "
            "unsupported compiler flag '-Wfoo'\n")

    def test_positive_main_emits_banner_with_exit_1(self):
        for argv, banner in ((["-c", "M.hs", "--frobnicate"],
                              UNKNOWN_FROBNICATE_BANNER),
                             (["-c", "M.hs", "-I"], MISSING_I_BANNER)):
            with self.subTest(argv=argv):
                stderr = io.StringIO()
                with redirect_stderr(stderr), \
                        mock.patch.object(adapter, "load_target",
                                          return_value=_fake_target()):
                    self.assertEqual(adapter.main(list(argv), {}), 1)
                self.assertEqual(stderr.getvalue(), banner + "\n")


class WireNegativeTest(unittest.TestCase):
    """Unpinned and lane shapes fail closed with the exact old refusal."""

    def test_negative_unpinned_packages_refuse_unsupported(self):
        for unit in ("boguspkg", "base", "process", "array", "binary",
                     "deepseq", "mtl", "pretty", "transformers",
                     "Stm", "stm ", "", "stm\n", "-stm",
                     "containers-0.8", "stm-2.5"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(
                            adapter.AdapterError, "unsupported"):
                        adapter.compile_arguments(["-c", "M.hs", *argv])
                    # Never bannerized: the GHC wording is reserved
                    # for the CLI-shaped failures above.
                    try:
                        adapter.compile_arguments(["-c", "M.hs", *argv])
                    except adapter.GhcCliError as exc:
                        self.fail("unpinned unit bannerized: %r" % (exc,))
                    except adapter.AdapterError:
                        pass
        for argv in (["-package"], ["-package="], ["-package-db", "d"],
                     ["-package-id", "stm"], ["-hide-package", "stm"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-c", "M.hs", *argv])

    def test_negative_lane_refusals_keep_exit_2_shape(self):
        for argv in (["-c", "M.hs", "-bogus-new-flag"],
                     ["-c", "M.hs", "-Wfoo"],
                     ["-c", "M.hs", "-Werror=foo"],
                     ["-c", "M.hs", "-Wwarn=x-mostly-harmless"],
                     ["-c", "M.hs", "-fasm"],
                     ["-c", "M.hs", "-M"],
                     ["-c", "M.hs", "--backpack"],
                     ["-c", "M.hs", "--"],
                     ["-o", "prog", "Main.hs", "-I", "include"],
                     ["-c", "M.hs", "-Iinclude"],
                     ["-o", "prog", "Main.hs", "-package-db", "db"]):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        adapter.AdapterError, "unsupported"):
                    adapter.compile_arguments(list(argv))

    def test_negative_staging_never_invents_or_mutates(self):
        with self.assertRaisesRegex(compat.PackageRefusal, "cannot satisfy"):
            compat.stage_package_env(["boguspkg"], {})
        with self.assertRaisesRegex(compat.PackageRefusal,
                                     "missing argument for flag"):
            compat.parse_package_argv(["-c", "-package"])
        # Staging records exactly the passed units (sorted,
        # colon-joined): it replaces, never merges, and never mutates
        # the input.
        env = {"HOME": "/owned/home",
               compat.STAGED_PACKAGES_ENV: "containers:stm"}
        staged = compat.stage_package_env(["text"], env)
        self.assertEqual(env[compat.STAGED_PACKAGES_ENV],
                         "containers:stm")
        self.assertEqual(staged, {"HOME": "/owned/home",
                                  compat.STAGED_PACKAGES_ENV: "text"})

    def test_negative_banner_never_prefixes_or_drops(self):
        code, text = adapter.render_cli_error(
            adapter.GhcCliError(MISSING_I_BANNER))
        self.assertEqual((code, text), (1, MISSING_I_BANNER + "\n"))
        self.assertNotIn("unsupported", text)
        self.assertFalse(text.endswith("\n\n"))


if __name__ == "__main__":
    unittest.main()
