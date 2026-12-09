#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: w255 adapter flag gaps.

Pixel temurin-jar runs kept dying in the compiler-adapter seam on four
real upstream GHC CLI families this slice handles cleanly:

* ``-package`` module-reexport suffixes (``package`` suite:
  ``-package "containers (Data.Map as Map, Data.Set)"``,
  ``-package "ghc (GHC.Hs.Type as GHC.Hs.MyTypes, GHC.Hs.Utils)"``,
  ``-package "ghc (GHC.Types.Unique.FM as Prelude)"``): the value is a
  bare unit plus GHC's optional ``[with] [(renamings)]`` suffix (see
  Note [Adapter package renaming suffix]). The unit gate is unchanged
  (blessed units plus the pinned w254 trio); the suffix is grammar,
  never a per-test module list, and the pinned frontend validates every
  mentioned module loudly. Bare units stage into
  ``GHC_JVM_STAGED_PACKAGES`` exactly as before (suffix stripped).
* Safe Haskell trust flags (``safeHaskell/flags`` ``SafeFlags20``
  ``compile ['-trust base']`` and the ``safeHaskell/check``
  ``multi_compile`` lanes): ``-trust`` / ``-distrust`` ride in space
  and ``=``-joined form under pair-lane hygiene, ``-fpackage-trust``
  and ``-distrust-all-packages`` ride as exact spellings (see Note
  [Adapter Safe Haskell trust flags]); the pinned frontend validates
  every value loudly.
* ``-fdistinct-constructor-tables`` (``rts/ipe`` ``T24005``,
  ``profiling`` should_run rows): one exact ``flagSpec`` codegen
  spelling beside the already-riding ``-finfo-table-map`` (see Note
  [Adapter info-table codegen toggle]). Deliberate invalid-warning
  probes (``-Wfoo`` / ``-Wbar`` / ``-Wfoobar`` in ``driver`` ``T11429`` /
  ``T12056`` / ``T21682``) keep refusing with the byte-identical exit-2
  refusal: there is no warning-emission lane on this seam.
* Multiple-home-unit lanes combining ``-unit @<file>`` with
  ``-i<dir>`` includes and ``-working-dir`` scopes on one ``--make``
  lane: already rode and keeps riding byte-identical; bare ``-i``,
  sourceless ``-unit`` without ``--make``, ``-hidir`` / ``-odir`` /
  ``-D`` / ``-S`` / bare ``@resp`` shapes stay refused.

Triad map (INV-QUAL-007):

* regression: the pre-w255 adapter (loaded at the pre-change commit by
  ``git show``, never by hash) refuses every newly-riding shape with
  ``unsupported`` while the genuinely-unchanged lanes (unknown ``-W``,
  bare ``-i``, sourceless ``-unit``, output-dir/C shapes) read
  byte-identical old-vs-new;
* positive (``+``): renaming suffixes ride in space, ``=``-joined and
  glued spellings (order and repeats kept, mixed with bare units,
  ``with``-keyword and empty-parens forms included), staging records
  bare units only (sorted, colon-joined) without mutating the input;
  trust value flags and both Safe Haskell toggles ride; the
  info-table toggle rides; ``--make -unit @.. -i<dir> -working-dir ..``
  lanes ride end-to-end under the upstream default flags line;
* negative (``-``): every malformed renaming/trust shape (unbalanced
  parens, ``with`` without parens, lowercase/``As``/missing-alias
  modules, unknown units with suffixes, trailing-space units, missing /
  flag-led / blank / NUL values, ``=``-payload escapes on the exact
  toggles, ``-fno-`` polarity guesses) and every preserved lane refusal
  fail closed with the exact ``unsupported`` refusal -- never a banner,
  never silent staging, never a mutated input.

Stdlib only, no toolchain: the adapter and compat modules are
exercised in-process with synthetic argv/env.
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

#: The pre-w255 commit: the adapter below it knows neither the renaming
#: suffix, nor the trust lane, nor the info-table toggle (failing-first
#: proof loads it by content).
_PRE_W255_COMMIT = "ff7ee40af"

#: The upstream default compile line every driver compile carries
#: (``DEFAULT_COMPILER_ALWAYS_FLAGS`` in the runner).
_ALWAYS = ("-dcore-lint -dstg-lint -dcmm-lint -fno-dump-with-ways "
           "-no-user-package-db -rtsopts -fno-warn-missed-specialisations "
           "-fshow-warning-groups -fdiagnostics-color=never "
           "-fno-diagnostics-show-caret -fprint-error-index-links=never "
           "-Werror=compat -dno-debug-output").split()


def _adapter_at(commit: str):
    src = subprocess.run(
        ["git", "show", "%s:scripts/ghc_testsuite_compiler_adapter.py" % commit],
        capture_output=True, check=True,
        cwd=str(REPO)).stdout.decode("utf-8")
    name = "w255_pre_adapter"
    spec = _ilu.spec_from_loader(name, loader=None)
    mod = _ilu.module_from_spec(spec)
    sys.modules[name] = mod
    mod.__dict__["__file__"] = "scripts/ghc_testsuite_compiler_adapter.py"
    exec(compile(src, "scripts/ghc_testsuite_compiler_adapter.py", "exec"),
         mod.__dict__)
    return mod


class W255RegressionTest(unittest.TestCase):
    """Pre-change contract witness plus byte-identical fallback proof."""

    def test_regression_new_shapes_refused_before_fix(self):
        try:
            old = _adapter_at(_PRE_W255_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        cases = (
            ["-c", "M.hs", "-package",
             "containers (Data.Map as Map, Data.Set)"],
            ["-c", "M.hs", "-package=ghc (GHC.Hs.Type as GHC.Hs.MyTypes, "
             "GHC.Hs.Utils)"],
            ["-c", "M.hs", "-package",
             "ghc with (GHC.Types.Unique.FM as Prelude)"],
            ["-c", "M.hs", "-package", "ghc(M as N)"],
            ["-c", "M.hs", "-trust", "base"],
            ["-c", "M.hs", "-distrust", "base"],
            ["-c", "M.hs", "-trust=base"],
            ["-c", "M.hs", "-fpackage-trust"],
            ["-c", "M.hs", "-distrust-all-packages"],
            ["-c", "M.hs", "-fdistinct-constructor-tables"],
        )
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(old.AdapterError, "unsupported"):
                    old.compile_arguments(list(argv))
                # ... and each rides after the fix.
                adapter.compile_arguments(list(argv))

    def test_regression_unchanged_lanes_byte_identical(self):
        # Lanes this slice deliberately does NOT move: unknown -W
        # probes, bare -i, sourceless -unit, and output-dir/C shapes
        # refuse exactly as before (exit-2 AdapterError wording).
        try:
            old = _adapter_at(_PRE_W255_COMMIT)
        except (OSError, subprocess.SubprocessError) as exc:
            self.skipTest("git unavailable: %s" % exc)
        cases = (
            ["-c", "M.hs", "-Wfoo"],
            ["-c", "M.hs", "-Wfoobar"],
            ["-c", "M.hs", "-Werror=foo"],
            ["-c", "M.hs", "-i"],
            ["-c", "M.hs", "-fno-package-trust"],
            ["-c", "M.hs", "-fno-distinct-constructor-tables"],
            ["--make", "-unit", "@u1"],
            ["-unit", "@unitC", "-v0"],
            ["--make", "-o", "prog", "Main.hs", "-hidir=interface"],
            ["--make", "-o", "prog", "Main.hs", "-DTEST"],
        )
        for argv in cases:
            with self.subTest(argv=argv):
                with self.assertRaises(old.AdapterError) as old_ctx:
                    old.compile_arguments(list(argv))
                with self.assertRaises(adapter.AdapterError) as new_ctx:
                    adapter.compile_arguments(list(argv))
                self.assertIsNot(type(new_ctx.exception), adapter.GhcCliError)
                self.assertEqual(str(new_ctx.exception),
                                 str(old_ctx.exception))


class W255PositiveTest(unittest.TestCase):
    """Newly-riding shapes forward verbatim; staging records bare units."""

    def test_positive_renaming_suffix_rides_all_spellings(self):
        cases = (
            (["-c", "M.hs", "-package",
              "containers (Data.Map as Map, Data.Set)"],
             ["-O0", "-c", "M.hs", "-package",
              "containers (Data.Map as Map, Data.Set)"]),
            (["-c", "M.hs", "-package=ghc (GHC.Hs.Type as GHC.Hs.MyTypes, "
              "GHC.Hs.Utils)"],
             ["-O0", "-c", "M.hs", "-package=ghc (GHC.Hs.Type as GHC.Hs.MyTypes, "
              "GHC.Hs.Utils)"]),
            (["-c", "M.hs", "-package",
              "ghc with (GHC.Types.Unique.FM as Prelude)"],
             ["-O0", "-c", "M.hs", "-package",
              "ghc with (GHC.Types.Unique.FM as Prelude)"]),
            (["-c", "M.hs", "-package", "ghc(M as N)"],
             ["-O0", "-c", "M.hs", "-package", "ghc(M as N)"]),
            (["-c", "M.hs", "-package", "containers ()"],
             ["-O0", "-c", "M.hs", "-package", "containers ()"]),
        )
        for argv, wanted in cases:
            with self.subTest(argv=argv):
                self.assertEqual(adapter.compile_arguments(list(argv)), wanted)

    def test_positive_renaming_order_repeats_and_bare_mix(self):
        forwarded = adapter.compile_arguments(
            ["-c", "M.hs", "-package",
             "containers (Data.Map as Map, Data.Set)",
             "-package", "stm", "-package=text",
             "-package", "ghc with (A as B)",
             "-package", "containers (Data.Map as Map, Data.Set)"])
        self.assertEqual(
            forwarded,
            ["-O0", "-c", "M.hs", "-package",
             "containers (Data.Map as Map, Data.Set)",
             "-package", "stm", "-package=text",
             "-package", "ghc with (A as B)",
             "-package", "containers (Data.Map as Map, Data.Set)"])

    def test_positive_staging_strips_suffix_to_bare_units(self):
        forwarded = adapter.compile_arguments(
            ["-c", "M.hs", "-package",
             "containers (Data.Map as Map, Data.Set)",
             "-package=text (Data.Text as T)",
             "-package", "stm",
             "-package", "containers (Data.Map as Map, Data.Set)"])
        env = {"HOME": "/owned/home"}
        staged = compat.stage_package_env(
            [unit for unit in adapter._staged_package_units(forwarded)
             if compat.is_pinned_package(unit)], env)
        self.assertEqual(
            staged,
            {"HOME": "/owned/home",
             compat.STAGED_PACKAGES_ENV: "containers:stm:text"})
        self.assertEqual(env, {"HOME": "/owned/home"})
        cleared = compat.stage_package_env(
            [unit for unit in adapter._staged_package_units(["-O0", "-c", "M.hs"])
             if compat.is_pinned_package(unit)], staged)
        self.assertNotIn(compat.STAGED_PACKAGES_ENV, cleared)

    def test_positive_main_stages_trio_and_skips_blessed(self):
        # End to end through main with a mocked bind/exec: the --make
        # no-link lane re-attaches --make, the staged env holds the
        # bare trio units only, and a blessed -package word stages
        # nothing instead of refusing after validation.
        import tempfile
        from unittest import mock
        target = adapter.InstalledTarget(
            compiler=Path("/nonexistent-bin/bin/jvm-unknown-java25-ghc"),
            prefix=Path("/nonexistent-bin"),
            java_home=Path("/nonexistent-jdk"),
            ghc_version="9.14", compiler_sha256="0" * 64,
            index_sha256="0" * 64, java_version="25.0.0")
        with tempfile.NamedTemporaryFile() as profile:
            seen: dict = {}
            def fake_run(argv, env):
                seen["argv"] = argv
                seen["env"] = env
                return 0
            argv = (["--make", "-unit", "@t25139/u1", "-iT17045",
                     "-working-dir", "src", "T.hs",
                     "-package", "containers (Data.Map as Map, Data.Set)",
                     "-package", "ghc (A as B)"]
                    + _ALWAYS)
            environ = {adapter.PROFILE_ENV: profile.name}
            with mock.patch.object(adapter, "load_target",
                                   return_value=target), \
                    mock.patch.object(adapter, "run_compiler_and_forward",
                                      side_effect=fake_run):
                self.assertEqual(adapter.main(list(argv), dict(environ)), 0)
        # Sandbox route with the --make no-link lane re-attached ahead
        # of the default -O0 flag; renaming words ride verbatim.
        sent = seen["argv"]
        self.assertEqual(
            sent[:7],
            [adapter.SANDBOX, "-f", profile.name,
             str(target.compiler), "--make", "-O0", "-unit"])
        self.assertIn("containers (Data.Map as Map, Data.Set)", sent)
        self.assertIn("ghc (A as B)", sent)
        # ... while only the bare pinned unit stages.
        self.assertEqual(seen["env"].get(compat.STAGED_PACKAGES_ENV),
                         "containers")

    def test_positive_trust_lane_rides(self):
        cases = (
            (["-c", "M.hs", "-trust", "base"],
             ["-O0", "-c", "M.hs", "-trust", "base"]),
            (["-c", "M.hs", "-distrust", "base"],
             ["-O0", "-c", "M.hs", "-distrust", "base"]),
            (["-c", "M.hs", "-trust=base"],
             ["-O0", "-c", "M.hs", "-trust=base"]),
            (["-c", "M.hs", "-distrust=bytestring"],
             ["-O0", "-c", "M.hs", "-distrust=bytestring"]),
            (["-c", "M.hs", "-fpackage-trust"],
             ["-O0", "-c", "M.hs", "-fpackage-trust"]),
            (["-c", "M.hs", "-distrust-all-packages"],
             ["-O0", "-c", "M.hs", "-distrust-all-packages"]),
            # A Safe Haskell multi_compile lane: per-module trust with
            # a lane -fpackage-trust, order preserved. (--make is
            # swallowed by compile_arguments and re-attached by main
            # for the no-link lane; see the main-level test below.)
            (["--make", "Check02", "-no-hs-main", "-trust", "base",
              "-fpackage-trust"],
             ["-O0", "Check02", "-no-hs-main", "-trust", "base",
              "-fpackage-trust"]),
        )
        for argv, wanted in cases:
            with self.subTest(argv=argv):
                self.assertEqual(adapter.compile_arguments(list(argv)), wanted)

    def test_positive_info_table_toggle_rides(self):
        # An explicit -O level suppresses the -O0 default (order and
        # repeats preserved exactly like every other -O<n>).
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-O0", "-g3",
                 "-fdistinct-constructor-tables", "-finfo-table-map"]),
            ["-c", "M.hs", "-O0", "-g3",
             "-fdistinct-constructor-tables", "-finfo-table-map"])

    def test_positive_unit_include_working_dir_lane_rides(self):
        # A multiple-home-unit --make lane with an -i<dir> include and
        # a -working-dir scope under the upstream default flags line.
        # (--make itself is swallowed here and re-attached by main for
        # the no-link lane; see the main-level test below.)
        argv = (["--make", "-unit", "@t25139/u1", "-unit", "@t25139/u2",
                 "-iT17045", "-working-dir", "src", "T.hs"] + _ALWAYS)
        forwarded = adapter.compile_arguments(list(argv))
        self.assertEqual(
            forwarded,
            ["-O0", "-unit", "@t25139/u1", "-unit", "@t25139/u2",
             "-iT17045", "-working-dir", "src", "T.hs"] + _ALWAYS)

    def test_positive_warning_control_rides(self):
        # The genuine unrecognised-warning control rides; only the
        # unknown member of a combination refuses (pinned below).
        self.assertEqual(
            adapter.compile_arguments(
                ["-c", "M.hs", "-Wunrecognised-warning-flags"]),
            ["-O0", "-c", "M.hs", "-Wunrecognised-warning-flags"])


class W255NegativeTest(unittest.TestCase):
    """Malformed and out-of-contract shapes fail closed with exit 2."""

    def test_negative_malformed_renaming_refuses(self):
        for argv in (
                ["-package", "ghc (M as N,"],
                ["-package", "ghc (M as)"],
                ["-package", "ghc (M as N"],
                ["-package", "ghc M as N)"],
                ["-package", "ghc (data.Map as M)"],
                ["-package", "ghc (M As N)"],
                ["-package", "ghc (M as n)"],
                ["-package", "ghc with"],
                ["-package", "ghc with A"],
                ["-package", "ghc (A,)"],
                ["-package", "ghc (, A)"],
                ["-package", "foo (A as B)"],
                ["-package", "base (A as B)"],
                ["-package", "stm "],
                ["-package", " containers (A)"],
                ["-package", "(A)"],
                ["-package", "ghc (A as B) trailing"],
                ["-package", "ghc\n(A as B)"],
                ["-package", "ghc (A\tas B)"],
                ["-package=ghc (A,)"],
                ["-package="],
                ["-package"],
        ):
            with self.subTest(argv=argv):
                full = ["-c", "M.hs"] + argv
                with self.assertRaisesRegex(
                        adapter.AdapterError, "unsupported"):
                    adapter.compile_arguments(full)
                # Never bannerized: the GHC wording is reserved for
                # the CLI-shaped failures (--long / trailing -I).
                try:
                    adapter.compile_arguments(full)
                except adapter.GhcCliError as exc:
                    self.fail("renaming shape bannerized: %r" % (exc,))
                except adapter.AdapterError:
                    pass

    def test_negative_malformed_trust_refuses(self):
        for argv in (
                ["-trust"],
                ["-trust", "-o"],
                ["-trust", ""],
                ["-trust", "ba\x00se"],
                ["-trust", "base\n"],
                ["-trust="],
                ["-trust=\x00"],
                ["-distrust"],
                ["-distrust", "-trust"],
                ["-fno-package-trust"],
                ["-fpackage-trust=x"],
                ["-fpackage-trust="],
                ["-distrust-all-packages=x"],
                ["-distrust-all-packages-foo"],
        ):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        adapter.AdapterError, "unsupported|needs"):
                    adapter.compile_arguments(["-c", "M.hs"] + argv)

    def test_negative_trust_value_never_eats_a_source(self):
        # A source-looking token rides as the trust *value* (exactly
        # like GHC's HasArg), so a sourceless -c still fails closed on
        # the profile instead of compiling nothing.
        with self.assertRaisesRegex(
                adapter.AdapterError, "at least one .hs source"):
            adapter.compile_arguments(["-c", "-trust", "M.hs"])
        with self.assertRaisesRegex(
                adapter.AdapterError, "at least one .hs"):
            adapter.compile_arguments(["--make", "-trust", "base"])

    def test_negative_unknown_warnings_still_refuse(self):
        # Deliberate invalid-warning probes (driver T11429/T12056/
        # T21682): no warning-emission lane exists here, so even a
        # combination with the riding control refuses on its unknown
        # member -- fail closed before exec, never a forged pass.
        for argv in (
                ["-c", "M.hs", "-Wfoo"],
                ["-c", "M.hs", "-Wbar"],
                ["-c", "M.hs", "-Wfoobar"],
                ["-c", "M.hs", "-Werror=foo"],
                ["-c", "M.hs", "-Wwarn=x-mostly-harmless"],
                ["-c", "M.hs", "-Wno-error=bogus"],
                ["-c", "M.hs", "-Wfoo=bar"],
                ["-c", "M.hs", "-Wunrecognised-warning-flags", "-Wfoobar"],
                ["-c", "M.hs", "-fno-distinct-constructor-tables"],
                ["-c", "M.hs", "-fdistinct-constructor-tables=yes"],
        ):
            with self.subTest(argv=argv):
                with self.assertRaisesRegex(
                        adapter.AdapterError, "unsupported"):
                    adapter.compile_arguments(list(argv))

    def test_negative_unit_lane_boundaries_refuse(self):
        for argv in (
                ["--make", "-unit", "@u1", "-i", "M.hs"],
                ["-unit", "@unitC", "-unit", "@unitD"],
                ["--make", "-unit", "@u1"],
                ["--make", "-unit", "-working-dir", "M.hs"],
                ["-o", "prog", "Main.hs", "-hidir=interface"],
                ["-o", "prog", "Main.hs", "-odir", "od"],
                ["-o", "prog", "Main.hs", "-DTEST"],
                ["-o", "prog", "T21869.hs", "-S"],
                ["--make", "@resp", "M.hs"],
        ):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(list(argv))

    def test_negative_staging_never_sees_modules(self):
        # Suffixes strip to bare units; unknown units never stage.
        units = adapter._staged_package_units(
            ["-O0", "-c", "M.hs", "-package",
             "containers (Data.Map as Map, Data.Set)",
             "-package=ghc (A as B)"])
        self.assertEqual(units, ["containers", "ghc"])
        with self.assertRaisesRegex(compat.PackageRefusal, "cannot satisfy"):
            compat.stage_package_env(["boguspkg"], {})
        env = {"HOME": "/owned/home",
               compat.STAGED_PACKAGES_ENV: "containers:ghc"}
        staged = compat.stage_package_env(["stm"], env)
        self.assertEqual(env[compat.STAGED_PACKAGES_ENV], "containers:ghc")
        self.assertEqual(
            staged,
            {"HOME": "/owned/home", compat.STAGED_PACKAGES_ENV: "stm"})


if __name__ == "__main__":
    unittest.main()
