#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: w262 Pixel P0 seam hygiene.

Live Pixel ``junit.xml`` (``temurin-jar``) showed ``~91`` rows dying
with an uncaught Python traceback ending in
``pixel_pkg_and_banner_compat.PackageRefusal: cannot satisfy
-package ghc``: ``main`` in ``ghc_testsuite_compiler_adapter``
caught ``AdapterError``/``OSError``/... but never the compat seam's
``PackageRefusal`` (a plain ``ValueError``), so any compat refusal
reached the driver as a raw traceback instead of a clean
single-line adapter error. The same rows' flag shapes
(``-fregs-graph``, ``-floopification``, ``-dunique-increment=-1``,
``-working-dir``, the ``quotes`` TH/diagnostic spellings) and the
genuine boot units ``exceptions`` / ``directory`` / ``parsec``
(package-db discoverable, like ``array`` since w261) are pinned
here end to end.

Fix (adapter + compat seams only):
* ``main`` catches ``PackageRefusal`` and ``render_cli_error``
  renders it as one clean line (exit 2, adapter prefix) -- never a
  traceback; ``stage_package_env`` receives the resolved package
  evidence instead of the compat profile default.
* ``exceptions`` / ``directory`` / ``parsec`` join the
  evidence-gated discoverable boot universe on both seams: they
  ride only with package-db / snapshot evidence, exactly like
  ``array``; profile units (``stm``, ``containers``, ``ghc-prim``,
  ``bytestring``, ``template-haskell``, ``ghc``) ride as before.

Deliberately unchanged (INV-TEST-001/003 pins in w172/w258/w259/
residual triads hold): ``-fPIC`` / ``-fpic`` / ``-fasm`` native
codegen selectors, ``-fno-break-points`` (interpreter-adjacent,
co-blocked), negative warning probes ``-Wfoo`` / ``-Wfoobar`` and
bogus ``-Werror=`` payloads, unknown/non-boot packages, and
malformed renaming suffixes all keep refusing fail-closed with a
clean adapter error -- no verdict is weakened.

Triad map (INV-QUAL-007):
* regression: a compat ``PackageRefusal`` escaping the staging
  seam kills ``main`` with a traceback pre-fix (the junit shape)
  and renders one clean line post-fix; evidence-backed
  ``exceptions`` / ``directory`` / ``parsec`` refused pre-fix on
  both seams and ride post-fix;
* positive (``+``): genuine profile/boot units ride both spellings
  (incl. renaming suffixes), discoverable units ride with
  package-db/snapshot evidence end to end through ``main``, and
  the safe codegen/seed/working-dir spellings ride verbatim
  combined in one argv;
* negative (``-``): unknown/non-boot/malformed packages, forged
  evidence, negative warning probes, native-codegen selectors,
  ``-fno-break-points``, and malformed unique-seed/working-dir
  payloads refuse cleanly (single line, no traceback).
"""

from __future__ import annotations

import io
import sys
import tempfile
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

PROFILE_UNITS = (
    "stm", "containers", "ghc-prim", "bytestring", "template-haskell",
    "ghc",
)
DISCOVERABLE_UNITS = ("exceptions", "directory", "parsec")
SAFE_FLAG_ARGV = [
    "-fregs-graph", "-floopification",
    "-dunique-increment=-1", "-dinitial-unique=8388608",
    "-working-dir", "src", "-working-dir=src2",
    "-fdefer-type-errors", "-fdiagnostics-show-caret",
]


def _fake_target(prefix: Path) -> adapter.InstalledTarget:
    return adapter.InstalledTarget(
        compiler=prefix / "bin" / "jvm-unknown-java25-ghc",
        prefix=prefix,
        java_home=Path("/nonexistent-jdk"),
        ghc_version="9.14", compiler_sha256="0" * 64,
        index_sha256="1" * 64, java_version="25.0.0")


def _write_conf(dbdir: Path, filename: str, name: str) -> None:
    dbdir.mkdir(parents=True, exist_ok=True)
    (dbdir / filename).write_text(
        "name: %s\nversion: 9.14\nid: %s-9.14\n" % (name, name),
        encoding="utf-8")


def _bootlib_target(root: Path) -> adapter.InstalledTarget:
    index = root / "share/ghc-jvm/bootlib.index.json"
    index.parent.mkdir(parents=True, exist_ok=True)
    index.write_text("{}\n", encoding="utf-8")
    dbdir = root / "lib" / "package.conf.d"
    for unit in DISCOVERABLE_UNITS + ("doesnotexist",):
        _write_conf(dbdir, "%s-1.conf" % unit, unit)
    return _fake_target(root)


def _run_main(argv, environ):
    err = io.StringIO()
    with redirect_stderr(err):
        code = adapter.main(argv, environ)
    return code, err.getvalue()


class RegressionTest(unittest.TestCase):
    """The junit traceback shape, failing before this slice."""

    def test_regression_package_refusal_never_tracebacks_in_main(self):
        # Simulate the compat staging seam refusing exactly as the
        # junit rows show; pre-fix this propagated out of main() as
        # an uncaught PackageRefusal traceback.
        with tempfile.TemporaryDirectory() as tmp:
            target = _fake_target(Path(tmp))
            with tempfile.NamedTemporaryFile() as profile:
                environ = {adapter.PROFILE_ENV: profile.name}
                refusal = compat.PackageRefusal(
                    "cannot satisfy -package ghc")
                with mock.patch.object(adapter, "load_target",
                                       return_value=target), \
                        mock.patch.object(
                            adapter.pkg_compat, "stage_package_env",
                            side_effect=refusal):
                    code, err = _run_main(
                        ["-c", "M.hs", "-package", "containers"], environ)
        self.assertEqual(code, 2)
        self.assertEqual(
            err,
            "ghc-testsuite compiler adapter: "
            "cannot satisfy -package ghc\n")
        self.assertNotIn("Traceback", err)
        self.assertNotIn("PackageRefusal", err)

    def test_regression_render_cli_error_is_single_line(self):
        code, text = adapter.render_cli_error(
            compat.PackageRefusal("cannot satisfy -package ghc"))
        self.assertEqual(code, 2)
        self.assertEqual(text.count("\n"), 1)
        self.assertTrue(text.endswith("\n"))
        self.assertIn("cannot satisfy -package ghc", text)

    def test_regression_discoverable_units_refused_pre_fix(self):
        # Pre-fix both seams refused even with genuine evidence.
        for unit in DISCOVERABLE_UNITS:
            with self.subTest(unit=unit):
                self.assertEqual(
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-package", unit],
                        installed={unit}),
                    ["-O0", "-c", "M.hs", "-package", unit])
                self.assertEqual(
                    compat.parse_package_argv(
                        ["-package", unit], installed={unit}), [unit])


class PositiveTest(unittest.TestCase):
    """Genuine boot units and safe spellings ride end to end."""

    def test_positive_profile_units_ride_both_spellings(self):
        for unit in PROFILE_UNITS:
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    self.assertEqual(
                        adapter.compile_arguments(["-c", "M.hs", *argv]),
                        ["-O0", "-c", "M.hs", *argv])

    def test_positive_renaming_suffix_rides_and_stages_bare(self):
        value = "containers (Data.Map as Map, Data.Set)"
        argv = ["-c", "M.hs", "-package", value]
        self.assertEqual(adapter.compile_arguments(argv), ["-O0", *argv])
        self.assertEqual(
            compat.parse_package_argv(["-package", value]), ["containers"])
        staged = compat.stage_package_env(["containers"], {})
        self.assertEqual(
            staged[compat.STAGED_PACKAGES_ENV], "containers")

    def test_positive_discoverable_units_ride_with_evidence_only(self):
        for unit in DISCOVERABLE_UNITS:
            with self.subTest(unit=unit):
                # No evidence: still refuses (evidence-gated, like array).
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-c", "M.hs", "-package", unit])
                # Snapshot evidence.
                env = {compat.INSTALLED_PACKAGES_ENV: unit}
                self.assertIn(unit, adapter.installed_package_units(env))
                self.assertEqual(
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-package", unit],
                        installed=adapter.installed_package_units(env)),
                    ["-O0", "-c", "M.hs", "-package", unit])
                # Compat seam agrees under the same evidence.
                self.assertTrue(compat.is_resolvable_unit(unit, {unit}))
                self.assertTrue(compat.exposed_modules(unit, {unit}))

    def test_positive_safe_flags_ride_verbatim_combined(self):
        argv = ["-c", "M.hs", *SAFE_FLAG_ARGV,
                "-package", "template-haskell"]
        self.assertEqual(adapter.compile_arguments(argv), ["-O0", *argv])
        for flag in ("-fregs-graph", "-floopification",
                     "-dunique-increment=-1", "-dinitial-unique=8388608",
                     "-working-dir=src2", "-fdefer-type-errors",
                     "-fdiagnostics-show-caret"):
            with self.subTest(flag=flag):
                self.assertEqual(
                    adapter.compile_arguments(["-c", "M.hs", flag]),
                    ["-O0", "-c", "M.hs", flag])
        self.assertEqual(
            adapter.compile_arguments(["-c", "M.hs", "-working-dir", "src"]),
            ["-O0", "-c", "M.hs", "-working-dir", "src"])

    def test_positive_main_end_to_end_with_discovered_units(self):
        with tempfile.TemporaryDirectory() as tmp:
            target = _bootlib_target(Path(tmp))
            seen: dict = {}

            def fake_run(argv, env):
                seen["argv"] = argv
                seen["env"] = env
                return 0

            with tempfile.NamedTemporaryFile() as profile:
                environ = {adapter.PROFILE_ENV: profile.name}
                with mock.patch.object(adapter, "load_target",
                                       return_value=target), \
                        mock.patch.object(
                            adapter, "run_compiler_and_forward",
                            side_effect=fake_run):
                    code, err = _run_main(
                        ["-c", "M.hs", "-package", "directory",
                         "-package", "exceptions (Control.Monad.Catch)",
                         *SAFE_FLAG_ARGV], environ)
            self.assertEqual(code, 0, err)
            self.assertEqual(err, "")
            for token in ("directory", "exceptions (Control.Monad.Catch)",
                          "-fregs-graph", "-dunique-increment=-1",
                          "-working-dir"):
                self.assertIn(token, seen["argv"])


class NegativeTest(unittest.TestCase):
    """Everything else fails closed, cleanly, on one line."""

    def test_negative_unknown_nonboot_and_forged_evidence_refuse(self):
        forged = {"doesnotexist", "base", "process"}
        for unit in ("doesnotexist", "boguspkg", "base", "process",
                     "Stm", "containers-0.8", "", "ghc\nx"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(["-c", "M.hs", *argv])
                    with self.assertRaises(adapter.AdapterError):
                        adapter.compile_arguments(
                            ["-c", "M.hs", *argv], installed=forged)
                    with self.assertRaises(compat.PackageRefusal):
                        compat.parse_package_argv(argv, installed=forged)

    def test_negative_malformed_renaming_refuses(self):
        for value in ("containers (lowercase)",
                      "containers (Data.Map as)",
                      "containers (Data.Map,)",
                      "containers with",
                      "containers (Data.Map as Map",
                      "ghc\t(Data.Map)"):
            with self.subTest(value=value):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-package", value])
                with self.assertRaises(compat.PackageRefusal):
                    compat.parse_package_argv(["-package", value])

    def test_negative_warning_probes_and_codegen_selectors_refuse(self):
        # INV-TEST-003: negative warning tests keep refusing; native
        # codegen selectors and the interpreter-adjacent
        # breakpoint toggle keep their pinned refusals (w258/w259/
        # residual triads) -- clean AdapterError, never a traceback,
        # never a silent strip.
        for flag in ("-Wfoo", "-Wfoobar", "-Werror=bogus-name",
                     "-fPIC", "-fpic", "-fasm", "-fllvm",
                     "-fno-break-points", "-fno-package-trust"):
            with self.subTest(flag=flag):
                with self.assertRaises(adapter.AdapterError) as ctx:
                    adapter.compile_arguments(["-c", "M.hs", flag])
                self.assertIn("unsupported", str(ctx.exception))

    def test_negative_malformed_seed_and_working_dir_refuse(self):
        for argv in (["-c", "M.hs", "-dunique-increment="],
                     ["-c", "M.hs", "-dunique-increment=abc"],
                     ["-c", "M.hs", "-dinitial-unique=1.5"],
                     ["-c", "M.hs", "-working-dir"],
                     ["-c", "M.hs", "-working-dir="],
                     ["-c", "M.hs", "-working-dir=/abs"],
                     ["-c", "M.hs", "-working-dir=../up"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(argv)

    def test_negative_main_refusals_are_single_line_no_traceback(self):
        with tempfile.TemporaryDirectory() as tmp:
            target = _fake_target(Path(tmp))
            with tempfile.NamedTemporaryFile() as profile:
                environ = {adapter.PROFILE_ENV: profile.name}
                with mock.patch.object(adapter, "load_target",
                                       return_value=target):
                    for argv in (["-c", "M.hs", "-Wfoo"],
                                 ["-c", "M.hs", "-package", "boguspkg"],
                                 ["-c", "M.hs", "-fPIC"]):
                        with self.subTest(argv=argv):
                            code, err = _run_main(argv, environ)
                            self.assertEqual(code, 2)
                            self.assertEqual(err.count("\n"), 1)
                            self.assertTrue(err.startswith(
                                "ghc-testsuite compiler adapter: "))
                            self.assertNotIn("Traceback", err)


if __name__ == "__main__":
    unittest.main()
