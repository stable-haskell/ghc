#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 ``+`` / ``-`` / regression triad: w261 TH/boot ``-package`` lane.

Pixel ``junit.xml`` showed ``47x cannot satisfy -package ghc`` and
``32x cannot satisfy -package template-haskell``: downstream, the
compat seam (``pixel_pkg_and_banner_compat.parse_package_argv``)
was consulted with a real environment snapshot holding no
``GHC_JVM_INSTALLED_PACKAGES`` evidence, so the blessed boot units
refused despite the pinned frontend resolving them. The adapter
itself also refused the genuine GHC 9.14 boot units
``ghc-boot-th`` / ``ghc-internal`` outright.

Fix (adapter seam only): ``ghc_testsuite_compiler_adapter`` resolves
installed boot units from the active evidence -- the
``GHC_JVM_INSTALLED_PACKAGES`` snapshot (via the existing compat
constant, never a new env literal), a scanned ``package.conf.d``
under the bound target prefix / native ``LibDir``, and the validated
``bootlib.index.json`` profile -- and threads that evidence through
``compile_arguments`` / ``main``. Evidence only ever *expands* the
adapter profile (blessed units plus the pinned trio); it can never
fabricate a unit outside the genuine boot-package universe, so
``-package doesnotexist`` (and non-boot ``base``) still refuse.

Flag-sprawl guard: the resident-worker socket path keeps travelling
in the existing registered ``GHC_JVM_RESIDENT_WORKER`` value; no
``GHC_JVM_RESIDENT_WORKER_SOCK`` (or any other new env literal) is
read anywhere in the adapter.

Triad map (INV-QUAL-007):
* regression: compat with an empty snapshot refuses ``ghc`` /
  ``template-haskell`` with ``cannot satisfy`` (the junit shape),
  while adapter-resolved evidence from a bootlib-backed target
  resolves both through the same compat entry point; the
  previously-refused ``ghc-boot-th`` / ``ghc-internal`` now ride;
* positive (``+``): genuine boot units ride both spellings (incl.
  renaming suffixes), package-db / bootlib / snapshot discovery
  admits discovered boot units (e.g. ``array``) only with evidence,
  and ``main`` wires discovery end to end;
* negative (``-``): unknown / non-boot / malformed packages refuse
  with or without forged evidence, ``-package-db`` neighbors still
  refuse, and the unregistered socket env name is ignored.
"""

from __future__ import annotations

import ast
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import ghc_testsuite_compiler_adapter as adapter
import pixel_pkg_and_banner_compat as compat

GENUINE_UNITS = (
    "ghc", "template-haskell", "ghc-boot-th", "ghc-internal",
    "bytestring", "ghc-prim", "ghc-bignum",
    "containers", "stm", "text",
)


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
    """Fake installed prefix carrying a bootlib index + package.conf.d."""
    index = root / "share/ghc-jvm/bootlib.index.json"
    index.parent.mkdir(parents=True, exist_ok=True)
    index.write_text("{}\n", encoding="utf-8")
    dbdir = root / "lib" / "package.conf.d"
    _write_conf(dbdir, "array-0.5.conf", "array")
    _write_conf(dbdir, "ghc-9.14.conf", "ghc")
    _write_conf(dbdir, "template-haskell-2.23.conf", "template-haskell")
    _write_conf(dbdir, "doesnotexist-1.conf", "doesnotexist")
    return _fake_target(root)


class RegressionTest(unittest.TestCase):
    """The junit shapes that failed before this slice."""

    def test_regression_empty_snapshot_refuses_but_evidence_resolves(self):
        argv = ["-package", "ghc", "-package=template-haskell"]
        with self.assertRaisesRegex(compat.PackageRefusal,
                                     "cannot satisfy -package ghc"):
            compat.parse_package_argv(argv, installed={})
        with tempfile.TemporaryDirectory() as tmp:
            target = _bootlib_target(Path(tmp))
            evidence = adapter.installed_package_units({}, target)
            self.assertIn("ghc", evidence)
            self.assertIn("template-haskell", evidence)
            self.assertEqual(
                compat.parse_package_argv(argv, installed=evidence),
                ["ghc", "template-haskell"])

    def test_regression_ghc_boot_th_and_internal_ride(self):
        for unit in ("ghc-boot-th", "ghc-internal"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    self.assertEqual(
                        adapter.compile_arguments(["-c", "M.hs", *argv]),
                        ["-O0", "-c", "M.hs", *argv])

    def test_regression_banner_bytes_unchanged(self):
        with self.assertRaises(adapter.GhcCliError) as ctx:
            adapter.compile_arguments(["-c", "M.hs", "--frobnicate"])
        self.assertEqual(str(ctx.exception),
                         compat.unknown_flag_banner("--frobnicate"))


class PositiveTest(unittest.TestCase):
    """Genuine installed boot units ride; discovery admits more."""

    def test_positive_genuine_units_ride_both_spellings(self):
        for unit in GENUINE_UNITS:
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    self.assertEqual(
                        adapter.compile_arguments(["-c", "M.hs", *argv]),
                        ["-O0", "-c", "M.hs", *argv])
                    self.assertTrue(adapter._is_riding_package_value(unit))

    def test_positive_renaming_suffix_on_new_boot_units(self):
        argv = ["-package", "ghc-boot-th (Language.Haskell.TH as TH)"]
        self.assertEqual(
            adapter.compile_arguments(["-c", "M.hs", *argv]),
            ["-O0", "-c", "M.hs", *argv])
        self.assertEqual(adapter._split_package_value(argv[1]),
                         ("ghc-boot-th", " (Language.Haskell.TH as TH)"))

    def test_positive_snapshot_evidence_via_compat_constant(self):
        env = {compat.INSTALLED_PACKAGES_ENV:
               "ghc:template-haskell:array:doesnotexist:base", "HOME": "/h"}
        units = adapter.installed_package_units(env)
        self.assertTrue({"ghc", "template-haskell", "array"} <= units)
        self.assertNotIn("doesnotexist", units)
        self.assertNotIn("base", units)

    def test_positive_package_db_and_bootlib_discovery(self):
        with tempfile.TemporaryDirectory() as tmp:
            target = _bootlib_target(Path(tmp))
            units = adapter.installed_package_units({}, target)
            self.assertTrue(
                {"ghc", "template-haskell", "array", "bytestring",
                 "containers"} <= units)
            self.assertNotIn("doesnotexist", units)
            # Discovered units ride only with that evidence threaded in.
            argv = ["-c", "M.hs", "-package", "array"]
            self.assertEqual(
                adapter.compile_arguments(argv, installed=units),
                ["-O0", *argv])
            with self.assertRaisesRegex(adapter.AdapterError,
                                        "unsupported"):
                adapter.compile_arguments(argv)

    def test_positive_native_libdir_package_db_discovery(self):
        with tempfile.TemporaryDirectory() as tmp:
            libdir = Path(tmp) / "libdir"
            _write_conf(libdir / "package.conf.d",
                        "ghc-internal-9.14.conf", "ghc-internal")
            target = adapter.NativeTarget(
                compiler=Path(tmp) / "bin/ghc", prefix=Path(tmp),
                ghc_version="9.14", compiler_sha256="0" * 64,
                harness_variant="ghc-ng-ncg", backend="ncg",
                platform="aarch64-apple-darwin", os_name="darwin",
                arch="aarch64", wordsize="64", libdir=str(libdir))
            units = adapter.installed_package_units({}, target)
            self.assertIn("ghc-internal", units)

    def test_positive_validated_package_units(self):
        argv = ["-c", "M.hs", "-package", "ghc-boot-th",
                "-package=template-haskell", "-package", "ghc",
                "-package", "ghc (GHC.Hs.Type as MyTypes)"]
        self.assertEqual(adapter.validated_package_units(argv),
                         ["ghc-boot-th", "template-haskell", "ghc", "ghc"])

    def test_positive_main_wires_discovery_end_to_end(self):
        with tempfile.TemporaryDirectory() as tmp:
            target = _bootlib_target(Path(tmp))
            seen: dict = {}

            def fake_run(argv, env):
                seen["argv"] = argv
                return 0

            with tempfile.NamedTemporaryFile() as profile:
                environ = {adapter.PROFILE_ENV: profile.name}
                with mock.patch.object(adapter, "load_target",
                                       return_value=target), \
                        mock.patch.object(
                            adapter, "run_compiler_and_forward",
                            side_effect=fake_run):
                    self.assertEqual(
                        adapter.main(
                            ["-c", "M.hs", "-package", "array",
                             "-package", "ghc-boot-th"],
                            dict(environ)), 0)
            self.assertIn("-package", seen["argv"])
            self.assertIn("array", seen["argv"])
            self.assertIn("ghc-boot-th", seen["argv"])


class NegativeTest(unittest.TestCase):
    """Unknown/non-boot/malformed packages fail closed, evidence or not."""

    def test_negative_unknown_and_nonboot_refuse(self):
        for unit in ("doesnotexist", "boguspkg", "base", "process",
                     "Stm", "GHc", "containers-0.8", "", "ghc\nx",
                     "ghc boot-th"):
            for argv in (["-package", unit], ["-package=" + unit]):
                with self.subTest(argv=argv):
                    with self.assertRaisesRegex(
                            adapter.AdapterError, "unsupported"):
                        adapter.compile_arguments(["-c", "M.hs", *argv])
                    with self.assertRaisesRegex(
                            adapter.AdapterError, "cannot satisfy"):
                        adapter.validated_package_units(
                            ["-c", "M.hs", *argv])

    def test_negative_evidence_cannot_fabricate_units(self):
        forged = {"doesnotexist", "base", "array-9.9", "containers-0.8"}
        for unit in ("doesnotexist", "base"):
            with self.subTest(unit=unit):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-package", unit], installed=forged)
        with tempfile.TemporaryDirectory() as tmp:
            target = _fake_target(Path(tmp))
            env = {compat.INSTALLED_PACKAGES_ENV: "doesnotexist:base::x"}
            self.assertEqual(adapter.installed_package_units(env, target),
                             frozenset())

    def test_negative_missing_value_and_db_neighbors(self):
        for argv in (["-package"], ["-package="],
                     ["-package-db", "db"], ["-package-id", "ghc"],
                     ["-hide-package", "ghc"]):
            with self.subTest(argv=argv):
                with self.assertRaises(adapter.AdapterError):
                    adapter.compile_arguments(["-c", "M.hs", *argv])
        with self.assertRaisesRegex(adapter.AdapterError,
                                    "missing argument for flag: -package"):
            adapter.validated_package_units(["-c", "M.hs", "-package"])

    def test_negative_malformed_renaming_on_new_units(self):
        for value in ("ghc-boot-th (lowercase)",
                      "ghc-internal (A as)",
                      "ghc-internal (A,)",
                      "ghc-internal with",
                      "ghc-internal\t(A)"):
            with self.subTest(value=value):
                with self.assertRaisesRegex(adapter.AdapterError,
                                            "unsupported"):
                    adapter.compile_arguments(
                        ["-c", "M.hs", "-package", value])

    def test_negative_unregistered_socket_env_name_ignored(self):
        clean = {"GHC_JVM_RESIDENT_WORKER_SOCK": "/tmp/w261.sock"}
        self.assertIsNone(adapter._resident_worker_socket(clean))
        self.assertFalse(adapter._resident_worker_enabled(clean))
        clean[adapter.RESIDENT_WORKER_ENV] = "/tmp/w261.sock"
        self.assertEqual(adapter._resident_worker_socket(clean),
                         "/tmp/w261.sock")

    def test_negative_no_new_env_literals_in_adapter(self):
        src = (SCRIPTS / "ghc_testsuite_compiler_adapter.py").read_text(
            encoding="utf-8")
        self.assertNotIn("GHC_JVM_RESIDENT_WORKER_SOCK", src)
        # Every literal ``.get("NAME")`` env read in the adapter is a
        # pre-existing registered name; new reads go through the
        # existing compat constants, never fresh literals.
        registered = {"TEST_HC_OPTS", "EXTRA_HC_OPTS"}
        reads = set()
        for node in ast.walk(ast.parse(src)):
            if (isinstance(node, ast.Call)
                    and isinstance(node.func, ast.Attribute)
                    and node.func.attr == "get" and node.args
                    and isinstance(node.args[0], ast.Constant)
                    and isinstance(node.args[0].value, str)):
                reads.add(node.args[0].value)
        env_reads = {n for n in reads
                     if n == n.upper() and "_" in n}
        self.assertEqual(env_reads, registered)


if __name__ == "__main__":
    unittest.main()
