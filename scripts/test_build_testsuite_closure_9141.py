#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Focused tests for the GHC 9.14.1 unified-closure exact unit-ID profile.

Lightweight pure tests (fake exe scripts, fixture libdirs): positive,
negative (refusal) and legacy-regression cases for
``build_testsuite_closure`` / ``build_testsuite_closure_jar``. No real
compiler is ever invoked beyond the fake ``--numeric-version`` echo.
"""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from unittest import mock
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent))

import build_testsuite_closure as closure
import build_testsuite_closure_jar as jar

HASHES = {"base": "1a0f", "transformers": "3bed"}
VERSION_BUMP = {
    "ghc-boot": ("9.14", "9.14.1"),
    "ghc-boot-th": ("9.14", "9.14.1"),
    "ghc-heap": ("9.14", "9.14.1"),
    "ghc-experimental": ("9.1400.0", "9.1401.0"),
}


def _split(unit: str) -> tuple[str, str]:
    name, sep, ver = unit.rpartition("-")
    if not sep or not ver[:1].isdigit():
        return unit, ""
    return name, ver


def make_libdir(root: Path, *, bump: bool, skip: str | None = None,
                version_override: dict[str, str] | None = None) -> Path:
    lib = root / "lib"
    pkgdb = lib / "package.conf.d"
    pkgdb.mkdir(parents=True)
    (pkgdb / "package.cache").write_text("", encoding="utf-8")
    (lib / "settings").write_text("settings\n", encoding="utf-8")
    units = sorted({s[1] for s in closure.CLOSURE_SPECS})
    for unit in units:
        if unit == skip:
            continue
        name, ver = _split(unit)
        if unit == "ghc-internal":
            name, ver = "ghc-internal", ("9.1401.0" if bump else "9.1400.0")
        elif bump and name in VERSION_BUMP:
            ver = VERSION_BUMP[name][1]
        if version_override and name in version_override:
            ver = version_override[name]
        exact = f"{name}-{ver}" + (f"-{HASHES.get(name, '9141')}" if bump else "")
        (pkgdb / f"{exact}.conf").write_text(
            f"name: {name}\nversion: {ver}\nid: {exact}\nkey: {exact}\n",
            encoding="utf-8")
    return lib


def make_exe(root: Path, version: str) -> Path:
    exe = root / f"ghc-{version}"
    exe.write_text(f"#!/bin/sh\necho {version}\n", encoding="utf-8")
    exe.chmod(0o755)
    return exe


def make_raw_exe(root: Path, name: str, body: str) -> Path:
    exe = root / name
    exe.write_text(body, encoding="utf-8")
    exe.chmod(0o755)
    return exe


def write_doc(path: Path, *, module: str, unit: str) -> Path:
    path.write_text(json.dumps({
        "format": "jstg", "version": "2.3-draft",
        "module": {"name": module, "unit": unit},
        "bindings": [], "interface": {"hash": "abc", "imports": []},
    }), encoding="utf-8")
    return path


class Profile9141Test(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)
        self.lib1 = make_libdir(self.root / "v1", bump=True)
        self.lib0 = make_libdir(self.root / "v0", bump=False)
        self.env1 = {"GHC_JVM_CAPTURE_LIBDIR": str(self.lib1)}

    def tearDown(self) -> None:
        self.tmp.cleanup()

    # --- positive -----------------------------------------------------
    def test_resolve_profile_9141_override(self) -> None:
        exe = make_exe(self.root, "9.14.1")
        libdir, is_9141 = closure.resolve_producer_profile(exe, env=self.env1)
        self.assertEqual(libdir, self.lib1)
        self.assertTrue(is_9141)

    def test_resolve_profile_9140_keeps_pinned(self) -> None:
        exe = make_exe(self.root, "9.14.0")
        libdir, is_9141 = closure.resolve_producer_profile(exe, env={})
        self.assertEqual(libdir, closure._pinned_ghc_libdir())
        self.assertFalse(is_9141)

    def test_exact_unit_map(self) -> None:
        unit_map = closure.exact_unit_map(self.lib1)
        self.assertEqual(unit_map["base-4.22.0.0"], "base-4.22.0.0-1a0f")
        self.assertEqual(unit_map["transformers-0.6.1.2"],
                         "transformers-0.6.1.2-3bed")
        self.assertEqual(unit_map["ghc-heap-9.14"], "ghc-heap-9.14.1-9141")
        self.assertEqual(unit_map["ghc-experimental-9.1400.0"],
                         "ghc-experimental-9.1401.0-9141")
        self.assertEqual(unit_map["ghc-internal"], "ghc-internal")

    def test_exact_unit_map_legacy_bare_libdir(self) -> None:
        unit_map = closure.exact_unit_map(self.lib0)
        self.assertEqual(unit_map["base-4.22.0.0"], "base-4.22.0.0")
        self.assertEqual(unit_map["ghc-heap-9.14"], "ghc-heap-9.14")

    def test_doc_acceptance_exact_unit(self) -> None:
        good = write_doc(self.root / "Data.List.jstg.json",
                         module="Data.List", unit="base-4.22.0.0-1a0f")
        bare = write_doc(self.root / "Data.Char.jstg.json",
                         module="Data.Char", unit="base-4.22.0.0")
        self.assertTrue(closure._valid_unified_doc(
            good, "Data.List", expected_unit="base-4.22.0.0-1a0f"))
        self.assertFalse(closure._valid_unified_doc(
            bare, "Data.Char", expected_unit="base-4.22.0.0-1a0f"))

    def test_missing_docs_with_unit_map(self) -> None:
        closure_dir = self.root / "closure"
        closure_dir.mkdir()
        unit_map = closure.exact_unit_map(self.lib1)
        names = {"base-4.22.0.0_Data.List.jstg.json",
                 "base-4.22.0.0_Data.Char.jstg.json"}
        write_doc(closure_dir / "base-4.22.0.0_Data.List.jstg.json",
                  module="Data.List", unit="base-4.22.0.0-1a0f")
        write_doc(closure_dir / "base-4.22.0.0_Data.Char.jstg.json",
                  module="Data.Char", unit="base-4.22.0.0")
        self.assertEqual(
            closure._missing_closure_docs(closure_dir, names, unit_map),
            ["base-4.22.0.0_Data.Char.jstg.json"])

    def test_companion_doc_unit_against_map(self) -> None:
        unit_map = closure.exact_unit_map(self.lib1)
        path = write_doc(
            self.root / "base-4.22.0.0_Data.List.jstg.json",
            module="Data.List", unit="base-4.22.0.0-1a0f")
        self.assertIsNotNone(jar._doc_content_problem(path))
        self.assertIsNone(jar._doc_content_problem(path, unit_map))
        wrong = write_doc(
            self.root / "sub" / "base-4.22.0.0_Data.Char.jstg.json"
            if (self.root / "sub").mkdir() is None else self.root / "x",
            module="Data.Char", unit="base-4.22.0.0-ffff")
        self.assertIsNotNone(jar._doc_content_problem(wrong, unit_map))

    def test_opt_flags_9141(self) -> None:
        self.assertEqual(
            closure._oot_opt_flags("base-4.22.0.0", is_9141=True), ["-O2"])
        self.assertEqual(
            closure._oot_opt_flags("ghc-internal", is_9141=True), ["-O2"])
        self.assertEqual(
            closure._oot_opt_flags("base-4.22.0.0", is_9141=False), ["-O1"])
        self.assertEqual(
            closure._oot_opt_flags("bytestring-0.12.2.0", is_9141=True)[0],
            "-O2")
        self.assertEqual(
            closure._oot_opt_flags("array-0.5.8.0", is_9141=True), ["-O1"])

    def test_fingerprint_binds_selected_libdir(self) -> None:
        exe = make_exe(self.root, "9.14.1")
        fp1 = closure.unified_producer_fingerprint(exe, self.lib1)
        fp0 = closure.unified_producer_fingerprint(exe, self.lib0)
        self.assertIsNotNone(fp1)
        self.assertNotEqual(fp1, fp0)
        with mock.patch.dict(
                "os.environ", self.env1, clear=False):
            self.assertEqual(
                closure.unified_producer_fingerprint(exe), fp1)

    # --- negative / refusal -------------------------------------------
    def test_exact_unit_map_missing_conf_refuses(self) -> None:
        lib = make_libdir(self.root / "missing", bump=True,
                          skip="transformers-0.6.1.2")
        with self.assertRaises(ValueError) as ctx:
            closure.exact_unit_map(lib)
        self.assertIn("transformers-0.6.1.2", str(ctx.exception))

    def test_exact_unit_map_version_mismatch_refuses(self) -> None:
        # 9.14.1 ships process-1.6.26.1 while the pinned source recipe
        # is process-1.6.29.0: no forgiving map, fail closed by name.
        lib = make_libdir(self.root / "procmismatch", bump=True,
                          version_override={"process": "1.6.26.1"})
        with self.assertRaises(ValueError) as ctx:
            closure.exact_unit_map(lib)
        self.assertIn("process-1.6.29.0", str(ctx.exception))
        self.assertIn("1.6.26.1", str(ctx.exception))

    def test_bad_capture_override_refuses(self) -> None:
        exe = make_exe(self.root, "9.14.1")
        with self.assertRaises(ValueError):
            closure.resolve_producer_profile(
                exe, env={"GHC_JVM_CAPTURE_LIBDIR": str(self.root / "nope")})

    def test_9141_without_matching_libdir_refuses(self) -> None:
        # No hardcoded 9.14.1 libdir: with no CAPTURE override and no
        # ghc on PATH there is nothing to select, so fail closed.
        exe = make_exe(self.root, "9.14.1")
        with mock.patch.dict("os.environ", {"PATH": ""}, clear=False):
            with self.assertRaises(ValueError):
                closure.resolve_producer_profile(exe, env={})

    # --- probe failure triad: no silent 9.14 oracle choice ----------
    def test_probe_failure_never_selects_pinned_oracle(self) -> None:
        # Regression: garbage/empty/nonzero/missing probes used to
        # yield None and silently fall through to the pinned 9.14
        # libdir. A supplied exe that cannot answer
        # --numeric-version properly must refuse instead.
        bad_exes = [
            make_raw_exe(self.root, "ghc-ambiguous",
                         "#!/bin/sh\necho 9.14.0\necho 9.14.1\n"),
            make_raw_exe(self.root, "ghc-garbage",
                         "#!/bin/sh\necho not-a-version\n"),
            make_raw_exe(self.root, "ghc-empty", "#!/bin/sh\nexit 0\n"),
            make_raw_exe(self.root, "ghc-nonzero",
                         "#!/bin/sh\necho 9.14.0\nexit 1\n"),
            self.root / "ghc-absent",
        ]
        for exe in bad_exes:
            with self.subTest(exe=exe.name):
                with self.assertRaises(ValueError):
                    closure.exe_numeric_version(exe)
                with self.assertRaises(ValueError):
                    closure.resolve_producer_profile(exe, env={})
                # A CAPTURE override must not rescue a bad probe into
                # the legacy profile either.
                with self.assertRaises(ValueError):
                    closure.resolve_producer_profile(exe, env=self.env1)

    def test_probe_success_and_no_exe_legacy_unchanged(self) -> None:
        # Positive: supported producers keep their exact selection.
        exe0 = make_exe(self.root, "9.14.0")
        self.assertEqual(closure.exe_numeric_version(exe0), "9.14.0")
        libdir, is_9141 = closure.resolve_producer_profile(exe0, env={})
        self.assertEqual(libdir, closure._pinned_ghc_libdir())
        self.assertFalse(is_9141)
        # No-exe pure legacy callers keep the historical behaviour.
        self.assertIsNone(closure.exe_numeric_version(None))
        libdir, is_9141 = closure.resolve_producer_profile(None, env={})
        self.assertEqual(libdir, closure._pinned_ghc_libdir())
        self.assertFalse(is_9141)
        libdir, is_9141 = closure.resolve_producer_profile(
            None, env={"GHC_JVM_CAPTURE_LIBDIR": str(self.lib0)})
        self.assertEqual(libdir, self.lib0)
        self.assertFalse(is_9141)

    def test_unsupported_producer_still_refuses(self) -> None:
        exe = make_exe(self.root, "9.14.2")
        self.assertEqual(closure.exe_numeric_version(exe), "9.14.2")
        with self.assertRaises(ValueError):
            closure.resolve_producer_profile(exe, env={})

    # --- legacy regression --------------------------------------------
    def test_legacy_doc_check_unchanged(self) -> None:
        path = write_doc(self.root / "Data.List.jstg.json",
                         module="Data.List", unit="anything-1")
        self.assertTrue(closure._valid_unified_doc(path, "Data.List"))
        self.assertEqual(
            closure._missing_closure_docs(
                self.root, {"Data.List.jstg.json"}), [])


class TextIoClosureTest(unittest.TestCase):
    """471-doc preflight refusal: Parsec.Text{,.Lazy} closure documents
    import ``Data.Text.IO.readFile1`` / ``Data.Text.Lazy.IO.readFile1``
    (externals in those docs; the audit's exe-refusal stem match
    misattributes it to the ``Data.Text`` prefix). The text recipe must
    register those real modules plus their same-unit import
    ``Data.Text.Internal.IO`` under both producer profiles."""

    REQUIRED = {
        "Data.Text.IO": "text-2.1.3_Data.Text.IO.jstg.json",
        "Data.Text.Lazy.IO": "text-2.1.3_Data.Text.Lazy.IO.jstg.json",
        "Data.Text.Internal.IO":
            "text-2.1.3_Data.Text.Internal.IO.jstg.json",
    }
    # Same-unit imports of the required modules, from the pinned
    # text-2.1.3 sources (Data/Text/IO.hs, Data/Text/Lazy/IO.hs,
    # Data/Text/Internal/IO.hs); every target must also be registered.
    SAME_UNIT_IMPORTS = {
        "Data.Text.IO": {"Data.Text", "Data.Text.Internal.IO"},
        "Data.Text.Lazy.IO": {
            "Data.Text.Lazy", "Data.Text.Internal.IO",
            "Data.Text.Internal.Lazy", "Data.Text.Internal.Lazy.Fusion"},
        "Data.Text.Internal.IO": {
            "Data.Text", "Data.Text.Encoding",
            "Data.Text.Internal.Fusion", "Data.Text.Internal.Fusion.Types",
            "Data.Text.Internal.Fusion.Size", "Data.Text.Unsafe"},
    }

    def _text_specs(self) -> dict[str, tuple]:
        return {s[3]: s for s in closure.CLOSURE_SPECS
                if s[1] == "text-2.1.3"}

    # --- regression (failing-first) -----------------------------------
    def test_text_io_specs_registered(self) -> None:
        specs = self._text_specs()
        for module, filename in self.REQUIRED.items():
            with self.subTest(module=module):
                self.assertIn(module, specs)
                self.assertEqual(specs[module][0], filename)
                self.assertEqual(specs[module][2], "libraries/text")

    # --- positive ------------------------------------------------------
    def test_text_io_imports_complete_both_profiles(self) -> None:
        specs = self._text_specs()
        for module, targets in self.SAME_UNIT_IMPORTS.items():
            for target in targets:
                with self.subTest(module=module, target=target):
                    self.assertIn(target, specs)
        # Both producer profiles keep the text unit and its flags.
        self.assertEqual(
            closure._oot_opt_flags("text-2.1.3", is_9141=True),
            closure._oot_opt_flags("text-2.1.3", is_9141=False))
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            for bump, want in ((False, "text-2.1.3"),
                               (True, "text-2.1.3-9141")):
                lib = make_libdir(root / f"v{bump}", bump=bump)
                with self.subTest(bump=bump):
                    self.assertEqual(
                        closure.exact_unit_map(lib)["text-2.1.3"], want)

    # --- negative / refusal -------------------------------------------
    def test_text_canary_and_uniqueness(self) -> None:
        # No duplicate text spec filenames or modules (fail closed).
        text_all = [s for s in closure.CLOSURE_SPECS
                    if s[1] == "text-2.1.3"]
        self.assertEqual(len({s[0] for s in text_all}),
                         len({s[3] for s in text_all}))
        self.assertEqual(len(text_all),
                         len({s[0] for s in text_all}))
        with tempfile.TemporaryDirectory() as td:
            root = Path(td)
            # Absent new documents, and present-but-canary-less
            # documents, both trip the whole-unit text rebuild.
            self.assertIn("text-2.1.3",
                          closure._stale_batch_units(root))
            for module, filename in self.REQUIRED.items():
                (root / filename).write_text("{}", encoding="utf-8")
            self.assertIn("text-2.1.3",
                          closure._stale_batch_units(root))
            # Documents carrying the canary binders clear the unit.
            for filename, marker in closure.OOT_REQUIRED_CONTENT[
                    "text-2.1.3"]:
                (root / filename).write_text(marker, encoding="utf-8")
            self.assertNotIn("text-2.1.3",
                             closure._stale_batch_units(root))


if __name__ == "__main__":
    unittest.main()
