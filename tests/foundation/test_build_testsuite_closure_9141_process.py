#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the .1 process pinned-source profile.

Regression: a real 9.14.1 producer failed closed on every run because
the spec unit is ``process-1.6.29.0`` (the .0 tarball recipe) while the
9.14.1 libdir registers ``process-1.6.26.1-<hash>``.
Positive: under the .1 profile the map selects the pinned raw-src
``process-1.6.26.1`` source (validated ``process.cabal`` version plus
every spec module present) and maps the unchanged spec spelling to
the exact registration; the real pinned source/libdir map too.
Refusal: missing/mismatched pinned source, any other process
registration version, a non-9.1401.0 ``ghc-internal`` registration and
unsupported *real* producer versions all fail closed. Legacy .0
behaviour (bare ids, two-part ``9.14`` oracle, fake script producers)
is unchanged. Light pure tests only: fixture libdirs/sources, the
real store trees when present, and fake ``--numeric-version`` echoes.
"""
from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import build_testsuite_closure as closure  # noqa: E402

PROCESS = closure.PROCESS_SPEC_UNIT
REAL_LIBDIR = Path(
    "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1"
    "/lib/ghc-9.14.1/lib")


def _conf(pkgdb: Path, name: str, ver: str, exact: str) -> None:
    (pkgdb / f"{exact}.conf").write_text(
        f"name: {name}\nversion: {ver}\nid: {exact}\nkey: {exact}\n",
        encoding="utf-8")


def make_libdir(root: Path, *, process_ver: str = "1.6.26.1",
                internal_ver: str = "9.1401.0",
                internal_id: str | None = None,
                cache: bool = True, settings: bool = True) -> Path:
    lib = root / "lib"
    pkgdb = lib / "package.conf.d"
    pkgdb.mkdir(parents=True)
    if cache:
        (pkgdb / "package.cache").write_text("", encoding="utf-8")
    if settings:
        (lib / "settings").write_text("settings\n", encoding="utf-8")
    _conf(pkgdb, "base", "4.22.0.0", "base-4.22.0.0-1a0f")
    _conf(pkgdb, "process", process_ver, f"process-{process_ver}-447f")
    iid = internal_id or f"ghc-internal-{internal_ver}-9891"
    _conf(pkgdb, "ghc-internal", internal_ver, iid)
    return lib


def make_process_source(root: Path, *, version: str = "1.6.26.1",
                        skip_module: str | None = None) -> Path:
    pkg = root / "libraries" / "process"
    pkg.mkdir(parents=True)
    (pkg / "process.cabal").write_text(
        f"name: process\nversion: {version}\n", encoding="utf-8")
    for spec in closure.CLOSURE_SPECS:
        if spec[1] != PROCESS or spec[3] == skip_module:
            continue
        mod = pkg / (spec[3].replace(".", "/") + ".hs")
        mod.parent.mkdir(parents=True, exist_ok=True)
        mod.write_text("-- fixture\n", encoding="utf-8")
    return pkg


def make_exe(root: Path, version: str, *, real: bool = False) -> Path:
    exe = root / f"ghc-{version}"
    if real:  # Mach-O magic header; execution stub appends a script body
        exe.write_bytes(b"\xcf\xfa\xed\xfe" + b"\x00" * 28)
        with exe.open("ab") as fh:
            fh.write(f"#!/bin/sh\necho {version}\n".encode())
    else:
        exe.write_text(f"#!/bin/sh\necho {version}\n", encoding="utf-8")
    exe.chmod(0o755)
    return exe


class Profile9141ProcessTest(unittest.TestCase):
    def setUp(self) -> None:
        self.tmp = tempfile.TemporaryDirectory()
        self.root = Path(self.tmp.name)
        self.lib1 = make_libdir(self.root / "v1")
        self.src1 = make_process_source(self.root / "src1")

    def tearDown(self) -> None:
        self.tmp.cleanup()

    # --- regression / positive: real map under validated source ----
    def test_process_9141_map_with_validated_source(self) -> None:
        with mock.patch.object(closure, "PINNED_9141_PROCESS_SOURCE",
                               self.src1):
            unit_map = closure.exact_unit_map(
                self.lib1, known_units=[PROCESS, "ghc-internal",
                                        "base-4.22.0.0"], is_9141=True)
            root = closure._validate_pinned_9141_process_source()
        self.assertEqual(root, self.src1)
        self.assertEqual(unit_map[PROCESS], "process-1.6.26.1-447f")
        # Spec spelling itself is retained for the .0 recipe/filenames.
        self.assertEqual(PROCESS, "process-1.6.29.0")
        self.assertEqual(unit_map["ghc-internal"], "ghc-internal")

    def test_real_pinned_source_and_libdir_map(self) -> None:
        real_src = closure.PINNED_9141_PROCESS_SOURCE
        if not (real_src / "process.cabal").is_file():
            self.skipTest("pinned 9.14.1 raw-src process source absent")
        root = closure._validate_pinned_9141_process_source()
        self.assertEqual(root, real_src)
        if REAL_LIBDIR.is_dir():
            unit_map = closure.exact_unit_map(
                REAL_LIBDIR, known_units=[PROCESS, "ghc-internal",
                                          "base-4.22.0.0"], is_9141=True)
            self.assertEqual(unit_map[PROCESS], "process-1.6.26.1-447f")
            self.assertTrue(
                unit_map["base-4.22.0.0"].startswith("base-4.22.0.0-"))

    # --- refusal: source must match, no pretending ------------------
    def test_missing_pinned_source_refuses_9141(self) -> None:
        with mock.patch.object(closure, "PINNED_9141_PROCESS_SOURCE",
                               self.root / "absent"):
            with self.assertRaises(ValueError) as ctx:
                closure.exact_unit_map(self.lib1, known_units=[PROCESS],
                                       is_9141=True)
        self.assertIn(PROCESS, str(ctx.exception))

    def test_wrong_cabal_version_refuses(self) -> None:
        bad = make_process_source(self.root / "badsrc", version="1.6.29.0")
        with mock.patch.object(closure, "PINNED_9141_PROCESS_SOURCE", bad):
            with self.assertRaises(ValueError) as ctx:
                closure._validate_pinned_9141_process_source()
        self.assertIn("1.6.29.0", str(ctx.exception))
        self.assertIn("1.6.26.1", str(ctx.exception))

    def test_missing_module_refuses(self) -> None:
        bad = make_process_source(self.root / "shortsrc",
                                  skip_module="System.Process.Posix")
        with mock.patch.object(closure, "PINNED_9141_PROCESS_SOURCE", bad):
            with self.assertRaises(ValueError) as ctx:
                closure._validate_pinned_9141_process_source()
        self.assertIn("System.Process.Posix", str(ctx.exception))

    def test_other_process_version_refuses_even_with_source(self) -> None:
        lib = make_libdir(self.root / "v127", process_ver="1.6.27.0")
        with mock.patch.object(closure, "PINNED_9141_PROCESS_SOURCE",
                               self.src1):
            with self.assertRaises(ValueError) as ctx:
                closure.exact_unit_map(lib, known_units=[PROCESS],
                                       is_9141=True)
        self.assertIn(PROCESS, str(ctx.exception))

    def test_legacy_registration_also_refuses_under_9141(self) -> None:
        lib = make_libdir(self.root / "v0reg", process_ver="1.6.29.0")
        with mock.patch.object(closure, "PINNED_9141_PROCESS_SOURCE",
                               self.src1):
            with self.assertRaises(ValueError):
                closure.exact_unit_map(lib, known_units=[PROCESS],
                                       is_9141=True)

    def test_ghc_internal_wrong_version_refuses_9141(self) -> None:
        lib = make_libdir(self.root / "badint", internal_ver="9.1400.0")
        with mock.patch.object(closure, "PINNED_9141_PROCESS_SOURCE",
                               self.src1):
            with self.assertRaises(ValueError) as ctx:
                closure.exact_unit_map(lib, known_units=["ghc-internal"],
                                       is_9141=True)
        self.assertIn("ghc-internal", str(ctx.exception))
        self.assertIn("9.1401.0", str(ctx.exception))

    # --- libdir selection: CAPTURE env / PATH ghc, settings+cache ---
    def test_9141_override_requires_settings_and_cache(self) -> None:
        exe = make_exe(self.root, "9.14.1")
        for name, kw in (("nocache", {"cache": False}),
                         ("nosettings", {"settings": False})):
            lib = make_libdir(self.root / name, **kw)
            with self.assertRaises(ValueError):
                closure.resolve_producer_profile(
                    exe, env={"GHC_JVM_CAPTURE_LIBDIR": str(lib)})

    def test_no_hardcoded_9141_libdir(self) -> None:
        self.assertFalse(hasattr(closure, "GHC_9_14_1_LIBDIR"))

    def test_unsupported_real_producer_refuses_no_legacy(self) -> None:
        exe = make_exe(self.root, "9.14.2")
        with self.assertRaises(ValueError) as ctx:
            closure.resolve_producer_profile(exe, env={})
        self.assertIn("9.14.2", str(ctx.exception))

    def test_package_cache_is_in_stamp(self) -> None:
        exe = make_exe(self.root, "9.14.1")
        fp1 = closure.unified_producer_fingerprint(exe, self.lib1)
        cache = self.lib1 / "package.conf.d" / "package.cache"
        cache.write_text("mutated\n", encoding="utf-8")
        fp2 = closure.unified_producer_fingerprint(exe, self.lib1)
        self.assertIsNotNone(fp1)
        self.assertNotEqual(fp1, fp2)

    # --- legacy regression: .0 unchanged, fakes keep working --------
    def test_legacy_map_without_flag_unchanged(self) -> None:
        lib = make_libdir(self.root / "v0", process_ver="1.6.29.0",
                          internal_ver="9.1400.0",
                          internal_id="ghc-internal")
        unit_map = closure.exact_unit_map(
            lib, known_units=[PROCESS, "ghc-internal"])
        self.assertEqual(unit_map[PROCESS], "process-1.6.29.0-447f")
        self.assertEqual(unit_map["ghc-internal"], "ghc-internal")

    def test_two_part_914_oracle_is_legacy(self) -> None:
        exe = make_exe(self.root, "9.14")
        libdir, is_9141 = closure.resolve_producer_profile(exe, env={})
        self.assertEqual(libdir, closure._pinned_ghc_libdir())
        self.assertFalse(is_9141)

    def test_legacy_compiler_rejects_release_override(self) -> None:
        lib = make_libdir(self.root / "release")
        with self.assertRaisesRegex(ValueError, "9.14.1"):
            closure.resolve_producer_profile(make_exe(self.root, "9.14"),
                                             env={"GHC_JVM_CAPTURE_LIBDIR": str(lib)})

    def test_pretty_exports_workers_for_release_importers(self) -> None:
        # GHC.Boot.TH.PprLib imports the specialized cat_$s$wsep1.
        flags = closure._oot_opt_flags
        self.assertEqual(flags("pretty-1.1.3.6", is_9141=True), ["-O2"])
        self.assertEqual(flags("pretty-1.1.3.6"), ["-O1"])
        self.assertEqual(flags("pretty-1.1.3.60", is_9141=True), ["-O1"])

    def test_repeated_registration_field_is_ambiguous(self) -> None:
        lib = make_libdir(self.root / "bad")
        conf = next((lib / "package.conf.d").glob("process-*.conf"))
        with conf.open("a") as out:
            out.write("\nid: unrelated\n")
        with self.assertRaisesRegex(ValueError, "duplicate id"):
            closure.exact_unit_map(lib, known_units=[PROCESS], is_9141=True)


if __name__ == "__main__":
    unittest.main()
