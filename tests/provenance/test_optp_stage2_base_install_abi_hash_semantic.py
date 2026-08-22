#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-BASE-INSTALL-ABI-HASH semantic tests (fail-first on live).

Captured shape (600000Z): base install modes=--abi-hash leftover=236 rsp=0 n=40
err=missing-source; -fbuilding-cabal-package -XNoImplicitPrelude, no --make,
no -no-hs-main. Live (8c4fb4f1) lacks install probe; proposed (610000Z) cwd-only
shadow. Not wired.
"""
from __future__ import annotations

import hashlib
import importlib.util
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T610000Z-0020-p-det-optp-stage2-base-install-abi-hash-semantic"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
CAPTURE_WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T600000Z-0020-p-det-optp-stage2-base-install-capture-wire"
)
CONFIGURE_CAPTURE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T500000Z-0020-p-det-optp-stage2-base-capture-wire"
)
LIVE_SHA = (
    "8c4fb4f12fa98b1359576fc93ad782436376ae9cf5786a1954d9753f91376f84"
)
CAPTURE_LINE_SHA = (
    "3d4176551b9ff6055e18cf5fece3dce2423ce578acf742f8ebd7577ff0a598b8"
)
CONFIGURE_CAPTURE_LINE_SHA = (
    "603f926ca7f842f1b1c064f878d0a524da5fa13a2987ed39cf8edea16b2844c5"
)
SHADOW = ".p-det-optp-out-stable"
BASE_SUFFIX = (
    "stage2/build/host/aarch64-apple-darwin/"
    "base-4.22.0.0/build/autogen/cabal_macros.h"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_install_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _tree(suffix: str):
    td = tempfile.TemporaryDirectory(prefix="optp-install-abi-")
    root = Path(td.name)
    out = root / "out"
    cwd = root / "cwd"
    out.mkdir()
    cwd.mkdir()
    macros = out / suffix
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET_INSTALL_ABI 1\n")
    return td, out, cwd, macros


def _base_install_capture_argv(macros: Path, out: Path, cwd: Path) -> list[str]:
    """Argv class matching 600000Z base install capture (rsp=0 glued-flag shape)."""
    tmp = cwd / "tmp"
    tmp.mkdir(exist_ok=True)
    pkgdb = out / "stage2" / "package.conf.d"
    pkgdb.mkdir(parents=True, exist_ok=True)
    dist = out / "stage2/build/host/aarch64-apple-darwin/base-4.22.0.0/dist/build"
    dist.mkdir(parents=True, exist_ok=True)
    return [
        "-package-env" + str(out / "package-env"),
        "--abi-hash",
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir" + str(tmp),
        "-odir" + str(tmp / "o"),
        "-hidir" + str(tmp / "h"),
        "-hiedir" + str(tmp / "hi"),
        "-stubdir" + str(tmp / "stub"),
        "-i" + str(cwd),
        "-i" + str(dist),
        "-i" + str(cwd / "extra1"),
        "-i" + str(cwd / "extra2"),
        "-i" + str(cwd / "extra3"),
        "-I" + str(cwd / "include"),
        "-I" + str(cwd / "include2"),
        "-I" + str(cwd / "include3"),
        "-optP-include",
        "-optP" + str(macros),
        "-this-unit-id",
        "base-4.22.0.0-inplace",
        "-hide-all-packages",
        "-Wmissing-home-modules",
        "-no-user-package-db",
        "-package-db" + str(pkgdb),
        "-package-db" + str(out / "global-package-db"),
        "-package-id",
        "ghc-9.14-inplace",
        "-package-id",
        "ghc-bignum-1.0-inplace",
        "-XHaskell2010",
        "-XNoImplicitPrelude",
        "GHC.Base",
        "GHC.Num",
        "GHC.List",
        "Prelude",
    ]


def _optp_path_token(argv: list[str]) -> str:
    for tok in argv:
        if tok.startswith("-optP") and tok != "-optP-include":
            return tok
    raise AssertionError("no -optP path token")


class BaseInstallAbiHashPinTests(unittest.TestCase):
    def test_hashes(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertNotEqual(_sha256(LIVE), _sha256(PROPOSED))
        self.assertIn(
            "is_cabal_library_abi_hash_install_optp_probe",
            PROPOSED.read_text(encoding="utf-8"),
        )
        self.assertNotIn(
            "is_cabal_library_abi_hash_install_optp_probe",
            LIVE.read_text(encoding="utf-8"),
        )

    def test_capture_evidence_pinned(self) -> None:
        cap = CAPTURE_WIRE / "captured/base-install-optp-argv-capture.txt"
        self.assertEqual(_sha256(cap), CAPTURE_LINE_SHA)
        text = cap.read_text(encoding="utf-8")
        self.assertIn("modes=--abi-hash", text)
        self.assertIn("err=missing-source", text)
        self.assertIn("rsp=0", text)
        self.assertNotIn("modes=--make", text)

    def test_configure_capture_distinct(self) -> None:
        cap = CONFIGURE_CAPTURE / "captured/base-optp-argv-capture.txt"
        self.assertEqual(_sha256(cap), CONFIGURE_CAPTURE_LINE_SHA)
        text = cap.read_text(encoding="utf-8")
        self.assertIn("modes=--make", text)
        self.assertNotIn("modes=--abi-hash", text)


class BaseInstallAbiHashFailFirstTests(unittest.TestCase):
    def test_live_install_capture_argv_missing_source(self) -> None:
        live = _load(LIVE)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_install_capture_argv(macros, out, cwd)
            expanded = live.expand_response(argv)
            self.assertFalse(live.is_cabal_library_make_optp_probe(expanded, str(out)))
            self.assertFalse(
                hasattr(live, "is_cabal_library_abi_hash_install_optp_probe")
            )
            self.assertFalse(live.is_pure_query_passthrough(expanded))
            with self.assertRaises(live.OptPOutStableError) as ctx:
                live.transform(argv, str(out), str(cwd))
            self.assertEqual(live.error_code(ctx.exception), "missing-source")
        finally:
            td.cleanup()


class BaseInstallAbiHashProposedTests(unittest.TestCase):
    def _assert_shadow_rewrite(
        self, m, argv: list[str], out: Path, cwd: Path, suffix: str
    ) -> None:
        result = m.transform(argv, str(out), str(cwd))
        self.assertFalse(result.passthrough)
        self.assertEqual(result.source_dirs, [os.path.realpath(str(cwd))])
        optp = _optp_path_token(result.argv)
        rel = optp[len("-optP") :]
        self.assertTrue(rel.startswith(SHADOW + "/"))
        self.assertEqual(rel, SHADOW + "/" + suffix)
        shadow_copy = cwd / rel
        self.assertTrue(shadow_copy.is_file())
        self.assertNotIn("-I.", result.argv)

    def test_proposed_install_capture_transform(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_install_capture_argv(macros, out, cwd)
            expanded = prop.expand_response(argv)
            self.assertTrue(
                prop.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out))
            )
            self.assertFalse(prop.is_cabal_library_make_optp_probe(expanded, str(out)))
            self._assert_shadow_rewrite(prop, argv, out, cwd, BASE_SUFFIX)
        finally:
            td.cleanup()

    def test_proposed_pure_abi_hash_passthrough_unchanged(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = ["-optP-include", "-optP" + str(macros), "--abi-hash"]
            expanded = prop.expand_response(argv)
            self.assertTrue(prop.is_pure_query_passthrough(expanded))
            self.assertFalse(
                prop.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out))
            )
            result = prop.transform(argv, str(out), str(cwd))
            self.assertTrue(result.passthrough)
            self.assertEqual(result.argv, argv)
            self.assertFalse((cwd / SHADOW).exists())
        finally:
            td.cleanup()


class BaseInstallAbiHashNegativeTests(unittest.TestCase):
    def test_probe_false_with_make_overlap(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_install_capture_argv(macros, out, cwd)
            argv[1] = "--make"
            argv.insert(2, "--abi-hash")
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out))
            )
            self.assertFalse(
                prop.is_cabal_library_make_optp_probe(expanded, str(out))
            )
        finally:
            td.cleanup()

    def test_probe_false_with_no_hs_main(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = _base_install_capture_argv(macros, out, cwd) + ["-no-hs-main"]
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out))
            )
            self.assertFalse(prop.is_cabal_make_optp_probe(expanded, str(out)))
            with self.assertRaises(prop.OptPOutStableError) as ctx:
                prop.transform(argv, str(out), str(cwd))
            self.assertEqual(prop.error_code(ctx.exception), "missing-source")
        finally:
            td.cleanup()

    def test_probe_false_without_x_no_implicit_prelude(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = [
                a
                for a in _base_install_capture_argv(macros, out, cwd)
                if a != "-XNoImplicitPrelude"
            ]
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out))
            )
            with self.assertRaises(prop.OptPOutStableError) as ctx:
                prop.transform(argv, str(out), str(cwd))
            self.assertEqual(prop.error_code(ctx.exception), "missing-source")
        finally:
            td.cleanup()

    def test_probe_false_without_fbuilding(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = [
                a
                for a in _base_install_capture_argv(macros, out, cwd)
                if a != "-fbuilding-cabal-package"
            ]
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out))
            )
            with self.assertRaises(prop.OptPOutStableError):
                prop.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_mixed_c_mode_fail_closed(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = [
                "-c",
                "--abi-hash",
                "-fbuilding-cabal-package",
                "-XNoImplicitPrelude",
                "-optP-include",
                "-optP" + str(macros),
                "Prelude",
            ]
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out))
            )
            with self.assertRaises(prop.OptPOutStableError):
                prop.transform(argv, str(out), str(cwd))
        finally:
            td.cleanup()

    def test_mixed_numeric_version_query_not_matched(self) -> None:
        prop = _load(PROPOSED)
        td, out, cwd, macros = _tree(BASE_SUFFIX)
        try:
            argv = [
                "--abi-hash",
                "--numeric-version",
                "-fbuilding-cabal-package",
                "-XNoImplicitPrelude",
                "-optP-include",
                "-optP" + str(macros),
                "Prelude",
            ]
            expanded = prop.expand_response(argv)
            self.assertFalse(
                prop.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out))
            )
        finally:
            td.cleanup()


class BaseInstallAbiHashBoundaryTests(unittest.TestCase):
    def test_library_make_probe_body_unchanged_on_proposed(self) -> None:
        live = LIVE.read_text(encoding="utf-8")
        prop = PROPOSED.read_text(encoding="utf-8")
        idx = live.index("def is_cabal_library_make_optp_probe")
        end = live.index("\n\n\ndef is_pure_query_passthrough", idx)
        live_fn = live[idx:end]
        prop_idx = prop.index("def is_cabal_library_make_optp_probe")
        prop_end = prop.index(
            "\n\n\ndef is_cabal_library_abi_hash_install_optp_probe", prop_idx
        )
        self.assertEqual(live_fn, prop[prop_idx:prop_end])

    def test_make_exe_probe_body_unchanged_on_proposed(self) -> None:
        live = LIVE.read_text(encoding="utf-8")
        prop = PROPOSED.read_text(encoding="utf-8")
        idx = live.index("def is_cabal_make_optp_probe")
        end = live.index("\n\n\ndef is_cabal_library_make_optp_probe", idx)
        live_fn = live[idx:end]
        prop_idx = prop.index("def is_cabal_make_optp_probe")
        prop_end = prop.index("\n\n\ndef is_cabal_library_make_optp_probe", prop_idx)
        self.assertEqual(live_fn, prop[prop_idx:prop_end])


if __name__ == "__main__":
    unittest.main()
