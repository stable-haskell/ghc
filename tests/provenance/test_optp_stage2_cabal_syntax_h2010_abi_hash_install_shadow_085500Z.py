#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""085500Z: H2010 --abi-hash install must use library_make_shadow_root."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import stat
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-25T085500Z-0020-p-det-optp-stage2-cabal-syntax-h2010-abi-hash-install-shadow"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = "8e49b028d10595fe9f91bda06b0fdba9a389988567e90a38aca8d2327f2819fe"
LIVE_SHA = "ef2a80fb9eed1c117238bc7dfdf8bb172332581a27697e3e5c2c5b8818ea5c33"
SHADOW = ".p-det-optp-out-stable"
CABAL_SUFFIX = (
    "stage2/store/host/aarch64-apple-darwin/lib/Cabal-syntax-3.17.0.0/cabal_macros.h"
)
MODULES = (
    ROOT
    / "oracle/0001/evidence/"
    "2026-08-22T670000Z-0020-p-det-optp-stage2-cabal-syntax-forensic/"
    "verified/module-list-140.txt"
)


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_abi_h2010_" + path.stem, path)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _module_names() -> list[str]:
    return [ln.strip() for ln in MODULES.read_text().splitlines() if ln.strip()]


def _tree():
    td = tempfile.TemporaryDirectory(prefix="optp-abi-h2010-")
    root = Path(td.name)
    out = root / "out"
    pkg = root / "pkg"
    build = pkg / "build"
    out.mkdir()
    pkg.mkdir()
    build.mkdir()
    (pkg / "src" / "Distribution" / "Compat").mkdir(parents=True)
    (pkg / "src" / "Distribution" / "Compat" / "Prelude.hs").write_text(
        "module Distribution.Compat.Prelude where\n", encoding="utf-8"
    )
    macros = out / CABAL_SUFFIX
    macros.parent.mkdir(parents=True, exist_ok=True)
    macros.write_bytes(b"#define PDET_CABAL_SYNTAX 1\n")
    (out / "pkgdb").mkdir()
    return td, out, pkg, build, macros


def _abi_hash_h2010_argv(
    macros: Path,
    out: Path,
    build: Path,
    pkgdb: Path,
    pkg: Path,
    modules: list[str],
) -> list[str]:
    od = str(build)
    src = str((pkg / "src").resolve())
    head = [
        "-package-env" + str(out / "package-env"),
        "--abi-hash",
        "-fbuilding-cabal-package",
        "-O",
        "-outputdir" + od,
        "-odir" + od,
        "-hidir" + od,
        "-hiedir" + od,
        "-stubdir" + od,
        "-i" + src,
        "-i/s2",
        "-i/s3",
        "-I/i1",
        "-optP-include",
        "-optP" + str(macros),
        "-this-unit-id",
        "Cabal-syntax-3.17.0.0-inplace",
        "-hide-all-packages",
        "-no-user-package-db",
        "-package-db",
        str(pkgdb),
        "-package-db",
        str(out / "pkgdb2"),
        "-XHaskell2010",
        "-ghcversion-file/version",
        "-O0",
    ]
    for pid in [f"dep{i}-1.0-inplace" for i in range(16)]:
        head.extend(["-package-id", pid])
    return head + modules


def _optp_path_token(argv: list[str]) -> str:
    tokens = [
        a
        for a in argv
        if a.startswith("-optP") and a != "-optP-include" and len(a) > len("-optP")
    ]
    if len(tokens) != 1:
        raise AssertionError(tokens)
    return tokens[0]


class AbiHashH2010InstallShadowFailFirstTests(unittest.TestCase):
    def test_base_readonly_cwd_identify_source_dirs_not_writable(self) -> None:
        base = _load(BASE)
        live = _load(LIVE)
        mods = ["Distribution.Compat.Prelude"]
        td, out, pkg, build, macros = _tree()
        try:
            argv = _abi_hash_h2010_argv(macros, out, build, out / "pkgdb", pkg, mods)
            expanded = base.expand_response(argv)
            self.assertFalse(
                hasattr(base, "is_cabal_library_abi_hash_haskell2010_install_optp_probe")
            )
            self.assertTrue(
                live.is_cabal_library_abi_hash_haskell2010_install_optp_probe(
                    expanded, str(out)
                )
            )
            self.assertEqual(
                base.resolve_transform_branch(expanded, str(out)),
                ("identify_source_dirs", 6),
            )
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            with self.assertRaises(base.OptPOutStableError) as ctx:
                base.transform(argv, str(out), str(pkg))
            self.assertEqual(str(ctx.exception), "source dir is not writable")
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()

    def test_live_readonly_cwd_outputdir_shadow(self) -> None:
        live = _load(LIVE)
        mods = ["Distribution.Compat.Prelude"]
        td, out, pkg, build, macros = _tree()
        try:
            argv = _abi_hash_h2010_argv(macros, out, build, out / "pkgdb", pkg, mods)
            os.chmod(pkg, stat.S_IRUSR | stat.S_IXUSR)
            expanded = live.expand_response(argv)
            self.assertEqual(
                live.resolve_transform_branch(expanded, str(out)),
                ("h2010_abi_hash_install", 6),
            )
            result = live.transform(argv, str(out), str(pkg))
            optp = _optp_path_token(result.argv)
            rel = optp[len("-optP") :]
            self.assertTrue(rel.startswith("build/" + SHADOW + "/"))
            self.assertEqual(result.source_dirs, [os.path.realpath(str(build))])
            self.assertTrue((pkg / rel).is_file())
        finally:
            os.chmod(pkg, 0o755)
            td.cleanup()


class AbiHashH2010InstallShadowBoundaryTests(unittest.TestCase):
    def test_nip_abi_hash_install_unchanged(self) -> None:
        live = _load(LIVE)
        td, out, pkg, build, macros = _tree()
        try:
            argv = [
                "-package-env" + str(out / "package-env"),
                "--abi-hash",
                "-fbuilding-cabal-package",
                "-O",
                "-outputdir" + str(build),
                "-optP-include",
                "-optP" + str(macros),
                "-XNoImplicitPrelude",
                "Prelude",
            ]
            expanded = live.expand_response(argv)
            self.assertTrue(live.is_cabal_library_abi_hash_install_optp_probe(expanded, str(out)))
            self.assertFalse(
                live.is_cabal_library_abi_hash_haskell2010_install_optp_probe(
                    expanded, str(out)
                )
            )
            self.assertEqual(
                live.resolve_transform_branch(expanded, str(out)),
                ("abi_hash_install", 5),
            )
        finally:
            td.cleanup()

    def test_h2010_make_probe_unchanged(self) -> None:
        live = _load(LIVE)
        td, out, pkg, build, macros = _tree()
        try:
            argv = [
                "-package-env" + str(out / "package-env"),
                "--make",
                "-fbuilding-cabal-package",
                "-outputdir" + str(build),
                "-odir" + str(build),
                "-optP-include",
                "-optP" + str(macros),
                "-hide-all-packages",
                "-XHaskell2010",
                "Prelude",
            ]
            expanded = live.expand_response(argv)
            self.assertTrue(
                live.is_cabal_library_make_haskell2010_optp_probe(expanded, str(out))
            )
            self.assertFalse(
                live.is_cabal_library_abi_hash_haskell2010_install_optp_probe(
                    expanded, str(out)
                )
            )
        finally:
            td.cleanup()

    def test_pure_abi_hash_passthrough_unchanged(self) -> None:
        live = _load(LIVE)
        argv = ["--abi-hash"]
        self.assertTrue(live.transform(argv, "/out", "/cwd").passthrough)


class AbiHashH2010InstallShadowEvidenceTests(unittest.TestCase):
    def test_pins_and_evidence(self) -> None:
        self.assertEqual(hashlib.sha256(BASE.read_bytes()).hexdigest(), BASE_SHA)
        self.assertEqual(hashlib.sha256(LIVE.read_bytes()).hexdigest(), LIVE_SHA)
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["live_helper_sha256"], LIVE_SHA)
        self.assertEqual(m["base_helper_sha256"], BASE_SHA)


if __name__ == "__main__":
    unittest.main()
