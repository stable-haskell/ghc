#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""081200Z: -package-env=- sentinel must not be absolutized under exec_cwd.

073400Z FACT: GHC reported package environment
`…/capwlpx…-source/Cabal-syntax/=-` not found (4-line Cabal-syntax log).

Verified offline: base `e7282a3d…` `absolutize_non_optp_path_args` joins
attached `-package-env=-` suffix `=-` to exec_cwd.
"""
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
    "2026-08-24T081200Z-0020-p-det-optp-stage2-cabal-syntax-h2010-package-env-absolutize"
)
BASE = EV / "base_optp_out_stable.py"
BASE_SHA = (
    "e7282a3d6ab975028b281392c0a05f478661b3041fbd4fffd977242d3927912e"
)
LIVE_SHA = (
    "b8c58f6f51ce0d61cfb1b5fc59432d181fe9dadd0bf8b3be25bb09b1576b2d86"
)
STORE_SRC = "capwlpxvcr7gn2c19sdwbs56hmjyxw55-source"
STORE_OUT = "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-ghc-jvm-out"
SHADOW = ".p-det-optp-out-stable"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_pkgenv_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _cabal_syntax_cross_store_tree(mod):
    td = tempfile.TemporaryDirectory(prefix="optp-pkgenv-")
    root = Path(td.name)
    nix_store = root / "nix" / "store"
    src_pkg = nix_store / STORE_SRC / "Cabal-syntax"
    src_pkg.mkdir(parents=True)
    (src_pkg / "src").mkdir()
    out = nix_store / STORE_OUT
    build = (
        out
        / "stage2"
        / "build"
        / "host"
        / "aarch64-apple-darwin"
        / "Cabal-syntax-3.17.0.0"
        / "build"
    )
    build.mkdir(parents=True)
    macros = build / "autogen" / "cabal_macros.h"
    macros.parent.mkdir(parents=True)
    macros.write_text("#define X 1\n", encoding="utf-8")
    os.chmod(src_pkg, stat.S_IRUSR | stat.S_IXUSR)
    os.chmod(src_pkg.parent, stat.S_IRUSR | stat.S_IXUSR)
    return td, out, src_pkg, build, macros


class PackageEnvPinTests(unittest.TestCase):
    def test_base_helper_frozen(self) -> None:
        self.assertEqual(_sha256(BASE), BASE_SHA)

    def test_live_helper_matches_proposed(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(
            _sha256(EV / "proposed_optp_out_stable.py"), LIVE_SHA
        )


class PackageEnvFailFirstTests(unittest.TestCase):
    def test_base_absolutize_breaks_attached_package_env_equals_dash(self) -> None:
        base = _load(BASE)
        td, _out, src_pkg, _build, _macros = _cabal_syntax_cross_store_tree(base)
        try:
            cwd = os.path.realpath(str(src_pkg))
            out_argv = base.absolutize_non_optp_path_args(
                ["-package-env=-", "--make", "Dummy"], cwd
            )
            self.assertEqual(out_argv[0], "-package-env" + cwd + "/=-")
        finally:
            os.chmod(src_pkg, 0o755)
            os.chmod(src_pkg.parent, 0o755)
            td.cleanup()

    def test_base_absolutize_breaks_separate_package_env_dash(self) -> None:
        base = _load(BASE)
        td, _out, src_pkg, _build, _macros = _cabal_syntax_cross_store_tree(base)
        try:
            cwd = os.path.realpath(str(src_pkg))
            out_argv = base.absolutize_non_optp_path_args(
                ["-package-env", "-", "--make", "Dummy"], cwd
            )
            self.assertEqual(out_argv[0:2], ["-package-env", cwd + "/-"])
        finally:
            os.chmod(src_pkg, 0o755)
            os.chmod(src_pkg.parent, 0o755)
            td.cleanup()

    def test_base_transform_cross_store_still_sets_exec_cwd(self) -> None:
        base = _load(BASE)
        td, out, src_pkg, build, macros = _cabal_syntax_cross_store_tree(base)
        try:
            argv = [
                "-package-env=-",
                "--make",
                "-fbuilding-cabal-package",
                "-XHaskell2010",
                "-hide-all-packages",
                "-optP-include",
                "-optP" + str(macros),
                "-outputdir" + str(build),
                "-odir" + str(build),
                "-i" + str(src_pkg / "src"),
                "Distribution.Fields",
            ]
            result = base.transform(argv, str(out), str(src_pkg))
            self.assertIsNotNone(result.exec_cwd)
            self.assertTrue(
                any(a.endswith("/=-") or "/=-" in a for a in result.argv),
                result.argv,
            )
        finally:
            os.chmod(src_pkg, 0o755)
            os.chmod(src_pkg.parent, 0o755)
            td.cleanup()


class PackageEnvPositiveTests(unittest.TestCase):
    def test_live_preserves_attached_package_env_equals_dash(self) -> None:
        live = _load(LIVE)
        td, _out, src_pkg, _build, _macros = _cabal_syntax_cross_store_tree(live)
        try:
            cwd = os.path.realpath(str(src_pkg))
            out_argv = live.absolutize_non_optp_path_args(
                ["-package-env=-", "--make", "Dummy"], cwd
            )
            self.assertEqual(out_argv[0], "-package-env=-")
        finally:
            os.chmod(src_pkg, 0o755)
            os.chmod(src_pkg.parent, 0o755)
            td.cleanup()

    def test_live_preserves_separate_package_env_dash(self) -> None:
        live = _load(LIVE)
        td, _out, src_pkg, _build, _macros = _cabal_syntax_cross_store_tree(live)
        try:
            cwd = os.path.realpath(str(src_pkg))
            out_argv = live.absolutize_non_optp_path_args(
                ["-package-env", "-", "--make", "Dummy"], cwd
            )
            self.assertEqual(out_argv[0:2], ["-package-env", "-"])
        finally:
            os.chmod(src_pkg, 0o755)
            os.chmod(src_pkg.parent, 0o755)
            td.cleanup()

    def test_live_cross_store_transform_keeps_package_env_sentinel(self) -> None:
        live = _load(LIVE)
        td, out, src_pkg, build, macros = _cabal_syntax_cross_store_tree(live)
        try:
            argv = [
                "-package-env=-",
                "--make",
                "-fbuilding-cabal-package",
                "-XHaskell2010",
                "-hide-all-packages",
                "-optP-include",
                "-optP" + str(macros),
                "-outputdir" + str(build),
                "-odir" + str(build),
                "-i" + str(src_pkg / "src"),
                "Distribution.Fields",
            ]
            result = live.transform(argv, str(out), str(src_pkg))
            self.assertIsNotNone(result.exec_cwd)
            self.assertIn("-package-env=-", result.argv)
            self.assertFalse(any("/=-" in a for a in result.argv))
        finally:
            os.chmod(src_pkg, 0o755)
            os.chmod(src_pkg.parent, 0o755)
            td.cleanup()


class PackageEnvBoundaryTests(unittest.TestCase):
    def test_live_still_absolutizes_real_relative_package_env_file(self) -> None:
        live = _load(LIVE)
        td = tempfile.TemporaryDirectory(prefix="optp-pkgenv-file-")
        try:
            cwd = Path(td.name) / "pkg"
            cwd.mkdir()
            env = cwd / "env" / "default.env"
            env.parent.mkdir()
            env.write_text("{}", encoding="utf-8")
            cwd_real = os.path.realpath(str(cwd))
            env_real = os.path.realpath(str(env))
            out_argv = live.absolutize_non_optp_path_args(
                ["-package-env", "env/default.env", "--make"], cwd_real
            )
            self.assertEqual(out_argv[0:2], ["-package-env", env_real])
        finally:
            td.cleanup()

    def test_evidence_documents_073400Z_error_class(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["base_helper_sha256"], BASE_SHA)
        self.assertEqual(m["live_helper_sha256"], LIVE_SHA)
        diag = (EV / "diagnosis.md").read_text(encoding="utf-8")
        self.assertIn("Cabal-syntax/=-", diag)
        self.assertIn("absolutize_non_optp_path_args", diag)


if __name__ == "__main__":
    unittest.main()
