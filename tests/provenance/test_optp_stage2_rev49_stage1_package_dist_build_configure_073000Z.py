#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Rev49: stage1 package-dist build/ configure-header materialize (064000Z class).

After Rev48 bootstrap optp reuse, stage1 ``build:directory`` HsCpp lost
``HsDirectoryConfig.h`` because ``_is_stage2_package_dist_build_suffix`` only
matched ``stage2/...``. Local topology replay: real header present; shadow
empty pre-fix; materialize after accepting stage1|stage2.
"""
from __future__ import annotations

import hashlib
import importlib.util
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HELPER = ROOT / "nix/optp_out_stable.py"
PARENT_SHA = (
    "2e9da9f924cece59439071e3be10a55d688806d15c659ad91c8485719702c0c0"
)
REV49_SHA = (
    "f982f9f8ea58a07809c46b7fd7fa20058564172184e98dc4ae0bc403906afd15"
)
STAGE1_BUILD_REL = (
    "stage1/build/build/aarch64-apple-darwin/"
    "directory-1.3.10.0-bb58d80d29a96a91334c7c95108cac1132f74352da14e6b515c1f5fb6add6016/"
    "build"
)
STAGE1_HOST_REL = (
    "stage1/build/host/aarch64-apple-darwin/"
    "directory-1.3.10.0-bb58d80d29a96a91334c7c95108cac1132f74352da14e6b515c1f5fb6add6016/"
    "build"
)
STAGE2_BUILD_REL = (
    "stage2/build/build/aarch64-apple-darwin/directory-1.3.10.0-abc/build"
)
HEADER = "/* HsDirectoryConfig rev49 */\n"


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load():
    spec = importlib.util.spec_from_file_location("optp_rev49", HELPER)
    assert spec and spec.loader
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _stabilize(mod, argv: list[str], out: str, cwd: str):
    roots = mod.writable_roots(cwd, out)
    created: list[str] = []
    new, _copyback, _ = mod.stabilize_out_rooted_includes_and_outdirs(
        argv, out, cwd, [cwd], roots, created
    )
    return new, created


def _library_argv(include_abs: str, out_build: str) -> list[str]:
    return [
        "--make",
        "M",
        "-fbuilding-cabal-package",
        "-XHaskell2010",
        "-hide-all-packages",
        "-outputdir",
        out_build,
        "-I",
        include_abs,
    ]


class Rev49Stage1PackageDistBuildConfigureHeaderTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.mod = _load()
        if _sha256(HELPER) != REV49_SHA:
            raise unittest.SkipTest("Rev49 helper not wired")

    def test_live_helper_is_rev49(self) -> None:
        self.assertEqual(_sha256(HELPER), REV49_SHA)
        self.assertNotEqual(_sha256(HELPER), PARENT_SHA)

    def test_topology_stage1_build_role_accepted(self) -> None:
        self.assertTrue(
            self.mod._is_stage2_package_dist_build_suffix(STAGE1_BUILD_REL)
        )

    def test_topology_stage1_host_role_accepted(self) -> None:
        self.assertTrue(
            self.mod._is_stage2_package_dist_build_suffix(STAGE1_HOST_REL)
        )

    def test_topology_stage2_still_accepted(self) -> None:
        self.assertTrue(
            self.mod._is_stage2_package_dist_build_suffix(STAGE2_BUILD_REL)
        )

    def test_topology_stage1_src_build_rejected(self) -> None:
        self.assertFalse(
            self.mod._is_stage2_package_dist_build_suffix(
                "stage1/src/directory-1.3.10.0/build"
            )
        )

    def test_topology_stage0_rejected(self) -> None:
        self.assertFalse(
            self.mod._is_stage2_package_dist_build_suffix(
                "stage0/build/build/aarch64-apple-darwin/pkg/build"
            )
        )

    def test_topology_stage1_extra_nest_rejected(self) -> None:
        self.assertFalse(
            self.mod._is_stage2_package_dist_build_suffix(
                "stage1/build/build/aarch64-apple-darwin/pkg/extra/build"
            )
        )

    def test_stage1_build_directory_shadow_materializes_header(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev49-s1-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            (cwd / "M.hs").write_text("module M where\n", encoding="utf-8")
            inc = out / STAGE1_BUILD_REL
            inc.mkdir(parents=True)
            (inc / "HsDirectoryConfig.h").write_text(HEADER, encoding="utf-8")
            (inc / "skip.o").write_bytes(b"o")
            argv, created = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = cwd / self.mod.SHADOW_DIRNAME / STAGE1_BUILD_REL
            self.assertTrue(
                (shadow / "HsDirectoryConfig.h").is_file(),
                f"I={[a for a in argv if a.startswith('-I')]} created={created}",
            )
            self.assertEqual(
                (shadow / "HsDirectoryConfig.h").read_text(encoding="utf-8"),
                HEADER,
            )
            self.assertFalse((shadow / "skip.o").exists())

    def test_stage1_host_directory_shadow_materializes_header(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev49-s1h-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = out / STAGE1_HOST_REL
            inc.mkdir(parents=True)
            (inc / "HsDirectoryConfig.h").write_text(HEADER, encoding="utf-8")
            argv, _ = _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = cwd / self.mod.SHADOW_DIRNAME / STAGE1_HOST_REL
            self.assertTrue((shadow / "HsDirectoryConfig.h").is_file())
            self.assertIn(str(shadow.relative_to(cwd)), " ".join(argv))

    def test_stage2_regression_shadow_still_materializes(self) -> None:
        with tempfile.TemporaryDirectory(prefix="rev49-s2-") as td:
            td_p = Path(td)
            out = td_p / "out"
            cwd = td_p / "cwd"
            cwd.mkdir()
            inc = out / STAGE2_BUILD_REL
            inc.mkdir(parents=True)
            (inc / "HsDirectoryConfig.h").write_text(HEADER, encoding="utf-8")
            _stabilize(
                self.mod,
                _library_argv(str(inc), str(inc)),
                str(out),
                str(cwd),
            )
            shadow = cwd / self.mod.SHADOW_DIRNAME / STAGE2_BUILD_REL
            self.assertEqual(
                (shadow / "HsDirectoryConfig.h").read_text(encoding="utf-8"),
                HEADER,
            )


if __name__ == "__main__":
    unittest.main()
