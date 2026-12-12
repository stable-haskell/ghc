#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Linux-9 pinned compiler, closure resolution and stage2 provenance."""
from __future__ import annotations

import importlib.util, os, re, subprocess, tempfile, unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DRIVER = ROOT / "scripts/run_goal0037_linux9_stage12.py"
spec = importlib.util.spec_from_file_location("linux9_pinned_stage12", DRIVER)
mod = importlib.util.module_from_spec(spec)
spec.loader.exec_module(mod)


def pinned_bin(tmp: Path) -> Path:
    b = Path(tmp) / "bin"
    b.mkdir(parents=True)
    for name in ("ghc", "ghc-pkg"):
        (b / name).touch()
    return b


class TestRegressionSurface(unittest.TestCase):
    def test_regression_pinned_closure_and_stage2_ghc_surface(self) -> None:
        shell = mod.build_remote_shell(mod.REMOTE_DIR_DEFAULT)
        mod.assert_text_clean(shell, "remote build shell")
        for needle in ("/build/linux9-914/bin/ghc", "/build/linux9-914/bin/ghc-pkg",
                       "nix-store -qR", "cabal-install", "gnumake",
                       "gcc-wrapper", "binutils-wrapper",
                       "GHC_JVM_GHC_LIBDIR", "--print-libdir",
                       '"$STAGE2_GHC_BIN" --self-check', "stage1-ghc-only",
                       "provenance.txt"):
            self.assertIn(needle, shell, needle)
        self.assertIsNone(re.search(r"/nix/store/[a-z0-9]{32}-", shell))
        self.assertIsNone(re.search(r"/nix/store/[a-z0-9]{32}-",
                                    DRIVER.read_text(encoding="utf-8")))

    def test_regression_ghcd_only_smoke_cannot_pass(self) -> None:
        shell = mod.build_remote_shell(mod.REMOTE_DIR_DEFAULT)
        self.assertIn('test -x "$STAGE2_GHC_BIN"', shell)
        self.assertIn('test -x "$S1_GHC"', shell)
        self.assertIn('"$S1_GHC" --self-check', shell)


class TestPositive(unittest.TestCase):
    def test_plus_plain_pinned_pkg_and_siblings(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b = pinned_bin(Path(tmp))
            self.assertEqual(mod.find_pinned_ghc({}, pinned_bin=str(b)), str(b / "ghc"))
            self.assertEqual(
                mod.find_ghc_pkg_914({}, pinned_bin=str(b), which=lambda n: None),
                str(b / "ghc-pkg"))  # plain name: the pre-slice miss
            self.assertEqual(mod.derive_ghc_from_pkg(str(b / "ghc-pkg")), str(b / "ghc"))
            self.assertEqual(mod.derive_ghc_pkg_from_ghc(str(b / "ghc")), str(b / "ghc-pkg"))

    def test_plus_explicit_pinned_ghc_drives_sibling_pkg(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b = pinned_bin(Path(tmp))
            env = {"PINNED_GHC": str(b / "ghc")}
            self.assertEqual(mod.find_pinned_ghc(env, pinned_bin=str(Path(tmp) / "nope")),
                             str(b / "ghc"))
            self.assertEqual(
                mod.find_ghc_pkg_914(env, pinned_bin=str(Path(tmp) / "nope"),
                                     which=lambda n: None),
                str(b / "ghc-pkg"))  # package db tool matches the compiler

    def test_plus_versioned_sibling_still_derives(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            b = Path(tmp) / "bin"; b.mkdir()
            (b / "ghc-9.14").touch(); (b / "ghc-pkg-9.14").touch()
            self.assertEqual(mod.derive_ghc_pkg_from_ghc(str(b / "ghc-9.14")),
                             str(b / "ghc-pkg-9.14"))
            self.assertEqual(mod.derive_ghc_from_pkg(str(b / "ghc-pkg-9.14")),
                             str(b / "ghc-9.14"))


class TestNegative(unittest.TestCase):
    def test_minus_bad_pinned_ghc_fails_closed(self) -> None:
        for bad in ("relative/ghc", "/nonexistent-37/ghc"):
            with self.assertRaises(mod.OffloadError, msg=bad):
                mod.find_pinned_ghc({"PINNED_GHC": bad})
            with self.assertRaises(mod.OffloadError, msg=bad):
                mod.find_ghc_pkg_914({"PINNED_GHC": bad}, which=lambda n: None,
                                     pinned_bin="/nonexistent-37/bin")

    def test_minus_bad_ghc_pkg_still_fails_closed(self) -> None:
        with self.assertRaises(mod.OffloadError):
            mod.find_ghc_pkg_914({"GHC_PKG_914": "relative/ghc-pkg"},
                                 which=lambda n: None)

    def test_minus_empty_pinned_bin_resolves_empty(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            empty = Path(tmp) / "bin"; empty.mkdir()
            self.assertEqual(mod.find_pinned_ghc({}, pinned_bin=str(empty)), "")

    def test_minus_provenance_refuses_non_stage1_compiler(self) -> None:
        shell = mod.build_remote_shell(mod.REMOTE_DIR_DEFAULT)
        self.assertIn("*/.build/goal0037/stage1/ghc", shell)
        self.assertIn("provenance stage1-ghc-only=", shell)
        self.assertIn("stage2 ghc libdir != provenance stage1-libdir", shell)

class TestResolver(unittest.TestCase):
    def test_real_shell_on_nix_store_roots(self):
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp).resolve()
            b = pinned_bin(root)
            for tool in ("ghc", "ghc-pkg", "nix-store"):
                path = b / tool
                path.write_text("#!/bin/sh\n" + ('cat "$ROOT/roots"\n' if tool == "nix-store" else 'echo "$ROOT/lib"\n'))
                path.chmod(0o755)
            packages = [root / ("abc-" + name + "-1") for name in
                        ("gnumake", "cabal-install", "gcc-wrapper", "libffi", "gmp", "openssl")]
            (root / "roots").write_text("".join(str(p) + "\n" for p in packages))
            for p, tool in zip(packages, ("make", "cabal", "gcc", "ffi", "gmp", "crypto")):
                if tool in ("ffi", "gmp", "crypto"):
                    (p / "lib").mkdir(parents=True)
                    (p / "lib" / f"lib{tool}.so").touch()
                else:
                    (p / "bin").mkdir(parents=True)
                    (p / "bin" / tool).touch(mode=0o755)
            env = dict(ROOT=str(root), PATH=f"{b}:{os.environ['PATH']}", PINNED_GHC=str(b / "ghc"))
            script = mod.LINUX9_RESOLVE_SHELL + 'echo "$NIX_LDFLAGS"; command -v make cabal gcc'
            run = lambda: subprocess.run(["bash", "-eu", "-c", script], env=env, text=True,
                                         timeout=20, capture_output=True)
            r = run()
            self.assertEqual(r.returncode, 0, r.stderr)
            for p in packages:
                self.assertIn(str(p), r.stdout)
            env["GHC_PKG_914"] = str(root / "absent")
            self.assertNotEqual(run().returncode, 0)


if __name__ == "__main__":
    unittest.main()
