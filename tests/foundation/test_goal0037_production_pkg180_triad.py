#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 pkg180 triad: split-oracle ghc-pkg db pin on the jar lane.

Regression (T2182, exe-ghc temurin-jar): adapter libdir is ``""`` and
``--hc`` is the exe-ghc prefix (never the oracle ``bin/ghc``), so
``should_pin_ghc_pkg_db`` missed the explicit split-oracle
``ghc-pkg`` and ``test.mk``'s parse-time ``field ghc-bignum`` spewed
``ghc-pkg: cannot find package ghc-bignum`` onto recipe stderr.
Positive (+): the exact immutable oracle tool resolves its own
libdir, the shim answers the real ghc-bignum field with clean
stderr, and the HPC identity still derives from the unshimmed tool;
ordinary/non-JAR provenance is untouched.  Negative (-):
metacharacter, wrong-shape, sibling, and tmp-fake tools never pin,
and the shim shell-quotes its words (no injection, no stale file).
"""
from __future__ import annotations
import importlib.util, os, shlex, shutil, subprocess, tempfile, unittest
from pathlib import Path
from unittest.mock import patch
ROOT = Path(__file__).resolve().parents[2]
PINNED_GHC_PKG = os.environ.get("GHC_PKG_914") or (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/e4-host-ghc/bin/ghc-pkg")
spec = importlib.util.spec_from_file_location(
    "pkg180_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
MACHO = b"\xcf\xfa\xed\xfe" + b"\x00" * 60


def _pinned_available():
    if len(Path(PINNED_GHC_PKG).parents) < 3:
        return False
    root = Path(PINNED_GHC_PKG).parents[2]
    return (Path(PINNED_GHC_PKG).is_file()
            and os.access(PINNED_GHC_PKG, os.X_OK)
            and any((root / "lib/package.conf.d").glob("ghc-bignum-*.conf")))


def _exe(path, body):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(body if isinstance(body, bytes) else body.encode())
    path.chmod(0o755)
    return str(path)


class Pkg180Triad(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="pkg180-"))
        self.addCleanup(shutil.rmtree, self.tmp, ignore_errors=True)
        self.exe_hc = _exe(self.tmp / "prefix/bin/ghc", MACHO)

    def _ordinary(self):
        prefix = self.tmp / "ordinary"
        pkg = _exe(prefix / "bin/ghc-pkg", "#!/bin/sh\necho ordinary\n")
        hc = _exe(prefix / "bin/ghc", MACHO)
        lib = prefix / "lib"; (lib / "package.conf.d").mkdir(parents=True)
        return hc, pkg, str(lib)

    def test_regression_explicit_split_oracle_pinned_on_jar_lane(self):
        if not _pinned_available():
            self.skipTest("pinned split-oracle ghc-pkg unavailable")
        root = Path(PINNED_GHC_PKG).parents[2]
        libdir = runner.oracle_ghc_pkg_libdir(PINNED_GHC_PKG)
        self.assertEqual(libdir, str(root / "lib"))
        for explicit in (PINNED_GHC_PKG, None, ""):
            self.assertTrue(runner.should_pin_ghc_pkg_db(
                explicit, self.exe_hc, PINNED_GHC_PKG, ""), explicit)
        shim = runner.ghc_pkg_wrapper(PINNED_GHC_PKG, libdir)
        got = subprocess.run([shim, "field", "ghc-bignum", "exposed-modules"],
                             text=True, capture_output=True, timeout=30)
        self.assertEqual(got.returncode, 0, got.stderr)
        self.assertEqual(got.stderr, "")
        self.assertIn("GHC.Num.BigNat", got.stdout)
        hpc = runner.pinned_oracle_hpc_from_ghc_pkg(PINNED_GHC_PKG)
        if hpc:
            self.assertTrue(hpc.endswith("/bin/hpc"))
            self.assertEqual(runner.oracle_ghc_pkg_libdir(hpc), "")
            self.assertFalse(runner.should_pin_ghc_pkg_db(
                hpc, self.exe_hc, hpc, ""))

    def test_positive_ordinary_and_nonjar_provenance_preserved(self):
        hc, pkg, lib = self._ordinary()
        self.assertEqual(runner.oracle_ghc_pkg_libdir(pkg), "")
        self.assertFalse(runner.should_pin_ghc_pkg_db(pkg, hc, pkg, ""))
        self.assertFalse(runner.should_pin_ghc_pkg_db(pkg, hc, pkg, lib))
        with patch.dict(os.environ, {}, clear=True):
            self.assertFalse(runner.should_pin_ghc_pkg_db(None, hc, pkg, lib))
        with patch.dict(os.environ, {"GHC_PKG": pkg}):
            self.assertFalse(runner.should_pin_ghc_pkg_db(None, hc, pkg, lib))

    def test_negative_adversarial_tools_never_pin(self):
        bad = ["", PINNED_GHC_PKG + ";touch pwned", PINNED_GHC_PKG + " --evil",
               "$(touch pwned)" + PINNED_GHC_PKG,
               PINNED_GHC_PKG.replace("/e4-host-ghc/", " /e4-host-ghc/"),
               "/nix/store/" + "a" * 31 + "-oracle/e4-host-ghc/bin/ghc-pkg",
               "/nix/store/" + "a" * 32 + "-ghc-9.14.1/bin/ghc-pkg",
               "/tmp/oracle/e4-host-ghc/bin/ghc-pkg", "ghc-pkg"]
        fake = self.tmp / "fake-oracle"
        _exe(fake / "e4-host-ghc/bin/ghc-pkg", MACHO)
        _exe(fake / "bin/ghc", b"#!/bin/sh\nexec true\n")
        (fake / "lib/package.conf.d").mkdir(parents=True)
        (fake / "lib/settings").touch()
        bad.append(str(fake / "e4-host-ghc/bin/ghc-pkg"))
        for tool in bad:
            self.assertEqual(runner.oracle_ghc_pkg_libdir(tool), "", tool)
            self.assertFalse(runner.should_pin_ghc_pkg_db(
                tool, self.exe_hc, tool, ""), tool)

    def test_negative_shim_quotes_words_and_never_stale(self):
        evil = self.tmp / "evil;touch${IFS}pwned"
        tool = _exe(evil / "ghc-pkg", '#!/bin/sh\necho "tool:$@"\n')
        lib = self.tmp / "lib dir"; (lib / "package.conf.d").mkdir(parents=True)
        shim = runner.ghc_pkg_wrapper(tool, str(lib))
        self.assertIn(shlex.quote(tool), Path(shim).read_text())
        got = subprocess.run([shim, "--version"], cwd=self.tmp,
                             text=True, capture_output=True, timeout=30)
        self.assertEqual(got.returncode, 0, got.stderr)
        self.assertIn("--global-package-db", got.stdout)
        self.assertIn(str(lib), got.stdout)
        self.assertFalse((self.tmp / "pwned").exists())
        self.assertEqual(runner.ghc_pkg_wrapper(tool, str(lib)), shim)
        other = self.tmp / "other lib"; (other / "package.conf.d").mkdir(parents=True)
        self.assertNotEqual(runner.ghc_pkg_wrapper(tool, str(other)), shim)


if __name__ == "__main__":
    unittest.main()
