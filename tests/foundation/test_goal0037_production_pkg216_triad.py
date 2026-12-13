#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Goal 0037 pkg216 triad: oracle ghc-pkg pin with installed libdir.

Regression (T2182 still, exe-ghc temurin-jar): the real facts
selection is explicit ``--ghc-pkg`` = the split-oracle
``e4-host-ghc/bin/ghc-pkg``, ``--hc`` = the exe-ghc adapter/prefix
(never the oracle ``bin/ghc``), and ``facts["libdir"]`` NONEMPTY
(the installed oracle lib, seen as driver ``config.libdir``).
``should_pin_ghc_pkg_db`` only content-pinned that tool when
``libdir == ""``; with a libdir it demanded
``is_oracle_host_ghc_pkg(hc, ...)`` (false for the adapter) or an
auto-resolution provenance (false for the explicit pixel flag), so
the tool stayed unwrapped and ``test.mk``'s parse-time
``field ghc-bignum`` spewed ``cannot find package ghc-bignum``.
Positive (+): the exact validated oracle tool pins to its OWN
verified libdir (never an arbitrary/mismatched facts libdir), and
the historical provenance pin for ordinary tools still uses the
probed libdir.  Negative (-): ordinary, sibling, metacharacter and
wrong-shape tools never pin merely because a real libdir exists.
No target facts are invented: ``facts["libdir"]`` is only read.
"""
from __future__ import annotations
import importlib.util, os, shutil, tempfile, unittest
from pathlib import Path
from unittest.mock import patch
ROOT = Path(__file__).resolve().parents[2]
PINNED_GHC_PKG = os.environ.get("GHC_PKG_914") or (
    "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-ghc-jvm-native-oracle-9.14"
    "/e4-host-ghc/bin/ghc-pkg")
spec = importlib.util.spec_from_file_location(
    "pkg216_runner", ROOT / "scripts/run_upstream_runtests.py")
runner = importlib.util.module_from_spec(spec); spec.loader.exec_module(runner)
MACHO = b"\xcf\xfa\xed\xfe" + b"\x00" * 60


def _pinned_root():
    if len(Path(PINNED_GHC_PKG).parents) < 3:
        return None
    root = Path(PINNED_GHC_PKG).parents[2]
    ok = (Path(PINNED_GHC_PKG).is_file()
          and os.access(PINNED_GHC_PKG, os.X_OK)
          and any((root / "lib/package.conf.d").glob("ghc-bignum-*.conf"))
          and (root / "lib/settings").is_file()
          and (root / "bin/ghc").is_file())
    return root if ok else None


def _exe(path, body):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(body if isinstance(body, bytes) else body.encode())
    path.chmod(0o755)
    return str(path)


class Pkg216Triad(unittest.TestCase):
    def setUp(self):
        self.tmp = Path(tempfile.mkdtemp(prefix="pkg216-"))
        self.addCleanup(shutil.rmtree, self.tmp, ignore_errors=True)
        # Adapter-side --hc shape: a prefix bin/ghc, never oracle bin/ghc.
        self.exe_hc = _exe(self.tmp / "prefix/bin/ghc", MACHO)
        self.adapter_hc = _exe(
            self.tmp / "scripts/ghc_testsuite_compiler_adapter.py",
            "#!/usr/bin/env python3\n")

    def _ordinary(self, name="ordinary"):
        prefix = self.tmp / name
        pkg = _exe(prefix / "bin/ghc-pkg", "#!/bin/sh\necho ordinary\n")
        hc = _exe(prefix / "bin/ghc", MACHO)
        lib = prefix / "lib"; (lib / "package.conf.d").mkdir(parents=True)
        return hc, pkg, str(lib)

    def test_regression_real_facts_pin_oracle_tool(self):
        root = _pinned_root()
        if root is None:
            self.skipTest("pinned split-oracle ghc-pkg unavailable")
        real_libdir = str(root / "lib")  # facts["libdir"], nonempty
        self.assertEqual(runner.oracle_ghc_pkg_libdir(PINNED_GHC_PKG),
                         real_libdir)
        for hc in (self.exe_hc, self.adapter_hc):
            for explicit in (PINNED_GHC_PKG, None, ""):
                self.assertTrue(runner.should_pin_ghc_pkg_db(
                    explicit, hc, PINNED_GHC_PKG, real_libdir),
                    (explicit, hc))
        # Pin db is the tool's own verified libdir; its db carries
        # the package test.mk queries (filesystem fact, no execution).
        self.assertEqual(runner.ghc_pkg_pin_libdir(
            PINNED_GHC_PKG, real_libdir), real_libdir)
        self.assertTrue(any((root / "lib/package.conf.d").glob(
            "ghc-bignum-*.conf")))

    def test_positive_mismatched_installed_libdir_still_pins_own_db(self):
        root = _pinned_root()
        if root is None:
            self.skipTest("pinned split-oracle ghc-pkg unavailable")
        _, _, installed_lib = self._ordinary("installed")
        # A different installed facts libdir must not become the pin
        # db for the oracle tool, and must not block the pin.
        self.assertTrue(runner.should_pin_ghc_pkg_db(
            PINNED_GHC_PKG, self.adapter_hc, PINNED_GHC_PKG, installed_lib))
        self.assertEqual(runner.ghc_pkg_pin_libdir(
            PINNED_GHC_PKG, installed_lib), str(root / "lib"))
        # Historical provenance pin preserved: ordinary non-sibling
        # auto-resolution (no explicit, no $GHC_PKG) pins to probed libdir.
        _, pkg, lib = self._ordinary()
        with patch.dict(os.environ, {}, clear=True):
            self.assertTrue(runner.should_pin_ghc_pkg_db(
                None, self.exe_hc, pkg, lib))
        self.assertEqual(runner.ghc_pkg_pin_libdir(pkg, lib), lib)

    def test_negative_arbitrary_tools_never_pin_on_real_libdir(self):
        root = _pinned_root()
        if root is None:
            self.skipTest("pinned split-oracle ghc-pkg unavailable")
        real_libdir = str(root / "lib")
        hc, pkg, lib = self._ordinary()
        bad = [pkg, PINNED_GHC_PKG + ";touch pwned",
               PINNED_GHC_PKG + " --evil",
               "/nix/store/" + "a" * 32 + "-ghc-9.14.1/bin/ghc-pkg",
               "/tmp/oracle/e4-host-ghc/bin/ghc-pkg", "ghc-pkg", ""]
        for tool in bad:
            self.assertEqual(runner.oracle_ghc_pkg_libdir(tool), "", tool)
            for explicit in (tool, PINNED_GHC_PKG):
                with patch.dict(os.environ, {"GHC_PKG": tool}):
                    self.assertFalse(runner.should_pin_ghc_pkg_db(
                        explicit, self.exe_hc, tool, real_libdir),
                        (tool, explicit))
            # Ordinary sibling/explicit selection stays trusted as-is.
            self.assertFalse(runner.should_pin_ghc_pkg_db(
                pkg, hc, pkg, lib))
        self.assertFalse((self.tmp / "pwned").exists())


if __name__ == "__main__":
    unittest.main()
