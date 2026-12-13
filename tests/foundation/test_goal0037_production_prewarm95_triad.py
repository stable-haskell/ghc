# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad: native companion for ghc-config pre-warm.

Regression (pixelconfig89, exe-ghc temurin jar lane): the split
pinned oracle ships ``<root>/bin/ghc`` (real native binary, matching
``<root>/lib``) but ``ghc-pkg`` companions under
``<root>/e4-host-ghc/bin/``, where the sibling ``ghc`` is a ``#!``
shim exec'ing a Python argv wrapper.  ``native_companion_ghc``
selected that sibling, so the serial ``ghc-config`` pre-warm died
with ``[GHC-87110] Could not find module Prelude``.

* regression: oracle layout selects ``<root>/bin/ghc``;
* positive: standard-layout sibling precedence is preserved, and
  the native helper links the Darwin oracle’s Nix iconv;
* negative: a script-wrapper sibling alone, or an oracle binary
  without the matching libdir, refuses (``""``) -- never the shim.
"""

import importlib.util
import stat
import tempfile
import unittest
from unittest.mock import patch
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"

MACHO64 = b"\xcf\xfa\xed\xfe" + b"\x00" * 60
SCRIPT = b"#!/bin/sh\nexec python3 wrapper.py --real-ghc x -- \"$@\"\n"


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


runner = _load("run_upstream_runtests")


def _exe(path, body):
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(body)
    path.chmod(path.stat().st_mode | stat.S_IXUSR)
    return str(path)


def _libdir(root):
    (root / "lib" / "package.conf.d").mkdir(parents=True, exist_ok=True)
    (root / "lib" / "settings").write_text("[(\"Relative Global Package DB\",\"package.conf.d\")]\n")


class NativeCompanionTriad(unittest.TestCase):

    def _oracle(self, tmp, root_body=MACHO64, with_libdir=True):
        root = Path(tmp) / "oracle"
        host = root / "e4-host-ghc" / "bin"
        pkg = _exe(host / "ghc-pkg", MACHO64)
        _exe(host / "ghc", SCRIPT)
        native = _exe(root / "bin" / "ghc", root_body)
        if with_libdir:
            _libdir(root)
        return root, pkg, native

    def test_regression_oracle_prefers_root_bin_over_e4_wrapper(self):
        with tempfile.TemporaryDirectory() as tmp:
            root, pkg, native = self._oracle(tmp)
            # --hc is the unified exe (elsewhere); ghc-pkg is the
            # oracle host tool.  Must not return the e4 script shim.
            hc = _exe(Path(tmp) / "exe" / "ghc", MACHO64)
            self.assertEqual(runner.native_companion_ghc(hc, pkg), native)
            # Same derivation when --hc itself is the oracle binary.
            self.assertEqual(runner.native_companion_ghc(native, pkg), native)

    def test_positive_standard_sibling_precedence_preserved(self):
        with tempfile.TemporaryDirectory() as tmp:
            prefix = Path(tmp) / "prefix"
            pkg = _exe(prefix / "bin" / "ghc-pkg", MACHO64)
            native = _exe(prefix / "bin" / "ghc", MACHO64)
            self.assertEqual(runner.native_companion_ghc(native, pkg), native)
            # ELF magic (Linux bindist) is equally a real binary.
            _exe(prefix / "bin" / "ghc", b"\x7fELF" + b"\x00" * 60)
            self.assertEqual(runner.native_companion_ghc("", pkg), native)

    def test_pinned_darwin_iconv_only(self):
        # ghc-config previously compiled but ld could not resolve -liconv.
        compiler = "/nix/store/example-oracle/bin/ghc"
        lib = "/nix/store/pinned-libiconv/lib"
        with patch.object(runner.sys, "platform", "darwin"), \
             patch.object(runner.subprocess, "check_output") as otool, \
             patch.object(Path, "is_file", return_value=True) as exists:
            otool.return_value = f"{compiler}:\n  {lib}/libiconv.2.dylib (version)\n"
            self.assertEqual(runner._prewarm_iconv_flags(compiler), ["-L" + lib])
            exists.return_value = False
            self.assertEqual(runner._prewarm_iconv_flags(compiler), [])
            exists.return_value = True
            otool.return_value = f"{compiler}:\n  /tmp/libiconv.2.dylib (version)\n"
            self.assertEqual(runner._prewarm_iconv_flags(compiler), [])
            self.assertEqual(runner._prewarm_iconv_flags("/tmp/ghc"), [])

    def test_negative_split_script_only_companion_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            prefix = Path(tmp) / "oracle" / "e4-host-ghc"
            pkg = _exe(prefix / "bin" / "ghc-pkg", MACHO64)
            _exe(prefix / "bin" / "ghc", SCRIPT)
            self.assertEqual(runner.native_companion_ghc("", pkg), "")

    def test_negative_oracle_binary_without_matching_libdir_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            _root, pkg, _native = self._oracle(tmp, with_libdir=False)
            self.assertEqual(runner.native_companion_ghc("", pkg), "")

    def test_negative_oracle_script_at_root_refused(self):
        with tempfile.TemporaryDirectory() as tmp:
            _root, pkg, _native = self._oracle(tmp, root_body=SCRIPT)
            self.assertEqual(runner.native_companion_ghc("", pkg), "")


if __name__ == "__main__":
    unittest.main()
