# SPDX-License-Identifier: Apache-2.0
"""Pure controls for the pinned native-GHC tool-profile preparation."""
from __future__ import annotations

import importlib.util
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]


def _load(name: str, path: Path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


tools = _load("native_reference_tools_for_check", ROOT / "tests/e2e/native_reference_tools.py")
fp = _load("native_fp_negate_for_tool_check", ROOT / "tests/e2e/test_native_fp_negate_pipeline.py")


class NativeReferenceToolBindings(unittest.TestCase):
    def test_accepted_tool_inventory_and_otool_alias_are_pinned(self) -> None:
        tools.validate_bindings(ghc=fp.PINNED_GHC,
                                expected_ghc_sha256=fp.PINNED_GHC_SHA256)
        otool = [row for row in tools.TOOL_BINDINGS if row[0] == "otool"]
        self.assertEqual(len(otool), 2)
        self.assertEqual(otool[0][1], otool[0][2])
        self.assertEqual(otool[1][1],
                         "/nix/store/f6dkmdwlp22h9pywjfq8kxpkkbxwhjag-cctools-binutils-darwin-1010.6/bin/otool")
        self.assertEqual(otool[1][2],
                         "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-objdump")
        self.assertIn(otool[1][1], tools.EXEC_PATHS)
        self.assertIn(otool[1][2], tools.EXEC_PATHS)

    def test_profile_adds_only_recorded_literal_exec_rules(self) -> None:
        base_text = "(version 1)\n(deny default)\n(deny network*)\n(allow file-read* (subpath \"/fixture\"))\n"
        with tempfile.TemporaryDirectory(prefix="native-reference-profile-") as temp:
            base = Path(temp) / "caller.sb"
            output = Path(temp) / "native-reference.sb"
            base.write_text(base_text, encoding="utf-8")
            tools.build_profile(base, output, ghc=fp.PINNED_GHC,
                                expected_ghc_sha256=fp.PINNED_GHC_SHA256)
            result = output.read_text(encoding="utf-8")
        self.assertTrue(result.startswith(base_text))
        self.assertEqual(result.count("(allow process-exec (literal "), 13)
        self.assertNotIn('(allow process-exec (subpath "/nix/store")', result)
        self.assertIn(
            '(allow process-exec (literal "/nix/store/f6dkmdwlp22h9pywjfq8kxpkkbxwhjag-cctools-binutils-darwin-1010.6/bin/otool"))',
            result)
        self.assertIn(
            '(allow process-exec (literal "/nix/store/0jqhv6bkz6inag7sgzzy0289sy6fvjr4-llvm-21.1.8/bin/llvm-objdump"))',
            result)

    def test_mutated_or_missing_bindings_are_refused(self) -> None:
        rows = [row for row in tools.TOOL_BINDINGS if row[0] != "otool"]
        with mock.patch.object(tools, "TOOL_BINDINGS", tuple(rows)):
            with self.assertRaisesRegex(tools.BindingError, "inventory SHA-256 changed"):
                tools.validate_bindings(ghc=fp.PINNED_GHC,
                                        expected_ghc_sha256=fp.PINNED_GHC_SHA256)

        rows = list(tools.TOOL_BINDINGS)
        name, invocation, canonical, digest = rows[0]
        rows[0] = name, invocation, canonical, "0" * 64
        with mock.patch.object(tools, "TOOL_BINDINGS", tuple(rows)):
            with self.assertRaisesRegex(tools.BindingError, "inventory SHA-256 changed"):
                tools.validate_bindings(ghc=fp.PINNED_GHC,
                                        expected_ghc_sha256=fp.PINNED_GHC_SHA256)

        with self.assertRaisesRegex(tools.BindingError, "outside /nix/store"):
            tools.validate_bindings(ghc=Path("/tmp/forged-ghc"),
                                    expected_ghc_sha256=fp.PINNED_GHC_SHA256)

    def test_mutable_store_target_is_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="fake-nix-store-") as temp:
            fake_store = Path(temp)
            package = fake_store / ("a" * 32 + "-tool")
            bindir = package / "bin"
            bindir.mkdir(parents=True)
            tool = bindir / "tool"
            tool.write_bytes(b"mutable tool")
            tool.chmod(0o755)
            old_root = tools.STORE_ROOT
            try:
                tools.STORE_ROOT = fake_store
                with self.assertRaisesRegex(tools.BindingError, "mutable"):
                    tools._check_store_file(str(tool))
            finally:
                tools.STORE_ROOT = old_root

    def test_broad_store_exec_profile_is_refused(self) -> None:
        with tempfile.TemporaryDirectory(prefix="native-reference-profile-") as temp:
            base = Path(temp) / "broad.sb"
            output = Path(temp) / "out.sb"
            base.write_text(
                '(version 1)\n(deny default)\n(deny network*)\n'
                '(allow process-exec\n (subpath "/nix/store"))\n',
                encoding="utf-8")
            with self.assertRaisesRegex(tools.BindingError, "broad /nix/store"):
                tools.build_profile(base, output, ghc=fp.PINNED_GHC,
                                    expected_ghc_sha256=fp.PINNED_GHC_SHA256)


if __name__ == "__main__":
    unittest.main()
