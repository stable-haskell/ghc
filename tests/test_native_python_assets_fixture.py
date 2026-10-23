# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Tiny filesystem fixtures only; never load the compiler/harness helpers."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

PATH = Path(__file__).resolve().parent / "e2e/test_native_without_python_assets.py"
SPEC = importlib.util.spec_from_file_location("python_assets_fixture_under_test", PATH)
assert SPEC and SPEC.loader
fixture = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(fixture)


class PythonAssetsFixtureTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="python-assets-unit-")
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name).resolve(strict=True)
        self.root.chmod(0o700)
        self.source = self.root / "original"
        self.dest = self.root / "copy"
        self.cli = Path("bin/native-compiler")
        self.lib = Path("libexec/ghc-jvm")
        self.write(self.cli, b"\xcf\xfa\xed\xfeactual-native-test-bytes", 0o755)
        self.write(self.lib / "supervisor", b"\xcf\xfa\xed\xfenative-supervisor", 0o755)
        self.write(self.lib / "supervisor-path.txt", str(self.source / self.lib / "supervisor").encode() + b"\n")
        self.write(self.lib / "ghc_jvm.py", b"original Python driver\n")
        self.write(self.lib / "procgroup.py", b"original Python helper\n")
        self.write(self.lib / "validator-pythonpath.txt", b"/nix/store/recorded-python/lib\n")
        self.write(self.lib / "jstg2/__init__.py", b"original package\n")
        self.write(self.lib / "jstg2/schema/data.json", b"{}")
        self.write(self.lib / "jdk-home.txt", b"/nix/store/bound-jdk\n")
        doc = b'{"complete":"original document"}'
        index = json.dumps({"docs": [{"path": "docs/Boot.json", "sha256": hashlib.sha256(doc).hexdigest()}]}).encode()
        self.write(Path("share/ghc-jvm/docs/Boot.json"), doc)
        self.write(Path("share/ghc-jvm/bootlib.index.json"), index)
        self.write(Path("share/ghc-jvm/validation-receipt.json"), json.dumps({"schema": 1, "index_sha256": hashlib.sha256(index).hexdigest()}).encode())

    def write(self, relative, data, mode=0o644):
        path = self.source / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)
        path.chmod(mode)
        return path

    def copy(self, **kwargs):
        return fixture.copy_without_python_assets(self.source, self.dest, self.cli, **kwargs)

    def test_direct_script_reports_one_unleased_skip(self):
        result = subprocess.run(
            [sys.executable, "-B", str(PATH), "-v"], cwd=self.root,
            env={"HOME": str(self.root), "LC_ALL": "C"},
            capture_output=True, text=True, timeout=5, check=False,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "")
        self.assertIn("test_fresh_source", result.stderr)
        self.assertIn("NOT ACCEPTANCE: admitted native controller required", result.stderr)
        self.assertIn("Ran 1 test in ", result.stderr)
        self.assertIn("OK (skipped=1)", result.stderr)

    def test_copy_removes_only_assets_and_preserves_original(self):
        before = fixture._inventory(self.source, fixture.COPY_MAX_BYTES)
        report = self.copy()
        self.assertEqual(fixture._inventory(self.source, fixture.COPY_MAX_BYTES), before)
        self.assertEqual(report["before"], before)
        self.assertEqual(len(report["removed"]), 5)
        self.assertFalse((self.dest / self.lib / "jstg2").exists())
        self.assertTrue(all(not (self.dest / p).exists() for p in report["removed"]))
        self.assertEqual((self.dest / self.cli).read_bytes(), (self.source / self.cli).read_bytes())
        self.assertTrue(os.access(self.dest / self.cli, os.X_OK))
        self.assertNotEqual((self.dest / self.cli).stat().st_ino, (self.source / self.cli).stat().st_ino)
        for relative in ("share/ghc-jvm/validation-receipt.json", "share/ghc-jvm/bootlib.index.json"):
            self.assertEqual((self.dest / relative).read_bytes(), (self.source / relative).read_bytes())
        self.assertEqual((self.dest / self.lib / "supervisor-path.txt").read_text().strip(), str(self.dest / self.lib / "supervisor"))
        self.assertEqual(report["relocations"][str(self.lib / "supervisor-path.txt")]["from"], str(self.source / self.lib / "supervisor"))
        self.assertEqual(fixture.EXPECTED, b"No Python in compiler child\n")
        self.assertEqual(len(fixture.EXPECTED), 28)

    def test_preparation_record_binds_copy_and_refuses_original_cli(self):
        record = self.root / "fixture.json"
        fixture.prepare_fixture(self.source, self.dest, self.cli, record)
        verified = fixture.verify_fixture(record, self.dest / self.cli)
        self.assertEqual(verified["copy"], str(self.dest))
        with self.assertRaisesRegex(ValueError, "leased CLI"):
            fixture.verify_fixture(record, self.source / self.cli)
        (self.dest / self.cli).write_bytes(b"changed native bytes")
        with self.assertRaisesRegex(ValueError, "bytes changed"):
            fixture.verify_fixture(record, self.dest / self.cli)

    def test_no_assets_refuses_before_copy(self):
        (self.source / self.lib / "ghc_jvm.py").unlink()
        with self.assertRaisesRegex(ValueError, "assets are missing"):
            self.copy()
        self.assertFalse(self.dest.exists())

    def test_fixture_record_cannot_modify_original_prefix(self):
        self.source.chmod(0o700)
        before = fixture._inventory(self.source, fixture.COPY_MAX_BYTES)
        with self.assertRaisesRegex(ValueError, "outside both"):
            fixture.prepare_fixture(self.source, self.dest, self.cli, self.source / "new-record.json")
        self.assertEqual(fixture._inventory(self.source, fixture.COPY_MAX_BYTES), before)
        self.assertFalse(self.dest.exists())

    def test_existing_record_refuses_before_copy(self):
        record = self.root / "record.json"
        record.write_bytes(b"original record")
        with self.assertRaisesRegex(ValueError, "absent"):
            fixture.prepare_fixture(self.source, self.dest, self.cli, record)
        self.assertEqual(record.read_bytes(), b"original record")
        self.assertFalse(self.dest.exists())

    def test_forged_partial_removal_record_refused(self):
        record = self.root / "fixture.json"
        fixture.prepare_fixture(self.source, self.dest, self.cli, record)
        claimed = json.loads(record.read_text())
        omitted = str(self.lib / "ghc_jvm.py")
        (self.dest / omitted).write_bytes((self.source / omitted).read_bytes())
        del claimed["removed"][omitted]
        claimed["after"][omitted] = claimed["before"][omitted]
        record.chmod(0o600)
        record.write_text(json.dumps(claimed))
        with self.assertRaisesRegex(ValueError, "removal set"):
            fixture.verify_fixture(record, self.dest / self.cli)

    def test_forged_changed_resource_hash_refused(self):
        record = self.root / "fixture.json"
        fixture.prepare_fixture(self.source, self.dest, self.cli, record)
        claimed = json.loads(record.read_text())
        key = str(self.lib / "jdk-home.txt")
        (self.dest / key).write_bytes(b"/another/runtime\n")
        claimed["after"][key] = ((self.dest / key).stat().st_size, fixture._sha(self.dest / key))
        record.chmod(0o600)
        record.write_text(json.dumps(claimed))
        with self.assertRaisesRegex(ValueError, "non-supervisor"):
            fixture.verify_fixture(record, self.dest / self.cli)

    def test_external_asset_symlink_refused_without_touching_target(self):
        external = self.root / "external.py"
        external.write_bytes(b"external original")
        asset = self.source / self.lib / "procgroup.py"
        asset.unlink()
        asset.symlink_to(external)
        with self.assertRaisesRegex(ValueError, "unsafe alias"):
            self.copy()
        self.assertEqual(external.read_bytes(), b"external original")
        self.assertFalse(self.dest.exists())

    def test_symlink_parent_and_existing_destination_refused(self):
        alias = self.root / "alias"
        alias.symlink_to(self.root, target_is_directory=True)
        with self.assertRaisesRegex(ValueError, "unsafe alias"):
            fixture.copy_without_python_assets(self.source, alias / "copy", self.cli)
        self.dest.mkdir()
        with self.assertRaisesRegex(ValueError, "absent"):
            self.copy()

    def test_copy_byte_bound_refuses_before_copy(self):
        with self.assertRaisesRegex(ValueError, "byte bound"):
            self.copy(max_bytes=1)
        self.assertFalse(self.dest.exists())

    def test_absolute_boot_document_refused(self):
        index = self.source / "share/ghc-jvm/bootlib.index.json"
        document = self.source / "share/ghc-jvm/docs/Boot.json"
        index.write_text(json.dumps({"docs": [{"path": str(document), "sha256": fixture._sha(document)}]}))
        receipt = self.source / "share/ghc-jvm/validation-receipt.json"
        receipt.write_text(json.dumps({"schema": 1, "index_sha256": fixture._sha(index)}))
        with self.assertRaisesRegex(ValueError, "copied relative"):
            self.copy()

    def test_original_configuration_fallback_refused(self):
        self.write(self.lib / "other-tool-path.txt", str(self.source / self.lib / "supervisor").encode())
        before = fixture._inventory(self.source, fixture.COPY_MAX_BYTES)
        with self.assertRaisesRegex(ValueError, "still names original"):
            self.copy()
        self.assertEqual(fixture._inventory(self.source, fixture.COPY_MAX_BYTES), before)

    def test_script_command_refused(self):
        self.write(self.cli, b"#!/usr/bin/python3\n", 0o755)
        with self.assertRaisesRegex(ValueError, "not native"):
            self.copy()
        self.assertFalse(self.dest.exists())


if __name__ == "__main__":
    unittest.main()
