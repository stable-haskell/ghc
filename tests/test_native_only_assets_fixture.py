# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Tiny filesystem fixtures only; never load the compiler/harness helpers."""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import unittest

PATH = Path(__file__).resolve().parent / "e2e/test_native_without_python_assets.py"
SPEC = importlib.util.spec_from_file_location("native_only_assets_fixture_under_test", PATH)
assert SPEC and SPEC.loader
fixture = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(fixture)


class NativeOnlyAssetsFixtureTests(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix="native-only-assets-unit-")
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
        self.write(self.lib / "jdk-home.txt", b"/nix/store/bound-jdk\n")
        doc = b'{"complete":"original document"}'
        index = json.dumps({"docs": [{"path": "docs/Boot.json", "sha256": hashlib.sha256(doc).hexdigest()}]}).encode()
        self.write(Path("share/ghc-jvm/docs/Boot.json"), doc)
        self.write(Path("share/ghc-jvm/bootlib.index.json"), index)
        self.write(Path("share/ghc-jvm/validation-receipt.json"), json.dumps({"schema": 1, "index_sha256": hashlib.sha256(index).hexdigest()}).encode())
        self.write(Path("share/ghc-jvm/provenance.txt"),
                   f"install_prefix={self.source}\n".encode())

    def write(self, relative, data, mode=0o644):
        path = self.source / relative
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_bytes(data)
        path.chmod(mode)
        return path

    def copy(self, **kwargs):
        return fixture.copy_native_only(self.source, self.dest, self.cli, **kwargs)

    def prepare(self, record=None):
        record = self.root / "fixture.json" if record is None else record
        fixture.prepare_native_only_fixture(self.source, self.dest, self.cli, record)
        return record

    def rewrite_record(self, record, claimed):
        record.chmod(0o600)
        record.write_text(json.dumps(claimed))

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

    def test_absent_mode_copies_nothing_and_binds_copy(self):
        before = fixture._inventory(self.source, fixture.COPY_MAX_BYTES)
        self.assertEqual(fixture._legacy_python_asset_keys(before.keys()), set())
        report = self.copy()
        self.assertEqual(fixture._inventory(self.source, fixture.COPY_MAX_BYTES), before)
        self.assertEqual(report["before"], before)
        self.assertIs(type(report["removed"]), dict)
        self.assertEqual(report["removed"], {})
        self.assertEqual(report["mode"], "native-only")
        self.assertEqual(set(report["after"]) - set(before), set())
        self.assertEqual(set(report["after"]), set(before))
        self.assertEqual(fixture._legacy_python_asset_keys(report["after"].keys()), set())
        self.assertEqual((self.dest / self.cli).read_bytes(), (self.source / self.cli).read_bytes())
        self.assertTrue(os.access(self.dest / self.cli, os.X_OK))
        self.assertNotEqual((self.dest / self.cli).stat().st_ino, (self.source / self.cli).stat().st_ino)
        for relative in ("share/ghc-jvm/validation-receipt.json", "share/ghc-jvm/bootlib.index.json"):
            self.assertEqual((self.dest / relative).read_bytes(), (self.source / relative).read_bytes())
        self.assertEqual(report["after"][str(self.cli)], before[str(self.cli)])
        self.assertEqual((self.dest / self.lib / "supervisor-path.txt").read_text().strip(), str(self.dest / self.lib / "supervisor"))
        self.assertEqual(report["relocations"][str(self.lib / "supervisor-path.txt")]["from"], str(self.source / self.lib / "supervisor"))
        self.assertEqual(report["relocations"][str(self.lib / "supervisor-path.txt")]["to"], str(self.dest / self.lib / "supervisor"))
        self.assertEqual(fixture.EXPECTED, b"No Python in compiler child\n")
        self.assertEqual(len(fixture.EXPECTED), 28)
        shutil.rmtree(self.dest, ignore_errors=True)
        record = self.prepare()
        verified = fixture.verify_native_only_fixture(record, self.dest / self.cli)
        self.assertEqual(verified["copy"], str(self.dest))
        self.assertEqual(verified["mode"], "native-only")
        self.assertEqual(verified["removed"], {})
        with self.assertRaisesRegex(ValueError, "leased CLI"):
            fixture.verify_native_only_fixture(record, self.source / self.cli)
        (self.dest / self.cli).write_bytes(b"\x7fELFchanged-native-bytes")
        with self.assertRaisesRegex(ValueError, "bytes changed|bytes differ"):
            fixture.verify_native_only_fixture(record, self.dest / self.cli)

    def test_historical_provenance_is_preserved_byte_for_byte(self):
        relative = "share/ghc-jvm/provenance.txt"
        original = self.source / relative
        expected = f"install_prefix={self.source}\n".encode()
        self.assertEqual(original.read_bytes(), expected)
        original_digest = fixture._sha(original)

        report = self.copy()

        copied = self.dest / relative
        self.assertEqual(copied.read_bytes(), expected)
        self.assertEqual(fixture._sha(copied), original_digest)
        self.assertEqual(fixture._sha(original), original_digest)
        self.assertEqual(report["before"][relative], report["after"][relative])

    def test_provenance_exception_matches_only_exact_historical_line(self):
        relative = "share/ghc-jvm/provenance.txt"
        path = self.source / relative
        historical = Path("/private/tmp/jvm-ghc-install-0029-double-fma")
        exact_line = f"install_prefix={historical}\n".encode()
        path.write_bytes(exact_line)
        self.assertFalse(fixture._has_disallowed_prefix_reference(path, relative, historical))

        path.write_bytes(exact_line + f"runtime_config={historical}/libexec/ghc-jvm\n".encode())
        self.assertTrue(fixture._has_disallowed_prefix_reference(path, relative, historical))

        path.write_bytes(exact_line)
        self.assertTrue(fixture._has_disallowed_prefix_reference(
            path, "share/ghc-jvm/other-config.txt", historical))

    def test_operational_original_prefix_reference_is_refused(self):
        relative = "share/ghc-jvm/provenance.txt"
        path = self.source / relative
        path.write_bytes((f"install_prefix={self.source}\n"
                          f"runtime_config={self.source}/libexec/ghc-jvm/jdk-home.txt\n").encode())

        with self.assertRaisesRegex(ValueError, "copied configuration still names original prefix"):
            self.copy()
        self.assertTrue(self.dest.exists())
        self.assertEqual(path.read_bytes(),
                         (f"install_prefix={self.source}\n"
                          f"runtime_config={self.source}/libexec/ghc-jvm/jdk-home.txt\n").encode())

    def test_historical_line_in_wrong_path_is_refused(self):
        relative = "share/ghc-jvm/runtime-config.txt"
        self.write(Path(relative), f"install_prefix={self.source}\n".encode())

        with self.assertRaisesRegex(ValueError, "copied configuration still names original prefix"):
            self.copy()
        self.assertTrue(self.dest.exists())

    def test_jdk_home_operational_reference_is_refused(self):
        path = self.source / self.lib / "jdk-home.txt"
        path.write_text(f"install_prefix={self.source}\n", encoding="utf-8")

        with self.assertRaisesRegex(ValueError, "copied configuration still names original prefix"):
            self.copy()
        self.assertTrue(self.dest.exists())

    def test_owned_supervisor_alias_is_normalized_before_copy_and_verification(self):
        alias = self.root / "tmp-alias"
        alias.symlink_to(self.source, target_is_directory=True)
        declared = alias / self.lib / "supervisor"
        record_path = self.source / self.lib / "supervisor-path.txt"
        record_path.write_text(str(declared) + "\n", encoding="utf-8")

        report = self.copy()
        key = str(self.lib / "supervisor-path.txt")
        target = self.source / self.lib / "supervisor"
        self.assertEqual(report["relocations"][key], {
            "from": str(target), "to": str(self.dest / self.lib / "supervisor")})
        self.assertEqual((self.dest / key).read_text().strip(), str(self.dest / self.lib / "supervisor"))

        shutil.rmtree(self.dest)
        record = self.prepare()
        verified = fixture.verify_native_only_fixture(record, self.dest / self.cli)
        self.assertEqual(verified["relocations"][key], {
            "from": str(target), "to": str(self.dest / self.lib / "supervisor")})

    def test_supervisor_alias_resolving_outside_source_is_refused(self):
        outside = self.root / "outside"
        outside.mkdir()
        external_tool = outside / "supervisor"
        external_tool.write_bytes(b"\xcf\xfa\xed\xfeexternal-supervisor")
        external_tool.chmod(0o755)
        alias = self.root / "outside-alias"
        alias.symlink_to(outside, target_is_directory=True)
        (self.source / self.lib / "supervisor-path.txt").write_text(
            str(alias / "supervisor") + "\n", encoding="utf-8")

        with self.assertRaisesRegex(ValueError, "supervisor must name a copied installed native tool"):
            self.copy()
        self.assertFalse(self.dest.exists())

    def test_removed_must_be_exact_empty_object(self):
        cases = ([], None, False, {"libexec/ghc-jvm/ghc_jvm.py": [1, "abc"]})
        for position, forged in enumerate(cases):
            with self.subTest(removed=forged):
                shutil.rmtree(self.dest, ignore_errors=True)
                record = self.root / f"fixture-removed-{position}.json"
                fixture.prepare_native_only_fixture(self.source, self.dest, self.cli, record)
                claimed = json.loads(record.read_text())
                claimed["removed"] = forged
                self.rewrite_record(record, claimed)
                with self.assertRaisesRegex(ValueError, "empty removal set"):
                    fixture.verify_native_only_fixture(record, self.dest / self.cli)
                shutil.rmtree(self.dest, ignore_errors=True)

    def test_relocation_tamper_refused(self):
        record = self.prepare()
        key = str(self.lib / "supervisor-path.txt")
        (self.dest / key).write_bytes(str(self.source / self.lib / "supervisor").encode() + b"\n")
        claimed = json.loads(record.read_text())
        claimed["after"][key] = [(self.dest / key).stat().st_size, fixture._sha(self.dest / key)]
        self.rewrite_record(record, claimed)
        with self.assertRaisesRegex(ValueError, "supervisor relocation"):
            fixture.verify_native_only_fixture(record, self.dest / self.cli)

    def test_boot_index_digest_mismatch_refused(self):
        record = self.prepare()
        index_key = "share/ghc-jvm/bootlib.index.json"
        receipt_key = "share/ghc-jvm/validation-receipt.json"
        # Tamper the recorded index row so its digest no longer binds the
        # copied boot document, then rebind the receipt/record consistently
        # so only the copied-resource binding check can refuse.
        index_path = self.source / index_key
        docs = json.loads(index_path.read_text(encoding="utf-8"))
        docs["docs"][0]["sha256"] = "0" * 64
        index_path.write_text(json.dumps(docs), encoding="utf-8")
        receipt_path = self.source / receipt_key
        receipt = json.loads(receipt_path.read_text(encoding="utf-8"))
        receipt["index_sha256"] = fixture._sha(index_path)
        receipt_path.write_text(json.dumps(receipt), encoding="utf-8")
        (self.dest / index_key).write_bytes(index_path.read_bytes())
        (self.dest / receipt_key).write_bytes(receipt_path.read_bytes())
        claimed = json.loads(record.read_text())
        for side in ("before", "after"):
            claimed[side][index_key] = [index_path.stat().st_size, fixture._sha(index_path)]
            claimed[side][receipt_key] = [receipt_path.stat().st_size, fixture._sha(receipt_path)]
        claimed["copy_bytes"] = sum(v[0] for v in fixture._inventory(self.source, fixture.COPY_MAX_BYTES).values())
        self.rewrite_record(record, claimed)
        with self.assertRaisesRegex(ValueError, "copied-resource binding"):
            fixture.verify_native_only_fixture(record, self.dest / self.cli)

    def test_cli_binding_mismatch_refused(self):
        record = self.prepare()
        with self.assertRaisesRegex(ValueError, "leased CLI"):
            fixture.verify_native_only_fixture(record, self.source / self.cli)
        (self.dest / self.cli).write_bytes(b"\x7fELFchanged-native-bytes")
        claimed = json.loads(record.read_text())
        claimed["after"][str(self.cli)] = [(self.dest / self.cli).stat().st_size, fixture._sha(self.dest / self.cli)]
        self.rewrite_record(record, claimed)
        with self.assertRaisesRegex(ValueError, "non-supervisor copied bytes changed"):
            fixture.verify_native_only_fixture(record, self.dest / self.cli)

    def test_legacy_provenance_mode_unaffected(self):
        legacy_source = self.root / "legacy-original"
        legacy_dest = self.root / "legacy-copy"
        legacy_source.mkdir()
        cli_key = str(self.cli)
        (legacy_source / self.cli).parent.mkdir(parents=True)
        (legacy_source / self.cli).write_bytes(b"\xcf\xfa\xed\xfeactual-native-test-bytes")
        (legacy_source / self.cli).chmod(0o755)
        lib_source = legacy_source / self.lib
        lib_source.mkdir(parents=True)
        (lib_source / "supervisor").write_bytes(b"\xcf\xfa\xed\xfenative-supervisor")
        (lib_source / "supervisor").chmod(0o755)
        (lib_source / "supervisor-path.txt").write_bytes(str(legacy_source / self.lib / "supervisor").encode() + b"\n")
        (lib_source / "ghc_jvm.py").write_bytes(b"original Python driver\n")
        (lib_source / "procgroup.py").write_bytes(b"original Python helper\n")
        (lib_source / "validator-pythonpath.txt").write_bytes(b"/nix/store/recorded-python/lib\n")
        (lib_source / "jstg2").mkdir()
        (lib_source / "jstg2" / "__init__.py").write_bytes(b"original package\n")
        (lib_source / "jstg2" / "schema").mkdir()
        (lib_source / "jstg2" / "schema" / "data.json").write_bytes(b"{}")
        (lib_source / "jdk-home.txt").write_bytes(b"/nix/store/bound-jdk\n")
        doc = b'{"complete":"original document"}'
        index = json.dumps({"docs": [{"path": "docs/Boot.json", "sha256": hashlib.sha256(doc).hexdigest()}]}).encode()
        (legacy_source / "share/ghc-jvm/docs").mkdir(parents=True)
        (legacy_source / "share/ghc-jvm/docs/Boot.json").write_bytes(doc)
        (legacy_source / "share/ghc-jvm/bootlib.index.json").write_bytes(index)
        (legacy_source / "share/ghc-jvm/validation-receipt.json").write_bytes(
            json.dumps({"schema": 1, "index_sha256": hashlib.sha256(index).hexdigest()}).encode())
        legacy_before = fixture._inventory(legacy_source, fixture.COPY_MAX_BYTES)
        self.assertNotEqual(fixture._legacy_python_asset_keys(legacy_before.keys()), set())
        with self.assertRaisesRegex(ValueError, "legacy Python assets present"):
            fixture.require_native_only_prefix(legacy_before)
        with self.assertRaisesRegex(ValueError, "legacy Python assets present"):
            fixture.copy_native_only(legacy_source, legacy_dest, self.cli)
        self.assertFalse(legacy_dest.exists())
        legacy_report = fixture.copy_without_python_assets(legacy_source, legacy_dest, self.cli)
        self.assertEqual(len(legacy_report["removed"]), 5)
        self.assertNotIn("mode", legacy_report)
        legacy_record = self.root / "legacy-fixture.json"
        shutil.rmtree(legacy_dest, ignore_errors=True)
        fixture.prepare_fixture(legacy_source, legacy_dest, self.cli, legacy_record)
        legacy_verified = fixture.verify_fixture(legacy_record, legacy_dest / self.cli)
        self.assertEqual(len(legacy_verified["removed"]), 5)
        self.assertEqual(tuple(legacy_verified["after"][cli_key]), legacy_before[cli_key])


if __name__ == "__main__":
    unittest.main()
