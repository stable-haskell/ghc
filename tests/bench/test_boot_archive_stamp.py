# SPDX-License-Identifier: Apache-2.0
"""Compiler+RTS digest stamping for `boot-archive.jar` (`W16-6`).

Covers `scripts/boot_archive_stamp.py` (deterministic digests,
idempotent `producer-evidence.txt` stamping, fresh/unstamped/stale
detection) and the `compile_adapters.py` boot-archive provenance
reporting. All fixtures live in temporary directories: the shared
`.build/boot-archive` cache is never touched.
"""
from __future__ import annotations

import json
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HARNESS = ROOT / "benchmarks" / "harness"
SCRIPTS = ROOT / "scripts"
if str(HARNESS) not in sys.path:
    sys.path.insert(0, str(HARNESS))
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import boot_archive_stamp as stamp_helper  # noqa: E402
from compile_adapters import (  # noqa: E402
    boot_archive_provenance,
    full_backend_provenance,
)

STAMP_SCRIPT = SCRIPTS / "boot_archive_stamp.py"

EVIDENCE_PREAMBLE = """producer reference-java-bootstrap
argv: java -Xmx1g -cp compiler.jar:rt.jar ghcjvm.compiler.Main --jar boot-archive.jar A.jstg.json
archive_sha256: 09a0639f452d5c8d388b5617204f7b1c355e4397612e115d496897bc2fa8b32d
output_bytes: 5442749
compiler_jar_sha256: b66e32dea7bc7dc931b2b60a9d92a7e133cc68cccfcb17752d3e8d2cd9f6f246
rts_jar_sha256: ad9894f83b6d2934c117ec7c63cf5d19da0ac62b543d6e13002d373a0470d2ae
bcprov_jar_sha256: 82cf3a2af766c3bc874f6d36b9f20a8b99a8f09762dc776e8a227a45d8daaafb
java_version: openjdk version "25.0.3" 2026-04-21 LTS;
"""


def make_fixture_root(tmp: str) -> Path:
    """Build a minimal repo-layout fixture with compiler+RTS sources."""
    root = Path(tmp)
    compiler_dir = root / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
    rts_dir = root / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
    compiler_dir.mkdir(parents=True)
    rts_dir.mkdir(parents=True)
    (compiler_dir / "Codegen.java").write_text(
        "package ghcjvm.compiler;\npublic final class Codegen {}\n",
        encoding="utf-8",
    )
    (compiler_dir / "Main.java").write_text(
        "package ghcjvm.compiler;\npublic final class Main {}\n",
        encoding="utf-8",
    )
    (rts_dir / "ByteArray.java").write_text(
        "package ghcjvm.rts;\npublic final class ByteArray {}\n",
        encoding="utf-8",
    )
    return root


def write_evidence(root: Path, build_subdir: str = ".build-fixture") -> Path:
    """Write an unstamped `producer-evidence.txt` fixture; return its path."""
    evidence = root / build_subdir / "producer-evidence.txt"
    evidence.parent.mkdir(parents=True, exist_ok=True)
    evidence.write_text(EVIDENCE_PREAMBLE, encoding="utf-8")
    return evidence


def run_cli(*argv: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [sys.executable, str(STAMP_SCRIPT), *argv],
        capture_output=True,
        text=True,
        timeout=120,
    )


class DigestComputationTests(unittest.TestCase):
    def test_digests_are_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            first = stamp_helper.compute_digests(root)
            second = stamp_helper.compute_digests(root)
            self.assertEqual(first, second)
            for key in stamp_helper.STAMP_KEYS:
                self.assertEqual(len(first[key]), 64)
                int(first[key], 16)

    def test_digests_ignore_creation_order(self) -> None:
        with tempfile.TemporaryDirectory() as tmp1, tempfile.TemporaryDirectory() as tmp2:
            root1 = make_fixture_root(tmp1)
            root2 = Path(tmp2)
            # Same content, reverse creation order.
            rts_dir = root2 / "jvm" / "rts" / "src" / "ghcjvm" / "rts"
            compiler_dir = root2 / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
            rts_dir.mkdir(parents=True)
            compiler_dir.mkdir(parents=True)
            (rts_dir / "ByteArray.java").write_text(
                "package ghcjvm.rts;\npublic final class ByteArray {}\n",
                encoding="utf-8",
            )
            (compiler_dir / "Main.java").write_text(
                "package ghcjvm.compiler;\npublic final class Main {}\n",
                encoding="utf-8",
            )
            (compiler_dir / "Codegen.java").write_text(
                "package ghcjvm.compiler;\npublic final class Codegen {}\n",
                encoding="utf-8",
            )
            self.assertEqual(
                stamp_helper.compute_digests(root1),
                stamp_helper.compute_digests(root2),
            )

    def test_source_change_moves_both_digests_without_build_output(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            before = stamp_helper.compute_digests(root)
            # No .build/jvm output: bytecode digest mirrors the source digest.
            self.assertEqual(
                before[stamp_helper.SOURCE_SHA_KEY],
                before[stamp_helper.BYTECODE_SHA_KEY],
            )
            codegen = (
                root / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "Codegen.java"
            )
            codegen.write_text(
                codegen.read_text(encoding="utf-8") + "// wave-16 tweak\n",
                encoding="utf-8",
            )
            after = stamp_helper.compute_digests(root)
            self.assertNotEqual(before, after)

    def test_rts_change_moves_digests(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            before = stamp_helper.compute_digests(root)
            byte_array = (
                root / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "ByteArray.java"
            )
            byte_array.write_text(
                byte_array.read_text(encoding="utf-8") + "// wave-16 tweak\n",
                encoding="utf-8",
            )
            after = stamp_helper.compute_digests(root)
            self.assertNotEqual(
                before[stamp_helper.SOURCE_SHA_KEY],
                after[stamp_helper.SOURCE_SHA_KEY],
            )

    def test_compiled_classes_prefer_bytecode_entries(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            source_only = stamp_helper.compute_digests(root)
            class_dir = root / ".build" / "jvm" / "compiler" / "ghcjvm" / "compiler"
            class_dir.mkdir(parents=True)
            (class_dir / "Codegen.class").write_bytes(b"\xca\xfe\xba\xbe")
            rts_class_dir = root / ".build" / "jvm" / "rts"
            rts_class_dir.mkdir(parents=True)
            with_build = stamp_helper.compute_digests(root)
            # Sources unchanged, but compiled entries now drive bytecode.
            self.assertEqual(
                source_only[stamp_helper.SOURCE_SHA_KEY],
                with_build[stamp_helper.SOURCE_SHA_KEY],
            )
            self.assertNotEqual(
                source_only[stamp_helper.BYTECODE_SHA_KEY],
                with_build[stamp_helper.BYTECODE_SHA_KEY],
            )


class StampEvidenceTests(unittest.TestCase):
    def test_stamp_preserves_existing_lines_and_is_idempotent(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            evidence = write_evidence(root)
            stamp_helper.stamp(evidence, root)
            first = evidence.read_text(encoding="utf-8")
            for line in EVIDENCE_PREAMBLE.splitlines():
                self.assertIn(line, first)
            digests = stamp_helper.compute_digests(root)
            for key in stamp_helper.STAMP_KEYS:
                self.assertIn(f"{key}: {digests[key]}", first)
            stamp_helper.stamp(evidence, root)
            self.assertEqual(first, evidence.read_text(encoding="utf-8"))

    def test_stamp_refreshes_changed_digests_in_place(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            evidence = write_evidence(root)
            stamp_helper.stamp(evidence, root)
            before = evidence.read_text(encoding="utf-8")
            codegen = (
                root / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "Codegen.java"
            )
            codegen.write_text(
                codegen.read_text(encoding="utf-8") + "// refresh\n",
                encoding="utf-8",
            )
            stamp_helper.stamp(evidence, root)
            after = evidence.read_text(encoding="utf-8")
            self.assertNotEqual(before, after)
            for line in EVIDENCE_PREAMBLE.splitlines():
                self.assertIn(line, after)

    def test_stamp_writes_closure_marker(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            evidence = write_evidence(root)
            closure = root / "testsuite-closure"
            closure.mkdir()
            digests = stamp_helper.stamp(evidence, root, closure)
            marker = closure / stamp_helper.CLOSURE_FILENAME
            self.assertTrue(marker.is_file())
            text = marker.read_text(encoding="utf-8")
            for key in stamp_helper.STAMP_KEYS:
                self.assertIn(f"{key}: {digests[key]}", text)

    def test_stamp_missing_evidence_is_an_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            with self.assertRaises(stamp_helper.StampError):
                stamp_helper.stamp(root / "absent.txt", root)


class CheckCliTests(unittest.TestCase):
    def test_compute_reports_both_digests(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            proc = run_cli("compute", "--root", str(root))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            payload = json.loads(proc.stdout)
            for key in stamp_helper.STAMP_KEYS:
                self.assertEqual(len(payload[key]), 64)

    def test_unstamped_evidence_exits_2(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            evidence = write_evidence(root)
            proc = run_cli(
                "check", "--evidence", str(evidence), "--root", str(root)
            )
            self.assertEqual(proc.returncode, 2, proc.stderr)
            self.assertEqual(json.loads(proc.stdout)["status"], "unstamped")

    def test_fresh_after_stamp_exits_0(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            evidence = write_evidence(root)
            closure = root / "testsuite-closure"
            closure.mkdir()
            stamp_proc = run_cli(
                "stamp",
                "--evidence",
                str(evidence),
                "--closure-dir",
                str(closure),
                "--root",
                str(root),
            )
            self.assertEqual(stamp_proc.returncode, 0, stamp_proc.stderr)
            check_proc = run_cli(
                "check",
                "--evidence",
                str(evidence),
                "--closure-dir",
                str(closure),
                "--root",
                str(root),
            )
            self.assertEqual(check_proc.returncode, 0, check_proc.stderr)
            report = json.loads(check_proc.stdout)
            self.assertEqual(report["status"], "fresh")
            self.assertEqual(
                report["recorded"], report["current"]
            )

    def test_stale_compiler_source_after_codegen_change(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            evidence = write_evidence(root)
            self.assertEqual(
                run_cli(
                    "stamp", "--evidence", str(evidence), "--root", str(root)
                ).returncode,
                0,
            )
            codegen = (
                root / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "Codegen.java"
            )
            codegen.write_text(
                codegen.read_text(encoding="utf-8") + "// stale\n",
                encoding="utf-8",
            )
            proc = run_cli(
                "check", "--evidence", str(evidence), "--root", str(root)
            )
            self.assertEqual(proc.returncode, 2)
            report = json.loads(proc.stdout)
            self.assertEqual(report["status"], "stale")
            self.assertNotEqual(
                report["recorded"][stamp_helper.BYTECODE_SHA_KEY],
                report["current"][stamp_helper.BYTECODE_SHA_KEY],
            )
            self.assertIn(
                stamp_helper.BYTECODE_SHA_KEY, report["diagnostic"]
            )

    def test_stale_rts_source_after_bytearray_change(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            evidence = write_evidence(root)
            self.assertEqual(
                run_cli(
                    "stamp", "--evidence", str(evidence), "--root", str(root)
                ).returncode,
                0,
            )
            byte_array = (
                root / "jvm" / "rts" / "src" / "ghcjvm" / "rts" / "ByteArray.java"
            )
            byte_array.write_text(
                byte_array.read_text(encoding="utf-8") + "// stale\n",
                encoding="utf-8",
            )
            proc = run_cli(
                "check", "--evidence", str(evidence), "--root", str(root)
            )
            self.assertEqual(proc.returncode, 2)
            self.assertEqual(json.loads(proc.stdout)["status"], "stale")

    def test_warn_only_exits_0_when_stale(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            evidence = write_evidence(root)
            proc = run_cli(
                "check",
                "--evidence",
                str(evidence),
                "--root",
                str(root),
                "--warn-only",
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(json.loads(proc.stdout)["status"], "unstamped")


class AdapterProvenanceTests(unittest.TestCase):
    def _stamped_fixture(self, tmp: str) -> tuple[Path, Path, dict[str, str]]:
        root = make_fixture_root(tmp)
        build_root = root / "build-out"
        evidence = build_root / "boot-archive" / "producer-evidence.txt"
        evidence.parent.mkdir(parents=True)
        evidence.write_text(EVIDENCE_PREAMBLE, encoding="utf-8")
        digests = stamp_helper.stamp(evidence, root)
        return root, build_root, digests

    def test_unstamped_archive_reports_not_fresh_without_failing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            build_root = root / "build-out"
            evidence = build_root / "boot-archive" / "producer-evidence.txt"
            evidence.parent.mkdir(parents=True)
            evidence.write_text(EVIDENCE_PREAMBLE, encoding="utf-8")
            provenance = boot_archive_provenance(
                build_root=build_root, source_repo=root
            )
            self.assertEqual(
                provenance,
                {
                    "boot_archive_compiler_rts_sha256": None,
                    "boot_archive_fresh": False,
                },
            )

    def test_missing_evidence_reports_not_fresh_without_failing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = make_fixture_root(tmp)
            provenance = boot_archive_provenance(
                build_root=root / "no-such-build", source_repo=root
            )
            self.assertFalse(provenance["boot_archive_fresh"])
            self.assertIsNone(provenance["boot_archive_compiler_rts_sha256"])

    def test_stamped_archive_reports_fresh(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root, build_root, digests = self._stamped_fixture(tmp)
            provenance = boot_archive_provenance(
                build_root=build_root, source_repo=root
            )
            self.assertEqual(
                provenance,
                {
                    "boot_archive_compiler_rts_sha256": digests[
                        stamp_helper.BYTECODE_SHA_KEY
                    ],
                    "boot_archive_fresh": True,
                },
            )

    def test_stale_archive_reports_recorded_sha_and_not_fresh(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root, build_root, digests = self._stamped_fixture(tmp)
            codegen = (
                root / "jvm" / "compiler" / "src" / "ghcjvm" / "compiler"
                / "Codegen.java"
            )
            codegen.write_text(
                codegen.read_text(encoding="utf-8") + "// drift\n",
                encoding="utf-8",
            )
            provenance = boot_archive_provenance(
                build_root=build_root, source_repo=root
            )
            self.assertFalse(provenance["boot_archive_fresh"])
            self.assertEqual(
                provenance["boot_archive_compiler_rts_sha256"],
                digests[stamp_helper.BYTECODE_SHA_KEY],
            )

    def test_default_provenance_shape_is_unchanged(self) -> None:
        # Long-lived A/B consumers compare this shape exactly.
        self.assertEqual(
            set(full_backend_provenance()),
            {"repo_root", "source_repo", "build_root"},
        )

    def test_opt_in_provenance_carries_boot_archive_stamp(self) -> None:
        provenance = full_backend_provenance(include_boot_archive=True)
        self.assertIn("boot_archive_compiler_rts_sha256", provenance)
        self.assertIn("boot_archive_fresh", provenance)
        self.assertIsInstance(provenance["boot_archive_fresh"], bool)


if __name__ == "__main__":
    unittest.main()
