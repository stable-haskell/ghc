# SPDX-License-Identifier: Apache-2.0
"""Structural checks for the W0.10 raw-sample schema and helpers (N10-2)."""
from __future__ import annotations

import tempfile
import unittest
from pathlib import Path

from bench.samples import (
    SCHEMA_PATH,
    SCHEMA_VERSION,
    host_info,
    jvm_info,
    load_schema,
    new_sample,
    program_hash,
    provenance_info,
    require_out_dir,
    validate_sample,
    write_sample,
)


class SampleSchemaTests(unittest.TestCase):
    def test_schema_file_exists_and_declares_kinds(self) -> None:
        self.assertTrue(SCHEMA_PATH.is_file())
        schema = load_schema()
        self.assertEqual(schema["properties"]["schema_version"]["const"], 2)
        self.assertEqual(SCHEMA_VERSION, 2)
        self.assertEqual(
            schema["properties"]["kind"]["enum"],
            ["startup", "metaspace", "phase"],
        )
        host_req = set(schema["properties"]["host"]["required"])
        for key in (
            "cpu_brand",
            "hw_ncpu",
            "hw_memsize_bytes",
            "os_build",
            "cpu_clock_hz",
        ):
            self.assertIn(key, host_req)
        jvm_req = set(schema["properties"]["jvm"]["required"])
        for key in (
            "java_version_lines",
            "java_vm_line",
            "jvm_flags",
            "gc_name",
            "heap_initial_bytes",
            "heap_max_bytes",
            "warmup_policy",
        ):
            self.assertIn(key, jvm_req)
        self.assertEqual(
            set(schema["properties"]["provenance"]["required"]),
            {"git_tip", "program_hash"},
        )

    def test_new_sample_validates_and_carries_n10_2_fields(self) -> None:
        sample = new_sample(
            kind="phase",
            phases_enabled=False,
            argv=["unit"],
            raw={"phases": []},
        )
        self.assertEqual(validate_sample(sample), [])
        self.assertEqual(sample["schema_version"], 2)
        self.assertIn("cpu_brand", sample["host"])
        self.assertIsInstance(sample["jvm"]["java_version_lines"], list)
        self.assertTrue(sample["jvm"]["jvm_flags"])
        self.assertEqual(len(sample["provenance"]["program_hash"]), 64)
        self.assertTrue(sample["provenance"]["git_tip"])

    def test_host_and_jvm_helpers_match_host_config_spirit(self) -> None:
        host = host_info()
        self.assertGreaterEqual(host["hw_ncpu"], 1)
        jvm = jvm_info(jvm_flags=["-Xms1g", "-Xmx1g"])
        self.assertEqual(jvm["heap_initial_bytes"], 1024**3)
        self.assertEqual(jvm["heap_max_bytes"], 1024**3)
        self.assertEqual(jvm["jvm_flags"], ["-Xms1g", "-Xmx1g"])
        prov = provenance_info()
        self.assertEqual(prov["program_hash"], program_hash())

    def test_missing_field_is_rejected(self) -> None:
        sample = new_sample(
            kind="startup",
            phases_enabled=False,
            argv=[],
            raw={},
        )
        del sample["raw"]
        errors = validate_sample(sample)
        self.assertTrue(any("raw" in e for e in errors))

    def test_missing_provenance_is_rejected(self) -> None:
        sample = new_sample(
            kind="startup",
            phases_enabled=False,
            argv=[],
            raw={},
        )
        del sample["provenance"]
        errors = validate_sample(sample)
        self.assertTrue(any("provenance" in e for e in errors))

    def test_require_out_dir_refuses_worktree(self) -> None:
        root = Path(__file__).resolve().parents[2]
        with self.assertRaises(ValueError):
            require_out_dir(root / "bench" / "out-should-fail", repo_root=root)

    def test_write_sample_jsonl_outside_tree(self) -> None:
        root = Path(__file__).resolve().parents[2]
        with tempfile.TemporaryDirectory(prefix="ghc-jvm-bench-test-") as tmp:
            out = require_out_dir(Path(tmp), repo_root=root)
            path = out / "phase.jsonl"
            sample = new_sample(
                kind="phase",
                phases_enabled=False,
                argv=["unit"],
                raw={"phases": []},
            )
            write_sample(path, sample)
            lines = path.read_text(encoding="utf-8").splitlines()
            self.assertEqual(len(lines), 1)
            self.assertIn('"kind": "phase"', lines[0])
            self.assertIn('"schema_version": 2', lines[0])


if __name__ == "__main__":
    unittest.main()
