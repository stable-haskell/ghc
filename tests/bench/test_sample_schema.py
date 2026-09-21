# SPDX-License-Identifier: Apache-2.0
"""Structural checks for the W0.10 raw-sample schema and helpers."""
from __future__ import annotations

import tempfile
import unittest
from pathlib import Path

from bench.samples import (
    SCHEMA_PATH,
    load_schema,
    new_sample,
    require_out_dir,
    validate_sample,
    write_sample,
)


class SampleSchemaTests(unittest.TestCase):
    def test_schema_file_exists_and_declares_kinds(self) -> None:
        self.assertTrue(SCHEMA_PATH.is_file())
        schema = load_schema()
        self.assertEqual(schema["properties"]["schema_version"]["const"], 1)
        self.assertEqual(
            schema["properties"]["kind"]["enum"],
            ["startup", "metaspace", "phase"],
        )

    def test_new_sample_validates(self) -> None:
        sample = new_sample(
            kind="phase",
            phases_enabled=False,
            argv=["unit"],
            raw={"phases": []},
        )
        self.assertEqual(validate_sample(sample), [])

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


if __name__ == "__main__":
    unittest.main()
