#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_leases import (  # noqa: E402
    PROTECTED_PREFIXES,
    LeaseError,
    acquire,
    allow_sets_overlap,
    normalize_path,
    path_in_prefixes,
    release,
)


class LeaseTests(unittest.TestCase):
    def test_normalize_and_overlap(self) -> None:
        self.assertEqual(normalize_path("scripts"), "scripts/")
        self.assertTrue(allow_sets_overlap(["scripts/"], ["scripts/agent_env.py"]))
        self.assertFalse(allow_sets_overlap(["scripts/"], ["tests/foundation/"]))

    def test_path_in_prefixes(self) -> None:
        self.assertTrue(path_in_prefixes("goals/0000.md", ["goals/"]))
        self.assertFalse(path_in_prefixes("scripts/run_agent.py", ["goals/"]))

    def test_overlapping_active_lease_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "leases.json"
            path.write_text(json.dumps({"schema_version": 1, "leases": []}), encoding="utf-8")
            acquire(
                "run-a",
                "0000",
                "agent/grok/0000-a",
                "/tmp/a",
                ["scripts/"],
                ["goals/"],
                "2099-01-01T00:00:00+00:00",
                path=path,
            )
            with self.assertRaises(LeaseError):
                acquire(
                    "run-b",
                    "0000",
                    "agent/grok/0000-b",
                    "/tmp/b",
                    ["scripts/agent_env.py"],
                    ["goals/"],
                    "2099-01-01T00:00:00+00:00",
                    path=path,
                )
            release("run-a", "completed", path=path)
            acquire(
                "run-b",
                "0000",
                "agent/grok/0000-b",
                "/tmp/b",
                ["scripts/"],
                ["goals/"],
                "2099-01-01T00:00:00+00:00",
                path=path,
            )

    def test_oracle_0001_src_and_evidence_are_protected(self) -> None:
        prefixes = list(PROTECTED_PREFIXES)
        self.assertTrue(
            path_in_prefixes("oracle/0001/src/WeakKeyDeadCycle.hs", prefixes)
        )
        self.assertTrue(
            path_in_prefixes(
                "oracle/0001/evidence/2026-08-20T101122Z-pre-freeze-contaminated-run/programs.json",
                prefixes,
            )
        )
        self.assertTrue(path_in_prefixes("artifacts/native-ghc/manifest.json", prefixes))

    def test_allowing_oracle_src_is_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "leases.json"
            path.write_text(json.dumps({"schema_version": 1, "leases": []}), encoding="utf-8")
            with self.assertRaises(LeaseError):
                acquire(
                    "run-src",
                    "0001",
                    "agent/grok/0001-src",
                    "/tmp/src",
                    ["oracle/0001/src/"],
                    ["goals/"],
                    "2099-01-01T00:00:00+00:00",
                    path=path,
                )


if __name__ == "__main__":
    unittest.main()
