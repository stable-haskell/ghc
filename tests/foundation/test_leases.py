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

    def test_oracle_0010_model_is_protected(self) -> None:
        """W1.1 H1-12 / Goal 0023 INV-TEST-001.

        A W1.3..W1.8 lease must not be grantable over the wait/wake reference
        model the harness judges against.
        """
        prefixes = list(PROTECTED_PREFIXES)
        self.assertTrue(
            path_in_prefixes("oracle/0010/model/wait_wake_ref.py", prefixes)
        )
        self.assertTrue(
            path_in_prefixes("oracle/0010/model/PROTECTED.md", prefixes)
        )

    def test_every_goal_has_its_evidence_and_freeze_protected(self) -> None:
        """2026-09-06 periodic review H3, as a CLASS.

        review-696 hand-added the Goal 0002 surfaces, reasoning that a freeze
        "exists precisely so implementation results cannot be tuned to satisfy
        them, which only holds if the implementer cannot edit them". Goal 0003
        then created the identical surfaces and nobody added them, so an agent
        leased on the ACTIVE goal could rewrite the freeze that sets its own
        bar and its own review evidence. The old test asserted the instance --
        three literal Goal 0001 paths. This asserts the rule, over every goal
        the state file declares, so goal 0004 cannot reintroduce it.
        """
        import json
        root = Path(__file__).resolve().parents[2]
        state = json.loads(
            (root / "state" / "goal-state.json").read_text(encoding="utf-8"))
        ids = [g["id"] for g in state["goals"]]
        self.assertGreater(len(ids), 1, ids)
        prefixes = list(PROTECTED_PREFIXES)
        for gid in ids:
            with self.subTest(goal=gid):
                self.assertTrue(
                    path_in_prefixes(f"oracle/{gid}/evidence/x/FINDINGS.md",
                                     prefixes),
                    f"goal {gid} evidence is writable by a leased agent")
                self.assertTrue(
                    path_in_prefixes(f"docs/testing/GOAL-{gid}-FREEZE.md",
                                     prefixes),
                    f"goal {gid} freeze is writable by a leased agent")

    def test_the_normative_spec_is_not_agent_writable(self) -> None:
        """A validator measured against a spec must not be able to edit it."""
        self.assertTrue(
            path_in_prefixes("docs/spec/JSTG-V1.md", list(PROTECTED_PREFIXES)))

    def test_the_observed_corpus_is_not_agent_writable(self) -> None:
        """AC10 round 16, M1. Fixtures called read-only must not be leasable.

        This is a LEASE check, not a content pin. Round 16 walked through
        PROTECTED_PREFIXES on docs/architecture/ because no gate compared
        bytes. The bytes live in test_corpus_observed_frozen.py.
        """
        prefixes = list(PROTECTED_PREFIXES)
        self.assertTrue(
            path_in_prefixes(
                "patches/ghc/corpus/observed/C5Unar-stg-initial.txt",
                prefixes))
        self.assertTrue(
            path_in_prefixes(
                "patches/ghc/corpus/observed/C1Prim-stg.txt", prefixes))

    def test_implementation_sources_stay_writable(self) -> None:
        """The control: protection that swallowed the implementation would
        block all delegated work while looking strictly safer."""
        prefixes = list(PROTECTED_PREFIXES)
        for p in ("patches/ghc/jstg/validate.py", "spikes/ffi/Makefile",
                  "scripts/agent_leases.py"):
            with self.subTest(path=p):
                self.assertFalse(path_in_prefixes(p, prefixes))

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

    def test_allowing_oracle_0010_model_is_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "leases.json"
            path.write_text(json.dumps({"schema_version": 1, "leases": []}), encoding="utf-8")
            with self.assertRaises(LeaseError):
                acquire(
                    "run-model",
                    "0023",
                    "agent/grok/w1.3-mvar",
                    "/tmp/mvar",
                    ["oracle/0010/model/"],
                    ["goals/"],
                    "2099-01-01T00:00:00+00:00",
                    path=path,
                )


if __name__ == "__main__":
    unittest.main()
