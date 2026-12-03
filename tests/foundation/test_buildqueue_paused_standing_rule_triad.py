#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""+ / - / regression triad for buildqueue.standing_rule_specs() honoring
[paused:true] even when ## Completed (Recent) holds older [rule:...] entries.
"""

from __future__ import annotations

import sys
import tempfile
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
if str(REPO) not in sys.path:
    sys.path.insert(0, str(REPO))

from scripts import buildqueue as bq


class TestBuildqueuePausedStandingRuleTriad(unittest.TestCase):
    def test_regression_completed_history_cannot_unpause_standing_rule(self) -> None:
        """Regression: completed [rule:stackage-next-shard] lines must NOT
        overwrite [paused:true] on the real ## Standing Auto-Refill rule.
        """
        md = (
            "# Build Queue\n\n"
            "## Queued\n\n"
            "## Standing Auto-Refill\n\n"
            "- [ ] **stackage-next-shard** `[rule:stackage-next-shard] "
            "[paused:true] [host:any] [cooldown:15m] [priority:P1] "
            "[timeout:14400s] [preset:stackage-next-shard]`\n\n"
            "## Completed (Recent)\n\n"
            "- [x] **standing stackage-next-shard (auto) [426 cells pending]** "
            "`[id:bq-auto-003] [P1] [host:aarch64-darwin-5.lan] [timeout:14400s] "
            "[preset:stackage-next-shard] [rule:stackage-next-shard] [rc:1] "
            "[dur:3s] [finished:2026-11-30T20:48:43Z]`\n"
        )
        with tempfile.TemporaryDirectory() as td:
            qp = Path(td) / "BUILDQUEUE.md"
            qp.write_text(md, encoding="utf-8")
            specs = {s["rule"]: s for s in bq.standing_rule_specs(str(qp))}
            self.assertIn("stackage-next-shard", specs)
            self.assertTrue(
                specs["stackage-next-shard"]["paused"],
                "completed history line must not overwrite paused=True",
            )

    def test_positive_live_repo_buildqueue_keeps_stackage_and_flagship_paused(self) -> None:
        """Positive (+): repo BUILDQUEUE.md parses exactly one spec per rule,
        with stackage-next-shard and flagship-next-app paused=True.
        """
        specs_list = bq.standing_rule_specs(str(REPO / "BUILDQUEUE.md"))
        rules = [s["rule"] for s in specs_list]
        self.assertEqual(len(rules), len(set(rules)), "duplicate rule specs emitted")
        by_rule = {s["rule"]: s for s in specs_list}
        self.assertTrue(by_rule["stackage-next-shard"]["paused"])
        self.assertTrue(by_rule["flagship-next-app"]["paused"])
        self.assertFalse(by_rule["perf-freshness"]["paused"])

    def test_negative_missing_file_and_unknown_rule_fail_closed(self) -> None:
        """Negative (-): missing queue file returns [] and unknown rules are ignored."""
        self.assertEqual(bq.standing_rule_specs("/nonexistent/BUILDQUEUE.md"), [])
        with tempfile.TemporaryDirectory() as td:
            qp = Path(td) / "BUILDQUEUE.md"
            qp.write_text(
                "## Standing Auto-Refill\n"
                "- [ ] **bogus** `[rule:not-a-real-rule] [paused:true]`\n",
                encoding="utf-8",
            )
            specs = bq.standing_rule_specs(str(qp))
            self.assertNotIn("not-a-real-rule", [s["rule"] for s in specs])


if __name__ == "__main__":
    unittest.main()
