#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""+ / - / regression triad for named tmux pane roles (scripts/tmux_roles.py)."""

from __future__ import annotations

import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import tmux_roles as tr  # noqa: E402


SAMPLE_LISTING = "\n".join([
    "%99\t\tMacBook-Air.local\tM:1.1",
    "%37\tjvm-ghc-hydrogen-coordinator\tjvm-ghc-hydrogen-coordinator\tM:2.1",
    "%2\tjvm-ghc-neon-supervisor\tjvm-ghc-neon-supervisor\tM:2.2",
    "%48\t\tcustom-role\tM:3.2",
])


class TmuxRolesTriad(unittest.TestCase):
    def test_positive_resolve_by_role_alias_title_and_explicit_id(self) -> None:
        panes = tr.parse_pane_listing(SAMPLE_LISTING)
        self.assertEqual(len(panes), 4)
        self.assertEqual(
            tr.resolve_pane_from_list("jvm-ghc-neon-supervisor", panes), "%2")
        self.assertEqual(
            tr.resolve_pane_from_list("neon-supervisor", panes), "%2")
        self.assertEqual(
            tr.resolve_pane_from_list("hydrogen-coordinator", panes), "%37")
        self.assertEqual(
            tr.resolve_pane_from_list("tier2", panes), "%37")
        # Fallback to pane_title if @jvm_ghc_role is unset
        self.assertEqual(
            tr.resolve_pane_from_list("custom-role", panes), "%48")
        # Explicit %N pane ID passes through unchanged
        self.assertEqual(
            tr.resolve_pane_from_list("%77", panes), "%77")

    def test_negative_invalid_and_missing_roles_fail_closed(self) -> None:
        panes = tr.parse_pane_listing(SAMPLE_LISTING)
        self.assertIsNone(tr.resolve_pane_from_list("", panes))
        self.assertIsNone(tr.resolve_pane_from_list("unknown-role", panes))
        self.assertIsNone(tr.resolve_pane_from_list("; rm -rf /", panes))
        self.assertEqual(
            tr.resolve_pane_from_list("missing", panes, fallback="%2"), "%2")
        self.assertEqual(tr.canonical_role("bad role with spaces!"), "")
        self.assertFalse(tr.tag_pane("not-a-pane", "neon-supervisor"))
        self.assertFalse(tr.tag_pane("%2", "bad role!"))

    def test_regression_no_hardcoded_pane_defaults_in_scripts(self) -> None:
        import buildqueue as bq
        import cockpit_server as cs
        import remote_queue as rq
        import wake_coordinator as wc
        self.assertEqual(wc.DEFAULT_PANE, tr.ROLE_COORDINATOR)
        self.assertEqual(rq.WAKE_PANE, tr.ROLE_COORDINATOR)
        self.assertEqual(bq.WAKE_PANE, tr.ROLE_COORDINATOR)
        self.assertEqual(cs.CockpitState(ROOT).feedback_pane, tr.ROLE_SUPERVISOR)


if __name__ == "__main__":
    unittest.main()
