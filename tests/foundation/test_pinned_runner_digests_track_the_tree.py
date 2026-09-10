#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""A repair to a digest-pinned runner file must re-record the digest.

Goal 0021 review rounds 2 and 3. `scripts/agent_supervisor.py` is one of four
files pinned by sha256 in five records of Goal 0020's one-shot
execution-clearance package. Repairing it makes those records stale, and stale
records turn `make ready` red -- deterministically, not intermittently.

That happened **three times in one session**, each time for the same reason: the
only guard lived in `tests/provenance`, which `make check`/`make ready` runs but
`make foundation-tests` does not. Between edits I ran `foundation-tests`
constantly and `make ready` rarely, so the signal always arrived late, once via
an adversarial review that read a ledger claiming a green gate while the gate was
red.

This is not a second copy of that guard. It calls the SAME source of truth --
`d9c_one_shot_execution_clearance.runner_supervisor_hashes()` -- and only moves
the signal into the suite that actually runs after every edit. If this and the
provenance test ever disagree, that file is the authority.
"""
from __future__ import annotations

import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_one_shot_execution_clearance import (  # noqa: E402
    ONE_SHOT_EVIDENCE_ID,
    runner_supervisor_hashes,
)

EVIDENCE = ROOT / "oracle/0001/evidence" / ONE_SHOT_EVIDENCE_ID


class PinnedRunnerDigestsTrackTheTree(unittest.TestCase):
    def test_every_record_pins_the_digest_the_file_actually_has(self) -> None:
        live = runner_supervisor_hashes()
        stale: list[str] = []
        checked = 0
        for record in sorted(EVIDENCE.glob("*.json")):
            try:
                doc = json.loads(record.read_text(encoding="utf-8"))
            except json.JSONDecodeError as exc:
                self.fail(f"{record.name} is not valid JSON: {exc}")
            pinned = doc.get("runner_supervisor_hashes")
            if not isinstance(pinned, dict):
                continue
            checked += 1
            for name, digest in pinned.items():
                if name in live and live[name] != digest:
                    stale.append(f"{record.name}:{name} pins {digest[:12]}… but the file is {live[name][:12]}…")
        self.assertGreater(checked, 0, "no clearance record carries runner_supervisor_hashes")
        self.assertEqual(
            stale, [],
            "a digest-pinned runner file was repaired without re-recording the "
            "digest; `make ready` is red until it is. Repair the record in the "
            "SAME commit as the file.\n" + "\n".join(stale),
        )


if __name__ == "__main__":
    unittest.main()
