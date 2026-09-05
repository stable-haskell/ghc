# SPDX-License-Identifier: Apache-2.0
"""The integrity manifest must not pin transient lease state.

`state/leases.json` is mutated by agents whenever they acquire or release a
lease. That is normal operation and can happen while a gate is validating, so
pinning it in the manifest guarantees the manifest goes stale during ordinary
multi-agent work. It red-gated the supervisor twice on 2026-09-05, both times
for a file the change under test could not reach.

The file stays TRACKED -- lease history is auditable in git. It is only excluded
from the hash manifest, whose job is detecting UNEXPECTED change to evidence and
source.

These tests also guard the failure mode found while writing the fix: the
exclusion was first added to `iter_repo_files`, which the validator does NOT use
for the manifest comparison, so the fix did nothing until the control was run.
`test_generator_and_validator_agree` asserts the exclusion sits inside
`iter_handoff_paths` specifically, so the no-op version fails here.

THE END-TO-END CONTROL IS NOT IN THIS SUITE, AND THAT IS DELIBERATE. It was
executed manually and both directions were observed:

    state/leases.json mutated          -> validate_handoff exit 0  TOLERATED
    docs/testing/GOAL-0002-FREEZE.md   -> validate_handoff exit 1  CAUGHT,
      tampered                            naming the file

Running it inside this suite spawns a validator that walks and hashes ~8000
files, which pushed `make foundation-tests` past its runner timeout twice. To
re-run it by hand: mutate `state/leases.json`, run
`python3 scripts/validate_handoff.py`, expect 0; then append a line to any
tracked evidence file and expect 1. The cheap assertions below guard the
regression; that control proves the behaviour.
"""
import json
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LEASES = "state/leases.json"


class ManifestExcludesLeaseStateTests(unittest.TestCase):
    def test_leases_absent_from_manifest_json(self):
        manifest = json.loads((ROOT / "MANIFEST.json").read_text(encoding="utf-8"))
        paths = {e["path"] for e in manifest.get("files", [])}
        self.assertNotIn(LEASES, paths, "transient lease state must not be manifest-pinned")

    def test_leases_absent_from_sha256sums(self):
        text = (ROOT / "SHA256SUMS").read_text(encoding="utf-8")
        self.assertNotIn(LEASES, text, "transient lease state must not be hash-pinned")

    def test_generator_and_validator_agree(self):
        """Both sides must carry the same exclusion, or they disagree on coverage."""
        gen = (ROOT / "scripts" / "update_hashes.py").read_text(encoding="utf-8")
        val = (ROOT / "scripts" / "validate_handoff.py").read_text(encoding="utf-8")
        self.assertIn(LEASES, gen, "update_hashes.py must exclude the lease file")
        # The validator's manifest comparison uses iter_handoff_paths, NOT
        # iter_repo_files. Excluding only in the latter is a no-op, which is the
        # mistake this assertion exists to catch.
        head = val.split("def iter_handoff_paths", 1)
        self.assertEqual(len(head), 2, "iter_handoff_paths must exist")
        self.assertIn(LEASES, head[1].split("def ", 1)[0],
                      "validate_handoff.py must exclude the lease file inside "
                      "iter_handoff_paths, not merely in iter_repo_files")


if __name__ == "__main__":
    unittest.main()
