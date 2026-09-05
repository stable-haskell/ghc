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

    def test_mutating_leases_does_not_fail_validation(self):
        """The control. A lease change must not red the gate."""
        path = ROOT / LEASES
        original = path.read_text(encoding="utf-8")
        try:
            data = json.loads(original)
            entries = data if isinstance(data, list) else data["leases"]
            entries.append({
                "run_id": "REGRESSION-PROBE",
                "branch": "agent/regression/probe",
                "status": "active",
                "paths": ["/tmp/regression-probe"],
            })
            path.write_text(json.dumps(data, indent=2) + "\n", encoding="utf-8")
            proc = subprocess.run(
                [sys.executable, "scripts/validate_handoff.py"],
                cwd=ROOT, capture_output=True, text=True,
            )
            self.assertEqual(proc.returncode, 0,
                             "a lease mutation must not fail handoff validation:\n"
                             + proc.stdout + proc.stderr)
        finally:
            path.write_text(original, encoding="utf-8")


if __name__ == "__main__":
    unittest.main()
