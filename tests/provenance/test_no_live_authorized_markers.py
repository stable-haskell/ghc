# SPDX-License-Identifier: Apache-2.0
"""No live AUTHORIZED launch gate may remain under oracle/0001/evidence/.

An `AUTHORIZED` marker is a live launch gate: supervisors refuse to start
without one and consume exactly one attempt. Leaving spent markers in place
leaves standing authorizations lying around, which is why 52 of them were
swept to `.consumed` on 2026-09-02.

`test_goal_blocked_pin` only checks a handful of *named* wire packages, so it
did not catch a freshly-created marker in a new package -- one was staged for
commit and caught only by adversarial review. This test is the generalised
guard: it fails on ANY file named exactly `AUTHORIZED` anywhere UNDER
`oracle/0001/evidence/`, whatever its directory is called.

**Corrected 2026-09-07.** This said "wherever it appears", which is false
and was measured so: a planted `oracle/0003/AUTHORIZED` PASSES, while the
same file under `oracle/0001/evidence/` fails with rc=2. `EVIDENCE` below
is the scope, and line 1 of this docstring already said so.

**Corrected again, periodic review 983 H12.** The paragraph that stood here
said "there is no gap". That is FALSE, and the correction is the finding.

It is true of the consumer it named: `d9c_live_attribution_probe.py`
defines `ORACLE_0001_EVIDENCE_ROOT` and resolves the marker beneath it.
**There are two consumers.** `scripts/supervise_nix_realization.py` is gate
machinery -- `supervise-realization-check` is in `CHECKS` -- and applies NO
confinement to `--evidence-dir` or `--gate`. Measured with `--dry-run`,
launching nothing; `main()` checks the gate before the drv, so these two
outcomes separate cleanly:

    --evidence-dir agent-scratch/2026-09-02-second-realization
       -> refused: drv missing ...            THE GATE PASSED
    --evidence-dir <scratch dir, no marker>   (control)
       -> refused: no AUTHORIZED marker at ...

And such a marker exists in the tree today, untracked, at
`agent-scratch/2026-09-02-second-realization/AUTHORIZED`. It will not reach
another clone, but it is live on this machine and no gate reports it.

So this walk does NOT provide its stated property for one of the two
consumers. The assertions below are unchanged and still correct for what
they scan; only the claim about coverage was wrong. Repairing it is
operator decision 20 -- confining the consumer changes its default, and
widening this walk would go red immediately on the marker above.

Convention: rename to `AUTHORIZED.consumed` once the attempt is spent. That
preserves the record (content unchanged) while removing the live gate.
"""
from __future__ import annotations

import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
EVIDENCE = ROOT / "oracle" / "0001" / "evidence"


class NoLiveAuthorizedMarkerTests(unittest.TestCase):
    def test_evidence_tree_exists(self) -> None:
        self.assertTrue(EVIDENCE.is_dir(), f"missing {EVIDENCE}")

    def test_no_file_named_exactly_AUTHORIZED(self) -> None:
        live = sorted(
            p.relative_to(ROOT).as_posix()
            for p in EVIDENCE.rglob("AUTHORIZED")
            if p.is_file()
        )
        self.assertEqual(
            live,
            [],
            "Live AUTHORIZED launch gate(s) found. Each is a standing "
            "authorization a supervisor will consume. Rename to "
            "'AUTHORIZED.consumed' (content unchanged) once spent:\n  "
            + "\n  ".join(live),
        )

    def test_consumed_markers_are_the_convention(self) -> None:
        consumed = list(EVIDENCE.rglob("AUTHORIZED.consumed"))
        self.assertGreater(
            len(consumed), 0, "expected spent markers recorded as .consumed"
        )


if __name__ == "__main__":
    unittest.main()
