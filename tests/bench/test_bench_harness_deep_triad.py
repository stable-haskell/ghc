# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad: budget-truncated campaigns must not silently drop cells.

regression leg: pre-fix, ``main`` built the top-level INV-TEST-004
provenance claim over ALL selected cells and recorded nothing
machine-readable about the ``--budget-seconds`` break, so a truncated
campaign's ``canonical_source_sha256`` covered never-executed cells
(and ``stdout_byte_identical`` could be True with zero executed forks)
while the summary was indistinguishable from a complete one. Post-fix,
``split_completed_cells`` scopes provenance/canary coverage to the
executed prefix and names the skipped slugs (see Note
[Budget-Truncated Campaigns] in ``run_native_vs_jvm_bench.py``).

positive (+) leg: full and partial completion splits, real-manifest
provenance scoping with hashes identical to
``perf_dashboard.canonical_source_hashes``, and honest
``stdout_byte_identical`` for genuinely executed cells.

negative (-) leg: malformed split inputs fail closed (never raise),
zero-execution and mismatch campaigns never claim byte-identity, and
corrupt ``--reuse-native-from`` payloads are refused with ValueError
(the fail-closed path ``main`` converts to exit 2).
"""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))

import perf_dashboard as dash
import run_native_vs_jvm_bench as bench


def _tier1_cells() -> list[dict]:
    manifest = bench.load_manifest()
    cells = bench.select_cells(manifest, tier="1", only=[])
    assert cells, "tier-1 manifest selection must be non-empty"
    return cells


class RegressionTruncationTests(unittest.TestCase):
    """regression leg: truncated provenance scoping (the fixed defect)."""

    def test_split_completed_cells_prefix_skips_suffix(self) -> None:
        cells = _tier1_cells()
        executed, skipped = bench.split_completed_cells(cells, 0)
        self.assertEqual(executed, [])
        self.assertEqual(
            skipped, [f"{c['id']}:{c['variant']}" for c in cells])
        executed, skipped = bench.split_completed_cells(cells, 2)
        self.assertEqual(executed, cells[:2])
        self.assertEqual(
            skipped, [f"{c['id']}:{c['variant']}" for c in cells[2:]])

    def test_provenance_covers_executed_cells_only(self) -> None:
        cells = _tier1_cells()
        executed, skipped = bench.split_completed_cells(cells, 1)
        claim = bench.build_bench_provenance(
            executed, oracle_mismatches=0, canary_passed=False)
        covered = set(claim["canonical_source_sha256"])
        executed_keys = {
            f"{c['id']}:{c['variant']}" for c in executed}
        self.assertTrue(covered, "executed cells must carry hashes")
        self.assertTrue(
            covered <= executed_keys,
            f"provenance must not cover skipped cells: {covered}")
        for slug in skipped:
            self.assertNotIn(slug, covered)

    def test_zero_execution_campaign_claims_nothing(self) -> None:
        cells = _tier1_cells()
        executed, skipped = bench.split_completed_cells(cells, 0)
        self.assertEqual(len(skipped), len(cells))
        claim = bench.build_bench_provenance(
            executed, oracle_mismatches=0, canary_passed=False)
        self.assertEqual(claim["canonical_source_sha256"], {})
        # The pre-fix overclaim: byte-identity with zero executed forks.
        self.assertFalse(claim["stdout_byte_identical"])


class PositiveScopingTests(unittest.TestCase):
    """positive (+) leg: honest splits and real-corpus provenance."""

    def test_split_full_completion_no_skips(self) -> None:
        cells = _tier1_cells()
        for done in (len(cells), len(cells) + 100):
            executed, skipped = bench.split_completed_cells(cells, done)
            self.assertEqual(executed, cells)
            self.assertEqual(skipped, [])

    def test_split_partial_counts(self) -> None:
        cells = _tier1_cells()
        self.assertGreater(len(cells), 2)
        done = len(cells) - 1
        executed, skipped = bench.split_completed_cells(cells, done)
        self.assertEqual(executed, cells[:done])
        self.assertEqual(len(skipped), 1)
        last = cells[-1]
        self.assertEqual(skipped, [f"{last['id']}:{last['variant']}"])

    def test_provenance_hashes_match_dashboard(self) -> None:
        cells = _tier1_cells()
        executed, _ = bench.split_completed_cells(cells, 3)
        claim = bench.build_bench_provenance(
            executed, oracle_mismatches=0, canary_passed=False)
        reference = dash.canonical_source_hashes()
        for key, sha in claim["canonical_source_sha256"].items():
            self.assertEqual(sha, reference[key])
        self.assertEqual(
            claim["provenance_mode"], bench.PROVENANCE_MODE_CANONICAL)

    def test_executed_cells_with_clean_oracle_claim_identity(self) -> None:
        cells = _tier1_cells()
        executed, _ = bench.split_completed_cells(cells, 2)
        claim = bench.build_bench_provenance(
            executed, oracle_mismatches=0, canary_passed=False)
        self.assertTrue(claim["canonical_source_sha256"])
        self.assertTrue(claim["stdout_byte_identical"])
        self.assertFalse(claim["seeded_canary_passed"])


class NegativeFailClosedTests(unittest.TestCase):
    """negative (-) leg: malformed inputs and corrupt evidence refuse."""

    def test_split_malformed_inputs_never_raise(self) -> None:
        for bad_cells in (None, 42, "not-a-list", b"not-a-list"):
            executed, skipped = bench.split_completed_cells(
                bad_cells, 2)  # type: ignore[arg-type]
            self.assertEqual((executed, skipped), ([], []))
        cells = _tier1_cells()
        for bad_count in (None, "two", -5):
            executed, skipped = bench.split_completed_cells(
                cells, bad_count)  # type: ignore[arg-type]
            self.assertEqual(executed, [])
            self.assertEqual(len(skipped), len(cells))
        # Non-dict entries are skipped, never crash the slug list.
        mixed = [cells[0], "junk", None, 42]
        executed, skipped = bench.split_completed_cells(mixed, 1)
        self.assertEqual(executed, [cells[0]])
        self.assertEqual(skipped, [])

    def test_mismatch_campaign_never_claims_identity(self) -> None:
        cells = _tier1_cells()
        executed, _ = bench.split_completed_cells(cells, 2)
        claim = bench.build_bench_provenance(
            executed, oracle_mismatches=2, canary_passed=True)
        self.assertTrue(claim["canonical_source_sha256"])
        self.assertFalse(claim["stdout_byte_identical"])

    def test_unknown_cells_carry_no_fabricated_hash(self) -> None:
        cells = [{"id": "definitely-not-a-bench-xyz",
                  "variant": "default"}]
        claim = bench.build_bench_provenance(
            cells, oracle_mismatches=0, canary_passed=False)
        self.assertEqual(claim["canonical_source_sha256"], {})
        self.assertFalse(claim["stdout_byte_identical"])

    def test_corrupt_reuse_payloads_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmp_path = Path(tmp)
            cases = {
                "empty.json": b"",
                "truncated.json": b'{"cells": [{"benchmark":',
                "wrong-shape.json": b'{"cells": {"not": "a list"}}',
                "binary.json": b"\xff\xfe\x00not-utf8{\x00",
            }
            for name, blob in cases.items():
                target = tmp_path / name
                target.write_bytes(blob)
                with self.assertRaises(
                    ValueError, msg=f"{name} must fail closed"
                ):
                    bench.load_reuse_native(target)
            missing = tmp_path / "does-not-exist.json"
            with self.assertRaises(ValueError):
                bench.load_reuse_native(missing)


if __name__ == "__main__":
    unittest.main()
