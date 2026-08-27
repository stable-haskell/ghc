#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Execution-clearance evidence integrity for 003500Z live probe directory."""
from __future__ import annotations

import hashlib
import json
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_subprocess_budget import PreflightDeadline  # noqa: E402
from d9c_live_attribution_probe import (  # noqa: E402
    FROZEN_PROBE_CONTRACT_EVIDENCE,
    load_probe_contract,
    verify_execution_review,
)

EXECUTION_EVIDENCE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T003500Z-0020-rev47-d9c-live-attribution-probe-execution"
)
FROZEN_V2_CONTRACT_PATH = FROZEN_PROBE_CONTRACT_EVIDENCE / "probe-contract.json"
FROZEN_EXECUTION_EVIDENCE_ID = (
    "2026-08-27T003500Z-0020-rev47-d9c-live-attribution-probe-execution"
)
CONTRACT_HASH = "69ec5809e433a18e596506caaeeefa5a9c8b6204b175c5890c114a3ecced04d7"
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
INTEGRATION_COMMIT = "27d4a3be019f4ce16afeada7e56916a15bf1fd72"
SEMANTIC_ARTIFACTS = frozenset(
    {
        "README.md",
        "contract-binding-record.json",
        "proposed-execution-review.json",
        "execution-clearance-adversarial-review.json",
        "execution-clearance-findings.json",
    }
)


class D9cExecutionClearanceEvidenceTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()
        self.frozen_contract = json.loads(
            FROZEN_V2_CONTRACT_PATH.read_text(encoding="utf-8")
        )
        self.binding = json.loads(
            (EXECUTION_EVIDENCE / "contract-binding-record.json").read_text(encoding="utf-8")
        )
        self.proposed = json.loads(
            (EXECUTION_EVIDENCE / "proposed-execution-review.json").read_text(encoding="utf-8")
        )
        self.review = json.loads(
            (
                EXECUTION_EVIDENCE / "execution-clearance-adversarial-review.json"
            ).read_text(encoding="utf-8")
        )
        self.findings = json.loads(
            (EXECUTION_EVIDENCE / "execution-clearance-findings.json").read_text(encoding="utf-8")
        )

    def test_frozen_v2_contract_path_hash_matches_denial_record(self) -> None:
        frozen_path = FROZEN_PROBE_CONTRACT_EVIDENCE / "probe-contract.json"
        digest = hashlib.sha256(frozen_path.read_bytes()).hexdigest()
        self.assertEqual(digest, CONTRACT_HASH)
        frozen = json.loads(frozen_path.read_text(encoding="utf-8"))
        self.assertEqual(frozen["schema_version"], 2)

    def test_contract_binding_record_matches_frozen_denial_record_hash(self) -> None:
        # 003500Z immutable denial record; contract hash is historical at denial integration.
        self.assertEqual(self.binding["contract_sha256"], CONTRACT_HASH)
        self.assertEqual(
            self.binding["binding_integration_commit"],
            INTEGRATION_COMMIT,
        )

    def test_proposed_execution_review_structural_fields_present(self) -> None:
        gate = self.frozen_contract["execution_gate"]
        self.assertEqual(self.proposed["evidence_id"], FROZEN_EXECUTION_EVIDENCE_ID)
        self.assertEqual(
            self.proposed["evidence_id"],
            gate["required_execution_evidence_id"],
        )
        self.assertEqual(self.proposed["contract_hash"], CONTRACT_HASH)
        self.assertEqual(self.proposed["pinned_drv_token"], PINNED_TOKEN)
        self.assertEqual(
            self.proposed["baseline_commit"],
            gate["implementation_baseline_commit"],
        )
        self.assertEqual(
            self.proposed["implementation_commit"],
            gate["integrated_implementation_commit"],
        )
        self.assertEqual(
            self.proposed["preflight_implementation_commit"],
            gate["integrated_preflight_implementation_commit"],
        )
        self.assertEqual(
            self.proposed["binding_integration_commit"],
            INTEGRATION_COMMIT,
        )
        self.assertFalse(self.proposed["probe_execution_permitted"])
        self.assertFalse(self.proposed["clearance_granted"])
        self.assertFalse(self.proposed["installed_as_execution_review"])
        for flag in (
            "rev47_build_permitted",
            "wire20_permitted",
            "retry_permitted",
            "push_permitted",
        ):
            self.assertIs(self.proposed[flag], False)

    def test_proposed_execution_review_fails_verify_while_permission_false(self) -> None:
        ok, detail = verify_execution_review(
            self.proposed,
            self.frozen_contract,
            drv_token=PINNED_TOKEN,
            contract_path=FROZEN_V2_CONTRACT_PATH,
            preflight_deadline=PreflightDeadline(deadline_monotonic=1e12),
        )
        self.assertFalse(ok)
        self.assertIn("probe_execution_permitted", detail)

    def test_execution_clearance_evidence_has_no_permission_markers(self) -> None:
        self.assertFalse((EXECUTION_EVIDENCE / "AUTHORIZED").exists())
        self.assertFalse((EXECUTION_EVIDENCE / "authorized.json").exists())
        self.assertFalse((EXECUTION_EVIDENCE / "execution-review.json").exists())

    def test_execution_clearance_adversarial_review_denies_clearance(self) -> None:
        self.assertFalse(self.review["probe_execution_permitted"])
        self.assertFalse(self.review["live_probe_permitted"])
        self.assertFalse(self.review["permission_markers_permitted"])
        self.assertFalse(self.review["commit_permitted"])
        self.assertFalse(self.review["staged_evidence_integration_as_is"])
        self.assertFalse(self.review["operator_execution_review_installed"])
        self.assertEqual(self.review["findings"]["p0"], 3)
        self.assertEqual(self.review["findings"]["p1"], 9)
        self.assertEqual(self.review["findings"]["p2"], 2)
        self.assertTrue(self.review["proposal_status"]["fully_bound_claim_withdrawn"])
        self.assertFalse(self.review["proposal_status"]["clearance_granted"])
        corrections = self.review["corrections_review"]
        self.assertFalse(corrections["denial_record_integration_permitted_now"])
        self.assertTrue(corrections["denial_record_integration_permitted_after_corrections"])
        self.assertFalse(corrections["live_probe_permitted"])
        self.assertFalse(corrections["execution_review_install_permitted"])
        immutable = self.review["immutable_denial_record"]
        self.assertTrue(immutable["frozen"])
        self.assertTrue(immutable["will_not_receive_execution_review"])
        self.assertTrue(immutable["will_not_receive_live_artifacts"])

    def test_execution_clearance_findings_record_operator_blockers(self) -> None:
        self.assertEqual(self.findings["head_commit"], INTEGRATION_COMMIT)
        self.assertEqual(self.findings["contract_sha256_verified"], CONTRACT_HASH)
        self.assertEqual(len(self.findings["p0"]), 3)
        self.assertEqual(len(self.findings["p1"]), 9)
        self.assertEqual(len(self.findings["p2"]), 2)
        p0_ids = {item["id"] for item in self.findings["p0"]}
        self.assertEqual(p0_ids, {"P0-01", "P0-02", "P0-03"})
        for item in self.findings["p0"]:
            self.assertIn("sources", item)
            self.assertGreaterEqual(len(item["sources"]), 1)
        p2_01 = next(item for item in self.findings["p2"] if item["id"] == "P2-01")
        self.assertIn("rmdir()", p2_01["detail"])
        self.assertNotIn("rename", p2_01["detail"].lower())

    def test_local_sha256sums_and_artifact_hashes_verify(self) -> None:
        artifact_hashes = json.loads(
            (EXECUTION_EVIDENCE / "artifact-hashes.json").read_text(encoding="utf-8")
        )
        files = artifact_hashes["files"]
        self.assertEqual(frozenset(files), SEMANTIC_ARTIFACTS)
        self.assertEqual(len(files), 5)
        for name, expected in files.items():
            digest = hashlib.sha256((EXECUTION_EVIDENCE / name).read_bytes()).hexdigest()
            self.assertEqual(digest, expected, name)
        sums = (EXECUTION_EVIDENCE / "SHA256SUMS").read_text(encoding="utf-8").splitlines()
        sum_names = [line.split("  ", 1)[1] for line in sums]
        self.assertEqual(len(sum_names), 6)
        self.assertEqual(len(sum_names), len(set(sum_names)))
        self.assertEqual(
            frozenset(sum_names),
            SEMANTIC_ARTIFACTS | {"artifact-hashes.json"},
        )
        for line in sums:
            digest, name = line.split("  ", 1)
            self.assertEqual(
                hashlib.sha256((EXECUTION_EVIDENCE / name).read_bytes()).hexdigest(),
                digest,
                name,
            )


if __name__ == "__main__":
    unittest.main()
