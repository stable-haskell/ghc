#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""One-shot execution-clearance package: deny-by-default + standing Goal 0020 limits."""
from __future__ import annotations

import hashlib
import json
import subprocess
import sys
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_one_shot_execution_clearance import (  # noqa: E402
    BOUND_INTEGRATION_COMMITS,
    DENIAL_003500Z_SHA256,
    NON_BINARY_STAGED_DIFF_SHA256,
    ONE_SHOT_EVIDENCE_ID,
    PARENT_V5_CONTRACT_SHA256,
    STANDING_GOAL_0020_CORES,
    STANDING_GOAL_0020_MAX_JOBS,
    STANDING_GOAL_0020_NO_OUTPUT_SECONDS,
    STANDING_GOAL_0020_WALL_SECONDS,
    STAGED_DIFF_SHA256_COMMAND,
    OneShotClearanceError,
    assert_attempt_caps_within_standing_envelope,
    assert_client_argv_standing_shape,
    assert_staged_diff_binding,
    compute_staged_diff_sha256,
    runner_supervisor_hashes,
    standing_goal_0020_limits,
    verify_denial_003500Z_provenance,
    verify_exact_bindings_record,
    verify_one_shot_execution_review,
    verify_parent_v5_contract_bytes,
)
from d9c_live_attribution_probe import _launch_argv_checks  # noqa: E402
from d9c_supervision_contract import (  # noqa: E402
    PARENT_V5_CONTRACT_SHA256 as CONTRACT_PARENT_V5,
    V5_PROBE_CONTRACT,
    V6_PROBE_CONTRACT,
    load_v5_probe_contract,
    load_v6_probe_contract,
)

EVIDENCE = (
    ROOT
    / "oracle/0001/evidence"
    / ONE_SHOT_EVIDENCE_ID
)
DENY_REVIEW = EVIDENCE / "execution-review-deny-by-default.json"
LIVE_REVIEW = EVIDENCE / "execution-review.json"
BINDING = EVIDENCE / "binding-record.json"
STANDING = EVIDENCE / "standing-goal-0020-limits.json"
EXACT_BINDINGS = EVIDENCE / "exact-bindings.json"
STAGING_HYGIENE = EVIDENCE / "staging-hygiene-record.json"
SLICE1_TEST = ROOT / "tests/provenance/test_d9c_p0_slice1_subprocess_deadlines.py"

CLIENT_ARGV = [
    "nix",
    "build",
    "--no-link",
    "--max-jobs",
    "1",
    "--cores",
    "4",
    "--offline",
    "--option",
    "substitute",
    "false",
    "--option",
    "sandbox",
    "true",
    "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv^out",
]


def _sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class OneShotDenyByDefaultTests(unittest.TestCase):
    def test_deny_fixture_and_live_review_start_denied(self) -> None:
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        live = json.loads(LIVE_REVIEW.read_text(encoding="utf-8"))
        contract_hash = _sha(EVIDENCE / "probe-contract.json")
        ok, detail = verify_one_shot_execution_review(
            deny, contract_hash=contract_hash, require_permitted=False
        )
        self.assertTrue(ok, detail)
        self.assertIs(deny["probe_execution_permitted"], False)
        self.assertIs(deny["live_probe_permitted"], False)
        self.assertIs(deny["clearance_granted"], False)
        self.assertIs(deny["launchable"], False)
        # Until adversarial clearance flips only execution-review.json, live must
        # still match deny defaults (no pre-authorization in the package).
        if not live.get("clearance_granted"):
            self.assertIs(live["probe_execution_permitted"], False)
            self.assertIs(live["live_probe_permitted"], False)
            self.assertIs(live["clearance_granted"], False)
            self.assertIs(live["launchable"], False)

    def test_deny_mode_rejects_clearance_or_launchable_true(self) -> None:
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        contract_hash = _sha(EVIDENCE / "probe-contract.json")
        for field in ("clearance_granted", "launchable"):
            bumped = dict(deny)
            bumped[field] = True
            ok, detail = verify_one_shot_execution_review(
                bumped, contract_hash=contract_hash, require_permitted=False
            )
            self.assertFalse(ok, field)
            self.assertIn(field, detail)

    def test_require_permitted_rejects_deny_defaults(self) -> None:
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        contract_hash = _sha(EVIDENCE / "probe-contract.json")
        ok, detail = verify_one_shot_execution_review(
            deny, contract_hash=contract_hash, require_permitted=True
        )
        self.assertFalse(ok)
        self.assertIn("probe_execution_permitted", detail)

    def test_exactly_one_attempt_scope(self) -> None:
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        self.assertIs(deny["one_attempt_only"], True)
        self.assertEqual(deny["attempt_budget"], 1)
        self.assertIs(deny["retry_permitted"], False)
        bumped = dict(deny)
        bumped["attempt_budget"] = 2
        ok, detail = verify_one_shot_execution_review(
            bumped,
            contract_hash=_sha(EVIDENCE / "probe-contract.json"),
            require_permitted=False,
        )
        self.assertFalse(ok)
        self.assertIn("attempt_budget", detail)

    def test_outcome_obligations_remain_open(self) -> None:
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        binding = json.loads(BINDING.read_text(encoding="utf-8"))
        self.assertEqual(deny["p0_03_status"], "open_outcome_based_until_capture")
        self.assertEqual(
            deny["d9c_impl_p1_06_status"], "open_outcome_based_until_capture"
        )
        self.assertIs(binding["claims_p0_03_fixed"], False)
        self.assertIs(binding["claims_d9c_impl_p1_06_closed"], False)
        closed = dict(deny)
        closed["p0_03_status"] = "fixed"
        ok, detail = verify_one_shot_execution_review(
            closed,
            contract_hash=_sha(EVIDENCE / "probe-contract.json"),
            require_permitted=False,
        )
        self.assertFalse(ok)
        self.assertIn("p0_03_status", detail)


class OneShotStandingLimitsTests(unittest.TestCase):
    def test_standing_constants_match_agents_rule_14(self) -> None:
        limits = standing_goal_0020_limits()
        self.assertEqual(limits.wall_seconds, 14400)
        self.assertEqual(limits.no_output_seconds, 3600)
        self.assertEqual(limits.max_jobs, 1)
        self.assertEqual(limits.cores, 4)
        self.assertIs(limits.offline, True)
        self.assertIs(limits.rebuild, False)
        self.assertIs(limits.one_attempt, True)
        self.assertEqual(STANDING_GOAL_0020_WALL_SECONDS, 14400)
        self.assertEqual(STANDING_GOAL_0020_NO_OUTPUT_SECONDS, 3600)
        self.assertEqual(STANDING_GOAL_0020_MAX_JOBS, 1)
        self.assertEqual(STANDING_GOAL_0020_CORES, 4)

    def test_standing_json_and_contract_bind_14400_3600(self) -> None:
        standing = json.loads(STANDING.read_text(encoding="utf-8"))
        contract = load_v6_probe_contract(V6_PROBE_CONTRACT)
        self.assertEqual(standing["wall_seconds"], 14400)
        self.assertEqual(standing["no_output_seconds"], 3600)
        self.assertEqual(contract["standing_goal_0020_limits"]["wall_seconds"], 14400)
        self.assertEqual(
            contract["standing_goal_0020_limits"]["no_output_seconds"], 3600
        )
        # Diagnostic attempt caps remain inside the standing envelope.
        self.assertEqual(contract["caps"]["wall_seconds"], 180)
        self.assertEqual(contract["caps"]["no_output_seconds"], 180)
        assert_attempt_caps_within_standing_envelope(
            wall_seconds=180, no_output_seconds=180
        )

    def test_attempt_caps_reject_above_standing_envelope(self) -> None:
        with self.assertRaises(OneShotClearanceError):
            assert_attempt_caps_within_standing_envelope(
                wall_seconds=14401, no_output_seconds=3600
            )
        with self.assertRaises(OneShotClearanceError):
            assert_attempt_caps_within_standing_envelope(
                wall_seconds=14400, no_output_seconds=3601
            )

    def test_client_argv_offline_max_jobs_cores_no_rebuild(self) -> None:
        assert_client_argv_standing_shape(CLIENT_ARGV)
        contract = load_v6_probe_contract(V6_PROBE_CONTRACT)
        _launch_argv_checks(contract, list(CLIENT_ARGV))
        bad_rebuild = list(CLIENT_ARGV) + ["--rebuild"]
        with self.assertRaises(OneShotClearanceError):
            assert_client_argv_standing_shape(bad_rebuild)
        with self.assertRaises(ValueError):
            _launch_argv_checks(contract, bad_rebuild)
        bad_jobs = list(CLIENT_ARGV)
        bad_jobs[bad_jobs.index("--max-jobs") + 1] = "2"
        with self.assertRaises(OneShotClearanceError):
            assert_client_argv_standing_shape(bad_jobs)
        offline_missing = [a for a in CLIENT_ARGV if a != "--offline"]
        with self.assertRaises(OneShotClearanceError):
            assert_client_argv_standing_shape(offline_missing)

        no_sandbox = [a for a in CLIENT_ARGV if a not in ("sandbox",) ]
        # Remove the three-token option properly
        no_sandbox = list(CLIENT_ARGV)
        idx = no_sandbox.index("--option")
        # find sandbox option triple
        for i in range(len(no_sandbox) - 2):
            if no_sandbox[i : i + 3] == ["--option", "sandbox", "true"]:
                del no_sandbox[i : i + 3]
                break
        with self.assertRaises(OneShotClearanceError):
            assert_client_argv_standing_shape(no_sandbox)
        with self.assertRaises(ValueError):
            _launch_argv_checks(contract, no_sandbox)


class OneShotBindingProvenanceTests(unittest.TestCase):
    def test_exact_v5_parent_bytes_and_003500Z_denial(self) -> None:
        self.assertEqual(verify_parent_v5_contract_bytes(), PARENT_V5_CONTRACT_SHA256)
        self.assertEqual(verify_denial_003500Z_provenance(), DENIAL_003500Z_SHA256)
        self.assertEqual(CONTRACT_PARENT_V5, PARENT_V5_CONTRACT_SHA256)
        # Immutable v5 still loads and keeps prior open statuses.
        v5 = load_v5_probe_contract(V5_PROBE_CONTRACT)
        self.assertEqual(
            v5["supervision_enforcement"]["p0_03_daemon_disappearance_status"], "open"
        )
        self.assertEqual(
            v5["supervision_enforcement"]["d9c_impl_p1_06_status"],
            "open_blocks_launch",
        )

    def test_bound_commits_and_runner_hashes(self) -> None:
        review = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        binding = json.loads(BINDING.read_text(encoding="utf-8"))
        for key, expected in BOUND_INTEGRATION_COMMITS.items():
            self.assertEqual(review["bound_integration_commits"][key], expected)
            self.assertEqual(binding["bound_integration_commits"][key], expected)
            tip = subprocess.check_output(
                ["git", "rev-parse", expected[:7]], text=True, cwd=ROOT
            ).strip()
            self.assertEqual(tip, expected)
        expected_runners = runner_supervisor_hashes()
        for name, digest in expected_runners.items():
            self.assertEqual(review["runner_supervisor_hashes"][name], digest)
            self.assertEqual(binding["runner_supervisor_hashes"][name], digest)

    def test_evidence_id_and_schema6_contract(self) -> None:
        self.assertEqual(ONE_SHOT_EVIDENCE_ID, EVIDENCE.name)
        contract = load_v6_probe_contract(V6_PROBE_CONTRACT)
        self.assertEqual(contract["schema_version"], 6)
        self.assertEqual(
            contract["execution_gate"]["required_execution_evidence_id"],
            ONE_SHOT_EVIDENCE_ID,
        )
        self.assertIs(
            contract["supervision_enforcement"]["execution_permitted"], False
        )
        self.assertIs(
            contract["supervision_enforcement"]["live_probe_permitted"], False
        )
        self.assertIs(contract["supervision_enforcement"]["one_attempt_scope"], True)
        self.assertEqual(contract["supervision_enforcement"]["attempt_budget"], 1)

    def test_operational_obligations_and_code_surfaces(self) -> None:
        review = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        ops = review["operational_obligations"]
        for key in (
            "process_group_cleanup",
            "preserve_incomplete_evidence",
            "restore_temporary_wiring",
            "post_run_gates",
        ):
            self.assertIs(ops[key], True)
        lease = (ROOT / "scripts/owned_process_group_lease.py").read_text(
            encoding="utf-8"
        )
        self.assertIn("OwnedProcessGroupLease", lease)
        self.assertIn("_run_finalize_stages", lease)
        preserve = (ROOT / "scripts/d9c_check_preservation.py").read_text(
            encoding="utf-8"
        )
        self.assertIn("keep-failed", preserve.lower())
        agents = (ROOT / "AGENTS.md").read_text(encoding="utf-8")
        self.assertIn("restored temporary wiring", agents)
        self.assertIn("3600-second combined-output no-output cap", agents)
        self.assertIn("14400-second wall cap", agents)
        self.assertIn("no `--rebuild`", agents)

    def test_authorized_marker_only_after_clearance(self) -> None:
        live = json.loads(LIVE_REVIEW.read_text(encoding="utf-8"))
        if live.get("clearance_granted") is True:
            self.assertTrue((EVIDENCE / "AUTHORIZED").is_file())
            self.assertEqual((EVIDENCE / "AUTHORIZED").read_bytes(), b"")
            self.assertTrue((EVIDENCE / "authorized.json").is_file())
            self.assertEqual(
                (EVIDENCE / "authorized.json").read_text(encoding="utf-8"), "{}\n"
            )
            self.assertIs(live["probe_execution_permitted"], True)
            self.assertIs(live["live_probe_permitted"], True)
            self.assertEqual(live["attempt_budget"], 1)
            self.assertEqual(
                live.get("staged_diff_sha256_command"), STAGED_DIFF_SHA256_COMMAND
            )
            self.assertNotEqual(
                live.get("reviewed_staged_diff_sha256"),
                NON_BINARY_STAGED_DIFF_SHA256,
            )
        else:
            self.assertFalse((EVIDENCE / "AUTHORIZED").exists())
            self.assertFalse((EVIDENCE / "authorized.json").exists())
            self.assertIs(live["probe_execution_permitted"], False)
            self.assertIs(live["live_probe_permitted"], False)

    def test_staged_diff_binding_requires_binary_command(self) -> None:
        self.assertEqual(STAGED_DIFF_SHA256_COMMAND, "git diff --cached --binary")
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        live = json.loads(LIVE_REVIEW.read_text(encoding="utf-8"))
        binding = json.loads(BINDING.read_text(encoding="utf-8"))
        hygiene = json.loads(STAGING_HYGIENE.read_text(encoding="utf-8"))
        exact = json.loads(EXACT_BINDINGS.read_text(encoding="utf-8"))
        for row in (deny, live, binding, hygiene, exact):
            cmd = row.get("staged_diff_sha256_command") or row.get(
                "staged_diff_binding_command"
            )
            self.assertEqual(cmd, STAGED_DIFF_SHA256_COMMAND)
        self.assertEqual(
            exact["non_binary_staged_diff_sha256_invalidated"],
            NON_BINARY_STAGED_DIFF_SHA256,
        )
        self.assertEqual(
            binding["non_binary_staged_diff_sha256_invalidated"],
            NON_BINARY_STAGED_DIFF_SHA256,
        )
        with self.assertRaises(OneShotClearanceError):
            assert_staged_diff_binding(
                digest=NON_BINARY_STAGED_DIFF_SHA256,
                command=STAGED_DIFF_SHA256_COMMAND,
            )
        with self.assertRaises(OneShotClearanceError):
            assert_staged_diff_binding(
                digest="a" * 64,
                command="git diff --cached",
            )
        # Plain cached without --binary must not be accepted as the command.
        bad = dict(deny)
        bad["staged_diff_sha256_command"] = "git diff --cached"
        ok, detail = verify_one_shot_execution_review(
            bad,
            contract_hash=_sha(EVIDENCE / "probe-contract.json"),
            require_permitted=False,
        )
        self.assertFalse(ok)
        self.assertIn("staged_diff_sha256_command", detail)

    def test_exact_bindings_are_external_only_no_self_embedded_digest(self) -> None:
        exact = json.loads(EXACT_BINDINGS.read_text(encoding="utf-8"))
        self.assertNotIn("reviewed_staged_diff_sha256", exact)
        self.assertEqual(exact.get("authoritative_staged_diff_sha256_location"), "external_only")
        ok, detail = verify_exact_bindings_record(exact, require_digest=False)
        self.assertTrue(ok, detail)
        self.assertEqual(
            exact["staged_diff_sha256_command"],
            " ".join(["git", "diff", "--cached", "--binary"]),
        )
        # External binding may carry the digest; in-tree must not.
        external = dict(exact)
        external["reviewed_staged_diff_sha256"] = "a" * 64
        external["authoritative_staged_diff_sha256_location"] = "external_only"
        ok2, detail2 = verify_exact_bindings_record(external, require_digest=True)
        self.assertTrue(ok2, detail2)
        _ = compute_staged_diff_sha256  # import surface for production helper

    def test_prior_non_binary_clearance_records_are_invalidated(self) -> None:
        exact = json.loads(EXACT_BINDINGS.read_text(encoding="utf-8"))
        binding = json.loads(BINDING.read_text(encoding="utf-8"))
        self.assertEqual(
            exact["non_binary_staged_diff_sha256_invalidated"],
            NON_BINARY_STAGED_DIFF_SHA256,
        )
        self.assertEqual(
            binding["non_binary_staged_diff_sha256_invalidated"],
            NON_BINARY_STAGED_DIFF_SHA256,
        )
        # Superseded 130000Z package retains append-only invalidation records.
        legacy = (
            ROOT
            / "oracle/0001/evidence"
            / "2026-08-28T130000Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
        )
        invalidated = list(legacy.glob("invalidated-*-non-binary-sha.json"))
        self.assertGreaterEqual(len(invalidated), 1)
        self.assertFalse((legacy / "AUTHORIZED").exists())
        # 150000Z sequencing-defect invalidation (if present).
        seq = list(EVIDENCE.glob("invalidated-*-sequencing-defect.json"))
        live = json.loads(LIVE_REVIEW.read_text(encoding="utf-8"))
        if live.get("clearance_granted") is not True:
            self.assertFalse((EVIDENCE / "AUTHORIZED").exists())
            self.assertFalse((EVIDENCE / "authorized.json").exists())
            if seq:
                self.assertGreaterEqual(len(seq), 1)
        # Production helper must invoke --binary, never plain cached.
        src = (ROOT / "scripts/d9c_one_shot_execution_clearance.py").read_text(
            encoding="utf-8"
        )
        self.assertIn('["git", "diff", "--cached", "--binary"]', src)
        self.assertIn('STAGED_DIFF_SHA256_COMMAND = "git diff --cached --binary"', src)

    def test_slice1_byte_for_byte_unchanged(self) -> None:
        digest = subprocess.check_output(
            ["git", "hash-object", str(SLICE1_TEST)], text=True
        ).strip()
        self.assertEqual(digest, "e2822142166eadb3dc463c7b07ab216f9b36f0b9")

    def test_darwin_ps_remediation_pins_committed_sampler_and_invalidation(self) -> None:
        """Clearance fingerprints must bind the committed sampler, not a mid-edit hash."""
        sampler = ROOT / "scripts/nix_tree_attribution.py"
        expected = _sha(sampler)
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        live = json.loads(LIVE_REVIEW.read_text(encoding="utf-8"))
        binding = json.loads(BINDING.read_text(encoding="utf-8"))
        for row in (deny, live, binding):
            rem = row["darwin_ps_identity_remediation"]
            self.assertEqual(rem["nix_tree_attribution_sha256"], expected)
            self.assertIs(rem["topology_full_canonical_path_equality_required"], True)
            self.assertIs(rem["same_second_observability_limit_documented"], True)
            self.assertIs(rem["basename_only_daemon_fail_closed_documented"], True)
            self.assertIs(rem["slice1_five_command_budget_preserved"], True)
        green = json.loads((EVIDENCE / "green-test-summary.json").read_text(encoding="utf-8"))
        self.assertEqual(
            green["invalidation_record"],
            "invalidated-gate-slice1-protected-surface-2026-08-28T1320Z.json",
        )
        self.assertTrue(
            (EVIDENCE / green["invalidation_record"]).is_file(),
            green["invalidation_record"],
        )
        flake = green["preflight_flake_invalidation_record"]
        self.assertEqual(
            flake,
            "invalidated-gate-preflight-launchbinding-flake-2026-08-28T135600Z.json",
        )
        flake_row = json.loads((EVIDENCE / flake).read_text(encoding="utf-8"))
        self.assertEqual(flake_row["status"], "invalidated_not_green")
        self.assertIs(flake_row["does_not_claim_green"], True)
        self.assertIs(flake_row["later_green_does_not_overwrite_this_record"], True)
        self.assertEqual(
            flake_row["error_class"],
            "d9c_subprocess_budget.LaunchBindingError",
        )
        log_path = EVIDENCE / flake_row["make_check_log"]
        self.assertTrue(log_path.is_file(), flake_row["make_check_log"])
        self.assertEqual(_sha(log_path), flake_row["make_check_log_sha256"])
        self.assertIn(b"LaunchBindingError", log_path.read_bytes())

    def test_serial_check7_ready7_and_slice1_bound_in_package(self) -> None:
        serial = json.loads(
            (EVIDENCE / "serial-check7-ready7-binding.json").read_text(encoding="utf-8")
        )
        check = EVIDENCE / serial["make_check7"]["path"]
        ready = EVIDENCE / serial["make_ready7"]["path"]
        self.assertTrue(check.is_file())
        self.assertTrue(ready.is_file())
        self.assertEqual(_sha(check), serial["make_check7"]["sha256"])
        self.assertEqual(_sha(ready), serial["make_ready7"]["sha256"])
        self.assertEqual(serial["make_check7"]["final_marker_count"], 1)
        self.assertEqual(serial["make_ready7"]["final_marker_count"], 1)
        self.assertEqual(
            sum(1 for ln in check.read_text(errors="replace").splitlines() if ln.startswith("CHECK:")),
            1,
        )
        self.assertEqual(
            sum(1 for ln in ready.read_text(errors="replace").splitlines() if ln.startswith("READY:")),
            1,
        )
        self.assertEqual(
            sum(
                1
                for ln in check.read_text(errors="replace").splitlines()
                if ln.startswith("CHECK_EXIT:")
            ),
            1,
        )
        self.assertEqual(
            sum(
                1
                for ln in ready.read_text(errors="replace").splitlines()
                if ln.startswith("READY_EXIT:")
            ),
            1,
        )
        self.assertEqual(serial["make_check7"]["numeric_exit_line"], "CHECK_EXIT:0")
        self.assertEqual(serial["make_ready7"]["numeric_exit_line"], "READY_EXIT:0")
        self.assertRegex(
            serial["make_check7"]["terminal_marker_text"],
            r"^TERMINAL_MARKER check_exit=0 ",
        )
        self.assertRegex(
            serial["make_ready7"]["terminal_marker_text"],
            r"^TERMINAL_MARKER ready_exit=0 ",
        )
        self.assertNotIn("CHECK_EXIT", serial["make_check7"]["terminal_marker_text"].split("=", 1)[1])
        self.assertNotIn("READY_EXIT", serial["make_ready7"]["terminal_marker_text"].split("=", 1)[1])
        # Malformed literal-EXIT sidecars remain invalidated, never rebound as green.
        for inv in (
            serial["invalidated_harness_marker_check"],
            serial["invalidated_harness_marker_ready"],
        ):
            row = json.loads((EVIDENCE / inv).read_text(encoding="utf-8"))
            self.assertIs(row["usable_as_gate"], False)
            self.assertTrue(
                "CHECK_EXIT" in row["terminal_marker_text"]
                or "READY_EXIT" in row["terminal_marker_text"]
            )
        slice1 = json.loads(
            (EVIDENCE / "protected-slice1-binding.json").read_text(encoding="utf-8")
        )
        self.assertEqual(slice1["git_hash_object"], "e2822142166eadb3dc463c7b07ab216f9b36f0b9")
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        self.assertEqual(deny["serial_check7_sha256"], serial["make_check7"]["sha256"])
        self.assertEqual(deny["serial_ready7_sha256"], serial["make_ready7"]["sha256"])
        self.assertEqual(
            deny["protected_slice1_git_hash_object"],
            "e2822142166eadb3dc463c7b07ab216f9b36f0b9",
        )
        self.assertIs(deny.get("launchable"), False)
        self.assertIs(deny.get("clearance_granted"), False)
        self.assertNotEqual(EVIDENCE.name, "2026-08-28T151000Z-0020-rev47-d9c-one-shot-execution-clearance-v5")
        self.assertNotEqual(EVIDENCE.name, "2026-08-28T170000Z-0020-rev47-d9c-one-shot-execution-clearance-v5")
        self.assertNotEqual(EVIDENCE.name, "2026-08-28T180000Z-0020-rev47-d9c-one-shot-execution-clearance-v5")
        self.assertNotEqual(
            EVIDENCE.name,
            "2026-08-28T171500Z-0020-rev47-d9c-one-shot-execution-clearance-v5",
        )
        self.assertNotEqual(
            EVIDENCE.name,
            "2026-08-29T083000Z-0020-rev47-d9c-one-shot-execution-clearance-v5",
        )
        self.assertNotEqual(
            EVIDENCE.name,
            "2026-08-29T093500Z-0020-rev47-d9c-one-shot-execution-clearance-v5",
        )
        self.assertNotEqual(
            EVIDENCE.name,
            "2026-08-29T014500Z-0020-rev47-d9c-one-shot-execution-clearance-v5",
        )
        self.assertNotEqual(
            EVIDENCE.name,
            "2026-08-29T023500Z-0020-rev47-d9c-one-shot-execution-clearance-v5",
        )
        live = json.loads(LIVE_REVIEW.read_text(encoding="utf-8"))
        if live.get("clearance_granted") is True:
            self.assertTrue((EVIDENCE / "AUTHORIZED").is_file())
            self.assertEqual((EVIDENCE / "AUTHORIZED").read_bytes(), b"")
        else:
            self.assertFalse((EVIDENCE / "AUTHORIZED").exists())

    def test_resource_envelope_and_budget_bound(self) -> None:
        env = json.loads(
            (EVIDENCE / "resource-envelope-binding.json").read_text(encoding="utf-8")
        )
        budgets = ROOT / "docs/operations/RESOURCE-BUDGETS.md"
        self.assertEqual(env["resource_budgets_sha256"], _sha(budgets))
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        self.assertEqual(deny["resource_budgets_sha256"], _sha(budgets))
        self.assertEqual(
            deny["d9c_subprocess_budget_sha256"],
            _sha(ROOT / "scripts/d9c_subprocess_budget.py"),
        )

    def test_committed_code_surface_head_matches_embedded_hashes(self) -> None:
        surface = json.loads(
            (EVIDENCE / "committed-code-surface-binding.json").read_text(encoding="utf-8")
        )
        self.assertEqual(
            surface["accepted_baseline_head"],
            "78e2aeefb788df644ddce993a290dc856ab90aa1",
        )
        head = surface["head_commit"]
        tip = subprocess.check_output(
            ["git", "rev-parse", head], text=True, cwd=ROOT
        ).strip()
        self.assertEqual(tip, head)
        remediated = set(surface.get("remediated_paths_after_head") or [])
        # Working tree must match the bound surface (no mid-edit drift).
        expected = runner_supervisor_hashes()
        for name, digest in expected.items():
            self.assertEqual(surface["runner_supervisor_hashes"][name], digest, name)
        self.assertEqual(
            surface["d9c_one_shot_execution_clearance_sha256"],
            _sha(ROOT / "scripts/d9c_one_shot_execution_clearance.py"),
        )
        # Named head_commit tree must reproduce every non-remediated path hash.
        for name, digest in surface["runner_supervisor_hashes"].items():
            rel = f"scripts/{name}"
            if rel in remediated:
                continue
            blob = subprocess.check_output(
                ["git", "show", f"{head}:{rel}"], cwd=ROOT
            )
            self.assertEqual(hashlib.sha256(blob).hexdigest(), digest, rel)
        oneshot_rel = "scripts/d9c_one_shot_execution_clearance.py"
        if oneshot_rel not in remediated:
            blob = subprocess.check_output(
                ["git", "show", f"{head}:{oneshot_rel}"], cwd=ROOT
            )
            self.assertEqual(
                hashlib.sha256(blob).hexdigest(),
                surface["d9c_one_shot_execution_clearance_sha256"],
            )


class OneShotAppendOnlyUpgradePathTests(unittest.TestCase):
    """Active binding tracks disk runners; superseded 171500Z stays frozen."""

    CONSUMED_171500Z = (
        ROOT
        / "oracle/0001/evidence"
        / "2026-08-28T171500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
    )
    PRE_REMEDIATION_PROBE = (
        "533162d72443edf54c9ae1636d2c2b580c828a8183a36d2b1efe8a61c147c311"
    )
    CAPTURE_RESULT_SHA256 = (
        "f484f04e9833d1ef7dd1d2771f3dc2cf3d4ecfd5d25b840fb33197d639c8d8be"
    )

    def test_superseded_171500Z_runner_hashes_immutable_while_active_tracks_disk(
        self,
    ) -> None:
        consumed_deny = json.loads(
            (self.CONSUMED_171500Z / "execution-review-deny-by-default.json").read_text(
                encoding="utf-8"
            )
        )
        active_deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        disk = runner_supervisor_hashes()
        self.assertEqual(
            consumed_deny["runner_supervisor_hashes"]["d9c_live_attribution_probe.py"],
            self.PRE_REMEDIATION_PROBE,
        )
        self.assertEqual(
            active_deny["runner_supervisor_hashes"]["d9c_live_attribution_probe.py"],
            disk["d9c_live_attribution_probe.py"],
        )
        self.assertNotEqual(
            consumed_deny["runner_supervisor_hashes"]["d9c_live_attribution_probe.py"],
            active_deny["runner_supervisor_hashes"]["d9c_live_attribution_probe.py"],
        )
        self.assertEqual(active_deny["evidence_id"], ONE_SHOT_EVIDENCE_ID)
        self.assertNotEqual(active_deny["evidence_id"], consumed_deny["evidence_id"])
        self.assertIs(active_deny["live_probe_permitted"], False)
        self.assertIs(active_deny["clearance_granted"], False)
        live = json.loads(LIVE_REVIEW.read_text(encoding="utf-8"))
        if live.get("clearance_granted") is True:
            self.assertTrue((EVIDENCE / "AUTHORIZED").is_file())
            self.assertEqual((EVIDENCE / "AUTHORIZED").read_bytes(), b"")
        else:
            self.assertFalse((EVIDENCE / "AUTHORIZED").exists())
        self.assertFalse((self.CONSUMED_171500Z / "AUTHORIZED").exists())

    def test_171500Z_capture_bytes_untouched_by_active_binding_upgrade(self) -> None:
        raw = (self.CONSUMED_171500Z / "attribution-probe-result.json").read_bytes()
        self.assertEqual(hashlib.sha256(raw).hexdigest(), self.CAPTURE_RESULT_SHA256)
        row = json.loads(raw.decode("utf-8"))
        self.assertEqual(row["classification_reason"], "first_poll_unavailable_race")
        self.assertEqual(row["outcome"], "probe-unavailable")

    def test_stale_active_package_with_pre_remediation_probe_hash_is_refused(
        self,
    ) -> None:
        """Seam: verify_one_shot_execution_review rejects disk≠package probe hash."""
        deny = json.loads(DENY_REVIEW.read_text(encoding="utf-8"))
        stale = dict(deny)
        runners = dict(deny["runner_supervisor_hashes"])
        runners["d9c_live_attribution_probe.py"] = self.PRE_REMEDIATION_PROBE
        stale["runner_supervisor_hashes"] = runners
        ok, detail = verify_one_shot_execution_review(
            stale,
            contract_hash=_sha(EVIDENCE / "probe-contract.json"),
            require_permitted=False,
        )
        self.assertFalse(ok)
        self.assertIn("runner hash mismatch for d9c_live_attribution_probe.py", detail)


if __name__ == "__main__":
    unittest.main()
