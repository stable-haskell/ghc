#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Failing-first D9c supervision contract characterization (design slice; no live proof)."""
from __future__ import annotations

import json
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from agent_supervisor import _descendant_count  # noqa: E402
from d9c_check_preservation import (  # noqa: E402
    PreLaunchPreservationError,
    copy_allowlisted_paths,
    format_sha256_manifest,
    parse_sha256_manifest,
    preserve_pre_launch_first_pass,
    sha256_file,
    verify_sha256_manifest,
)
from d9c_supervision_contract import (  # noqa: E402
    D9C_PROCESS_CAP_METRIC,
    GOAL_0020_NO_OUTPUT_SECONDS,
    KEEP_FAILED_FIXTURE,
    LAUNCH_CONTRACT_SCHEMA,
    PRE_LAUNCH_MANIFEST_NAME,
    d9c_caps_from_schema,
    run_supervised_d9c_check,
    validate_d9c_supervision_caps,
)
from nix_tree_attribution import (  # noqa: E402
    AttributionState,
    CancelPlan,
    observe_nix_build_tree,
    parse_ps_rows,
    plan_owned_client_cancel,
)

D9C_SCHEMA = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T054000Z-0020-rev47-d9c-instrumented-same-drv-check-design-adversarial-review/"
    "fixtures/launch-contract-schema.json"
)

DRV_TOKEN = "c6x86xrqcx6f5sdcdcwyzcmk8phsy82i"


def _darwin_realistic_ps_ok() -> list:
    """Darwin: nix-daemon externally parented; builders under daemon, not under client."""
    lines = [
        "PID PPID PGID COMM ARGS",
        f"5000 4999 5000 nix-build nix-build --check /nix/store/{DRV_TOKEN}-ghc-jvm-native-oracle-9.14.drv",
        f"5100 1 5100 nix-daemon nix-daemon --build-users-group nixbld builder {DRV_TOKEN}",
        "5101 5100 5100 bash bash -e /nix/store/…-builder.sh",
        "5102 5101 5100 clang clang -c /private/tmp/nix-build-…/source.c",
    ]
    return parse_ps_rows(lines)


def _darwin_realistic_ps_ambiguous() -> list:
    lines = [
        "PID PPID PGID COMM ARGS",
        f"5000 4999 5000 nix-build nix-build --check /nix/store/{DRV_TOKEN}-ghc-jvm-native-oracle-9.14.drv",
        f"5100 1 5100 nix-daemon nix-daemon builder {DRV_TOKEN}",
        "5101 5100 5100 bash bash -e builder.sh",
        f"5999 1 5999 nix-daemon nix-daemon stale decoy {DRV_TOKEN}",
    ]
    return parse_ps_rows(lines)


def _darwin_unrealistic_daemon_as_client_child() -> list:
    """Anti-pattern: daemon must not be modeled as PPID child of nix-build."""
    lines = [
        "PID PPID PGID COMM ARGS",
        f"5000 4999 5000 nix-build nix-build --check /nix/store/{DRV_TOKEN}-ghc-jvm-native-oracle-9.14.drv",
        f"5100 5000 5100 nix-daemon nix-daemon builder {DRV_TOKEN}",
    ]
    return parse_ps_rows(lines)


class D9cContractCapsTests(unittest.TestCase):
    def test_goal_0020_no_output_hard_cap_is_1200(self) -> None:
        self.assertEqual(GOAL_0020_NO_OUTPUT_SECONDS, 1200)

    def test_launch_contract_schema_caps_match_goal_0020(self) -> None:
        caps = d9c_caps_from_schema(json.loads(D9C_SCHEMA.read_text(encoding="utf-8")))
        self.assertEqual(caps.no_output_seconds, 1200)
        self.assertEqual(caps.wall_seconds, 14400)

    def test_validate_rejects_no_output_above_1200(self) -> None:
        with self.assertRaises(Exception):
            validate_d9c_supervision_caps(no_output_seconds=1201, wall_seconds=14400)

    def test_validator_rejects_3600_no_output_for_d9c(self) -> None:
        validate_d9c_supervision_caps(no_output_seconds=1200, wall_seconds=14400)
        with self.assertRaises(Exception):
            validate_d9c_supervision_caps(no_output_seconds=3600, wall_seconds=14400)


class D9cCompleteTreeAttributionTests(unittest.TestCase):
    def test_baseline_descendant_count_misses_externally_parented_daemon(self) -> None:
        rows = _darwin_realistic_ps_ok()
        with mock.patch(
            "agent_supervisor.subprocess.check_output",
            return_value="5000\n",
        ):
            pgid_only = _descendant_count(5000)
        self.assertEqual(pgid_only, 1)
        obs = observe_nix_build_tree(5000, rows, drv_token=DRV_TOKEN)
        self.assertEqual(obs.worst_state, AttributionState.OK)
        self.assertGreater(obs.peak_nproc_complete_tree, pgid_only)
        self.assertEqual(obs.associated_daemon_pid, 5100)
        self.assertIn(5102, obs.complete_tree_pids)

    def test_observe_associates_externally_parented_daemon_via_drv_token(self) -> None:
        rows = _darwin_realistic_ps_ok()
        obs = observe_nix_build_tree(5000, rows, drv_token=DRV_TOKEN)
        self.assertEqual(obs.worst_state, AttributionState.OK)
        self.assertEqual(obs.peak_nproc_client_pgid, 1)
        self.assertEqual(obs.peak_nproc_complete_tree, 4)
        self.assertFalse(obs.decoy_detected)
        daemon = next(r for r in rows if r.pid == 5100)
        self.assertEqual(daemon.ppid, 1)

    def test_observe_refuses_unrealistic_daemon_as_client_child(self) -> None:
        rows = _darwin_unrealistic_daemon_as_client_child()
        obs = observe_nix_build_tree(5000, rows, drv_token=DRV_TOKEN)
        self.assertEqual(obs.worst_state, AttributionState.REFUSED)
        self.assertIn("PPID child", obs.note or "")

    def test_observe_refused_on_ambiguous_token_daemon_candidates(self) -> None:
        rows = _darwin_realistic_ps_ambiguous()
        obs = observe_nix_build_tree(5000, rows, drv_token=DRV_TOKEN)
        self.assertEqual(obs.worst_state, AttributionState.REFUSED)
        self.assertTrue(obs.same_drv_ambiguity)
        self.assertTrue(obs.decoy_detected)

    def test_cancel_plan_never_signals_external_daemon_or_builders(self) -> None:
        rows = _darwin_realistic_ps_ok()
        plan = plan_owned_client_cancel(5000, rows, drv_token=DRV_TOKEN)
        self.assertIsInstance(plan, CancelPlan)
        self.assertEqual(plan.signal_pids, frozenset({5000}))
        self.assertTrue(plan.external_pids)
        self.assertFalse(plan.signal_pids & plan.external_pids)
        self.assertIn(5100, plan.external_pids)
        self.assertIn(5102, plan.external_pids)

    def test_observe_fail_closed_on_empty_ps(self) -> None:
        obs = observe_nix_build_tree(5000, [], drv_token=DRV_TOKEN)
        self.assertEqual(obs.worst_state, AttributionState.UNAVAILABLE)

    def test_run_supervised_d9c_uses_complete_tree_for_process_cap(self) -> None:
        self.assertEqual(D9C_PROCESS_CAP_METRIC, "complete_tree")

    def test_run_supervised_d9c_check_wires_complete_tree_process_cap(self) -> None:
        with mock.patch("agent_supervisor.run_supervised_d9c_stable") as run_supervised:
            from agent_supervisor import SupervisorResult

            run_supervised.return_value = SupervisorResult(
                exit_code=0,
                wall_seconds=0.1,
                log_bytes=0,
                max_processes=1,
                stop_reason=None,
                stdout_path=Path("/tmp/out"),
                stderr_path=Path("/tmp/err"),
            )
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                run_supervised_d9c_check(
                    argv=["/bin/true"],
                    cwd=tmp_path,
                    env={"PATH": "/bin:/usr/bin"},
                    stdout_path=tmp_path / "out.log",
                    stderr_path=tmp_path / "err.log",
                    max_processes=2,
                    drv_token=DRV_TOKEN,
                )
            kwargs = run_supervised.call_args.kwargs
            self.assertIsNotNone(kwargs.get("process_cap_observer"))


class D9cNoOutputEnforcementTests(unittest.TestCase):
    def test_run_supervised_d9c_default_no_output_is_1200(self) -> None:
        caps = d9c_caps_from_schema()
        self.assertEqual(caps.no_output_seconds, 1200)
        with mock.patch("agent_supervisor.run_supervised_d9c_stable") as run_supervised:
            from agent_supervisor import SupervisorResult

            run_supervised.return_value = SupervisorResult(
                exit_code=0,
                wall_seconds=0.1,
                log_bytes=0,
                max_processes=1,
                stop_reason=None,
                stdout_path=Path("/tmp/out"),
                stderr_path=Path("/tmp/err"),
            )
            with tempfile.TemporaryDirectory() as tmp:
                tmp_path = Path(tmp)
                run_supervised_d9c_check(
                    argv=["/bin/true"],
                    cwd=tmp_path,
                    env={"PATH": "/bin:/usr/bin"},
                    stdout_path=tmp_path / "out.log",
                    stderr_path=tmp_path / "err.log",
                )
            self.assertEqual(
                run_supervised.call_args.kwargs["no_output_seconds"],
                GOAL_0020_NO_OUTPUT_SECONDS,
            )


class D9cCheckFailurePreservationTests(unittest.TestCase):
    def test_copy_keep_failed_allowlist_preserves_bytes(self) -> None:
        fixture = json.loads(KEEP_FAILED_FIXTURE.read_text(encoding="utf-8"))
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "src"
            dst = root / "keep-failed"
            for rel, spec in fixture["files"].items():
                path = src / rel
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_bytes(b"x" * int(spec["bytes"]))
            result = copy_allowlisted_paths(
                source_root=src,
                dest_root=dst,
                allowlist=fixture["allowlist"],
            )
            self.assertEqual(len(result.missing), 0)
            self.assertEqual(len(result.copied), len(fixture["allowlist"]))

    def test_pre_launch_manifest_uses_schema_required_name(self) -> None:
        self.assertEqual(PRE_LAUNCH_MANIFEST_NAME, "manifest.sha256")
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "out"
            dst = root / "first-pass"
            rel = "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi"
            path = src / rel
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b"hi")
            result = preserve_pre_launch_first_pass(
                first_out_root=src,
                evidence_first_pass_dir=dst,
                allowlist=[rel],
            )
            self.assertEqual(
                result.manifest_path.name,
                PRE_LAUNCH_MANIFEST_NAME,
            )
            self.assertTrue((dst / PRE_LAUNCH_MANIFEST_NAME).is_file())
            manifest_text = result.manifest_path.read_text(encoding="utf-8")
            self.assertNotIn("{", manifest_text)
            parsed = parse_sha256_manifest(manifest_text)
            self.assertIn(rel, parsed)
            verify_sha256_manifest(result.manifest_path, dst)

    def test_rejects_absolute_allowlist_path(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with self.assertRaises(PreLaunchPreservationError):
                copy_allowlisted_paths(
                    source_root=root / "src",
                    dest_root=root / "dst",
                    allowlist=["/etc/passwd"],
                    fail_closed=True,
                )

    def test_rejects_parent_traversal_allowlist_path(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with self.assertRaises(PreLaunchPreservationError):
                copy_allowlisted_paths(
                    source_root=root / "src",
                    dest_root=root / "dst",
                    allowlist=["../escape.txt"],
                    fail_closed=True,
                )

    def test_rejects_destination_escape_allowlist_path(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "src"
            dst = root / "dst"
            outside = root / "outside"
            src.mkdir()
            outside.mkdir()
            (outside / "secret.txt").write_bytes(b"x")
            (src / "escape").symlink_to(outside, target_is_directory=True)
            with self.assertRaises(PreLaunchPreservationError):
                copy_allowlisted_paths(
                    source_root=src,
                    dest_root=dst,
                    allowlist=["escape/secret.txt"],
                    fail_closed=True,
                )

    def test_fail_closed_pre_launch_leaves_no_partial_evidence(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "out"
            dst = root / "first-pass"
            present = "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi"
            missing = "stage2/logs/host/aarch64-apple-darwin/Cabal-3.17.0.1"
            path = src / present
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_bytes(b"hi")
            with self.assertRaises(PreLaunchPreservationError):
                preserve_pre_launch_first_pass(
                    first_out_root=src,
                    evidence_first_pass_dir=dst,
                    allowlist=[present, missing],
                )
            self.assertFalse(dst.exists())

    def test_pre_launch_fail_closed_on_missing_required_artifact(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            with self.assertRaises(PreLaunchPreservationError):
                preserve_pre_launch_first_pass(
                    first_out_root=root / "out",
                    evidence_first_pass_dir=root / "first-pass",
                    allowlist=[
                        "lib/aarch64-apple-darwin/Cabal-3.17.0.1/Paths_Cabal.hi",
                        "stage2/logs/host/aarch64-apple-darwin/Cabal-3.17.0.1",
                    ],
                )

    def test_schema_requires_pre_launch_artifacts(self) -> None:
        schema = json.loads(LAUNCH_CONTRACT_SCHEMA.read_text(encoding="utf-8"))
        required = schema["required_pre_launch_artifacts"]
        self.assertIn("first-pass/Paths_Cabal.hi", required)
        self.assertIn("first-pass/manifest.sha256", required)

    def test_manifest_rejects_invalid_digest_format(self) -> None:
        with self.assertRaises(ValueError):
            parse_sha256_manifest("ZZZZ  ./file.txt\n")

    def test_manifest_rejects_duplicate_paths(self) -> None:
        digest = "a" * 64
        with self.assertRaises(ValueError):
            parse_sha256_manifest(f"{digest}  ./same.txt\n{digest}  ./same.txt\n")

    def test_manifest_rejects_absolute_and_traversal_paths(self) -> None:
        digest = "b" * 64
        with self.assertRaises(ValueError):
            parse_sha256_manifest(f"{digest}  /etc/passwd\n")
        with self.assertRaises(ValueError):
            parse_sha256_manifest(f"{digest}  ./../escape.txt\n")

    def test_manifest_rejects_unsafe_basename(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "src"
            dst = root / "dst"
            src.mkdir()
            (src / "file.txt").write_bytes(b"x")
            with self.assertRaises(PreLaunchPreservationError):
                copy_allowlisted_paths(
                    source_root=src,
                    dest_root=dst,
                    allowlist=["file.txt"],
                    manifest_name="../manifest.sha256",
                    fail_closed=True,
                )

    def test_verify_manifest_rejects_symlink_escape(self) -> None:
        from d9c_check_preservation import PreservationRecord

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            dst = root / "dst"
            outside = root / "outside"
            dst.mkdir()
            outside.mkdir()
            (outside / "secret.txt").write_bytes(b"x")
            (dst / "link").symlink_to(outside / "secret.txt")
            rel = "link"
            got = sha256_file(outside / "secret.txt")
            manifest = format_sha256_manifest(
                [PreservationRecord(rel_path=rel, sha256=got, bytes=1)]
            )
            manifest_path = dst / "manifest.sha256"
            manifest_path.write_text(manifest, encoding="utf-8")
            with self.assertRaises(PreLaunchPreservationError):
                verify_sha256_manifest(manifest_path, dst)

    def test_fail_closed_expected_hash_mismatch_leaves_no_partial_evidence(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            src = root / "src"
            dst = root / "dst"
            rel = "artifact.bin"
            src.mkdir()
            (src / rel).write_bytes(b"actual")
            wrong = "0" * 64
            with self.assertRaises(PreLaunchPreservationError):
                copy_allowlisted_paths(
                    source_root=src,
                    dest_root=dst,
                    allowlist=[rel],
                    expected={rel: {"sha256": wrong}},
                    fail_closed=True,
                )
            self.assertFalse(dst.exists())


if __name__ == "__main__":
    unittest.main()
