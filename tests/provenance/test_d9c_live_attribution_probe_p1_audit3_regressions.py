#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P1 audit-3 evidence-integrity regressions for D9c live attribution probe."""
from __future__ import annotations

import hashlib
import json
import sys
import time
import tempfile
import unittest
from pathlib import Path
from subprocess import CompletedProcess
from types import SimpleNamespace
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_subprocess_budget import BoundedSubprocessResult, PreflightDeadline  # noqa: E402
from d9c_live_attribution_probe import (  # noqa: E402
    HOLD_EXECUTION_REVIEW,
    HOLD_PREFLIGHT_INCONCLUSIVE,
    ProbeAttributionRecordingObserver,
    ProbePreflightHold,
    derive_probe_outcome,
    load_probe_contract,
    preflight_probe_execution,
    preflight_probe_launch,
    preflight_probe_output_absent,
    probe_contract_hash,
    resolve_pinned_client_argv,
    run_supervised_attribution_probe,
    verify_execution_review,
)

PINNED_DRV = (
    "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv"
)
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
DISCOVERY_TRACE_NAME = "bounded-discovery-trace.json"
PROCESS_SHAPE_NAME = "process-shape-snapshot.json"
CONTRACT_PATH = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)


def _preflight_deadline(*, started: float | None = None) -> PreflightDeadline:
    from d9c_supervision_contract import d9c_supervision_deadlines_from_probe_contract

    start = time.monotonic() if started is None else started
    return PreflightDeadline.from_deadlines(
        d9c_supervision_deadlines_from_probe_contract(load_probe_contract()),
        started_monotonic=start,
    )


def _completed(
    args,
    *,
    returncode=0,
    stdout="",
    stderr="",
    deadline_monotonic: float | None = None,
) -> BoundedSubprocessResult:
    return BoundedSubprocessResult(
        args=list(args),
        returncode=returncode,
        stdout=stdout,
        stderr=stderr,
        child_pid=4242,
        reaped=True,
        deadline_monotonic=deadline_monotonic,
    )


def _absent_preflight_side_effect(out_path: str):
    def side_effect(cmd, **kwargs):
        args = list(cmd)
        deadline = kwargs.get("deadline")
        dm = (
            deadline.deadline_monotonic
            if deadline is not None and hasattr(deadline, "deadline_monotonic")
            else None
        )
        if args[:3] == ["nix-store", "-q", "--outputs"]:
            return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=dm)
        if args[:2] == ["nix", "path-info"] and "--recursive" not in args:
            return _completed(
                args,
                returncode=1,
                stderr=f"error: path '{out_path}' is not a valid store path",
                deadline_monotonic=dm,
            )
        if args[:2] == ["nix", "path-info"]:
            return _completed(args, stdout=f"{out_path}\n", deadline_monotonic=dm)
        if args[:2] == ["nix", "show-config"]:
            return _completed(args, stdout="sandbox = true\n", deadline_monotonic=dm)
        if args[:3] == ["ps", "-ax", "-o"]:
            return _completed(args, stdout="    1 launchd\n", deadline_monotonic=dm)
        if args == ["vm_stat"]:
            return _completed(
                args,
                stdout=(
                    "Mach Virtual Memory Statistics: (page size of 4096 bytes)\n"
                    "Pages active: 100.\nPages wired down: 100.\n"
                    "Pages occupied by compressor: 100.\n"
                ),
                deadline_monotonic=dm,
            )
        raise AssertionError(args)

    return side_effect


def _absent_output_runner(out_path: str):
    raise AssertionError("use run_preflight_subprocess patch instead of runner")


def _contract_hash() -> str:
    return probe_contract_hash(
        CONTRACT_PATH,
        preflight_deadline=_preflight_deadline(),
    )


def _write_authorized_gate(evidence: Path) -> None:
    (evidence / "AUTHORIZED").write_bytes(b"")
    (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")


def _write_execution_review(evidence: Path, review: dict[str, object]) -> None:
    (evidence / "execution-review.json").write_text(
        json.dumps(review, indent=2) + "\n",
        encoding="utf-8",
    )


def _bound_execution_review(**overrides: object) -> dict[str, object]:
    contract = load_probe_contract()
    gate = contract["execution_gate"]
    review: dict[str, object] = {
        "schema_version": 1,
        "probe_execution_permitted": True,
        "pinned_drv_token": PINNED_TOKEN,
        "evidence_id": gate["required_execution_evidence_id"],
        "contract_hash": _contract_hash(),
        "baseline_commit": gate["implementation_baseline_commit"],
        "implementation_commit": gate.get(
            "integrated_implementation_commit",
            gate["implementation_baseline_commit"],
        ),
        "preflight_implementation_commit": gate.get(
            "integrated_preflight_implementation_commit",
            gate["implementation_baseline_commit"],
        ),
        "rev47_build_permitted": False,
        "wire20_permitted": False,
        "retry_permitted": False,
        "push_permitted": False,
    }
    review.update(overrides)
    return review


class D9cP1Audit3RegressionTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()

    def test_derive_outcome_supervisor_stop_before_builder_failure(self) -> None:
        from d9c_live_attribution_probe import BuilderWindowTelemetry, PreflightLaunchResult

        preflight = PreflightLaunchResult(
            launch_decision="LAUNCH_OK",
            output_absent_proven=True,
            drv_path=PINNED_DRV,
            drv_token=PINNED_TOKEN,
            client_argv=[],
        )
        tel = BuilderWindowTelemetry(
            stimulus_window_observed=True,
            polls_while_client_alive=1,
            polls_with_daemon_candidate=0,
            polls_with_external_builder_pids=0,
            attribution_worst_state="ok",
            same_drv_ambiguity=False,
            pid_reuse_detected=False,
            first_poll_elapsed_seconds=0.1,
            client_exit_elapsed_seconds=1.0,
            build_phase_seconds_expected=45,
        )
        for stop in ("timeout", "no-output", "log-cap", "process-cap"):
            outcome = derive_probe_outcome(
                preflight=preflight,
                telemetry=tel,
                builder_classification="token_association_failure",
                supervisor_result=SimpleNamespace(exit_code=1),
                stop_reason=stop,
            )
            self.assertEqual(outcome, "supervisor-stop", stop)

    def test_derive_outcome_attribution_stop_before_builder_failure(self) -> None:
        from d9c_live_attribution_probe import BuilderWindowTelemetry, PreflightLaunchResult

        preflight = PreflightLaunchResult(
            launch_decision="LAUNCH_OK",
            output_absent_proven=True,
            drv_path=PINNED_DRV,
            drv_token=PINNED_TOKEN,
            client_argv=[],
        )
        tel = BuilderWindowTelemetry(
            stimulus_window_observed=True,
            polls_while_client_alive=1,
            polls_with_daemon_candidate=0,
            polls_with_external_builder_pids=0,
            attribution_worst_state="unavailable",
            same_drv_ambiguity=False,
            pid_reuse_detected=False,
            first_poll_elapsed_seconds=0.1,
            client_exit_elapsed_seconds=1.0,
            build_phase_seconds_expected=45,
        )
        cases = {
            "attribution-unavailable": "probe-unavailable",
            "attribution-refused": "probe-refused",
            "attribution-error": "probe-error",
        }
        for stop, expected in cases.items():
            outcome = derive_probe_outcome(
                preflight=preflight,
                telemetry=tel,
                builder_classification="token_association_failure",
                supervisor_result=SimpleNamespace(exit_code=1),
                stop_reason=stop,
            )
            self.assertEqual(outcome, expected, stop)

    def test_external_signal_safety_never_verified_from_cancel_plan(self) -> None:
        from nix_tree_attribution import (
            AttributionState,
            BoundedDiscoveryTrace,
            BoundedSampleResult,
            CancelPlan,
            PsRow,
            TreeObservation,
        )

        sample = BoundedSampleResult(
            rows=[PsRow(pid=4242, ppid=1, pgid=4242, comm="nix", args=f"nix build {PINNED_TOKEN}")],
            worst_state=AttributionState.OK,
            discovery_trace=BoundedDiscoveryTrace(
                step_1_command=["ps"],
                nix_candidates=[],
                step_2_client_pgid=4242,
                step_3_command=["ps"],
                step_4_nix_args_pids=[9001],
                step_5_topology_command=["ps"],
                associated_daemon_pid=9001,
                daemon_descendant_pids=[],
                complete_tree_pids=[4242, 9001],
            ),
            identity_snapshots={},
        )
        observation = TreeObservation(
            peak_nproc_client_pgid=1,
            peak_nproc_complete_tree=2,
            worst_state=AttributionState.OK,
            client_pgid=4242,
            complete_tree_pids=frozenset({4242, 9001}),
            observed_daemon_pids=frozenset({9001}),
            associated_daemon_pid=9001,
        )

        def supervise_fn(*args, **kwargs):
            observer = kwargs.get("process_cap_observer")
            with mock.patch(
                "d9c_live_attribution_probe.sample_ps_rows_bounded",
                return_value=sample,
            ), mock.patch(
                "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
                return_value=observation,
            ), mock.patch(
                "d9c_live_attribution_probe.plan_owned_client_cancel_bounded",
                return_value=CancelPlan(
                    client_pgid=4242,
                    signal_pids=frozenset({4242}),
                    external_pids=frozenset({9001}),
                    token_matched_pids=frozenset({9001}),
                ),
            ), mock.patch("time.monotonic", side_effect=[1000.0, 1000.1, 1000.2]):
                observer(4242)
            return SimpleNamespace(exit_code=0, stop_reason=None, wall_seconds=0.2, client_cleanup=None)

        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_execution_review(evidence, _bound_execution_review())
            out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ):
                payload = run_supervised_attribution_probe(
                    evidence,
                    contract=self.contract,
                    supervise=supervise_fn,
                )
        self.assertIsNone(payload["external_signal_safety_verified"])
        self.assertIn("external_never_signaled", payload["cancel_plan"])

    def test_probe_always_emits_artifacts_after_first_poll_failure(self) -> None:
        from nix_tree_attribution import (
            AttributionState,
            BoundedDiscoveryTrace,
            BoundedSampleResult,
        )

        unavailable_sample = BoundedSampleResult(
            rows=[],
            worst_state=AttributionState.UNAVAILABLE,
            discovery_trace=BoundedDiscoveryTrace(
                step_1_command=["ps"],
                nix_candidates=[],
                step_2_client_pgid=None,
                step_3_command=None,
                step_4_nix_args_pids=[],
                step_5_topology_command=None,
                associated_daemon_pid=None,
                daemon_descendant_pids=[],
                complete_tree_pids=[],
            ),
            note="client pid disappeared",
        )

        def supervise_fn(*args, **kwargs):
            observer = kwargs.get("process_cap_observer")
            with mock.patch(
                "d9c_live_attribution_probe.sample_ps_rows_bounded",
                return_value=unavailable_sample,
            ), mock.patch("time.monotonic", side_effect=[1000.0, 1000.1]):
                observer(4242)
            return SimpleNamespace(exit_code=0, stop_reason="attribution-unavailable", wall_seconds=0.2)

        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_execution_review(evidence, _bound_execution_review())
            out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ):
                run_supervised_attribution_probe(
                    evidence,
                    contract=self.contract,
                    supervise=supervise_fn,
                )
            self.assertTrue((evidence / DISCOVERY_TRACE_NAME).is_file())
            self.assertTrue((evidence / PROCESS_SHAPE_NAME).is_file())
            trace = json.loads((evidence / DISCOVERY_TRACE_NAME).read_text())
            shape = json.loads((evidence / PROCESS_SHAPE_NAME).read_text())
            self.assertIn("status", trace)
            self.assertIn("status", shape)

    def test_stale_generic_execution_review_holds(self) -> None:
        contract = self.contract
        stale = {"schema_version": 1, "probe_execution_permitted": True}
        ok, detail = verify_execution_review(
            stale,
            contract,
            drv_token=PINNED_TOKEN,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertFalse(ok)
        self.assertIn("pinned_drv_token", detail)

    def test_bound_execution_review_permits_when_fully_bound(self) -> None:
        ok, detail = verify_execution_review(
            _bound_execution_review(),
            self.contract,
            drv_token=PINNED_TOKEN,
            preflight_deadline=_preflight_deadline(),
        )
        self.assertTrue(ok, detail)

    def test_preflight_rejects_multiple_nix_store_outputs(self) -> None:
        out_a = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
        out_b = f"/nix/store/{'0' * 32}-other"

        def preflight_side_effect(cmd, **kwargs):
            args = list(cmd)
            if args[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(args, stdout=f"{out_a}\n{out_b}\n")
            raise AssertionError(cmd)

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=preflight_side_effect,
        ):
            result = preflight_probe_output_absent(
                PINNED_DRV,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(result.output_absent_proven)
        self.assertEqual(result.outcome, HOLD_PREFLIGHT_INCONCLUSIVE)

    def test_launch_argv_requires_adjacent_substitute_false(self) -> None:
        broken = json.loads(json.dumps(self.contract))
        broken["client_argv_exact"] = [
            "nix",
            "build",
            "--no-link",
            "--max-jobs",
            "1",
            "--cores",
            "4",
            "--offline",
            "false",
            "--option",
            "substitute",
            "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv",
        ]
        with self.assertRaises(ValueError):
            resolve_pinned_client_argv(broken)

    def test_run_supervised_hold_on_stale_execution_review(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_execution_review(
                evidence,
                {"schema_version": 1, "probe_execution_permitted": True},
            )
            out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ):
                with self.assertRaises(ProbePreflightHold) as ctx:
                    run_supervised_attribution_probe(
                        evidence,
                        contract=self.contract,
                        supervise=mock.Mock(),
                    )
            self.assertEqual(ctx.exception.outcome, HOLD_EXECUTION_REVIEW)


if __name__ == "__main__":
    unittest.main()
