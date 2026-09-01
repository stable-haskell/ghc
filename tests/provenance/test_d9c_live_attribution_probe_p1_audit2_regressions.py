#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P1 audit-2 commit blockers for D9c live attribution probe (211500Z second rejection)."""
from __future__ import annotations

import hashlib
import json
import sys
import time
import tempfile
import unittest
from pathlib import Path
from subprocess import CompletedProcess
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_subprocess_budget import BoundedSubprocessResult, PreflightDeadline  # noqa: E402
from d9c_live_attribution_probe import (  # noqa: E402
    HOLD_EXECUTION_REVIEW,
    HOLD_PREFLIGHT_INCONCLUSIVE,
    ProbeAttributionRecordingObserver,
    ProbePreflightHold,
    classify_builder_window,
    load_probe_contract,
    preflight_probe_execution,
    preflight_probe_output_absent,
    run_supervised_attribution_probe,
)

PINNED_DRV = (
    "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv"
)
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"
CONTRACT_PATH = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)
DISCOVERY_TRACE_NAME = "bounded-discovery-trace.json"
PROCESS_SHAPE_NAME = "process-shape-snapshot.json"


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


def _write_authorized_gate(evidence: Path) -> None:
    (evidence / "AUTHORIZED").write_bytes(b"")
    (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")


def _write_false_execution_review(evidence: Path) -> None:
    (evidence / "execution-review.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "probe_execution_permitted": False,
            }
        )
        + "\n",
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
        "contract_hash": hashlib.sha256(CONTRACT_PATH.read_bytes()).hexdigest(),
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


def _write_permitted_execution_review(evidence: Path) -> None:
    (evidence / "execution-review.json").write_text(
        json.dumps(_bound_execution_review(), indent=2) + "\n",
        encoding="utf-8",
    )


def _absent_bounded_side_effect(out_path: str):
    return _absent_preflight_side_effect(out_path)


def _probe_deadlines():
    from d9c_supervision_contract import d9c_supervision_deadlines_from_probe_contract

    return d9c_supervision_deadlines_from_probe_contract(load_probe_contract())


def _ok_sample_and_observation():
    from nix_tree_attribution import (
        AttributionState,
        BoundedDiscoveryTrace,
        BoundedSampleResult,
        PsRow,
        TreeObservation,
    )

    rows = [
        PsRow(
            pid=4242,
            ppid=1,
            pgid=4242,
            comm="nix",
            args=f"nix build {PINNED_TOKEN}",
        ),
        PsRow(
            pid=9001,
            ppid=1,
            pgid=9001,
            comm="/nix/store/x/bin/nix-daemon",
            args=f"/nix/store/x/bin/nix-daemon --build {PINNED_TOKEN}",
        ),
    ]
    sample = BoundedSampleResult(
        rows=rows,
        worst_state=AttributionState.OK,
        discovery_trace=BoundedDiscoveryTrace(
            step_1_command=["ps"],
            nix_candidates=[],
            step_2_client_pgid=4242,
            step_3_command=["ps"],
            step_4_nix_args_pids=[9001],
            step_5_topology_command=["ps"],
            associated_daemon_pid=9001,
            daemon_descendant_pids=[9100],
            complete_tree_pids=[4242, 9001, 9100],
        ),
        identity_snapshots={},
    )
    observation = TreeObservation(
        peak_nproc_client_pgid=1,
        peak_nproc_complete_tree=3,
        worst_state=AttributionState.OK,
        client_pgid=4242,
        complete_tree_pids=frozenset({4242, 9001, 9100}),
        observed_daemon_pids=frozenset({9001}),
        associated_daemon_pid=9001,
    )
    return sample, observation


class D9cLiveAttributionProbeP1Audit2RegressionTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()

    def test_all_ok_poll_yields_ok_worst_state_and_classification(self) -> None:
        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_probe_deadlines(),
            started_monotonic=1000.0,
            monotonic_now=lambda: 1000.2,
        )
        sample, observation = _ok_sample_and_observation()

        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            return_value=sample,
        ), mock.patch(
            "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
            return_value=observation,
        ):
            observer(4242)

        tel = observer.to_builder_window_telemetry(
            client_exit_elapsed_seconds=50.0,
            build_phase_seconds_expected=45,
        )
        self.assertEqual(tel.attribution_worst_state, "ok")
        classification, _ = classify_builder_window(tel)
        self.assertEqual(classification, "ok")

    def test_preflight_accepts_darwin_exact_path_not_valid_wording(self) -> None:
        out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"

        def preflight_side_effect(cmd, **kwargs):
            args = list(cmd)
            if args[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(args, stdout=f"{out}\n")
            if args[:2] == ["nix", "path-info"]:
                return _completed(
                    cmd,
                    returncode=1,
                    stderr=f"error: path '{out}' is not valid",
                )
            raise AssertionError(cmd)

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=preflight_side_effect,
        ):
            result = preflight_probe_output_absent(
                PINNED_DRV,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertTrue(result.output_absent_proven)

    def test_preflight_rejects_broad_does_not_exist_without_invalid_store_wording(self) -> None:
        out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"

        def preflight_side_effect(cmd, **kwargs):
            args = list(cmd)
            if args[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(args, stdout=f"{out}\n")
            if args[:2] == ["nix", "path-info"]:
                return _completed(
                    cmd,
                    returncode=1,
                    stderr=f"error: {out} does not exist",
                )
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

    def test_run_supervised_hold_on_false_execution_review(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_false_execution_review(evidence)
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

    def test_run_supervised_permitted_with_execution_review_fixture(self) -> None:
        from types import SimpleNamespace

        supervise = mock.Mock(
            return_value=SimpleNamespace(
                exit_code=0,
                stop_reason=None,
                wall_seconds=50.0,
                client_cleanup=None,
            )
        )
        sample, observation = _ok_sample_and_observation()

        def supervise_fn(*args, **kwargs):
            observer = kwargs.get("process_cap_observer")
            with mock.patch(
                "d9c_live_attribution_probe.sample_ps_rows_bounded",
                return_value=sample,
            ), mock.patch(
                "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
                return_value=observation,
            ), mock.patch("time.monotonic", side_effect=[1000.0, 1000.2, 1050.0]):
                observer(4242)
            return SimpleNamespace(
                exit_code=0,
                stop_reason=None,
                wall_seconds=50.0,
                client_cleanup=None,
            )

        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_permitted_execution_review(evidence)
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
        self.assertNotEqual(payload["outcome"], "probe-complete")
        self.assertIsNone(payload["client_cleanup"])

    def test_probe_emits_bounded_discovery_trace_and_process_shape_snapshot(self) -> None:
        from types import SimpleNamespace

        sample, observation = _ok_sample_and_observation()

        def supervise_fn(*args, **kwargs):
            observer = kwargs.get("process_cap_observer")
            with mock.patch(
                "d9c_live_attribution_probe.sample_ps_rows_bounded",
                return_value=sample,
            ), mock.patch(
                "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
                return_value=observation,
            ), mock.patch("time.monotonic", side_effect=[1000.0, 1000.2, 1050.0]):
                observer(4242)
            return SimpleNamespace(
                exit_code=0,
                stop_reason=None,
                wall_seconds=50.0,
                client_cleanup=None,
            )

        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_permitted_execution_review(evidence)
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

    def test_external_builder_polls_exclude_daemon_itself(self) -> None:
        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_probe_deadlines(),
            started_monotonic=1000.0,
        )
        sample, observation = _ok_sample_and_observation()
        # Only client + daemon in tree; daemon descendant 9100 is outside client PGID.
        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            return_value=sample,
        ), mock.patch(
            "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
            return_value=observation,
        ), mock.patch("time.monotonic", side_effect=[1000.0, 1000.2]):
            observer(4242)

        self.assertEqual(observer.polls_with_external_builder_pids, 1)

        daemon_only_obs = observation.__class__(
            peak_nproc_client_pgid=1,
            peak_nproc_complete_tree=2,
            worst_state=observation.worst_state,
            client_pgid=4242,
            complete_tree_pids=frozenset({4242, 9001}),
            observed_daemon_pids=frozenset({9001}),
            associated_daemon_pid=9001,
        )
        daemon_only_sample = sample.__class__(
            rows=sample.rows,
            worst_state=sample.worst_state,
            discovery_trace=sample.discovery_trace.__class__(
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
        observer2 = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_probe_deadlines(),
            started_monotonic=1000.0,
        )
        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            return_value=daemon_only_sample,
        ), mock.patch(
            "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
            return_value=daemon_only_obs,
        ), mock.patch("time.monotonic", side_effect=[1000.0, 1000.2]):
            observer2(4242)
        self.assertEqual(observer2.polls_with_external_builder_pids, 0)

    def test_execution_preflight_hold_without_passing_resource_check(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_permitted_execution_review(evidence)
            out_path = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out_path),
            ), mock.patch(
                "d9c_probe_execution_preflight.check_probe_resources",
                return_value=(False, "memory over budget"),
            ):
                result = preflight_probe_execution(
                    evidence,
                    self.contract,
                )
        self.assertNotEqual(result.launch_decision, "LAUNCH_OK")
        self.assertEqual(result.outcome, "execution-preflight-hold")


if __name__ == "__main__":
    unittest.main()
