#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P1 commit-blocker regressions for D9c live attribution probe (211500Z audit)."""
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
    HOLD_NO_LAUNCH,
    HOLD_PREFLIGHT_INCONCLUSIVE,
    ProbeAttributionRecordingObserver,
    ProbePreflightHold,
    load_probe_contract,
    parse_drv_token,
    preflight_probe_launch,
    preflight_probe_output_absent,
    resolve_pinned_client_argv,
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
INVALID_BASE32_DRV = (
    "/nix/store/0123456789abcdeoooooooooooooooo-d9c-attribution-probe-stimulus.drv"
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


def _write_authorized_gate(evidence: Path) -> None:
    (evidence / "AUTHORIZED").write_bytes(b"")
    (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")


def _write_permitted_execution_review(evidence: Path) -> None:
    contract = load_probe_contract()
    gate = contract["execution_gate"]
    (evidence / "execution-review.json").write_text(
        json.dumps(
            {
                "schema_version": 1,
                "probe_execution_permitted": True,
                "pinned_drv_token": PINNED_TOKEN,
                "evidence_id": gate["required_execution_evidence_id"],
                "contract_hash": hashlib.sha256(CONTRACT_PATH.read_bytes()).hexdigest(),
                "baseline_commit": gate["implementation_baseline_commit"],
                "implementation_commit": gate["integrated_implementation_commit"],
                "preflight_implementation_commit": gate[
                    "integrated_preflight_implementation_commit"
                ],
                "rev47_build_permitted": False,
                "wire20_permitted": False,
                "retry_permitted": False,
                "push_permitted": False,
            },
            indent=2,
        )
        + "\n",
        encoding="utf-8",
    )


def _absent_bounded_side_effect(out_path: str):
    return _absent_preflight_side_effect(out_path)


def _probe_deadlines():
    from d9c_supervision_contract import d9c_supervision_deadlines_from_probe_contract

    return d9c_supervision_deadlines_from_probe_contract(load_probe_contract())


class D9cLiveAttributionProbeP1RegressionTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()

    def test_run_supervised_receives_recording_observer(self) -> None:
        from types import SimpleNamespace

        supervise = mock.Mock(
            return_value=SimpleNamespace(exit_code=0, stop_reason=None, wall_seconds=0.5)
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
                    supervise=supervise,
                )
        observer = supervise.call_args.kwargs.get("process_cap_observer")
        self.assertIsNotNone(observer)
        self.assertIsInstance(observer, ProbeAttributionRecordingObserver)

    def test_probe_complete_sidecar_uses_recorder_telemetry_not_defaults(self) -> None:
        from nix_tree_attribution import (
            AttributionState,
            BoundedDiscoveryTrace,
            BoundedSampleResult,
            PsRow,
        )

        ok_sample = BoundedSampleResult(
            rows=[
                PsRow(pid=4242, ppid=1, pgid=4242, comm="nix", args=f"nix build {PINNED_TOKEN}"),
                PsRow(
                    pid=9001,
                    ppid=1,
                    pgid=9001,
                    comm="/nix/store/x/bin/nix-daemon",
                    args=f"/nix/store/x/bin/nix-daemon --build {PINNED_TOKEN}",
                ),
            ],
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

        def supervise(*args, **kwargs):
            observer = kwargs.get("process_cap_observer")
            with mock.patch(
                "d9c_live_attribution_probe.sample_ps_rows_bounded",
                return_value=ok_sample,
            ), mock.patch(
                "d9c_live_attribution_probe.observe_nix_build_tree_bounded",
            ) as observe:
                from nix_tree_attribution import TreeObservation

                observe.return_value = TreeObservation(
                    peak_nproc_client_pgid=1,
                    peak_nproc_complete_tree=3,
                    worst_state=AttributionState.OK,
                    client_pgid=4242,
                    complete_tree_pids=frozenset({4242, 9001, 9100}),
                    observed_daemon_pids=frozenset({9001}),
                    associated_daemon_pid=9001,
                )
                from nix_tree_attribution import CancelPlan

                with mock.patch(
                    "d9c_live_attribution_probe.plan_owned_client_cancel_bounded",
                    return_value=CancelPlan(
                        client_pgid=4242,
                        signal_pids=frozenset({4242}),
                        external_pids=frozenset({9001, 9100}),
                        token_matched_pids=frozenset({9001}),
                    ),
                ):
                    observer(4242)
            from types import SimpleNamespace

            return SimpleNamespace(exit_code=0, stop_reason=None, wall_seconds=0.5)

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
                    supervise=supervise,
                )
        self.assertGreaterEqual(payload["polls_while_client_alive"], 1)
        self.assertEqual(payload["attribution_worst_state"], "ok")
        self.assertEqual(payload["builder_window_classification"], "ok")

    def test_preflight_output_absent_inconclusive_on_generic_path_info_failure(self) -> None:
        out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"

        def preflight_side_effect(cmd, **kwargs):
            args = list(cmd)
            if args[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(args, stdout=f"{out}\n")
            if args[:2] == ["nix", "path-info"]:
                return _completed(
                    cmd,
                    returncode=1,
                    stderr="error: opening lock file: Resource temporarily unavailable",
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

    def test_parse_drv_token_rejects_non_base32_hash_letters(self) -> None:
        with self.assertRaises(ValueError):
            parse_drv_token(INVALID_BASE32_DRV)

    def test_resolve_pinned_client_argv_rejects_token_path_mismatch(self) -> None:
        broken = json.loads(json.dumps(self.contract))
        broken["stimulus_derivation"]["pinned_drv_token"] = "0" * 32
        with self.assertRaises(ValueError):
            resolve_pinned_client_argv(broken)

    def test_preflight_requires_empty_authorized_and_empty_companion(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            (evidence / "AUTHORIZED").write_text("not-empty\n", encoding="utf-8")
            (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(
                    f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
                ),
            ):
                result = preflight_probe_launch(
                    evidence,
                    self.contract,
                    preflight_deadline=_preflight_deadline(),
                )
        self.assertEqual(result.launch_decision, HOLD_NO_LAUNCH)
        self.assertIn("empty", result.detail.lower())

    def test_preflight_requires_empty_authorized_json_companion(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            (evidence / "AUTHORIZED").write_bytes(b"")
            (evidence / "authorized.json").write_text('{"approved": true}\n', encoding="utf-8")
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(
                    f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
                ),
            ):
                result = preflight_probe_launch(
                    evidence,
                    self.contract,
                    preflight_deadline=_preflight_deadline(),
                )
        self.assertEqual(result.launch_decision, HOLD_NO_LAUNCH)

    def test_recording_observer_characterizes_first_poll_unavailable_race(self) -> None:
        observer = ProbeAttributionRecordingObserver(
            PINNED_TOKEN,
            supervision_deadlines=_probe_deadlines(),
            started_monotonic=1000.0,
        )

        def fake_sample(client_pid, drv_token=None, prior_identities=None, **kwargs):
            from nix_tree_attribution import AttributionState, BoundedDiscoveryTrace, BoundedSampleResult

            return BoundedSampleResult(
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

        with mock.patch(
            "d9c_live_attribution_probe.sample_ps_rows_bounded",
            side_effect=fake_sample,
        ):
            with mock.patch("time.monotonic", side_effect=[1000.0, 1000.1]):
                sample = observer(999)

        self.assertEqual(sample.stop_reason, "attribution-unavailable")
        tel = observer.to_builder_window_telemetry(
            client_exit_elapsed_seconds=0.2,
            build_phase_seconds_expected=45,
        )
        self.assertTrue(tel.first_poll_unavailable_race)
        self.assertFalse(observer.probe_success_guaranteed)


if __name__ == "__main__":
    unittest.main()
