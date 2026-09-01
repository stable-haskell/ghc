#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Implementation tests for D9c live attribution probe helpers (113500Z)."""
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
    HOLD_OUTPUT_PRESENT,
    HOLD_PREFLIGHT_INCONCLUSIVE,
    HOLD_UNPINNED_DRV,
    BuilderWindowTelemetry,
    ProbeAttributionRecordingObserver,
    ProbePreflightHold,
    build_attribution_probe_sidecar,
    classify_builder_window,
    load_probe_contract,
    parse_drv_token,
    preflight_probe_launch,
    preflight_probe_output_absent,
    resolve_pinned_client_argv,
    run_supervised_attribution_probe,
    write_attribution_probe_result,
)

PROBE_EVIDENCE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-26T113500Z-0020-rev47-d9c-live-attribution-probe-design"
)
REV47_DRV = (
    "/nix/store/c6x86xrqcx6f5sdcdcwyzcmk8phsy82i-ghc-jvm-native-oracle-9.14.drv"
)
PINNED_DRV = (
    "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv"
)
PINNED_TOKEN = "gskyp8xbzsc827h12b4knl9rkbvr89w6"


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


def _write_authorized_gate(evidence: Path) -> None:
    (evidence / "AUTHORIZED").write_bytes(b"")
    (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")


def _absent_bounded_side_effect(out_path: str):
    return _absent_preflight_side_effect(out_path)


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
                "contract_hash": hashlib.sha256(
                    (
                        ROOT
                        / "oracle/0001/evidence/"
                        "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
                    ).read_bytes()
                ).hexdigest(),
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


class D9cLiveAttributionProbeImplTests(unittest.TestCase):
    def setUp(self) -> None:
        self.contract = load_probe_contract()

    def test_parse_drv_token_extracts_store_hash(self) -> None:
        self.assertEqual(parse_drv_token(PINNED_DRV), PINNED_TOKEN)

    def test_parse_drv_token_rejects_non_store_drv(self) -> None:
        with self.assertRaises(ValueError):
            parse_drv_token("/tmp/not-a-drv")

    def test_resolve_pinned_client_argv_offline_exact_drv(self) -> None:
        argv = resolve_pinned_client_argv(self.contract)
        self.assertEqual(argv[0], "nix")
        self.assertIn("--offline", argv)
        self.assertIn("--option", argv)
        self.assertIn("false", argv)
        self.assertEqual(argv[-1], PINNED_DRV)
        self.assertNotIn(REV47_DRV, " ".join(argv))

    def test_resolve_pinned_client_argv_hold_when_unpinned(self) -> None:
        broken = json.loads(json.dumps(self.contract))
        broken["stimulus_derivation"]["pinned_drv_path"] = None
        with self.assertRaises(ProbePreflightHold) as ctx:
            resolve_pinned_client_argv(broken)
        self.assertEqual(ctx.exception.outcome, HOLD_UNPINNED_DRV)

    def test_preflight_output_absent_proven_when_path_info_missing(self) -> None:
        out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=_absent_preflight_side_effect(out),
        ):
            result = preflight_probe_output_absent(
                PINNED_DRV,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertTrue(result.output_absent_proven)
        self.assertIsNone(result.outcome)

    def test_preflight_output_absent_hold_when_output_present(self) -> None:
        out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"

        def present_side_effect(cmd, **kwargs):
            args = list(cmd)
            if args[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(args, stdout=f"{out}\n")
            if args[:2] == ["nix", "path-info"]:
                return _completed(args, stdout=f"{out}\n")
            raise AssertionError(args)

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=present_side_effect,
        ):
            result = preflight_probe_output_absent(
                PINNED_DRV,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(result.output_absent_proven)
        self.assertEqual(result.outcome, HOLD_OUTPUT_PRESENT)

    def test_preflight_output_absent_inconclusive_on_store_query_failure(self) -> None:
        def failing_side_effect(cmd, **kwargs):
            return _completed(cmd, returncode=1, stderr="invalid drv")

        with mock.patch(
            "d9c_subprocess_budget.run_preflight_subprocess",
            side_effect=failing_side_effect,
        ):
            result = preflight_probe_output_absent(
                PINNED_DRV,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertFalse(result.output_absent_proven)
        self.assertEqual(result.outcome, HOLD_PREFLIGHT_INCONCLUSIVE)

    def test_preflight_launch_hold_without_authorized(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            result = preflight_probe_launch(
                Path(tmp),
                self.contract,
                preflight_deadline=_preflight_deadline(),
            )
        self.assertEqual(result.launch_decision, HOLD_NO_LAUNCH)
        self.assertEqual(result.client_argv, [])

    def test_preflight_launch_ok_with_authorized_and_absent_output(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out),
            ):
                result = preflight_probe_launch(
                    evidence,
                    self.contract,
                    preflight_deadline=_preflight_deadline(),
                )
        self.assertEqual(result.launch_decision, "LAUNCH_OK")
        self.assertTrue(result.output_absent_proven)
        self.assertEqual(result.drv_path, PINNED_DRV)
        self.assertEqual(result.drv_token, PINNED_TOKEN)
        self.assertEqual(result.client_argv[-1], PINNED_DRV)

    def test_preflight_launch_hold_output_present(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"

            def present_side_effect(cmd, **kwargs):
                args = list(cmd)
                if args[:3] == ["nix-store", "-q", "--outputs"]:
                    return _completed(args, stdout=f"{out}\n")
                if args[:2] == ["nix", "path-info"]:
                    return _completed(args, stdout=f"{out}\n")
                raise AssertionError(args)

            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=present_side_effect,
            ):
                result = preflight_probe_launch(
                    evidence,
                    self.contract,
                    preflight_deadline=_preflight_deadline(),
                )
        self.assertEqual(result.launch_decision, HOLD_OUTPUT_PRESENT)

    def test_classify_builder_window_no_builder_when_zero_polls(self) -> None:
        tel = BuilderWindowTelemetry(
            stimulus_window_observed=False,
            polls_while_client_alive=0,
            polls_with_daemon_candidate=0,
            polls_with_external_builder_pids=0,
            attribution_worst_state="ok",
            same_drv_ambiguity=False,
            pid_reuse_detected=False,
            first_poll_elapsed_seconds=None,
            client_exit_elapsed_seconds=1.0,
            build_phase_seconds_expected=45,
        )
        classification, reason = classify_builder_window(tel)
        self.assertEqual(classification, "no_builder_window")
        self.assertEqual(reason, "zero_polls_while_alive")

    def test_classify_builder_window_token_failure(self) -> None:
        tel = BuilderWindowTelemetry(
            stimulus_window_observed=True,
            polls_while_client_alive=3,
            polls_with_daemon_candidate=0,
            polls_with_external_builder_pids=0,
            attribution_worst_state="ok",
            same_drv_ambiguity=False,
            pid_reuse_detected=False,
            first_poll_elapsed_seconds=0.2,
            client_exit_elapsed_seconds=50.0,
            build_phase_seconds_expected=45,
        )
        classification, reason = classify_builder_window(tel)
        self.assertEqual(classification, "token_association_failure")
        self.assertEqual(reason, "zero_daemon_candidates_while_alive")

    def test_classify_builder_window_ok(self) -> None:
        tel = BuilderWindowTelemetry(
            stimulus_window_observed=True,
            polls_while_client_alive=5,
            polls_with_daemon_candidate=2,
            polls_with_external_builder_pids=1,
            attribution_worst_state="ok",
            same_drv_ambiguity=False,
            pid_reuse_detected=False,
            first_poll_elapsed_seconds=0.2,
            client_exit_elapsed_seconds=50.0,
            build_phase_seconds_expected=45,
        )
        classification, reason = classify_builder_window(tel)
        self.assertEqual(classification, "ok")

    def test_sidecar_includes_all_required_fields(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out),
            ):
                preflight = preflight_probe_launch(
                    evidence,
                    self.contract,
                    preflight_deadline=_preflight_deadline(),
                )
        self.assertEqual(preflight.launch_decision, "LAUNCH_OK")
        payload = build_attribution_probe_sidecar(self.contract, preflight=preflight)
        for field in self.contract["required_sidecar_fields"]:
            self.assertIn(field, payload)

    def test_write_attribution_probe_result_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "attribution-probe-result.json"
            write_attribution_probe_result(path, {"outcome": "test", "drv_token": PINNED_TOKEN})
            data = json.loads(path.read_text(encoding="utf-8"))
            self.assertEqual(data["outcome"], "test")

    def test_run_supervised_attribution_probe_never_calls_supervise_on_hold(self) -> None:
        supervise = mock.Mock()
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            sidecar = evidence / "attribution-probe-result.json"
            with self.assertRaises(ProbePreflightHold):
                run_supervised_attribution_probe(
                    evidence,
                    contract=self.contract,
                    supervise=supervise,
                )
            supervise.assert_not_called()
            self.assertTrue(sidecar.is_file())
            data = json.loads(sidecar.read_text(encoding="utf-8"))
            self.assertEqual(data["outcome"], "preflight-hold")

    def test_run_supervised_attribution_probe_delegates_without_nix(self) -> None:
        from types import SimpleNamespace

        fake_result = SimpleNamespace(exit_code=0, stop_reason=None, wall_seconds=0.5)

        supervise = mock.Mock(return_value=fake_result)
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_permitted_execution_review(evidence)
            out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out),
            ):
                payload = run_supervised_attribution_probe(
                    evidence,
                    contract=self.contract,
                    supervise=supervise,
                )
        supervise.assert_called_once()
        argv = supervise.call_args[0][0]
        self.assertEqual(argv[-1], PINNED_DRV)
        self.assertIn("--offline", argv)
        self.assertIsInstance(
            supervise.call_args.kwargs.get("process_cap_observer"),
            ProbeAttributionRecordingObserver,
        )
        self.assertEqual(payload["outcome"], "no-builder-window")
        self.assertIsNone(payload["client_cleanup"])
        self.assertFalse(payload["probe_success_guaranteed"])


if __name__ == "__main__":
    unittest.main()
