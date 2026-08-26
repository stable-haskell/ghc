#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Implementation tests for D9c live attribution probe helpers (113500Z)."""
from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path
from subprocess import CompletedProcess
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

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


def _write_authorized_gate(evidence: Path) -> None:
    (evidence / "AUTHORIZED").write_bytes(b"")
    (evidence / "authorized.json").write_text("{}\n", encoding="utf-8")


def _absent_runner(out_path: str | None = None):
    out = out_path or f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"

    def runner(cmd, **kwargs):
        if cmd[:3] == ["nix-store", "-q", "--outputs"]:
            return _completed(cmd, stdout=f"{out}\n")
        if cmd[:2] == ["nix", "path-info"]:
            return _completed(
                cmd,
                returncode=1,
                stderr=f"error: path '{out}' is not a valid store path",
            )
        raise AssertionError(cmd)

    return runner


def _completed(args, *, returncode=0, stdout="", stderr="") -> CompletedProcess[str]:
    return CompletedProcess(args=list(args), returncode=returncode, stdout=stdout, stderr=stderr)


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
                        "2026-08-26T113500Z-0020-rev47-d9c-live-attribution-probe-design/probe-contract.json"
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


def _passing_execution_preflight_deps():
    from d9c_live_attribution_probe import ExecutionPreflightDeps

    ok = lambda *args, **kwargs: (True, "")
    return ExecutionPreflightDeps(
        check_resources=ok,
        check_closed_closure=ok,
        check_sandbox_config=ok,
        check_no_concurrent_heavy_job=ok,
        check_stripped_env=ok,
    )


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

        def runner(cmd, **kwargs):
            if cmd[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(cmd, stdout=f"{out}\n")
            if cmd[:2] == ["nix", "path-info"]:
                return _completed(
                    cmd,
                    returncode=1,
                    stderr=f"error: path '{out}' is not a valid store path",
                )
            raise AssertionError(cmd)

        result = preflight_probe_output_absent(PINNED_DRV, runner=runner)
        self.assertTrue(result.output_absent_proven)
        self.assertIsNone(result.outcome)

    def test_preflight_output_absent_hold_when_output_present(self) -> None:
        out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"

        def runner(cmd, **kwargs):
            if cmd[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(cmd, stdout=f"{out}\n")
            if cmd[:2] == ["nix", "path-info"]:
                return _completed(cmd, stdout=f"{out}\n")
            raise AssertionError(cmd)

        result = preflight_probe_output_absent(PINNED_DRV, runner=runner)
        self.assertFalse(result.output_absent_proven)
        self.assertEqual(result.outcome, HOLD_OUTPUT_PRESENT)

    def test_preflight_output_absent_inconclusive_on_store_query_failure(self) -> None:
        def runner(cmd, **kwargs):
            return _completed(cmd, returncode=1, stderr="invalid drv")

        result = preflight_probe_output_absent(PINNED_DRV, runner=runner)
        self.assertFalse(result.output_absent_proven)
        self.assertEqual(result.outcome, HOLD_PREFLIGHT_INCONCLUSIVE)

    def test_preflight_launch_hold_without_authorized(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            result = preflight_probe_launch(Path(tmp), self.contract, runner=mock.Mock())
        self.assertEqual(result.launch_decision, HOLD_NO_LAUNCH)
        self.assertEqual(result.client_argv, [])

    def test_preflight_launch_ok_with_authorized_and_absent_output(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            result = preflight_probe_launch(
                evidence, self.contract, runner=_absent_runner()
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

            def runner(cmd, **kwargs):
                if cmd[:3] == ["nix-store", "-q", "--outputs"]:
                    return _completed(cmd, stdout=f"{out}\n")
                if cmd[:2] == ["nix", "path-info"]:
                    return _completed(cmd, stdout=f"{out}\n")
                raise AssertionError(cmd)

            result = preflight_probe_launch(evidence, self.contract, runner=runner)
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
            preflight = preflight_probe_launch(
                evidence, self.contract, runner=_absent_runner()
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
                    runner=mock.Mock(),
                )
            supervise.assert_not_called()
            self.assertTrue(sidecar.is_file())
            data = json.loads(sidecar.read_text(encoding="utf-8"))
            self.assertEqual(data["outcome"], "preflight-hold")

    def test_run_supervised_attribution_probe_delegates_without_nix(self) -> None:
        from types import SimpleNamespace

        fake_result = SimpleNamespace(exit_code=0, stop_reason=None, wall_seconds=0.5)

        def runner(cmd, **kwargs):
            if cmd[:3] == ["nix-store", "-q", "--outputs"]:
                return _completed(
                    cmd,
                    stdout=f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus\n",
                )
            if cmd[:2] == ["nix", "path-info"]:
                out = f"/nix/store/{PINNED_TOKEN}-d9c-attribution-probe-stimulus"
                return _completed(
                    cmd,
                    returncode=1,
                    stderr=f"error: path '{out}' is not a valid store path",
                )
            raise AssertionError(f"unexpected nix invocation: {cmd}")

        supervise = mock.Mock(return_value=fake_result)
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            _write_permitted_execution_review(evidence)
            payload = run_supervised_attribution_probe(
                evidence,
                contract=self.contract,
                supervise=supervise,
                runner=runner,
                execution_preflight_deps=_passing_execution_preflight_deps(),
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
