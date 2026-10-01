#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""093500Z bare-.drv reproducer + active .drv^out launch-boundary gates.

Consumed ``093500Z`` capture facts stay immutable and bare-``.drv`` contracts
remain readable/resolvable. Output-selector enforcement lives on the schema-6
AUTHORIZED preflight / pre-Popen boundary (not generic resolve), so historical
schema<6 fixtures keep loading while authorized active bare installables cannot
launch. Standing/preflight reject bare, empty, wrong, and ``^*`` selectors.
"""
from __future__ import annotations

import hashlib
import json
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from d9c_one_shot_execution_clearance import (  # noqa: E402
    ONE_SHOT_EVIDENCE_ID,
    OneShotClearanceError,
    REQUIRED_DRV_OUTPUT_SELECTOR,
    assert_client_argv_requests_derivation_outputs,
    assert_client_argv_standing_shape,
    client_argv_final_installable,
    nix_installable_is_bare_store_drv,
    parse_drv_output_installable,
)
from d9c_subprocess_budget import BoundedSubprocessResult, PreflightDeadline  # noqa: E402
from d9c_supervision_contract import (  # noqa: E402
    REQUIRED_V6_EXECUTION_EVIDENCE_ID,
    V6_PROBE_CONTRACT,
    d9c_supervision_deadlines_from_probe_contract,
    load_v6_probe_contract,
)
from d9c_live_attribution_probe import (  # noqa: E402
    HOLD_NO_LAUNCH,
    ResolvedProbeContract,
    _assert_schema6_authorized_output_installable,
    _launch_argv_checks,
    preflight_probe_launch,
    resolve_pinned_client_argv,
)

CONSUMED_093500Z = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T093500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
ACTIVE = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T034500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
BOUNDARY_014500Z = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T014500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
DIAG = CONSUMED_093500Z / "fast-client-exit-diagnosis-2026-08-29T012100Z"
RESULT_SHA256 = (
    "b0f6f2fcb1b2479b3d822af3ff99af8663f1e99b6b0d805568ee3a2d9ff51677"
)
BARE_DRV = (
    "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv"
)
OUT_INSTALLABLE = BARE_DRV + "^out"
OUT_PATH = (
    "/nix/store/0sdwkdlnfp62qb9mdz24r0yhxlg7l1d4-d9c-attribution-probe-stimulus"
)
SLICE1 = ROOT / "tests/provenance/test_d9c_p0_slice1_subprocess_deadlines.py"
SLICE1_HASH = "e2822142166eadb3dc463c7b07ab216f9b36f0b9"
INVALIDATED_RESOLVE_LOG = (
    "invalidated-package-make-check-20260829T014325Z-resolve-output-selector.log"
)
INVALIDATED_RESOLVE_MARKER = (
    "invalidated-package-make-check-20260829T014325Z-resolve-output-selector.marker"
)
INVALIDATED_RESOLVE_GATE = (
    "invalidated-gate-package-make-check-20260829T014325Z-resolve-output-selector.json"
)
INVALIDATED_RESOLVE_LOG_SHA256 = (
    "12de2bac7dd21bfc5fb1e50b9ebd55739f93f0f9f0b74c77380199e196ae3052"
)
INVALIDATED_RESOLVE_MARKER_SHA256 = (
    "814a43d959ed14643a4c50094c69aa499d94425141daf494df24c385a9d87b5d"
)

BASE_ARGV = [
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
]


def _sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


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


def _v6_deadline(contract: dict) -> PreflightDeadline:
    return PreflightDeadline.from_deadlines(
        d9c_supervision_deadlines_from_probe_contract(contract),
        started_monotonic=None,
    )


def _resolved_mutated_contract(path: Path, contract: dict) -> ResolvedProbeContract:
    """Write a mutated schema-6 mapping once; bind preflight to those bytes only."""
    raw = (json.dumps(contract, indent=2, sort_keys=True) + "\n").encode("utf-8")
    path.write_bytes(raw)
    return ResolvedProbeContract(
        path=path.resolve(),
        raw_bytes=raw,
        sha256=hashlib.sha256(raw).hexdigest(),
    )


class Preserved093500ZFastExitReproducerTests(unittest.TestCase):
    def test_capture_result_bytes_and_timing_shape(self) -> None:
        result_path = CONSUMED_093500Z / "attribution-probe-result.json"
        self.assertEqual(_sha(result_path), RESULT_SHA256)
        result = json.loads(result_path.read_text(encoding="utf-8"))
        self.assertIs(result["stop_reason"], None)
        self.assertIs(result["supervisor_stop_reason"], None)
        self.assertEqual(result["attribution_worst_state"], "ok")
        self.assertEqual(result["outcome"], "no-builder-window")
        self.assertEqual(result["classification_reason"], "first_poll_unavailable_race")
        self.assertIs(result["first_poll_unavailable_race"], True)
        self.assertEqual(result["polls_while_client_alive"], 1)
        self.assertLess(result["client_exit_elapsed_seconds"], 1.0)
        self.assertEqual((CONSUMED_093500Z / "probe.stdout").read_bytes(), b"")
        self.assertEqual((CONSUMED_093500Z / "probe.stderr").read_bytes(), b"")

    def test_consumed_contract_bare_drv_immutable_readable_not_launchable(self) -> None:
        path = CONSUMED_093500Z / "probe-contract.json"
        contract = json.loads(path.read_text(encoding="utf-8"))
        argv = list(contract["client_argv_exact"])
        self.assertEqual(contract["schema_version"], 6)
        self.assertEqual(
            contract["evidence_id"],
            "2026-08-29T093500Z-0020-rev47-d9c-one-shot-execution-clearance-v5",
        )
        self.assertEqual(argv[-1], BARE_DRV)
        self.assertTrue(nix_installable_is_bare_store_drv(argv[-1]))
        # Historical denied/consumed: load + generic resolve remain OK (read-only).
        _launch_argv_checks(contract, argv)
        resolved = resolve_pinned_client_argv(contract)
        self.assertEqual(resolved[-1], BARE_DRV)
        # Standing clearance shape still refuses bare (cannot regain clearance).
        with self.assertRaises(OneShotClearanceError) as ctx:
            assert_client_argv_standing_shape(argv)
        self.assertIn("bare store .drv", str(ctx.exception))
        # AUTHORIZED preflight still refuses bare before LAUNCH_OK / Popen.
        out = "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus"
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            bound = _resolved_mutated_contract(
                evidence / "probe-contract.json", contract
            )
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out),
            ):
                result = preflight_probe_launch(
                    evidence,
                    bound,
                    preflight_deadline=_v6_deadline(contract),
                )
        self.assertEqual(result.launch_decision, HOLD_NO_LAUNCH)
        self.assertEqual(result.client_argv, [])
        self.assertIn("bare store .drv", result.detail)

    def test_diagnosis_dry_run_contrast_preserved(self) -> None:
        bare = (DIAG / "dry-run-bare-drv.stderr").read_text(encoding="utf-8")
        star = (DIAG / "dry-run-drv-star.stderr").read_text(encoding="utf-8")
        out = (DIAG / "dry-run-drv-out.stderr").read_text(encoding="utf-8")
        self.assertNotIn("this derivation will be built", bare)
        self.assertIn("this derivation will be built", star)
        self.assertIn(BARE_DRV, star)
        self.assertIn("this derivation will be built", out)
        vvv = (DIAG / "nix-build-bare-drv-vvv.stderr").read_text(encoding="utf-8")
        self.assertIn(f"substitution of '{BARE_DRV}'", vvv)
        self.assertNotIn("building '", vvv)
        store = json.loads((DIAG / "store-state-facts.json").read_text(encoding="utf-8"))
        self.assertIs(store["out_path_exists_on_disk"], False)
        self.assertEqual(store["out_path_nix_query_exit"], 1)

    def test_slice1_byte_identical(self) -> None:
        import subprocess

        digest = subprocess.check_output(
            ["git", "hash-object", str(SLICE1)], text=True
        ).strip()
        self.assertEqual(digest, SLICE1_HASH)


class BareDrvInstallableBoundaryTests(unittest.TestCase):
    def test_bare_drv_classified(self) -> None:
        self.assertTrue(nix_installable_is_bare_store_drv(BARE_DRV))

    def test_drv_star_and_out_not_bare(self) -> None:
        self.assertFalse(nix_installable_is_bare_store_drv(BARE_DRV + "^*"))
        self.assertFalse(nix_installable_is_bare_store_drv(OUT_INSTALLABLE))

    def test_output_store_path_not_bare_drv(self) -> None:
        self.assertFalse(nix_installable_is_bare_store_drv(OUT_PATH))

    def test_parse_selectors(self) -> None:
        self.assertEqual(
            parse_drv_output_installable(OUT_INSTALLABLE),
            (BARE_DRV, "out"),
        )
        self.assertEqual(
            parse_drv_output_installable(BARE_DRV + "^*"),
            (BARE_DRV, "*"),
        )
        self.assertEqual(
            parse_drv_output_installable(BARE_DRV + "^"),
            (BARE_DRV, ""),
        )
        self.assertIsNone(parse_drv_output_installable(BARE_DRV))
        self.assertEqual(REQUIRED_DRV_OUTPUT_SELECTOR, "out")


class OutputInstallableLaunchBoundaryTests(unittest.TestCase):
    def test_active_contract_uses_drv_out_and_passes_standing(self) -> None:
        self.assertEqual(ONE_SHOT_EVIDENCE_ID, ACTIVE.name)
        self.assertEqual(REQUIRED_V6_EXECUTION_EVIDENCE_ID, ACTIVE.name)
        self.assertEqual(V6_PROBE_CONTRACT.resolve(), (ACTIVE / "probe-contract.json").resolve())
        contract = load_v6_probe_contract()
        argv = list(contract["client_argv_exact"])
        self.assertEqual(client_argv_final_installable(argv), OUT_INSTALLABLE)
        assert_client_argv_requests_derivation_outputs(argv)
        assert_client_argv_standing_shape(argv)
        _launch_argv_checks(contract, argv)
        resolved = resolve_pinned_client_argv(contract)
        self.assertEqual(resolved[-1], OUT_INSTALLABLE)

    def test_generic_launch_argv_checks_do_not_reject_bare(self) -> None:
        """Regression: output selector must not live in generic resolve checks."""
        contract = load_v6_probe_contract()
        _launch_argv_checks(contract, BASE_ARGV + [BARE_DRV])

    def test_out_accepted_bare_rejected(self) -> None:
        assert_client_argv_requests_derivation_outputs(BASE_ARGV + [OUT_INSTALLABLE])
        with self.assertRaises(OneShotClearanceError) as ctx:
            assert_client_argv_requests_derivation_outputs(BASE_ARGV + [BARE_DRV])
        self.assertIn("bare store .drv", str(ctx.exception))

    def test_empty_selector_rejected(self) -> None:
        with self.assertRaises(OneShotClearanceError) as ctx:
            assert_client_argv_requests_derivation_outputs(BASE_ARGV + [BARE_DRV + "^"])
        self.assertIn("empty output selector", str(ctx.exception))

    def test_wrong_selector_rejected(self) -> None:
        with self.assertRaises(OneShotClearanceError) as ctx:
            assert_client_argv_requests_derivation_outputs(
                BASE_ARGV + [BARE_DRV + "^bin"]
            )
        self.assertIn("^out", str(ctx.exception))
        self.assertIn("bin", str(ctx.exception))

    def test_star_multi_output_boundary_rejected_for_standing(self) -> None:
        """Single-output stimulus standing form is ^out; ^* is not accepted."""
        with self.assertRaises(OneShotClearanceError) as ctx:
            assert_client_argv_requests_derivation_outputs(BASE_ARGV + [BARE_DRV + "^*"])
        detail = str(ctx.exception)
        self.assertIn("^out", detail)
        self.assertIn("*", detail)

    def test_authorized_active_bare_drv_refused_before_launch_ok(self) -> None:
        contract = json.loads(json.dumps(load_v6_probe_contract()))
        contract["client_argv_exact"] = list(BASE_ARGV) + [BARE_DRV]
        out = "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus"
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            bound = _resolved_mutated_contract(
                evidence / "probe-contract.json", contract
            )
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out),
            ):
                result = preflight_probe_launch(
                    evidence,
                    bound,
                    preflight_deadline=_v6_deadline(contract),
                )
        self.assertEqual(result.launch_decision, HOLD_NO_LAUNCH)
        self.assertEqual(result.client_argv, [])
        self.assertIn("bare store .drv", result.detail)

    def test_authorized_active_drv_out_passes_preflight_launch(self) -> None:
        contract = load_v6_probe_contract()
        out = "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus"
        with tempfile.TemporaryDirectory() as tmp:
            evidence = Path(tmp)
            _write_authorized_gate(evidence)
            with mock.patch(
                "d9c_subprocess_budget.run_preflight_subprocess",
                side_effect=_absent_preflight_side_effect(out),
            ):
                result = preflight_probe_launch(
                    evidence,
                    contract,
                    preflight_deadline=_v6_deadline(contract),
                )
        self.assertEqual(result.launch_decision, "LAUNCH_OK")
        self.assertEqual(result.client_argv[-1], OUT_INSTALLABLE)

    def test_authorized_active_star_and_empty_refused_before_launch_ok(self) -> None:
        base = json.loads(json.dumps(load_v6_probe_contract()))
        out = "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus"
        for installable, needle in (
            (BARE_DRV + "^*", "*"),
            (BARE_DRV + "^", "empty output selector"),
            (BARE_DRV + "^bin", "bin"),
        ):
            contract = json.loads(json.dumps(base))
            contract["client_argv_exact"] = list(BASE_ARGV) + [installable]
            with tempfile.TemporaryDirectory() as tmp:
                evidence = Path(tmp)
                _write_authorized_gate(evidence)
                bound = _resolved_mutated_contract(
                    evidence / "probe-contract.json", contract
                )
                with mock.patch(
                    "d9c_subprocess_budget.run_preflight_subprocess",
                    side_effect=_absent_preflight_side_effect(out),
                ):
                    result = preflight_probe_launch(
                        evidence,
                        bound,
                        preflight_deadline=_v6_deadline(contract),
                    )
            self.assertEqual(result.launch_decision, HOLD_NO_LAUNCH, installable)
            self.assertEqual(result.client_argv, [])
            self.assertIn(needle, result.detail)

    def test_schema6_pre_popen_helper_matches_exact_out_policy(self) -> None:
        _assert_schema6_authorized_output_installable(BASE_ARGV + [OUT_INSTALLABLE])
        with self.assertRaises(ValueError) as ctx:
            _assert_schema6_authorized_output_installable(BASE_ARGV + [BARE_DRV])
        self.assertIn("bare store .drv", str(ctx.exception))


class ResolveOutputSelectorRegressionGateTests(unittest.TestCase):
    def test_preserved_014325Z_make_check_log_and_marker(self) -> None:
        gate = json.loads((BOUNDARY_014500Z / INVALIDATED_RESOLVE_GATE).read_text(encoding="utf-8"))
        self.assertEqual(gate["final_markers"], ["CHECK:2"])
        self.assertEqual(gate["error_count"], 20)
        self.assertEqual(gate["exit_code"], 2)
        self.assertIs(gate["usable_as_gate"], False)
        self.assertIs(gate["live_probe_permitted"], False)
        log_path = BOUNDARY_014500Z / gate["log_path"]
        marker_path = BOUNDARY_014500Z / gate["marker_path"]
        self.assertEqual(log_path.name, INVALIDATED_RESOLVE_LOG)
        self.assertEqual(marker_path.name, INVALIDATED_RESOLVE_MARKER)
        self.assertEqual(_sha(log_path), INVALIDATED_RESOLVE_LOG_SHA256)
        self.assertEqual(_sha(marker_path), INVALIDATED_RESOLVE_MARKER_SHA256)
        self.assertEqual(_sha(log_path), gate["log_sha256"])
        self.assertEqual(_sha(marker_path), gate["marker_sha256"])
        text = log_path.read_text(encoding="utf-8", errors="replace")
        self.assertIn("FAILED (errors=20)", text)
        self.assertTrue(text.rstrip().endswith("CHECK:2"))
        self.assertIn("resolve_pinned_client_argv", text)
        self.assertIn("assert_client_argv_requests_derivation_outputs", text)
        self.assertIn("bare store .drv path", text)


if __name__ == "__main__":
    unittest.main()
