#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""093500Z bare-.drv reproducer + active .drv^out standing installable gates.

Consumed ``093500Z`` capture facts stay immutable. Active V6/one-shot binding
uses ``.drv^out``. Standing/preflight reject bare, empty, wrong, and ``^*``
selectors so a bare ``.drv`` cannot regain clearance.
"""
from __future__ import annotations

import hashlib
import json
import sys
import unittest
from pathlib import Path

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
from d9c_supervision_contract import (  # noqa: E402
    REQUIRED_V6_EXECUTION_EVIDENCE_ID,
    V6_PROBE_CONTRACT,
    load_v6_probe_contract,
)
from d9c_live_attribution_probe import (  # noqa: E402
    _launch_argv_checks,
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
SLICE1_HASH = "602d20cad31cc85ea269863a8a9f24b5a34a7857"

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

    def test_consumed_contract_bare_drv_immutable_and_fail_closed(self) -> None:
        contract = json.loads(
            (CONSUMED_093500Z / "probe-contract.json").read_text(encoding="utf-8")
        )
        argv = list(contract["client_argv_exact"])
        self.assertEqual(argv[-1], BARE_DRV)
        self.assertTrue(nix_installable_is_bare_store_drv(argv[-1]))
        # After the standing wire-up, bare .drv cannot pass standing shape.
        with self.assertRaises(OneShotClearanceError) as ctx:
            assert_client_argv_standing_shape(argv)
        self.assertIn("bare store .drv", str(ctx.exception))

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


class OutputInstallableStandingRequirementTests(unittest.TestCase):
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

    def test_preflight_launch_checks_reject_bare(self) -> None:
        contract = load_v6_probe_contract()
        with self.assertRaises(ValueError) as ctx:
            _launch_argv_checks(contract, BASE_ARGV + [BARE_DRV])
        self.assertIn("bare store .drv", str(ctx.exception))


if __name__ == "__main__":
    unittest.main()
