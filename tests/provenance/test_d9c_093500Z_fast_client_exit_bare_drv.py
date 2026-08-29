#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""093500Z fast client exit: preserve reproducer + bare-.drv installable gates.

Failing-first: the active contract still ends with a bare store ``.drv`` path.
``assert_client_argv_requests_derivation_outputs`` must reject that shape until
a fix is accepted. No live retry from these tests.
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
    OneShotClearanceError,
    assert_client_argv_requests_derivation_outputs,
    assert_client_argv_standing_shape,
    client_argv_final_installable,
    nix_installable_is_bare_store_drv,
)

EVIDENCE = (
    ROOT
    / "oracle/0001/evidence"
    / "2026-08-29T093500Z-0020-rev47-d9c-one-shot-execution-clearance-v5"
)
DIAG = EVIDENCE / "fast-client-exit-diagnosis-2026-08-29T012100Z"
RESULT_SHA256 = (
    "b0f6f2fcb1b2479b3d822af3ff99af8663f1e99b6b0d805568ee3a2d9ff51677"
)
BARE_DRV = (
    "/nix/store/gskyp8xbzsc827h12b4knl9rkbvr89w6-d9c-attribution-probe-stimulus.drv"
)
OUT_PATH = (
    "/nix/store/0sdwkdlnfp62qb9mdz24r0yhxlg7l1d4-d9c-attribution-probe-stimulus"
)
SLICE1 = ROOT / "tests/provenance/test_d9c_p0_slice1_subprocess_deadlines.py"
SLICE1_HASH = "602d20cad31cc85ea269863a8a9f24b5a34a7857"


def _sha(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class Preserved093500ZFastExitReproducerTests(unittest.TestCase):
    def test_capture_result_bytes_and_timing_shape(self) -> None:
        result_path = EVIDENCE / "attribution-probe-result.json"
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
        self.assertEqual((EVIDENCE / "probe.stdout").read_bytes(), b"")
        self.assertEqual((EVIDENCE / "probe.stderr").read_bytes(), b"")

    def test_contract_argv_ends_with_bare_drv_reproducer(self) -> None:
        contract = json.loads(
            (EVIDENCE / "probe-contract.json").read_text(encoding="utf-8")
        )
        argv = list(contract["client_argv_exact"])
        self.assertEqual(argv[-1], BARE_DRV)
        self.assertTrue(nix_installable_is_bare_store_drv(argv[-1]))
        # Existing standing-shape checks still pass (offline/jobs/cores/no-rebuild).
        assert_client_argv_standing_shape(argv)

    def test_diagnosis_dry_run_contrast_preserved(self) -> None:
        bare = (DIAG / "dry-run-bare-drv.stderr").read_text(encoding="utf-8")
        star = (DIAG / "dry-run-drv-star.stderr").read_text(encoding="utf-8")
        out = (DIAG / "dry-run-drv-out.stderr").read_text(encoding="utf-8")
        self.assertNotIn("this derivation will be built", bare)
        self.assertIn("this derivation will be built", star)
        self.assertIn(BARE_DRV, star)
        self.assertIn("this derivation will be built", out)
        vvv = (DIAG / "nix-build-bare-drv-vvv.stderr").read_text(encoding="utf-8")
        self.assertIn(
            "substitution of "
            f"'{BARE_DRV}'",
            vvv,
        )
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

    def test_drv_star_not_bare(self) -> None:
        self.assertFalse(nix_installable_is_bare_store_drv(BARE_DRV + "^*"))

    def test_drv_out_not_bare(self) -> None:
        self.assertFalse(nix_installable_is_bare_store_drv(BARE_DRV + "^out"))

    def test_output_store_path_not_bare_drv(self) -> None:
        self.assertFalse(nix_installable_is_bare_store_drv(OUT_PATH))

    def test_empty_and_caret_edge(self) -> None:
        self.assertFalse(nix_installable_is_bare_store_drv(""))
        self.assertFalse(nix_installable_is_bare_store_drv("foo.drv^"))
        self.assertFalse(nix_installable_is_bare_store_drv("not-a-drv"))


class FailingFirstOutputInstallableRequirementTests(unittest.TestCase):
    def test_active_contract_must_request_derivation_outputs(self) -> None:
        """RED until client_argv_exact uses an output installable (.drv^* / ^out)."""
        contract = json.loads(
            (EVIDENCE / "probe-contract.json").read_text(encoding="utf-8")
        )
        argv = list(contract["client_argv_exact"])
        self.assertEqual(client_argv_final_installable(argv), BARE_DRV)
        # Desired post-fix invariant: standing probe argv realises outputs.
        try:
            assert_client_argv_requests_derivation_outputs(argv)
        except OneShotClearanceError as exc:
            self.fail(f"RED until output installable fix: {exc}")

    def test_helper_rejects_bare_drv_and_accepts_selectors(self) -> None:
        with self.assertRaises(OneShotClearanceError) as ctx:
            assert_client_argv_requests_derivation_outputs(
                ["nix", "build", "--offline", BARE_DRV]
            )
        self.assertIn("bare store .drv", str(ctx.exception))
        base = [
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
        for suffix in (BARE_DRV + "^*", BARE_DRV + "^out"):
            assert_client_argv_requests_derivation_outputs(base + [suffix])


if __name__ == "__main__":
    unittest.main()
