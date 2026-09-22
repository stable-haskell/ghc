#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Recipe tests: d9c-attribution-probe-stimulus flake wiring (no nix build)."""
from __future__ import annotations

import json
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FLAKE = ROOT / "flake.nix"
STIMULUS_NIX = ROOT / "nix/d9c-attribution-probe-stimulus.nix"
PROBE_CONTRACT = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-27T061000Z-0020-rev47-d9c-live-attribution-probe-contract-v3/probe-contract.json"
)
REV47_DRV = (
    "/nix/store/c6x86xrqcx6f5sdcdcwyzcmk8phsy82i-ghc-jvm-native-oracle-9.14.drv"
)


class D9cAttributionProbeStimulusRecipeTests(unittest.TestCase):
    def test_stimulus_nix_sleep_45_and_output(self) -> None:
        text = STIMULUS_NIX.read_text(encoding="utf-8")
        self.assertIn('runCommand "d9c-attribution-probe-stimulus"', text)
        self.assertIn("sleep 45", text)
        self.assertIn("probe-stimulus.txt", text)
        self.assertNotIn("./nix/native-ghc.nix", text)
        self.assertNotIn("callPackage ./nix/native-ghc", text)

    def test_flake_exposes_d9c_attribution_probe_stimulus(self) -> None:
        flake = FLAKE.read_text(encoding="utf-8")
        self.assertIn("d9c-attribution-probe-stimulus = pkgs.callPackage", flake)
        self.assertIn("./nix/d9c-attribution-probe-stimulus.nix", flake)

    def test_probe_contract_pins_evaluated_drv_path(self) -> None:
        contract = json.loads(PROBE_CONTRACT.read_text(encoding="utf-8"))
        stim = contract["stimulus_derivation"]
        self.assertRegex(
            stim["pinned_drv_path"],
            r"^/nix/store/[0-9a-z]{32}-d9c-attribution-probe-stimulus\.drv$",
        )
        self.assertEqual(stim["pinned_drv_token"], stim["pinned_drv_path"].split("/")[3].split("-", 1)[0])
        self.assertNotIn(REV47_DRV, json.dumps(contract["client_argv_exact"]))

    def test_eval_drv_path_matches_contract_pin(self) -> None:
        proc = subprocess.run(
            ["nix", "eval", "--raw", ".#d9c-attribution-probe-stimulus.drvPath"],
            cwd=ROOT,
            capture_output=True,
            text=True,
        )
        if proc.returncode != 0 and "not tracked by Git" in (proc.stderr or ""):
            self.skipTest("flake eval requires git-tracked nix files")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        contract = json.loads(PROBE_CONTRACT.read_text(encoding="utf-8"))
        self.assertEqual(proc.stdout.strip(), contract["stimulus_derivation"]["pinned_drv_path"])

    def test_pinned_stimulus_drv_present_in_local_store(self) -> None:
        """Unmocked store presence guard (WAVE0-CLOSE SG-5 / attempt-7 flake).

        Reachable from ``d9c-attribution-probe-check``. Fails when the pinned
        stimulus ``.drv`` is GC-collected and unrealised. Root it under
        ``.gcroots/d9c-attribution-probe-stimulus``.
        """
        contract = json.loads(PROBE_CONTRACT.read_text(encoding="utf-8"))
        drv = Path(contract["stimulus_derivation"]["pinned_drv_path"])
        self.assertTrue(
            drv.is_file(),
            f"pinned stimulus.drv absent from store (re-realise + root): {drv}",
        )
        proc = subprocess.run(
            ["nix-store", "-q", "--hash", str(drv)],
            capture_output=True,
            text=True,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue((proc.stdout or "").strip())

    def test_stimulus_recipe_does_not_reference_rev47(self) -> None:
        text = STIMULUS_NIX.read_text(encoding="utf-8")
        self.assertNotIn("./nix/native-ghc.nix", text)
        self.assertNotIn("native-ghc =", text)
        stim_line = FLAKE.read_text(encoding="utf-8").splitlines()
        probe_lines = [line for line in stim_line if "d9c-attribution-probe-stimulus" in line]
        self.assertEqual(len(probe_lines), 1)
        self.assertIn("d9c-attribution-probe-stimulus.nix", probe_lines[0])
        self.assertNotIn("native-ghc.nix", probe_lines[0])


if __name__ == "__main__":
    unittest.main()
