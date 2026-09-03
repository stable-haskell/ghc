# SPDX-License-Identifier: Apache-2.0
"""The manifest's drv-derived inputs must describe the drv it binds.

Goal 0020's manifest was rebound to a reproducible artifact on 2026-09-03,
but four `inputs` entries kept the superseded binding's values, so the
manifest transiently described two derivations at once: top-level
nix_derivation/nix_output_path/binary_sha256 named the new artifact while
derivation-hash, drv-file-sha256, output-nar and runtime-closure-fingerprint
still named the old one. `make native-ghc-provenance` passed throughout,
because the verifier checked none of those entries.

These two are checkable without a build: both are pure functions of the drv
file that nix_derivation names. Found by adversarial review, not by a gate.
"""
from __future__ import annotations

import hashlib
import json
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
MANIFEST = ROOT / "artifacts" / "native-ghc" / "manifest.json"


def _inputs(m: dict) -> dict[str, str]:
    return {e["id"]: e["identity"] for e in m["inputs"]}


class ManifestInputsMatchLiveDrvTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.m = json.loads(MANIFEST.read_text(encoding="utf-8"))
        cls.drv = Path(cls.m["nix_derivation"])

    def test_manifest_exists_and_names_a_drv(self) -> None:
        self.assertTrue(MANIFEST.is_file())
        self.assertTrue(str(self.drv).endswith(".drv"))

    def test_drv_file_sha256_matches_the_bound_drv(self) -> None:
        if not self.drv.is_file():
            self.skipTest(f"bound drv not in store: {self.drv}")
        actual = hashlib.sha256(self.drv.read_bytes()).hexdigest()
        self.assertEqual(
            _inputs(self.m).get("drv-file-sha256"),
            actual,
            "inputs['drv-file-sha256'] does not hash the drv named by "
            "nix_derivation -- the manifest describes two derivations.",
        )

    def test_derivation_hash_matches_the_bound_drv(self) -> None:
        if not self.drv.is_file():
            self.skipTest(f"bound drv not in store: {self.drv}")
        p = subprocess.run(
            ["nix-store", "-q", "--hash", str(self.drv)],
            capture_output=True, text=True,
        )
        if p.returncode != 0:
            self.skipTest(f"nix-store unavailable: {p.stderr.strip()[:80]}")
        self.assertEqual(
            _inputs(self.m).get("derivation-hash"),
            p.stdout.strip(),
            "inputs['derivation-hash'] is not the live hash of the bound drv.",
        )

    def test_superseded_binding_is_recorded_not_dropped(self) -> None:
        sup = self.m.get("reproducibility", {}).get("supersedes", {})
        self.assertTrue(
            any(k.startswith("inputs_") for k in sup),
            "the previous inputs identities must be preserved under "
            "reproducibility.supersedes, not silently overwritten",
        )


if __name__ == "__main__":
    unittest.main()
