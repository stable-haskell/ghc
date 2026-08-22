#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-CABAL-SYNTAX capture proposal tests (fail-first on live).

After install abi-hash wire (630000Z/m9cw7y7s): Cabal-syntax host rebuild
Cabal-7125. 660000Z capture wire completed; live enablement removed.
Proposed enablement + flake round-trip guard for future slices.
"""
from __future__ import annotations

import hashlib
import json
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE_NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
LIVE_HELPER = ROOT / "nix/optp_out_stable.py"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T640000Z-0020-p-det-optp-stage2-cabal-syntax-capture-proposal"
)
WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T630000Z-0020-p-det-optp-stage2-base-install-abi-hash-wire"
)
INSTALL_CAPTURE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-22T600000Z-0020-p-det-optp-stage2-base-install-capture-wire"
)
PROPOSED_NIX = EV / "proposed_native_ghc.nix"
FLAKE_FRAGMENT = EV / "proposed_flake_packages.fragment"
FLAKE_GOLDEN = EV / "flake_after_enablement_removal.nix"
WIRE_LOG = WIRE / "nix-build.log"
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
PROPOSED_NIX_SHA = (
    "daf263540471b431a09c8d16ff801e29d5c8cf42c3371b9363b7f1c0ee3e303f"
)
WIRE_LOG_SHA = (
    "0ec35d5b3265b5341d043489b9e55ab071debd493340e9cdc3cd15ee0246eb50"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def native_ghc_call_block(flake: str) -> str:
    match = re.search(
        r"native-ghc = pkgs\.callPackage \./nix/native-ghc\.nix \{.*?\n          \};",
        flake,
        re.S,
    )
    if not match:
        raise AssertionError("native-ghc callPackage block not found")
    return match.group(0)


def insert_capture_fragment(flake: str, fragment: str) -> str:
    needle = "          };\n          ghc-hackage-offline-tarballs"
    if needle not in flake:
        raise AssertionError("flake insert anchor missing")
    frag = fragment.rstrip("\n")
    if not frag.endswith(";"):
        raise AssertionError("fragment must end with semicolon")
    return flake.replace(
        needle,
        "          };\n" + frag + "\n          ghc-hackage-offline-tarballs",
        1,
    )


def remove_capture_fragment(flake: str) -> str:
    pattern = (
        r"\n          native-ghc-capture = pkgs\.callPackage \./nix/native-ghc\.nix \{"
        r".*?\n          \};"
    )
    out, n = re.subn(pattern, "", flake, count=1, flags=re.S)
    if n != 1:
        raise AssertionError(f"expected one capture block removal, got {n}")
    return out


class CabalSyntaxCapturePinTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.flake_golden_sha = _sha256(FLAKE_GOLDEN)

    def test_pins(self) -> None:
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(PROPOSED_NIX), PROPOSED_NIX_SHA)
        self.assertEqual(_sha256(WIRE_LOG), WIRE_LOG_SHA)
        self.assertEqual(_sha256(FLAKE), self.flake_golden_sha)
        self.assertEqual(_sha256(FLAKE_GOLDEN), self.flake_golden_sha)


class CabalSyntaxCaptureFailFirstLiveTests(unittest.TestCase):
    def test_live_no_capture_enablement(self) -> None:
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        text = LIVE_NIX.read_text(encoding="utf-8")
        self.assertNotIn("optpCaptureBuild", text)
        flake = FLAKE.read_text(encoding="utf-8")
        self.assertNotIn("native-ghc-capture", flake)
        self.assertNotIn("optpCaptureBuild", native_ghc_call_block(flake))

    def test_live_flake_metadata_evaluates(self) -> None:
        proc = subprocess.run(
            ["nix", "flake", "metadata", str(ROOT), "--offline"],
            cwd=str(ROOT),
            capture_output=True,
            text=True,
        )
        self.assertEqual(
            proc.returncode,
            0,
            msg=proc.stderr or proc.stdout,
        )

    def test_live_helper_unchanged(self) -> None:
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)
        self.assertIn(
            "is_cabal_library_abi_hash_install_optp_probe",
            LIVE_HELPER.read_text(encoding="utf-8"),
        )


class CabalSyntaxWireLogTests(unittest.TestCase):
    def test_630000z_base_completed_cabal_syntax_failed(self) -> None:
        log = WIRE_LOG.read_text(encoding="utf-8")
        self.assertIn("Completed    base-4.22.0.0 (lib)", log)
        self.assertIn("Starting     Cabal-syntax-3.17.0.0 (lib)", log)
        self.assertIn("Error: [Cabal-7125]", log)
        self.assertIn("Failed to build host:Cabal-syntax-3.17.0.0", log)
        self.assertNotIn("OptPArgvCapture", log)
        self.assertNotIn("OptPOutStableError", log)

    def test_distinct_from_install_capture(self) -> None:
        cap = (
            INSTALL_CAPTURE / "captured/base-install-optp-argv-capture.txt"
        ).read_text(encoding="utf-8")
        self.assertIn("modes=--abi-hash", cap)
        self.assertIn("err=missing-source", cap)
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["base_install_completed"])
        self.assertFalse(m["base_optp_error"])


class CabalSyntaxCaptureProposedEnablementTests(unittest.TestCase):
    def test_proposed_nix_exports_capture_when_true(self) -> None:
        text = PROPOSED_NIX.read_text(encoding="utf-8")
        self.assertIn("optpCaptureBuild ? false", text)
        self.assertIn("GHC_JVM_OPTP_CAPTURE=1", text)
        self.assertIn("optpCaptureEnv", text)
        self.assertIn("de900dd4", text)

    def test_proposed_nix_only_differs_by_capture_hunks(self) -> None:
        live = LIVE_NIX.read_text(encoding="utf-8")
        prop = PROPOSED_NIX.read_text(encoding="utf-8")
        self.assertIn("optpCaptureBuild", prop)
        self.assertNotIn("optpCaptureBuild", live)
        self.assertIn("inherit optpCaptureBuild", prop)

    def test_flake_fragment_scoped_to_capture_output(self) -> None:
        frag = FLAKE_FRAGMENT.read_text(encoding="utf-8")
        self.assertIn("native-ghc-capture", frag)
        self.assertIn("optpCaptureBuild = true", frag)
        self.assertNotIn("native-ghc =", frag)

    def test_proposal_requires_650000z_may_before_wire(self) -> None:
        prop = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("650000Z", prop)
        self.assertIn("not wired", prop.lower())


class FlakeEnablementRemovalGuardTests(unittest.TestCase):
    def test_fragment_round_trip_matches_golden(self) -> None:
        live = FLAKE.read_text(encoding="utf-8")
        golden = FLAKE_GOLDEN.read_text(encoding="utf-8")
        frag = FLAKE_FRAGMENT.read_text(encoding="utf-8")
        with_capture = insert_capture_fragment(live, frag)
        self.assertIn("native-ghc-capture", with_capture)
        removed = remove_capture_fragment(with_capture)
        self.assertNotIn("native-ghc-capture", removed)
        self.assertEqual(removed, golden)
        self.assertEqual(removed, live)

    def test_round_trip_flake_metadata_offline(self) -> None:
        import tempfile

        live = FLAKE.read_text(encoding="utf-8")
        frag = FLAKE_FRAGMENT.read_text(encoding="utf-8")
        removed = remove_capture_fragment(insert_capture_fragment(live, frag))
        with tempfile.TemporaryDirectory(prefix="flake-cabal-syntax-") as td:
            path = Path(td) / "flake.nix"
            path.write_text(removed, encoding="utf-8")
            proc = subprocess.run(
                ["nix", "flake", "metadata", f"path:{td}", "--offline"],
                capture_output=True,
                text=True,
            )
            self.assertEqual(proc.returncode, 0, msg=proc.stderr or proc.stdout)

    def test_stray_brace_regression_documented(self) -> None:
        doc = (EV / "flake_enablement_removal.md").read_text(encoding="utf-8")
        self.assertIn("08baff5", doc)
        self.assertIn("stray", doc.lower())


class CabalSyntaxCaptureBoundaryTests(unittest.TestCase):
    def test_proposed_does_not_edit_helper(self) -> None:
        self.assertNotEqual(_sha256(PROPOSED_NIX), _sha256(LIVE_HELPER))

    def test_wire_measurements_pinned(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["optp_argv_capture_in_parent_log"])
        self.assertEqual(m["proposed_nix_sha256"], PROPOSED_NIX_SHA)
        self.assertEqual(m["live_helper_sha256"], LIVE_HELPER_SHA)


if __name__ == "__main__":
    unittest.main()
