#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-STAGE2-BASE-INSTALL capture proposal tests (fail-first on live).

After base semantic wire partial success (530000Z/pgcg3a3n): install-step
OptPOutStableError unknown argv. Proposed 420000Z-class enablement for one
capture build. Not wired. Flake round-trip + eval guard.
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
    "oracle/0001/evidence/2026-08-22T540000Z-0020-p-det-optp-stage2-base-install-capture-proposal"
)
WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T530000Z-0020-p-det-optp-stage2-base-semantic-wire"
)
INSTALL_WIRE = ROOT / (
    "oracle/0001/evidence/2026-08-22T600000Z-0020-p-det-optp-stage2-base-install-capture-wire"
)
CONFIGURE_CAPTURE = ROOT / (
    "oracle/0001/evidence/2026-08-22T500000Z-0020-p-det-optp-stage2-base-capture-wire"
)
PROPOSED_NIX = EV / "proposed_native_ghc.nix"
FLAKE_FRAGMENT = EV / "proposed_flake_packages.fragment"
FLAKE_GOLDEN = EV / "flake_after_enablement_removal.nix"
BASE_LOG = WIRE / "captured/pgcg3a3n/stage2-cabal-logs/base-4.22.0.0.log"
PROPOSAL_PARENT_HELPER_SHA = (
    "8c4fb4f12fa98b1359576fc93ad782436376ae9cf5786a1954d9753f91376f84"
)
CURRENT_LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
PROPOSED_NIX_SHA = (
    "e9e2ad48070fbc9a142735c071244a69b935842b6f67ad5c4e0c660867d6e958"
)
BASE_LOG_SHA = (
    "e4cf3c22b2aebe97738f36671ef04094ba3ad81f46596557e4dbda77709756b8"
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


class BaseInstallCapturePinTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.flake_golden_sha = _sha256(FLAKE_GOLDEN)

    def test_pins(self) -> None:
        self.assertEqual(_sha256(LIVE_HELPER), CURRENT_LIVE_HELPER_SHA)
        self.assertNotEqual(_sha256(LIVE_HELPER), PROPOSAL_PARENT_HELPER_SHA)
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(PROPOSED_NIX), PROPOSED_NIX_SHA)
        self.assertEqual(_sha256(BASE_LOG), BASE_LOG_SHA)
        self.assertEqual(_sha256(FLAKE), self.flake_golden_sha)
        self.assertEqual(_sha256(FLAKE_GOLDEN), self.flake_golden_sha)


class BaseInstallCaptureFailFirstLiveTests(unittest.TestCase):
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


class BaseInstallPgcg3a3nLogTests(unittest.TestCase):
    def test_base_install_partial_no_capture_line(self) -> None:
        base = BASE_LOG.read_text(encoding="utf-8")
        self.assertIn("Configuring library for base-4.22.0.0", base)
        self.assertIn("[241 of 241] Compiling Unsafe.Coerce", base)
        self.assertIn("Installing library in", base)
        self.assertNotIn("OptPOutStableError", base)
        self.assertNotIn("OptPArgvCapture", base)

    def test_distinct_from_configure_capture(self) -> None:
        cap = CONFIGURE_CAPTURE / "captured/base-optp-argv-capture.txt"
        self.assertTrue(cap.is_file())
        self.assertIn("err=missing-source", cap.read_text(encoding="utf-8"))
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["base_modules_compiled"], 241)
        self.assertFalse(m["base_configure_optp_error"])


class BaseInstallCaptureProposedEnablementTests(unittest.TestCase):
    def test_proposed_nix_exports_capture_when_true(self) -> None:
        text = PROPOSED_NIX.read_text(encoding="utf-8")
        self.assertIn("optpCaptureBuild ? false", text)
        self.assertIn("GHC_JVM_OPTP_CAPTURE=1", text)
        self.assertIn("optpCaptureEnv", text)

    def test_flake_fragment_scoped_to_capture_output(self) -> None:
        frag = FLAKE_FRAGMENT.read_text(encoding="utf-8")
        self.assertIn("native-ghc-capture", frag)
        self.assertIn("optpCaptureBuild = true", frag)
        self.assertNotIn("native-ghc =", frag)

    def test_proposal_requires_review_196_before_wire(self) -> None:
        prop = (EV / "proposal.md").read_text(encoding="utf-8")
        self.assertIn("review-196", prop)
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
        with tempfile.TemporaryDirectory(prefix="flake-roundtrip-") as td:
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


class BaseInstallCaptureWireEvidenceTests(unittest.TestCase):
    def test_install_capture_abi_hash_distinct_from_configure(self) -> None:
        cap = (
            INSTALL_WIRE / "captured/base-install-optp-argv-capture.txt"
        ).read_text(encoding="utf-8")
        self.assertIn("modes=--abi-hash", cap)
        self.assertIn("leftover=236", cap)
        self.assertIn("err=missing-source", cap)
        configure = (
            CONFIGURE_CAPTURE / "captured/base-optp-argv-capture.txt"
        ).read_text(encoding="utf-8")
        self.assertIn("modes=--make", configure)
        self.assertIn("leftover=241", configure)
        m = json.loads((INSTALL_WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertEqual(m["base_modules_compiled"], 241)
        self.assertFalse(m["semantic_fix_known"])


if __name__ == "__main__":
    unittest.main()
