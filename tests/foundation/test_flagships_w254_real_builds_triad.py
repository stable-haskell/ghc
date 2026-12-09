# SPDX-License-Identifier: Apache-2.0
"""w254 flagship real-builds triad: linux-9, Hadrian-free, FFI-004, honest BLOCKED.

``+`` legs verify ``--dry-run`` planning (zero builds, zero writes),
the Hermetic Linux x86_64 (``x86_64-linux-9``) store-discovery
contract (hash-agnostic globs, no hardcoded ``/nix/store`` hashes),
and existing receipt schema validation (or a live ``alex`` build when
a toolchain + offline store are realized).

``-`` legs verify the ``INV-FFI-004`` crypto refusal (stock nixpkgs
``libsodium`` never backs ``cardano-node``), the Hadrian-free guard,
and honest ``MISSING_OFFLINE_SOURCE`` / ``BLOCKED`` status instead of
toy-probe substitution (``INV-TEST-004``).

Regression legs pin the CLI contract and the stable blocker codes.
"""
from __future__ import annotations

import copy
import io
import json
import re
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_real_builds as R  # noqa: E402


def _receipt_candidates() -> list[Path]:
    return [
        ROOT / "docs" / "reports" / "flagship-real-builds.json",
        ROOT / "docs" / "reports" / "flagship-real-builds-receipt.json",
    ]


class TestW254Positive(unittest.TestCase):
    def test_dry_run_returns_zero_and_writes_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "receipts.json"
            status = Path(tmp) / "status.json"
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = R.main(["--check", "--dry-run", "--app", "alex",
                             "--json", str(out), "--status", str(status)])
            self.assertEqual(rc, 0)
            self.assertFalse(out.exists())
            self.assertFalse(status.exists())
            plan = json.loads(buf.getvalue())
            self.assertTrue(plan["dry_run"])
            self.assertEqual(plan["apps"], ["alex"])
            self.assertEqual(plan["phase"], "full-upstream-build")

    def test_dry_run_plan_contract(self) -> None:
        plan = R.dry_run_plan(["alex", "hscolour"])
        self.assertIn("Hadrian", plan["build_system"])
        self.assertIn("hadrian-free", plan["build_system"].lower())
        self.assertEqual(plan["linux_builder"], "x86_64-linux-9")
        self.assertTrue(plan["host_platform"])
        self.assertIn("alex", plan["sources"])
        # hscolour has no offline source: honest missing plan, and the
        # canonical code validates downstream.
        self.assertEqual(plan["sources"]["hscolour"]["kind"], "missing")
        self.assertEqual(plan["sources"]["hscolour"]["blocker"],
                         R.BLOCKER_MISSING_SOURCE)

    def test_linux9_store_discovery_is_hash_agnostic(self) -> None:
        fake_store = [
            "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-ghc-9.14.1/bin/ghc",
            "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-ghc-9.14.1/bin/ghc",
        ]

        def _fake_glob(pattern: str) -> list[str]:
            if pattern.startswith("/nix/store/*-ghc-"):
                return list(fake_store)
            return []

        with mock.patch.object(R.glob, "glob", side_effect=_fake_glob), \
             mock.patch.object(R.os.path, "expanduser",
                               return_value="/nonexistent"), \
             mock.patch.object(R.shutil, "which", return_value=None):
            cands = R.store_ghc_candidates()
            self.assertEqual(cands, sorted(fake_store))

        def _exists(self: Path) -> bool:
            # Second candidate ships ghc-pkg; first does not.
            return str(self).startswith(
                "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb")

        with mock.patch.object(R.glob, "glob", side_effect=_fake_glob), \
             mock.patch.object(R.os.path, "expanduser",
                               return_value="/nonexistent"), \
             mock.patch.object(R.shutil, "which", return_value=None), \
             mock.patch.object(Path, "exists", _exists):
            picked = R.find_full_ghc()
            self.assertIsNotNone(picked)
            assert picked is not None
            self.assertTrue(str(picked).startswith(
                "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"))

    def test_existing_receipt_schema_validates(self) -> None:
        found = [p for p in _receipt_candidates() if p.is_file()]
        if not found:
            self.skipTest("no committed flagship receipts on disk")
        for path in found:
            with self.subTest(receipt=path.name):
                doc = json.loads(path.read_text(encoding="utf-8"))
                problems = R.validate_builds(doc)
                # Committed receipts may record environment blockers
                # (missing store/toolchain); only structural violations
                # fail this leg: unknown apps, probe phases, bad codes.
                structural = [p for p in problems
                              if ("subset" in p or "phase" in p
                                  or "blocker code" in p
                                  or "bad status" in p)]
                self.assertEqual(structural, [])


class TestW254Negative(unittest.TestCase):
    def test_stock_libsodium_never_backs_cardano(self) -> None:
        bad = {
            "overlay": "nixpkgs:libsodium",
            "realized_store_paths": {
                "libsodium-vrf": [],
                "secp256k1": ["/nix/store/x-secp256k1"],
                "blst": ["/nix/store/x-blst"],
            },
            "refuses_stock_nixpkgs_libsodium_for_cardano": False,
        }
        ok, detail = R.cardano_crypto_provenance_ok(bad)
        self.assertFalse(ok)
        self.assertIn("libsodium", detail)
        with tempfile.TemporaryDirectory() as tmp:
            # A present tarball forces the crypto gate (absent sources
            # block earlier on missing-hackage-tarball, honestly).
            (Path(tmp) / "cardano-node-10.5.2.tar.gz").write_bytes(b"x")
            rec = R.readiness_result("cardano-node", "stock", None,
                                     Path(tmp), bad)
        self.assertEqual(rec["status"], "BLOCKED")
        self.assertEqual(rec["blocker"]["code"], R.BLOCKER_LINK)
        self.assertIn("libsodium", rec["blocker"]["detail"])

    def test_hadrian_invocation_refused(self) -> None:
        with self.assertRaises(ValueError):
            R.assert_hadrian_free(["hadrian", "--build"])
        with self.assertRaises(ValueError):
            R.assert_hadrian_free(["/nix/store/x/bin/hadrian"])
        with self.assertRaises(ValueError):
            R._run_child(["hadrian", "--help"], cwd=Path("/tmp"),
                         timeout=5.0)

    def test_missing_source_blocks_never_probes(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            empty = Path(tmp) / "empty-store"
            empty.mkdir()
            src = R.resolve_app_source("hscolour", "1.25",
                                       tarball_dirs=[empty])
            self.assertEqual(src["kind"], "missing")
            rec = R._blocker("hscolour", "stock",
                             R.BLOCKER_MISSING_SOURCE,
                             "MISSING_OFFLINE_SOURCE: no offline tarball")
            self.assertEqual(rec["status"], "BLOCKED")
            doc = {"schema": R.SCHEMA, "phase": "full-upstream-build",
                   "inv": "INV-FFI-004",
                   "builds": {"hscolour": {
                       "stock": rec,
                       "stock-stable-ghc": R._blocker(
                           "hscolour", "stock-stable-ghc",
                           R.BLOCKER_MISSING_SOURCE, "x"),
                       "ghc-ng-ncg": R._blocker(
                           "hscolour", "ghc-ng-ncg",
                           R.BLOCKER_TOOLCHAIN, "x"),
                       "temurin-jar": R._blocker(
                           "hscolour", "temurin-jar",
                           R.BLOCKER_MISSING_SOURCE, "x"),
                       "graal-jar": R._blocker(
                           "hscolour", "graal-jar",
                           R.BLOCKER_TOOLCHAIN, "x")}},
                   "ffi_provenance": {
                       "overlay": R.CRYPTO_OVERLAY,
                       "realized_store_paths": {},
                       "refuses_stock_nixpkgs_libsodium_for_cardano": True}}
            self.assertEqual(R.validate_builds(doc), [])
            # A smuggled probe verdict for the same sourceless app fails.
            tampered = copy.deepcopy(doc)
            tampered["builds"]["hscolour"]["stock"] = R._build_result(
                "hscolour", "stock", "PROBED",
                tarball="hscolour-1.25.tar.gz")
            problems = R.validate_builds(tampered)
            self.assertTrue(any("bad status" in p for p in problems))


class TestW254Regression(unittest.TestCase):
    def test_cli_contract(self) -> None:
        self.assertEqual(R.main([]), 2)
        self.assertIn("--dry-run", R._cli_parser().format_help())
        self.assertEqual(R.TOOL, "run_flagship_real_builds.py")
        self.assertEqual(R.SCHEMA, 1)

    def test_blocker_codes_stable_plus_canonical_alias(self) -> None:
        self.assertEqual(
            (R.BLOCKER_TARBALL, R.BLOCKER_DEPS, R.BLOCKER_TOOLCHAIN,
             R.BLOCKER_TESTSUITE, R.BLOCKER_LINK),
            ("missing-hackage-tarball", "missing-build-deps-offline",
             "variant-toolchain-unavailable", "test-suite-failed",
             "native-link-blocked"))
        self.assertEqual(R.BLOCKER_MISSING_SOURCE, "MISSING_OFFLINE_SOURCE")
        doc = {"schema": R.SCHEMA, "phase": "full-upstream-build",
               "inv": "INV-FFI-004",
               "builds": {"alex": {
                   "stock": R._blocker(
                       "alex", "stock", R.BLOCKER_MISSING_SOURCE,
                       "MISSING_OFFLINE_SOURCE: absent offline"),
                   "stock-stable-ghc": R._blocker(
                       "alex", "stock-stable-ghc",
                       R.BLOCKER_TOOLCHAIN, "x"),
                   "ghc-ng-ncg": R._blocker(
                       "alex", "ghc-ng-ncg", R.BLOCKER_TOOLCHAIN, "x"),
                   "temurin-jar": R._blocker(
                       "alex", "temurin-jar", R.BLOCKER_TOOLCHAIN, "x"),
                   "graal-jar": R._blocker(
                       "alex", "graal-jar", R.BLOCKER_TOOLCHAIN, "x")}},
               "ffi_provenance": {
                   "overlay": R.CRYPTO_OVERLAY,
                   "realized_store_paths": {},
                   "refuses_stock_nixpkgs_libsodium_for_cardano": True}}
        self.assertEqual(R.validate_builds(doc), [])

    def test_no_hardcoded_nix_store_hashes(self) -> None:
        text = (ROOT / "scripts" / "run_flagship_real_builds.py").read_text(
            encoding="utf-8")
        hits = re.findall(r"/nix/store/[a-z0-9]{32}-", text)
        self.assertEqual(hits, [])
        self.assertIn("/nix/store/*-ghc-*/bin/ghc", text)


if __name__ == "__main__":
    unittest.main()
