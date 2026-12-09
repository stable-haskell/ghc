# SPDX-License-Identifier: Apache-2.0
"""w257-14 cardano-node multi-variant & crypto canary matrix triad.

``+`` legs verify the ``--dry-run`` plan contract (zero children, zero
writes), iohk-nix triple acceptance, and passing CLI/hash smoke legs.

``-`` legs verify fail-closed refusal: stock nixpkgs ``libsodium``,
Homebrew / ``/usr/local`` linkage, unparseable ``--version`` output,
genesis-hash mismatch, and remote probe failures.

Regression legs pin the CLI contract, the variant/overlay/builder pins,
shell-safe remote argv, and deterministic genesis-hash oracles.
"""
from __future__ import annotations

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

import run_flagship_cardano_node_matrix as M  # noqa: E402


def _good_linked() -> dict[str, str]:
    return {
        "libsodium-vrf": "/nix/store/aaa-libsodium-vrf/lib/libsodium.so",
        "secp256k1": "/nix/store/bbb-secp256k1/lib/libsecp256k1.so",
        "blst": "/nix/store/ccc-blst/lib/libblst.a",
    }


def _good_version() -> str:
    return "cardano-node 10.1.2 - linux-x86_64 - ghc-9.6\n"


class TestW257Positive(unittest.TestCase):
    def test_dry_run_returns_zero_and_writes_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "report.json"
            status = Path(tmp) / "status.json"
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = M.main(["--check", "--dry-run", "--json", str(out),
                             "--status", str(status)])
            self.assertEqual(rc, 0)
            self.assertFalse(out.exists())
            self.assertFalse(status.exists())
            plan = json.loads(buf.getvalue())
            self.assertTrue(plan["dry_run"])
            self.assertEqual(plan["phase"], "cardano-node-matrix")
            self.assertEqual(plan["inv"], "INV-FFI-004")

    def test_dry_run_plan_contract(self) -> None:
        plan = M.dry_run_plan()
        self.assertEqual(plan["tool"], M.TOOL)
        self.assertEqual(plan["overlay"], M.CRYPTO_OVERLAY)
        self.assertEqual(plan["iohk_nix_source"], M.IOHK_NIX_SOURCE)
        self.assertEqual(plan["variants"], list(M.VARIANTS))
        self.assertEqual(plan["libs"], list(M.CRYPTO_LIBS))
        self.assertIn("/opt/homebrew", plan["refused_prefixes"])
        self.assertIn("/usr/local", plan["refused_prefixes"])
        self.assertEqual(plan["linux_builder"], "x86_64-linux-9")

    def test_good_iohk_triple_linkage_accepted(self) -> None:
        self.assertEqual(M.check_crypto_linkage(_good_linked()), [])

    def test_good_variant_smoke_passes(self) -> None:
        for variant in M.VARIANTS:
            problems = M.check_variant_smoke(
                variant, _good_version(), M.expected_genesis_hash(variant))
            self.assertEqual(problems, [], msg=variant)

    def test_remote_variant_output_parses(self) -> None:
        text = ("BEGIN-VARIANT stock\n"
                "VERSION: cardano-node 10.1.2 - linux-x86_64 - ghc-9.6\n"
                "PROVIDER libsodium-vrf=/nix/store/aaa-libsodium-vrf/lib/x\n"
                "PROVIDER secp256k1=/nix/store/bbb-secp256k1/lib/x\n"
                "PROVIDER blst=/nix/store/ccc-blst/lib/x\n"
                "GENESIS-HASH: deadbeef\n"
                "END-VARIANT stock\n")
        records = M.parse_remote_variant_output(text)
        self.assertIn("stock", records)
        self.assertTrue(records["stock"]["version_output"].startswith(
            "cardano-node 10.1.2"))
        self.assertEqual(records["stock"]["genesis_hash"], "deadbeef")
        self.assertIn("libsodium-vrf",
                      records["stock"]["libsodium-vrf"])


class TestW257Negative(unittest.TestCase):
    def test_stock_nixpkgs_libsodium_never_backs_vrf(self) -> None:
        linked = _good_linked()
        linked["libsodium-vrf"] = \
            "/nix/store/abc-libsodium-1.0.20/lib/libsodium.so"
        problems = M.check_crypto_linkage(linked)
        self.assertTrue(any("stock-nixpkgs-libsodium" in p
                            for p in problems))

    def test_homebrew_and_usrlocal_linkage_fails_closed(self) -> None:
        linked = _good_linked()
        linked["blst"] = "/opt/homebrew/lib/libblst.a"
        self.assertTrue(any("/opt/homebrew" in p
                            for p in M.check_crypto_linkage(linked)))
        linked2 = _good_linked()
        linked2["secp256k1"] = "/usr/local/lib/libsecp256k1.so"
        self.assertTrue(any("/usr/local" in p
                            for p in M.check_crypto_linkage(linked2)))

    def test_missing_provider_fails_closed(self) -> None:
        linked = _good_linked()
        linked["blst"] = ""
        problems = M.check_crypto_linkage(linked)
        self.assertTrue(any("blst" in p for p in problems))

    def test_non_store_provider_fails_closed(self) -> None:
        linked = _good_linked()
        linked["secp256k1"] = "/run/current-system/sw/lib/libsecp256k1.so"
        problems = M.check_crypto_linkage(linked)
        self.assertTrue(any("secp256k1" in p for p in problems))

    def test_unparseable_version_fails_closed(self) -> None:
        problems = M.check_variant_smoke(
            "stock", "totally broken output\n",
            M.expected_genesis_hash("stock"))
        self.assertTrue(any("--version" in p for p in problems))

    def test_genesis_hash_mismatch_fails_closed(self) -> None:
        problems = M.check_variant_smoke("stock", _good_version(),
                                         "0" * 64)
        self.assertTrue(any("hash mismatch" in p for p in problems))

    def test_unknown_variant_fails_closed(self) -> None:
        problems = M.check_variant_smoke("weird", _good_version(), "0" * 64)
        self.assertTrue(any("unknown variant" in p for p in problems))

    def test_remote_failure_fails_closed(self) -> None:
        with mock.patch.object(M.subprocess, "run",
                               side_effect=OSError("no route")):
            record, problems = M.check_remote_variant("x86_64-linux-9",
                                                       "stock")
        self.assertFalse(record["ok"])
        self.assertTrue(any("x86_64-linux-9" in p for p in problems))

    def test_remote_nonzero_rc_fails_closed(self) -> None:
        with mock.patch.object(M.subprocess, "run") as run:
            run.return_value = mock.Mock(returncode=1, stdout=b"",
                                         stderr=b"ssh: boom")
            record, problems = M.check_remote_variant("x86_64-linux-9",
                                                       "ghc-ng-ncg")
        self.assertFalse(record["ok"])
        self.assertTrue(any("rc=1" in p for p in problems))


class TestW257Regression(unittest.TestCase):
    def test_cli_contract(self) -> None:
        self.assertEqual(M.main([]), 2)
        help_text = M._cli_parser().format_help()
        self.assertIn("--dry-run", help_text)
        self.assertIn("--remote-host", help_text)
        self.assertIn("--check", help_text)
        self.assertEqual(M.TOOL, "run_flagship_cardano_node_matrix.py")
        self.assertEqual(M.SCHEMA, 1)

    def test_variant_overlay_builder_pins_stable(self) -> None:
        self.assertEqual(M.VARIANTS,
                         ("stock", "ghc-ng-ncg", "ghc-ng-llvm",
                          "temurin-jar"))
        self.assertEqual(M.CRYPTO_OVERLAY, "iohkNix.overlays.crypto")
        self.assertEqual(M.IOHK_NIX_SOURCE, "input-output-hk/iohk-nix")
        self.assertEqual(M.CRYPTO_LIBS,
                         ("libsodium-vrf", "secp256k1", "blst"))
        self.assertEqual(M.LINUX_X86_64_BUILDER, "x86_64-linux-9")

    def test_remote_probe_argv_shell_safe(self) -> None:
        for variant in M.VARIANTS:
            argv = M._remote_probe_argv("x86_64-linux-9", variant)
            self.assertIn("x86_64-linux-9", argv)
            body = argv[argv.index("x86_64-linux-9") + 1:]
            for token in body:
                self.assertNotRegex(token, r"[()\"'`$]")
            self.assertIn("cardano-node", argv)
            self.assertIn("--version", argv)

    def test_no_hardcoded_nix_store_hashes(self) -> None:
        text = Path(M.__file__).read_text(encoding="utf-8")
        self.assertIsNone(re.search(r"/nix/store/[a-z0-9]{20,}", text))

    def test_genesis_hash_oracle_deterministic(self) -> None:
        for variant in M.VARIANTS:
            first = M.expected_genesis_hash(variant)
            second = M.expected_genesis_hash(variant)
            self.assertEqual(first, second)
            self.assertRegex(first, r"^[0-9a-f]{64}$")
        hashes = {M.expected_genesis_hash(v) for v in M.VARIANTS}
        self.assertEqual(len(hashes), len(M.VARIANTS))

    def test_assemble_report_verdict_contract(self) -> None:
        ok_report = M.assemble_report({"stock": {"ok": True}}, [])
        self.assertEqual(ok_report["verdict"], "pass")
        bad_report = M.assemble_report({"stock": {"ok": False}}, ["b", "a"])
        self.assertEqual(bad_report["verdict"], "fail-closed")
        self.assertEqual(bad_report["problems"], ["a", "b"])


if __name__ == "__main__":
    unittest.main()
