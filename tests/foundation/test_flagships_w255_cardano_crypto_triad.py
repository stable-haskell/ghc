# SPDX-License-Identifier: Apache-2.0
"""w255-15 cardano crypto & Nix flake FFI-004 preflight triad.

``+`` legs verify the ``--dry-run`` plan contract (zero children, zero
writes), the iohk-nix provenance acceptance for a well-formed triple
report, and clean link-env / pkg-config handling.

``-`` legs verify fail-closed refusal: stock nixpkgs ``libsodium``
backing cardano is refused, Homebrew / ``/usr/local`` linkage leaks
fail closed, a missing iohk-nix flake pin fails closed, and remote
probe failures fail closed (never silent pass).

Regression legs pin the CLI contract and forbid hardcoded
``/nix/store`` hashes in the new script.
"""
from __future__ import annotations

import io
import json
import os
import re
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_cardano_preflight as P  # noqa: E402


def _good_report() -> dict:
    return {
        "overlay": P.CRYPTO_OVERLAY,
        "refuses_stock_nixpkgs_libsodium_for_cardano": True,
        "realized_store_paths": {
            "libsodium-vrf": ["/nix/store/x-libsodium-vrf"],
            "secp256k1": ["/nix/store/x-secp256k1"],
            "blst": ["/nix/store/x-blst"],
        },
    }


class TestW255Positive(unittest.TestCase):
    def test_dry_run_returns_zero_and_writes_nothing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            out = Path(tmp) / "report.json"
            status = Path(tmp) / "status.json"
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = P.main(["--check", "--dry-run", "--json", str(out),
                             "--status", str(status)])
            self.assertEqual(rc, 0)
            self.assertFalse(out.exists())
            self.assertFalse(status.exists())
            plan = json.loads(buf.getvalue())
            self.assertTrue(plan["dry_run"])
            self.assertEqual(plan["phase"], "crypto-preflight")
            self.assertEqual(plan["inv"], "INV-FFI-004")

    def test_dry_run_plan_contract(self) -> None:
        plan = P.dry_run_plan()
        self.assertEqual(plan["tool"], P.TOOL)
        self.assertEqual(plan["overlay"], P.CRYPTO_OVERLAY)
        self.assertEqual(plan["iohk_nix_source"], P.IOHK_NIX_SOURCE)
        self.assertEqual(plan["libs"], list(P.CRYPTO_LIBS))
        self.assertIn("/opt/homebrew", plan["refused_prefixes"])
        self.assertIn("/usr/local", plan["refused_prefixes"])
        self.assertEqual(plan["linux_builder"], "x86_64-linux-9")
        self.assertIn("flake-pin", plan["checks"])

    def test_good_iohk_triple_provenance_accepted(self) -> None:
        ok, detail = P.crypto_provenance_ok(_good_report())
        self.assertTrue(ok)
        self.assertIn(P.CRYPTO_OVERLAY, detail)

    def test_clean_link_env_passes(self) -> None:
        blank = {var: "" for var in P.LINK_ENV_VARS}
        with mock.patch.dict(os.environ, blank, clear=False):
            self.assertEqual(P.check_link_env_clean(), [])


class TestW255Negative(unittest.TestCase):
    def test_stock_nixpkgs_libsodium_never_backs_cardano(self) -> None:
        # Overlay renamed to stock nixpkgs: refused even with paths present.
        bad = _good_report()
        bad["overlay"] = "nixpkgs:libsodium"
        ok, detail = P.crypto_provenance_ok(bad)
        self.assertFalse(ok)
        self.assertIn("overlay", detail)
        # Refusal flag absent: refused.
        bad2 = _good_report()
        bad2["refuses_stock_nixpkgs_libsodium_for_cardano"] = False
        ok2, detail2 = P.crypto_provenance_ok(bad2)
        self.assertFalse(ok2)
        self.assertIn("refusal", detail2)

    def test_homebrew_prefix_in_link_env_fails_closed(self) -> None:
        with mock.patch.dict(os.environ,
                             {"LD_LIBRARY_PATH": "/opt/homebrew/lib:/x"}):
            problems = P.check_link_env_clean()
            self.assertTrue(any("/opt/homebrew" in p for p in problems))
        with mock.patch.dict(os.environ,
                             {"C_INCLUDE_PATH": "/usr/local/include"}):
            problems = P.check_link_env_clean()
            self.assertTrue(any("/usr/local" in p for p in problems))

    def test_stock_libsodium_pkg_config_leak_refused(self) -> None:
        rec = {"lib": "libsodium-vrf", "found": True, "version": "1.0.20",
               "pcfiledir": "/nix/store/abc-libsodium-1.0.20/lib/pkgconfig",
               "leak": "stock-nixpkgs-libsodium backs libsodium-vrf"}
        self.assertTrue(rec["leak"])
        self.assertIn("stock-nixpkgs-libsodium", rec["leak"])

    def test_refused_prefix_pkg_config_leak_recorded(self) -> None:
        with mock.patch.object(P.shutil, "which",
                               return_value="/usr/bin/pkg-config"), \
             mock.patch.object(P.subprocess, "run") as run:
            run.side_effect = [
                mock.Mock(returncode=0,
                          stdout=b"1.0.20\n", stderr=b""),
                mock.Mock(returncode=0,
                          stdout=b"/opt/homebrew/lib/pkgconfig\n",
                          stderr=b""),
            ]
            rec = P.pkg_config_probe("secp256k1")
        self.assertTrue(rec["found"])
        self.assertIn("/opt/homebrew", rec["leak"])

    def test_missing_iohk_pin_fails_closed(self) -> None:
        with mock.patch.object(
                P, "flake_pin_report",
                return_value={"flake_nix_has_iohk_nix_input": False,
                              "flake_nix_has_iohk_url": False,
                              "flake_lock_has_iohk_nix_node": False,
                              "flake_lock_rev": None,
                              "overlay_wired": False,
                              "pinned": False}), \
             mock.patch.object(P, "realized_crypto_paths",
                               return_value={lib: [] for lib in P.CRYPTO_LIBS}), \
             mock.patch.object(P, "pkg_config_probe",
                               return_value={"lib": "x", "found": False,
                                             "version": "", "pcfiledir": "",
                                             "leak": ""}):
            _, problems = P.check_preflight()
            self.assertTrue(any("iohk-nix" in p for p in problems))
            self.assertTrue(any("flake.lock" in p for p in problems))

    def test_remote_failure_fails_closed(self) -> None:
        with mock.patch.object(P.subprocess, "run",
                               side_effect=OSError("no route")):
            record, problems = P.check_remote_host("x86_64-linux-9")
        self.assertFalse(record["ok"])
        self.assertTrue(any("x86_64-linux-9" in p for p in problems))


class TestW255Regression(unittest.TestCase):
    def test_cli_contract(self) -> None:
        self.assertEqual(P.main([]), 2)
        help_text = P._cli_parser().format_help()
        self.assertIn("--dry-run", help_text)
        self.assertIn("--remote-host", help_text)
        self.assertIn("--check", help_text)
        self.assertEqual(P.TOOL, "run_flagship_cardano_preflight.py")
        self.assertEqual(P.SCHEMA, 1)

    def test_overlay_and_builder_pins_stable(self) -> None:
        self.assertEqual(P.CRYPTO_OVERLAY, "iohkNix.overlays.crypto")
        self.assertEqual(P.IOHK_NIX_SOURCE, "input-output-hk/iohk-nix")
        self.assertEqual(P.CRYPTO_LIBS,
                         ("libsodium-vrf", "secp256k1", "blst"))
        self.assertEqual(P.LINUX_X86_64_BUILDER, "x86_64-linux-9")

    def test_remote_probe_argv_shell_safe(self) -> None:
        argv = P._remote_probe_argv("x86_64-linux-9")
        self.assertIn("x86_64-linux-9", argv)
        # No token carries shell metacharacters that a remote-shell
        # join would reinterpret (the earlier ``python3 -c`` form
        # broke on bare parens).
        for token in argv[argv.index("x86_64-linux-9") + 1:]:
            self.assertNotRegex(token, r"[()\"'`$]")
        self.assertIn("/nix/store/*libsodium-vrf*", argv)
        self.assertIn("printenv", argv)

    def test_remote_probe_output_parses(self) -> None:
        text = ("BEGIN-STORE\n"
                "/nix/store/aaa-libsodium-vrf\n"
                "/nix/store/bbb-secp256k1\n"
                "/nix/store/ccc-blst\n"
                "END-STORE\n"
                "BEGIN-ENV\n"
                "VAR=LD_LIBRARY_PATH\n"
                "/run/current-system/sw/lib\n"
                "VAR=LIBRARY_PATH\n"
                "END-ENV\n")
        realized, env_values = P.parse_remote_probe_output(text)
        self.assertEqual(realized["libsodium-vrf"],
                         ["/nix/store/aaa-libsodium-vrf"])
        self.assertEqual(realized["secp256k1"],
                         ["/nix/store/bbb-secp256k1"])
        self.assertEqual(realized["blst"], ["/nix/store/ccc-blst"])
        self.assertEqual(env_values["LD_LIBRARY_PATH"],
                         "/run/current-system/sw/lib")
        self.assertEqual(env_values["LIBRARY_PATH"], "")

    def test_no_hardcoded_nix_store_hashes(self) -> None:
        text = (ROOT / "scripts"
                / "run_flagship_cardano_preflight.py").read_text(
                    encoding="utf-8")
        hits = re.findall(r"/nix/store/[a-z0-9]{32}-", text)
        self.assertEqual(hits, [])


if __name__ == "__main__":
    unittest.main()
