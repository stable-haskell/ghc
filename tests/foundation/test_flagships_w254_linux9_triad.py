# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for Strategic Pivot Item 4 (w254-08).

``scripts/run_flagship_tools_real.py`` builds real upstream ``alex`` /
``happy`` (plus ``hscolour`` where the offline source is discoverable)
natively on macOS and via ``--host x86_64-linux-9``, with offline
``hscolour`` provisioning pinned in ``nix/hackage-tarballs.nix``.

``+`` legs verify real-source provenance (the new ``hscolour-1.25``
pin decodes to the derivation-corroborated digest), ``--dry-run``
plans for both hosts, store-root configurability, suite descriptors
from the real sdists, and the ``.cabal`` entry-point parser.

``-`` legs verify fail-closed behavior: cross-host ``--check``
refusal, unknown hosts, corrupt/tampered hscolour sources, and
receipt validation of the new ``host``/``suite`` records.

Regression legs pin the exact defects repaired in this slice: the
``hscolour`` tarball used to be ignored (``tarball: None`` + a
hardcoded ``MISSING`` branch, so even a present source could never
build), the store root and compat machine were hardcoded macOS
values, and the ``.cabal`` parser mishandled real stanzas
(case-sensitive language lookup; alex's empty ``default-language``).
"""
from __future__ import annotations

import io
import json
import os
import platform
import sys
import tarfile
import tempfile
import unittest
from contextlib import redirect_stderr, redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_tools_real as M

RECEIPT = ROOT / "docs" / "reports" / "flagship-tools-real-receipt.json"

#: nix-base32 pin for hscolour-1.25, corroborated two independent ways
#: from the nixpkgs fixed-output derivation (``__json`` hash field AND
#: the ATerm output-hash tuple).
HSCOLOUR_B32 = "0z679khnmb6as1zcdb44n9qjk7in32jpm4ldscpqg7jrapd31kjl"
HSCOLOUR_HEX = ("54ce30da55599e872fd38d927aa518369e2971b284acc67ed0c"
                "aac6ae14cc77c")


def _load_receipt() -> dict:
    if not RECEIPT.is_file():
        raise AssertionError(
            f"live receipt missing: {RECEIPT} (run "
            f"scripts/run_flagship_tools_real.py --check first)")
    return json.loads(RECEIPT.read_text(encoding="utf-8"))


def _dry_run(*argv: str) -> tuple[dict, int]:
    buf = io.StringIO()
    with redirect_stdout(buf):
        rc = M.main(["--dry-run", *argv])
    return json.loads(buf.getvalue()), rc


class TestLinux9ProvisioningPositive(unittest.TestCase):
    def test_hscolour_pin_present_and_derivation_corroborated(self) -> None:
        pins = M._parse_pins(M.PINS_FILE)
        self.assertIn("hscolour-1.25", pins)
        pin = pins["hscolour-1.25"]
        self.assertEqual(pin["nix_sha256"], HSCOLOUR_B32)
        self.assertEqual(pin["sha256"], HSCOLOUR_HEX)
        self.assertEqual(
            M._nix_b32_decode(HSCOLOUR_B32).hex(), HSCOLOUR_HEX)
        self.assertEqual(
            pin["url"],
            "https://hackage.haskell.org/package/hscolour-1.25/"
            "hscolour-1.25.tar.gz")

    def test_dry_run_local_plan_schema(self) -> None:
        plan, rc = _dry_run()
        self.assertEqual(rc, 0)
        for key in ("tool", "mode", "compat", "host", "compilers",
                    "tool_bins", "sources", "suites"):
            with self.subTest(key=key):
                self.assertIn(key, plan)
        self.assertEqual(plan["mode"], "dry-run")
        self.assertEqual(plan["host"]["name"], "local")
        self.assertTrue(plan["host"]["can_execute_here"])
        self.assertIsNone(plan["host"]["remote_command"])
        self.assertEqual(plan["sources"]["alex"]["status"], "VERIFIED")
        self.assertEqual(plan["sources"]["happy"]["status"], "VERIFIED")
        self.assertRegex(plan["sources"]["alex"]["sha256"], r"^[0-9a-f]{64}$")
        self.assertEqual(plan["suites"]["alex"]["runner"], "tests/Makefile")
        self.assertEqual(plan["suites"]["happy"]["runner"], "tests/Makefile")

    def test_dry_run_hscolour_honestly_missing(self) -> None:
        plan, _ = _dry_run()
        rec = plan["sources"]["hscolour"]
        self.assertEqual(rec["status"], "MISSING_OFFLINE_SOURCE")
        self.assertTrue(rec["reason"])
        self.assertEqual(rec["tarball_dir_glob"], "hscolour-1.25.tar.gz")

    def test_dry_run_linux9_plan_marks_remote(self) -> None:
        plan, rc = _dry_run("--host", "x86_64-linux-9")
        self.assertEqual(rc, 0)
        host = plan["host"]
        self.assertEqual(host["name"], "x86_64-linux-9")
        expected = (sys.platform.startswith("linux")
                    and platform.machine() == "x86_64")
        self.assertEqual(host["can_execute_here"], expected)
        if expected:
            self.assertIsNone(host["remote_command"])
        else:
            assert host["remote_command"] is not None
            self.assertIn("remote_ssh.sh", host["remote_command"])
            self.assertIn("--host x86_64-linux-9",
                          host["remote_command"])

    def test_linux9_alias_normalizes(self) -> None:
        self.assertEqual(M._normalize_host("linux-9"), "x86_64-linux-9")
        self.assertEqual(M._normalize_host("x86_64-linux-9"),
                         "x86_64-linux-9")
        self.assertEqual(M._normalize_host("local"), "local")
        plan, rc = _dry_run("--host", "linux-9")
        self.assertEqual(rc, 0)
        self.assertEqual(plan["host"]["name"], "x86_64-linux-9")

    def test_store_root_env_override(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            marker = Path(tmp) / "dir-foo"
            marker.mkdir()
            (marker / "sentinel").write_text("x", encoding="utf-8")
            old = os.environ.get("NIX_STORE_DIR")
            os.environ["NIX_STORE_DIR"] = tmp
            try:
                self.assertEqual(M._store_root(), Path(tmp))
                hits = M._store_glob("/nix/store/*-foo")
                self.assertIn(str(marker), hits)
                self.assertEqual(
                    M._refuse_unless_store(str(marker / "sentinel"),
                                           what="fixture"),
                    marker / "sentinel")
                with self.assertRaises(SystemExit):
                    M._refuse_unless_store("/nix/store/x", what="fixture")
            finally:
                if old is None:
                    del os.environ["NIX_STORE_DIR"]
                else:
                    os.environ["NIX_STORE_DIR"] = old
        self.assertEqual(M._store_root(), Path("/nix/store"))

    def test_suite_description_from_real_sdists(self) -> None:
        tarball_dir = M._resolve_tarball_dir(None)
        self.assertIsNotNone(tarball_dir)
        assert tarball_dir is not None
        with tempfile.TemporaryDirectory() as tmp:
            for name, stem in (("alex", "alex-3.5.4.0"),
                               ("happy", "happy-2.1.7")):
                with self.subTest(tool=name):
                    dest = Path(tmp) / stem
                    dest.mkdir()
                    top = M._safe_unpack(tarball_dir / f"{stem}.tar.gz",
                                         dest)
                    suite = M._describe_suite(top, name)
                    self.assertEqual(suite["runner"], "tests/Makefile")
                    self.assertTrue(suite["makefile"])
                    self.assertTrue(suite["setup_hs"])
                    self.assertEqual(len(suite["cabal_files"]), 1)
                    self.assertEqual(suite["shipped_test_drivers"], [])

    def test_cabal_exe_info_from_real_sdists(self) -> None:
        tarball_dir = M._resolve_tarball_dir(None)
        self.assertIsNotNone(tarball_dir)
        assert tarball_dir is not None
        with tempfile.TemporaryDirectory() as tmp:
            dest = Path(tmp) / "alex-3.5.4.0"
            dest.mkdir()
            top = M._safe_unpack(tarball_dir / "alex-3.5.4.0.tar.gz",
                                 dest)
            self.assertEqual(M._cabal_exe_info(top),
                             ("alex.cabal", "Main.hs", "-XHaskell2010"))
            dest2 = Path(tmp) / "happy-2.1.7"
            dest2.mkdir()
            top2 = M._safe_unpack(tarball_dir / "happy-2.1.7.tar.gz",
                                  dest2)
            self.assertEqual(M._cabal_exe_info(top2),
                             ("happy.cabal", "Main.lhs", "-XHaskell98"))

    def test_compat_machine_follows_live_platform(self) -> None:
        compat = M._compat_profile()
        self.assertTrue(
            compat["machine"].startswith(platform.machine()))
        self.assertEqual(compat["machine_model"], "64-bit")


class TestLinux9FailClosedNegative(unittest.TestCase):
    def test_check_linux9_mismatch_fails_closed(self) -> None:
        with self.assertRaises(SystemExit) as ctx:
            M._check_host_gate("x86_64-linux-9",
                               plat="darwin", mach="arm64")
        self.assertIn("remote_ssh.sh", str(ctx.exception.code))
        with self.assertRaises(SystemExit):
            M._check_host_gate("linux-9", plat="darwin", mach="arm64")
        self.assertEqual(
            M._check_host_gate("x86_64-linux-9",
                               plat="linux", mach="x86_64"),
            "x86_64-linux-9")
        self.assertEqual(
            M._check_host_gate("local", plat="darwin", mach="arm64"),
            "local")

    def test_check_gate_enforced_before_builds(self) -> None:
        # Only exercised off the Linux-9 builder: on linux/x86_64 a
        # ``--check`` would start hours of real builds, which the pure
        # ``_check_host_gate`` legs above already cover deterministically.
        if sys.platform.startswith("linux") and platform.machine(
        ) == "x86_64":
            self.skipTest("runs only off the Linux-9 builder")
        buf = io.StringIO()
        with redirect_stderr(buf):
            rc = M.main(["--check", "--host", "x86_64-linux-9"])
        self.assertEqual(rc, 2)
        self.assertIn("x86_64-linux-9", buf.getvalue())

    def test_unknown_host_rejected(self) -> None:
        with self.assertRaises(SystemExit):
            M._check_host_gate("mars-9")
        buf = io.StringIO()
        with redirect_stderr(buf):
            self.assertEqual(M.main(["--dry-run", "--host", "bogus"]), 2)

    def test_check_and_dryrun_mutually_exclusive(self) -> None:
        buf = io.StringIO()
        with redirect_stderr(buf):
            self.assertEqual(
                M.main(["--check", "--dry-run"]), 2)

    def test_corrupt_hscolour_source_fails_closed(self) -> None:
        tarball_dir = M._resolve_tarball_dir(None)
        self.assertIsNotNone(tarball_dir)
        assert tarball_dir is not None
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            data = bytearray(
                (tarball_dir / "alex-3.5.4.0.tar.gz").read_bytes())
            (tmpdir / "hscolour-1.25.tar.gz").write_bytes(bytes(data))
            plan, problems = M.dry_run_status(
                tarball_dir=tmpdir, stock_ghc=None, oracle_ghc=None,
                host="local")
        rec = plan["sources"]["hscolour"]
        self.assertEqual(rec["status"], "CORRUPT")
        self.assertTrue(any("hscolour" in p for p in problems))

    def test_missing_tarball_dir_recorded_not_crashing(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            plan, problems = M.dry_run_status(
                tarball_dir=Path(tmp) / "no-such-dir",
                stock_ghc=None, oracle_ghc=None, host="local")
        self.assertTrue(problems)
        self.assertEqual(plan["sources"], {})

    def test_receipt_validation_rejects_bad_host_and_suite(self) -> None:
        doc = _load_receipt()
        self.assertEqual(M.validate_receipt(doc), [])
        doctored = json.loads(json.dumps(doc))
        doctored["host"] = {"name": "mars-9", "platform": "x",
                            "machine": "y", "store_dir": "/nix/store"}
        self.assertTrue(any("host" in p
                            for p in M.validate_receipt(doctored)))
        doctored2 = json.loads(json.dumps(doc))
        doctored2["tools"]["alex"]["suite"] = {"runner": "kernel-probe",
                                               "reason": "x"}
        problems2 = M.validate_receipt(doctored2)
        self.assertTrue(any("suite" in p or "probe" in p
                            for p in problems2))

    def test_receipt_validation_enforces_hscolour_pin(self) -> None:
        doc = _load_receipt()
        doctored = json.loads(json.dumps(doc))
        doctored["tools"]["hscolour"]["kind"] = "real-upstream-build"
        doctored["tools"]["hscolour"]["source"] = {
            "status": "VERIFIED", "sha256": "0" * 64,
            "nix_sha256_base32": "0" * 52, "url": "x",
            "provenance": "pinned-nix", "origin": "tarball-dir",
            "unpacked_top": "hscolour-1.25"}
        problems = M.validate_receipt(doctored)
        self.assertTrue(any("hscolour" in p for p in problems))


class TestLinux9DefectRegression(unittest.TestCase):
    def test_committed_receipt_still_valid(self) -> None:
        doc = _load_receipt()
        self.assertEqual(M.validate_receipt(doc), [])
        self.assertNotIn("host", doc)
        self.assertEqual(doc["schema"], 1)

    def test_hscolour_source_now_discoverable_contract(self) -> None:
        spec = next(s for s in M.TOOLS if s["name"] == "hscolour")
        self.assertEqual(spec["tarball"], "hscolour-1.25.tar.gz")
        self.assertEqual(spec["version"], "1.25")

    def test_dry_run_plan_has_no_probe_kernel_record(self) -> None:
        plan, _ = _dry_run()
        self.assertNotIn("probe", json.dumps(plan).lower())
        self.assertNotIn("kernel-probe", json.dumps(plan).lower())

    def test_cabal_exe_info_refuses_gracefully(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(tmpdir)
            pkg = tmpdir / "weird.cabal"
            pkg.write_text("name: weird\nversion: 0\n"
                           "executable weird\n  main-is: Main.hs\n"
                           "  default-language: Brainfuck\n",
                           encoding="utf-8")
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(tmpdir)
            pkg.write_text("name: weird\nversion: 0\n"
                           "library\n  exposed-modules: W\n",
                           encoding="utf-8")
            with self.assertRaises(SystemExit):
                M._cabal_exe_info(tmpdir)

    def test_unsafe_hscolour_member_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            evil = tmpdir / "hscolour-1.25.tar.gz"
            with tarfile.open(evil, "w:gz") as tf:
                info = tarfile.TarInfo(name="../evil.hs")
                payload = b"evil"
                info.size = len(payload)
                import io as _io
                tf.addfile(info, _io.BytesIO(payload))
            plan, _ = M.dry_run_status(
                tarball_dir=tmpdir, stock_ghc=None, oracle_ghc=None,
                host="local")
            self.assertEqual(plan["sources"]["hscolour"]["status"],
                             "CORRUPT")


if __name__ == "__main__":
    unittest.main()
