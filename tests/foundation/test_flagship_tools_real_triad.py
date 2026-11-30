# SPDX-License-Identifier: Apache-2.0
"""``+`` / ``-`` / regression triad for real flagship tool builds.

``scripts/run_flagship_tools_real.py`` builds the real upstream
``alex``/``happy`` executables from pinned offline sdists and runs
their upstream test suites per compiler variant (``stock``,
``stock-stable-ghc``), with honest ``MISSING_OFFLINE_SOURCE`` /
``BLOCKED_JVM_COMPILER`` records where the offline store has no
source. This triad pins that contract:

``+`` legs verify real-source provenance (SHA-256 of the offline
tarballs matches the pinned ``nix/hackage-tarballs.nix`` hashes),
store-only toolchains, and the committed live receipt
(``docs/reports/flagship-tools-real-receipt.json``).

``-`` legs verify fail-closed refusal: corrupt sources, Homebrew /
``/usr/local`` compilers (``INV-FFI-004``), missing tarball dirs,
unsafe tar members, probe-kernel substitution, and tampered receipts.

Regression legs pin the CLI/schema contract and the harness
defects repaired during implementation (nix-base32 digest decoding;
Cabal ``other-extensions`` must not be enabled globally; ShellCheck
``-f json`` top-level array with numeric codes; oracle ``unlit``
same-closure ``-pgmL`` companion; bounded parallel ``make -j`` with a
separate serial ``clean`` after the serial suite timed out).
"""
from __future__ import annotations

import io
import json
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


def _load_receipt() -> dict:
    if not RECEIPT.is_file():
        raise AssertionError(
            f"live receipt missing: {RECEIPT} (run "
            f"scripts/run_flagship_tools_real.py --check first)")
    return json.loads(RECEIPT.read_text(encoding="utf-8"))


class TestRealSourceProvenancePositive(unittest.TestCase):
    def test_pins_parse_and_offline_digests_match(self) -> None:
        pins = M._parse_pins(M.PINS_FILE)
        self.assertGreaterEqual(len(pins), 30)
        tarball_dir = M._resolve_tarball_dir(None)
        self.assertIsNotNone(tarball_dir)
        assert tarball_dir is not None
        for stem in ("alex-3.5.4.0", "happy-2.1.7", "happy-lib-2.1.7"):
            with self.subTest(stem=stem):
                self.assertIn(stem, pins)
                digest = M._sha256_file(tarball_dir / f"{stem}.tar.gz")
                self.assertEqual(digest, pins[stem]["sha256"])
                self.assertRegex(digest, r"^[0-9a-f]{64}$")

    def test_nix_base32_decoder_matches_nix_hash(self) -> None:
        # Regression guard for the harness defect: two wrong packing
        # orders were shipped during development; both are pinned here
        # against ``nix-hash --to-base16`` ground truth.
        self.assertEqual(
            M._nix_b32_decode(
                "1b8m03r63zqhnjf7l5wnldhh7c134ap5vpj0850ymkq1iyzicy5s"
            ).hex(),
            "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f200"
            "15ad")
        self.assertEqual(
            M._nix_b32_decode(
                "1plasa0h85dfcga2h4yd1bqfi8smx4ghscyg299nh3lhqkr71sm9"
            ).hex(),
            "a9ea70f2c4900e685312cf330d1fe955a3e8f00acd1328d463ae150481d2"
            "8ade")
        with self.assertRaises(ValueError):
            M._nix_b32_decode("!!!!")

    def test_compilers_resolve_to_pinned_store_paths(self) -> None:
        stock, stock_version = M._resolve_compiler("stock", None)
        self.assertTrue(str(stock).startswith("/nix/store/"))
        self.assertIn("9.14.1", stock_version)
        oracle, oracle_version = M._resolve_compiler("stock-stable-ghc",
                                                     None)
        self.assertTrue(str(oracle).startswith("/nix/store/"))
        self.assertIn("9.14", oracle_version)

    def test_receipt_valid_and_overall_pass(self) -> None:
        doc = _load_receipt()
        self.assertEqual(M.validate_receipt(doc), [])
        self.assertEqual(doc["overall"], "pass")
        self.assertEqual(doc["problems"], [])


class TestLiveReceiptPositive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.doc = _load_receipt()

    def test_built_tools_have_binary_provenance_and_pass_counts(self) -> None:
        for name in ("alex", "happy"):
            with self.subTest(tool=name):
                entry = self.doc["tools"][name]
                self.assertEqual(entry["kind"], "real-upstream-build")
                self.assertEqual(entry["source"]["status"], "VERIFIED")
                self.assertRegex(entry["source"]["sha256"], r"^[0-9a-f]{64}$")
                for variant in ("stock", "stock-stable-ghc"):
                    rec = entry["variants"][variant]
                    self.assertEqual(rec["status"], "BUILT")
                    self.assertTrue(
                        rec["compiler"]["path"].startswith("/nix/store/"))
                    self.assertIsNotNone(rec["binary"])
                    self.assertRegex(rec["binary"]["sha256"],
                                     r"^[0-9a-f]{64}$")
                    self.assertGreater(rec["tests"]["total"], 0)
                    self.assertEqual(rec["tests"]["failed"], 0)
                    self.assertEqual(rec["tests"]["passed"],
                                     rec["tests"]["total"])

    def test_build_commands_use_cabal_language_defaults(self) -> None:
        # Regression guard: enabling Cabal ``other-extensions``
        # globally (e.g. ``OverloadedLists`` for alex ``Main.hs``)
        # breaks the upstream build; only ``default-extensions`` plus
        # the stanza ``default-language`` may appear.
        alex_cmd = " ".join(
            self.doc["tools"]["alex"]["variants"]["stock"]["build"]
            ["command"])
        self.assertIn("-XHaskell2010", alex_cmd)
        self.assertNotIn("-XOverloadedLists", alex_cmd)
        self.assertNotIn("-XMagicHash", alex_cmd)
        happy_cmd = " ".join(
            self.doc["tools"]["happy"]["variants"]["stock"]["build"]
            ["command"])
        self.assertIn("-XHaskell98", happy_cmd)

    def test_cross_variant_stdout_agreement(self) -> None:
        for name in ("alex", "happy"):
            with self.subTest(tool=name):
                self.assertTrue(
                    self.doc["tools"][name]["cross_variant_stdout_match"])

    def test_no_probe_kernel_substitution(self) -> None:
        blob = json.dumps(self.doc).lower()
        self.assertNotIn("probe", blob)
        for name, entry in self.doc["tools"].items():
            with self.subTest(tool=name):
                self.assertNotEqual(entry.get("kind"), "kernel-probe")
                for variant, rec in entry["variants"].items():
                    self.assertNotIn("PROBED", rec.get("status", ""))

    def test_shellcheck_prebuilt_binary_verified(self) -> None:
        entry = self.doc["tools"]["ShellCheck"]
        self.assertEqual(entry["kind"], "prebuilt-store-binary")
        self.assertEqual(entry["source"]["status"], "MISSING_OFFLINE_SOURCE")
        self.assertTrue(entry["source"]["reason"])
        functional = entry["functional"]
        self.assertRegex(functional["binary_sha256"], r"^[0-9a-f]{64}$")
        self.assertIn("version: 0.11.0", functional["version"])
        self.assertGreater(functional["total"], 0)
        self.assertEqual(functional["failed"], 0)
        for variant in ("stock", "stock-stable-ghc"):
            rec = entry["variants"][variant]
            self.assertEqual(rec["status"], "PREBUILT_VERIFIED")
            self.assertTrue(rec["shared_binary"])

    def test_hscolour_and_jvm_honestly_missing_or_blocked(self) -> None:
        hscolour = self.doc["tools"]["hscolour"]
        self.assertEqual(hscolour["source"]["status"],
                         "MISSING_OFFLINE_SOURCE")
        self.assertTrue(hscolour["source"]["reason"])
        for name, entry in self.doc["tools"].items():
            with self.subTest(tool=name):
                rec = entry["variants"]["temurin-jar"]
                self.assertEqual(rec["status"], "BLOCKED_JVM_COMPILER")
                self.assertTrue(rec["reason"])


class TestFailClosedNegative(unittest.TestCase):
    def test_homebrew_and_usrlocal_compilers_refused(self) -> None:
        for bad in ("/opt/homebrew/bin/ghc", "/usr/local/bin/ghc",
                    "/usr/bin/ghc", "ghc"):
            with self.subTest(compiler=bad):
                with self.assertRaises(SystemExit):
                    M._refuse_unless_store(bad, what="stock compiler")
                with self.assertRaises(SystemExit):
                    M._resolve_compiler("stock", bad)

    def test_corrupt_source_fails_closed(self) -> None:
        tarball_dir = M._resolve_tarball_dir(None)
        self.assertIsNotNone(tarball_dir)
        assert tarball_dir is not None
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            for stem in ("alex-3.5.4.0", "happy-2.1.7", "happy-lib-2.1.7"):
                data = bytearray(
                    (tarball_dir / f"{stem}.tar.gz").read_bytes())
                data[100] ^= 0xFF
                (tmpdir / f"{stem}.tar.gz").write_bytes(bytes(data))
            with tempfile.TemporaryDirectory() as scratch:
                doc, problems = M.collect_status(
                    tarball_dir=tmpdir, stock_ghc=None, oracle_ghc=None,
                    scratch=Path(scratch))
        self.assertEqual(doc["tools"]["alex"]["source"]["status"], "CORRUPT")
        self.assertTrue(
            doc["tools"]["alex"]["variants"]["stock"]["status"] in
            ("MISSING_OFFLINE_SOURCE", "BUILD_FAILED", "BLOCKED_COMPILER"))
        self.assertTrue(problems)
        self.assertEqual(doc["overall"], "fail")

    def test_missing_tarball_dir_fails_closed(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            missing = Path(tmp) / "no-such-dir"
            with tempfile.TemporaryDirectory() as scratch:
                doc, problems = M.collect_status(
                    tarball_dir=missing, stock_ghc=None, oracle_ghc=None,
                    scratch=Path(scratch))
        self.assertTrue(problems)
        self.assertEqual(doc["overall"], "fail")
        for name in ("alex", "happy"):
            for variant in ("stock", "stock-stable-ghc"):
                self.assertIn(
                    doc["tools"][name]["variants"][variant]["status"],
                    ("MISSING_OFFLINE_SOURCE", "BLOCKED_COMPILER"))

    def test_unsafe_tar_member_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            evil = tmpdir / "evil.tar.gz"
            with tarfile.open(evil, "w:gz") as tf:
                info = tarfile.TarInfo(name="../evil.hs")
                payload = b"evil"
                info.size = len(payload)
                import io as _io
                tf.addfile(info, _io.BytesIO(payload))
            dest = tmpdir / "out"
            dest.mkdir()
            with self.assertRaises(ValueError):
                M._safe_unpack(evil, dest)

    def test_receipt_validation_catches_tampering(self) -> None:
        doc = _load_receipt()
        doctored = json.loads(json.dumps(doc))
        doctored["tools"]["alex"]["source"]["sha256"] = "0" * 64
        problems = M.validate_receipt(doctored)
        self.assertTrue(any("alex" in p for p in problems))
        doctored2 = json.loads(json.dumps(doc))
        doctored2["tools"]["happy"]["variants"]["stock"]["compiler"] = {
            "path": "/opt/homebrew/bin/ghc", "version": "x"}
        problems2 = M.validate_receipt(doctored2)
        self.assertTrue(any("INV-FFI-004" in p for p in problems2))
        doctored3 = json.loads(json.dumps(doc))
        doctored3["tools"]["ShellCheck"]["variants"]["stock"][
            "status"] = "PROBED"
        self.assertTrue(M.validate_receipt(doctored3))


class TestHarnessDefectRegression(unittest.TestCase):
    def test_shellcheck_list_shape_with_int_codes(self) -> None:
        # Regression guard: the harvester once assumed a
        # ``{"comments": [...]}`` object and failed every corpus case;
        # pinned 0.11.0 emits a top-level array with numeric codes.
        self.assertEqual(
            M._parse_shellcheck_codes(
                '[{"code": 2086}, {"code": "SC2006"}, {"code": 1073}]'),
            frozenset({"SC2086", "SC2006", "SC1073"}))
        self.assertEqual(M._parse_shellcheck_codes("[]"), frozenset())

    def test_shellcheck_malformed_shapes_refused(self) -> None:
        for bad in ('{"comments": []}',
                    '[{"noco": 1}]',
                    '[{"code": null}]',
                    '"just-a-string"',
                    ""):
            with self.subTest(payload=bad[:20]):
                with self.assertRaises(ValueError):
                    M._parse_shellcheck_codes(bad)

    def test_unlit_stock_uses_native_lookup(self) -> None:
        stock, _ = M._resolve_compiler("stock", None)
        extra, prov = M._resolve_unlit(stock)
        self.assertEqual(extra, [])
        self.assertIsNone(prov)

    def test_unlit_oracle_uses_same_closure_companion(self) -> None:
        oracle, _ = M._resolve_compiler("stock-stable-ghc", None)
        extra, prov = M._resolve_unlit(oracle)
        self.assertEqual(len(extra), 1)
        self.assertTrue(extra[0].startswith("-pgmL/nix/store/"))
        assert prov is not None
        self.assertTrue(prov["unlit"].startswith("/nix/store/"))
        self.assertRegex(prov["unlit_sha256"], r"^[0-9a-f]{64}$")
        self.assertTrue(Path(prov["unlit"]).is_file())

    def test_unlit_nonghc_executable_refused(self) -> None:
        with self.assertRaises(SystemExit):
            M._resolve_unlit(Path("/bin/sh"))

    def test_make_suite_runs_parallel_with_bounded_jobs(self) -> None:
        # Regression guard for the 2026-11-29 serial-make timeout: the
        # alex suite (~105 compiles) could not finish serially under
        # fleet load, so the suite target runs with a bounded ``-j``.
        # ``clean`` stays a separate serial step: GNU make may build
        # independent command-line goals concurrently, so a parallel
        # ``clean tests`` invocation could delete files being compiled.
        jobs = M._make_jobs()
        self.assertIsInstance(jobs, int)
        self.assertGreaterEqual(jobs, 1)
        self.assertLessEqual(jobs, 16)
        for target in ("tests", "all"):
            with self.subTest(target=target):
                argv = M._make_tests_argv(target)
                self.assertIn(f"-j{jobs}", argv)
                self.assertNotIn("clean", argv)
                self.assertEqual(argv[-1], target)


class TestCliContractRegression(unittest.TestCase):
    def test_no_check_returns_usage_error(self) -> None:
        buf = io.StringIO()
        with redirect_stdout(buf):
            rc = M.main([])
        self.assertEqual(rc, 2)

    def test_unknown_flag_returns_usage_error(self) -> None:
        buf = io.StringIO()
        with redirect_stderr(buf):
            with self.assertRaises(SystemExit) as ctx:
                M.main(["--bogus-flag"])
        self.assertEqual(ctx.exception.code, 2)

    def test_receipt_bytes_deterministic(self) -> None:
        raw = RECEIPT.read_bytes()
        doc = json.loads(raw)
        self.assertEqual(
            raw,
            (json.dumps(doc, indent=2, sort_keys=True) + "\n").encode())

    def test_tool_identity_and_variant_keys_pinned(self) -> None:
        doc = _load_receipt()
        self.assertEqual(doc["tool"], "run_flagship_tools_real.py")
        self.assertEqual(doc["tool_version"], "1.0")
        self.assertEqual(doc["schema"], 1)
        self.assertEqual([v["key"] for v in doc["variants"]],
                         ["stock", "stock-stable-ghc", "temurin-jar"])
        self.assertEqual(
            {t: self.doc_version(doc, t)
             for t in ("alex", "happy", "hscolour", "ShellCheck")},
            {"alex": "3.5.4.0", "happy": "2.1.7",
             "hscolour": "1.25", "ShellCheck": "0.11.0"})

    @staticmethod
    def doc_version(doc: dict, name: str) -> str:
        return doc["tools"][name]["version"]


if __name__ == "__main__":
    unittest.main()
