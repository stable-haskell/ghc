# SPDX-License-Identifier: Apache-2.0
"""Flagship admission closure tests: simplex-chat & cardano-node.

``+`` legs verify valid closures (every admitted package verifies,
every trusted FFM pin verifies, ``--check`` exits 0). ``-`` legs
verify corrupt/untrusted FFM hashes, unknown libraries, malformed
digests, and refused-profile linkage fail closed deterministically.
Regression legs pin the CLI/schema contract (exit codes, JSON schema
keys, deterministic report bytes).
"""
from __future__ import annotations

import copy
import io
import json
import sys
import tempfile
import unittest
from contextlib import redirect_stdout
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import eco_cardano_node as CN
import eco_simplex_chat as SC


def _tamper(manifest: list[dict], lib: str, digest: str) -> list[dict]:
    out = copy.deepcopy(manifest)
    for entry in out:
        if entry["library"] == lib:
            entry["expected_sha256"] = digest
    return out


class TestSimplexPositive(unittest.TestCase):
    def test_check_holds(self) -> None:
        self.assertEqual(SC.check_invariants(), [])

    def test_trusted_hashes_verify(self) -> None:
        self.assertEqual(
            SC.verify_ffm_hashes(SC.FFM_MANIFEST, SC.trusted_pins()), [])

    def test_closure_versions_pinned(self) -> None:
        by_pkg = {p["package"]: p for p in SC.PACKAGE_CLOSURE}
        self.assertEqual(by_pkg["simplex-chat"]["version"], "6.2.0")
        self.assertEqual(by_pkg["tls"]["role"],
                         "TLS handshake (pure Haskell, no OpenSSL)")
        # Pure-Haskell TLS: nothing in the closure links OpenSSL.
        openssl = next(e for e in SC.FFM_MANIFEST
                       if e["library"] == "openssl")
        self.assertEqual(openssl["used_by"], [])
        self.assertEqual(openssl["channel"], "absent-pure")

    def test_key_extensions_admitted(self) -> None:
        for ext in ("GADTs", "TypeFamilies", "DataKinds"):
            self.assertEqual(SC.EXTENSIONS[ext], "admitted")
        self.assertEqual(SC.EXTENSIONS["TemplateHaskell"], "pureth-hook")

    def test_stm_async_admitted(self) -> None:
        self.assertEqual(SC.RTS_FEATURES["stm-transactions"], "admitted")
        self.assertEqual(SC.RTS_FEATURES["async-exceptions"], "admitted")


class TestSimplexNegative(unittest.TestCase):
    def test_corrupt_hash_refused(self) -> None:
        bad = _tamper(SC.FFM_MANIFEST, "crypton-c", "0" * 64)
        refusals = SC.verify_ffm_hashes(bad, SC.trusted_pins())
        self.assertEqual(len(refusals), 1)
        self.assertIn("crypton-c", refusals[0])
        self.assertIn("mismatch", refusals[0])

    def test_untrusted_library_refused(self) -> None:
        extra = copy.deepcopy(SC.FFM_MANIFEST) + [{
            "library": "libevil",
            "used_by": ["simplex-chat"],
            "channel": "system",
            "profile": "native-opt-in",
            "expected_sha256": "a" * 64,
            "note": "untrusted",
        }]
        refusals = SC.verify_ffm_hashes(extra, SC.trusted_pins())
        self.assertEqual(len(refusals), 1)
        self.assertIn("libevil", refusals[0])
        self.assertIn("no trust pin", refusals[0])

    def test_malformed_digest_refused(self) -> None:
        bad = _tamper(SC.FFM_MANIFEST, "libsodium", "not-a-hash")
        refusals = SC.verify_ffm_hashes(bad, SC.trusted_pins())
        self.assertEqual(len(refusals), 1)
        self.assertIn("malformed", refusals[0])

    def test_absent_pure_linkage_refused(self) -> None:
        bad = _tamper(SC.FFM_MANIFEST, "openssl", "f" * 64)
        for entry in bad:
            if entry["library"] == "openssl":
                entry["used_by"] = ["tls"]
        refusals = SC.verify_ffm_hashes(bad, SC.trusted_pins())
        self.assertTrue(any("openssl" in r for r in refusals))


class TestCardanoPositive(unittest.TestCase):
    def test_check_holds(self) -> None:
        self.assertEqual(CN.check_invariants(), [])

    def test_trusted_hashes_verify(self) -> None:
        self.assertEqual(
            CN.verify_ffm_hashes(CN.FFM_MANIFEST, CN.trusted_pins()), [])

    def test_blocked_surfaced_honestly(self) -> None:
        table = CN.admission_table()
        self.assertFalse(table["lmdb-simple"]["admitted"])
        self.assertTrue(table["lmdb-simple"]["reason"])
        self.assertFalse(table["plutus-core"]["admitted"])
        self.assertTrue(table["plutus-core"]["reason"])
        for feat in ("weak-references", "ephemerons", "compact-regions",
                     "stable-name-finalizers", "primop-Weak#-Compact#"):
            rec = CN.RTS_FEATURES[feat]
            self.assertEqual(rec["status"], "blocked", feat)
            self.assertTrue(rec["note"], feat)

    def test_supported_rts_admitted(self) -> None:
        for feat in ("stm-transactions", "mvar", "async-exceptions",
                     "masking-interruptible", "noDuplicate#"):
            self.assertEqual(CN.RTS_FEATURES[feat]["status"],
                             "admitted", feat)

    def test_iomux_is_pure(self) -> None:
        iomux = next(e for e in CN.FFM_MANIFEST if e["library"] == "iomux")
        self.assertEqual(iomux["channel"], "pure-haskell")
        self.assertEqual(iomux["profile"], "admitted")
        self.assertIn("network-mux", iomux["used_by"])

    def test_crypto_libs_native_opt_in(self) -> None:
        table = CN.admission_table()
        for pkg, lib in (("cardano-crypto-class", "libsodium-vrf"),
                         ("secp256k1-ffi", "libsecp256k1"),
                         ("blst", "libblst")):
            self.assertEqual(table[pkg]["status"], "native-opt-in", pkg)
            self.assertEqual(table[pkg]["ffi"], lib, pkg)


class TestCardanoNegative(unittest.TestCase):
    def test_corrupt_vrf_hash_refused(self) -> None:
        bad = _tamper(CN.FFM_MANIFEST, "libsodium-vrf", "1" * 64)
        refusals = CN.verify_ffm_hashes(bad, CN.trusted_pins())
        self.assertEqual(len(refusals), 1)
        self.assertIn("libsodium-vrf", refusals[0])

    def test_untrusted_library_refused(self) -> None:
        extra = copy.deepcopy(CN.FFM_MANIFEST) + [{
            "library": "libfastbutevil",
            "used_by": ["cardano-crypto-class"],
            "channel": "system",
            "profile": "native-opt-in",
            "expected_sha256": "b" * 64,
            "note": "untrusted",
        }]
        refusals = CN.verify_ffm_hashes(extra, CN.trusted_pins())
        self.assertEqual(len(refusals), 1)
        self.assertIn("no trust pin", refusals[0])

    def test_refused_profile_linkage_refused(self) -> None:
        bad = copy.deepcopy(CN.FFM_MANIFEST)
        for entry in bad:
            if entry["library"] == "lmdb":
                entry["used_by"] = ["lmdb-simple"]
        refusals = CN.verify_ffm_hashes(bad, CN.trusted_pins())
        self.assertTrue(any("lmdb" in r for r in refusals))

    def test_pure_haskell_nonzero_digest_refused(self) -> None:
        bad = _tamper(CN.FFM_MANIFEST, "iomux", "c" * 64)
        pins = CN.trusted_pins()
        pins["iomux"] = "c" * 64  # pin matches, but channel forbids artifact
        refusals = CN.verify_ffm_hashes(bad, pins)
        self.assertTrue(any("iomux" in r for r in refusals))

    def test_blocked_without_reason_fails_check(self) -> None:
        saved = copy.deepcopy(CN.PACKAGE_CLOSURE)
        try:
            CN.PACKAGE_CLOSURE.append(
                {"package": "mystery-pkg", "version": "0.0.0",
                 "role": "?", "status": "blocked"})
            problems = CN.check_invariants()
            self.assertTrue(
                any("mystery-pkg" in p for p in problems),
                f"unexpectedly clean: {problems}")
        finally:
            CN.PACKAGE_CLOSURE[:] = saved


class TestCliSchemaRegression(unittest.TestCase):
    MODULES = (("eco_simplex_chat", SC), ("eco_cardano_node", CN))

    def test_schema_keys(self) -> None:
        for _name, mod in self.MODULES:
            summary = mod.summarize()
            for key in ("schema", "tool", "tool_version", "compat",
                        "packages", "extensions", "ffm_manifest",
                        "admission", "totals"):
                self.assertIn(key, summary, f"{mod.TOOL}:{key}")
            self.assertEqual(summary["schema"], 1)
            for key in ("ghc_source", "ghc_source_profile", "jstg_abi",
                        "rts_abi", "jvm", "jvm_version", "machine",
                        "machine_model", "profiles"):
                self.assertTrue(summary["compat"][key],
                                f"{mod.TOOL}:compat:{key}")

    def test_check_exit_zero(self) -> None:
        for _name, mod in self.MODULES:
            self.assertEqual(mod.main(["--check"]), 0, mod.TOOL)

    def test_report_deterministic(self) -> None:
        for _name, mod in self.MODULES:
            first = mod.render_report(mod.summarize())
            second = mod.render_report(mod.summarize())
            self.assertEqual(first, second, mod.TOOL)
            digest = mod.report_digest(mod.summarize())
            self.assertRegex(digest, r"^[0-9a-f]{64}$")
            self.assertIn(digest, first)

    def test_json_report_files(self) -> None:
        for _name, mod in self.MODULES:
            with tempfile.TemporaryDirectory() as tmp:
                json_path = str(Path(tmp) / "summary.json")
                report_path = str(Path(tmp) / "REPORT.md")
                rc = mod.main(["--json", json_path,
                               "--report", report_path])
                self.assertEqual(rc, 0, mod.TOOL)
                doc = json.loads(Path(json_path).read_text(
                    encoding="utf-8"))
                self.assertEqual(doc["tool"], mod.TOOL)
                self.assertIn("Totals:", Path(report_path).read_text(
                    encoding="utf-8"))

    def test_default_prints_report(self) -> None:
        buf = io.StringIO()
        with redirect_stdout(buf):
            self.assertEqual(SC.main([]), 0)
        self.assertIn("ECO-SIMPLEX-CHAT", buf.getvalue())


if __name__ == "__main__":
    unittest.main()
