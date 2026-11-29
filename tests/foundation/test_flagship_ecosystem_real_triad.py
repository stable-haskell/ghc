# SPDX-License-Identifier: Apache-2.0
"""Flagship ecosystem real-build triad: cabal-install, pandoc, ghcup.

``+`` legs assert real artifact provenance: the Nix-pinned
``cabal-install-3.17.0.1`` CLI, a real ``Cabal-syntax`` core-module
compile & run, the pinned ``pandoc`` binary conversion, and a real
``hsc2hs`` build + ``.hsc`` staging run (ghcup toolchain component),
all byte-exact with SHA-256 digests, Nix-store-only inputs
(``INV-FFI-004``) and zero kernel-probe substitution
(``INV-TEST-002``/``INV-TEST-004``).

``-`` legs assert fail-closed refusal: tampered sources, binaries,
expected bytes, and receipt digests are all refused deterministically.

Regression legs pin the exact expected bytes, the receipt schema, the
offline-only invariant, and the slot-disjointness contract (this lane
never imports nor writes the slot-2 ``run_flagship_tools_real`` or
slot-3 ``run_flagship_real_builds``/``flagship-native-deps`` files).
"""

from __future__ import annotations

import copy
import json
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_flagship_apps_ecosystem_real as H


class EcosystemRealTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="eco-ecosystem-triad-")
        cls.workdir = Path(cls._tmp.name) / "work"
        cls.rec = H.run_all(cls.workdir)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    # -- +: real artifact provenance -------------------------------------

    def test_cabal_binary_cli_executed(self) -> None:
        cabal = self.rec["packages"]["cabal-install"]
        self.assertEqual(cabal["status"], "EXECUTED")
        self.assertEqual(cabal["variant"], "stock-stable-ghc")
        self.assertFalse(cabal["kernel_probe_substitution"])
        self.assertEqual(cabal["cli_version_stdout"],
                         H.EXPECTED_CABAL_VERSION.decode("utf-8"))
        self.assertEqual(cabal["cli_numeric_stdout"],
                         H.EXPECTED_CABAL_NUMERIC.decode("utf-8"))
        self.assertTrue(
            H.verify_sha256(Path(cabal["binary"]), cabal["binary_sha256"]))

    def test_cabal_core_modules_compiled_and_run(self) -> None:
        cabal = self.rec["packages"]["cabal-install"]
        self.assertEqual(cabal.get("core_compile"), "EXECUTED")
        self.assertEqual(cabal["core_stdout"],
                         H.EXPECTED_CABAL_CORE.decode("utf-8"))
        core_bin = self.workdir / "cabal" / "cabal-core-probe"
        self.assertTrue(core_bin.is_file())
        self.assertTrue(H.verify_sha256(core_bin,
                                        cabal["core_binary_sha256"]))
        for digest in cabal["source_provenance"].values():
            self.assertEqual(len(digest), 64)

    def test_pandoc_binary_conversion_executed(self) -> None:
        pandoc = self.rec["packages"]["pandoc"]
        self.assertEqual(pandoc["status"], "EXECUTED")
        self.assertFalse(pandoc["kernel_probe_substitution"])
        self.assertEqual(pandoc["conversion_stdout"],
                         H.EXPECTED_PANDOC_HTML.decode("utf-8"))
        self.assertTrue(H.verify_sha256(Path(pandoc["binary"]),
                                        pandoc["binary_sha256"]))

    def test_ghcup_binary_honestly_missing_hsc2hs_real(self) -> None:
        ghcup = self.rec["packages"]["ghcup"]
        missing = ghcup["ghcup_binary"]
        self.assertEqual(missing["status"], "MISSING_OFFLINE_TARBALL")
        self.assertTrue(missing["missing"])
        self.assertFalse(missing["kernel_probe_substitution"])
        hsc = ghcup["hsc2hs_toolchain"]
        self.assertEqual(hsc["status"], "EXECUTED")
        self.assertFalse(hsc["kernel_probe_substitution"])
        self.assertEqual(hsc["cli_version_stdout"],
                         H.EXPECTED_HSC2HS_VERSION.decode("utf-8"))
        self.assertEqual(hsc["staged_splice_line"],
                         H.EXPECTED_HSC_MINI_LINE.decode("utf-8"))
        self.assertTrue(H.verify_sha256(Path(hsc["binary"]),
                                        hsc["binary_sha256"]))

    def test_offline_nix_only(self) -> None:
        offline = self.rec["inv_ffi_004"]
        self.assertTrue(offline["ok"])
        self.assertEqual(offline["violations"], [])
        for root in offline["roots"]:
            self.assertTrue(
                root.startswith("/nix/store/") or
                root.startswith(str(ROOT)),
                f"non-offline root: {root}")
            for bad in ("/opt/homebrew", "/usr/local", "/opt/local"):
                self.assertFalse(root == bad or root.startswith(bad + "/"))

    def test_variants_honest(self) -> None:
        variants = self.rec["variants"]
        self.assertTrue(variants["stock-stable-ghc"]["available"])
        for name in ("ghc-ng-ncg", "temurin-jar"):
            self.assertFalse(variants[name]["available"])
            self.assertTrue(variants[name]["reason"])

    def test_check_receipt_passes(self) -> None:
        receipt = self.workdir / "receipt.json"
        receipt.write_text(json.dumps(self.rec, indent=2, sort_keys=True),
                           encoding="utf-8")
        H.check_receipt(self.workdir, receipt)

    # -- -: fail-closed refusal ------------------------------------------

    def test_tampered_stdout_refused(self) -> None:
        self.assertFalse(H.verify_bytes(b"cabal-core ok version=3.17.0.2\n",
                                        H.EXPECTED_CABAL_CORE))
        self.assertFalse(H.verify_bytes(b"", H.EXPECTED_CABAL_CORE))
        self.assertFalse(H.verify_bytes(H.EXPECTED_PANDOC_HTML, b""))
        self.assertFalse(H.verify_bytes(H.EXPECTED_PANDOC_HTML,
                                        H.EXPECTED_PANDOC_HTML + b" "))

    def test_tampered_source_file_refused(self) -> None:
        mini = self.workdir / "ghcup" / "Mini.hs"
        self.assertTrue(mini.is_file())
        good = H.sha256_file(mini)
        with open(mini, "r+b") as fh:
            blob = bytearray(fh.read())
            blob[len(blob) // 2] ^= 0x01
            fh.seek(0)
            fh.write(blob)
        self.assertFalse(H.verify_sha256(mini, good))

    def test_tampered_receipt_stdout_refused(self) -> None:
        bad = copy.deepcopy(self.rec)
        bad["packages"]["pandoc"]["conversion_stdout"] += " "
        receipt = self.workdir / "receipt-bad-stdout.json"
        receipt.write_text(json.dumps(bad), encoding="utf-8")
        with self.assertRaises(H.StepError):
            H.check_receipt(self.workdir, receipt)

    def test_tampered_receipt_digest_refused(self) -> None:
        bad = copy.deepcopy(self.rec)
        bad["packages"]["cabal-install"]["binary_sha256"] = "0" * 64
        receipt = self.workdir / "receipt-bad-digest.json"
        receipt.write_text(json.dumps(bad), encoding="utf-8")
        with self.assertRaises(H.StepError):
            H.check_receipt(self.workdir, receipt)

    def test_wrong_schema_receipt_refused(self) -> None:
        bad = copy.deepcopy(self.rec)
        bad["schema"] = 999
        receipt = self.workdir / "receipt-bad-schema.json"
        receipt.write_text(json.dumps(bad), encoding="utf-8")
        with self.assertRaises(H.StepError):
            H.check_receipt(self.workdir, receipt)

    def test_unreadable_receipt_refused(self) -> None:
        with self.assertRaises(H.StepError):
            H.check_receipt(self.workdir,
                            self.workdir / "does-not-exist.json")

    # -- regression pins ---------------------------------------------------

    def test_pinned_bytes(self) -> None:
        self.assertEqual(
            H.EXPECTED_CABAL_VERSION,
            b"cabal-install version 3.17.0.1\n"
            b"compiled using version 3.17.0.1 of the Cabal library \n")
        self.assertEqual(H.EXPECTED_CABAL_NUMERIC, b"3.17.0.1\n")
        self.assertEqual(
            H.EXPECTED_CABAL_CORE,
            b"cabal-core ok version=3.17.0.1\n"
            b"range=>=3.0 && <4 within=True\n")
        self.assertEqual(H.EXPECTED_PANDOC_VERSION_FIRST, b"pandoc 3.7.0.2")
        self.assertEqual(
            H.EXPECTED_PANDOC_HTML,
            b"<h1 id=\"hello\">hello</h1>\n"
            b"<p>A paragraph with <em>emphasis</em> and "
            b"<code>code</code>.</p>\n")
        self.assertEqual(H.EXPECTED_HSC2HS_VERSION, b"hsc2hs version 0.68.10\n")
        self.assertEqual(H.EXPECTED_HSC_MINI_LINE, b"sizeOfInt = (4)")

    def test_receipt_schema_and_provenance_shape(self) -> None:
        self.assertEqual(self.rec["schema"], 1)
        self.assertEqual(self.rec["tool"],
                         "run_flagship_apps_ecosystem_real.py")
        self.assertFalse(self.rec["kernel_probe_substitution"])
        for key in ("ghc_source_profile", "jstg_abi", "rts_abi",
                    "jvm_version", "machine_model", "profiles"):
            self.assertIn(key, self.rec["compat_profile"])
        self.assertEqual(set(self.rec["packages"]),
                         {"cabal-install", "pandoc", "ghcup"})

    def test_slot_disjointness(self) -> None:
        import ast as _ast
        path = (ROOT / "scripts"
                / "run_flagship_apps_ecosystem_real.py")
        tree = _ast.parse(path.read_text(encoding="utf-8"))
        imported: set[str] = set()
        for node in _ast.walk(tree):
            if isinstance(node, _ast.Import):
                imported.update(a.name.split(".")[0] for a in node.names)
            elif isinstance(node, _ast.ImportFrom) and node.module:
                imported.add(node.module.split(".")[0])
        # No code dependency on either neighbouring slot lane (prose
        # mentions of their file names in the docstring are allowed).
        for mod in ("run_flagship_tools_real", "run_flagship_real_builds",
                    "eco_simplex_chat", "eco_cardano_node",
                    "eco_cabal_install", "eco_pandoc", "eco_ghcup"):
            self.assertNotIn(mod, imported)
        # No shared output files: this lane owns its receipt and module.
        self.assertEqual(H.TOOL, "run_flagship_apps_ecosystem_real.py")
        self.assertEqual(H.RECEIPT_REL,
                         Path("docs/reports/flagship-ecosystem-real-receipt"
                              ".json"))

    def test_no_kernel_probe_substitution_anywhere(self) -> None:
        for name, pkg in self.rec["packages"].items():
            if name == "ghcup":
                for subrec in pkg.values():
                    self.assertFalse(subrec["kernel_probe_substitution"])
            else:
                self.assertFalse(pkg["kernel_probe_substitution"])


if __name__ == "__main__":
    unittest.main()
