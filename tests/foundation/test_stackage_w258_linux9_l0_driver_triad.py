# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for the w258-15 Stackage L0..L3 live driver.

Regression: ``run_stackage_conformance.py`` had no ``--linux9`` /
``--target-variant`` / ``--emit-receipt`` surface (the ``linux9-l0``
subcommand did not exist, so ``argparse`` exited ``2`` on any live
campaign plan), and cached package receipts carried no
``pkg_cas_epoch``: a receipt cached under older compiler/RTS bytes was
silently re-served after a toolchain change (``INV-COMP-008``
violation). Re-emitting over a stale-epoch cache without
``--force-refresh`` is now refused and the stale file is left
untouched.

Positive (+): ``--linux9`` (and the ``linux-9`` alias) resolve to the
canonical ``x86_64-linux-9`` builder with ``x86_64-linux`` arch;
explicit ``--target-variant`` keys are returned in canonical
``VARIANT_ORDER`` order regardless of CLI spelling; the default is the
canonical four (``temurin-jar``, ``graal-jar``, ``ghc-ng-ncg``,
``stock``); a dry-run receipt passes the real
``ingest_stackage_results.check_receipt`` gates verbatim for the
expected host and layer; the remote matrix argv routes through
``scripts/remote_ssh.sh`` with the canonical host; a same-epoch cache
re-emit merges additively (executed cells survive the re-plan).

Negative (-): unknown ``--target-variant`` keys, duplicate keys, bad
``--layer`` values, malformed ``--package`` pins, ``--linux9`` combined
with a Darwin ``--remote-host``, a receipt whose provenance names the
wrong host/arch, a synthetic-corpus fingerprint in the payload, and a
stale ``.pkg-cas`` cache entry are all refused fail-closed (exit ``2``
/ non-empty problem list / ``ValueError``); ``--force-refresh``
quarantines (renames, never deletes) stale cache files.
"""

from __future__ import annotations

import importlib.util
import json
import sys
import unittest
from pathlib import Path

REPO = Path(__file__).resolve().parents[2]
SCRIPTS = REPO / "scripts"
if str(SCRIPTS) not in sys.path:
    sys.path.insert(0, str(SCRIPTS))


def _load(name):
    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


matrix = _load("run_stackage_matrix")
ingest = _load("ingest_stackage_results")
driver = _load("run_stackage_conformance")

CANONICAL_FOUR = ["stock", "ghc-ng-ncg", "temurin-jar", "graal-jar"]
PINS = [("text", "2.1"), ("bytestring", "0.12")]


def _fresh_tmp(testcase, name="cache") -> Path:
    d = Path(testcase._tmp_root) / name  # noqa: SLF001
    d.mkdir(parents=True, exist_ok=True)
    return d


class W258Linux9DriverTriad(unittest.TestCase):
    def setUp(self):
        import tempfile

        self._tmp = tempfile.TemporaryDirectory(prefix="w258-l0-")
        self._tmp_root = self._tmp.name
        self.addCleanup(self._tmp.cleanup)

    # -- regression: the missing surface + silent stale-cache serving -----

    def test_regression_linux9_l0_subcommand_exists(self):
        """The live-driver subcommand and its flags parse (was exit 2)."""
        args = driver.build_parser().parse_args([
            "linux9-l0", "--linux9",
            "--target-variant", "stock",
            "--package", "text==2.1",
            "--emit-receipt", str(Path(self._tmp_root) / "r.json"),
            "--dry-run",
        ])
        self.assertEqual(args.command, "linux9-l0")
        self.assertTrue(args.linux9)
        self.assertEqual(args.target_variant, ["stock"])

    def test_regression_stale_epoch_cache_refused_without_force(self):
        """A stale-epoch cached receipt is refused and left untouched."""
        out = Path(self._tmp_root) / "receipt.json"
        epoch = driver.compute_pkg_cas_epoch()
        doc = driver.build_w258_receipt(
            packages=PINS, variants=["stock"], host="x86_64-linux-9",
            layer="L0", epoch=epoch,
        )
        self.assertEqual(driver.emit_w258_receipt(
            out, doc, current_epoch=epoch,
            expected_host="x86_64-linux-9", expected_layer="L0"), [])
        before = out.read_bytes()
        stale_epoch = dict(epoch, compiler="000000000000")
        problems = driver.emit_w258_receipt(
            out, doc, current_epoch=stale_epoch,
            expected_host="x86_64-linux-9", expected_layer="L0")
        self.assertTrue(any("stale-pkg-cas-epoch" in p for p in problems))
        self.assertEqual(out.read_bytes(), before)

    # -- positive (+) ------------------------------------------------------

    def test_positive_linux9_host_resolution(self):
        """``--linux9`` and the short alias pin the canonical builder."""
        for raw, flag in (("x86_64-linux-9", True), ("linux-9", True),
                          ("x86_64-linux-9", False), (None, True)):
            with self.subTest(raw=raw, flag=flag):
                host = driver.resolve_w258_host(raw, flag)
                self.assertEqual(host, "x86_64-linux-9")
                self.assertEqual(matrix.host_os_arch(host), "x86_64-linux")

    def test_positive_variants_follow_variant_order(self):
        """Requested keys come back in VARIANT_ORDER, not CLI order."""
        self.assertEqual(
            driver.parse_target_variants(
                ["graal-jar,stock", "temurin-jar", "ghc-ng-ncg"]),
            CANONICAL_FOUR,
        )
        self.assertEqual(driver.parse_target_variants([]), CANONICAL_FOUR)
        self.assertEqual(
            set(driver.canonical_w258_variants()), driver.W258_WANTED_VARIANTS)

    def test_positive_receipt_passes_ingest_gates_verbatim(self):
        """The emitted receipt is ingest-admissible for host+layer."""
        epoch = driver.compute_pkg_cas_epoch()
        doc = driver.build_w258_receipt(
            packages=PINS, variants=CANONICAL_FOUR,
            host="linux-9", layer="L0", epoch=epoch)
        self.assertEqual(doc["remote_host"], "x86_64-linux-9")
        self.assertEqual(doc["remote_arch"], "x86_64-linux")
        problems = ingest.check_receipt(
            doc, expected_host="x86_64-linux-9", expected_layer="L0")
        self.assertEqual(problems, [])
        self.assertEqual(len(doc["cells"]), len(PINS) * len(CANONICAL_FOUR))

    def test_positive_dry_run_emits_and_ingest_dry_run_accepts(self):
        """CLI dry-run emits a receipt the ingest CLI accepts (exit 0)."""
        out = Path(self._tmp_root) / "plan.json"
        code = driver.main([
            "linux9-l0", "--linux9",
            "--package", "text==2.1",
            "--emit-receipt", str(out), "--dry-run"])
        self.assertEqual(code, 0)
        self.assertTrue(out.is_file())
        problems = ingest.check_receipt(
            json.loads(out.read_text(encoding="utf-8")),
            expected_host="x86_64-linux-9", expected_layer="L0")
        self.assertEqual(problems, [])

    def test_positive_remote_argv_uses_remote_ssh_canonical_host(self):
        """Remote execution routes via remote_ssh.sh (never local build)."""
        argv = driver.w258_remote_matrix_argv(
            "linux-9", ["stock", "temurin-jar"], "L0",
            driver.W258_REMOTE_CHECKOUT, ["text"])
        self.assertEqual(Path(argv[0]), REPO / "scripts" / "remote_ssh.sh")
        self.assertEqual(argv[1], "x86_64-linux-9")
        self.assertIn("nix", argv)
        self.assertIn("develop", argv)
        script = driver.W258_REMOTE_CHECKOUT + "/scripts/run_stackage_matrix.py"
        self.assertIn(script, argv)
        self.assertIn("--packages", argv)
        self.assertEqual(argv[argv.index("--packages") + 1], "text")
        self.assertIn("--variant", argv)
        self.assertLess(argv.index("--variant"), len(argv) - 1)
        with self.assertRaises(ValueError):
            driver.w258_remote_matrix_argv(
                "linux-9", ["stock"], "L0",
                driver.W258_REMOTE_CHECKOUT, [])

    def test_positive_remote_epoch_output_parses(self):
        """Well-formed sha256sum output yields the producer epoch."""
        lines = []
        for component, paths in driver.PKG_CAS_EPOCH_COMPONENTS.items():
            for rel in paths:
                lines.append("a" * 63 + "0  %s/%s"
                             % (driver.W258_REMOTE_CHECKOUT, rel))
        epoch = driver.parse_remote_epoch_output("\n".join(lines) + "\n")
        self.assertEqual(sorted(epoch),
                         sorted(driver.PKG_CAS_EPOCH_COMPONENTS))
        self.assertTrue(all(len(v) == 12 for v in epoch.values()))

    def test_positive_same_epoch_reemit_merges_executed_cells(self):
        """Same-epoch re-emit keeps executed cells (additive, no clobber)."""
        out = Path(self._tmp_root) / "receipt.json"
        epoch = driver.compute_pkg_cas_epoch()
        variants = ["stock"]
        doc = driver.build_w258_receipt(
            packages=PINS, variants=variants, host="x86_64-linux-9",
            layer="L0", epoch=epoch)
        self.assertEqual(driver.emit_w258_receipt(
            out, doc, current_epoch=epoch,
            expected_host="x86_64-linux-9", expected_layer="L0"), [])
        stored = json.loads(out.read_text(encoding="utf-8"))
        key = "text\x00stock"
        stored["cells"][key]["status"] = "PASS"
        stored["cells"][key]["diff_vs_stock"] = "PENDING"
        out.write_text(json.dumps(stored, indent=2, sort_keys=True) + "\n",
                       encoding="utf-8")
        self.assertEqual(driver.emit_w258_receipt(
            out, doc, current_epoch=epoch,
            expected_host="x86_64-linux-9", expected_layer="L0"), [])
        merged = json.loads(out.read_text(encoding="utf-8"))
        self.assertEqual(merged["cells"][key]["status"], "PASS")

    # -- negative (-) ------------------------------------------------------

    def test_negative_remote_epoch_output_refused(self):
        """Malformed or incomplete epoch output never stamps a receipt."""
        with self.assertRaises(ValueError):
            driver.parse_remote_epoch_output(
                "not-a-digest  /build/x/scripts/compiler_variants.py\n")
        with self.assertRaises(ValueError):
            driver.parse_remote_epoch_output(
                "sha256sum: cannot access missing: No such file\n")
        with self.assertRaises(ValueError):
            driver.parse_remote_epoch_output("")

    def test_negative_unknown_duplicate_variant_refused(self):
        """Unknown and duplicated variant keys fail closed."""
        with self.assertRaises(ValueError):
            driver.parse_target_variants(["temurin-jarr"])
        with self.assertRaises(ValueError):
            driver.parse_target_variants(["stock", "stock"])
        with self.assertRaises(ValueError):
            driver.parse_target_variants(["ghc-ng-wasmgc-custom"])

    def test_negative_bad_layer_package_and_host_refused(self):
        """Bad layer, malformed pins, and host contradictions exit 2."""
        with self.assertRaises(ValueError):
            driver.parse_w258_layer("L9")
        with self.assertRaises(ValueError):
            driver.parse_package_pin("text-2.1")
        with self.assertRaises(ValueError):
            driver.parse_package_pin("==2.1")
        with self.assertRaises(ValueError):
            driver.resolve_w258_host("aarch64-darwin-3.lan", True)
        code = driver.main(["linux9-l0", "--linux9",
                            "--remote-host", "aarch64-darwin-3.lan",
                            "--package", "text==2.1", "--dry-run"])
        self.assertEqual(code, 2)
        code = driver.main(["linux9-l0", "--linux9",
                            "--target-variant", "nope",
                            "--package", "text==2.1", "--dry-run"])
        self.assertEqual(code, 2)
        with self.assertRaises(ValueError):  # empty selection never plans
            driver.build_w258_receipt(
                packages=[], variants=["stock"], host="x86_64-linux-9",
                layer="L0", epoch=driver.compute_pkg_cas_epoch())

    def test_negative_foreign_receipt_refused_by_ingest(self):
        """Wrong-host provenance and synthetic payloads never ingest."""
        epoch = driver.compute_pkg_cas_epoch()
        doc = driver.build_w258_receipt(
            packages=PINS, variants=["stock"], host="x86_64-linux-9",
            layer="L0", epoch=epoch)
        problems = ingest.check_receipt(
            doc, expected_host="aarch64-darwin-3.lan",
            expected_layer="L0")
        self.assertTrue(problems)
        tainted = json.loads(json.dumps(doc))
        first_key = sorted(tainted["cells"])[0]
        tainted["cells"][first_key]["note"] = "WasmGcLiveWasiEmitter probe"
        problems = ingest.check_receipt(
            tainted, expected_host="x86_64-linux-9",
            expected_layer="L0")
        self.assertTrue(problems)

    def test_negative_stale_pkg_cas_dir_refused_then_quarantined(self):
        """Stale cache entries block the run; --force-refresh quarantines."""
        cache = _fresh_tmp(self)
        epoch = driver.compute_pkg_cas_epoch()
        good = driver.build_w258_receipt(
            packages=PINS, variants=["stock"], host="x86_64-linux-9",
            layer="L0", epoch=epoch)
        (cache / "fresh.json").write_text(json.dumps(good), encoding="utf-8")
        stale_doc = json.loads(json.dumps(good))
        stale_doc["pkg_cas_epoch"] = dict(epoch, rts="ffffffffffff")
        (cache / "stale.json").write_text(json.dumps(stale_doc),
                                           encoding="utf-8")
        fresh, stale = driver.find_stale_cached_receipts(cache, epoch)
        self.assertEqual([p.name for p in fresh], ["fresh.json"])
        self.assertEqual([p.name for p in stale], ["stale.json"])
        code = driver.main([
            "linux9-l0", "--linux9", "--package", "text==2.1",
            "--pkg-cas-dir", str(cache), "--dry-run"])
        self.assertEqual(code, 2)
        self.assertTrue((cache / "stale.json").is_file())  # untouched
        code = driver.main([
            "linux9-l0", "--linux9", "--package", "text==2.1",
            "--pkg-cas-dir", str(cache), "--force-refresh", "--dry-run"])
        self.assertEqual(code, 0)
        self.assertFalse((cache / "stale.json").exists())
        self.assertEqual(len(list(cache.glob("stale.stale-*.json"))), 1)
        self.assertTrue((cache / "fresh.json").is_file())


if __name__ == "__main__":
    unittest.main()
