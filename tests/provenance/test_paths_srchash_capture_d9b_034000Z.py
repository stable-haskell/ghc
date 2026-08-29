#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""034000Z D9b: opt-in Paths_* src-hash capture seam (design+tests; no launch).

Contract: oracle/0001/evidence/2026-08-26T034000Z-0020-rev47-d9a-paths-rewrite-callgraph-adversarial-review
"""
from __future__ import annotations

import concurrent.futures
import hashlib
import importlib.util
import json
import os
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/paths_srchash_capture.py"
PINNED_DOWNSWEEP = Path(
    "/nix/store/vxm9dwf6isypzsjrn16fyhh8gr19y17h-source/compiler/GHC/Driver/Downsweep.hs"
)
GHC_REV = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
ALLOW = frozenset({"Paths_Cabal", "Paths_haddock_api"})


def _load():
    spec = importlib.util.spec_from_file_location("paths_srchash_capture", LIVE)
    mod = importlib.util.module_from_spec(spec)
    assert spec.loader is not None
    spec.loader.exec_module(mod)
    return mod


def _clear_env() -> None:
    os.environ.pop("GHC_JVM_PATHS_SRCHASH_CAPTURE", None)
    os.environ.pop("GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR", None)


class PathsSrcHashCaptureCharacterization(unittest.TestCase):
    def setUp(self) -> None:
        _clear_env()
        self.assertTrue(LIVE.is_file(), f"missing capture module: {LIVE}")
        self.m = _load()

    def tearDown(self) -> None:
        _clear_env()

    def test_off_by_default_is_noop(self) -> None:
        self.assertFalse(self.m.capture_enabled())
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"] = td
            path = self.m.emit_capture_record(
                module="Paths_Cabal",
                unit_id="Cabal-3.17.0.1-inplace",
                ml_hs_file=str(Path(td) / "Paths_Cabal.hs"),
                src_hash_hex="eafa2c921a78178169d018b0f386ab51",
                maybe_buf=False,
            )
            self.assertIsNone(path)
            self.assertEqual(list(Path(td).glob("paths-srchash-*.json")), [])

    def test_allowlist_rejects_other_modules_when_on(self) -> None:
        os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"] = td
            path = self.m.emit_capture_record(
                module="Data.Maybe",
                unit_id="base",
                ml_hs_file=str(Path(td) / "Maybe.hs"),
                src_hash_hex="0" * 32,
                maybe_buf=False,
            )
            self.assertIsNone(path)
            self.assertEqual(list(Path(td).glob("paths-srchash-*.json")), [])

    def test_enabled_writes_unique_json_for_allowlisted_modules(self) -> None:
        os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"] = td
            hs = Path(td) / "autogen" / "Paths_Cabal.hs"
            hs.parent.mkdir(parents=True)
            hs.write_text("-- test\n", encoding="utf-8")
            digest = hashlib.md5(hs.read_bytes()).hexdigest()
            path = self.m.emit_capture_record(
                module="Paths_Cabal",
                unit_id="Cabal-3.17.0.1-inplace",
                ml_hs_file=str(hs.resolve()),
                src_hash_hex=digest,
                maybe_buf=False,
            )
            self.assertIsNotNone(path)
            assert path is not None
            rec = json.loads(Path(path).read_text(encoding="utf-8"))
            self.assertEqual(rec["schema"], self.m.SCHEMA)
            self.assertEqual(rec["module"], "Paths_Cabal")
            self.assertEqual(rec["unit_id"], "Cabal-3.17.0.1-inplace")
            self.assertEqual(rec["ml_hs_file"], str(hs.resolve()))
            self.assertEqual(rec["src_hash"], digest)
            self.assertEqual(rec["maybe_buf"], False)
            self.assertEqual(rec["ghc_rev_expected"], GHC_REV)
            # stderr marker text is stable and secret-free
            marker = self.m.format_stderr_marker(rec)
            self.assertTrue(marker.startswith(self.m.STDERR_PREFIX))
            self.assertNotIn("API", marker)
            self.assertNotIn("KEY", marker)

    def test_haddock_api_allowlisted(self) -> None:
        os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"] = td
            path = self.m.emit_capture_record(
                module="Paths_haddock_api",
                unit_id="haddock-api-2.33.0-inplace",
                ml_hs_file="/tmp/Paths_haddock_api.hs",
                src_hash_hex="f86ae5413fd67d6a5b707e07108c6b52",
                maybe_buf=True,
            )
            self.assertIsNotNone(path)
            rec = json.loads(Path(path).read_text(encoding="utf-8"))
            self.assertTrue(rec["maybe_buf"])

    def test_concurrent_emits_do_not_clobber(self) -> None:
        os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"] = td

            def one(i: int) -> str | None:
                return self.m.emit_capture_record(
                    module="Paths_Cabal",
                    unit_id=f"unit-{i}",
                    ml_hs_file=f"/tmp/Paths_Cabal-{i}.hs",
                    src_hash_hex=f"{i:032x}",
                    maybe_buf=False,
                )

            with concurrent.futures.ThreadPoolExecutor(max_workers=8) as ex:
                paths = list(ex.map(one, range(24)))
            self.assertEqual(len([p for p in paths if p]), 24)
            files = list(Path(td).glob("paths-srchash-*.json"))
            self.assertEqual(len(files), 24)
            units = {json.loads(p.read_text(encoding="utf-8"))["unit_id"] for p in files}
            self.assertEqual(len(units), 24)

    def test_fingerprint_show_hex_matches_show_iface_shape(self) -> None:
        # Fingerprint Show = hex16(w1)+hex16(w2), lowercase, zero-padded (Type.hs:38-44)
        self.assertEqual(
            self.m.fingerprint_words_to_show_hex(0xEafa2C921A781781, 0x69D018B0F386AB51),
            "eafa2c921a78178169d018b0f386ab51",
        )
        self.assertRegex(
            self.m.fingerprint_words_to_show_hex(1, 2),
            r"^[0-9a-f]{32}$",
        )

    def test_hook_applies_to_pinned_downsweep_and_is_default_off(self) -> None:
        self.assertTrue(PINNED_DOWNSWEEP.is_file())
        raw = PINNED_DOWNSWEEP.read_text(encoding="utf-8")
        self.assertIn("summariseModuleWithSource", raw)
        self.assertIn("src_fn = expectJust (ml_hs_file location)", raw)
        with tempfile.TemporaryDirectory() as td:
            dest = Path(td) / "Downsweep.hs"
            result = self.m.apply_downsweep_capture_hook(PINNED_DOWNSWEEP, dest)
            self.assertTrue(result["ok"])
            text = dest.read_text(encoding="utf-8")
            self.assertIn("capturePathsSrcHashIfEnabled", text)
            self.assertIn("GHC_JVM_PATHS_SRCHASH_CAPTURE", text)
            self.assertIn("Paths_Cabal", text)
            self.assertIn("Paths_haddock_api", text)
            # Call site inside new_summary after src_hash is known
            self.assertIn("liftIO $ capturePathsSrcHashIfEnabled mod src_fn src_hash", text)
            # Default-off: gated on exact "1"
            self.assertIn('Just "1"', text)
            # Idempotent
            result2 = self.m.apply_downsweep_capture_hook(dest, dest)
            self.assertTrue(result2["ok"])
            self.assertTrue(result2.get("already_applied") or result2.get("ok"))

    def test_allowlist_constant_matches_contract(self) -> None:
        self.assertEqual(set(self.m.ALLOWED_MODULES), set(ALLOW))

    def test_default_env_values_do_not_enable(self) -> None:
        for bad in ("", "0", "true", "TRUE", "yes", "2"):
            os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE"] = bad
            self.assertFalse(self.m.capture_enabled(), bad)

    def test_relative_or_store_capture_dir_rejected(self) -> None:
        os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE"] = "1"
        for bad in ("relative/out", "/nix/store/deadbeef-source", "/nix/store"):
            os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"] = bad
            self.assertIsNone(self.m.capture_dir(), bad)
            path = self.m.emit_capture_record(
                module="Paths_Cabal",
                unit_id="u",
                ml_hs_file="/tmp/Paths_Cabal.hs",
                src_hash_hex="0" * 32,
                maybe_buf=False,
            )
            self.assertIsNone(path, bad)

    def test_oversize_record_is_skipped_not_truncated(self) -> None:
        os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE"] = "1"
        with tempfile.TemporaryDirectory() as td:
            os.environ["GHC_JVM_PATHS_SRCHASH_CAPTURE_DIR"] = td
            path = self.m.emit_capture_record(
                module="Paths_Cabal",
                unit_id="u",
                ml_hs_file="/tmp/" + ("x" * (self.m.MAX_RECORD_BYTES + 64)),
                src_hash_hex="0" * 32,
                maybe_buf=False,
            )
            self.assertIsNone(path)
            self.assertEqual(list(Path(td).glob("paths-srchash-*.json")), [])

    def test_hook_swallows_io_and_is_not_live_wired(self) -> None:
        self.assertTrue(PINNED_DOWNSWEEP.is_file())
        with tempfile.TemporaryDirectory() as td:
            dest = Path(td) / "Downsweep.hs"
            result = self.m.apply_downsweep_capture_hook(PINNED_DOWNSWEEP, dest)
            self.assertTrue(result["ok"])
            text = dest.read_text(encoding="utf-8")
            self.assertIn("Control.Exception.handle", text)
            self.assertIn("SomeException", text)
            self.assertIn("isAbsolute dest", text)
            self.assertIn('/nix/store/', text)
        native = ROOT / "nix" / "native-ghc.nix"
        self.assertTrue(native.is_file())
        live = native.read_text(encoding="utf-8")
        self.assertNotIn("paths_srchash_capture", live)
        self.assertNotIn("GHC_JVM_PATHS_SRCHASH_CAPTURE", live)

    def test_hook_exception_handler_avoids_scoped_type_variables(self) -> None:
        """RG48-P1-01: no typed-lambda pattern; named SomeException -> IO () handler."""
        self.assertTrue(PINNED_DOWNSWEEP.is_file())
        pin_langs = PINNED_DOWNSWEEP.read_text(encoding="utf-8").splitlines()[:20]
        self.assertFalse(
            any("ScopedTypeVariables" in line for line in pin_langs),
            "pinned Downsweep must lack ScopedTypeVariables (RG48 premise)",
        )
        with tempfile.TemporaryDirectory() as td:
            dest = Path(td) / "Downsweep.hs"
            result = self.m.apply_downsweep_capture_hook(PINNED_DOWNSWEEP, dest)
            self.assertTrue(result["ok"])
            text = dest.read_text(encoding="utf-8")
            # Reject forms that need ScopedTypeVariables on the pin
            self.assertNotRegex(
                text,
                r":: Control\.Exception\.SomeException\)\s*->",
                msg="typed lambda pattern requires ScopedTypeVariables",
            )
            self.assertNotIn("LANGUAGE ScopedTypeVariables", text)
            # Accept locally named handler with explicit top-level-style signature
            self.assertIn(
                "ignorePathsSrcHashCaptureExc :: Control.Exception.SomeException -> IO ()",
                text,
            )
            self.assertIn(
                "Control.Exception.handle ignorePathsSrcHashCaptureExc",
                text,
            )
            # Exact call placement + idempotence on pristine pin
            self.assertIn(
                "liftIO $ capturePathsSrcHashIfEnabled mod src_fn src_hash "
                "(Data.Maybe.isJust maybe_buf)",
                text,
            )
            marker = "-- BEGIN GHC_JVM_PATHS_SRCHASH_CAPTURE HOOK"
            self.assertEqual(text.count(marker), 1)
            result2 = self.m.apply_downsweep_capture_hook(dest, dest)
            self.assertTrue(result2["ok"])
            self.assertTrue(result2.get("already_applied"))
            text2 = dest.read_text(encoding="utf-8")
            self.assertEqual(text2.count(marker), 1)
            self.assertEqual(
                text2.count(
                    "liftIO $ capturePathsSrcHashIfEnabled mod src_fn src_hash"
                ),
                1,
            )


class D10WrapperPathsCensus(unittest.TestCase):
    """Optional D10: wrappers must not rewrite Paths_*.hs content."""

    def test_optp_and_cabal_e1_do_not_write_paths_hs(self) -> None:
        m = _load()
        census = m.d10_wrapper_paths_census(ROOT)
        self.assertTrue(census["ok"])
        self.assertEqual(census["paths_hs_content_writers"], [])
        self.assertIn("materialize_include_tree_copies_to_shadow_only", census["notes"])
        self.assertTrue(census["option_a_present"])
        self.assertIn("option_a_paths_out_placeholder_call_site", census["notes"])


if __name__ == "__main__":
    unittest.main()
