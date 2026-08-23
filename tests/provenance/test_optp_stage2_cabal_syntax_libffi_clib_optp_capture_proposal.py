#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP stage2 libffi-clib capture proposal tests (950000Z; fail-first on live)."""
from __future__ import annotations

import hashlib
import importlib.util
import io
import json
import os
import re
import unittest
from contextlib import redirect_stderr
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE = ROOT / "nix/optp_out_stable.py"
LIVE_NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
EV = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T950000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-clib-optp-capture-proposal"
)
REVIEW = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T960000Z-0020-p-det-optp-stage2-cabal-syntax-libffi-clib-optp-capture-review"
)
COMBINED = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T920000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-at-semantic"
)
PROPOSED = EV / "proposed_optp_out_stable.py"
BASE_COMBINED = COMBINED / "proposed_optp_out_stable.py"
WIRE940 = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T940000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-shadow-rsp-at-wire"
)
LIVE_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
BASE_COMBINED_SHA = (
    "d1cc1226efec139290ed60f189bde10869bbc18f0e2a75fb0339e79b73c8c2f4"
)
PROPOSED_SHA = (
    "0b4fe54e70276c9fcc9625af629a871e5ca99e40891e5912aa1eeb800df1a1c1"
)
STAGE2_LIBFFI_LOG_SHA = (
    "dc57ef771163caf3c45cec14ec03f7fc739be088ef12577e38b9722110215c56"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def _load(path: Path):
    spec = importlib.util.spec_from_file_location("optp_libffi_" + path.stem, path)
    if spec is None or spec.loader is None:
        raise AssertionError(path)
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


def _clear_env() -> None:
    for k in (
        "GHC_JVM_OPTP_CAPTURE",
        "GHC_JVM_OPTP_CAPTURE_V2",
        "GHC_JVM_OPTP_CAPTURE_PATH_TRACE",
        "GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE",
        "GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE",
    ):
        os.environ.pop(k, None)


def _enable_libffi_trace(mod) -> None:
    _clear_env()
    os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
    os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
    os.environ["GHC_JVM_OPTP_CAPTURE_PATH_TRACE"] = "1"
    os.environ["GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE"] = "1"
    mod.path_trace_reset()


def native_ghc_call_block(flake: str) -> str:
    match = re.search(
        r"native-ghc = pkgs\.callPackage \./nix/native-ghc\.nix \{.*?\n          \};",
        flake,
        re.S,
    )
    if not match:
        raise AssertionError("native-ghc callPackage block not found")
    return match.group(0)


class LibffiClibCaptureFailFirstTests(unittest.TestCase):
    def test_live_unchanged_no_libffi_capture(self) -> None:
        self.assertEqual(_sha256(LIVE), LIVE_SHA)
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        src = LIVE.read_text(encoding="utf-8")
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE", src)
        self.assertNotIn("OptPLibffiTrace", src)
        self.assertNotIn("libffi_trace_enabled", src)

    def test_proposed_extends_d1cc1226_combined_semantic(self) -> None:
        self.assertEqual(_sha256(PROPOSED), PROPOSED_SHA)
        self.assertEqual(_sha256(BASE_COMBINED), BASE_COMBINED_SHA)
        src = PROPOSED.read_text(encoding="utf-8")
        self.assertIn("approved_shadow_relative_at_token", src)
        self.assertIn("OptPLibffiTrace v1", src)
        self.assertIn("GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE", src)

    def test_940000Z_stage2_libffi_log_pinned(self) -> None:
        log = (
            WIRE940
            / "captured/xcgj3blfvrmkwcqg4ra07ls7l45ihh1c-ghc-jvm-native-oracle-9.14/"
            "stage2/logs/host/aarch64-apple-darwin/"
            "libffi-clib-3.5.2-5b7136032210c6a6043f23c131f562aec81019d6d7a720d6a992c62205c9977d"
        )
        self.assertEqual(_sha256(log), STAGE2_LIBFFI_LOG_SHA)
        text = log.read_text(encoding="utf-8")
        self.assertIn("OptPOutStableError", text)
        self.assertNotIn("OptPLibffiTrace", text)


class LibffiClibCaptureGatingTests(unittest.TestCase):
    def test_libffi_trace_off_by_default_and_requires_v2(self) -> None:
        mod = _load(PROPOSED)
        _clear_env()
        self.assertFalse(mod.libffi_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE"] = "1"
        self.assertFalse(mod.libffi_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        self.assertFalse(mod.libffi_trace_enabled())
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        self.assertTrue(mod.libffi_trace_enabled())

    def test_capture_without_libffi_flag_no_libffi_lines(self) -> None:
        mod = _load(PROPOSED)
        _clear_env()
        os.environ["GHC_JVM_OPTP_CAPTURE"] = "1"
        os.environ["GHC_JVM_OPTP_CAPTURE_V2"] = "1"
        cwd = "/build/stage2/src/libffi-clib-3.5.2"
        self.assertTrue(mod.is_libffi_invocation_cwd(cwd))
        mod.libffi_trace_record_enter(["--numeric-version"], cwd, "/out")
        self.assertEqual(mod._LIBFFI_TRACE_BUFFER, [])


class LibffiClibCaptureRoutingTests(unittest.TestCase):
    def test_stage_detection_from_cwd(self) -> None:
        mod = _load(PROPOSED)
        s1 = "/out/stage1/build/host/libffi-clib-3.5.2/dist"
        s2 = "/out/stage2/build/host/libffi-clib-3.5.2/dist"
        self.assertEqual(mod.libffi_stage_from_cwd(s1), "stage1")
        self.assertEqual(mod.libffi_stage_from_cwd(s2), "stage2")
        self.assertTrue(mod.is_libffi_invocation_cwd(s1))
        self.assertFalse(mod.is_libffi_invocation_cwd("/out/stage2/src/Cabal-syntax"))

    def test_enter_exit_lines_redacted(self) -> None:
        mod = _load(PROPOSED)
        _enable_libffi_trace(mod)
        mod.path_trace_begin_invocation()
        cwd = "/nix/store/abc-host/stage2/src/libffi-clib-3.5.2"
        mod.libffi_trace_record_enter(["--numeric-version"], cwd, "/out")
        mod.libffi_trace_record_exit(0)
        self.assertEqual(len(mod._LIBFFI_TRACE_BUFFER), 3)
        enter = mod._LIBFFI_TRACE_BUFFER[0]
        self.assertIn("phase=enter", enter)
        self.assertIn("stage=stage2", enter)
        self.assertIn("phase=branch", mod._LIBFFI_TRACE_BUFFER[1])
        self.assertIn("phase=exit rc=0", mod._LIBFFI_TRACE_BUFFER[2])
        joined = "\n".join(mod._LIBFFI_TRACE_BUFFER)
        self.assertNotIn("/nix/store/", joined)

    def test_error_path_emits_exc_capture(self) -> None:
        mod = _load(PROPOSED)
        _enable_libffi_trace(mod)
        mod.path_trace_begin_invocation()
        cwd = "/out/stage2/src/libffi-clib-3.5.2"
        mod.libffi_trace_record_enter(["-c", "Main.hs"], cwd, "/out")
        exc = mod.OptPOutStableError("missing source")
        mod.libffi_trace_record_exit(2, exc)
        buf = io.StringIO()
        with redirect_stderr(buf):
            mod.libffi_trace_emit_argv_capture(["-c", "Main.hs"], exc)
            self.assertIn("phase=error", mod._LIBFFI_TRACE_BUFFER[-1])
            mod.libffi_trace_flush()
        text = buf.getvalue()
        self.assertIn("OptPCaptureExc v1", text)
        self.assertIn("OptPArgvCapture v2", text)


class LibffiClibCaptureSemanticTests(unittest.TestCase):
    def test_semantic_round_trip_unchanged_when_trace_off(self) -> None:
        base = _load(BASE_COMBINED)
        prop = _load(PROPOSED)
        _clear_env()
        argv = ["--numeric-version"]
        rb = base.transform(argv, "/out", "/cwd")
        rp = prop.transform(argv, "/out", "/cwd")
        self.assertEqual(rb.argv, rp.argv)
        self.assertEqual(rb.passthrough, rp.passthrough)


class LibffiClibCaptureProposalMetaTests(unittest.TestCase):
    def test_no_routine_capture_in_live_flake(self) -> None:
        flake = FLAKE.read_text(encoding="utf-8")
        self.assertNotIn("native-ghc-capture-libffi", flake)
        block = native_ghc_call_block(flake)
        self.assertNotIn("optpCaptureBuild", block)
        self.assertNotIn("GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE", LIVE_NIX.read_text())

    def test_package_ordering_cabal_syntax_unevaluated(self) -> None:
        po = (EV / "package-ordering.md").read_text(encoding="utf-8")
        self.assertIn("Not reached", po)
        self.assertIn("unevaluated", po.lower())
        self.assertIn("libffi-clib", po)

    def test_capture_plan_cleanup_round_trip(self) -> None:
        plan = (EV / "capture-plan.md").read_text(encoding="utf-8")
        self.assertIn("Restore", plan)
        self.assertIn("de900dd4", plan)
        self.assertIn("native-ghc-capture-libffi", plan)
        frag = (EV / "proposed_native_ghc_libffi_trace.fragment").read_text()
        self.assertIn("GHC_JVM_OPTP_CAPTURE_LIBFFI_TRACE=1", frag)

    def test_measurements(self) -> None:
        m = json.loads((EV / "measurements.json").read_text(encoding="utf-8"))
        self.assertFalse(m["wired"])
        self.assertFalse(m["h2010_stage2_host_cabal_syntax_reached_940000Z"])
        self.assertEqual(m["proposed_helper_sha256"], PROPOSED_SHA)
        self.assertEqual(m["base_combined_semantic_sha256"], BASE_COMBINED_SHA)

    def test_review_may_diagnostic_capture_only(self) -> None:
        report = json.loads((REVIEW / "report.json").read_text(encoding="utf-8"))
        self.assertTrue(report["verdict"]["may_wire"])
        self.assertFalse(report["verdict"]["semantic_wire_may_proceed"])
        self.assertIn("LIBFFI", report["verdict"]["may_wire_scope"].upper())
        self.assertIn("0b4fe54e", report["verdict"]["may_wire_scope"])
        self.assertTrue(report["verdict"]["distinguishes_libffi_from_cabal_syntax"])


if __name__ == "__main__":
    unittest.main()
