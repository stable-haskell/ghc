#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P-DET-OPTP-H2010-PROBE-TRACE capture wire tests (860000Z).

850000Z MAY: one supervised capture; live restored post-capture.
Pins ord=1 probe match + post-match shadow-relative escape.
"""
from __future__ import annotations

import hashlib
import json
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LIVE_NIX = ROOT / "nix/native-ghc.nix"
FLAKE = ROOT / "flake.nix"
LIVE_HELPER = ROOT / "nix/optp_out_stable.py"
WIRE = ROOT / (
    "oracle/0001/evidence/"
    "2026-08-23T860000Z-0020-p-det-optp-stage2-cabal-syntax-haskell2010-probe-trace-wire"
)
CAPTURE = WIRE / "captured/cabal-syntax-optp-h2010-probe-trace-capture.txt"
PKG_LOG = (
    WIRE
    / "captured/q1ggqd1l8xz3pq7bwx16k08xzydbrg8j/stage2-logs/host/aarch64-apple-darwin/Cabal-syntax-3.17.0.0"
)
LIVE_NIX_SHA = "33b3e1f482e2e9bb12953707b972c7140ebcceb1b1848b2c8f30ee347ede56ae"
LIVE_FLAKE_SHA = "da4f6fc3a797ef47bb9794912830adf201d9d2dbbca3ebc6b1193ddb74d077b2"
LIVE_HELPER_SHA = (
    "de900dd4e8a47b4e9c43e8e8df257c09bcdfc00b9c8ce13d45a92d3d79510d14"
)
CAPTURE_FILE_SHA = (
    "b0a9ceb5fbb3ed138530094d1459eab16ba15dbb41c73422682c8ebf3cbcc0b9"
)
PREDICATE_LINE_SHA = (
    "501c5630cec99032a3766173689a3dbbe9750a0b1958fc688ddc5f34fd72ed81"
)
BRANCH_LINE_SHA = (
    "10e57f04377aa7bb3a32979c49707c5503a7b889edd34ca1e9996acfe65bad82"
)
SHADOW_LINE_SHA = (
    "61c89356a1c329971227d06a4a4740ff3ac7437fb2efa1a2914c07827b91a24b"
)
EXC_LINE_SHA = (
    "beee8a52ed7eacb52022d89ec56d6fe49d582e8f5707e73755433e3b82e921ba"
)
V2_LINE_SHA = (
    "46e574671bb4591d1ab082c9e1a086bf4a3481d2c2330e6a75d6feeb0ee75e91"
)
RSP_LINE_SHA = (
    "2dd3610cac724413e228fd797ffa46f467e9fef59a430bc9614483ed978b212d"
)
PKG_LOG_SHA = (
    "991f96db84f61ff34733963fd561bf9411315657f5907f394b3486c8ce2c6894"
)
NIX_LOG_SHA = (
    "0156feb6fe8a50e45952ddb01eebd44c6fa48d0b40961cecac0501de72e66435"
)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


class CabalSyntaxH2010ProbeTraceWireTests(unittest.TestCase):
    def test_live_recipe_restored(self) -> None:
        self.assertEqual(_sha256(LIVE_NIX), LIVE_NIX_SHA)
        self.assertEqual(_sha256(FLAKE), LIVE_FLAKE_SHA)
        self.assertEqual(_sha256(LIVE_HELPER), LIVE_HELPER_SHA)
        self.assertNotIn("optpCaptureBuild", LIVE_NIX.read_text(encoding="utf-8"))
        self.assertNotIn("native-ghc-capture", FLAKE.read_text(encoding="utf-8"))
        self.assertNotIn(
            "GHC_JVM_OPTP_CAPTURE_H2010_PROBE_TRACE",
            LIVE_HELPER.read_text(encoding="utf-8"),
        )

    def test_ord1_probe_trace_pinned(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertEqual(_sha256(CAPTURE), CAPTURE_FILE_SHA)
        trace = [ln for ln in text.splitlines() if ln.startswith("OptPH2010ProbeTrace")]
        self.assertEqual(len(trace), 3)
        pred = [ln for ln in trace if "phase=predicate" in ln][0]
        branch = [ln for ln in trace if "phase=branch" in ln][0]
        shadow = [ln for ln in trace if "phase=shadow" in ln][0]
        self.assertEqual(hashlib.sha256(pred.encode()).hexdigest(), PREDICATE_LINE_SHA)
        self.assertEqual(hashlib.sha256(branch.encode()).hexdigest(), BRANCH_LINE_SHA)
        self.assertEqual(hashlib.sha256(shadow.encode()).hexdigest(), SHADOW_LINE_SHA)
        self.assertIn("ord=1", pred)
        self.assertIn("h2010_probe=1", pred)
        self.assertIn("fail_clause=none", pred)
        self.assertIn("mod=140", pred)
        self.assertIn("n=215", pred)
        self.assertIn("name=h2010_library_make", branch)
        self.assertIn("order=4", branch)
        self.assertIn("branch=writable", shadow)
        self.assertIn("topo_h=8be8800b85359909", shadow)

    def test_post_match_not_predicate_mismatch(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        self.assertIn("h2010_probe=1", text)
        self.assertNotIn("name=identify_source_dirs", text)
        self.assertIn(
            "OptPCaptureExc v1 err=other msg=shadow relative path escapes cwd", text
        )

    def test_v2_capture_lines_present(self) -> None:
        text = CAPTURE.read_text(encoding="utf-8")
        v2 = [ln for ln in text.splitlines() if ln.startswith("OptPArgvCapture v2")][0]
        rsp = [ln for ln in text.splitlines() if ln.startswith("OptPRspCapture")][0]
        exc = [ln for ln in text.splitlines() if ln.startswith("OptPCaptureExc")][0]
        self.assertEqual(hashlib.sha256(v2.encode()).hexdigest(), V2_LINE_SHA)
        self.assertEqual(hashlib.sha256(rsp.encode()).hexdigest(), RSP_LINE_SHA)
        self.assertEqual(hashlib.sha256(exc.encode()).hexdigest(), EXC_LINE_SHA)
        self.assertIn("leftover=140 rsp=1 n=215", v2)

    def test_package_log_has_trace(self) -> None:
        self.assertEqual(_sha256(PKG_LOG), PKG_LOG_SHA)
        pkg = PKG_LOG.read_text(encoding="utf-8")
        self.assertIn("OptPH2010ProbeTrace", pkg)
        self.assertNotIn("[  1 of 140]", pkg)

    def test_measurements_capture_facts(self) -> None:
        m = json.loads((WIRE / "measurements.json").read_text(encoding="utf-8"))
        self.assertTrue(m["capture_enabled"])
        self.assertTrue(m["helper_reverted"])
        self.assertTrue(m["capture_env_removed"])
        self.assertEqual(m["h2010_probe"], 1)
        self.assertEqual(m["fail_clause"], "none")
        self.assertFalse(m["predicate_mismatch"])
        self.assertTrue(m["post_match_failure"])
        self.assertEqual(m["transform_branch"], "h2010_library_make")
        self.assertEqual(m["exc_msg"], "shadow relative path escapes cwd")
        self.assertEqual(m["live_helper_restored_sha256"], LIVE_HELPER_SHA)
        self.assertEqual(m["predicate_line_sha256"], PREDICATE_LINE_SHA)
        self.assertEqual(m["nix_build_log_sha256"], NIX_LOG_SHA)


if __name__ == "__main__":
    unittest.main()
