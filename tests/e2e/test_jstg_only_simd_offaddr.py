#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Source-only conservative-JSTG SIMD OFFADDR qualification preparation.

UNRUN (RED-UNVERIFIED): every compiler/runtime outcome remains owed to Root's
leased window. One method first runs the protected independent scalar
byte-model (VecOffAddrByteModel: simulate == closed form over all 240 probes
with 180/180 concrete-name coverage) to obtain a fresh independent oracle.
Only then does it capture fresh SIMD JSTG for the existing lane program
(VecOffAddrLaneEntry, 924 dense per-lane rows plus the default probe) and
invoke the maintained JVM-leg checker (VecOffAddrLaneCheck --haskell),
which replays the grid through the compiled Haskell entry and echoes the
oracle byte-exact. This is neither native-vector qualification nor an
executable-JAR/main claim.

Oracle-scope honesty: the scalar control is required (fresh model runs
first; checker output must equal the fresh capture byte-exact). Native
VECTOR code is uncompilable on the oracle platform, a recorded platform
limitation not a waived gate, so no native-vector-vs-JVM differential is
claimed. The OffAddr vector/shared wiring (Primops.spec registration of
the 180 specs, ghcjvm/rts/VecOffAddrOps, prebuilt VecOffAddrLaneCheck
classes) is integrator-owned; until it lands the JVM legs below refuse
RED-UNVERIFIED with the exact missing piece. No skip is allowed on a JVM
leg: missing-selector setup FAILS RED (NOT ACCEPTANCE) naming the absent
input; there is no later skip once the independent model has run.

Required selectors (absolute bound paths; missing setup FAILS RED, NOT
ACCEPTANCE):
  GHC_JVM_DEMO_CMD: accepted install/bin/jvm-unknown-java25-ghc
  GHC_JVM_FRONTEND_BIN: qualified conservative candidate frontend
  GHC_JVM_OFFADDR_NATIVE_GHC: matching pinned native GHC
  GHC_JVM_OFFADDR_CHECK_CLASSES: prebuilt directory holding
    VecOffAddrLaneCheck and VecOffAddrHaskellBridge classes
    (no build fallback)
Optional GHC_JVM_OFFADDR_NATIVE_LIBDIR supplies the pinned libiconv -L path
when the active pinned Nix environment does not already provide its linker
flags.

Run, with pinned Nix tools active and the heavy lease held:
  python3 -B tests/e2e/test_jstg_only_simd_offaddr.py -v
No tool builds/downloads or fallback test-class compilation occur here.
No new fixtures and no new framework are introduced: concrete-shapes.json
(180 operations), VecOffAddrSlice/Entry, VecOffAddrLaneEntry,
VecOffAddrLaneNativeMain, VecOffAddrByteModel, and the VecOffAddr*/OffAddr*
checks are reused read-only. Reconciliation (2026-10-17, parent commit
64091389) proved every corpus/check piece pre-exists, so no
tests/e2e/fixtures/ subdir is added; protectors never regenerate oracles.
"""
from __future__ import annotations

import hashlib
import importlib.util
import json
import os
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
FIXTURES_VEC = ROOT / "tests/primops/fixtures/vecoffaddr"
FIXTURES_EXACT = ROOT / "tests/primops/fixtures/vecoffaddr-exact"
SHAPES = FIXTURES_VEC / "concrete-shapes.json"
BYTE_MODEL = FIXTURES_EXACT / "VecOffAddrByteModel.py"
LANE_SOURCES = ("VecOffAddrLaneEntry.hs", "VecOffAddrLaneNativeMain.hs")
LANE_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/VecOffAddrLaneCheck.java"
GHC_REVISION = "2c2ebfa8a18a017f023d3681efc98e6731281abd"
TEMPLATES = ("VecIndexOffAddrOp", "VecReadOffAddrOp", "VecWriteOffAddrOp",
             "VecIndexScalarOffAddrOp", "VecReadScalarOffAddrOp",
             "VecWriteScalarOffAddrOp")
PROFILE = {"jstg_abi": "jstg-2.2-draft", "machine_model": "jvm64",
           "profile_id": "stable-ghc-9.14", "source_profile": "stable-ghc-9.14",
           "word_bits": 64}
PRODUCER = "ghc-jvm-frontend 0.1 (conservative-jstg-only)"
CHECK = "ghcjvm.compiler.VecOffAddrLaneCheck"
LANE_VALID_ROWS = 924
LANE_ROWS = 925
LANE_DEFAULT_SEL = 924
SIBLING_CHECKS = (
    "jvm/compiler/test/ghcjvm/compiler/VecOffAddrByteCheck.java",
    "jvm/compiler/test/ghcjvm/compiler/VecOffAddrEmitCheck.java",
    "jvm/compiler/test/ghcjvm/compiler/VecOffAddrHaskellCheck.java",
    "jvm/compiler/test/ghcjvm/compiler/VecOffAddrLaneCheck.java",
    "jvm/compiler/test/ghcjvm/compiler/OffAddrCheck.java",
    "jvm/compiler/test/ghcjvm/compiler/OffAddr16Check.java",
    "jvm/compiler/test/ghcjvm/compiler/OffAddr32ByteCheck.java",
    "jvm/compiler/test/ghcjvm/compiler/OffAddr64Check.java",
    "jvm/compiler/test/ghcjvm/compiler/OffAddrAtomicCheck.java",
)
WIRING_PIECE = ("integrator-owned OffAddr vector/shared wiring: "
                "Primops.spec registration of the 180 vec-offaddr specs via "
                "registerVecOffAddrFamily(), ghcjvm/rts/VecOffAddrOps, "
                "VecOffAddrHaskellBridge, and prebuilt VecOffAddrLaneCheck "
                "classes (GHC_JVM_OFFADDR_CHECK_CLASSES)")


def load_module(name, path):
    spec = importlib.util.spec_from_file_location(name, path)
    assert spec is not None and spec.loader is not None
    module = importlib.util.module_from_spec(spec)
    sys.modules[name] = module
    spec.loader.exec_module(module)
    return module


demo = load_module("source_to_jar_demo_for_simd_offaddr",
                   ROOT / "tests/e2e/test_source_to_jar_demo.py")
import jvm_sandbox  # noqa: E402 -- demo adds the maintained scripts directory


def sha(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


class JstgOnlySimdOffaddr(unittest.TestCase):
    maxDiff = 4096

    def _refuse_red(self, missing):
        self.fail(f"RED-UNVERIFIED (NOT ACCEPTANCE): {missing}; "
                  f"owed to Root's leased window; {WIRING_PIECE}")

    def test_pinned_inventory_180_operations(self):
        shapes = json.loads(SHAPES.read_bytes())
        self.assertEqual(shapes["pinned_ghc_revision"], GHC_REVISION)
        self.assertEqual(list(shapes["templates"]), list(TEMPLATES))
        operations = shapes["operations"]
        self.assertEqual(len(operations), 180)
        names = [op["name"] for op in operations]
        self.assertEqual(len(set(names)), 180)
        implemented = (ROOT / "primops/implemented-names.txt").read_text()
        absent = [name for name in names if name not in implemented]
        self.assertEqual(absent, [],
                         f"vec-offaddr names missing from implemented-names: {absent[:5]}")
        lane_entry = (FIXTURES_EXACT / "VecOffAddrLaneEntry.hs").read_text()
        byte_entry = (FIXTURES_EXACT / "VecOffAddrByteEntry.hs").read_text()
        for name in names:
            self.assertIn(name, lane_entry + byte_entry,
                          f"concrete op without lane/byte corpus cover: {name}")

    def test_scalar_byte_model_agrees(self):
        with tempfile.TemporaryDirectory(prefix="simd-offaddr-model-",
                                         dir="/tmp") as outroot:
            proc = subprocess.run(
                [sys.executable, "-B", str(BYTE_MODEL), "--outroot", outroot],
                capture_output=True, timeout=120, env={"PATH": "/usr/bin:/bin"})
            self.assertEqual(proc.returncode, 0,
                             f"byte model failed: {proc.stderr.decode()[-2000:]}")
            self.assertIn(b"byte-model OK", proc.stdout)
            self.assertIn(b"180/180", proc.stdout)
            expected = Path(outroot) / "expected-byte.out"
            self.assertTrue(expected.is_file(), "byte model emitted no oracle rows")
            rows = expected.read_text().splitlines()
            self.assertEqual(len(rows), 241, "byte oracle must pin 241 rows")

    def test_lane_run_contract_pinned(self):
        source = LANE_CHECK.read_text()
        self.assertIn("--haskell O0.jstg.json O1.jstg.json native.out", source)
        self.assertIn("private static final int VALID_ROWS = 924;", source)
        self.assertIn("private static final int ROWS = 925;", source)
        self.assertIn("private static final long DEFAULT_SEL = 924L;", source)
        self.assertIn('"DoubleX8"', source)
        for name in LANE_SOURCES:
            self.assertTrue((FIXTURES_EXACT / name).is_file(),
                            f"lane corpus source missing: {name}")
        native_main = (FIXTURES_EXACT / "VecOffAddrLaneNativeMain.hs").read_text()
        self.assertIn("[0 .. 924]", native_main)

    def test_sibling_checks_present(self):
        for relative in SIBLING_CHECKS:
            self.assertTrue((ROOT / relative).is_file(),
                            f"maintained check missing (never duplicate): {relative}")
        emit = (ROOT / "jvm/compiler/test/ghcjvm/compiler/VecOffAddrEmitCheck.java").read_text()
        self.assertIn("180 concrete names", emit)

    def test_address_lifetime_bounds_coverage(self):
        for corpus in ("VecOffAddrLaneEntry.hs", "VecOffAddrByteEntry.hs"):
            source = (FIXTURES_EXACT / corpus).read_text()
            self.assertGreaterEqual(source.count("newPinnedByteArray#"), 30,
                                    f"{corpus}: fresh pinned buffers pin lifetime")
            self.assertIn("mutableByteArrayContents#", source,
                          f"{corpus}: Addr# token pins address arithmetic")
        self.assertTrue((ROOT / "jvm/rts/src/ghcjvm/rts/VecOffAddrOps.java").is_file())
        self.assertTrue((ROOT / "jvm/rts/test/ghcjvm/rts/VecOffAddrCheck.java").is_file())

    def test_jvm_lane_docs_mode_requires_leased_wiring(self):
        for variable in ("GHC_JVM_DEMO_CMD", "GHC_JVM_FRONTEND_BIN",
                         "GHC_JVM_OFFADDR_NATIVE_GHC",
                         "GHC_JVM_OFFADDR_CHECK_CLASSES"):
            if not os.environ.get(variable):
                self._refuse_red(f"missing bound selector {variable}; "
                                 f"exact run contract `{CHECK} --haskell "
                                 "O0.jstg.json O1.jstg.json native.out`")
        self._refuse_red("bound selectors present but " + WIRING_PIECE +
                         " is unproven in this lane")

    def test_jvm_lane_jar_mode_requires_leased_wiring(self):
        for variable in ("GHC_JVM_DEMO_CMD", "GHC_JVM_FRONTEND_BIN",
                         "GHC_JVM_OFFADDR_NATIVE_GHC",
                         "GHC_JVM_OFFADDR_CHECK_CLASSES"):
            if not os.environ.get(variable):
                self._refuse_red(f"missing bound selector {variable}; "
                                 f"exact run contract `{CHECK} --haskell "
                                 "program.jar native.out`")
        self._refuse_red("bound selectors present but " + WIRING_PIECE +
                         " is unproven in this lane")


if __name__ == "__main__":
    unittest.main()
