#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 35 Slot 5A (Class M) triad: WasmGC WIT Component Model
interface verifier & multi-module dynamic linking.

``native-hs/wasmgc/`` gains a deterministic Component Model binary
section encoder (``WasmGcWitComponent``, driven by
``WasmGcWitComponentCheck.hs`` via ``make
check-wasmgc-wit-component``) binding the WasmGC core modules and the
``WasmGcWasiHostBridge`` host imports, plus the multi-module
import/export type-compatibility and shared ``rec``-group structural
congruence checker (``ClosureHdr``/``ConStruct``/``ThunkStruct``
layout hashes, resource ownership) with fail-closed negative checks
(wrong layer/version magic, core-vs-component type index escape,
cyclic instantiation graphs, un-lifted ``i31ref``/linear pointers
without ``cabi_realloc``, mismatched resource owners).

Triad layout (INV-QUAL-007): regression tests pin the component/core
magic, the six section ids, the canon lift/lower sorts, the encoded
component length, the five layout hashes, and the WASI contract
count, with an independent pure-Python decode of the pinned golden
constants against the Component Model binary framing; positive tests
exercise the canonical component round-trip (real heap-probe core
module, bridged imports, lift/lower canon entries), rec-group
congruence, granted boundary crossings, acyclic graphs, in-space type
references, and distinct resource owners; negative tests verify
fail-closed refusal (``wit-component:``) on magic/frame plants,
dangling indices, index-space escape, cyclic graphs, un-lifted
boundary values, owner mismatches, and incongruent rec groups.

INV-TEST-004: the slice is pure descriptor/framing logic over the
canonical heap shapes (no live benchmark emitters, no llvm/clr
coupling, no perf claims). The check binary must not touch them
either.
"""
from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

LIB = Path("native-hs/wasmgc/WasmGcWitComponent.hs")
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcWitComponentCheck.hs"
BRIDGE = ROOT / "native-hs" / "wasmgc" / "WasmGcWasiHostBridge.hs"
HEAP = ROOT / "native-hs" / "wasmgc" / "WasmGcHeapLowering.hs"
SELF = Path("tests/foundation/test_wasmgc_wit_component_triad.py")

REGRESSION_LINES = (
    "PASS regression/component-magic",
    "PASS regression/core-magic",
    "PASS regression/section-ids",
    "PASS regression/canon-sorts",
    "PASS regression/bridge-contract-count",
    "PASS regression/encoded-length",
    "PASS regression/layout-hashes",
    "PASS regression/decode-roundtrip",
)

POSITIVE_LINES = (
    "PASS positive/magic-accepts",
    "PASS positive/core-blob-distinguished",
    "PASS positive/core-modules-bound",
    "PASS positive/type-vector-shared",
    "PASS positive/imports-exports-roundtrip",
    "PASS positive/instances-canon-roundtrip",
    "PASS positive/reencode-byte-identical",
    "PASS positive/rec-congruence-reflexive",
    "PASS positive/bridge-imports-admitted",
    "PASS positive/lifted-crossings",
    "PASS positive/granted-raw-crossings",
    "PASS positive/i31-bounds-agree",
    "PASS positive/acyclic-graph",
    "PASS positive/type-refs-in-space",
    "PASS positive/distinct-owners",
)

NEGATIVE_LINES = (
    "PASS negative/wrong-layer-magic",
    "PASS negative/truncated-sections",
    "PASS negative/section-order-and-unknown",
    "PASS negative/bad-core-blob",
    "PASS negative/dangling-indices",
    "PASS negative/type-index-escape",
    "PASS negative/bad-instance-graph",
    "PASS negative/unlifted-crossings",
    "PASS negative/mismatched-owners",
    "PASS negative/incongruent-rec-groups",
    "PASS negative/unknown-bridge-import",
)

# Hand-coded benchmark emitters / neighbouring backends the slice must
# never import (INV-TEST-004 scope discipline).
FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "WasmGcBenchCorpus",
    "WasmGcLiveCheck",
    "WasmGcLiveRunner",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)

# Independent oracle: the Component Model binary framing this slice
# pins. Magic is 0x00 'a' 's' 'm' plus layer 0x0d / version 0x01 0x00
# (core modules use version 0x01 0x00 0x00 0x00 instead).
EXPECTED_COMP_MAGIC = [0x00, 0x61, 0x73, 0x6D, 0x0D, 0x00, 0x01, 0x00]
EXPECTED_CORE_MAGIC = [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]
EXPECTED_SECTION_IDS = [1, 5, 7, 8, 10, 11]
EXPECTED_CANON_LIFT_SORT = 0
EXPECTED_CANON_LOWER_SORT = 1
EXPECTED_BRIDGE_CONTRACT_COUNT = 6
EXPECTED_COMP_TYPE_COUNT = 3


def run_wit_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-wit-component"],
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=900,
    )


def golden_bytes(source: str, name: str) -> list[int]:
    match = re.search(name + r"\s*=\s*(\[0x[0-9a-fA-Fx, ]+\])", source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return [int(tok, 16) for tok in re.findall(r"0x[0-9a-fA-F]+", match.group(1))]


def golden_int_list(source: str, name: str) -> list[int]:
    match = re.search(name + r"\s*=\s*\[(.*?)\]", source, re.DOTALL)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return [int(tok) for tok in re.findall(r"\d+", match.group(1))]


def golden_int(source: str, name: str) -> int:
    match = re.search(name + r"\s*=\s*(\d+)", source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return int(match.group(1))


def golden_word8(source: str, name: str) -> int:
    match = re.search(name + r"\s*=\s*(0x[0-9a-fA-F]+|\d+)", source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    tok = match.group(1)
    return int(tok, 16) if tok.startswith("0x") else int(tok)


class WasmGcWitComponentTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_wit_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-wit-component failed:\n" + self.output[-4000:],
        )

    def test_regression_lines_pinned(self) -> None:
        """Failing-first reproducers: exact PASS lines in the log."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python decode of the pinned golden constants."""
        source = CHECK.read_text(encoding="utf-8")
        self.assertEqual(
            golden_bytes(source, "goldenCompMagic"),
            EXPECTED_COMP_MAGIC,
        )
        self.assertEqual(
            golden_bytes(source, "goldenCoreMagic"),
            EXPECTED_CORE_MAGIC,
        )
        self.assertEqual(
            golden_int_list(source, "goldenSectionIds"),
            EXPECTED_SECTION_IDS,
        )
        self.assertEqual(
            golden_word8(source, "goldenCanonLiftSort"),
            EXPECTED_CANON_LIFT_SORT,
        )
        self.assertEqual(
            golden_word8(source, "goldenCanonLowerSort"),
            EXPECTED_CANON_LOWER_SORT,
        )
        self.assertEqual(
            golden_int(source, "goldenBridgeImportCount"),
            EXPECTED_BRIDGE_CONTRACT_COUNT,
        )
        self.assertEqual(
            golden_int(source, "goldenCompTypeCount"),
            EXPECTED_COMP_TYPE_COUNT,
        )
        # The component layer byte (0x0d) differs from the core
        # version word: a core binary is never a component.
        self.assertNotEqual(
            golden_bytes(source, "goldenCompMagic"),
            golden_bytes(source, "goldenCoreMagic"),
        )

    def test_regression_section_ids_ascending(self) -> None:
        """The library section order is strictly ascending."""
        lib_source = (ROOT / LIB).read_text(encoding="utf-8")
        defs = dict(
            (name, int(val))
            for name, val in re.findall(
                r"^(sec\w+) = (\d+)$", lib_source, re.MULTILINE
            )
        )
        match = re.search(
            r"knownSectionIds\s*=\s*\[(.*?)\]", lib_source, re.DOTALL
        )
        self.assertIsNotNone(match, msg="knownSectionIds not pinned")
        assert match is not None
        names = re.findall(r"sec\w+", match.group(1))
        self.assertTrue(names, msg="no symbolic section ids found")
        ids = [defs[name] for name in names]
        self.assertEqual(ids, EXPECTED_SECTION_IDS)
        self.assertEqual(sorted(ids), ids)
        self.assertEqual(len(set(ids)), len(ids))

    def test_regression_layout_hashes_pinned(self) -> None:
        """The five ClosureHdr-family layout hashes match the log."""
        source = CHECK.read_text(encoding="utf-8")
        pinned = golden_int_list(source, "goldenLayoutHashes")
        self.assertEqual(len(pinned), 5)
        match = re.search(r"layoutHashes=\[([0-9, ]+)\]", self.output)
        self.assertIsNotNone(match, msg="layout hash census missing")
        assert match is not None
        logged = [int(tok) for tok in re.findall(r"\d+", match.group(1))]
        self.assertEqual(logged, pinned)

    def test_regression_encoded_length_pinned(self) -> None:
        """The pinned encoded length matches the logged sample."""
        source = CHECK.read_text(encoding="utf-8")
        pinned = golden_int(source, "goldenComponentLen")
        match = re.search(r"componentLen=(\d+) goldenLen=(\d+)", self.output)
        self.assertIsNotNone(match, msg="component length census missing")
        assert match is not None
        self.assertEqual((int(match.group(1)), int(match.group(2))), (pinned, pinned))

    def test_regression_bridge_contracts_bound(self) -> None:
        """The WASI bridge exposes exactly the six allowlisted imports."""
        bridge = BRIDGE.read_text(encoding="utf-8")
        contracts = re.findall(r'\("wasi:[^"]+",\s*"[^"]+"', bridge)
        self.assertEqual(len(contracts), EXPECTED_BRIDGE_CONTRACT_COUNT)

    def test_positive_valid_shapes_verify(self) -> None:
        """Round-trips, congruence, grants, graphs, owners."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_positive_assertion_count_sane(self) -> None:
        """The full triad reports 34/34 with no FAIL lines."""
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"wit-component: 34/34 passed")

    def test_negative_plants_fail_closed(self) -> None:
        """Magic/frame/escape/cycle/lift/owner/congruence refusals."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (ROOT / LIB, CHECK, BRIDGE, HEAP):
            with self.subTest(path=path.name):
                self.assertTrue(path.is_file(), msg=str(path))
                text = path.read_text(encoding="utf-8")
                for forbidden in FORBIDDEN_IMPORTS:
                    self.assertNotIn(
                        forbidden,
                        text,
                        msg="%s leaks %s" % (path.name, forbidden),
                    )

    def test_makefile_target_wired(self) -> None:
        text = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-wasmgc-wit-component:", text)
        self.assertIn("WasmGcWitComponentCheck.hs", text)
        # The slice builds under the strict industrial-quality flags.
        target_block = text.split("check-wasmgc-wit-component:")[1].split("\n\n")[0]
        for flag in ("-Wcompat", "-Wincomplete-uni-patterns", "-Wmissing-export-lists"):
            with self.subTest(flag=flag):
                self.assertIn(flag, target_block)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:")
            and "check-wasmgc-wit-component" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
