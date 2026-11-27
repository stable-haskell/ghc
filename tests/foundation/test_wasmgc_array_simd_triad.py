#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 41 Slot 5A (Class M) triad: WasmGC unboxed arrays/SIMD vectors.

`native-hs/wasmgc/` gains a pure WasmGC unboxed-array and 128-bit
vector slice (`WasmGcArraySimd`) covering `array.new_default` /
`array.get` / `array.get_s` / `array.get_u` / `array.set` /
`array.copy` / `array.len` lowering for GHC `Array#` /
`MutableArray#` / `ByteArray#` (`i8` packed vs `ref` arrays, explicit
`br_on_null` guards, fail-closed bounds trapping with memmove
overlapping-copy order), the GHC unboxed-array primop lowering table,
and Wasm `v128` SIMD emission (`0xFD`) for `i32x4` / `i64x2` / `f64x2`
arithmetic (`add`, `sub`, `mul`, `splat`), `i8x16.shuffle`, and
`v128.load` / `v128.store`, checked by `WasmGcArraySimdCheck` via
`make check-wasmgc-array-simd`.

Triad layout (INV-QUAL-007): regression tests pin the exact byte
goldens for the seven-op array stream, the fifteen-op vector stream,
and the two null-dispatch branches, with an independent pure-Python
structural decode of the golden bytes; positive tests exercise stream
round-trips, the element-storage codec, the memmove copy model
(forward, overlapping backward and forward), the copy-order census,
the store-value and guard tables, the primop table, multi-byte
LEB128 sub-opcode forms, and probe-module assembly; negative tests
verify fail-closed refusal (`array-simd:`) on out-of-range shuffle
lanes, short/long masks, negative or overrunning copy bounds, `i8`
vs `i64` element width mismatches, raw references into scalar linear
stores, unguarded dereferences, bad branch bytes, malformed `0xFD`
streams, out-of-range type indices, and truncated probe sections.

INV-TEST-004: the slice is pure encoding over hand-built fixtures
(no live benchmark emitters, no llvm/clr coupling, no perf claims).
The check binary must not touch them either.
"""
from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ARRAY_MODULE = ROOT / "native-hs" / "wasmgc" / "WasmGcArraySimd.hs"
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcArraySimdCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_array_simd_triad.py")

REGRESSION_LINES = (
    "PASS regression/golden-array-bytes",
    "PASS regression/golden-vec-bytes",
    "PASS regression/golden-branch-bytes",
    "PASS regression/probe-length",
)

POSITIVE_LINES = (
    "PASS positive/array-roundtrip",
    "PASS positive/vec-roundtrip",
    "PASS positive/branch-roundtrip",
    "PASS positive/elem-storage-roundtrip",
    "PASS positive/copy-model-forward",
    "PASS positive/copy-model-backward-overlap",
    "PASS positive/copy-model-forward-overlap",
    "PASS positive/copy-order-census",
    "PASS positive/store-val-table",
    "PASS positive/guard-table",
    "PASS positive/primop-table",
    "PASS positive/subop-forms",
    "PASS positive/probe-assembles",
)

NEGATIVE_LINES = (
    "PASS negative/bad-shuffle",
    "PASS negative/bad-copy-bounds",
    "PASS negative/bad-width",
    "PASS negative/bad-guard",
    "PASS negative/bad-branch",
    "PASS negative/bad-fd",
    "PASS negative/bad-typeidx",
    "PASS negative/bad-probe-section",
)

# Hand-coded benchmark emitters / neighbouring backends the slice must
# never import (INV-TEST-004 scope discipline).
FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "WasmGcBenchCorpus",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)

EXPECTED_ARRAY_SUBOPS = (7, 11, 12, 13, 14, 15, 17)

EXPECTED_VEC_SUBOPS = (
    174, 177, 181, 206, 209, 213, 240, 241, 242, 17, 18, 20, 13, 0, 11,
)

EXPECTED_SHUFFLE_MASK = (
    0, 16, 1, 17, 2, 18, 3, 19, 4, 20, 5, 21, 6, 22, 7, 23,
)


def run_array_simd_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-array-simd"],
        cwd=str(ROOT),
        env=env,
        text=True,
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        timeout=900,
    )


def decode_u32(data: bytes, off: int) -> tuple[int, int]:
    """Decode one unsigned LEB128; fail loudly on truncation/overrun."""
    value = 0
    shift = 0
    while True:
        if off >= len(data):
            raise AssertionError("truncated u32 in golden bytes")
        byte = data[off]
        off += 1
        value |= (byte & 0x7F) << shift
        if byte & 0x80 == 0:
            return value, off
        shift += 7
        if shift > 35:
            raise AssertionError("overlong u32 in golden bytes")


def decode_array_stream(raw: bytes) -> list[tuple[int, list[int]]]:
    """Independently decode an array stream to (subop, type indices)."""
    off = 0
    ops = []
    index_counts = {7: 1, 11: 1, 12: 1, 13: 1, 14: 1, 15: 0, 17: 2}
    while off < len(raw):
        if raw[off] != 0xFB:
            raise AssertionError("array op without 0xFB prefix")
        subop, off = decode_u32(raw, off + 1)
        if subop not in index_counts:
            raise AssertionError("unknown array sub-op %d" % subop)
        indices = []
        for _ in range(index_counts[subop]):
            index, off = decode_u32(raw, off)
            indices.append(index)
        ops.append((subop, indices))
    return ops


def decode_vec_stream(raw: bytes) -> list[tuple[int, bytes]]:
    """Independently decode a vector stream to (subop, immediate)."""
    off = 0
    ops = []
    bare = {
        174, 177, 181, 206, 209, 213, 240, 241, 242, 17, 18, 20,
    }
    while off < len(raw):
        if raw[off] != 0xFD:
            raise AssertionError("vector op without 0xFD prefix")
        subop, off = decode_u32(raw, off + 1)
        if subop == 13:
            if off + 16 > len(raw):
                raise AssertionError("truncated shuffle mask in golden")
            mask = raw[off : off + 16]
            if any(lane >= 32 for lane in mask):
                raise AssertionError("bad shuffle lane in golden stream")
            ops.append((subop, mask))
            off += 16
        elif subop in (0, 11):
            align, off = decode_u32(raw, off)
            if align > 4:
                raise AssertionError("over-aligned memarg in golden")
            memoff, off = decode_u32(raw, off)
            ops.append((subop, bytes([align, memoff])))
        elif subop in bare:
            ops.append((subop, b""))
        else:
            raise AssertionError("unknown vector sub-op %d" % subop)
    return ops


def decode_branch_stream(raw: bytes) -> list[tuple[int, int]]:
    """Independently decode a branch stream to (opcode, label)."""
    off = 0
    ops = []
    while off < len(raw):
        byte = raw[off]
        if byte not in (0xD5, 0xD6):
            raise AssertionError("bad branch opcode 0x%02x" % byte)
        label, off = decode_u32(raw, off + 1)
        ops.append((byte, label))
    return ops


def golden_hex(source: str, name: str) -> str:
    match = re.search(
        name + r'\s*=\s*((?:"[0-9a-f]+"\s*(?:\+\+\s*)?)+)', source
    )
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return "".join(re.findall(r"[0-9a-f]+", match.group(1)))


def golden_int(source: str, name: str) -> int:
    match = re.search(name + r"\s*=\s*(\d+)", source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return int(match.group(1))


class WasmGcArraySimdTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_array_simd_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-array-simd failed:\n" + self.output[-4000:],
        )

    def test_regression_goldens_pinned(self) -> None:
        """Failing-first reproducers: byte-exact goldens in the log."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python structural decode of the pinned golden bytes."""
        source = CHECK.read_text(encoding="utf-8")
        array_raw = bytes.fromhex(golden_hex(source, "goldenArrayHex"))
        vec_raw = bytes.fromhex(golden_hex(source, "goldenVecHex"))
        branch_raw = bytes.fromhex(golden_hex(source, "goldenBranchHex"))
        array_ops = decode_array_stream(array_raw)
        self.assertEqual(
            [subop for subop, _ in array_ops],
            list(EXPECTED_ARRAY_SUBOPS),
        )
        self.assertTrue(
            all(indices == [1] or indices == [1, 1] or indices == []
                for _, indices in array_ops)
        )
        vec_ops = decode_vec_stream(vec_raw)
        self.assertEqual(
            [subop for subop, _ in vec_ops],
            list(EXPECTED_VEC_SUBOPS),
        )
        shuffle_masks = [imm for subop, imm in vec_ops if subop == 13]
        self.assertEqual(len(shuffle_masks), 1)
        self.assertEqual(tuple(shuffle_masks[0]), EXPECTED_SHUFFLE_MASK)
        memargs = [imm for subop, imm in vec_ops if subop in (0, 11)]
        self.assertEqual(memargs, [bytes([2, 0]), bytes([2, 0])])
        self.assertEqual(
            decode_branch_stream(branch_raw),
            [(0xD5, 0), (0xD6, 3)],
        )
        self.assertEqual(golden_int(source, "goldenProbeLen"), 214)

    def test_positive_valid_shapes_verify(self) -> None:
        """Round-trips, copy model, primop table, probe assembly."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Truncations, bad lanes/bounds/widths/guards refuse cleanly."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"array-simd: 25/25 passed")

    def test_external_validators_reported(self) -> None:
        """wasm-tools/wasmtime run when present, SKIP otherwise (never fail)."""
        self.assertIn("INFO external/wasm-tools:", self.output)
        self.assertIn("INFO external/wasmtime:", self.output)

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (ARRAY_MODULE, CHECK):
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
        self.assertIn("check-wasmgc-array-simd:", text)
        self.assertIn("WasmGcArraySimdCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-array-simd" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
