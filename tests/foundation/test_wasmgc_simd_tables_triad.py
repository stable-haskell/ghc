#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 31 Slot 5C (Class M) triad: WasmGC globals/segments/SIMD tables.

`native-hs/wasmgc/` gains a pure WasmGC module-section and SIMD
encoding slice (`WasmGcSimdTables`) covering the typed globals section
(id 6, `const`/`var` plus constant initializers), active/passive/
declarative element segments and active/passive data segments (ids 9
and 11, deterministic framing plus index and bounds checking), and the
core Wasm `v128` SIMD prefix (`0xFD`) encodings for `v128.const`,
`i8x16`/`i64x2`/`f64x2` lane extract/replace/add with fail-closed
out-of-range lane refusal, checked by `WasmGcSimdTablesCheck` via
`make check-wasmgc-simd-tables`.

Triad layout (INV-QUAL-007): regression tests pin the exact byte
goldens for the canonical two-global section (`const i32 = 7`, `var
i64 = 3`), the canonical active table-0 element segment (offset 16,
funcs `[2, 5]`), the canonical active memory-0 data segment (offset
64, `"hi"`), and the canonical eight-instruction SIMD stream, with an
independent pure-Python structural decode of the golden bytes;
positive tests exercise section round-trips, the initializer typing
table, multi-byte-LEB128 add sub-opcode forms, and probe-module
assembly; negative tests verify fail-closed refusal
(`simd-tables:`) on truncated payloads, bad mutability bytes, bad
heap bytes, forward/self/mutable init captures, type mismatches, bad
segment flags, out-of-range table/function/memory indices, data
overflows, out-of-range lane indices, unknown sub-opcodes, and
cross-section bytes.

INV-TEST-004: the slice is pure section/SIMD encoding over
hand-built fixtures (no live benchmark emitters, no llvm/clr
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

TABLES_MODULE = ROOT / "native-hs" / "wasmgc" / "WasmGcSimdTables.hs"
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcSimdTablesCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_simd_tables_triad.py")

REGRESSION_LINES = (
    "PASS regression/golden-global-section",
    "PASS regression/golden-elem-section",
    "PASS regression/golden-data-section",
    "PASS regression/golden-simd-bytes",
)

POSITIVE_LINES = (
    "PASS positive/global-roundtrip",
    "PASS positive/elem-data-roundtrip",
    "PASS positive/simd-roundtrip",
    "PASS positive/init-type-table",
    "PASS positive/subop-forms",
    "PASS positive/probe-assembles",
)

NEGATIVE_LINES = (
    "PASS negative/truncated-payload",
    "PASS negative/bad-mut-byte",
    "PASS negative/bad-heap-byte",
    "PASS negative/init-cycle",
    "PASS negative/bad-elem-data",
    "PASS negative/bad-lane",
    "PASS negative/bad-section-id",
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

EXPECTED_SIMD_SUBOPS = (12, 21, 23, 29, 34, 110, 206, 240)


def run_simd_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-simd-tables"],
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


def decode_s32(data: bytes, off: int) -> tuple[int, int]:
    """Decode one signed LEB128; fail loudly on truncation/overrun."""
    value = 0
    shift = 0
    size = 0
    while True:
        if off >= len(data):
            raise AssertionError("truncated s32 in golden bytes")
        byte = data[off]
        off += 1
        value |= (byte & 0x7F) << shift
        shift += 7
        size += 1
        if size > 5:
            raise AssertionError("overlong s32 in golden bytes")
        if byte & 0x80 == 0:
            if byte & 0x40:
                value -= 1 << shift
            return value, off


def section_payload(raw: bytes, want_id: int) -> bytes:
    """Split one framed section into its payload bytes."""
    if len(raw) < 2:
        raise AssertionError("golden section too short")
    if raw[0] != want_id:
        raise AssertionError("golden section id %d, want %d" % (raw[0], want_id))
    payload_len, off = decode_u32(raw, 1)
    if off + payload_len != len(raw):
        raise AssertionError("golden section length prefix mismatch")
    return raw[off:]


def decode_global_section(raw: bytes) -> list[tuple]:
    """Independently decode a global section to (mut, type, init)."""
    payload = section_payload(raw, 6)
    count, off = decode_u32(payload, 0)
    entries = []
    for _ in range(count):
        if off + 2 > len(payload):
            raise AssertionError("truncated global entry in golden section")
        valtype = payload[off]
        mut = payload[off + 1]
        if valtype not in (0x7F, 0x7E, 0x7C):
            raise AssertionError("golden global needs a numeric type")
        if mut not in (0x00, 0x01):
            raise AssertionError("golden global needs const/var mutability")
        opcode = payload[off + 2]
        if opcode in (0x41, 0x42):
            value, off = decode_s32(payload, off + 3)
        else:
            raise AssertionError("bad init opcode 0x%02x in golden" % opcode)
        if off >= len(payload) or payload[off] != 0x0B:
            raise AssertionError("missing end opcode in golden global init")
        entries.append((mut, valtype, opcode, value))
        off += 1
    if off != len(payload):
        raise AssertionError("trailing bytes in golden global section")
    return entries


def decode_elem_section(raw: bytes) -> tuple[int, int, list[int]]:
    """Independently decode an active table-0 element segment."""
    payload = section_payload(raw, 9)
    count, off = decode_u32(payload, 0)
    if count != 1:
        raise AssertionError("golden elem section must hold one segment")
    if payload[off] != 0x00:
        raise AssertionError("golden elem must use compact flag 0x00")
    if payload[off + 1] != 0x41:
        raise AssertionError("golden elem offset must be i32.const")
    base, off = decode_s32(payload, off + 2)
    if payload[off] != 0x0B:
        raise AssertionError("missing end opcode in golden elem offset")
    nfuncs, off = decode_u32(payload, off + 1)
    funcs = []
    for _ in range(nfuncs):
        func, off = decode_u32(payload, off)
        funcs.append(func)
    if off != len(payload):
        raise AssertionError("trailing bytes in golden elem section")
    return 0, base, funcs


def decode_data_section(raw: bytes) -> tuple[int, int, bytes]:
    """Independently decode an active memory-0 data segment."""
    payload = section_payload(raw, 11)
    count, off = decode_u32(payload, 0)
    if count != 1:
        raise AssertionError("golden data section must hold one segment")
    if payload[off] != 0x00:
        raise AssertionError("golden data must use compact flag 0x00")
    if payload[off + 1] != 0x41:
        raise AssertionError("golden data offset must be i32.const")
    base, off = decode_s32(payload, off + 2)
    if payload[off] != 0x0B:
        raise AssertionError("missing end opcode in golden data offset")
    nbytes, off = decode_u32(payload, off + 1)
    chunk = payload[off : off + nbytes]
    if len(chunk) != nbytes:
        raise AssertionError("truncated golden data bytes")
    if off + nbytes != len(payload):
        raise AssertionError("trailing bytes in golden data section")
    return 0, base, chunk


def decode_simd_stream(raw: bytes) -> list[tuple]:
    """Independently decode a SIMD stream to (subop, immediate)."""
    off = 0
    instrs = []
    while off < len(raw):
        if raw[off] != 0xFD:
            raise AssertionError("SIMD instr without 0xFD prefix")
        subop, off = decode_u32(raw, off + 1)
        if subop == 12:
            if off + 16 > len(raw):
                raise AssertionError("truncated v128.const in golden")
            instrs.append((subop, raw[off : off + 16]))
            off += 16
        elif subop in (21, 22, 23):
            if off >= len(raw) or raw[off] >= 16:
                raise AssertionError("bad i8x16 lane in golden stream")
            instrs.append((subop, raw[off : off + 1]))
            off += 1
        elif subop in (29, 30, 33, 34):
            if off >= len(raw) or raw[off] >= 2:
                raise AssertionError("bad 64-bit lane in golden stream")
            instrs.append((subop, raw[off : off + 1]))
            off += 1
        elif subop in (110, 206, 240):
            instrs.append((subop, b""))
        else:
            raise AssertionError("unknown sub-opcode %d in golden" % subop)
    return instrs


def golden_hex(source: str, name: str) -> str:
    match = re.search(
        name + r'\s*=\s*((?:"[0-9a-f]+"\s*(?:\+\+\s*)?)+)', source
    )
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return "".join(re.findall(r"[0-9a-f]+", match.group(1)))


class WasmGcSimdTablesTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_simd_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-simd-tables failed:\n" + self.output[-4000:],
        )

    def test_regression_goldens_pinned(self) -> None:
        """Failing-first reproducers: byte-exact goldens in the log."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python structural decode of the pinned golden bytes."""
        source = CHECK.read_text(encoding="utf-8")
        global_raw = bytes.fromhex(golden_hex(source, "goldenGlobalHex"))
        elem_raw = bytes.fromhex(golden_hex(source, "goldenElemHex"))
        data_raw = bytes.fromhex(golden_hex(source, "goldenDataHex"))
        simd_raw = bytes.fromhex(golden_hex(source, "goldenSimdHex"))
        entries = decode_global_section(global_raw)
        self.assertEqual(
            [(0x00, 0x7F, 0x41, 7), (0x01, 0x7E, 0x42, 3)],
            entries,
        )
        self.assertEqual((0, 16, [2, 5]), decode_elem_section(elem_raw))
        self.assertEqual((0, 64, b"hi"), decode_data_section(data_raw))
        instrs = decode_simd_stream(simd_raw)
        self.assertEqual(
            [sub for sub, _ in instrs],
            [12, 21, 23, 29, 34, 110, 206, 240],
        )
        self.assertEqual(
            EXPECTED_SIMD_SUBOPS, tuple(sub for sub, _ in instrs)
        )
        const_bytes = instrs[0][1]
        self.assertEqual(bytes(range(1, 17)), const_bytes)

    def test_positive_valid_shapes_verify(self) -> None:
        """Section round-trips, init types, subop forms, probe."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Truncations, bad inits/flags/indices/lanes refuse cleanly."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"simd-tables: 17/17 passed")

    def test_external_validators_reported(self) -> None:
        """wasm-tools/wasmtime run when present, SKIP otherwise (never fail)."""
        self.assertIn("INFO external/wasm-tools:", self.output)
        self.assertIn("INFO external/wasmtime:", self.output)

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (TABLES_MODULE, CHECK):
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
        self.assertIn("check-wasmgc-simd-tables:", text)
        self.assertIn("WasmGcSimdTablesCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-simd-tables" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
