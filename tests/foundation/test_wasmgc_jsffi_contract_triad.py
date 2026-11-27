#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 30 Slot 5A (Class M) triad: WasmGC JSFFI/WASI import-export ABI.

`native-hs/wasmgc/` gains a canonical WasmGC externref/i31ref/func-table
import-export ABI boundary encoding (`WasmGcAbiImport`) plus a WASI
Preview 1/2 stdio/clock/exit safe envelope with deterministic section
serialization, checked by `WasmGcJsFfiAbiCheck` via
`make check-wasmgc-jsffi-abi`.

Triad layout (INV-QUAL-007): regression tests pin the exact byte
goldens for the canonical import section
(`wasi_snapshot_preview1.fd_write` plus `js.log`) and export section
(`run` func plus `callbackTable` table) with an independent
pure-Python structural decode of the golden bytes; positive tests
exercise valid externref pin-then-escape crossings, i31 boundary
round-trips, in-range funcref table slots, the Preview 1
stdio/clock/exit and Preview 2 clock/exit envelope contracts, and
deterministic re-serialization; negative tests verify fail-closed
refusal (`abi-import:`) on unpinned externref escape, out-of-range
i31 values, invalid table indices, duplicate export names, truncated
import descriptors, non-envelope WASI imports, and out-of-range
fd/exit arguments.

INV-TEST-004: the slice is pure boundary encoding over hand-built
fixtures (no live benchmark emitters, no llvm/clr coupling, no perf
claims). The check binary must not touch them either.
"""
from __future__ import annotations

import os
import re
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

ABI_MODULE = ROOT / "native-hs" / "wasmgc" / "WasmGcAbiImport.hs"
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcJsFfiAbiCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_jsffi_contract_triad.py")

REGRESSION_LINES = (
    "PASS regression/golden-import-section",
    "PASS regression/golden-export-section",
)

POSITIVE_LINES = (
    "PASS positive/externref-pin-escape",
    "PASS positive/i31-boundary-roundtrip",
    "PASS positive/functable-valid-slot",
    "PASS positive/wasi-p1-stdio-clock-exit",
    "PASS positive/wasi-p2-clock-exit",
    "PASS positive/deterministic-reserialization",
)

NEGATIVE_LINES = (
    "PASS negative/unpinned-externref-escape",
    "PASS negative/i31-out-of-range",
    "PASS negative/invalid-table-index",
    "PASS negative/duplicate-export-name",
    "PASS negative/truncated-import-descriptor",
    "PASS negative/non-envelope-import",
    "PASS negative/fd-exit-range",
)

EXPECTED_IMPORTS = (
    ("wasi_snapshot_preview1", "fd_write", 0, 0),
    ("js", "log", 0, 1),
)

EXPECTED_EXPORTS = (
    ("run", 0, 2),
    ("callbackTable", 1, 0),
)

# Hand-coded benchmark emitters / neighbouring backends the slice must
# never import (INV-TEST-004 scope discipline).
FORBIDDEN_IMPORTS = (
    "WasmGcLiveWasiEmitter",
    "WasmGcLiveBenchCorpus",
    "WasmGcLiveNofibCorpus",
    "Llvm",
    "Clr",
    "InTreeMstgPipeline",
    "CanonicalMultibackendCompile",
)


def run_abi_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-jsffi-abi"],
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
            raise AssertionError("truncated u32 in golden section")
        byte = data[off]
        off += 1
        value |= (byte & 0x7F) << shift
        if byte & 0x80 == 0:
            return value, off
        shift += 7
        if shift > 35:
            raise AssertionError("overlong u32 in golden section")


def decode_name(data: bytes, off: int) -> tuple[str, int]:
    length, off = decode_u32(data, off)
    raw = data[off : off + length]
    if len(raw) != length:
        raise AssertionError("truncated name in golden section")
    return raw.decode("ascii"), off + length


def decode_import_entry(data: bytes, off: int) -> tuple[tuple, int]:
    module, off = decode_name(data, off)
    field, off = decode_name(data, off)
    if off >= len(data):
        raise AssertionError("truncated import descriptor in golden")
    kind = data[off]
    off += 1
    if kind == 0x00:
        type_idx, off = decode_u32(data, off)
        return (module, field, kind, type_idx), off
    raise AssertionError("golden import entry is not a func import")


def decode_export_entry(data: bytes, off: int) -> tuple[tuple, int]:
    name, off = decode_name(data, off)
    if off >= len(data):
        raise AssertionError("truncated export descriptor in golden")
    kind = data[off]
    off += 1
    index, off = decode_u32(data, off)
    return (name, kind, index), off


def decode_section(raw: bytes, section_id: int, entry_fn) -> list:
    """Independently parse one framed section with exact-length checks."""
    if len(raw) < 2:
        raise AssertionError("golden section too short")
    if raw[0] != section_id:
        raise AssertionError(
            "golden section id %d, want %d" % (raw[0], section_id)
        )
    payload_len, off = decode_u32(raw, 1)
    if off + payload_len != len(raw):
        raise AssertionError("golden section length prefix mismatch")
    count, off = decode_u32(raw, off)
    entries = []
    for _ in range(count):
        entry, off = entry_fn(raw, off)
        entries.append(entry)
    if off != len(raw):
        raise AssertionError("trailing bytes in golden section")
    return entries


def golden_hex(source: str, name: str) -> str:
    match = re.search(name + r' = "([0-9a-f]+)"', source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return match.group(1)


class WasmGcJsFfiContractTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_abi_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_abi_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-jsffi-abi failed:\n" + self.output[-4000:],
        )

    def test_regression_goldens_pinned(self) -> None:
        """Failing-first reproducers: byte-exact import/export goldens."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python structural decode of the pinned golden bytes."""
        source = CHECK.read_text(encoding="utf-8")
        import_raw = bytes.fromhex(golden_hex(source, "goldenImportHex"))
        export_raw = bytes.fromhex(golden_hex(source, "goldenExportHex"))
        imports = decode_section(import_raw, 2, decode_import_entry)
        exports = decode_section(export_raw, 7, decode_export_entry)
        self.assertEqual(list(EXPECTED_IMPORTS), imports)
        self.assertEqual(list(EXPECTED_EXPORTS), exports)

    def test_positive_valid_shapes_verify(self) -> None:
        """Pinned crossings, i31 round-trips, table slots, WASI, sections."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Unpinned handles, bad indices/names/bytes refuse cleanly."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"jsffi-abi: 15/15 passed")

    def test_external_validators_reported(self) -> None:
        """wasm-tools/wasmtime run when present, SKIP otherwise (never fail)."""
        self.assertIn("INFO external/wasm-tools:", self.output)
        self.assertIn("INFO external/wasmtime:", self.output)

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (ABI_MODULE, CHECK):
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
        self.assertIn("check-wasmgc-jsffi-abi:", text)
        self.assertIn("WasmGcJsFfiAbiCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-jsffi-abi" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
