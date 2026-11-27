#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 44 Slot 5A (Class M) triad: WasmGC structured try_table unwinding table.

`native-hs/wasmgc/` gains a pure structured unwinding table
(`WasmGcExnTable`) mapping Haskell `catch#`,
`maskAsyncExceptions#`, and `uninterruptibleMask#` handlers to
deterministic Wasm EH `try_table` (`0x1F`) / `throw` (`0x08`) /
`throw_ref` (`0x0A`) immediates over the Slice 16 `exnref` (`0x69`)
heap shape and tag section, restoring mask depth and explicit stack
frames cleanly (INV-STACK-002), checked by `WasmGcExnTableCheck` via
`make check-wasmgc-exn-table`.

Triad layout (INV-QUAL-007): regression tests pin the exact byte
goldens for the canonical three-frame table, its lowered `try_table`
header, and the probe custom section, with an independent
pure-Python structural decode of the golden bytes; positive tests
exercise table round-trips, the handler primop mapping, the
mask-restore discipline, the Slice 16 lowering, and probe-module
assembly; negative tests verify fail-closed refusal
(`exn-table:`) on out-of-range catch label depths, missing
mask-restore clauses, `exnref` raw closure leaks, catch tag arity
mismatches, truncated immediate vectors, invalid clause opcodes, and
unspilled explicit frames.

INV-TEST-004: the slice is pure unwinding-table encoding over
hand-built fixtures (no live benchmark emitters, no llvm/clr
coupling, no perf claims). The check binary must not touch them
either.
"""
from __future__ import annotations

import os
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

TABLE_MODULE = ROOT / "native-hs" / "wasmgc" / "WasmGcExnTable.hs"
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcExnTableCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_exn_table_triad.py")

REGRESSION_LINES = (
    "PASS regression/golden-table-bytes",
    "PASS regression/try-table-bytes",
    "PASS regression/probe-custom-section",
)

POSITIVE_LINES = (
    "PASS positive/table-roundtrip",
    "PASS positive/handler-mapping",
    "PASS positive/mask-restore-table",
    "PASS positive/try-mapping-valid",
    "PASS positive/probe-assembles",
)

NEGATIVE_LINES = (
    "PASS negative/bad-label-depth",
    "PASS negative/missing-mask-restore",
    "PASS negative/exnref-leak",
    "PASS negative/arity-mismatch",
    "PASS negative/truncated-vector",
    "PASS negative/bad-clause-opcode",
    "PASS negative/unspilled-frame",
)

EXPECTED_ARITIES = ((0, 0), (1, 1))

EXPECTED_FRAMES = (
    # (clause, handler, tag, label, depth, restore, spilled, registered, arity)
    (0x00, 0x00, 0, 0, 0, True, True, True, 0),
    (0x01, 0x01, 1, 1, 1, True, True, True, 1),
    (0x03, 0x02, 0, 2, 2, True, True, True, 0),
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


def run_exn_table_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-exn-table"],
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


def decode_exn_table(raw: bytes) -> tuple[list[tuple[int, int]], list[tuple]]:
    """Independently decode an exn-table to (arities, frames).

    Frames decode as (clause, handler, tag, label, depth, restore,
    spilled, registered, arity) tuples.
    """
    if len(raw) < 4:
        raise AssertionError("golden table too short for magic")
    if raw[:4] != b"EXT1":
        raise AssertionError("golden table magic %r, want EXT1" % raw[:4])
    off = 4
    arity_count, off = decode_u32(raw, off)
    arities = []
    for _ in range(arity_count):
        tag, off = decode_u32(raw, off)
        arity, off = decode_u32(raw, off)
        arities.append((tag, arity))
    frame_count, off = decode_u32(raw, off)
    frames = []
    for _ in range(frame_count):
        if off + 2 > len(raw):
            raise AssertionError("truncated frame header in golden table")
        clause, handler = raw[off], raw[off + 1]
        off += 2
        if clause > 0x03:
            raise AssertionError("bad clause opcode in golden table")
        if handler > 0x02:
            raise AssertionError("bad handler byte in golden table")
        tag, off = decode_u32(raw, off)
        label, off = decode_u32(raw, off)
        depth, off = decode_u32(raw, off)
        if off + 3 > len(raw):
            raise AssertionError("truncated frame flags in golden table")
        restore, spilled, registered = (
            raw[off] == 1,
            raw[off + 1] == 1,
            raw[off + 2] == 1,
        )
        if set(raw[off : off + 3]) - {0, 1}:
            raise AssertionError("bad flag byte in golden table")
        off += 3
        arity, off = decode_u32(raw, off)
        frames.append(
            (clause, handler, tag, label, depth, restore, spilled, registered, arity)
        )
    if off != len(raw):
        raise AssertionError("trailing bytes in golden table")
    return arities, frames


def decode_try_header(raw: bytes) -> tuple[list[int], list[tuple]]:
    """Independently decode a try_table header to (result, catches).

    Returns the result annotation bytes plus the catch clauses as
    (kind, tag-or-None, label) triples.
    """
    if len(raw) < 3:
        raise AssertionError("golden try header too short")
    if raw[0] != 0x1F:
        raise AssertionError("golden try opcode 0x%02x, want 0x1f" % raw[0])
    off = 1
    if raw[off] == 0x40:
        result: list[int] = [0x40]
        off += 1
    else:
        raise AssertionError("golden try fixture must use empty blocktype")
    count, off = decode_u32(raw, off)
    catches = []
    for _ in range(count):
        if off >= len(raw):
            raise AssertionError("truncated catch clause in golden header")
        kind = raw[off]
        off += 1
        if kind in (0x00, 0x01):
            tag, off = decode_u32(raw, off)
            label, off = decode_u32(raw, off)
            catches.append((kind, tag, label))
        elif kind in (0x02, 0x03):
            label, off = decode_u32(raw, off)
            catches.append((kind, None, label))
        else:
            raise AssertionError("bad catch kind in golden header")
    if off != len(raw):
        raise AssertionError("trailing bytes in golden try header")
    return result, catches


def golden_hex(source: str, name: str) -> str:
    match = re.search(name + r'\s*=\s*"([0-9a-f]+)"', source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return match.group(1)


class WasmGcExnTableTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_exn_table_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-exn-table failed:\n" + self.output[-4000:],
        )

    def test_regression_goldens_pinned(self) -> None:
        """Failing-first reproducers: byte-exact goldens in the log."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python structural decode of the pinned golden bytes."""
        source = CHECK.read_text(encoding="utf-8")
        table_raw = bytes.fromhex(golden_hex(source, "goldenTableHex"))
        try_raw = bytes.fromhex(golden_hex(source, "goldenTryHex"))
        arities, frames = decode_exn_table(table_raw)
        self.assertEqual(list(EXPECTED_ARITIES), arities)
        self.assertEqual(list(EXPECTED_FRAMES), frames)
        _result, catches = decode_try_header(try_raw)
        self.assertEqual(
            [(0x00, 0, 0), (0x01, 1, 1), (0x03, None, 2)],
            catches,
        )

    def test_positive_valid_shapes_verify(self) -> None:
        """Round-trips, handler mapping, mask restore, lowering, probe."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Label depths, mask restore, leaks, arities, truncation refuse."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"exn-table: 15/15 passed")

    def test_node_eh_probe_validated(self) -> None:
        """Node WebAssembly.validate/instantiate runs when node exists."""
        self.assertIn("INFO external/node-eh-probe:", self.output)
        if shutil.which("node") is not None:
            self.assertIn(
                "INFO external/node-eh-probe: PASS "
                "(validate=true instantiate=true)",
                self.output,
            )

    def test_external_validators_reported(self) -> None:
        """wasm-tools runs when present, SKIP otherwise (never fail)."""
        self.assertIn("INFO external/wasm-tools:", self.output)

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (TABLE_MODULE, CHECK):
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
        self.assertIn("check-wasmgc-exn-table:", text)
        self.assertIn("WasmGcExnTableCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-exn-table" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
