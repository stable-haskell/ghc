#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 40 Slot 5A (Class M) triad: WasmGC indirect-call table bounds,
re-entrant JS/WASI callback trampoline and safepoint framing.

`native-hs/wasmgc/` gains a pure WasmGC callback-table slice
(`WasmGcCallbackTable`) covering the sealed `funcref` handle table
with its `table.grow`-monotonic committed size and capability
budget, the canonical `call_indirect` signature table with the
`br_on_non_null` null-`funcref` guard, and the host-to-Haskell
re-entrant callback trampoline (sealed token plus capability/mask
verification on re-entry, refusing `maskAsync` uninterruptible
frames), checked by `WasmGcCallbackTableCheck` via
`make check-wasmgc-callback-table`.

Triad layout (INV-QUAL-007): regression tests pin the exact byte
goldens for the canonical callback table (two signatures plus two
sealed entries, committed 2, budget 16), the canonical sealed entry,
and the canonical `[i32] -> [i32]` signature, with an independent
pure-Python structural decode of the golden bytes; positive tests
exercise signature codec round-trips, table decode/re-encode
round-trips, `table.grow` within budget, matching `call_indirect`
type indices with the null guard, and valid re-entrant callbacks;
negative tests verify fail-closed refusal (`callback-table:`) on
`table.grow` above the capability budget, raw `ClosureHdr`/payload
leaks as callback tokens, mismatched `call_indirect` type indices,
re-entrant callbacks into uninterruptible frames, null-`funcref`
trap bypasses, and truncated table bytes.

INV-TEST-004: the slice is pure callback descriptors over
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

CALLBACK_MODULE = ROOT / "native-hs" / "wasmgc" / "WasmGcCallbackTable.hs"
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcCallbackTableCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_callback_table_triad.py")

REGRESSION_LINES = (
    "PASS regression/callback-table-bytes",
    "PASS regression/entry-bytes",
    "PASS regression/sig-bytes",
)

POSITIVE_LINES = (
    "PASS positive/sig-codec-roundtrip",
    "PASS positive/table-roundtrip",
    "PASS positive/valid-grow-within-budget",
    "PASS positive/valid-call-indirect-dispatch",
    "PASS positive/valid-reentry-trampoline",
)

NEGATIVE_LINES = (
    "PASS negative/grow-above-budget",
    "PASS negative/raw-token-leak",
    "PASS negative/mismatched-type-index",
    "PASS negative/uninterruptible-reentry",
    "PASS negative/null-trap-bypass",
    "PASS negative/truncated-table-bytes",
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

VAL_NAMES = {
    0x7F: "i32",
    0x7E: "i64",
    0x7D: "f32",
    0x7C: "f64",
    0x70: "funcref",
    0x6F: "externref",
}


def run_callback_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-callback-table"],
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


def decode_vals(data: bytes, off: int) -> tuple[list[str], int]:
    """Independently decode one value-shape vector."""
    count, off = decode_u32(data, off)
    vals = []
    for _ in range(count):
        if off >= len(data):
            raise AssertionError("truncated sig vector in golden bytes")
        byte = data[off]
        off += 1
        if byte not in VAL_NAMES:
            raise AssertionError("bad sig value byte %#04x" % byte)
        vals.append(VAL_NAMES[byte])
    return vals, off


def decode_sig(data: bytes, off: int) -> tuple[tuple, int]:
    """Independently decode one call_indirect signature."""
    params, off = decode_vals(data, off)
    results, off = decode_vals(data, off)
    return (params, results), off


def decode_entry(data: bytes, off: int) -> tuple[tuple, int]:
    """Independently decode one sealed handle-table entry."""
    idx, off = decode_u32(data, off)
    sig, off = decode_u32(data, off)
    if off >= len(data):
        raise AssertionError("truncated token kind in golden bytes")
    kind = data[off]
    off += 1
    if kind == 0x00:
        token = ("sealed",)
    elif kind == 0x01:
        token = ("raw-closure",)
    elif kind == 0x02:
        token = ("raw-i31",)
    else:
        raise AssertionError("bad token kind byte %#04x" % kind)
    tid, off = decode_u32(data, off)
    return (idx, sig, token, tid), off


def decode_table(raw: bytes) -> tuple[list, list, int, int]:
    """Independently decode a callback table to (sigs, entries, committed, budget)."""
    if raw[:4] != b"CBT1":
        raise AssertionError("golden table magic %r, want CBT1" % raw[:4])
    off = 4
    sig_count, off = decode_u32(raw, off)
    sigs = []
    for _ in range(sig_count):
        sig, off = decode_sig(raw, off)
        sigs.append(sig)
    entry_count, off = decode_u32(raw, off)
    entries = []
    for _ in range(entry_count):
        entry, off = decode_entry(raw, off)
        entries.append(entry)
    committed, off = decode_u32(raw, off)
    budget, off = decode_u32(raw, off)
    if off != len(raw):
        raise AssertionError("trailing bytes in golden table")
    return sigs, entries, committed, budget


def golden_hex(source: str, name: str) -> str:
    match = re.search(name + r' = "([0-9a-f]+)"', source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return match.group(1)


class WasmGcCallbackTableTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_callback_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-callback-table failed:\n" + self.output[-4000:],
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
        entry_raw = bytes.fromhex(golden_hex(source, "goldenEntryHex"))
        sig_raw = bytes.fromhex(golden_hex(source, "goldenSigHex"))
        sigs, entries, committed, budget = decode_table(table_raw)
        self.assertEqual(
            [(["i32"], ["i32"]), (["funcref"], ["externref"])], sigs
        )
        self.assertEqual(
            [
                (0, 0, ("sealed",), 7),
                (1, 1, ("sealed",), 9),
            ],
            entries,
        )
        self.assertEqual(2, committed)
        self.assertEqual(16, budget)
        (entry, off) = decode_entry(entry_raw, 0)
        self.assertEqual((0, 0, ("sealed",), 7), entry)
        self.assertEqual(len(entry_raw), off)
        (sig, off) = decode_sig(sig_raw, 0)
        self.assertEqual((["i32"], ["i32"]), sig)
        self.assertEqual(len(sig_raw), off)

    def test_positive_valid_shapes_verify(self) -> None:
        """Sig codecs, table round-trips, grows, dispatches, re-entry."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Over-budget grows, raw tokens, type mismatch, bad re-entry."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"callback-table: 14/14 passed")

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (CALLBACK_MODULE, CHECK):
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
        self.assertIn("check-wasmgc-callback-table:", text)
        self.assertIn("WasmGcCallbackTableCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-callback-table" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
