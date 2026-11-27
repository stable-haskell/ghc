#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 38 Slot 5B (Class M) triad: WasmGC safepoint RTS lowering.

`native-hs/wasmgc/` gains a pure WasmGC safepoint slice
(`WasmGcRtsSafepoint`) covering explicit Haskell stack-frame
underflow/update/mask descriptors, bounded poll-yield checkpoints
(loop-header counter checks plus explicit frame spills, zero unique
live Haskell state lost across a bounce or async `throwTo`), the
`Weak#` / `StableName#` semantic root registration versus the
ephemeron key-value trace step (host WasmGC GC kept distinct from
Haskell semantic reachability), checked by
`WasmGcRtsSafepointCheck` via `make check-wasmgc-safepoint`.

Triad layout (INV-QUAL-007): regression tests pin the exact byte
goldens for the canonical safepoint table (two polls plus two
spilled frames), the canonical update frame, and the canonical poll
checkpoint, with an independent pure-Python structural decode of the
golden bytes; positive tests exercise frame codec round-trips,
table decode/re-encode round-trips, the full mask/sync-async
delivery table, valid yield spills with registered roots, and valid
ephemeron steps plus an acyclic finalizer graph; negative tests
verify fail-closed refusal (`rts-safepoint:`) on loop backedges
without a safepoint poll, missing (unspilled) explicit frames at a
yield boundary, raw reference escape across unregistered `Weak`
handles, cyclic weak-finalizer self-revival traps, and truncated
safepoint table bytes.

INV-TEST-004: the slice is pure safepoint descriptors over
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

SAFEPOINT_MODULE = ROOT / "native-hs" / "wasmgc" / "WasmGcRtsSafepoint.hs"
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcRtsSafepointCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_rts_safepoint_triad.py")

REGRESSION_LINES = (
    "PASS regression/safepoint-table-bytes",
    "PASS regression/frame-bytes",
    "PASS regression/poll-bytes",
)

POSITIVE_LINES = (
    "PASS positive/frame-codec-roundtrip",
    "PASS positive/table-roundtrip",
    "PASS positive/mask-delivery-table",
    "PASS positive/valid-yield-spill",
    "PASS positive/valid-ephemeron-finalizer",
)

NEGATIVE_LINES = (
    "PASS negative/loop-backedge-without-poll",
    "PASS negative/missing-frame-at-yield",
    "PASS negative/raw-escape-unregistered",
    "PASS negative/self-revival-cycle",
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


def run_safepoint_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-safepoint"],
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


def decode_frame(data: bytes, off: int) -> tuple[tuple, int]:
    """Independently decode one explicit frame descriptor."""
    fid, off = decode_u32(data, off)
    if off + 3 > len(data):
        raise AssertionError("truncated frame header in golden bytes")
    kind, mask, spilled = data[off], data[off + 1], data[off + 2]
    off += 3
    if kind > 0x03:
        raise AssertionError("bad frame kind in golden bytes")
    if mask > 0x02:
        raise AssertionError("bad mask word in golden bytes")
    if spilled > 0x01:
        raise AssertionError("bad spill flag in golden bytes")
    count, off = decode_u32(data, off)
    slots = []
    for _ in range(count):
        slot, off = decode_u32(data, off)
        slots.append(slot)
    return (fid, kind, mask, spilled, tuple(slots)), off


def decode_table(raw: bytes) -> tuple[list[tuple], list[tuple]]:
    """Independently decode a safepoint table to (polls, frames)."""
    if raw[:4] != b"SPT1":
        raise AssertionError("golden table magic %r, want SPT1" % raw[:4])
    off = 4
    poll_count, off = decode_u32(raw, off)
    polls = []
    for _ in range(poll_count):
        loop, off = decode_u32(raw, off)
        bound, off = decode_u32(raw, off)
        if bound == 0:
            raise AssertionError("non-positive poll bound in golden table")
        polls.append((loop, bound))
    frame_count, off = decode_u32(raw, off)
    frames = []
    for _ in range(frame_count):
        frame, off = decode_frame(raw, off)
        frames.append(frame)
    if off != len(raw):
        raise AssertionError("trailing bytes in golden table")
    return polls, frames


def golden_hex(source: str, name: str) -> str:
    match = re.search(name + r' = "([0-9a-f]+)"', source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return match.group(1)


class WasmGcRtsSafepointTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_safepoint_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-safepoint failed:\n" + self.output[-4000:],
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
        frame_raw = bytes.fromhex(golden_hex(source, "goldenFrameHex"))
        poll_raw = bytes.fromhex(golden_hex(source, "goldenPollHex"))
        polls, frames = decode_table(table_raw)
        self.assertEqual([(0, 1024), (1, 2048)], polls)
        self.assertEqual(
            [(0, 0x00, 0x00, 0x01, (1, 2)), (1, 0x01, 0x01, 0x01, (3,))],
            frames,
        )
        (frame, off) = decode_frame(frame_raw, 0)
        self.assertEqual((0, 0x00, 0x00, 0x01, (1, 2)), frame)
        self.assertEqual(len(frame_raw), off)
        loop, off = decode_u32(poll_raw, 0)
        bound, off = decode_u32(poll_raw, off)
        self.assertEqual((0, 1024), (loop, bound))
        self.assertEqual(len(poll_raw), off)

    def test_positive_valid_shapes_verify(self) -> None:
        """Frame codecs, table round-trips, delivery, spills, roots."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Unpolled backedges, unspilled frames, raw escapes, cycles."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"rts-safepoint: 13/13 passed")

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (SAFEPOINT_MODULE, CHECK):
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
        self.assertIn("check-wasmgc-safepoint:", text)
        self.assertIn("WasmGcRtsSafepointCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-safepoint" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
