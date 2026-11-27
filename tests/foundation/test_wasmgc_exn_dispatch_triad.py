#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 31 Slot 5A (Class M) triad: WasmGC exception-tag & cast dispatch.

`native-hs/wasmgc/` gains a pure WasmGC exception-handling / GC-dispatch
encoding (`WasmGcExnDispatch`) covering the `exnref` heap shape, the
`tag` section (id 13), `throw` / `throw_ref` / `try_table` immediates
paired with explicit RTS mask-state delivery, and `ref.test` /
`ref.cast` / `br_on_cast` / `br_on_cast_fail` closure-subtype dispatch,
checked by `WasmGcExnDispatchCheck` via `make check-wasmgc-exn-dispatch`.

Triad layout (INV-QUAL-007): regression tests pin the exact byte
goldens for the canonical two-tag section (sync tag 0, async tag 1),
the canonical `try_table` header (`catch 0/0` plus `catch_all 1`),
and the canonical two-arm closure dispatch, with an independent
pure-Python structural decode of the golden bytes; positive tests
exercise tag round-trips, the full mask/class delivery table,
`throw` / `try` immediates, valid cast dispatches, `exnref` codecs,
and probe-module assembly; negative tests verify fail-closed refusal
(`exn-dispatch:`) on truncated payloads, invalid catch-clause tags,
unindexed label targets, type-index mismatches, bad mask bytes, bad
tag attributes, and bad cast flags.

INV-TEST-004: the slice is pure dispatch encoding over hand-built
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

DISPATCH_MODULE = ROOT / "native-hs" / "wasmgc" / "WasmGcExnDispatch.hs"
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcExnDispatchCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_exn_dispatch_triad.py")

REGRESSION_LINES = (
    "PASS regression/golden-tag-section",
    "PASS regression/try-table-bytes",
    "PASS regression/cast-dispatch-bytes",
)

POSITIVE_LINES = (
    "PASS positive/tag-roundtrip",
    "PASS positive/mask-delivery-table",
    "PASS positive/throw-try-encoding",
    "PASS positive/cast-dispatch-valid",
    "PASS positive/exnref-codec",
    "PASS positive/probe-module-assembles",
)

NEGATIVE_LINES = (
    "PASS negative/truncated-payload",
    "PASS negative/bad-catch-tag",
    "PASS negative/unindexed-label",
    "PASS negative/type-index-mismatch",
    "PASS negative/bad-mask-byte",
    "PASS negative/bad-tag-attr",
    "PASS negative/bad-cast-flags",
)

EXPECTED_TAGS = (0, 1)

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


def run_exn_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-exn-dispatch"],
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


def decode_tag_section(raw: bytes) -> list[int]:
    """Independently decode a tag section to its type indices."""
    if len(raw) < 2:
        raise AssertionError("golden tag section too short")
    if raw[0] != 13:
        raise AssertionError("golden tag section id %d, want 13" % raw[0])
    payload_len, off = decode_u32(raw, 1)
    if off + payload_len != len(raw):
        raise AssertionError("golden tag section length prefix mismatch")
    count, off = decode_u32(raw, off)
    indices = []
    for _ in range(count):
        if off + 2 > len(raw):
            raise AssertionError("truncated tag entry in golden section")
        if raw[off] != 0x00:
            raise AssertionError("non-exception tag attribute in golden")
        type_idx, off = decode_u32(raw, off + 1)
        indices.append(type_idx)
    if off != len(raw):
        raise AssertionError("trailing bytes in golden tag section")
    return indices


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


def decode_dispatch_arms(raw: bytes, arms: int) -> tuple[list[tuple], int]:
    """Independently decode N br_on_cast arms plus the br fallthrough."""
    off = 0
    decoded = []
    for _ in range(arms):
        if off + 5 > len(raw):
            raise AssertionError("truncated dispatch arm in golden bytes")
        if raw[off] != 0xFB or raw[off + 1] != 0x18:
            raise AssertionError("golden arm is not br_on_cast")
        if raw[off + 2] != 0x00:
            raise AssertionError("golden arm must use null-null flags")
        label, off = decode_u32(raw, off + 3)
        scrut, off = decode_u32(raw, off)
        arm, off = decode_u32(raw, off)
        decoded.append((label, scrut, arm))
    if off + 1 > len(raw) or raw[off] != 0x0C:
        raise AssertionError("golden dispatch missing br fallthrough")
    fall, off = decode_u32(raw, off + 1)
    if off != len(raw):
        raise AssertionError("trailing bytes in golden dispatch")
    return decoded, fall


def golden_hex(source: str, name: str) -> str:
    match = re.search(name + r' = "([0-9a-f]+)"', source)
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return match.group(1)


class WasmGcExnDispatchTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_exn_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-exn-dispatch failed:\n" + self.output[-4000:],
        )

    def test_regression_goldens_pinned(self) -> None:
        """Failing-first reproducers: byte-exact goldens in the log."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python structural decode of the pinned golden bytes."""
        source = CHECK.read_text(encoding="utf-8")
        tag_raw = bytes.fromhex(golden_hex(source, "goldenTagHex"))
        try_raw = bytes.fromhex(golden_hex(source, "goldenTryHex"))
        dispatch_raw = bytes.fromhex(golden_hex(source, "goldenDispatchHex"))
        self.assertEqual(list(EXPECTED_TAGS), decode_tag_section(tag_raw))
        _result, catches = decode_try_header(try_raw)
        self.assertEqual(
            [(0x00, 0, 0), (0x02, None, 1)],
            catches,
        )
        arms, fall = decode_dispatch_arms(dispatch_raw, 2)
        self.assertEqual([(0, 3, 5), (1, 3, 7)], arms)
        self.assertEqual(2, fall)

    def test_positive_valid_shapes_verify(self) -> None:
        """Delivery table, throw/try immediates, dispatches, codecs."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Truncated tags, bad catch kinds/labels/types refuse cleanly."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"exn-dispatch: 16/16 passed")

    def test_external_validators_reported(self) -> None:
        """wasm-tools/wasmtime run when present, SKIP otherwise (never fail)."""
        self.assertIn("INFO external/wasm-tools:", self.output)
        self.assertIn("INFO external/wasmtime:", self.output)

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (DISPATCH_MODULE, CHECK):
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
        self.assertIn("check-wasmgc-exn-dispatch:", text)
        self.assertIn("WasmGcExnDispatchCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:") and "check-wasmgc-exn-dispatch" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
