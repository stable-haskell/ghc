#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 33 Slot 5A (Class M) triad: WASI Preview 2 Component Model
canonical ABI host bridge.

``native-hs/wasmgc/`` gains a pure host-bridge slice
(``WasmGcWasiHostBridge``) covering the canonical ABI
lifting/lowering descriptors for ``utf8`` strings and ``list<u8>``
(flat ``(ptr, len)`` little-endian pairs with strict UTF-8 validation),
``result<T, E>`` (discriminant byte plus LEB128 payload),
capability-scoped ``resource`` host handles (stdio, wall clock,
monotonic clock, random only), deterministic canonical binary framing,
``cabi_realloc`` alignment/bounds invariants, and fail-closed
filesystem/network capability refusal -- checked by
``WasmGcWasiHostCheck.hs`` via ``make check-wasmgc-wasi-host``.

Triad layout (INV-QUAL-007): regression tests pin the byte goldens
for the canonical ``(8, 5)`` flat string pair (``"hello"``), the
canonical ``(16, 3)`` flat list pair, the canonical ``ok 7`` /
``error 2`` result frames, and the canonical ``cabi_realloc`` bump
(64-byte memory, old ``(8, 4)``, align 4, new 8 -> base 12), with an
independent pure-Python structural decode of the golden bytes;
positive tests exercise flat/lift round-trips, non-ASCII UTF-8,
both result widths, the exact-fit realloc boundary, borrow/drop
drain, the default capability allowlist, and monotone handle ids;
negative tests verify fail-closed refusal (``wasi-host:``) on
unaligned pointers, surrogate/overlong/truncated UTF-8, unknown /
double / mismatched handle releases, live-count divergence,
disallowed filesystem/network modules, ungranted capabilities, bad
result discriminants, and realloc misalignment/overflow/out-of-bounds.

INV-TEST-004: the slice is pure descriptor/framing logic over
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

BRIDGE = Path("native-hs/wasmgc/WasmGcWasiHostBridge.hs")
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcWasiHostCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_wasi_host_triad.py")

REGRESSION_LINES = (
    "PASS regression/golden-flat-string",
    "PASS regression/golden-flat-list",
    "PASS regression/golden-result-ok",
    "PASS regression/golden-result-err",
    "PASS regression/golden-realloc",
)

POSITIVE_LINES = (
    "PASS positive/flat-roundtrip",
    "PASS positive/lift-string-list",
    "PASS positive/utf8-roundtrip",
    "PASS positive/result-roundtrip",
    "PASS positive/realloc-exact-fit",
    "PASS positive/resource-borrow-drop",
    "PASS positive/host-caps-allow",
    "PASS positive/handle-monotone",
)

NEGATIVE_LINES = (
    "PASS negative/unaligned-pointer",
    "PASS negative/bad-utf8",
    "PASS negative/handle-leak",
    "PASS negative/disallowed-caps",
    "PASS negative/bad-result-frame",
    "PASS negative/realloc-bounds",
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

# The exact allowlisted (module, field, capability) contracts.
ALLOWLISTED = (
    ("wasi:cli/stdin@0.2.0", "get-stdin", "CapStdio"),
    ("wasi:cli/stdout@0.2.0", "get-stdout", "CapStdio"),
    ("wasi:cli/stderr@0.2.0", "get-stderr", "CapStdio"),
    ("wasi:clocks/wall-clock@0.2.0", "now", "CapClock"),
    ("wasi:clocks/monotonic-clock@0.2.0", "now", "CapMonotonic"),
    ("wasi:random/random@0.2.0", "get-random-bytes", "CapRandom"),
)

# Module families that must be refused outright.
DISALLOWED_FAMILIES = (
    "wasi:filesystem",
    "wasi:sockets",
    "wasi:http",
)


def run_host_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-wasi-host"],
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


def decode_flat_pair(data: bytes) -> tuple[int, int]:
    """Independently decode one flat (ptr, len) little-endian pair."""
    if len(data) != 8:
        raise AssertionError("flat pair golden must be 8 bytes")
    ptr = int.from_bytes(data[0:4], "little")
    length = int.from_bytes(data[4:8], "little")
    return ptr, length


def decode_result(data: bytes) -> tuple[str, int]:
    """Independently decode one result frame (discriminant + u32)."""
    if len(data) < 2:
        raise AssertionError("result golden too short")
    disc = data[0]
    if disc == 0:
        kind = "ok"
    elif disc == 1:
        kind = "error"
    else:
        raise AssertionError("bad result discriminant in golden bytes")
    payload, off = decode_u32(data, 1)
    if off != len(data):
        raise AssertionError("trailing bytes in result golden")
    return kind, payload


def align_up(base: int, align: int) -> int:
    """Independent model of the aligned realloc bump base."""
    return ((base + align - 1) // align) * align


def golden_hex(source: str, name: str) -> str:
    match = re.search(
        name + r'\s*=\s*((?:"[0-9a-f]+"\s*(?:\+\+\s*)?)+)', source
    )
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return "".join(re.findall(r"[0-9a-f]+", match.group(1)))


class WasmGcWasiHostTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_host_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-wasi-host failed:\n" + self.output[-4000:],
        )

    def test_regression_goldens_pinned(self) -> None:
        """Failing-first reproducers: byte-exact goldens in the log."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python structural decode of the pinned golden bytes."""
        source = CHECK.read_text(encoding="utf-8")
        flat_string = bytes.fromhex(golden_hex(source, "goldenFlatStringHex"))
        flat_list = bytes.fromhex(golden_hex(source, "goldenFlatListHex"))
        result_ok = bytes.fromhex(golden_hex(source, "goldenResultOkHex"))
        result_err = bytes.fromhex(golden_hex(source, "goldenResultErrHex"))
        self.assertEqual(decode_flat_pair(flat_string), (8, 5))
        self.assertEqual(decode_flat_pair(flat_list), (16, 3))
        self.assertEqual(decode_result(result_ok), ("ok", 7))
        self.assertEqual(decode_result(result_err), ("error", 2))
        # Independent realloc model: old (8, 4), align 4, new 8.
        self.assertEqual(align_up(8 + 4, 4), 12)
        self.assertLessEqual(12 + 8, 64)

    def test_regression_fixture_memory_shape(self) -> None:
        """The 64-byte image holds 'hello' at 8 and [1,2,3] at 16."""
        mem = (
            bytes(8)
            + b"hello"
            + bytes(3)
            + bytes([1, 2, 3])
            + bytes(45)
        )
        self.assertEqual(len(mem), 64)
        self.assertEqual(mem[8:13], b"hello")
        self.assertEqual(list(mem[16:19]), [1, 2, 3])

    def test_positive_valid_shapes_verify(self) -> None:
        """Round-trips, realloc fit, borrow/drop, caps, monotone ids."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Unaligned/surrogate/leak/capability/frame/bound refusals."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"wasi-host: 19/19 passed")

    def test_allowlist_matches_contract(self) -> None:
        """Every allowlisted import resolves in the bridge source."""
        text = (ROOT / BRIDGE).read_text(encoding="utf-8")
        for mod, field, cap in ALLOWLISTED:
            with self.subTest(contract="%s.%s" % (mod, field)):
                self.assertIn('"%s", "%s", %s' % (mod, field, cap), text)
        for family in DISALLOWED_FAMILIES:
            with self.subTest(family=family):
                self.assertIn('"%s"' % family, text)

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (ROOT / BRIDGE, CHECK):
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
        self.assertIn("check-wasmgc-wasi-host:", text)
        self.assertIn("WasmGcWasiHostCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:")
            and "check-wasmgc-wasi-host" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
