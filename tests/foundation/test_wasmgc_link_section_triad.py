#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 32 Slot 5A (Class M) triad: WasmGC custom ``name`` section,
static reloc linking metadata, and module deduplication.

``native-hs/wasmgc/`` gains a pure static-link slice
(``WasmGcLinkSection``) covering the Wasm custom ``name`` section
(section id ``0``, section name ``"name"``: module-name subsection 0,
function-name map subsection 1, local-name map subsection 2), the
``linking`` custom section (version ``2``, symbol-table subsection 8)
plus the ``reloc.CODE`` / ``reloc.DATA`` custom sections (target
section index plus ``(type, offset, index, addend)`` fixups), and a
pure-Haskell ``WasmGcStaticLink`` pass that merges two link units by
deduplicating identical structural ``rec`` type definitions, rebasing
exports and reloc fixups, and failing closed on duplicate exported
symbol collisions, out-of-range reloc offsets/indices, and truncated
custom sub-sections -- checked by ``WasmGcLinkSectionCheck.hs`` via
``make check-wasmgc-link-section``.

Triad layout (INV-QUAL-007): regression tests pin the exact byte
goldens for the canonical ``name`` section (module ``"app"``, two
function names, two local-name entries), the canonical ``linking``
section (one function symbol plus one data symbol), the canonical
``reloc.CODE`` section (one function-index fixup), and the canonical
two-unit static link (deduped types, rebased exports, rebased
fixups), with an independent pure-Python structural decode of the
golden bytes; positive tests exercise section round-trips, the
name/reloc bound checks, the dedup remap table, and a non-ASCII UTF-8
round-trip; negative tests verify fail-closed refusal
(``link-section:``) on truncated payloads, unknown subsections, bad
linking versions, bad symbol flags/kinds, unknown reloc types, wrong
reloc section names, duplicate name entries, out-of-range
function/local indices, duplicate export collisions, and reloc
offset/index/size overflow.

INV-TEST-004: the slice is pure section/linking encoding over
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

LINK_MODULE = Path("native-hs/wasmgc/WasmGcLinkSection.hs")
CHECK = ROOT / "native-hs" / "wasmgc" / "WasmGcLinkSectionCheck.hs"
SELF = Path("tests/foundation/test_wasmgc_link_section_triad.py")

REGRESSION_LINES = (
    "PASS regression/golden-name-section",
    "PASS regression/golden-linking-section",
    "PASS regression/golden-reloc-section",
    "PASS regression/golden-static-link",
)

POSITIVE_LINES = (
    "PASS positive/name-roundtrip",
    "PASS positive/linking-roundtrip",
    "PASS positive/reloc-roundtrip",
    "PASS positive/name-check-ok",
    "PASS positive/reloc-check-ok",
    "PASS positive/static-link-dedup",
    "PASS positive/utf8-name-roundtrip",
)

NEGATIVE_LINES = (
    "PASS negative/truncated-payload",
    "PASS negative/bad-subsection",
    "PASS negative/bad-linking-meta",
    "PASS negative/bad-reloc-meta",
    "PASS negative/bad-name-bounds",
    "PASS negative/link-collision",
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


def run_link_check() -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    return subprocess.run(
        ["make", "--no-print-directory", "check-wasmgc-link-section"],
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


def decode_name(data: bytes, off: int) -> tuple[str, int]:
    """Decode one length-prefixed UTF-8 name."""
    length, off = decode_u32(data, off)
    raw = data[off : off + length]
    if len(raw) != length:
        raise AssertionError("truncated name in golden bytes")
    return raw.decode("utf-8"), off + length


def custom_section(data: bytes) -> tuple[str, bytes]:
    """Split one custom section into (section name, content bytes)."""
    if len(data) < 2:
        raise AssertionError("golden custom section too short")
    if data[0] != 0:
        raise AssertionError("golden section id %d, want 0" % data[0])
    payload_len, off = decode_u32(data, 1)
    if off + payload_len != len(data):
        raise AssertionError("golden custom section length prefix mismatch")
    sec_name, off = decode_name(data, off)
    return sec_name, data[off:]


def split_subsections(content: bytes) -> list[tuple[int, bytes]]:
    """Split subsection content into (subsection id, payload) pairs."""
    out = []
    off = 0
    while off < len(content):
        sub_id, off = decode_u32(content, off)
        sub_len, off = decode_u32(content, off)
        payload = content[off : off + sub_len]
        if len(payload) != sub_len:
            raise AssertionError("truncated subsection in golden bytes")
        out.append((sub_id, payload))
        off += sub_len
    return out


def decode_indexed_names(payload: bytes) -> list[tuple[int, str]]:
    """Decode a vec of (index, name) associations."""
    count, off = decode_u32(payload, 0)
    entries = []
    for _ in range(count):
        idx, off = decode_u32(payload, off)
        name, off = decode_name(payload, off)
        entries.append((idx, name))
    if off != len(payload):
        raise AssertionError("trailing bytes in golden name map")
    return entries


def decode_name_section(raw: bytes) -> tuple:
    """Independently decode a ``name`` custom section."""
    sec_name, content = custom_section(raw)
    if sec_name != "name":
        raise AssertionError("golden name section name %r" % sec_name)
    subs = split_subsections(content)
    if [sid for sid, _ in subs] != [0, 1, 2]:
        raise AssertionError("golden name subsections must be [0, 1, 2]")
    mod_name, mod_end = decode_name(subs[0][1], 0)
    if mod_end != len(subs[0][1]):
        raise AssertionError("trailing bytes in golden module-name payload")
    funcs = decode_indexed_names(subs[1][1])
    local_payload = subs[2][1]
    local_count, off = decode_u32(local_payload, 0)
    local_entries = []
    for _ in range(local_count):
        func_idx, off = decode_u32(local_payload, off)
        nlocals, off = decode_u32(local_payload, off)
        locals = []
        for _ in range(nlocals):
            local_idx, off = decode_u32(local_payload, off)
            local_name, off = decode_name(local_payload, off)
            locals.append((local_idx, local_name))
        local_entries.append((func_idx, locals))
    if off != len(local_payload):
        raise AssertionError("trailing bytes in golden local-name payload")
    return mod_name, funcs, local_entries


def decode_linking_section(raw: bytes) -> tuple[int, list[tuple]]:
    """Independently decode a ``linking`` custom section."""
    sec_name, content = custom_section(raw)
    if sec_name != "linking":
        raise AssertionError("golden linking section name %r" % sec_name)
    version, off = decode_u32(content, 0)
    subs = split_subsections(content[off:])
    if len(subs) != 1 or subs[0][0] != 8:
        raise AssertionError("golden linking needs one symtab subsection 8")
    payload = subs[0][1]
    count, off = decode_u32(payload, 0)
    syms = []
    for _ in range(count):
        if off >= len(payload):
            raise AssertionError("truncated symbol in golden linking section")
        kind = payload[off]
        if kind not in (0, 1, 2):
            raise AssertionError("bad symbol kind in golden linking section")
        flags, off = decode_u32(payload, off + 1)
        idx, off = decode_u32(payload, off)
        name, off = decode_name(payload, off)
        syms.append((kind, flags, idx, name))
    if off != len(payload):
        raise AssertionError("trailing bytes in golden symbol table")
    return version, syms


def decode_reloc_section(raw: bytes) -> tuple[str, int, list[tuple]]:
    """Independently decode a ``reloc.*`` custom section."""
    sec_name, content = custom_section(raw)
    if sec_name not in ("reloc.CODE", "reloc.DATA"):
        raise AssertionError("golden reloc section name %r" % sec_name)
    target, off = decode_u32(content, 0)
    count, off = decode_u32(content, off)
    entries = []
    for _ in range(count):
        if off + 1 > len(content):
            raise AssertionError("truncated reloc entry in golden section")
        rel_type = content[off]
        if rel_type not in (0, 2, 4, 6):
            raise AssertionError("bad reloc type in golden section")
        rel_off, off = decode_u32(content, off + 1)
        idx, off = decode_u32(content, off)
        addend, off = decode_u32(content, off)
        entries.append((rel_type, rel_off, idx, addend))
    if off != len(content):
        raise AssertionError("trailing bytes in golden reloc section")
    return sec_name, target, entries


def golden_hex(source: str, name: str) -> str:
    match = re.search(
        name + r'\s*=\s*((?:"[0-9a-f]+"\s*(?:\+\+\s*)?)+)', source
    )
    if match is None:
        raise AssertionError("golden %s not pinned in check" % name)
    return "".join(re.findall(r"[0-9a-f]+", match.group(1)))


class WasmGcLinkSectionTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        proc = run_link_check()
        cls.proc = proc
        cls.output = proc.stdout

    def test_check_exits_zero(self) -> None:
        self.assertEqual(
            self.proc.returncode,
            0,
            msg="check-wasmgc-link-section failed:\n" + self.output[-4000:],
        )

    def test_regression_goldens_pinned(self) -> None:
        """Failing-first reproducers: byte-exact goldens in the log."""
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_regression_goldens_decode_independently(self) -> None:
        """Pure-Python structural decode of the pinned golden bytes."""
        source = CHECK.read_text(encoding="utf-8")
        name_raw = bytes.fromhex(golden_hex(source, "goldenNameHex"))
        linking_raw = bytes.fromhex(golden_hex(source, "goldenLinkingHex"))
        reloc_raw = bytes.fromhex(golden_hex(source, "goldenRelocHex"))
        mod_name, funcs, locals = decode_name_section(name_raw)
        self.assertEqual(mod_name, "app")
        self.assertEqual(funcs, [(0, "main"), (1, "helper")])
        self.assertEqual(
            locals, [(0, [(0, "x")]), (1, [(0, "y"), (1, "z")])]
        )
        version, syms = decode_linking_section(linking_raw)
        self.assertEqual(version, 2)
        self.assertEqual(
            syms, [(0, 0, 0, "main"), (1, 0, 0, "table")]
        )
        sec_name, target, entries = decode_reloc_section(reloc_raw)
        self.assertEqual(sec_name, "reloc.CODE")
        self.assertEqual(target, 10)
        self.assertEqual(entries, [(0, 4, 1, 0)])

    def test_positive_valid_shapes_verify(self) -> None:
        """Round-trips, bound checks, dedup remap, UTF-8 names."""
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)

    def test_negative_plants_fail_closed(self) -> None:
        """Truncations, bad metadata, collisions refuse cleanly."""
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.output)
        self.assertNotIn("FAIL ", self.output)
        self.assertRegex(self.output, r"link-section: 17/17 passed")

    def test_pure_boundary_scope_only(self) -> None:
        """No benchmark emitters or neighbouring backends: INV-TEST-004."""
        for path in (ROOT / LINK_MODULE, CHECK):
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
        self.assertIn("check-wasmgc-link-section:", text)
        self.assertIn("WasmGcLinkSectionCheck.hs", text)
        phony_hits = [
            line
            for line in text.splitlines()
            if line.startswith(".PHONY:")
            and "check-wasmgc-link-section" in line
        ]
        self.assertTrue(phony_hits, msg="target missing from .PHONY")


if __name__ == "__main__":
    unittest.main()
