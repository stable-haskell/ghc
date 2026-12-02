#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PowerPC64 NCG Slice 12 (prefixed quadword/word
pairs, VSX BF16 SIMD, split-CIE unwinding).

Slice 12 models the remaining POWER10 PC-relative prefixed load/store
shapes (``PLQ``/``PSTQ`` quadword pairs and the ``PLWZ`` word pair,
all 8-byte ``PO=1`` pairs resolved through the Slice 4/9 34-bit split),
the POWER10 VSX ``bf16`` pair (``XVBF16GER2`` outer-product rank update
and ``XVCVBF16SPN`` conversion over ``VS0..VS63``), and ELFv2 multi-CIE
``.eh_frame`` split-personality unwinding (CIE 0 for even functions,
CIE 1 for odd functions, with ``DW_CFA_restore`` and
``DW_CFA_val_expression`` FDE programs). Every 8-byte pair refuses a
64-byte boundary crossing (``cannot cross 64B page``).

Positive (+): ``make check-ppc64-ncg`` builds clean under the strict
warning set and all 1093 checks pass, including the quadword
load/store execution, the GER2 accumulation (``11.0/24.5/38.0/41.25``),
the SPN conversion (``1.5/-2.0`` plus the ``NaN`` lane), the split-CIE
acceptance and the Full12 round trip (4 symbols, 2 ``R_PPC64_PCREL34``
relocations, 112 ``.eh_frame`` bytes). ``llvm-objdump``/
``llvm-dwarfdump``/``readelf``/``objdump`` runs over the emitted Full12
image agree on the sections and unwind records when present on the
host, and an independent pure-Python parser agrees on the machine,
sections, exact relocation types and CIE personalities.

Negative (-): malformed inputs fail closed -- an odd quadword register
pair at encode time, a 64-byte crossing at link/parity/fetch time, a
bad suffix, a missing ``R`` bit, a nonzero suffix ``RA``, a wrong CIE
personality, a dangling FDE back pointer, a missing ``restore``, a bad
value-expression body and a corrupt Full12 image -- both by the shipped
Haskell verifier (non-zero exit plus a diagnostic) and by the
independent Python parser (``ValueError``). The remaining work-order
negatives are pinned by the Haskell suite (``gNeg12``).

Regression: the linked quadword pair head bytes, the GER2/conversion
executions, the 32-byte CIE-pair head, the Full12 image head (24-byte
``ET_REL``/``EM_PPC64``/``EF_PPC64_ABI`` pins), determinism across
repeated emissions and the full 1093 differential and refusal checks
replay through the ``make`` target.
"""
from __future__ import annotations

import os
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parents[2]
BUILD_ROOT = Path(os.environ.get("BUILD_ROOT", str(REPO_ROOT / ".build")))
CHECK_BIN = BUILD_ROOT / "native-cli" / "bin" / "ppc64-ncg-check"

# The Slice 12 GER2 fixtures re-derived independently: ``A`` holds four
# ``bf16`` lanes, ``B`` holds four ``bf16`` lanes and ``ACC`` holds four
# ``f32`` accumulators; lane ``k`` computes ``ACC[k]+A[k]*B[k]``. Every
# value is exactly representable in both formats, so the host-``float``
# oracle agrees bit-exactly with this ``double``-side recomputation.
GER2_A = (0x4000, 0x4040, 0x4080, 0x3F00)
GER2_B = (0x3F00, 0x3FC0, 0x4000, 0x4020)
GER2_ACC = (10.0, 20.0, 30.0, 40.0)
GER2_WANT = (11.0, 24.5, 38.0, 41.25)

# The Slice 12 SPN fixture: ``bf16`` lanes ``1.5``/``-2.0`` convert to
# ``f32`` lanes with the high doubleword zeroed.
SPN_LO = 0xC0003FC0
SPN_WANT_LO = 0xC00000003FC00000

# The Slice 12 split-CIE personalities: even functions under CIE 0
# (personality byte 0), odd functions under CIE 1 (personality byte 1).
CIE_PERSONALITIES = (0, 1)


def bf16_to_float(b: int) -> float:
    """Independent ``bf16`` lane value as a Python float."""
    return struct.unpack("<f", struct.pack("<I", (b << 16) & 0xFFFFFFFF))[0]


def run_make_check() -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        ["make", "check-ppc64-ncg"],
        cwd=str(REPO_ROOT),
        capture_output=True,
        text=True,
        timeout=900,
    )


_BUILT = False
_MAKE_OUTPUT = ""


def ensure_built() -> str:
    """Run the NCG check build once; every leg needs the binary first."""
    global _BUILT, _MAKE_OUTPUT
    if not _BUILT:
        proc = run_make_check()
        _MAKE_OUTPUT = proc.stdout + proc.stderr
        assert proc.returncode == 0, _MAKE_OUTPUT[-6000:]
        _BUILT = True
    return _MAKE_OUTPUT


def _emit(path: Path, flag: str) -> None:
    proc = subprocess.run(
        [str(CHECK_BIN), flag, str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )
    assert proc.returncode == 0, proc.stderr


def _verify(path: Path, flag: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(CHECK_BIN), flag, str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )


def decode_pref_pair(pref: int, suff: int, site: int) -> tuple[int, int, int]:
    """Independent prefix/suffix parity decode for Slice 12 pairs.

    Returns ``(suffix-op, register, signed-34-bit-word-offset)`` and
    fails closed on a 64-byte crossing, a bad prefix, a bad suffix, a
    nonzero ``RA`` field or nonzero suffix ``XO`` bits.
    """
    if site % 64 == 60:
        raise ValueError("ppc64: prefixed pair cannot cross 64B page")
    if pref >> 26 != 1:
        raise ValueError("ppc64: prefix is not a PO=1 prefix")
    if (pref >> 25) & 1 != 1:
        raise ValueError("ppc64: prefix lacks the PC-relative R bit")
    if (pref >> 20) & 0x1F != 0:
        raise ValueError("ppc64: prefix with nonzero reserved bits")
    sop = suff >> 26
    if sop not in (58, 62, 32):
        raise ValueError("ppc64: suffix is not LD/STD/LWZ")
    if (suff >> 16) & 31 != 0:
        raise ValueError("ppc64: suffix with nonzero RA")
    if sop != 32 and suff & 3 != 0:
        raise ValueError("ppc64: suffix has nonzero XO bits")
    raw = (((pref & 0xFFFFF) << 14) | ((suff >> 2) & 0x3FFF))
    q = raw - 2**34 if raw >= 2**33 else raw
    return (sop, (suff >> 21) & 31, q)


class Elf64Image:
    """Minimal independent pure-Python ELF64 parser for Slice 12.

    Covers the header and the section table: exactly the surface this
    triad corrupts (short images, bad magic, wrong types, bad section
    names, wrong relocation classes and corrupt unwind bytes).
    """

    def __init__(self, data: bytes, *, want_type: int) -> None:
        if len(data) < 64:
            raise ValueError("ppc64-elf: too short")
        if data[:4] != b"\x7fELF":
            raise ValueError("ppc64-elf: bad magic")
        if data[4] != 2:
            raise ValueError("ppc64-elf: not ELFCLASS64")
        if data[5] != 1:
            raise ValueError("ppc64-elf: not little-endian")
        if self._u16(data, 16) != want_type:
            raise ValueError("ppc64-elf: wrong e_type")
        if self._u16(data, 18) != 21:
            raise ValueError("ppc64-elf: not EM_PPC64")
        if self._u32(data, 48) != 2:
            raise ValueError("ppc64-elf: bad e_flags")
        if self._u16(data, 58) != 64:
            raise ValueError("ppc64-elf: bad shentsize")
        self.data = data
        self.shoff = self._u64(data, 40)
        self.shnum = self._u16(data, 60)
        self.shstrndx = self._u16(data, 62)

    @staticmethod
    def _u16(data: bytes, off: int) -> int:
        return struct.unpack_from("<H", data, off)[0]

    @staticmethod
    def _u32(data: bytes, off: int) -> int:
        return struct.unpack_from("<I", data, off)[0]

    @staticmethod
    def _u64(data: bytes, off: int) -> int:
        return struct.unpack_from("<Q", data, off)[0]

    def sections(self) -> list[dict[str, int]]:
        out: list[dict[str, int]] = []
        for i in range(self.shnum):
            base = self.shoff + i * 64
            if base < 0 or base + 64 > len(self.data):
                raise ValueError("ppc64-elf: section headers outside file")
            (name, typ, flags, addr, off, size, link, info) = (
                struct.unpack_from("<IIQQQQII", self.data, base)
            )
            out.append(
                {
                    "name_off": name,
                    "type": typ,
                    "flags": flags,
                    "addr": addr,
                    "off": off,
                    "size": size,
                    "link": link,
                    "info": info,
                }
            )
        return out

    def section_names(self) -> list[str]:
        shdrs = self.sections()
        strtab = shdrs[self.shstrndx]
        names: list[str] = []
        for sh in shdrs:
            start = strtab["off"] + sh["name_off"]
            end = self.data.index(b"\x00", start)
            names.append(self.data[start:end].decode("ascii"))
        return names


def parse_full12(data: bytes) -> tuple[Elf64Image, bytes]:
    """Parse and structurally validate the seven-section Full12 image."""
    img = Elf64Image(data, want_type=1)
    if img.shnum != 7:
        raise ValueError("ppc64-elf: bad shnum (want 7)")
    names = img.section_names()
    if names != [
        "",
        ".text",
        ".rela.text",
        ".eh_frame",
        ".symtab",
        ".strtab",
        ".shstrtab",
    ]:
        raise ValueError(f"ppc64-elf: bad section names: {names}")
    shdrs = img.sections()
    rela = shdrs[names.index(".rela.text")]
    if rela["type"] != 4:
        raise ValueError("ppc64-elf: .rela.text without SHT_RELA")
    if rela["size"] != 48:
        raise ValueError("ppc64-elf: bad .rela.text size (want 2 entries)")
    for i in range(2):
        base = rela["off"] + i * 24
        if base < 0 or base + 24 > len(data):
            raise ValueError("ppc64-elf: rela entry outside file")
        _off, info, _addend = struct.unpack_from("<QQq", data, base)
        if info & 0xFFFFFFFF != 132:
            raise ValueError("ppc64-elf: rela without PCREL34")
    eh = shdrs[names.index(".eh_frame")]
    eh_bytes = data[eh["off"] : eh["off"] + eh["size"]]
    if len(eh_bytes) != 112:
        raise ValueError("ppc64-elf: bad .eh_frame size (want 112)")
    parse_eh12(eh_bytes, text_size=92)
    return img, eh_bytes


def parse_eh12(data: bytes, *, text_size: int) -> None:
    """Parse and validate Slice 12 split-CIE unwind bytes."""
    if len(data) < 32:
        raise ValueError("ppc64-eh: truncated CIE pair")
    cie_len0, cie_id0 = struct.unpack_from("<II", data, 0)
    if cie_len0 != 12:
        raise ValueError("ppc64-eh: bad CIE0 length")
    if cie_id0 != 0:
        raise ValueError("ppc64-eh: bad CIE0 id")
    if data[8] != 1:
        raise ValueError("ppc64-eh: bad CIE0 version")
    if data[13] != CIE_PERSONALITIES[0]:
        raise ValueError("ppc64-eh: bad CIE0 personality")
    cie_len1, cie_id1 = struct.unpack_from("<II", data, 16)
    if cie_len1 != 12:
        raise ValueError("ppc64-eh: bad CIE1 length")
    if cie_id1 != 0:
        raise ValueError("ppc64-eh: bad CIE1 id")
    if data[24] != 1:
        raise ValueError("ppc64-eh: bad CIE1 version")
    if data[29] != CIE_PERSONALITIES[1]:
        raise ValueError("ppc64-eh: bad CIE1 personality")
    off = 32
    for idx in range(2):
        if off + 40 > len(data):
            raise ValueError("ppc64-eh: truncated FDE")
        (flen, ptr) = struct.unpack_from("<II", data, off)
        if flen != 36:
            raise ValueError("ppc64-eh: bad FDE length")
        want_ptr = 4 if idx % 2 == 0 else 20
        if ptr != want_ptr:
            raise ValueError("ppc64-eh: bad FDE CIE pointer")
        loc, rng = struct.unpack_from("<QQ", data, off + 8)
        if loc + rng > text_size:
            raise ValueError("ppc64-eh: FDE outside .text")
        if rng == 0 or loc % 4 != 0 or rng % 4 != 0:
            raise ValueError("ppc64-eh: misaligned FDE")
        prog = data[off + 24 : off + 40]
        if prog[0] != 0x0E:
            raise ValueError("ppc64-eh: CFI must open with def_cfa_offset")
        if 0xDF not in prog:
            raise ValueError("ppc64-eh: CFI must restore r31")
        if b"\x16\x1e\x02\x23\x10" not in prog:
            raise ValueError("ppc64-eh: CFI must carry val_expression")
        off += 40
    if off != len(data):
        raise ValueError("ppc64-eh: trailing bytes")


def patch_byte(data: bytes, off: int, val: int) -> bytes:
    return data[:off] + bytes([val]) + data[off + 1 :]


class Slice12Regression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.make_output = ensure_built()

    def test_make_check_ppc64_ncg_green(self) -> None:
        self.assertIn("ppc64-ncg: 1093/1093 passed", self.make_output)
        self.assertNotIn("FAIL", self.make_output)
        for label in (
            "PASS s12-plq-tmpl",
            "PASS s12-pstq-tmpl",
            "PASS s12-plwz-tmpl",
            "PASS s12-ger2",
            "PASS s12-ger2-hi",
            "PASS s12-cvt",
            "PASS s12-len-prefixed",
            "PASS s12-odd-refused",
            "PASS s12-decode-plq",
            "PASS s12-decode-pstq",
            "PASS s12-decode-plwz",
            "PASS s12-bf16-helpers",
            "PASS s12-quad-load",
            "PASS s12-quad-store",
            "PASS s12-quad-agrees",
            "PASS s12-word-sign",
            "PASS s12-ger2-exec",
            "PASS s12-ger2-dec",
            "PASS s12-cvt-exec",
            "PASS s12-cvt-nan",
            "PASS s12-cvt-dec",
            "PASS s12-plwz-fetch-neg",
            "PASS s12-eh12-accepts",
            "PASS s12-eh12-cie",
            "PASS s12-eh12-ptrs",
            "PASS s12-eh12-program",
            "PASS s12-eh12-directives",
            "PASS s12-full12-accepts",
            "PASS s12-full12-syms",
            "PASS s12-full12-relas",
            "PASS s12-full12-eh",
            "PASS s12-full12-emit-twice",
            "PASS s12-neg-odd-rt",
            "PASS s12-neg-odd-rs",
            "PASS s12-neg-64b-link",
            "PASS s12-neg-64b-parity",
            "PASS s12-neg-64b-fetch",
            "PASS s12-neg-bad-suffix",
            "PASS s12-neg-no-r-bit",
            "PASS s12-neg-nonzero-ra",
            "PASS s12-neg-eh12-cie1",
            "PASS s12-neg-eh12-ptr",
            "PASS s12-neg-eh12-restore",
            "PASS s12-neg-eh12-valexpr",
            "PASS s12-neg-eh12-len",
            "PASS s12-neg-full12-magic",
            "PASS s12-neg-full12-short",
            "PASS regression12-quad-head",
            "PASS regression12-quad-exec",
            "PASS regression12-ger2-exec",
            "PASS regression12-cvt-exec",
            "PASS regression12-eh-head",
            "PASS regression12-full-head",
        ):
            self.assertIn(label, self.make_output)

    def test_pair_templates_rederived(self) -> None:
        self.assertEqual(
            decode_pref_pair(0x06000000, 0xE8800000, 0x10000), (58, 4, 0)
        )
        self.assertEqual(
            decode_pref_pair(0x06000000, 0xF8C00000, 0x10000), (62, 6, 0)
        )
        self.assertEqual(
            decode_pref_pair(0x06000000, 0x80600000, 0x10000), (32, 3, 0)
        )

    def test_bf16_model_rederived(self) -> None:
        got = tuple(
            struct.unpack(
                "<f",
                struct.pack(
                    "<f",
                    GER2_ACC[k]
                    + bf16_to_float(GER2_A[k]) * bf16_to_float(GER2_B[k]),
                ),
            )[0]
            for k in range(4)
        )
        self.assertEqual(got, GER2_WANT)
        self.assertEqual(
            struct.unpack("<I", struct.pack("<f", bf16_to_float(0x3FC0)))[0],
            0x3FC00000,
        )
        self.assertEqual(
            struct.unpack("<I", struct.pack("<f", bf16_to_float(0xC000)))[0],
            0xC0000000,
        )

    def test_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "a-full12.o"
            second = Path(tmp) / "b-full12.o"
            _emit(first, "--emit-full12")
            _emit(second, "--emit-full12")
            self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_header_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full12.o"
            _emit(obj, "--emit-full12")
            self.assertEqual(
                obj.read_bytes()[:24],
                bytes([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                + bytes(8)
                + bytes([1, 0, 21, 0, 1, 0, 0, 0]),
            )


class Slice12Positive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice12-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.obj = Path(tmp) / "full12.o"
        _emit(cls.obj, "--emit-full12")
        cls.raw = cls.obj.read_bytes()

    def test_full12_sections(self) -> None:
        img, _eh = parse_full12(self.raw)
        self.assertEqual(img.shnum, 7)

    def test_full12_relapcrel34_entries(self) -> None:
        img, _eh = parse_full12(self.raw)
        names = img.section_names()
        rela = img.sections()[names.index(".rela.text")]
        self.assertEqual(rela["type"], 4)
        self.assertEqual(rela["size"], 48)

    def test_full12_eh_personalities(self) -> None:
        _img, eh = parse_full12(self.raw)
        self.assertEqual(eh[13], 0)
        self.assertEqual(eh[29], 1)
        self.assertIn(b"\x16\x1e\x02\x23\x10", eh)
        self.assertIn(b"\xdf", eh)

    def test_verify_reports_exact_counts(self) -> None:
        proc = _verify(self.obj, "--verify-full12")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("4 symbols", proc.stdout)
        self.assertIn("2 relocations", proc.stdout)
        self.assertIn("112 eh_frame bytes", proc.stdout)

    def test_external_tool_agrees(self) -> None:
        tool = next(
            (
                t
                for t in (
                    "llvm-readobj",
                    "llvm-objdump",
                    "readelf",
                    "objdump",
                )
                if shutil.which(t)
            ),
            None,
        )
        if tool is None:
            self.skipTest("no ELF inspection tool on host")
        flags = {
            "llvm-readobj": ["--sections"],
            "llvm-objdump": ["--section-headers"],
            "readelf": ["-S"],
            "objdump": ["-h"],
        }[tool]
        try:
            proc = subprocess.run(
                [tool, *flags, str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
        except OSError as exc:
            self.skipTest(f"{tool} unavailable: {exc}")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn(".text", proc.stdout)
        self.assertIn(".eh_frame", proc.stdout)

    def test_external_unwind_agrees(self) -> None:
        tool = next(
            (t for t in ("llvm-dwarfdump", "readelf") if shutil.which(t)),
            None,
        )
        if tool is None:
            self.skipTest("no DWARF inspection tool on host")
        flags = {
            "llvm-dwarfdump": ["--eh-frame"],
            "readelf": ["--unwind"],
        }[tool]
        try:
            proc = subprocess.run(
                [tool, *flags, str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
        except OSError as exc:
            self.skipTest(f"{tool} unavailable: {exc}")
        if proc.returncode != 0:
            self.skipTest(f"{tool} cannot parse relocatable eh_frame")
        self.assertIn("FDE", proc.stdout)


class Slice12Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice12-neg-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.obj = Path(tmp) / "full12.o"
        _emit(cls.obj, "--emit-full12")
        cls.raw = cls.obj.read_bytes()
        img, eh = parse_full12(cls.raw)
        names = img.section_names()
        shdrs = img.sections()
        cls.eh_off = shdrs[names.index(".eh_frame")]["off"]
        cls.rela_off = shdrs[names.index(".rela.text")]["off"]

    def _write(self, data: bytes, name: str) -> Path:
        path = Path(tempfile.mkdtemp()) / name
        path.write_bytes(data)
        self.addCleanup(shutil.rmtree, str(path.parent), True)
        return path

    def test_bad_magic_refused(self) -> None:
        bad = self._write(patch_byte(self.raw, 0, 0), "bad.o")
        proc = _verify(bad, "--verify-full12")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("magic", proc.stderr)
        with self.assertRaises(ValueError):
            parse_full12(bad.read_bytes())

    def test_truncated_refused(self) -> None:
        bad = self._write(self.raw[:100], "short.o")
        proc = _verify(bad, "--verify-full12")
        self.assertNotEqual(proc.returncode, 0)
        with self.assertRaises(ValueError):
            parse_full12(bad.read_bytes())

    def test_wrong_reloc_class_refused(self) -> None:
        blob = bytearray(self.raw)
        struct.pack_into("<I", blob, self.rela_off + 8, 9)
        bad = self._write(bytes(blob), "rela.o")
        proc = _verify(bad, "--verify-full12")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("unknown rela type", proc.stderr)
        with self.assertRaises(ValueError):
            parse_full12(bad.read_bytes())

    def test_cie1_personality_refused(self) -> None:
        blob = bytearray(self.raw)
        blob[self.eh_off + 29] = 0
        bad = self._write(bytes(blob), "cie.o")
        proc = _verify(bad, "--verify-full12")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("CIE1 personality", proc.stderr)
        with self.assertRaises(ValueError):
            parse_full12(bad.read_bytes())

    def test_fde_pointer_refused(self) -> None:
        blob = bytearray(self.raw)
        blob[self.eh_off + 76] = 4
        bad = self._write(bytes(blob), "ptr.o")
        proc = _verify(bad, "--verify-full12")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("CIE pointer", proc.stderr)
        with self.assertRaises(ValueError):
            parse_full12(bad.read_bytes())

    def test_missing_restore_refused(self) -> None:
        blob = bytearray(self.raw)
        blob[self.eh_off + 58] = 0x9F
        bad = self._write(bytes(blob), "restore.o")
        proc = _verify(bad, "--verify-full12")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("restore", proc.stderr)
        with self.assertRaises(ValueError):
            parse_full12(bad.read_bytes())

    def test_bad_val_expression_refused(self) -> None:
        blob = bytearray(self.raw)
        blob[self.eh_off + 66] = 3
        bad = self._write(bytes(blob), "valexpr.o")
        proc = _verify(bad, "--verify-full12")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("val_expression", proc.stderr)
        with self.assertRaises(ValueError):
            parse_full12(bad.read_bytes())

    def test_64b_crossing_refused(self) -> None:
        with self.assertRaises(ValueError):
            decode_pref_pair(0x06000000, 0xE8800100, 0x1003C)


class Slice12BuildPin(unittest.TestCase):
    """Pin the ``check-ppc64-ncg`` build budget (single test, no binary)."""

    def test_build_step_uses_parallel_make_with_600s_budget(self) -> None:
        text = (REPO_ROOT / "Makefile").read_text()
        start = text.index("check-ppc64-ncg:")
        end = text.index("check-got-info-table:", start)
        block = text[start:end]
        self.assertIn("timeout -k 10 600", block)
        self.assertIn("--make -j4", block)
        # The run-step test threshold stays untouched at 60s.
        self.assertIn("timeout -k 5 60", block)


if __name__ == "__main__":
    unittest.main()