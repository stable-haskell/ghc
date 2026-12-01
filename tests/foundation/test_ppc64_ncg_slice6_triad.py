#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PowerPC64 NCG Slice 6 (POWER9/10 VSX 128-bit
quadword SIMD, ELFv2 TOC-to-PCREL relaxation, multi-object linking).

Slice 6 extends the ``ppc64le`` ELFv2 NCG with DQ-form ``LXV``/``STXV``
quadword loads/stores over ``VS0``..``VS63``, lane-wise double-precision
``XVADDDP``/``XVMULDP`` and 128-bit ``XXLXOR``, the
``canRelaxTocToPcrel`` TOC-to-PCREL relaxation contract, the
``loadProcMulti`` multi-object ``ET_REL`` link step (cross-module calls
and tail calls stay ``R_PPC64_REL24``), and the ``verifyPpc64Relas``
relocation-section validator -- all covered by the seven-section Full6
object, its ``st_other`` bytes, and the structural CFI verifier.

Positive (+): the ``make check-ppc64-ncg`` suite builds clean under the
strict Slice 6 warning set and all 1093 checks pass; the emitted Full6
object is valid ELF64 (magic, class, data, type, machine, flags), its
section headers name the expected sections with boundary-correct sizes
(168-byte ``.text``, 112-byte ``.eh_frame``), its three relocations
carry the valid relocation classes (``R_PPC64_TOC16_HA``/``LO_DS`` at
the TOC pair, ``R_PPC64_REL24`` at the PLT call), its symbols resolve
(three functions with exact extents and ``st_other`` bytes, the
absolute TOC slot, the ``UNDEF`` PLT external), and its ``.eh_frame``
records parse (CIE length/id/version, per-function FDE coverage with
the 8-byte CFI program pinning ``def_cfa_offset 32`` plus the
``%r31``/``LR`` offsets). An independent pure-Python ELF parser
re-verifies every field including ``st_other`` and the CFI program,
and the external third-party tool (Apple ``objdump``,
``llvm-readobj`` when present) agrees on the machine, sections,
symbols, relocation classes it names (``R_PPC64_TOC16_HA``,
``R_PPC64_REL24``) and the ``0x60`` local-entry byte.

Negative (-): corrupt objects are refused fail-closed -- truncated
images, bad magic, a wrong section count, an unknown relocation class,
an FDE outside ``.text``, a bad CIE id, a reserved ``st_other``
local-entry value, and a CFI program whose CFA does not match the
frame -- both by the shipped Haskell verifier (non-zero exit plus a
diagnostic) and by the independent Python parser (``ValueError``).
Invalid 6-bit VSX registers, unaligned/out-of-range DQ offsets,
illegal ``.localentry`` values, corrupt relocation sections,
duplicate/unresolved multi-object symbols and TOC relocations without
a base register are refused at encode/link/verify time by the Haskell
suite (``gNeg6``).

Regression: the pristine emitted object verifies byte-identically
across repeated emissions (deterministic output), pins the 24-byte
ELF header and the VSX/multi-object execution behavior, and the
``make`` target replays the full 1093 differential/behavioral suite
(VSX arithmetic, multi-object call/tail-call, TOC/PCREL agreement,
CFI acceptance). A six-section image is still rejected by the
seven-section Full6 verifier (section-count boundary).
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

EM_PPC64 = 21
R_PPC64_REL24 = 10
R_PPC64_TOC16_HA = 50
R_PPC64_TOC16_LO_DS = 52
VECSLOT = 0x40300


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


def emit_full6_object(path: Path) -> None:
    proc = subprocess.run(
        [str(CHECK_BIN), "--emit-full6", str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )
    assert proc.returncode == 0, proc.stderr


def verify_full6_object(path: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(CHECK_BIN), "--verify-full6", str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )


class Elf64:
    """Minimal independent pure-Python ELF64 parser (little-endian)."""

    def __init__(self, data: bytes) -> None:
        self.data = data
        self._parse()

    def _u16(self, off: int) -> int:
        return struct.unpack_from("<H", self.data, off)[0]

    def _u32(self, off: int) -> int:
        return struct.unpack_from("<I", self.data, off)[0]

    def _u64(self, off: int) -> int:
        return struct.unpack_from("<Q", self.data, off)[0]

    def _check(self, cond: bool, msg: str) -> None:
        if not cond:
            raise ValueError(msg)

    def _parse(self) -> None:
        data = self.data
        self._check(len(data) >= 64, "ppc64-elf: image too short")
        self._check(data[:4] == b"\x7fELF", "ppc64-elf: bad ELF magic")
        self._check(data[4] == 2, "ppc64-elf: not ELFCLASS64")
        self._check(data[5] == 1, "ppc64-elf: not little-endian")
        self._check(self._u16(16) == 1, "ppc64-elf: not ET_REL")
        self._check(self._u16(18) == EM_PPC64, "ppc64-elf: not EM_PPC64")
        self._check(self._u32(48) == 2, "ppc64-elf: bad e_flags")
        self._check(self._u16(58) == 64, "ppc64-elf: bad shentsize")
        shnum = self._u16(60)
        self._check(shnum == 7, "ppc64-elf: bad shnum (want 7)")
        self._check(self._u16(62) == 6, "ppc64-elf: bad shstrndx (want 6)")
        shoff = self._u64(40)
        self._check(shoff + 7 * 64 <= len(data), "ppc64-elf: shdrs outside file")
        self.sections = []
        for i in range(7):
            base = shoff + i * 64
            self.sections.append(
                {
                    "name_off": self._u32(base),
                    "type": self._u32(base + 4),
                    "off": self._u64(base + 24),
                    "size": self._u64(base + 32),
                }
            )
        shstr = self.sections[6]
        self.names = {}
        for i, sec in enumerate(self.sections):
            end = data.index(b"\x00", shstr["off"] + sec["name_off"])
            self.names[i] = data[
                shstr["off"] + sec["name_off"] : end
            ].decode("ascii")
        self._check(
            [self.names[i] for i in range(7)]
            == [
                "",
                ".text",
                ".rela.text",
                ".eh_frame",
                ".symtab",
                ".strtab",
                ".shstrtab",
            ],
            "ppc64-elf: bad section names",
        )
        text = self.sections[1]
        self._check(text["type"] == 1, "ppc64-elf: .text not PROGBITS")
        self._check(text["size"] == 168, "ppc64-elf: bad .text size")
        self.text = data[text["off"] : text["off"] + text["size"]]
        rela = self.sections[2]
        self._check(rela["size"] % 24 == 0, "ppc64-elf: bad rela size")
        self.relocations = []
        for i in range(rela["size"] // 24):
            base = rela["off"] + i * 24
            off = self._u64(base)
            info = self._u64(base + 8)
            addend = self._u64(base + 16)
            self._check(
                off + 4 <= text["size"] and off % 4 == 0,
                "ppc64-elf: rela offset out of .text",
            )
            rtype = info & 0xFFFFFFFF
            self._check(
                rtype
                in (
                    R_PPC64_REL24,
                    R_PPC64_TOC16_HA,
                    R_PPC64_TOC16_LO_DS,
                ),
                "ppc64-elf: unknown rela type",
            )
            self.relocations.append(
                {
                    "off": off,
                    "type": rtype,
                    "sym": info >> 32,
                    "addend": addend,
                }
            )
        symtab = self.sections[4]
        strtab = self.sections[5]
        self.symbols = []
        for i in range(symtab["size"] // 24):
            base = symtab["off"] + i * 24
            name_off = self._u32(base)
            info = data[base + 4]
            other = data[base + 5]
            shndx = self._u16(base + 6)
            value = self._u64(base + 8)
            size = self._u64(base + 16)
            if i == 0:
                name = ""
            else:
                end = data.index(b"\x00", strtab["off"] + name_off)
                name = data[strtab["off"] + name_off : end].decode("ascii")
            typ = info & 0xF
            if i >= 3:
                if typ == 2 and shndx == 1:
                    self._check(
                        (other >> 5) not in (1, 7),
                        "ppc64-elf: reserved local-entry value",
                    )
                else:
                    self._check(
                        other == 0, "ppc64-elf: unexpected local entry"
                    )
            self.symbols.append(
                {
                    "name": name,
                    "bind": info >> 4,
                    "type": typ,
                    "other": other,
                    "shndx": shndx,
                    "value": value,
                    "size": size,
                }
            )
        eh = self.sections[3]
        self._check(eh["size"] == 112, "ppc64-eh: bad size")
        self.eh = data[eh["off"] : eh["off"] + eh["size"]]
        self._check(self._u32(eh["off"]) == 12, "ppc64-eh: bad CIE length")
        self._check(self._u32(eh["off"] + 4) == 0, "ppc64-eh: bad CIE id")
        self._check(data[eh["off"] + 8] == 1, "ppc64-eh: bad CIE version")
        self._check_cfi(eh["off"])

    def _check_cfi(self, eh_off: int) -> None:
        """Structurally check the three FDE CFI programs."""
        data = self.data
        extents = [(0, 68), (68, 60), (128, 40)]
        for k, (foff, fsize) in enumerate(extents):
            base = eh_off + 16 + 32 * k
            self._check(
                self._u32(base) == 28, "ppc64-eh: bad FDE length"
            )
            self._check(
                self._u32(base + 4) == 20 + 32 * k,
                "ppc64-eh: bad FDE CIE pointer",
            )
            loc = self._u64(base + 8)
            rng = self._u64(base + 16)
            self._check(
                (loc, rng) == (foff, fsize),
                "ppc64-eh: FDE does not cover function",
            )
            cfi = data[base + 24 : base + 32]
            self._check(
                cfi[0] == 0x0E, "ppc64-eh: CFI must open with def_cfa_offset"
            )
            self._check(cfi[1] == 0x20, "ppc64-eh: CFA offset mismatch")
            self._check(
                bytes(cfi)
                == bytes([0x0E, 0x20, 0x9F, 0x01, 0x05, 0x41, 0x02, 0x00]),
                "ppc64-eh: bad CFI program",
            )


def sym_by_name(elf: Elf64, name: str) -> dict:
    for sym in elf.symbols:
        if sym["name"] == name:
            return sym
    raise AssertionError("missing symbol %s" % name)


class Slice6Regression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.make_output = ensure_built()

    def test_make_check_ppc64_ncg_green(self) -> None:
        self.assertIn("ppc64-ncg: 1093/1093 passed", self.make_output)

    def test_pristine_object_verifies(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full6.o"
            emit_full6_object(obj)
            proc = verify_full6_object(obj)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("verified 5 symbols", proc.stdout)
            self.assertIn("3 relocations", proc.stdout)
            self.assertIn("112 eh_frame bytes", proc.stdout)

    def test_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "a.o"
            second = Path(tmp) / "b.o"
            emit_full6_object(first)
            emit_full6_object(second)
            self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_header_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full6.o"
            emit_full6_object(obj)
            head = obj.read_bytes()[:24]
            self.assertEqual(
                head,
                bytes([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                + bytes(8)
                + bytes([1, 0, 21, 0, 1, 0, 0, 0]),
            )

    def test_six_section_image_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full6.o"
            emit_full6_object(obj)
            raw = bytearray(obj.read_bytes())
            raw[60] = 6
            dst = Path(tmp) / "six.o"
            dst.write_bytes(bytes(raw))
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)


class Slice6Positive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice6-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.obj = Path(tmp) / "full6.o"
        emit_full6_object(cls.obj)
        cls.raw = cls.obj.read_bytes()
        cls.elf = Elf64(cls.raw)

    def test_sections_valid(self) -> None:
        elf = self.elf
        self.assertEqual(elf.sections[2]["type"], 4)  # RELA
        self.assertEqual(elf.sections[4]["type"], 2)  # SYMTAB
        # .text opens with MFLR/frame setup of the VSX kernel.
        self.assertEqual(
            elf.text[:8],
            bytes([0xA6, 0x02, 0x08, 0x7C, 0xE0, 0xFF, 0x21, 0x38]),
        )
        # The TOC pair templates keep zero placeholders in the object.
        self.assertEqual(
            elf.text[92:100],
            bytes(
                [0x00, 0x00, 0xA2, 0x3C, 0x00, 0x00, 0xA2, 0xE8]
            ),
        )
        # The PLT call template is a zero-displacement branch-and-link.
        self.assertEqual(elf.text[148:152], bytes([0x01, 0x00, 0x00, 0x48]))

    def test_relocations_valid(self) -> None:
        relas = self.elf.relocations
        self.assertEqual(len(relas), 3)
        self.assertEqual(
            [(r["off"], r["type"]) for r in relas],
            [
                (92, R_PPC64_TOC16_HA),
                (96, R_PPC64_TOC16_LO_DS),
                (148, R_PPC64_REL24),
            ],
        )

    def test_symbols_valid(self) -> None:
        elf = self.elf
        vsx_arith = sym_by_name(elf, "vsxArith")
        vsx_slot = sym_by_name(elf, "vsxSlot")
        vsx_ext = sym_by_name(elf, "vsxExt")
        self.assertEqual((vsx_arith["value"], vsx_arith["size"]), (0, 68))
        self.assertEqual((vsx_slot["value"], vsx_slot["size"]), (68, 60))
        self.assertEqual((vsx_ext["value"], vsx_ext["size"]), (128, 40))
        for sym in (vsx_arith, vsx_slot, vsx_ext):
            self.assertEqual((sym["bind"], sym["type"], sym["shndx"]), (1, 2, 1))
        # Dual-entry TOC callee carries .localentry 8 (st_other 0x60);
        # single-entry callees carry .localentry 0.
        self.assertEqual(vsx_slot["other"], 0x60)
        self.assertEqual(vsx_arith["other"], 0x00)
        self.assertEqual(vsx_ext["other"], 0x00)
        vecslot = sym_by_name(elf, "vecslot")
        self.assertEqual((vecslot["value"], vecslot["shndx"]), (VECSLOT, 0xFFF1))
        self.assertEqual(vecslot["other"], 0x00)
        helper = sym_by_name(elf, "helper6")
        self.assertEqual(
            (helper["bind"], helper["type"], helper["shndx"], helper["value"]),
            (1, 2, 0, 0),
        )

    def test_eh_frame_valid(self) -> None:
        eh = self.elf.eh
        # FDE 1 covers vsxArith (0, 68) with CIE pointer 20.
        self.assertEqual(eh[16:24], bytes([0x1C, 0, 0, 0, 0x14, 0, 0, 0]))
        self.assertEqual(eh[24:40], struct.pack("<QQ", 0, 68))
        self.assertEqual(
            eh[40:48], bytes([0x0E, 0x20, 0x9F, 0x01, 0x05, 0x41, 0x02, 0x00])
        )
        # FDE 2 covers vsxSlot (68, 60) with CIE pointer 52.
        self.assertEqual(eh[48:56], bytes([0x1C, 0, 0, 0, 0x34, 0, 0, 0]))
        self.assertEqual(eh[56:72], struct.pack("<QQ", 68, 60))
        # FDE 3 covers vsxExt (128, 40) with CIE pointer 84.
        self.assertEqual(eh[80:88], bytes([0x1C, 0, 0, 0, 0x54, 0, 0, 0]))
        self.assertEqual(eh[88:104], struct.pack("<QQ", 128, 40))

    def test_external_tool_agrees(self) -> None:
        tool = None
        for candidate in ("llvm-readobj", "objdump"):
            if shutil.which(candidate) is not None:
                tool = candidate
                break
        if tool is None:
            self.skipTest("neither llvm-readobj nor objdump present")
        if tool == "llvm-readobj":
            proc = subprocess.run(
                [tool, "--sections", "--symbols", "--relocations", str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
        else:
            proc = subprocess.run(
                [tool, "-h", "-t", "-r", str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        out = proc.stdout
        self.assertIn("elf64-powerpcle", out)
        for section in (".text", ".rela.text", ".eh_frame", ".symtab"):
            self.assertIn(section, out)
        # Both named Slice 6 relocation classes print (Apple
        # objdump included, probed during development); the DS-form
        # TOC low part has no name in older binutils and is covered
        # by the independent parser and the Haskell verifier instead.
        self.assertIn("R_PPC64_TOC16_HA", out)
        self.assertIn("R_PPC64_REL24", out)
        self.assertIn("helper6", out)
        self.assertIn("vecslot", out)
        # The dual-entry callee carries the 0x60 local-entry byte.
        self.assertIn("0x60", out)
        for symbol in ("vsxArith", "vsxSlot", "vsxExt"):
            self.assertIn(symbol, out)


class Slice6Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()

    def _mutate(self, tmp: str, fn) -> Path:
        src = Path(tmp) / "base.o"
        emit_full6_object(src)
        raw = bytearray(src.read_bytes())
        fn(raw)
        dst = Path(tmp) / "bad.o"
        dst.write_bytes(bytes(raw))
        return dst

    def test_rejects_truncated(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full6_object(src)
            dst = Path(tmp) / "short.o"
            dst.write_bytes(src.read_bytes()[:60])
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("too short", proc.stderr)

    def test_rejects_bad_magic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate(tmp, lambda raw: raw.__setitem__(0, 0))
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("magic", proc.stderr)

    def test_rejects_bad_shnum(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate(tmp, lambda raw: raw.__setitem__(60, 6))
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)

    def test_rejects_unknown_rela_class(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full6_object(src)
            elf = Elf64(src.read_bytes())
            rela_off = elf.sections[2]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off + 8] = 99

            dst = self._mutate(tmp, patch)
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unknown rela type", proc.stderr)

    def test_rejects_reserved_local_entry(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full6_object(src)
            elf = Elf64(src.read_bytes())
            sym_off = elf.sections[4]["off"]
            # vsxArith is symbol index 3; st_other is byte 5 of the entry.
            other_off = sym_off + 3 * 24 + 5

            def patch(raw: bytearray) -> None:
                raw[other_off] = 0x20

            dst = self._mutate(tmp, patch)
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("reserved local-entry", proc.stderr)

    def test_rejects_cfi_cfa_mismatch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full6_object(src)
            elf = Elf64(src.read_bytes())
            eh_off = elf.sections[3]["off"]
            # FDE 1 CFI program opens at eh+40; the ULEB frame size is
            # the second byte.
            cfa_off = eh_off + 40 + 1

            def patch(raw: bytearray) -> None:
                raw[cfa_off] = 0x10

            dst = self._mutate(tmp, patch)
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("CFA offset does not match", proc.stderr)

    def test_rejects_fde_outside_text(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full6_object(src)
            elf = Elf64(src.read_bytes())
            eh_off = elf.sections[3]["off"]

            def patch(raw: bytearray) -> None:
                raw[eh_off + 32 : eh_off + 40] = b"\xff" * 8

            dst = self._mutate(tmp, patch)
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("outside .text", proc.stderr)

    def test_rejects_bad_cie_id(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full6_object(src)
            elf = Elf64(src.read_bytes())
            eh_off = elf.sections[3]["off"]

            def patch(raw: bytearray) -> None:
                raw[eh_off + 4] = 1

            dst = self._mutate(tmp, patch)
            proc = verify_full6_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad CIE id", proc.stderr)

    def test_python_parser_rejects_corrupt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full6_object(src)
            valid = src.read_bytes()
            Elf64(valid)  # the valid boundary object parses
            with self.assertRaisesRegex(ValueError, "too short"):
                Elf64(valid[:60])
            bad_magic = bytearray(valid)
            bad_magic[0] = 0
            with self.assertRaisesRegex(ValueError, "magic"):
                Elf64(bytes(bad_magic))
            bad_rela = bytearray(valid)
            elf = Elf64(valid)
            bad_rela[elf.sections[2]["off"] + 8] = 99
            with self.assertRaisesRegex(ValueError, "unknown rela type"):
                Elf64(bytes(bad_rela))
            bad_other = bytearray(valid)
            bad_other[elf.sections[4]["off"] + 3 * 24 + 5] = 0xE0
            with self.assertRaisesRegex(ValueError, "reserved local-entry"):
                Elf64(bytes(bad_other))


if __name__ == "__main__":
    unittest.main()
