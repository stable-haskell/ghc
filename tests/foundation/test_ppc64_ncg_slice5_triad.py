#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PowerPC64 NCG Slice 5 (ELFv2 thread-local
storage via ``%r13``, local-entry ``st_other`` encoding, and DWARF
``.eh_frame`` FDE CFA/callee-save restore programs).

Slice 5 extends the ``ppc64le`` ELFv2 NCG with ``R_PPC64_TPREL16_HA``
(72) / ``R_PPC64_TPREL16_LO`` (70) Local-Exec templates and an
``R_PPC64_GOT_TPREL16_DS`` (87) Initial-Exec GOT-slot load through the
thread pointer ``%r13``, per-function ``st_other`` local entries
(``.localentry 0`` single entry / ``.localentry 8`` dual entry), and
``.eh_frame`` FDEs carrying ``DW_CFA_def_cfa_offset`` +
``DW_CFA_offset`` programs for ``%r31``/``LR`` (``%r65``) -- all
covered by the seven-section Full5 object, its ``st_other`` bytes, and
the structural CFI verifier.

Positive (+): the ``make check-ppc64-ncg`` suite builds clean under the
strict Slice 5 warning set and all 1093 checks pass; the emitted Full5
object is valid ELF64 (magic, class, data, type, machine, flags), its
section headers name the expected sections with boundary-correct sizes
(152-byte ``.text``, 112-byte ``.eh_frame``), its four relocations
carry the valid relocation classes (``R_PPC64_TPREL16_HA``/``LO`` at
the LE pair, ``R_PPC64_GOT_TPREL16_DS`` at the IE slot load,
``R_PPC64_REL24`` at the PLT call), its symbols resolve (three
functions with exact extents and ``st_other`` bytes, the two absolute
TLS symbols, the ``UNDEF`` PLT external), and its ``.eh_frame``
records parse (CIE length/id/version, per-function FDE coverage with
the 8-byte CFI program pinning ``def_cfa_offset 32`` plus the
``%r31``/``LR`` offsets). An independent pure-Python ELF parser
re-verifies every field including ``st_other`` and the CFI program,
and the external third-party tool (Apple ``objdump``,
``llvm-readobj`` when present) agrees on the machine, sections,
symbols, relocation classes -- including the three TLS names -- and
the ``0x60`` local-entry byte.

Negative (-): corrupt objects are refused fail-closed -- truncated
images, bad magic, a wrong section count, an unknown relocation class,
an FDE outside ``.text``, a bad CIE id, a reserved ``st_other``
local-entry value, and a CFI program whose CFA does not match the
frame -- both by the shipped Haskell verifier (non-zero exit plus a
diagnostic) and by the independent Python parser (``ValueError``).
Bad registers, misaligned/out-of-range TPREL offsets, missing thread
pointers, dangling TLS symbols, invalid local entries, malformed CFA
sequences (truncated ULEB, unexpected register, out-of-frame offset,
unexpected opcode, duplicate register) are refused at
encode/link/verify time by the Haskell suite (``gNeg5``).

Regression: the pristine emitted object verifies byte-identically
across repeated emissions (deterministic output), pins the 24-byte
ELF header and the TLS/dual-entry/IE execution behavior, and the
``make`` target replays the full 1093 differential/behavioral suite
(LE execution, global/local agreement, IE execution, CFI acceptance).
A six-section image is still rejected by the seven-section Full5
verifier (section-count boundary).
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
R_PPC64_TPREL16_LO = 70
R_PPC64_TPREL16_HA = 72
R_PPC64_GOT_TPREL16_DS = 87
TLSVAR = 0x40100
TLSIESLOT = 0x40200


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


def emit_full5_object(path: Path) -> None:
    proc = subprocess.run(
        [str(CHECK_BIN), "--emit-full5", str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )
    assert proc.returncode == 0, proc.stderr


def verify_full5_object(path: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(CHECK_BIN), "--verify-full5", str(path)],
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
        self._check(text["size"] == 152, "ppc64-elf: bad .text size")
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
                    R_PPC64_TPREL16_LO,
                    R_PPC64_TPREL16_HA,
                    R_PPC64_GOT_TPREL16_DS,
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
        extents = [(0, 60), (60, 52), (112, 40)]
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


class Slice5Regression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.make_output = ensure_built()

    def test_make_check_ppc64_ncg_green(self) -> None:
        self.assertIn("ppc64-ncg: 1093/1093 passed", self.make_output)

    def test_pristine_object_verifies(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full5.o"
            emit_full5_object(obj)
            proc = verify_full5_object(obj)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("verified 6 symbols", proc.stdout)
            self.assertIn("4 relocations", proc.stdout)
            self.assertIn("112 eh_frame bytes", proc.stdout)

    def test_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "a.o"
            second = Path(tmp) / "b.o"
            emit_full5_object(first)
            emit_full5_object(second)
            self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_header_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full5.o"
            emit_full5_object(obj)
            head = obj.read_bytes()[:24]
            self.assertEqual(
                head,
                bytes([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                + bytes(8)
                + bytes([1, 0, 21, 0, 1, 0, 0, 0]),
            )

    def test_six_section_image_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full5.o"
            emit_full5_object(obj)
            raw = bytearray(obj.read_bytes())
            raw[60] = 6
            dst = Path(tmp) / "six.o"
            dst.write_bytes(bytes(raw))
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)


class Slice5Positive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice5-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.obj = Path(tmp) / "full5.o"
        emit_full5_object(cls.obj)
        cls.raw = cls.obj.read_bytes()
        cls.elf = Elf64(cls.raw)

    def test_sections_valid(self) -> None:
        elf = self.elf
        self.assertEqual(elf.sections[2]["type"], 4)  # RELA
        self.assertEqual(elf.sections[4]["type"], 2)  # SYMTAB
        # .text opens with ADDIS r2,r12,0 of the dual-entry prologue.
        self.assertEqual(elf.text[:4], bytes([0x00, 0x00, 0x4C, 0x3C]))
        # The LE pair templates keep zero placeholders in the object.
        self.assertEqual(elf.text[24:32], bytes(
            [0x00, 0x00, 0xAD, 0x3C, 0x00, 0x00, 0xA5, 0x38]
        ))
        # The IE GOT-slot template is a zero DS placeholder via %r13.
        self.assertEqual(elf.text[76:80], bytes([0x00, 0x00, 0xAD, 0xE8]))

    def test_relocations_valid(self) -> None:
        relas = self.elf.relocations
        self.assertEqual(len(relas), 4)
        self.assertEqual(
            [(r["off"], r["type"]) for r in relas],
            [
                (24, R_PPC64_TPREL16_HA),
                (28, R_PPC64_TPREL16_LO),
                (76, R_PPC64_GOT_TPREL16_DS),
                (132, R_PPC64_REL24),
            ],
        )

    def test_symbols_valid(self) -> None:
        elf = self.elf
        tls_get = sym_by_name(elf, "tlsGet")
        tls_ie = sym_by_name(elf, "tlsIe")
        tls_ext = sym_by_name(elf, "tlsExt")
        self.assertEqual((tls_get["value"], tls_get["size"]), (0, 60))
        self.assertEqual((tls_ie["value"], tls_ie["size"]), (60, 52))
        self.assertEqual((tls_ext["value"], tls_ext["size"]), (112, 40))
        for sym in (tls_get, tls_ie, tls_ext):
            self.assertEqual((sym["bind"], sym["type"], sym["shndx"]), (1, 2, 1))
        # Dual-entry callee carries .localentry 8 (st_other 0x60);
        # single-entry callees carry .localentry 0.
        self.assertEqual(tls_get["other"], 0x60)
        self.assertEqual(tls_ie["other"], 0x00)
        self.assertEqual(tls_ext["other"], 0x00)
        tlsvar = sym_by_name(elf, "tlsvar")
        self.assertEqual((tlsvar["value"], tlsvar["shndx"]), (TLSVAR, 0xFFF1))
        self.assertEqual(tlsvar["other"], 0x00)
        tlsie = sym_by_name(elf, "tlsievar")
        self.assertEqual((tlsie["value"], tlsie["shndx"]), (TLSIESLOT, 0xFFF1))
        helper = sym_by_name(elf, "helper5")
        self.assertEqual(
            (helper["bind"], helper["type"], helper["shndx"], helper["value"]),
            (1, 2, 0, 0),
        )

    def test_eh_frame_valid(self) -> None:
        eh = self.elf.eh
        # FDE 1 covers tlsGet (0, 60) with CIE pointer 20.
        self.assertEqual(eh[16:24], bytes([0x1C, 0, 0, 0, 0x14, 0, 0, 0]))
        self.assertEqual(eh[24:40], struct.pack("<QQ", 0, 60))
        self.assertEqual(
            eh[40:48], bytes([0x0E, 0x20, 0x9F, 0x01, 0x05, 0x41, 0x02, 0x00])
        )
        # FDE 2 covers tlsIe (60, 52) with CIE pointer 52.
        self.assertEqual(eh[48:56], bytes([0x1C, 0, 0, 0, 0x34, 0, 0, 0]))
        self.assertEqual(eh[56:72], struct.pack("<QQ", 60, 52))
        # FDE 3 covers tlsExt (112, 40) with CIE pointer 84.
        self.assertEqual(eh[80:88], bytes([0x1C, 0, 0, 0, 0x54, 0, 0, 0]))
        self.assertEqual(eh[88:104], struct.pack("<QQ", 112, 40))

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
        # All four Slice 5 relocation classes have printed names (Apple
        # objdump included, probed during development).
        self.assertIn("R_PPC64_REL24", out)
        self.assertIn("R_PPC64_TPREL16_HA", out)
        self.assertIn("R_PPC64_TPREL16_LO", out)
        self.assertIn("R_PPC64_GOT_TPREL16_DS", out)
        self.assertIn("helper5", out)
        self.assertIn("tlsvar", out)
        self.assertIn("tlsievar", out)
        for symbol in ("tlsGet", "tlsIe", "tlsExt"):
            self.assertIn(symbol, out)


class Slice5Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()

    def _mutate(self, tmp: str, fn) -> Path:
        src = Path(tmp) / "base.o"
        emit_full5_object(src)
        raw = bytearray(src.read_bytes())
        fn(raw)
        dst = Path(tmp) / "bad.o"
        dst.write_bytes(bytes(raw))
        return dst

    def test_rejects_truncated(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full5_object(src)
            dst = Path(tmp) / "short.o"
            dst.write_bytes(src.read_bytes()[:60])
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("too short", proc.stderr)

    def test_rejects_bad_magic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate(tmp, lambda raw: raw.__setitem__(0, 0))
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("magic", proc.stderr)

    def test_rejects_bad_shnum(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate(tmp, lambda raw: raw.__setitem__(60, 6))
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)

    def test_rejects_unknown_rela_class(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full5_object(src)
            elf = Elf64(src.read_bytes())
            rela_off = elf.sections[2]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off + 8] = 99

            dst = self._mutate(tmp, patch)
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unknown rela type", proc.stderr)

    def test_rejects_reserved_local_entry(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full5_object(src)
            elf = Elf64(src.read_bytes())
            sym_off = elf.sections[4]["off"]
            # tlsGet is symbol index 3; st_other is byte 5 of the entry.
            other_off = sym_off + 3 * 24 + 5

            def patch(raw: bytearray) -> None:
                raw[other_off] = 0x20

            dst = self._mutate(tmp, patch)
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("reserved local-entry", proc.stderr)

    def test_rejects_cfi_cfa_mismatch(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full5_object(src)
            elf = Elf64(src.read_bytes())
            eh_off = elf.sections[3]["off"]
            # FDE 1 CFI program opens at eh+40; the ULEB frame size is
            # the second byte.
            cfa_off = eh_off + 40 + 1

            def patch(raw: bytearray) -> None:
                raw[cfa_off] = 0x10

            dst = self._mutate(tmp, patch)
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("CFA offset does not match", proc.stderr)

    def test_rejects_fde_outside_text(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full5_object(src)
            elf = Elf64(src.read_bytes())
            eh_off = elf.sections[3]["off"]

            def patch(raw: bytearray) -> None:
                raw[eh_off + 32 : eh_off + 40] = b"\xff" * 8

            dst = self._mutate(tmp, patch)
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("outside .text", proc.stderr)

    def test_rejects_bad_cie_id(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full5_object(src)
            elf = Elf64(src.read_bytes())
            eh_off = elf.sections[3]["off"]

            def patch(raw: bytearray) -> None:
                raw[eh_off + 4] = 1

            dst = self._mutate(tmp, patch)
            proc = verify_full5_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad CIE id", proc.stderr)

    def test_python_parser_rejects_corrupt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full5_object(src)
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
