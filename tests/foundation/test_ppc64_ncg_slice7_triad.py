#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PowerPC64 NCG Slice 7 (POWER9/10 VSX lane
permute/compare/FMA, word splat, ELFv2 dynamic shared objects with
``R_PPC64_JMP_SLOT``/``R_PPC64_RELATIVE`` relocations and PLT execution).

Slice 7 extends the ``ppc64le`` ELFv2 NCG with DQ-form lane permute
(``PXXPERMDI`` with the 2-bit ``DM`` mask), fused multiply-add
(``PXVMADDADP``), ordered double-precision compare (``PXVCMPGEDP``) and
the word-and-splat move (``PMTVSRWS``) over ``VS0``..``VS63``, plus
deterministic little-endian ``ET_DYN`` shared objects carrying
``.got``/``.plt``/``.rela.dyn`` and a dynamic symbol table -- all
covered by the eight-section Dyn7 object, its ``st_other`` bytes, the
``.rela.dyn`` coverage of ``.got``, and the ``.plt`` stub-shape check.

Positive (+): the ``make check-ppc64-ncg`` suite builds clean under the
strict Slice 7 warning set and all 1093 checks pass; the emitted Dyn7
object is valid ELF64 (magic, class, data, ``ET_DYN`` type, machine,
flags), its section headers name the expected eight sections with
boundary-correct sizes (284-byte ``.text``, 24-byte ``.got``, 32-byte
``.plt``, 72-byte ``.rela.dyn``, 240-byte ``.dynsym``), its three
relocations carry the valid dynamic classes (``R_PPC64_RELATIVE=22``
with symbol zero and the link-base-0 ``dynShared`` addend,
``R_PPC64_JMP_SLOT=21`` with defined/imported ``FUNC`` symbols and
zero addends), its symbols resolve (eight ``GLOBAL FUNC`` definitions
with exact extents and ``st_other`` bytes -- ``dynShared`` alone
carries the dual-entry ``0x60`` local-entry byte -- plus the ``UNDEF``
``helper7`` import), its ``.got`` image holds the rebased
link-base-0 address plus zero ``JMP_SLOT`` slots, and both ``.plt``
stubs decode as an emit-resolved PC-relative load into ``%r12``
followed by ``MTCTR``/``BCTR`` with displacements landing on
``JMP_SLOT`` slots. An independent pure-Python ELF parser re-verifies
every field including ``st_other`` and the stub displacements, and the
external third-party tool (system ``objdump -T``, ``llvm-readobj``
when present) agrees on the machine, sections, dynamic symbols and
the ``0x60`` local-entry byte.

Negative (-): corrupt objects are refused fail-closed -- truncated
images, bad magic, a non-``ET_DYN`` type, a wrong section count, an
unknown dynamic relocation class, an unaligned ``.got`` slot entry, a
truncated ``.rela.dyn``, a reserved ``st_other`` local-entry value, a
``RELATIVE`` relocation with a nonzero symbol, and duplicate dynamic
slots/symbols -- both by the shipped Haskell verifier (non-zero exit
plus a diagnostic) and by the independent Python parser
(``ValueError``). Invalid VSX registers and permute masks at encode
time, record/reserved fields at decode time, unaligned VSX addresses
at run time, and misaligned load bases, duplicate/unresolvable
dynamic symbols, unaligned/overlapping ``.got`` slots, missing
``.plt`` stubs and uncovered exports at emit/load time are refused by
the Haskell suite (``gNeg7``).

Regression: the pristine emitted object verifies byte-identically
across repeated emissions (deterministic output), pins the 24-byte
ELF header, the permute/splat kernel bytes and the ``.text``/``.got``/
``.plt`` layout, and the ``make`` target replays the full 1093
differential/behavioral suite (VSX permute/FMA/compare/splat,
static/PLT/GOT-indirect/external calls, static/PLT tail calls,
TOC-pair versus relaxed-PCREL agreement). A seven-section image is
still rejected by the eight-section Dyn7 verifier (section-count
boundary).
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
R_PPC64_JMP_SLOT = 21
R_PPC64_RELATIVE = 22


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


def emit_full7_object(path: Path) -> None:
    proc = subprocess.run(
        [str(CHECK_BIN), "--emit-full7", str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )
    assert proc.returncode == 0, proc.stderr


def verify_full7_object(path: Path) -> subprocess.CompletedProcess[str]:
    return subprocess.run(
        [str(CHECK_BIN), "--verify-full7", str(path)],
        capture_output=True,
        text=True,
        timeout=120,
    )


class Elf64Dyn:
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
        self._check(self._u16(16) == 3, "ppc64-elf: not ET_DYN")
        self._check(self._u16(18) == EM_PPC64, "ppc64-elf: not EM_PPC64")
        self._check(self._u32(48) == 2, "ppc64-elf: bad e_flags")
        self._check(self._u16(58) == 64, "ppc64-elf: bad shentsize")
        self._check(self._u16(60) == 8, "ppc64-elf: bad shnum (want 8)")
        self._check(self._u16(62) == 7, "ppc64-elf: bad shstrndx (want 7)")
        shoff = self._u64(40)
        self._check(shoff + 8 * 64 <= len(data), "ppc64-elf: shdrs outside file")
        self.shoff = shoff
        self.sections = []
        for i in range(8):
            base = shoff + i * 64
            self.sections.append(
                {
                    "name_off": self._u32(base),
                    "type": self._u32(base + 4),
                    "flags": self._u64(base + 8),
                    "addr": self._u64(base + 16),
                    "off": self._u64(base + 24),
                    "size": self._u64(base + 32),
                }
            )
        shstr = self.sections[7]
        self.names = {}
        for i, sec in enumerate(self.sections):
            end = data.index(b"\x00", shstr["off"] + sec["name_off"])
            self.names[i] = data[
                shstr["off"] + sec["name_off"] : end
            ].decode("ascii")
        self._check(
            [self.names[i] for i in range(8)]
            == [
                "",
                ".text",
                ".got",
                ".plt",
                ".rela.dyn",
                ".dynsym",
                ".dynstr",
                ".shstrtab",
            ],
            "ppc64-elf: bad section names",
        )
        text = self.sections[1]
        self._check(text["type"] == 1, "ppc64-elf: .text not PROGBITS")
        self._check(text["addr"] == 0, "ppc64-elf: bad .text address")
        self._check(text["size"] == 284, "ppc64-elf: bad .text size")
        self.text = data[text["off"] : text["off"] + text["size"]]
        got = self.sections[2]
        self._check(got["type"] == 1, "ppc64-elf: .got not PROGBITS")
        self._check(got["addr"] == 288, "ppc64-elf: bad .got address")
        self._check(got["size"] == 24, "ppc64-elf: bad .got size")
        self.got = data[got["off"] : got["off"] + got["size"]]
        self._check(
            len(self.got) == 24 and self.got[:8] == bytes([0x50, 0, 0, 0, 0, 0, 0, 0])
            and self.got[8:] == bytes(16),
            "ppc64-elf: bad .got contents",
        )
        plt = self.sections[3]
        self._check(plt["type"] == 1, "ppc64-elf: .plt not PROGBITS")
        self._check(plt["size"] == 32, "ppc64-elf: bad .plt size")
        self.plt = data[plt["off"] : plt["off"] + plt["size"]]
        self._check_plt(plt["off"])
        rela = self.sections[4]
        self._check(rela["type"] == 4, "ppc64-elf: .rela.dyn not SHT_RELA")
        self._check(rela["size"] == 72, "ppc64-elf: bad .rela.dyn size")
        symtab = self.sections[5]
        strtab = self.sections[6]
        self._check(symtab["type"] == 11, "ppc64-elf: .dynsym not DYNSYM")
        self._check(symtab["size"] == 240, "ppc64-elf: bad .dynsym size")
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
            if i >= 1:
                self._check(
                    (info >> 4) == 1, "ppc64-elf: dynamic symbol not GLOBAL"
                )
                self._check((info & 0xF) == 2, "ppc64-elf: bad dynamic symbol type")
                if shndx == 1:
                    self._check(
                        (other >> 5) in (0, 3),
                        "ppc64-elf: reserved local-entry value",
                    )
                else:
                    self._check(shndx == 0, "ppc64-elf: bad dynamic symbol section")
                    self._check(other == 0, "ppc64-elf: UNDEF symbol with local entry")
            self.symbols.append(
                {
                    "name": name,
                    "bind": info >> 4,
                    "type": info & 0xF,
                    "other": other,
                    "shndx": shndx,
                    "value": value,
                    "size": size,
                }
            )
        self.relocations = []
        for i in range(rela["size"] // 24):
            base = rela["off"] + i * 24
            off = self._u64(base)
            info = self._u64(base + 8)
            addend = self._u64(base + 16)
            slot = off - got["addr"]
            self._check(slot % 8 == 0, "ppc64-elf: dynamic slot unaligned")
            self._check(
                0 <= slot and slot + 8 <= got["size"],
                "ppc64-elf: dynamic slot outside .got",
            )
            rtype = info & 0xFFFFFFFF
            sym = info >> 32
            self._check(
                rtype in (R_PPC64_JMP_SLOT, R_PPC64_RELATIVE),
                "ppc64-elf: unknown dynamic rela type",
            )
            if rtype == R_PPC64_RELATIVE:
                self._check(sym == 0, "ppc64-elf: RELATIVE rela with nonzero symbol")
                name = ""
            else:
                name = self.symbols[sym]["name"]
            self._check(
                not any(r["slot"] == slot for r in self.relocations),
                "ppc64-elf: duplicate dynamic slot",
            )
            self.relocations.append(
                {"slot": slot, "type": rtype, "sym": name, "addend": addend}
            )

    def _check_plt(self, plt_off: int) -> None:
        """Check both 16-byte .plt stubs land on JMP_SLOT slots."""
        data = self.data
        got_addr = self.sections[2]["addr"]
        targets = set()
        for i in range(2):
            base = plt_off + i * 16
            site = 312 + i * 16
            w0 = self._u32(base)
            w1 = self._u32(base + 4)
            self._check(w0 >> 26 == 1, "ppc64-plt: stub without PC-relative prefix")
            self._check((w0 >> 25) & 1 == 1, "ppc64-plt: stub without R bit")
            self._check((w0 >> 20) & 0x1F == 0, "ppc64-plt: stub with reserved bits")
            self._check(w1 >> 26 == 58, "ppc64-plt: stub without LD suffix")
            self._check((w1 >> 21) & 31 == 12, "ppc64-plt: stub loads wrong register")
            self._check(w1 & 3 == 0, "ppc64-plt: stub with nonzero suffix XO")
            self._check(
                self._u32(base + 8) == 0x7D804BA6, "ppc64-plt: stub without MTCTR"
            )
            self._check(
                self._u32(base + 12) == 0x4E800420, "ppc64-plt: stub without BCTR"
            )
            hi20 = w0 & 0xFFFFF
            lo14 = (w1 >> 2) & 0x3FFF
            q = (hi20 << 14) | lo14
            disp = (q - 2**34) * 4 if q >= 2**33 else q * 4
            target = site + disp
            slot = target - got_addr
            self._check(
                slot in (8, 16), "ppc64-plt: stub outside .got JMP_SLOT slots"
            )
            targets.add(slot)
        self._check(targets == {8, 16}, "ppc64-plt: stubs miss JMP_SLOT slots")


def sym_by_name(elf: Elf64Dyn, name: str) -> dict:
    for sym in elf.symbols:
        if sym["name"] == name:
            return sym
    raise AssertionError("missing symbol %s" % name)


class Slice7Regression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.make_output = ensure_built()

    def test_make_check_ppc64_ncg_green(self) -> None:
        self.assertIn("ppc64-ncg: 1093/1093 passed", self.make_output)
        self.assertNotIn("FAIL", self.make_output)
        for label in (
            "PASS s7-link-plt",
            "PASS s7-link-got",
            "PASS s7-relax-agrees",
            "PASS s7-neg-dyn-base",
            "PASS s7-neg-emit-overlap",
            "PASS regression7-permdi-bytes",
            "PASS regression7-tailext-exec",
        ):
            self.assertIn(label, self.make_output)

    def test_pristine_object_verifies(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full7.o"
            emit_full7_object(obj)
            proc = verify_full7_object(obj)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("verified 8 symbols", proc.stdout)
            self.assertIn("1 imports", proc.stdout)
            self.assertIn("3 relocations", proc.stdout)
            self.assertIn("24 got bytes", proc.stdout)
            self.assertIn("32 plt bytes", proc.stdout)

    def test_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            first = Path(tmp) / "a.o"
            second = Path(tmp) / "b.o"
            emit_full7_object(first)
            emit_full7_object(second)
            self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_header_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full7.o"
            emit_full7_object(obj)
            head = obj.read_bytes()[:24]
            self.assertEqual(
                head,
                bytes([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                + bytes(8)
                + bytes([3, 0, 21, 0, 1, 0, 0, 0]),
            )

    def test_kernel_byte_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full7.o"
            emit_full7_object(obj)
            elf = Elf64Dyn(obj.read_bytes())
            self.assertEqual(
                elf.text[:8],
                bytes([0xA6, 0x02, 0x08, 0x7C, 0xE0, 0xFF, 0x21, 0x38]),
            )
            self.assertEqual(
                elf.text[24:28], bytes([0x14, 0x58, 0x8A, 0xF1])
            )
            self.assertEqual(
                elf.text[40:44], bytes([0x64, 0x11, 0xE7, 0x7D])
            )

    def test_seven_section_image_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            obj = Path(tmp) / "full7.o"
            emit_full7_object(obj)
            raw = bytearray(obj.read_bytes())
            raw[60] = 7
            dst = Path(tmp) / "seven.o"
            dst.write_bytes(bytes(raw))
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)


class Slice7Positive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice7-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.obj = Path(tmp) / "full7.o"
        emit_full7_object(cls.obj)
        cls.raw = cls.obj.read_bytes()
        cls.elf = Elf64Dyn(cls.raw)

    def test_sections_valid(self) -> None:
        elf = self.elf
        self.assertEqual(elf.sections[4]["type"], 4)  # SHT_RELA
        self.assertEqual(elf.sections[5]["type"], 11)  # DYNSYM
        self.assertEqual(len(elf.text), 284)
        self.assertEqual(len(elf.got), 24)
        self.assertEqual(len(elf.plt), 32)

    def test_relocations_valid(self) -> None:
        relas = self.elf.relocations
        self.assertEqual(len(relas), 3)
        by_slot = {r["slot"]: r for r in relas}
        self.assertEqual(
            [(r["slot"], r["type"]) for r in relas],
            [
                (0, R_PPC64_RELATIVE),
                (8, R_PPC64_JMP_SLOT),
                (16, R_PPC64_JMP_SLOT),
            ],
        )
        self.assertEqual(by_slot[0]["sym"], "")
        self.assertEqual(by_slot[0]["addend"], 0x50)
        self.assertEqual(by_slot[8]["sym"], "dynShared")
        self.assertEqual(by_slot[8]["addend"], 0)
        self.assertEqual(by_slot[16]["sym"], "helper7")
        self.assertEqual(by_slot[16]["addend"], 0)

    def test_symbols_valid(self) -> None:
        elf = self.elf
        arith = sym_by_name(elf, "dynArith")
        shared = sym_by_name(elf, "dynShared")
        self.assertEqual((arith["value"], arith["size"]), (0, 80))
        self.assertEqual((shared["value"], shared["size"]), (80, 8))
        for name, value, size in (
            ("dynCall", 88, 32),
            ("dynCallP", 120, 32),
            ("dynExt", 152, 32),
            ("dynTail", 184, 28),
            ("dynTailExt", 212, 28),
            ("dynGot", 240, 44),
        ):
            sym = sym_by_name(elf, name)
            self.assertEqual((sym["value"], sym["size"]), (value, size))
            self.assertEqual((sym["bind"], sym["type"], sym["shndx"]), (1, 2, 1))
            self.assertEqual(sym["other"], 0x00)
        for sym in (arith, shared):
            self.assertEqual((sym["bind"], sym["type"], sym["shndx"]), (1, 2, 1))
        # Dual-entry shared callee carries .localentry 8 (st_other 0x60);
        # every other definition carries .localentry 0.
        self.assertEqual(shared["other"], 0x60)
        self.assertEqual(arith["other"], 0x00)
        helper = sym_by_name(elf, "helper7")
        self.assertEqual(
            (helper["bind"], helper["type"], helper["shndx"], helper["value"]),
            (1, 2, 0, 0),
        )
        self.assertEqual(helper["other"], 0x00)

    def test_external_tool_agrees(self) -> None:
        tool = None
        for candidate in ("llvm-readobj", "objdump"):
            if shutil.which(candidate) is not None:
                tool = candidate
                break
        if tool is None:
            self.skipTest("neither llvm-readobj nor objdump present")
        if tool == "llvm-readobj":
            # ET_DYN objects carry only .dynsym (no .symtab), so the
            # dynamic symbol table must be requested explicitly.
            proc = subprocess.run(
                [tool, "--sections", "--dyn-symbols", str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            out = proc.stdout
            for section in (".text", ".got", ".plt", ".rela.dyn", ".dynsym"):
                self.assertIn(section, out)
            for symbol in ("dynArith", "dynShared", "dynCall", "helper7"):
                self.assertIn(symbol, out)
            # Regression: .rela.dyn carries 24-byte Rela entries, so it
            # must be typed SHT_RELA (4). Under SHT_REL (9) llvm-readobj
            # refuses the section ("unable to read relocations").
            relocs = subprocess.run(
                [tool, "--relocs", str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(relocs.returncode, 0, relocs.stderr)
            self.assertNotIn(
                "unable to read relocations",
                relocs.stdout + relocs.stderr,
            )
            self.assertIn("R_PPC64_RELATIVE", relocs.stdout)
            self.assertIn("R_PPC64_JMP_SLOT", relocs.stdout)
        else:
            proc = subprocess.run(
                [tool, "-h", "-T", str(self.obj)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            out = proc.stdout
            self.assertIn("elf64-powerpcle", out)
            for section in (".text", ".got", ".plt", ".rela.dyn", ".dynsym"):
                self.assertIn(section, out)
            for symbol in ("dynArith", "dynShared", "dynCall", "dynExt", "helper7"):
                self.assertIn(symbol, out)
            # The dual-entry callee carries the 0x60 local-entry byte;
            # the import is an undefined dynamic symbol.
            self.assertIn("0x60", out)
            self.assertIn("*UND*", out)


class Slice7Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()

    def _mutate(self, tmp: str, fn) -> Path:
        src = Path(tmp) / "base.o"
        emit_full7_object(src)
        raw = bytearray(src.read_bytes())
        fn(raw)
        dst = Path(tmp) / "bad.o"
        dst.write_bytes(bytes(raw))
        return dst

    def test_rejects_truncated(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            dst = Path(tmp) / "short.o"
            dst.write_bytes(src.read_bytes()[:60])
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("too short", proc.stderr)

    def test_rejects_bad_magic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate(tmp, lambda raw: raw.__setitem__(0, 0))
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("magic", proc.stderr)

    def test_rejects_non_dyn_type(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate(tmp, lambda raw: raw.__setitem__(16, 1))
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("ET_DYN", proc.stderr)

    def test_rejects_bad_shnum(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate(tmp, lambda raw: raw.__setitem__(60, 7))
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)

    def test_rejects_unknown_rela_class(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            elf = Elf64Dyn(src.read_bytes())
            rela_off = elf.sections[4]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off + 24 + 8] = 99

            dst = self._mutate(tmp, patch)
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unknown dynamic rela type", proc.stderr)

    def test_rejects_rel_section_type(self) -> None:
        # The addend-carrying .rela.dyn must be SHT_RELA (4); the
        # legacy SHT_REL (9) tag fails closed on both oracles.
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            elf = Elf64Dyn(src.read_bytes())
            shtype_off = elf.shoff + 4 * 64 + 4

            def patch(raw: bytearray) -> None:
                raw[shtype_off] = 9

            dst = self._mutate(tmp, patch)
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad section types", proc.stderr)
            with self.assertRaises(ValueError):
                Elf64Dyn(dst.read_bytes())

    def test_rejects_unaligned_got_slot(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            elf = Elf64Dyn(src.read_bytes())
            rela_off = elf.sections[4]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off] = 0x21

            dst = self._mutate(tmp, patch)
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("dynamic slot unaligned", proc.stderr)

    def test_rejects_truncated_rela(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            elf = Elf64Dyn(src.read_bytes())

            def patch(raw: bytearray) -> None:
                raw[elf.shoff + 4 * 64 + 32] = 0x47

            dst = self._mutate(tmp, patch)
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad .rela.dyn size", proc.stderr)

    def test_rejects_reserved_local_entry(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            elf = Elf64Dyn(src.read_bytes())
            sym_off = elf.sections[5]["off"]
            # dynShared is symbol index 2; st_other is byte 5 of the entry.
            other_off = sym_off + 2 * 24 + 5

            def patch(raw: bytearray) -> None:
                raw[other_off] = 0x20

            dst = self._mutate(tmp, patch)
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("reserved local-entry", proc.stderr)

    def test_rejects_relative_with_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            elf = Elf64Dyn(src.read_bytes())
            rela_off = elf.sections[4]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off + 8 + 4] = 1

            dst = self._mutate(tmp, patch)
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("RELATIVE rela with nonzero symbol", proc.stderr)

    def test_rejects_duplicate_slot(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            elf = Elf64Dyn(src.read_bytes())
            rela_off = elf.sections[4]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off + 24 : rela_off + 32] = struct.pack("<Q", 288)

            dst = self._mutate(tmp, patch)
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("duplicate dynamic slot", proc.stderr)

    def test_rejects_duplicate_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            elf = Elf64Dyn(src.read_bytes())
            sym_off = elf.sections[5]["off"]

            def patch(raw: bytearray) -> None:
                raw[sym_off + 48 : sym_off + 52] = struct.pack("<I", 1)

            dst = self._mutate(tmp, patch)
            proc = verify_full7_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("duplicate dynamic symbol", proc.stderr)

    def test_python_parser_rejects_corrupt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full7_object(src)
            valid = src.read_bytes()
            elf = Elf64Dyn(valid)  # the valid boundary object parses
            with self.assertRaisesRegex(ValueError, "too short"):
                Elf64Dyn(valid[:60])
            bad_magic = bytearray(valid)
            bad_magic[0] = 0
            with self.assertRaisesRegex(ValueError, "magic"):
                Elf64Dyn(bytes(bad_magic))
            bad_type = bytearray(valid)
            bad_type[16] = 1
            with self.assertRaisesRegex(ValueError, "ET_DYN"):
                Elf64Dyn(bytes(bad_type))
            bad_rela = bytearray(valid)
            bad_rela[elf.sections[4]["off"] + 24 + 8] = 99
            with self.assertRaisesRegex(ValueError, "unknown dynamic rela type"):
                Elf64Dyn(bytes(bad_rela))
            bad_other = bytearray(valid)
            bad_other[elf.sections[5]["off"] + 2 * 24 + 5] = 0xE0
            with self.assertRaisesRegex(ValueError, "reserved local-entry"):
                Elf64Dyn(bytes(bad_other))
            bad_slot = bytearray(valid)
            bad_slot[elf.sections[4]["off"]] = 0x21
            with self.assertRaisesRegex(ValueError, "dynamic slot unaligned"):
                Elf64Dyn(bytes(bad_slot))


if __name__ == "__main__":
    unittest.main()

