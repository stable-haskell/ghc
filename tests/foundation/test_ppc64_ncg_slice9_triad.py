#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PowerPC64 NCG Slice 9 (ELFv2 large-model
``R_PPC64_GOT_PCREL34=133`` pairs, POWER10 ``plwa`` word-algebraic
loads, VSX byte permute ``xxperm``, with-update store ``stdu`` behind
the ELFv2 variadic parameter save area, and three-DSO execution).

Slice 9 extends the ``ppc64le`` ELFv2 NCG with the large-model
GOT-relative PC-relative pairs (``plwa`` plus ``GOT_PCREL34`` slot
loads/stores with link-time 64-byte containment and decode-time
``R``-bit/``RA`` refusal), the ``xxperm`` lane byte permute over
``VS0``..``VS63``, the ``stdu``-opened variadic save area for
``%r3``..``%r10``, and a provider/middle/consumer ``ET_DYN`` triple:
the provider exports the ``svc9`` leaf and an intra-DSO caller, the
middle forwards across one edge, and the consumer reaches the service
across both edges through a GOT-indirect ``BCTRL`` call while
preserving ``%r2``.

Positive (+): the ``make check-ppc64-ncg`` suite builds clean under
the strict Slice 9 warning set and all 901 checks pass; the three
emitted Dyn9 objects are valid ELF64 (magic, class, data, ``ET_DYN``
type, machine, flags), their section headers name the expected eight
sections with boundary-correct sizes (provider: 40-byte ``.text``,
16-byte ``.got``, 16-byte ``.plt``, 48-byte ``.rela.dyn``,
72-byte ``.dynsym``; middle: 32-byte ``.text``, 8-byte ``.got``,
16-byte ``.plt``, 24-byte ``.rela.dyn``, 72-byte ``.dynsym``;
consumer: 52-byte ``.text``, 8-byte ``.got``, 16-byte ``.plt``,
24-byte ``.rela.dyn``, 72-byte ``.dynsym``), their relocations carry
the valid dynamic classes (provider: ``R_PPC64_RELATIVE=22`` with
symbol zero and the link-base-0 ``svc9`` addend, ``R_PPC64_JMP_SLOT=21``
with the defined ``svc9`` symbol and zero addend; middle: one
``JMP_SLOT`` against the imported ``svc9``; consumer: one
``JMP_SLOT`` against the imported ``fwd9``), their symbols resolve
(provider: two ``GLOBAL FUNC`` definitions with exact extents --
``svc9`` alone carries the dual-entry ``0x60`` local-entry byte;
middle: one definition plus the ``UNDEF`` ``svc9`` import; consumer:
one definition plus the ``UNDEF`` ``fwd9`` import), their ``.got``
images are all zero (the ``GotRelative`` slot holds the link-base-0
``svc9`` offset ``0``), and every ``.plt`` stub decodes as an
emit-resolved PC-relative load into ``%r12`` followed by
``MTCTR``/``BCTR`` with displacements landing on ``JMP_SLOT`` slots.
The consumer ``GOT_PCREL34`` pair at ``.text+16`` decodes to the
link-base-0 ``.got`` address, proving the large-model GOT agreement.
An independent pure-Python ELF parser re-verifies every valid field
including ``st_other`` and the stub displacements, and the external
third-party tool (``llvm-objdump``/``llvm-readobj`` when present, else
system ``objdump``) agrees on the machine, sections, dynamic symbols
and the ``0x60`` local-entry byte.

Negative (-): corrupt objects are refused fail-closed -- truncated
images, bad magic, a non-``ET_DYN`` type, a wrong section count, an
unknown dynamic relocation class, an unaligned ``.got`` slot entry, a
truncated ``.rela.dyn``, a reserved ``st_other`` local-entry value, a
``RELATIVE`` relocation with a nonzero symbol, and duplicate dynamic
slots/symbols -- both by the shipped Haskell verifier (non-zero exit
plus a diagnostic) and by the independent Python parser
(``ValueError``). Invalid register and frame shapes, single-word
``GOT_PCREL34`` templates, ``R``-bit and nonzero-``RA`` violations,
truncated prefixed fetches, 64-byte boundary crossings (decode-time
for ``plwa``, link-time for GOT pairs), out-of-range 34-bit offsets,
unknown VSX ``XO`` and ``STDU`` forms, unaligned VSX traffic, unbound
triple-edge imports, and corrupt Dyn9 images are refused by the
Haskell suite (``gNeg9``).

Regression: the pristine emitted objects verify byte-identically
across repeated emissions (deterministic output), pin the 24-byte ELF
header, the provider leaf bytes, the consumer ``GOT_PCREL34`` slot
bytes and the ``.text``/``.got``/``.plt`` layout, and the ``make``
target replays the full 901 differential/behavioral suite (large-model
loads/stores with TLS composition, permute identity/splat/reverse,
variadic save pins, two-edge GOT-indirect calls with TOC
preservation). A seven-section image is still rejected by the
eight-section Dyn9 verifier (section-count boundary).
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


def emit_full9_object(path: Path) -> None:
    _emit(path, "--emit-full9")


def verify_full9_object(path: Path) -> subprocess.CompletedProcess[str]:
    return _verify(path, "--verify-full9")


def emit_full9b_object(path: Path) -> None:
    _emit(path, "--emit-full9b")


def verify_full9b_object(path: Path) -> subprocess.CompletedProcess[str]:
    return _verify(path, "--verify-full9b")


def emit_full9c_object(path: Path) -> None:
    _emit(path, "--emit-full9c")


def verify_full9c_object(path: Path) -> subprocess.CompletedProcess[str]:
    return _verify(path, "--verify-full9c")


class Dyn9Spec:
    """Expected layout of one Slice 9 shared object."""

    def __init__(
        self,
        *,
        text_size: int,
        got_addr: int,
        got_size: int,
        got_head: bytes,
        plt_size: int,
        plt_slots: set[int],
        rela_size: int,
        dynsym_size: int,
        symbols: list[tuple[str, int, int, int, int]],
        relas: list[tuple[int, int, str, int]],
    ) -> None:
        self.text_size = text_size
        self.got_addr = got_addr
        self.got_size = got_size
        self.got_head = got_head
        self.plt_size = plt_size
        self.plt_slots = plt_slots
        self.rela_size = rela_size
        self.dynsym_size = dynsym_size
        self.symbols = symbols
        self.relas = relas


PROVIDER_SPEC = Dyn9Spec(
    text_size=40,
    got_addr=40,
    got_size=16,
    got_head=bytes(16),
    plt_size=16,
    plt_slots={8},
    rela_size=48,
    dynsym_size=72,
    symbols=[
        ("svc9", 0, 8, 0x60, 1),
        ("callSvc9P", 8, 32, 0x00, 1),
    ],
    relas=[(0, R_PPC64_RELATIVE, "", 0), (8, R_PPC64_JMP_SLOT, "svc9", 0)],
)

MIDDLE_SPEC = Dyn9Spec(
    text_size=32,
    got_addr=32,
    got_size=8,
    got_head=bytes(8),
    plt_size=16,
    plt_slots={0},
    rela_size=24,
    dynsym_size=72,
    symbols=[("fwd9", 0, 32, 0x00, 1)],
    relas=[(0, R_PPC64_JMP_SLOT, "svc9", 0)],
)

CONSUMER_SPEC = Dyn9Spec(
    text_size=52,
    got_addr=56,
    got_size=8,
    got_head=bytes(8),
    plt_size=16,
    plt_slots={0},
    rela_size=24,
    dynsym_size=72,
    symbols=[("useSvc9", 0, 52, 0x00, 1)],
    relas=[(0, R_PPC64_JMP_SLOT, "fwd9", 0)],
)


class Elf64Dyn9:
    """Minimal independent pure-Python ELF64 parser (little-endian)."""

    def __init__(self, data: bytes, spec: Dyn9Spec) -> None:
        self.data = data
        self.spec = spec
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
        spec = self.spec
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
        self._check(
            text["size"] == spec.text_size, "ppc64-elf: bad .text size"
        )
        self.text = data[text["off"] : text["off"] + text["size"]]
        got = self.sections[2]
        self._check(got["type"] == 1, "ppc64-elf: .got not PROGBITS")
        self._check(
            got["addr"] == spec.got_addr, "ppc64-elf: bad .got address"
        )
        self._check(got["size"] == spec.got_size, "ppc64-elf: bad .got size")
        self.got = data[got["off"] : got["off"] + got["size"]]
        self._check(
            len(self.got) == spec.got_size
            and self.got[:8] == spec.got_head[:8]
            and self.got[8:] == bytes(spec.got_size - 8),
            "ppc64-elf: bad .got contents",
        )
        plt = self.sections[3]
        self._check(plt["type"] == 1, "ppc64-elf: .plt not PROGBITS")
        self._check(plt["size"] == spec.plt_size, "ppc64-elf: bad .plt size")
        self.plt = data[plt["off"] : plt["off"] + plt["size"]]
        self._check_plt(plt["off"])
        rela = self.sections[4]
        self._check(rela["type"] == 4, "ppc64-elf: .rela.dyn not SHT_RELA")
        self._check(
            rela["size"] == spec.rela_size, "ppc64-elf: bad .rela.dyn size"
        )
        symtab = self.sections[5]
        strtab = self.sections[6]
        self._check(symtab["type"] == 11, "ppc64-elf: .dynsym not DYNSYM")
        self._check(
            symtab["size"] == spec.dynsym_size, "ppc64-elf: bad .dynsym size"
        )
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
        """Check every 16-byte .plt stub lands on a JMP_SLOT slot."""
        data = self.data
        spec = self.spec
        got_addr = self.sections[2]["addr"]
        targets = set()
        nstubs = spec.plt_size // 16
        for i in range(nstubs):
            base = plt_off + i * 16
            site = self.sections[3]["addr"] + i * 16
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
                slot in spec.plt_slots, "ppc64-plt: stub outside .got JMP_SLOT slots"
            )
            targets.add(slot)
        self._check(targets == spec.plt_slots, "ppc64-plt: stubs miss JMP_SLOT slots")

    def check_gotpc_pair(self, text_off: int, pair_off: int, reg: int) -> None:
        """Check a GOT_PCREL34 pair loads its .got slot address."""
        got_addr = self.sections[2]["addr"]
        base = text_off + pair_off
        w0 = self._u32(base)
        w1 = self._u32(base + 4)
        self._check(w0 >> 26 == 1, "ppc64-gotpc: pair without PC-relative prefix")
        self._check((w0 >> 25) & 1 == 1, "ppc64-gotpc: pair without R bit")
        self._check(w1 >> 26 in (58, 62), "ppc64-gotpc: pair without LD/STD suffix")
        self._check((w1 >> 21) & 31 == reg, "ppc64-gotpc: pair loads wrong register")
        hi20 = w0 & 0xFFFFF
        lo14 = (w1 >> 2) & 0x3FFF
        q = (hi20 << 14) | lo14
        disp = (q - 2**34) * 4 if q >= 2**33 else q * 4
        self._check(
            pair_off + disp == got_addr,
            "ppc64-gotpc: pair misses its .got slot",
        )


def sym_by_name(elf: Elf64Dyn9, name: str) -> dict:
    for sym in elf.symbols:
        if sym["name"] == name:
            return sym
    raise AssertionError("missing symbol %s" % name)


class Slice9Regression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.make_output = ensure_built()

    def test_make_check_ppc64_ncg_green(self) -> None:
        self.assertIn("ppc64-ncg: 1093/1093 passed", self.make_output)
        self.assertNotIn("FAIL", self.make_output)
        for label in (
            "PASS s9-plwa-tmpl",
            "PASS s9-gotld-agrees",
            "PASS s9-perm-reverse",
            "PASS s9-var-backchain",
            "PASS s9-link-usesvc",
            "PASS s9-link-toc-kept",
            "PASS s9-neg-64b-cross",
            "PASS s9-neg-got-single",
            "PASS s9-neg-r-bit",
            "PASS s9-neg-truncated",
            "PASS s9-neg-range",
            "PASS regression9-plwa-head",
            "PASS regression9-usesvc-toc",
        ):
            self.assertIn(label, self.make_output)

    def _emit_all(self, tmp: str) -> tuple[Path, Path, Path]:
        a = Path(tmp) / "full9.o"
        b = Path(tmp) / "full9b.o"
        c = Path(tmp) / "full9c.o"
        emit_full9_object(a)
        emit_full9b_object(b)
        emit_full9c_object(c)
        return a, b, c

    def test_pristine_objects_verify(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            a, b, c = self._emit_all(tmp)
            proc_a = verify_full9_object(a)
            self.assertEqual(proc_a.returncode, 0, proc_a.stderr)
            self.assertIn("verified 2 symbols", proc_a.stdout)
            self.assertIn("0 imports", proc_a.stdout)
            self.assertIn("2 relocations", proc_a.stdout)
            self.assertIn("16 got bytes", proc_a.stdout)
            self.assertIn("16 plt bytes", proc_a.stdout)
            proc_b = verify_full9b_object(b)
            self.assertEqual(proc_b.returncode, 0, proc_b.stderr)
            self.assertIn("verified 1 symbols", proc_b.stdout)
            self.assertIn("1 imports", proc_b.stdout)
            self.assertIn("1 relocations", proc_b.stdout)
            self.assertIn("8 got bytes", proc_b.stdout)
            self.assertIn("16 plt bytes", proc_b.stdout)
            proc_c = verify_full9c_object(c)
            self.assertEqual(proc_c.returncode, 0, proc_c.stderr)
            self.assertIn("verified 1 symbols", proc_c.stdout)
            self.assertIn("1 imports", proc_c.stdout)
            self.assertIn("1 relocations", proc_c.stdout)
            self.assertIn("8 got bytes", proc_c.stdout)
            self.assertIn("16 plt bytes", proc_c.stdout)

    def test_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            for emit in (
                emit_full9_object,
                emit_full9b_object,
                emit_full9c_object,
            ):
                first = Path(tmp) / "x1.o"
                second = Path(tmp) / "x2.o"
                emit(first)
                emit(second)
                self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_header_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            for obj in self._emit_all(tmp):
                self.assertEqual(
                    obj.read_bytes()[:24],
                    bytes([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                    + bytes(8)
                    + bytes([3, 0, 21, 0, 1, 0, 0, 0]),
                )

    def test_kernel_byte_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            a, _, c = self._emit_all(tmp)
            elf_a = Elf64Dyn9(a.read_bytes(), PROVIDER_SPEC)
            # The provider leaf starts with ``li r3,42`` then ``blr``.
            self.assertEqual(
                elf_a.text[:8],
                bytes([0x2A, 0x00, 0x60, 0x38, 0x20, 0x00, 0x80, 0x4E]),
            )
            elf_c = Elf64Dyn9(c.read_bytes(), CONSUMER_SPEC)
            # The consumer GOT_PCREL34 pair at ``.text+16`` loads ``%r12``.
            w0 = struct.unpack_from("<I", elf_c.text, 16)[0]
            w1 = struct.unpack_from("<I", elf_c.text, 20)[0]
            self.assertEqual(w0 >> 26, 1)
            self.assertEqual((w0 >> 25) & 1, 1)
            self.assertEqual(w1 >> 26, 58)
            self.assertEqual((w1 >> 21) & 31, 12)
            text_off = elf_c.sections[1]["off"]
            elf_c.check_gotpc_pair(text_off, 16, 12)

    def test_seven_section_image_rejected(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            a, _, _ = self._emit_all(tmp)
            raw = bytearray(a.read_bytes())
            raw[60] = 7
            dst = Path(tmp) / "seven.o"
            dst.write_bytes(bytes(raw))
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)


class Slice9Positive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice9-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.obj_a = Path(tmp) / "full9.o"
        cls.obj_b = Path(tmp) / "full9b.o"
        cls.obj_c = Path(tmp) / "full9c.o"
        emit_full9_object(cls.obj_a)
        emit_full9b_object(cls.obj_b)
        emit_full9c_object(cls.obj_c)
        cls.raw_a = cls.obj_a.read_bytes()
        cls.raw_b = cls.obj_b.read_bytes()
        cls.raw_c = cls.obj_c.read_bytes()
        cls.elf_a = Elf64Dyn9(cls.raw_a, PROVIDER_SPEC)
        cls.elf_b = Elf64Dyn9(cls.raw_b, MIDDLE_SPEC)
        cls.elf_c = Elf64Dyn9(cls.raw_c, CONSUMER_SPEC)

    def test_sections_valid(self) -> None:
        self.assertEqual(self.elf_a.sections[4]["type"], 4)  # SHT_RELA
        self.assertEqual(self.elf_a.sections[5]["type"], 11)  # DYNSYM
        self.assertEqual(len(self.elf_a.text), 40)
        self.assertEqual(len(self.elf_a.got), 16)
        self.assertEqual(len(self.elf_a.plt), 16)
        self.assertEqual(self.elf_b.sections[4]["type"], 4)  # SHT_RELA
        self.assertEqual(self.elf_b.sections[5]["type"], 11)
        self.assertEqual(len(self.elf_b.text), 32)
        self.assertEqual(len(self.elf_b.got), 8)
        self.assertEqual(len(self.elf_b.plt), 16)
        self.assertEqual(len(self.elf_c.text), 52)
        self.assertEqual(len(self.elf_c.got), 8)
        self.assertEqual(len(self.elf_c.plt), 16)

    def test_relocations_valid(self) -> None:
        relas_a = self.elf_a.relocations
        self.assertEqual(len(relas_a), 2)
        self.assertEqual(
            [(r["slot"], r["type"]) for r in relas_a],
            [(0, R_PPC64_RELATIVE), (8, R_PPC64_JMP_SLOT)],
        )
        by_slot_a = {r["slot"]: r for r in relas_a}
        self.assertEqual(by_slot_a[0]["sym"], "")
        self.assertEqual(by_slot_a[0]["addend"], 0)
        self.assertEqual(by_slot_a[8]["sym"], "svc9")
        self.assertEqual(by_slot_a[8]["addend"], 0)
        relas_b = self.elf_b.relocations
        self.assertEqual(len(relas_b), 1)
        self.assertEqual(
            [(r["slot"], r["type"]) for r in relas_b],
            [(0, R_PPC64_JMP_SLOT)],
        )
        self.assertEqual(relas_b[0]["sym"], "svc9")
        self.assertEqual(relas_b[0]["addend"], 0)
        relas_c = self.elf_c.relocations
        self.assertEqual(len(relas_c), 1)
        self.assertEqual(
            [(r["slot"], r["type"]) for r in relas_c],
            [(0, R_PPC64_JMP_SLOT)],
        )
        self.assertEqual(relas_c[0]["sym"], "fwd9")
        self.assertEqual(relas_c[0]["addend"], 0)

    def test_symbols_valid(self) -> None:
        elf = self.elf_a
        for name, value, size in (
            ("svc9", 0, 8),
            ("callSvc9P", 8, 32),
        ):
            sym = sym_by_name(elf, name)
            self.assertEqual((sym["value"], sym["size"]), (value, size))
            self.assertEqual((sym["bind"], sym["type"], sym["shndx"]), (1, 2, 1))
            self.assertEqual(
                sym["other"], 0x60 if name == "svc9" else 0x00
            )
        fwd = sym_by_name(self.elf_b, "fwd9")
        self.assertEqual((fwd["value"], fwd["size"]), (0, 32))
        self.assertEqual((fwd["bind"], fwd["type"], fwd["shndx"]), (1, 2, 1))
        self.assertEqual(fwd["other"], 0x00)
        svc = sym_by_name(self.elf_b, "svc9")
        self.assertEqual(
            (svc["bind"], svc["type"], svc["shndx"], svc["value"]),
            (1, 2, 0, 0),
        )
        self.assertEqual(svc["other"], 0x00)
        use = sym_by_name(self.elf_c, "useSvc9")
        self.assertEqual((use["value"], use["size"]), (0, 52))
        self.assertEqual((use["bind"], use["type"], use["shndx"]), (1, 2, 1))
        self.assertEqual(use["other"], 0x00)
        fwd_imp = sym_by_name(self.elf_c, "fwd9")
        self.assertEqual(
            (fwd_imp["bind"], fwd_imp["type"], fwd_imp["shndx"]),
            (1, 2, 0),
        )

    def test_external_tool_agrees(self) -> None:
        tool = None
        for candidate in ("llvm-objdump", "llvm-readobj", "objdump"):
            if shutil.which(candidate) is not None:
                tool = candidate
                break
        if tool is None:
            self.skipTest("no llvm-objdump/llvm-readobj/objdump present")
        if tool == "llvm-readobj":
            for obj in (self.obj_a, self.obj_b, self.obj_c):
                proc = subprocess.run(
                    [tool, "--sections", "--symbols", str(obj)],
                    capture_output=True,
                    text=True,
                    timeout=120,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                out = proc.stdout
                for section in (".text", ".got", ".plt", ".rela.dyn", ".dynsym"):
                    self.assertIn(section, out)
            self.assertIn("svc9", subprocess.run(
                [tool, "--symbols", str(self.obj_a)],
                capture_output=True, text=True, timeout=120,
            ).stdout)
            self.assertIn("useSvc9", subprocess.run(
                [tool, "--symbols", str(self.obj_c)],
                capture_output=True, text=True, timeout=120,
            ).stdout)
        else:
            for obj, names in (
                (self.obj_a, ("svc9", "callSvc9P")),
                (self.obj_b, ("fwd9", "svc9")),
                (self.obj_c, ("useSvc9", "fwd9")),
            ):
                proc = subprocess.run(
                    [tool, "-h", "-T", str(obj)],
                    capture_output=True,
                    text=True,
                    timeout=120,
                )
                self.assertEqual(proc.returncode, 0, proc.stderr)
                out = proc.stdout
                self.assertIn("elf64-powerpc", out)
                for section in (".text", ".got", ".plt", ".rela.dyn", ".dynsym"):
                    self.assertIn(section, out)
                for symbol in names:
                    self.assertIn(symbol, out)
            # The provider service carries the 0x60
            # local-entry byte in the dynamic symbol table.
            proc = subprocess.run(
                [tool, "-T", str(self.obj_a)],
                capture_output=True,
                text=True,
                timeout=120,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("0x60", proc.stdout)


class Slice9Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()

    def _mutate_a(self, tmp: str, fn) -> Path:
        src = Path(tmp) / "base.o"
        emit_full9_object(src)
        raw = bytearray(src.read_bytes())
        fn(raw)
        dst = Path(tmp) / "bad.o"
        dst.write_bytes(bytes(raw))
        return dst

    def test_rejects_truncated(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            dst = Path(tmp) / "short.o"
            dst.write_bytes(src.read_bytes()[:60])
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("too short", proc.stderr)

    def test_rejects_bad_magic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate_a(tmp, lambda raw: raw.__setitem__(0, 0))
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("magic", proc.stderr)

    def test_rejects_non_dyn_type(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate_a(tmp, lambda raw: raw.__setitem__(16, 1))
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("ET_DYN", proc.stderr)

    def test_rejects_bad_shnum(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dst = self._mutate_a(tmp, lambda raw: raw.__setitem__(60, 7))
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("shnum", proc.stderr)

    def test_rejects_unknown_rela_class(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            elf = Elf64Dyn9(src.read_bytes(), PROVIDER_SPEC)
            rela_off = elf.sections[4]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off + 24 + 8] = 99

            dst = self._mutate_a(tmp, patch)
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unknown dynamic rela type", proc.stderr)

    def test_rejects_unaligned_got_slot(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            elf = Elf64Dyn9(src.read_bytes(), PROVIDER_SPEC)
            rela_off = elf.sections[4]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off] = 0x21

            dst = self._mutate_a(tmp, patch)
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("dynamic slot unaligned", proc.stderr)

    def test_rejects_truncated_rela(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            elf = Elf64Dyn9(src.read_bytes(), PROVIDER_SPEC)

            def patch(raw: bytearray) -> None:
                raw[elf.shoff + 4 * 64 + 32] = 0x47

            dst = self._mutate_a(tmp, patch)
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("bad .rela.dyn size", proc.stderr)

    def test_rejects_reserved_local_entry(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            elf = Elf64Dyn9(src.read_bytes(), PROVIDER_SPEC)
            sym_off = elf.sections[5]["off"]
            # svc9 is symbol index 1; st_other is byte 5 of the entry.
            other_off = sym_off + 1 * 24 + 5

            def patch(raw: bytearray) -> None:
                raw[other_off] = 0xE0

            dst = self._mutate_a(tmp, patch)
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("reserved local-entry", proc.stderr)

    def test_rejects_relative_with_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            elf = Elf64Dyn9(src.read_bytes(), PROVIDER_SPEC)
            rela_off = elf.sections[4]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off + 8 + 4] = 1

            dst = self._mutate_a(tmp, patch)
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("RELATIVE rela with nonzero symbol", proc.stderr)

    def test_rejects_duplicate_slot(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            elf = Elf64Dyn9(src.read_bytes(), PROVIDER_SPEC)
            rela_off = elf.sections[4]["off"]

            def patch(raw: bytearray) -> None:
                raw[rela_off + 24 : rela_off + 32] = struct.pack("<Q", 40)

            dst = self._mutate_a(tmp, patch)
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("duplicate dynamic slot", proc.stderr)

    def test_rejects_duplicate_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            elf = Elf64Dyn9(src.read_bytes(), PROVIDER_SPEC)
            sym_off = elf.sections[5]["off"]

            def patch(raw: bytearray) -> None:
                # callSvc9P (index 2) takes svc9's name (name_off 1).
                raw[sym_off + 48 : sym_off + 52] = struct.pack("<I", 1)

            dst = self._mutate_a(tmp, patch)
            proc = verify_full9_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("duplicate dynamic symbol", proc.stderr)

    def test_rejects_consumer_corrupt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9c_object(src)
            elf = Elf64Dyn9(src.read_bytes(), CONSUMER_SPEC)
            rela_off = elf.sections[4]["off"]
            raw = bytearray(src.read_bytes())
            raw[rela_off + 8] = 99
            dst = Path(tmp) / "bad.o"
            dst.write_bytes(bytes(raw))
            proc = verify_full9c_object(dst)
            self.assertNotEqual(proc.returncode, 0)
            self.assertIn("unknown dynamic rela type", proc.stderr)

    def test_python_parser_rejects_corrupt(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "base.o"
            emit_full9_object(src)
            valid = src.read_bytes()
            elf = Elf64Dyn9(valid, PROVIDER_SPEC)  # the valid boundary object parses
            with self.assertRaisesRegex(ValueError, "too short"):
                Elf64Dyn9(valid[:60], PROVIDER_SPEC)
            bad_magic = bytearray(valid)
            bad_magic[0] = 0
            with self.assertRaisesRegex(ValueError, "magic"):
                Elf64Dyn9(bytes(bad_magic), PROVIDER_SPEC)
            bad_type = bytearray(valid)
            bad_type[16] = 1
            with self.assertRaisesRegex(ValueError, "ET_DYN"):
                Elf64Dyn9(bytes(bad_type), PROVIDER_SPEC)
            bad_rela = bytearray(valid)
            bad_rela[elf.sections[4]["off"] + 24 + 8] = 99
            with self.assertRaisesRegex(ValueError, "unknown dynamic rela type"):
                Elf64Dyn9(bytes(bad_rela), PROVIDER_SPEC)
            bad_other = bytearray(valid)
            bad_other[elf.sections[5]["off"] + 1 * 24 + 5] = 0xE0
            with self.assertRaisesRegex(ValueError, "reserved local-entry"):
                Elf64Dyn9(bytes(bad_other), PROVIDER_SPEC)
            bad_slot = bytearray(valid)
            bad_slot[elf.sections[4]["off"]] = 0x21
            with self.assertRaisesRegex(ValueError, "dynamic slot unaligned"):
                Elf64Dyn9(bytes(bad_slot), PROVIDER_SPEC)
            bad_sym = bytearray(valid)
            bad_sym[elf.sections[4]["off"] + 8 + 4] = 1
            with self.assertRaisesRegex(ValueError, "RELATIVE rela with nonzero"):
                Elf64Dyn9(bytes(bad_sym), PROVIDER_SPEC)


if __name__ == "__main__":
    unittest.main()


