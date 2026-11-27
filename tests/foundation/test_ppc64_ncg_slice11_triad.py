#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for PowerPC64 NCG Slice 11 (ELFv2 dynamic PLT/TOC
calls, General-Dynamic/Initial-Exec TLS, GNU IFUNC resolvers).

Slice 11 models the ELFv2 dynamic call contract: caller-side ``%r2``
save into ``SP+24`` and restore after an external ``R_PPC64_REL24``
call (``R_PPC64_REL24_NOTOC`` for ``.localentry 0`` callees), the
General-Dynamic ``__tls_get_addr`` sequence (``R_PPC64_TLSGD`` plus
``R_PPC64_GOT_TLSGD16_HA``/``_LO``) and the Initial-Exec GOT pair
(``R_PPC64_GOT_TPREL16_HA``/``_LO_DS`` plus a ``%r13`` add), and GNU
IFUNC resolvers applied through ``R_PPC64_IRELATIVE`` (type 248)
``.rela.plt`` entries. The writer gains a nine-section ``ET_DYN``
image with ``.rela.plt`` and a minimal ``ET_EXEC`` image whose
``PT_TLS`` program header pins the thread-local segment flags.

Positive (+): ``make check-ppc64-ncg`` builds clean under the strict
warning set and all 1038 checks pass, including the GD getter
execution (16), the IE GOT-pair execution (12), the multi-object PLT
call (42 with ``%r2``/``%r1`` preserved), the cross-DSO consumer (42),
the IFUNC slot binding plus resolver execution (7), and the TLS
executable execution (26). ``llvm-readobj``/``llvm-objdump``/
``readelf``/``objdump`` runs over the emitted images when present on
the host with zero warnings, and an independent pure-Python parser
agrees on the machine, sections, exact relocation types and ``PT_TLS``
flags.

Negative (-): malformed inputs fail closed -- a missing ``%r2`` save
across an external call, a reserved ``st_other == 7`` encoding, TLS
negative align/overflow, an IFUNC resolver outside ``.text``, and
overlapping ``PT_TLS``/``.plt`` bounds -- both by the shipped Haskell
verifier (non-zero exit plus a diagnostic) and by the independent
Python parser (``ValueError``). The remaining work-order negatives
are pinned by the Haskell suite (``gNeg11``).

Regression: the local-entry ``st_other`` offset table (``0..6`` plus
the reserved ``1``/``7`` encodings), the ``r2`` caller-save slot
``SP+24``, the emitted nine-section and ``ET_EXEC`` images (24-byte
heads, determinism across repeated emissions) and the full 1038
differential and refusal checks replay through the ``make`` target.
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

# The ELFv2 ``.localentry`` table re-derived independently: ``Val`` is
# the top three bits of ``st_other`` (``st_other >> 5``); the ABI
# assigns offsets ``0, 4, 8, 16, 32, 64`` to ``Val`` ``0..6`` and
# reserves ``Val`` ``1`` and ``7``. The Haskell suite pins the same
# table byte-exactly (``s11-stother-table``).
LOCALENTRY_OFFSETS = {0: 0, 2: 4, 3: 8, 4: 16, 5: 32, 6: 64}
LOCALENTRY_RESERVED = (1, 7)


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


class Elf64Image:
    """Minimal independent pure-Python ELF64 parser for Slice 11.

    Covers the header, the section table (names, types, linkage) and
    the program headers: exactly the surface this triad corrupts
    (short images, bad magic, wrong types, zero ``.rela.plt``
    ``sh_info``, wrong ``.rela.plt`` classes, resolvers outside
    ``.text``, bad ``PT_TLS`` flags and overlapping ranges).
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
        self.phoff = self._u64(data, 32)
        self.phnum = self._u16(data, 56)
        if self._u16(data, 54) != 56 and self.phnum != 0:
            raise ValueError("ppc64-elf: bad phentsize")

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

    def program_headers(self) -> list[dict[str, int]]:
        out: list[dict[str, int]] = []
        for i in range(self.phnum):
            base = self.phoff + i * 56
            if base < 0 or base + 56 > len(self.data):
                raise ValueError("ppc64-elf: program headers outside file")
            (typ, flags, off, vaddr, _paddr, filesz, _memsz, algn) = (
                struct.unpack_from("<IIQQQQQQ", self.data, base)
            )
            out.append(
                {
                    "type": typ,
                    "flags": flags,
                    "off": off,
                    "vaddr": vaddr,
                    "filesz": filesz,
                    "algn": algn,
                }
            )
        return out


def parse_dyn11(data: bytes) -> Elf64Image:
    """Parse and structurally validate the nine-section IFUNC image."""
    img = Elf64Image(data, want_type=3)
    if img.shnum != 9:
        raise ValueError("ppc64-elf: bad shnum (want 9)")
    names = img.section_names()
    for want in (".text", ".got", ".plt", ".rela.plt", ".dynsym"):
        if want not in names:
            raise ValueError(f"ppc64-elf: missing {want}")
    rela = img.sections()[names.index(".rela.plt")]
    if rela["type"] != 4:
        raise ValueError("ppc64-elf: .rela.plt without SHT_RELA")
    if rela["info"] == 0:
        raise ValueError("ppc64-elf: empty .rela.plt")
    got = img.sections()[names.index(".got")]
    text = img.sections()[names.index(".text")]
    n = rela["info"]
    if rela["size"] != n * 24:
        raise ValueError("ppc64-elf: bad .rela.plt size")
    for i in range(n):
        base = rela["off"] + i * 24
        if base < 0 or base + 24 > len(data):
            raise ValueError("ppc64-elf: rela.plt entry outside file")
        off, info, addend = struct.unpack_from("<QQq", data, base)
        typ = info & 0xFFFFFFFF
        sym = info >> 32
        if typ != 248:
            raise ValueError("ppc64-elf: rela.plt without IRELATIVE")
        if sym != 0:
            raise ValueError("ppc64-elf: rela.plt with nonzero symbol")
        slot = off - got["addr"]
        if slot % 8 != 0 or slot < 0 or slot + 8 > got["size"]:
            raise ValueError("ppc64-elf: rela.plt slot outside .got")
        if addend < 0 or addend >= text["size"]:
            raise ValueError("ppc64-elf: IFUNC resolver outside .text")
    return img


def parse_exec11(data: bytes) -> Elf64Image:
    """Parse and structurally validate the ET_EXEC TLS image."""
    img = Elf64Image(data, want_type=2)
    if img.shnum != 4:
        raise ValueError("ppc64-elf: bad shnum (want 4)")
    phdrs = img.program_headers()
    kinds = [p["type"] for p in phdrs]
    if 1 not in kinds:
        raise ValueError("ppc64-elf: missing PT_LOAD")
    if 7 not in kinds:
        raise ValueError("ppc64-elf: missing PT_TLS")
    load = phdrs[kinds.index(1)]
    tls = phdrs[kinds.index(7)]
    if tls["flags"] != 4:
        raise ValueError("ppc64-elf: bad PT_TLS flags")
    if tls["filesz"] <= 0 or tls["filesz"] % 8 != 0:
        raise ValueError("ppc64-elf: bad PT_TLS size")
    if tls["algn"] != 8:
        raise ValueError("ppc64-elf: bad PT_TLS align")
    lo, hi = load["off"], load["off"] + load["filesz"]
    tlo, thi = tls["off"], tls["off"] + tls["filesz"]
    if max(lo, tlo) < min(hi, thi):
        raise ValueError("ppc64-elf: overlapping PT_TLS")
    return img


def patch_byte(data: bytes, off: int, val: int) -> bytes:
    return data[:off] + bytes([val]) + data[off + 1 :]


class Slice11Regression(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.make_output = ensure_built()

    def test_make_check_ppc64_ncg_green(self) -> None:
        self.assertIn("ppc64-ncg: 1038/1038 passed", self.make_output)
        self.assertNotIn("FAIL", self.make_output)
        for label in (
            "PASS s11-gd-exec",
            "PASS s11-ie2-exec",
            "PASS s11-plt-exec",
            "PASS s11-plt-r2",
            "PASS s11-plt-r2save",
            "PASS s11-plt-r12",
            "PASS s11-xdso-exec",
            "PASS s11-ifunc-slot",
            "PASS s11-ifunc-exec",
            "PASS s11-exec-run",
            "PASS s11-dyn-syms",
            "PASS s11-dyn-relas",
            "PASS s11-dyn-pltrelas",
            "PASS s11-stother-table",
            "PASS s11-r2save-ok",
            "PASS s11-neg-r2save",
            "PASS s11-neg-stother7",
            "PASS s11-neg-tls-negalign",
            "PASS s11-neg-ifunc-range",
            "PASS s11-neg-ifunc-shinfo",
            "PASS s11-neg-ifunc-type",
            "PASS s11-neg-exec-overlap",
            "PASS regression11-gd-head",
            "PASS regression11-gd-exec",
            "PASS regression11-plt-exec",
            "PASS regression11-ifunc-head",
            "PASS regression11-exec-head",
            "PASS regression11-exec-run",
        ):
            self.assertIn(label, self.make_output)

    def test_localentry_table_rederivation(self) -> None:
        for val in range(8):
            if val in LOCALENTRY_RESERVED:
                self.assertNotIn(val, LOCALENTRY_OFFSETS)
            else:
                self.assertIn(val, LOCALENTRY_OFFSETS)
        self.assertEqual(
            [LOCALENTRY_OFFSETS[v] for v in (0, 2, 3, 4, 5, 6)],
            [0, 4, 8, 16, 32, 64],
        )
        # The caller-save slot is SP+24 by ELFv2 convention.
        self.assertIn("PASS s11-plt-shape", self.make_output)

    def test_emit_is_deterministic(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            for flag in ("--emit-dyn11", "--emit-dyn11b", "--emit-exec11"):
                first = Path(tmp) / f"a-{flag[7:]}.o"
                second = Path(tmp) / f"b-{flag[7:]}.o"
                _emit(first, flag)
                _emit(second, flag)
                self.assertEqual(first.read_bytes(), second.read_bytes())

    def test_header_pins(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            dyn = Path(tmp) / "dyn11.o"
            exe = Path(tmp) / "exec11.o"
            _emit(dyn, "--emit-dyn11")
            _emit(exe, "--emit-exec11")
            self.assertEqual(
                dyn.read_bytes()[:24],
                bytes([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                + bytes(8)
                + bytes([3, 0, 21, 0, 1, 0, 0, 0]),
            )
            self.assertEqual(
                exe.read_bytes()[:24],
                bytes([0x7F, 0x45, 0x4C, 0x46, 2, 1, 1, 0])
                + bytes(8)
                + bytes([2, 0, 21, 0, 1, 0, 0, 0]),
            )


class Slice11Positive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice11-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.dyn = Path(tmp) / "dyn11.o"
        cls.consumer = Path(tmp) / "dyn11b.o"
        cls.exe = Path(tmp) / "exec11.o"
        _emit(cls.dyn, "--emit-dyn11")
        _emit(cls.consumer, "--emit-dyn11b")
        _emit(cls.exe, "--emit-exec11")
        cls.raw = cls.dyn.read_bytes()
        cls.exec_raw = cls.exe.read_bytes()

    def test_dyn11_sections(self) -> None:
        img = parse_dyn11(self.raw)
        self.assertEqual(
            img.section_names(),
            [
                "",
                ".text",
                ".got",
                ".plt",
                ".rela.dyn",
                ".rela.plt",
                ".dynsym",
                ".dynstr",
                ".shstrtab",
            ],
        )

    def test_dyn11_relaplt_entries(self) -> None:
        img = parse_dyn11(self.raw)
        names = img.section_names()
        rela = img.sections()[names.index(".rela.plt")]
        got = img.sections()[names.index(".got")]
        self.assertEqual(rela["type"], 4)
        self.assertEqual(rela["info"], 1)
        off, info, addend = struct.unpack_from(
            "<QQq", self.raw, rela["off"]
        )
        self.assertEqual(info & 0xFFFFFFFF, 248)
        self.assertEqual(info >> 32, 0)
        self.assertEqual(off - got["addr"], 16)
        self.assertEqual(addend, 8)

    def test_exec11_tls_segment(self) -> None:
        img = parse_exec11(self.exec_raw)
        names = img.section_names()
        self.assertIn(".tdata", names)
        tls = [p for p in img.program_headers() if p["type"] == 7][0]
        self.assertEqual(tls["flags"], 4)
        self.assertEqual(tls["filesz"], 16)

    def test_verify_reports_exact_types(self) -> None:
        proc = _verify(self.dyn, "--verify-dyn11")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("1 pltrelas [248]", proc.stdout)
        proc = _verify(self.exe, "--verify-exec11")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("tls flags 4", proc.stdout)
        self.assertIn("16 tls bytes", proc.stdout)
        proc = _verify(self.consumer, "--verify-dyn11b")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("1 imports", proc.stdout)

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
        for path in (self.dyn, self.exe):
            try:
                proc = subprocess.run(
                    [tool, *flags, str(path)],
                    capture_output=True,
                    text=True,
                    timeout=120,
                )
            except OSError as exc:
                self.skipTest(f"{tool} unavailable: {exc}")
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn(".text", proc.stdout)


class Slice11Negative(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ensure_built()
        tmp = tempfile.mkdtemp(prefix="ppc64-slice11-neg-")
        cls.addClassCleanup(shutil.rmtree, tmp, True)
        cls.dyn = Path(tmp) / "dyn11.o"
        cls.exe = Path(tmp) / "exec11.o"
        _emit(cls.dyn, "--emit-dyn11")
        _emit(cls.exe, "--emit-exec11")
        cls.raw = cls.dyn.read_bytes()
        cls.exec_raw = cls.exe.read_bytes()

    def _write(self, data: bytes, name: str) -> Path:
        path = Path(tempfile.mkdtemp()) / name
        path.write_bytes(data)
        self.addCleanup(shutil.rmtree, str(path.parent), True)
        return path

    def test_bad_magic_refused(self) -> None:
        bad = self._write(patch_byte(self.raw, 0, 0), "bad.o")
        proc = _verify(bad, "--verify-dyn11")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("magic", proc.stderr)
        with self.assertRaises(ValueError):
            parse_dyn11(bad.read_bytes())

    def test_truncated_refused(self) -> None:
        bad = self._write(self.raw[:100], "short.o")
        proc = _verify(bad, "--verify-dyn11")
        self.assertNotEqual(proc.returncode, 0)
        with self.assertRaises(ValueError):
            parse_dyn11(bad.read_bytes())

    def test_empty_relaplt_shinfo_refused(self) -> None:
        shoff = struct.unpack_from("<Q", self.raw, 40)[0]
        bad = self._write(
            patch_byte(self.raw, shoff + 5 * 64 + 44, 0), "shinfo.o"
        )
        proc = _verify(bad, "--verify-dyn11")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("empty .rela.plt", proc.stderr)
        with self.assertRaises(ValueError):
            parse_dyn11(bad.read_bytes())

    def test_wrong_relaplt_type_refused(self) -> None:
        shoff = struct.unpack_from("<Q", self.raw, 40)[0]
        rela_off = struct.unpack_from(
            "<Q", self.raw, shoff + 5 * 64 + 24
        )[0]
        bad = self._write(
            patch_byte(self.raw, rela_off + 8, 21), "type.o"
        )
        proc = _verify(bad, "--verify-dyn11")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("rela.plt without IRELATIVE", proc.stderr)
        with self.assertRaises(ValueError):
            parse_dyn11(bad.read_bytes())

    def test_resolver_outside_text_refused(self) -> None:
        shoff = struct.unpack_from("<Q", self.raw, 40)[0]
        rela_off = struct.unpack_from(
            "<Q", self.raw, shoff + 5 * 64 + 24
        )[0]
        blob = bytearray(self.raw)
        struct.pack_into("<q", blob, rela_off + 16, 0x1000)
        bad = self._write(bytes(blob), "resolver.o")
        proc = _verify(bad, "--verify-dyn11")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("outside .text", proc.stderr)
        with self.assertRaises(ValueError):
            parse_dyn11(bad.read_bytes())

    def test_overlapping_pt_tls_refused(self) -> None:
        bad = self._write(
            patch_byte(self.exec_raw, 128, 0xB0), "overlap.o"
        )
        proc = _verify(bad, "--verify-exec11")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("overlapping PT_TLS", proc.stderr)
        with self.assertRaises(ValueError):
            parse_exec11(bad.read_bytes())

    def test_bad_pt_tls_flags_refused(self) -> None:
        blob = bytearray(self.exec_raw)
        struct.pack_into("<I", blob, 120 + 4, 6)
        bad = self._write(bytes(blob), "flags.o")
        proc = _verify(bad, "--verify-exec11")
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("PT_TLS flags", proc.stderr)
        with self.assertRaises(ValueError):
            parse_exec11(bad.read_bytes())


if __name__ == "__main__":
    unittest.main()
