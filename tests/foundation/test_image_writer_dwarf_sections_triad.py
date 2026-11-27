# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 44 Slot 8B (Class M): DWARFv5 section lane
(``ImageWriterDwarfSections``).

The lane adds ``native-hs/image-writer/`` (``ImageWriterDwarfSections``)
plus the ``ImageWriterDwarfSectionsCheck`` gate: deterministic DWARFv5
``.debug_abbrev`` (four codes: compile unit, subprogram, lexical block,
variable), ``.debug_info`` (one ``DW_UT_compile`` Compile Unit plus the
Haskell info-table/closure subprogram DIE tree), ``.debug_str`` (sorted
unique names), ``.debug_str_offsets`` (v5 header plus one offset per
sorted name), and ``.debug_rnglists`` (base address plus offset pairs).

Regression: the exact ``.debug_abbrev`` declaration bytes, the
``.debug_info`` CU header (version 5, ``DW_UT_compile``, address size 8,
``abbrev_offset`` 0), the ``.debug_str`` sorted layout, the
``.debug_str_offsets`` v5 header, the ``.debug_rnglists`` base-address
header, and byte-identical re-emission over two gate runs are all pinned.

Positive (+): valid boundary inputs verify through an independent Python
oracle (stdlib ``struct`` only): the four-code abbrev table, the CU DIE
tree with its subprogram/block/variable children, ascending string
offsets, sorted ascending range pairs, Mach-O/ELF/COFF round-trip
section bytes, and clean third-party verifier runs.

Negative (-): corrupt, truncated, and malicious inputs are rejected
fail-closed (never silently accepted): a non-zero-terminated
``.debug_abbrev``, a truncated ``unit_length``, an illegal ``DW_UT_*``
unit type, a dangling ``str_offsets`` index past ``.debug_str``, a
non-ascending ``.debug_rnglists`` offset pair, a wrong address size, and
trailing bytes after any section.
Third-party oracles run when installed per INV-QUAL-002 and skip
otherwise: ``llvm-dwarfdump --verify`` must report zero verifier errors
on every container, ``llvm-dwarfdump --debug-info`` must render the
subprogram DIE tree, and ``dsymutil`` must accept the Mach-O sample into
an Apple dSYM bundle.
"""

from __future__ import annotations

import re
import shutil
import struct
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
IWDIR = ROOT / "native-hs" / "image-writer"
SECTIONS_HS = IWDIR / "ImageWriterDwarfSections.hs"
CHECK_HS = IWDIR / "ImageWriterDwarfSectionsCheck.hs"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

PRODUCER = b"ghc-jvm-9.14"
COMPDIR = b"/build/jvm-ghc"
CUNAME = b"Closure.hs"
NAMES = sorted([
    PRODUCER, COMPDIR, CUNAME,
    b"stg_ap_p", b"stg_sel",
    b"stg_ap_closure", b"stg_sel_closure",
])
SUBS = [
    {"name": b"stg_ap_p", "low": 0x1000, "high": 0x1030, "ext": 1,
     "blocks": [(0x1000, 0x1018)],
     "vars": [(b"stg_ap_closure", 0x3000)]},
    {"name": b"stg_sel", "low": 0x2000, "high": 0x2010, "ext": 1,
     "blocks": [],
     "vars": [(b"stg_sel_closure", 0x3010)]},
]
CU = {"producer": PRODUCER, "name": CUNAME, "compdir": COMPDIR,
      "language": 0x0018, "lowpc": 0x1000, "rngindex": 0}
RNG_BASE = 0x1000
RNG_PAIRS = [(0x1000, 0x1030), (0x2000, 0x2010)]

# Pinned abbrev declarations: code -> (tag, kids, [(attr, form)]).
ABBREV = {
    1: (0x11, 1, [(0x25, 0x0E), (0x13, 0x05), (0x03, 0x0E),
                  (0x1B, 0x0E), (0x11, 0x01), (0x55, 0x23)]),
    2: (0x2E, 1, [(0x03, 0x0E), (0x11, 0x01), (0x12, 0x08),
                  (0x3F, 0x0C)]),
    3: (0x0B, 1, [(0x11, 0x01), (0x12, 0x08)]),
    4: (0x34, 0, [(0x03, 0x0E), (0x02, 0x18)]),
}


class AuditError(Exception):
    """Fail-closed rejection of a corrupt section, table, or object."""


# ------------------------------------------------------------ readers


def _u16le(bs: bytes, off: int) -> int:
    if off < 0 or off + 2 > len(bs):
        raise AuditError("out of bounds (u16le)")
    return struct.unpack_from("<H", bs, off)[0]


def _u32le(bs: bytes, off: int) -> int:
    if off < 0 or off + 4 > len(bs):
        raise AuditError("out of bounds (u32le)")
    return struct.unpack_from("<I", bs, off)[0]


def _u64le(bs: bytes, off: int) -> int:
    if off < 0 or off + 8 > len(bs):
        raise AuditError("out of bounds (u64le)")
    return struct.unpack_from("<Q", bs, off)[0]


def _uleb(bs: bytes, off: int) -> tuple[int, int]:
    acc = 0
    shift = 0
    while True:
        if off >= len(bs):
            raise AuditError("truncated ULEB128 (section overrun)")
        if shift >= 64:
            raise AuditError("ULEB128 overflows Word64")
        byte = bs[off]
        off += 1
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return acc, off
        shift += 7


def _cstr(bs: bytes, off: int, what: str) -> tuple[bytes, int]:
    end = bs.find(b"\x00", off)
    if end < 0:
        raise AuditError("%s: truncated string table (null-terminator missing)" % what)
    return bs[off:end], end + 1


def _pin(what: str, want, got) -> None:
    if want != got:
        raise AuditError("%s: want %r, got %r" % (what, want, got))


# ------------------------------------------------------------ .debug_abbrev oracle


def audit_abbrev(bs: bytes) -> list[int]:
    """Independent abbrev audit; returns codes or raises."""
    off = 0
    codes: list[int] = []
    while True:
        code, off = _uleb(bs, off)
        if code == 0:
            if off != len(bs):
                raise AuditError("abbrev: trailing bytes after abbrev terminator")
            _pin("abbrev: abbrev codes", [1, 2, 3, 4], codes)
            return codes
        _pin("abbrev: non-dense abbrev code", len(codes) + 1, code)
        want_tag, want_kids, want_pairs = ABBREV[code]
        tag, off = _uleb(bs, off)
        _pin("abbrev: abbrev tag", want_tag, tag)
        if off >= len(bs):
            raise AuditError("abbrev: truncated abbrev declaration")
        _pin("abbrev: abbrev children flag", want_kids, bs[off])
        off += 1
        while True:
            attr, off = _uleb(bs, off)
            form, off = _uleb(bs, off)
            if attr == 0 and form == 0:
                break
            if (attr, form) not in want_pairs:
                raise AuditError("abbrev: unknown attribute/form pair")
        codes.append(code)


# ------------------------------------------------------------ .debug_str oracle


def audit_str(bs: bytes) -> list[tuple[int, bytes]]:
    """Independent string-table audit; returns [(offset, name)] or raises."""
    if not bs:
        raise AuditError("str: truncated string table")
    _pin("str: string table missing leading NUL", 0, bs[0])
    rows: list[tuple[int, bytes]] = []
    off = 1
    while off < len(bs):
        name, off = _cstr(bs, off, "str")
        if not name:
            raise AuditError("str: empty string entry")
        rows.append((off - len(name) - 1, name))
    names = [n for _, n in rows]
    _pin("str: sorted .debug_str", NAMES, names)
    return rows


# ------------------------------------------------------------ .debug_str_offsets oracle


def audit_str_offsets(bs: bytes, rows: list[tuple[int, bytes]]) -> list[int]:
    """Independent str_offsets audit; returns offsets or raises."""
    if len(bs) < 8:
        raise AuditError("stroffsets: truncated str_offsets header")
    unit_len = _u32le(bs, 0)
    total = 4 + unit_len
    if total > len(bs):
        raise AuditError("stroffsets: unit_length overruns input")
    if total < len(bs):
        raise AuditError("stroffsets: trailing bytes after str_offsets section")
    _pin("stroffsets: str_offsets version", 5, _u16le(bs, 4))
    _pin("stroffsets: str_offsets padding", 0, _u16le(bs, 6))
    if (len(bs) - 8) % 4 != 0:
        raise AuditError("stroffsets: str_offsets body outside 4-byte alignment")
    starts = {o for o, _ in rows}
    offs = [_u32le(bs, o) for o in range(8, len(bs), 4)]
    for off in offs:
        if off not in starts:
            raise AuditError("stroffsets: dangling str_offsets index past .debug_str")
    if any(b <= a for a, b in zip(offs, offs[1:])):
        raise AuditError("stroffsets: non-ascending str_offsets index")
    return offs


# ------------------------------------------------------------ .debug_info oracle


def _str_at(rows: list[tuple[int, bytes]], off: int) -> bytes:
    for start, name in rows:
        if start == off:
            return name
    raise AuditError("info: dangling strp offset past .debug_str")


def audit_info(bs: bytes, abbrev: bytes,
               rows: list[tuple[int, bytes]]) -> list[dict]:
    """Independent CU audit; returns subprogram facts or raises."""
    audit_abbrev(abbrev)
    if len(bs) < 12:
        raise AuditError("info: truncated compile-unit header")
    unit_len = _u32le(bs, 0)
    total = 4 + unit_len
    if total > len(bs):
        raise AuditError("info: unit_length overruns input (truncated compile unit)")
    if total < len(bs):
        raise AuditError("info: trailing bytes after compile unit")
    _pin("info: compile-unit version", 5, _u16le(bs, 4))
    _pin("info: illegal DW_UT_* unit type", 1, bs[6])
    _pin("info: compile-unit address size", 8, bs[7])
    _pin("info: compile-unit abbrev offset", 0, _u32le(bs, 8))
    code, off = _uleb(bs, 12)
    _pin("info: root abbrev code", 1, code)
    _pin("info: CU producer", CU["producer"], _str_at(rows, _u32le(bs, off)))
    _pin("info: CU language", CU["language"], _u16le(bs, off + 4))
    _pin("info: CU name", CU["name"], _str_at(rows, _u32le(bs, off + 6)))
    _pin("info: CU comp_dir", CU["compdir"], _str_at(rows, _u32le(bs, off + 10)))
    _pin("info: CU low pc", CU["lowpc"], _u64le(bs, off + 14))
    rngidx, off = _uleb(bs, off + 22)
    _pin("info: CU rnglist index", CU["rngindex"], rngidx)
    got: list[dict] = []
    for sub in SUBS:
        code, off = _uleb(bs, off)
        _pin("info: subprogram abbrev code", 2, code)
        _pin("info: subprogram name", sub["name"], _str_at(rows, _u32le(bs, off)))
        _pin("info: subprogram low pc", sub["low"], _u64le(bs, off + 4))
        _pin("info: subprogram high pc", sub["high"], _u64le(bs, off + 12))
        _pin("info: subprogram external flag", sub["ext"], bs[off + 20])
        off += 21
        for low, high in sub["blocks"]:
            code, off = _uleb(bs, off)
            _pin("info: lexical block abbrev code", 3, code)
            _pin("info: lexical block low pc", low, _u64le(bs, off))
            _pin("info: lexical block high pc", high, _u64le(bs, off + 8))
            code, off = _uleb(bs, off + 16)
            _pin("info: lexical block children terminator", 0, code)
        for name, addr in sub["vars"]:
            code, off = _uleb(bs, off)
            _pin("info: variable abbrev code", 4, code)
            _pin("info: variable name", name, _str_at(rows, _u32le(bs, off)))
            loclen, off = _uleb(bs, off + 4)
            _pin("info: variable location length", 9, loclen)
            _pin("info: variable location opcode", 3, bs[off])
            _pin("info: variable address", addr, _u64le(bs, off + 1))
            off += 9
        code, off = _uleb(bs, off)
        _pin("info: subprogram children terminator", 0, code)
        got.append(sub)
    code, off = _uleb(bs, off)
    _pin("info: root children terminator", 0, code)
    if off != total:
        raise AuditError("info: trailing bytes after compile unit")
    return got


# ------------------------------------------------------------ .debug_rnglists oracle


def audit_rnglists(bs: bytes) -> tuple[int, list[tuple[int, int]]]:
    """Independent range-list audit; returns (base, pairs) or raises."""
    if len(bs) < 12:
        raise AuditError("rnglists: truncated range-list header")
    unit_len = _u32le(bs, 0)
    total = 4 + unit_len
    if total > len(bs):
        raise AuditError("rnglists: unit_length overruns input")
    if total < len(bs):
        raise AuditError("rnglists: trailing bytes after range-list section")
    _pin("rnglists: range-list version", 5, _u16le(bs, 4))
    _pin("rnglists: range-list address size", 8, bs[6])
    _pin("rnglists: range-list segment selector size", 0, bs[7])
    _pin("rnglists: range-list offset entry count", 0, _u32le(bs, 8))
    _pin("rnglists: range-list base opcode", 0x05, bs[12])
    base = _u64le(bs, 13)
    off = 21
    pairs: list[tuple[int, int]] = []
    while True:
        if off >= len(bs):
            raise AuditError("rnglists: truncated range-list body")
        op = bs[off]
        if op == 0x00:
            off += 1
            break
        if op != 0x04:
            raise AuditError("rnglists: unknown range-list entry opcode")
        start, off = _uleb(bs, off + 1)
        end, off = _uleb(bs, off)
        if start + base > 0xFFFFFFFFFFFFFFFF or end + base > 0xFFFFFFFFFFFFFFFF:
            raise AuditError("rnglists: range offset wraps address space")
        pairs.append((base + start, base + end))
    if off != total:
        raise AuditError("rnglists: trailing bytes after range-list section")
    if not pairs:
        raise AuditError("rnglists: range list without offset pairs")
    for start, end in pairs:
        if start >= end:
            raise AuditError("rnglists: non-ascending range-list offset pair (start >= end)")
    starts = [s for s, _ in pairs]
    if any(b <= a for a, b in zip(starts, starts[1:])):
        raise AuditError("rnglists: non-ascending range-list offset pair (start >= end)")
    return base, pairs


# ------------------------------------------------------------ container oracles


def _elf_sections(bs: bytes) -> dict[bytes, bytes]:
    if bs[:4] != b"\x7fELF":
        raise AuditError("elf: bad magic")
    shoff = _u64le(bs, 40)
    shnum = _u16le(bs, 60)
    _pin("elf: section count", 8, shnum)
    shstrndx = _u16le(bs, 62)
    _pin("elf: shstrndx", 7, shstrndx)
    shstr = _elf_sec(bs, shoff, shstrndx)
    names = ["", ".text", ".debug_abbrev", ".debug_info", ".debug_str",
             ".debug_str_offsets", ".debug_rnglists", ".shstrtab"]
    out: dict[bytes, bytes] = {}
    for i, want in enumerate(names):
        if i == 0:
            continue
        raw = _elf_sec(bs, shoff, i)
        name_off = _u32le(bs, shoff + 64 * i)
        name = shstr[name_off:].split(b"\x00")[0]
        _pin("elf: section name", want.encode(), name)
        out[name] = raw
    return out


def _elf_sec(bs: bytes, shoff: int, idx: int) -> bytes:
    base = shoff + 64 * idx
    off = _u64le(bs, base + 24)
    size = _u64le(bs, base + 32)
    if off + size > len(bs):
        raise AuditError("elf: section outside file")
    return bs[off: off + size]


def _macho_sections(bs: bytes) -> tuple[dict[bytes, bytes], list[tuple]]:
    _pin("macho: magic", 0xFEEDFACF, _u32le(bs, 0))
    _pin("macho: cputype", 0x01000007, _u32le(bs, 4))
    _pin("macho: ncmds", 4, _u32le(bs, 16))
    _pin("macho: text cmd", 0x19, _u32le(bs, 32))
    _pin("macho: text nsects", 1, _u32le(bs, 32 + 64))
    dwarf = 32 + 72 + 80
    _pin("macho: dwarf cmd", 0x19, _u32le(bs, dwarf))
    _pin("macho: dwarf nsects", 5, _u32le(bs, dwarf + 64))
    want = [b"__debug_abbrev", b"__debug_info", b"__debug_str",
            b"__debug_str_offs", b"__debug_rnglists"]
    out: dict[bytes, bytes] = {}
    for i, name in enumerate(want):
        base = dwarf + 72 + 80 * i
        actual = bs[base: base + 16].split(b"\x00")[0]
        _pin("macho: section name", name, actual)
        size = _u64le(bs, base + 40)
        off = _u32le(bs, base + 48)
        out[name] = bs[off: off + size]
    symcmd = dwarf + 72 + 5 * 80
    _pin("macho: symtab cmd", 0x2, _u32le(bs, symcmd))
    _pin("macho: nsyms", 1, _u32le(bs, symcmd + 12))
    _pin("macho: dysymtab cmd", 0xB, _u32le(bs, symcmd + 24))
    symoff = _u32le(bs, symcmd + 8)
    stroff = _u32le(bs, symcmd + 16)
    strsize = _u32le(bs, symcmd + 20)
    strtab = bs[stroff: stroff + strsize]
    strx = _u32le(bs, symoff)
    symname = strtab[strx:].split(b"\x00")[0]
    _pin("macho: symtab name", b"_stg_ap_p", symname)
    return out, [(symname,)]


def _coff_sections(bs: bytes) -> dict[bytes, bytes]:
    _pin("coff: machine", 0x8664, _u16le(bs, 0))
    nsecs = _u16le(bs, 2)
    _pin("coff: section count", 6, nsecs)
    raws = [bs[20 + 40 * i: 20 + 40 * (i + 1)] for i in range(nsecs)]
    code = raws[0]
    _pin("coff: .text name", b".text", code[:8].split(b"\x00")[0])
    blobs = []
    for raw in raws[1:]:
        rawptr = struct.unpack_from("<I", raw, 20)[0]
        rawsize = struct.unpack_from("<I", raw, 16)[0]
        blobs.append((rawptr, rawsize))
    strtab_off = max(o + s for o, s in blobs)
    strtab_size = _u32le(bs, strtab_off)
    strtab = bs[strtab_off: strtab_off + strtab_size]
    want = [b".debug_abbrev", b".debug_info", b".debug_str",
            b".debug_str_offsets", b".debug_rnglists"]
    out: dict[bytes, bytes] = {}
    for raw, name in zip(raws[1:], want):
        field = raw[:8]
        if field[:1] != b"/":
            raise AuditError("coff: debug section without string-table name")
        digits = field[1:].split(b"\x00")[0]
        actual = strtab[int(digits):].split(b"\x00")[0]
        _pin("coff: section name", name, actual)
        rawptr = struct.unpack_from("<I", raw, 20)[0]
        rawsize = struct.unpack_from("<I", raw, 16)[0]
        out[name] = bs[rawptr: rawptr + rawsize]
    return out


# ------------------------------------------------------------ fixture access

GHC = shutil.which("ghc")


def _build_gate(tmp: Path) -> Path:
    obj = tmp / "obj"
    obj.mkdir()
    exe = tmp / "image-writer-dwarf-sections-check"
    cmd = [GHC, "--make", "-O1"] + STRICT_FLAGS + [
        "-threaded", "-rtsopts", "-hide-all-packages",
        "-package", "base", "-package", "bytestring", "-package", "containers",
        "-package", "directory", "-package", "process",
        "-inative-hs/image-writer", "-inative-hs/codegen", "-inative-hs/jstg",
        "-main-is", "Main", str(CHECK_HS),
        "-outputdir", str(obj), "-o", str(exe),
    ]
    proc = subprocess.run(cmd, cwd=str(ROOT), stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True, timeout=600)
    assert proc.returncode == 0, "gate build failed:\n%s\n%s" % (proc.stdout, proc.stderr)
    return exe


def _run_gate(exe: Path, out: Path) -> str:
    out.mkdir(parents=True, exist_ok=True)
    proc = subprocess.run([str(exe), str(out)], stdout=subprocess.PIPE,
                          stderr=subprocess.PIPE, text=True, timeout=300)
    assert proc.returncode == 0, "gate failed:\n%s\n%s" % (proc.stdout, proc.stderr)
    assert "0 failed" in proc.stdout, proc.stdout
    return proc.stdout


def _mut(bs: bytes, off: int, val: int) -> bytes:
    out = bytearray(bs)
    out[off] = val
    return bytes(out)


def _patch32le(bs: bytes, off: int, val: int) -> bytes:
    out = bytearray(bs)
    struct.pack_into("<I", out, off, val)
    return bytes(out)


class DeliverablesExist(unittest.TestCase):
    def test_haskell_modules_present(self) -> None:
        for path in (SECTIONS_HS, CHECK_HS):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_makefile_target_present(self) -> None:
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-image-writer-dwarf-sections", makefile)

    def test_strict_headers(self) -> None:
        for path in (SECTIONS_HS, CHECK_HS):
            text = path.read_text(encoding="utf-8")
            self.assertIn("SPDX-License-Identifier: Apache-2.0", text)
            self.assertIn("module ", text)
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        for flag in ("-Wall", "-Werror", "-Wmissing-export-lists"):
            self.assertIn(flag, makefile)

    def test_note_cross_references(self) -> None:
        titles = ("DWARF5 abbreviations", "DWARF5 string tables",
                  "DWARF5 string offsets", "DWARF5 compile unit",
                  "DWARF5 range lists")
        lib_text = SECTIONS_HS.read_text(encoding="utf-8")
        check_text = CHECK_HS.read_text(encoding="utf-8")
        for title in titles:
            # The lane module defines each Note once and references it;
            # the gate references each Note in its owning module.
            self.assertIn("-- Note [%s]" % title, lib_text)
            self.assertIn("See Note [%s]" % title, lib_text)
            self.assertIn("See Note [%s]" % title, check_text)


# One shared gate build: every oracle class reuses the same emitted bytes.
_gate_samples = None
_gate_exe = None


def gate_samples():
    global _gate_samples, _gate_exe
    if _gate_samples is None:
        if GHC is None:
            raise unittest.SkipTest("no ghc on PATH: gate run deferred")
        tmp = Path(tempfile.mkdtemp(prefix="imgdwsec-"))
        exe = _build_gate(tmp)
        out = tmp / "emit"
        stdout = _run_gate(exe, out)
        match = re.search(r"(\d+) passed", stdout)
        assert match is not None and int(match.group(1)) >= 200, stdout
        _gate_exe = exe
        _gate_samples = {p.name: p.read_bytes()
                         for p in sorted(out.iterdir()) if p.is_file()}
    return _gate_samples


class HaskellGate(unittest.TestCase):
    def test_gate_runs_clean(self) -> None:
        samples = gate_samples()
        rows = audit_str(samples["debug-str.bin"])
        self.assertEqual([n for _, n in rows], NAMES)
        subs = audit_info(samples["debug-info.bin"],
                          samples["debug-abbrev.bin"], rows)
        self.assertEqual([s["name"] for s in subs],
                         [b"stg_ap_p", b"stg_sel"])

    def test_gate_emits_all_samples(self) -> None:
        samples = gate_samples()
        for name in ("debug-abbrev.bin", "debug-str.bin",
                     "debug-str-offsets.bin", "debug-info.bin",
                     "debug-rnglists.bin", "sample-elf-dwarf.o",
                     "sample-macho-dwarf.o", "sample-coff-dwarf.obj"):
            self.assertIn(name, samples)
            self.assertTrue(len(samples[name]) > 0, name)


class AbbrevPositive(unittest.TestCase):
    """Positive (+) leg: the four-code abbrev table verifies."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.abbrev = gate_samples()["debug-abbrev.bin"]

    def test_regression_terminator(self) -> None:
        self.assertEqual(self.abbrev[-1:], b"\x00")

    def test_decoded_codes(self) -> None:
        self.assertEqual(audit_abbrev(self.abbrev), [1, 2, 3, 4])

    def test_regression_tag_pins(self) -> None:
        # Declaration 1 is 17 bytes, so declaration 2 starts at offset 17.
        self.assertEqual(self.abbrev[1], 0x11)
        self.assertEqual(self.abbrev[17], 2)
        self.assertEqual(self.abbrev[18], 0x2E)


class StrPositive(unittest.TestCase):
    """Positive (+) leg: the sorted string table verifies."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rows = audit_str(gate_samples()["debug-str.bin"])

    def test_regression_sorted_names(self) -> None:
        self.assertEqual([n for _, n in self.rows], NAMES)

    def test_regression_leading_nul(self) -> None:
        self.assertEqual(gate_samples()["debug-str.bin"][:1], b"\x00")

    def test_offsets_row_starts(self) -> None:
        starts = [o for o, _ in self.rows]
        self.assertEqual(starts, sorted(starts))
        self.assertEqual(starts[0], 1)


class StrOffsetsPositive(unittest.TestCase):
    """Positive (+) leg: the v5 str_offsets section verifies."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.rows = audit_str(samples["debug-str.bin"])
        cls.offs = audit_str_offsets(samples["debug-str-offsets.bin"],
                                     cls.rows)

    def test_regression_header(self) -> None:
        blob = gate_samples()["debug-str-offsets.bin"]
        self.assertEqual(blob[4:6], bytes([0x05, 0x00]))
        self.assertEqual(blob[6:8], bytes([0x00, 0x00]))

    def test_offsets_match_names(self) -> None:
        self.assertEqual(len(self.offs), len(NAMES))
        table = {o: n for o, n in self.rows}
        self.assertEqual([table[o] for o in self.offs], NAMES)


class InfoPositive(unittest.TestCase):
    """Positive (+) leg: the Compile Unit DIE tree verifies."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.info = samples["debug-info.bin"]
        cls.rows = audit_str(samples["debug-str.bin"])
        cls.subs = audit_info(cls.info, samples["debug-abbrev.bin"],
                              cls.rows)

    def test_regression_header_bytes(self) -> None:
        self.assertEqual(self.info[4:6], bytes([0x05, 0x00]))
        self.assertEqual(self.info[6], 1)
        self.assertEqual(self.info[7], 8)
        self.assertEqual(struct.unpack_from("<I", self.info, 8)[0], 0)
        self.assertEqual(self.info[12], 1)

    def test_decoded_subprograms(self) -> None:
        self.assertEqual(
            [(s["name"], s["low"], s["high"]) for s in self.subs],
            [(b"stg_ap_p", 0x1000, 0x1030),
             (b"stg_sel", 0x2000, 0x2010)])

    def test_decoded_children(self) -> None:
        self.assertEqual(self.subs[0]["blocks"], [(0x1000, 0x1018)])
        self.assertEqual(self.subs[0]["vars"],
                         [(b"stg_ap_closure", 0x3000)])
        self.assertEqual(self.subs[1]["vars"],
                         [(b"stg_sel_closure", 0x3010)])


class RnglistsPositive(unittest.TestCase):
    """Positive (+) leg: the range-list section verifies."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rng = gate_samples()["debug-rnglists.bin"]
        cls.base, cls.pairs = audit_rnglists(cls.rng)

    def test_regression_header_bytes(self) -> None:
        self.assertEqual(self.rng[4:6], bytes([0x05, 0x00]))
        self.assertEqual(self.rng[6], 8)
        self.assertEqual(self.rng[7], 0)
        self.assertEqual(struct.unpack_from("<I", self.rng, 8)[0], 0)
        self.assertEqual(self.rng[12], 0x05)
        self.assertEqual(struct.unpack_from("<Q", self.rng, 13)[0],
                         RNG_BASE)

    def test_decoded_pairs(self) -> None:
        self.assertEqual(self.base, RNG_BASE)
        self.assertEqual(self.pairs, RNG_PAIRS)


class ContainersPositive(unittest.TestCase):
    """Positive (+) leg: ELF/Mach-O/COFF samples embed the sections."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.samples = gate_samples()

    def test_elf_sections_match(self) -> None:
        secs = _elf_sections(self.samples["sample-elf-dwarf.o"])
        self.assertEqual(secs[b".debug_abbrev"],
                         self.samples["debug-abbrev.bin"])
        self.assertEqual(secs[b".debug_info"],
                         self.samples["debug-info.bin"])
        self.assertEqual(secs[b".debug_str"], self.samples["debug-str.bin"])
        self.assertEqual(secs[b".debug_str_offsets"],
                         self.samples["debug-str-offsets.bin"])
        self.assertEqual(secs[b".debug_rnglists"],
                         self.samples["debug-rnglists.bin"])

    def test_macho_sections_match(self) -> None:
        secs, syms = _macho_sections(self.samples["sample-macho-dwarf.o"])
        self.assertEqual(secs[b"__debug_abbrev"],
                         self.samples["debug-abbrev.bin"])
        self.assertEqual(secs[b"__debug_info"],
                         self.samples["debug-info.bin"])
        self.assertEqual(secs[b"__debug_str"], self.samples["debug-str.bin"])
        self.assertEqual(secs[b"__debug_str_offs"],
                         self.samples["debug-str-offsets.bin"])
        self.assertEqual(secs[b"__debug_rnglists"],
                         self.samples["debug-rnglists.bin"])
        self.assertEqual(syms, [(b"_stg_ap_p",)])

    def test_coff_sections_match(self) -> None:
        secs = _coff_sections(self.samples["sample-coff-dwarf.obj"])
        self.assertEqual(secs[b".debug_abbrev"],
                         self.samples["debug-abbrev.bin"])
        self.assertEqual(secs[b".debug_info"],
                         self.samples["debug-info.bin"])
        self.assertEqual(secs[b".debug_str"], self.samples["debug-str.bin"])
        self.assertEqual(secs[b".debug_str_offsets"],
                         self.samples["debug-str-offsets.bin"])
        self.assertEqual(secs[b".debug_rnglists"],
                         self.samples["debug-rnglists.bin"])


class DeterminismRegression(unittest.TestCase):
    def test_two_gate_runs_are_byte_identical(self) -> None:
        first = gate_samples()
        tmp = Path(tempfile.mkdtemp(prefix="imgdwsec-det-"))
        out = tmp / "emit2"
        _run_gate(_gate_exe, out)
        for name, content in first.items():
            self.assertEqual((out / name).read_bytes(), content,
                             "non-deterministic emission: " + name)


class AbbrevNegative(unittest.TestCase):
    """Negative (-) leg: corrupt abbrev tables are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.abbrev = gate_samples()["debug-abbrev.bin"]

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_abbrev(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .debug_abbrev silently accepted")

    def test_reject_nonzero_terminated(self) -> None:
        # Flipping the final @0@ code walks off the declaration end.
        bad = bytearray(self.abbrev)
        bad[-1] = 0xFF
        self.assertRejects(bytes(bad), "overrun")

    def test_reject_truncated_table(self) -> None:
        self.assertRejects(self.abbrev[:-8], "truncated")

    def test_reject_tampered_tag(self) -> None:
        self.assertRejects(_mut(self.abbrev, 1, 0x7F), "tag")

    def test_reject_trailing_byte(self) -> None:
        self.assertRejects(self.abbrev + b"\x00", "trailing bytes")


class InfoNegative(unittest.TestCase):
    """Negative (-) leg: corrupt Compile Units are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.info = samples["debug-info.bin"]
        cls.abbrev = samples["debug-abbrev.bin"]
        cls.rows = audit_str(samples["debug-str.bin"])

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_info(bs, self.abbrev, self.rows)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .debug_info silently accepted")

    def test_reject_truncated_unit_length(self) -> None:
        # A unit_length overshooting the input is a truncation.
        bad = _patch32le(self.info, 0, len(self.info) - 4 + 64)
        self.assertRejects(bad, "overruns input")

    def test_reject_illegal_unit_type(self) -> None:
        self.assertRejects(_mut(self.info, 6, 2), "DW_UT")

    def test_reject_wrong_address_size(self) -> None:
        self.assertRejects(_mut(self.info, 7, 4), "address size")

    def test_reject_truncated_die_body(self) -> None:
        # Cutting the DIE body with the original unit_length overruns.
        self.assertRejects(self.info[:-4], "overruns input")

    def test_reject_missing_child_terminator(self) -> None:
        # Flipping the final root-children @0@ code breaks the DIE walk.
        self.assertRejects(_mut(self.info, len(self.info) - 1, 0x02),
                           "children terminator")

    def test_reject_trailing_byte(self) -> None:
        self.assertRejects(self.info + b"\x00", "trailing bytes")


class StrOffsetsNegative(unittest.TestCase):
    """Negative (-) leg: corrupt str_offsets are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.offs = samples["debug-str-offsets.bin"]
        cls.rows = audit_str(samples["debug-str.bin"])

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_str_offsets(bs, self.rows)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .debug_str_offsets silently accepted")

    def test_reject_dangling_index(self) -> None:
        self.assertRejects(_patch32le(self.offs, 8, 0xFFFFFF), "dangling")

    def test_reject_bad_version(self) -> None:
        self.assertRejects(_mut(self.offs, 4, 0x04), "version")

    def test_reject_truncated_body(self) -> None:
        # Cutting the offset body with the original unit_length overruns.
        self.assertRejects(self.offs[:-4], "overruns input")

    def test_reject_trailing_byte(self) -> None:
        self.assertRejects(self.offs + b"\x00", "trailing bytes")


class RnglistsNegative(unittest.TestCase):
    """Negative (-) leg: corrupt range lists are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.rng = gate_samples()["debug-rnglists.bin"]

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_rnglists(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .debug_rnglists silently accepted")

    def _descending(self) -> bytes:
        body = (struct.pack("<H", 5) + bytes([8, 0]) + struct.pack("<I", 0)
                + bytes([0x05]) + struct.pack("<Q", RNG_BASE)
                + bytes([0x04, 0x30, 0x10, 0x00]))
        return struct.pack("<I", len(body)) + body

    def test_reject_non_ascending_pair(self) -> None:
        # start (0x30) > end (0x10): a non-ascending offset pair.
        self.assertRejects(self._descending(), "non-ascending")

    def test_reject_wrong_address_size(self) -> None:
        self.assertRejects(_mut(self.rng, 6, 4), "address size")

    def test_reject_truncated_body(self) -> None:
        self.assertRejects(self.rng[:-2], "overruns input")

    def test_reject_missing_terminator(self) -> None:
        # Flipping the end-of-list opcode walks off the list end.
        self.assertRejects(_mut(self.rng, len(self.rng) - 1, 0x04),
                           "overrun")

    def test_reject_trailing_byte(self) -> None:
        self.assertRejects(self.rng + b"\x00", "trailing bytes")


class StrNegative(unittest.TestCase):
    """Negative (-) leg: corrupt string tables are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.stable = gate_samples()["debug-str.bin"]

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_str(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .debug_str silently accepted")

    def test_reject_missing_leading_nul(self) -> None:
        self.assertRejects(_mut(self.stable, 0, 0x41), "leading NUL")

    def test_reject_truncated_table(self) -> None:
        self.assertRejects(self.stable[:-1], "null-terminator")

    def test_reject_reordered_table(self) -> None:
        rows = audit_str(self.stable)
        names = [n for _, n in rows]
        names[0], names[-1] = names[-1], names[0]
        bad = b"\x00" + b"".join(n + b"\x00" for n in names)
        self.assertRejects(bad, "sorted")


class ExternalTools(unittest.TestCase):
    """INV-QUAL-002: third-party verifiers run when installed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.samples = gate_samples()
        cls.tmp = Path(tempfile.mkdtemp(prefix="imgdwsec-ext-"))
        for name, content in cls.samples.items():
            (cls.tmp / name).write_bytes(content)

    def _tool(self, name: str):
        path = shutil.which(name)
        if path is None:
            self.skipTest("%s not on PATH: oracle deferred" % name)
        return path

    def test_dwarfdump_verify_elf(self) -> None:
        self._tool("llvm-dwarfdump")
        proc = subprocess.run(
            ["llvm-dwarfdump", "--verify", str(self.tmp / "sample-elf-dwarf.o")],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_dwarfdump_verify_macho(self) -> None:
        self._tool("llvm-dwarfdump")
        proc = subprocess.run(
            ["llvm-dwarfdump", "--verify",
             str(self.tmp / "sample-macho-dwarf.o")],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_dwarfdump_verify_coff(self) -> None:
        self._tool("llvm-dwarfdump")
        proc = subprocess.run(
            ["llvm-dwarfdump", "--verify",
             str(self.tmp / "sample-coff-dwarf.obj")],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)

    def test_dwarfdump_renders_die_tree(self) -> None:
        self._tool("llvm-dwarfdump")
        proc = subprocess.run(
            ["llvm-dwarfdump", "--debug-info",
             str(self.tmp / "sample-elf-dwarf.o")],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        for needle in ("DW_TAG_subprogram", "DW_TAG_variable", "stg_ap_p"):
            self.assertIn(needle, proc.stdout)

    def test_dsymutil_accepts_macho(self) -> None:
        self._tool("dsymutil")
        out = self.tmp / "sample.dSYM"
        proc = subprocess.run(
            ["dsymutil", str(self.tmp / "sample-macho-dwarf.o"),
             "-o", str(out)],
            stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
            timeout=180)
        self.assertEqual(proc.returncode, 0, proc.stdout + proc.stderr)
        dwarf = out / "Contents" / "Resources" / "DWARF" / "sample-macho-dwarf.o"
        self.assertTrue(dwarf.is_file(), "dSYM DWARF file missing")
        self.assertGreater(dwarf.stat().st_size, 0)


if __name__ == "__main__":
    unittest.main()
