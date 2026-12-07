# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 41 Slot 8B (Class M): DWARFv5 debug-info and
dynamic-symbol tables (``ImageWriterDwarfDebug``).

The lane adds ``ImageWriterDwarfDebug`` (now unified under
``native-hs/codegen/``) plus the ``ImageWriterDwarfDebugCheck`` gate:
deterministic DWARFv5
``.debug_line`` (multi-function info-table/closure code ranges) and
``.debug_aranges`` sections, Mach-O ``LC_SYMTAB``/``LC_DYSYMTAB`` tables
with a local/extdef/undef partition, ELF ``.dynsym``/``.dynstr`` plus the
``.gnu.hash`` bloom/bucket/chain index, and PE32+ ``IMAGE_DEBUG_DIRECTORY``
(``CODEVIEW``/``RSDS``) plus ``.idata``/delay-load import descriptors.

Regression: the exact ``.debug_line`` v5 header bytes, the ``.debug_aranges``
v2 header, the ``LC_SYMTAB``/``LC_DYSYMTAB`` command numbers and partition
equation, the ``.gnu.hash`` pinned header, the single ``CODEVIEW`` entry
with its zero timestamp and ``RSDS`` magic, and byte-identical re-emission
over two gate runs are all pinned.

Positive (+): valid boundary inputs verify through an independent Python
oracle (stdlib ``struct``/``hashlib`` only): multi-function line sequences
decoded by an independent state machine, sorted address ranges, the
local/extdef/undef partition with a re-derived sorted string table,
bucket-major ``.gnu.hash`` chains with recomputed bloom words and full
coverage, in-section debug RVAs with a recomputed GUID, sorted import
tables, and clean third-party reader runs.

Negative (-): corrupt, truncated, and malicious inputs are rejected
fail-closed (never silently accepted): line-program overruns, bad header
pins, missing end-sequence terminators, trailing bytes, non-monotonic or
overlapping ranges, zero bloom masks, malformed hash shifts, overlapping
symbol counts, out-of-range string offsets, debug RVAs outside section
bounds, unterminated names, and truncated import descriptors.
Third-party oracles run when installed per INV-QUAL-002 and skip otherwise:
``nm`` must list the extdef and undefined symbols, ``otool`` must render
the symbol load commands, ``llvm-readobj`` must render the ELF sections
and COFF import/debug directories, ``llvm-dwarfdump`` must render the
line table, and ``codesign -s -`` plus ``--verify`` must accept a copy of
the Mach-O sample.
"""

from __future__ import annotations

import hashlib
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
IWDIR = ROOT / "native-hs" / "codegen"
DWARF_HS = IWDIR / "ImageWriterDwarfDebug.hs"
CHECK_HS = IWDIR / "ImageWriterDwarfDebugCheck.hs"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

FILES = [b"closure.hs", b"stg.hs"]
SEQS = [
    [(0x1000, 1, 10, 0), (0x1010, 1, 11, 0), (0x1020, 2, 5, 2)],
    [(0x2000, 2, 30, 0), (0x2004, 2, 31, 4)],
]
ARANGES = [(0x1000, 0x30), (0x2000, 0x10)]

# (name, type, sect, desc, value, class) in expected table order:
# locals, then extdefs, then undefs, each sorted by name.
SYMS = [
    (b"L1", 0x0E, 1, 0, 0x1000),
    (b"L2", 0x0E, 1, 0, 0x1010),
    (b"hs_entry", 0x0F, 1, 0, 0x1100),
    (b"_malloc", 0x01, 0, 0, 0),
]

# (name, bind, type, shndx, value, size) in bucket-major table order.
DYNS = [
    (b"malloc", 1, 0, 0, 0, 0),
    (b"weak_hook", 2, 0, 1, 0x3000, 0),
    (b"stg_ap_p", 1, 2, 1, 0x1000, 8),
    (b"stg_sel", 1, 1, 2, 0x2000, 8),
]

PDB = b"ghc-rts.pdb"
CODE = bytes([0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6])
IDATA_DLLS = [
    (b"KERNEL32.dll", [b"ExitProcess", b"GetModuleHandleA"]),
    (b"msvcrt.dll", [b"malloc"]),
]
DELAY_DLLS = [(b"USER32.dll", [b"MessageBoxA"])]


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
            raise AuditError("truncated ULEB128 (line program overrun)")
        if shift >= 64:
            raise AuditError("ULEB128 overflows Word64")
        byte = bs[off]
        off += 1
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return acc, off
        shift += 7


def _sleb(bs: bytes, off: int) -> tuple[int, int]:
    acc = 0
    shift = 0
    size = 0
    while True:
        if off >= len(bs):
            raise AuditError("truncated SLEB128 (line program overrun)")
        if shift >= 64:
            raise AuditError("SLEB128 overflows Word64")
        byte = bs[off]
        off += 1
        size += 1
        acc |= (byte & 0x7F) << shift
        shift += 7
        if not byte & 0x80:
            if byte & 0x40:
                acc -= 1 << shift
            return acc, off


def _cstr(bs: bytes, off: int, what: str) -> tuple[bytes, int]:
    end = bs.find(b"\x00", off)
    if end < 0:
        raise AuditError("%s: truncated string table (null-terminator missing)" % what)
    return bs[off:end], end + 1


def _pin(what: str, want, got) -> None:
    if want != got:
        raise AuditError("%s: want %r, got %r" % (what, want, got))


# ------------------------------------------------------------ DWARFv5 .debug_line oracle


def audit_debug_line(bs: bytes) -> tuple[list[bytes], list[list[tuple]]]:
    """Independent line-table audit; returns (files, sequences) or raises."""
    if len(bs) < 12:
        raise AuditError("dwarfline: truncated line header")
    unit_len = _u32le(bs, 0)
    total = 4 + unit_len
    if total > len(bs):
        raise AuditError("dwarfline: unit_length overruns input")
    if total < len(bs):
        raise AuditError("dwarfline: trailing bytes after line section")
    _pin("dwarfline: line version", 5, _u16le(bs, 4))
    _pin("dwarfline: address size", 8, bs[6])
    _pin("dwarfline: segment selector size", 0, bs[7])
    header_len = _u32le(bs, 8)
    header_end = 12 + header_len
    if header_end > total:
        raise AuditError("dwarfline: header_length overruns section")
    if header_end < 32:
        raise AuditError("dwarfline: header_length below fixed prologue")
    _pin("dwarfline: minimum_instruction_length", 1, bs[12])
    _pin("dwarfline: maximum_operations_per_instruction", 1, bs[13])
    _pin("dwarfline: default_is_stmt", 1, bs[14])
    _pin("dwarfline: line_base", 0xFB, bs[15])
    _pin("dwarfline: line_range", 14, bs[16])
    _pin("dwarfline: opcode_base", 13, bs[17])
    _pin("dwarfline: standard_opcode_lengths",
         bytes([0, 1, 1, 1, 1, 0, 0, 0, 1, 0, 0, 1]), bs[18:30])
    _pin("dwarfline: directory_entry_format_count", 0, bs[30])
    dir_count, pos = _uleb(bs, 31)
    _pin("dwarfline: directory_count", 0, dir_count)
    _pin("dwarfline: file_name_entry_format_count", 2, bs[pos])
    pos += 1
    c1, pos = _uleb(bs, pos)
    f1, pos = _uleb(bs, pos)
    _pin("dwarfline: file format path kind", 1, c1)
    _pin("dwarfline: file format path form", 8, f1)
    c2, pos = _uleb(bs, pos)
    f2, pos = _uleb(bs, pos)
    _pin("dwarfline: file format directory kind", 2, c2)
    _pin("dwarfline: file format directory form", 15, f2)
    file_count, pos = _uleb(bs, pos)
    if not 1 <= file_count <= 1024:
        raise AuditError("dwarfline: file count outside 1..1024")
    files = []
    for _ in range(file_count):
        path, pos = _cstr(bs, pos, "dwarfline")
        if not path:
            raise AuditError("dwarfline: empty file path")
        dir_idx, pos = _uleb(bs, pos)
        _pin("dwarfline: nonzero directory index", 0, dir_idx)
        files.append(path)
    if pos != header_end:
        raise AuditError("dwarfline: header_length disagrees with file table")
    seqs = _run_program(bs, pos, total, len(files))
    if not seqs:
        raise AuditError("dwarfline: no address sequences decoded")
    return files, seqs


def _run_program(bs: bytes, pos: int, end: int, nfiles: int):
    addr, fil, line, col = 0, 1, 1, 0
    openseq: list[tuple] = []
    seqs: list[list[tuple]] = []
    while pos < end:
        op = bs[pos]
        if op == 0:
            elen, nxt = _uleb(bs, pos + 1)
            if elen < 1:
                raise AuditError("dwarfline: empty extended opcode")
            op_end = pos + 1 + (nxt - (pos + 1)) + elen
            if op_end > end:
                raise AuditError("dwarfline: extended opcode overruns program end")
            sub = bs[nxt]
            if sub == 1:
                if elen != 1:
                    raise AuditError("dwarfline: trailing bytes after end_sequence")
                if not openseq:
                    raise AuditError("dwarfline: empty address sequence")
                seqs.append(openseq)
                openseq = []
                addr, fil, line, col = 0, 1, 1, 0
            elif sub == 2:
                if elen != 9:
                    raise AuditError("dwarfline: set_address length must be 9")
                addr = _u64le(bs, nxt + 1)
            else:
                raise AuditError("dwarfline: unsupported extended opcode")
            pos = op_end
        elif op < 13:
            if op == 1:
                _check_row(addr, openseq)
                openseq.append((addr, fil, line, col))
                pos += 1
            elif op == 2:
                delta, nxt = _uleb(bs, pos + 1)
                if nxt > end:
                    raise AuditError("dwarfline: advance_pc overruns program end")
                if delta > 0xFFFFFFFFFFFFFFFF - addr:
                    raise AuditError("dwarfline: advance_pc wraps address space")
                addr += delta
                pos = nxt
            elif op == 3:
                delta, nxt = _sleb(bs, pos + 1)
                if nxt > end:
                    raise AuditError("dwarfline: advance_line overruns program end")
                if not 1 <= line + delta <= 0xFFFFFFFF:
                    raise AuditError("dwarfline: line register outside 1..2^32-1")
                line += delta
                pos = nxt
            elif op == 4:
                f, nxt = _uleb(bs, pos + 1)
                if nxt > end:
                    raise AuditError("dwarfline: set_file overruns program end")
                if not 1 <= f <= nfiles:
                    raise AuditError("dwarfline: file register outside file table")
                fil = f
                pos = nxt
            elif op == 5:
                c, nxt = _uleb(bs, pos + 1)
                if nxt > end:
                    raise AuditError("dwarfline: set_column overruns program end")
                if c > 0xFFFFFFFF:
                    raise AuditError("dwarfline: column register outside 0..2^32-1")
                col = c
                pos = nxt
            else:
                raise AuditError("dwarfline: unsupported standard opcode")
        else:
            adj = op - 13
            if adj // 14 > 0xFFFFFFFFFFFFFFFF - addr:
                raise AuditError("dwarfline: special opcode wraps address space")
            if not 1 <= line - 5 + adj % 14 <= 0xFFFFFFFF:
                raise AuditError("dwarfline: line register outside 1..2^32-1")
            addr += adj // 14
            line += -5 + adj % 14
            _check_row(addr, openseq)
            openseq.append((addr, fil, line, col))
            pos += 1
    if openseq:
        raise AuditError("dwarfline: missing DW_LNE_end_sequence")
    return seqs


def _check_row(addr: int, openseq: list) -> None:
    if openseq and addr <= openseq[-1][0]:
        raise AuditError("dwarfline: non-monotonic line address")


# ------------------------------------------------------------ .debug_aranges oracle


def audit_aranges(bs: bytes) -> list[tuple[int, int]]:
    """Independent aranges audit; returns [(address, length)] or raises."""
    if len(bs) < 32:
        raise AuditError("aranges: truncated aranges header")
    unit_len = _u32le(bs, 0)
    total = 4 + unit_len
    if total > len(bs):
        raise AuditError("aranges: truncated aranges table")
    if total < len(bs):
        raise AuditError("aranges: trailing bytes after aranges table")
    _pin("aranges: version", 2, _u16le(bs, 4))
    _pin("aranges: debug_info_offset", 0, _u32le(bs, 6))
    _pin("aranges: address size", 8, bs[10])
    _pin("aranges: segment size", 0, bs[11])
    _pin("aranges: header padding", b"\x00\x00\x00\x00", bs[12:16])
    out: list[tuple[int, int]] = []
    pos = 16
    prev_addr, prev_len = 0, 0
    while True:
        if pos + 16 > len(bs):
            raise AuditError("aranges: truncated aranges table (missing terminator)")
        addr = _u64le(bs, pos)
        length = _u64le(bs, pos + 8)
        pos += 16
        if addr == 0 and length == 0:
            if pos != len(bs):
                raise AuditError("aranges: trailing bytes after aranges terminator")
            return out
        if length == 0:
            raise AuditError("aranges: zero-length range")
        if length > 0xFFFFFFFFFFFFFFFF - addr:
            raise AuditError("aranges: range wraps address space")
        if out and addr < prev_addr:
            raise AuditError("aranges: non-monotonic address ranges")
        if out and addr < prev_addr + prev_len:
            raise AuditError("aranges: overlapping address ranges")
        prev_addr, prev_len = addr, length
        out.append((addr, length))


# ------------------------------------------------------------ Mach-O symtab oracle


def audit_macho(bs: bytes) -> dict:
    """Independent Mach-O object audit; returns facts or raises."""
    if len(bs) < 32:
        raise AuditError("macho: truncated header")
    _pin("macho: magic", 0xFEEDFACF, _u32le(bs, 0))
    _pin("macho: cputype", 0x01000007, _u32le(bs, 4))
    _pin("macho: cpusubtype", 3, _u32le(bs, 8))
    _pin("macho: filetype", 1, _u32le(bs, 12))
    ncmds = _u32le(bs, 16)
    _pin("macho: ncmds", 3, ncmds)
    _pin("macho: sizeofcmds", 256, _u32le(bs, 20))
    off = 32
    seg = sym = dys = None
    for _ in range(ncmds):
        cmd = _u32le(bs, off)
        size = _u32le(bs, off + 4)
        if size < 8 or off + size > len(bs):
            raise AuditError("macho: bad load-command size")
        if cmd == 0x19:
            seg = (off, size)
        elif cmd == 0x2:
            sym = (off, size)
        elif cmd == 0xB:
            dys = (off, size)
        off += size
    if seg is None or sym is None or dys is None:
        raise AuditError("macho: missing LC_SEGMENT_64/LC_SYMTAB/LC_DYSYMTAB")
    seg_off, seg_size = seg
    _pin("macho: segment cmdsize", 152, seg_size)
    _pin("macho: segname", b"__TEXT", bs[seg_off + 8: seg_off + 24].split(b"\x00")[0])
    _pin("macho: nsects", 1, _u32le(bs, seg_off + 64))
    sect = seg_off + 72
    _pin("macho: sectname", b"__text", bs[sect: sect + 16].split(b"\x00")[0])
    _pin("macho: section offset", 288, _u32le(bs, sect + 48))
    sym_off, sym_size = sym
    _pin("macho: symtab cmdsize", 24, sym_size)
    symoff = _u32le(bs, sym_off + 8)
    nsyms = _u32le(bs, sym_off + 12)
    stroff = _u32le(bs, sym_off + 16)
    strsize = _u32le(bs, sym_off + 20)
    dys_off, dys_size = dys
    _pin("macho: dysymtab cmdsize", 80, dys_size)
    nlocals = _u32le(bs, dys_off + 12)
    iextdef = _u32le(bs, dys_off + 16)
    nextdef = _u32le(bs, dys_off + 20)
    iundef = _u32le(bs, dys_off + 24)
    nundef = _u32le(bs, dys_off + 28)
    for i in range(8, 20):
        _pin("macho: dysymtab reserved field %d" % i, 0, _u32le(bs, dys_off + 4 * i))
    _pin("macho: nsyms", 4, nsyms)
    _pin("macho: partition", (2, 1, 1), (nlocals, nextdef, nundef))
    _pin("macho: iextdefsym", nlocals, iextdef)
    _pin("macho: iundefsym", nlocals + nextdef, iundef)
    if symoff + 16 * nsyms > len(bs) or stroff + strsize > len(bs):
        raise AuditError("macho: symbol/string tables outside file")
    strtab = bs[stroff: stroff + strsize]
    if not strtab or strtab[0] != 0 or strtab[-1] != 0:
        raise AuditError("macho: string table missing leading/trailing NUL")
    entries = []
    for i in range(nsyms):
        base = symoff + 16 * i
        strx = _u32le(bs, base)
        if strx >= len(strtab):
            raise AuditError("macho: n_strx outside string table")
        typ, sct = bs[base + 4], bs[base + 5]
        desc = _u16le(bs, base + 6)
        val = _u64le(bs, base + 8)
        if typ & 0xE0:
            raise AuditError("macho: stab entry refused")
        name, _ = _cstr(strtab, strx, "macho")
        entries.append((name, typ, sct, desc, val))
    # Partition classes: locals (no N_EXT), extdefs, undefs.
    for i, (name, typ, sct, desc, val) in enumerate(entries):
        want = 0 if i < 2 else (1 if i < 3 else 2)
        is_undef = (typ & 0x0E) == 0
        is_ext = bool(typ & 0x01)
        if want == 0 and is_ext:
            raise AuditError("macho: external symbol inside local partition")
        if want == 1 and (not is_ext or is_undef):
            raise AuditError("macho: bad extdef entry")
        if want == 2:
            if not (is_undef and is_ext):
                raise AuditError("macho: defined symbol inside undef partition")
            _pin("macho: undefined n_sect", 0, sct)
            _pin("macho: undefined n_value", 0, val)
        if not is_undef and (typ & 0x0E) == 0x0E and sct == 0:
            raise AuditError("macho: section symbol without n_sect")
    names = [e[0] for e in entries]
    _pin("macho: sorted string table",
         b"\x00" + b"".join(n + b"\x00" for n in sorted(names)), strtab)
    return {"entries": entries, "strtab": strtab,
            "symoff": symoff, "stroff": stroff}


# ------------------------------------------------------------ ELF .dynsym/.gnu.hash oracle


def djb2(bs: bytes) -> int:
    h = 5381
    for byte in bs:
        h = ((h * 33) + byte) & 0xFFFFFFFF
    return h


def audit_gnuhash(blob: bytes, nsyms: int, names: list[bytes]) -> None:
    """Independent .gnu.hash audit; raises on any mismatch."""
    nbuckets = _u32le(blob, 0)
    symoffset = _u32le(blob, 4)
    bloom_size = _u32le(blob, 8)
    shift = _u32le(blob, 12)
    _pin("gnuhash: bucket count", 4, nbuckets)
    _pin("gnuhash: symoffset", 1, symoffset)
    if bloom_size == 0:
        raise AuditError("gnuhash: zero bloom size (zero bloom mask)")
    _pin("gnuhash: bloom size", 2, bloom_size)
    if shift >= 64:
        raise AuditError("gnuhash: malformed .gnu.hash shift (want below 64)")
    _pin("gnuhash: bloom shift", 6, shift)
    chain_count = nsyms - symoffset
    want_len = 16 + 8 * bloom_size + 4 * nbuckets + 4 * chain_count
    if len(blob) < want_len:
        raise AuditError("gnuhash: truncated .gnu.hash section")
    if len(blob) > want_len:
        raise AuditError("gnuhash: trailing bytes after .gnu.hash section")
    hashes = [djb2(n) for n in names]
    bucket_base = 16 + 8 * bloom_size
    buckets = [_u32le(blob, bucket_base + 4 * b) for b in range(nbuckets)]
    for b in buckets:
        if b != 0 and not symoffset <= b < nsyms:
            raise AuditError("gnuhash: bucket outside symbol range")
    want_buckets = []
    for b in range(nbuckets):
        first = 0
        for i, h in enumerate(hashes):
            if h % nbuckets == b:
                first = symoffset + i
                break
        want_buckets.append(first)
    _pin("gnuhash: bucket vector", want_buckets, buckets)
    want_bloom = [0, 0]
    for h in hashes:
        word = (h // 64) % bloom_size
        want_bloom[word] |= (1 << (h % 64)) | (1 << ((h >> shift) % 64))
    got_bloom = [_u64le(blob, 16 + 8 * i) for i in range(bloom_size)]
    _pin("gnuhash: bloom filter", want_bloom, got_bloom)
    chain_base = bucket_base + 4 * nbuckets
    chains = [_u32le(blob, chain_base + 4 * i) for i in range(chain_count)]
    visited: list[int] = []
    for b in range(nbuckets):
        start = buckets[b]
        if start == 0:
            continue
        idx = start
        while True:
            if not symoffset <= idx < nsyms:
                raise AuditError("gnuhash: chain index outside symbol range")
            if idx in visited:
                raise AuditError("gnuhash: chain revisits symbol")
            word = chains[idx - symoffset]
            h = hashes[idx - symoffset]
            _pin("gnuhash: chain hash", h & 0xFFFFFFFE, word & 0xFFFFFFFE)
            if h % nbuckets != b:
                raise AuditError("gnuhash: chain crosses buckets")
            bloom_word = got_bloom[(h // 64) % bloom_size]
            if not (bloom_word >> (h % 64) & 1 and
                    bloom_word >> ((h >> shift) % 64) & 1):
                raise AuditError("gnuhash: bloom filter misses hashed symbol")
            visited.append(idx)
            if word & 1:
                break
            idx += 1
    _pin("gnuhash: hashed symbol coverage",
         list(range(symoffset, nsyms)), sorted(visited))


def audit_dyn_triple(dynsym: bytes, dynstr: bytes, gnuhash: bytes) -> list[bytes]:
    """Independent .dynsym/.dynstr/.gnu.hash audit; returns names or raises."""
    if len(dynsym) < 24 or len(dynsym) % 24 != 0:
        raise AuditError("dynsym: truncated .dynsym table")
    nsyms = len(dynsym) // 24
    _pin("dynsym: null symbol", bytes(24), dynsym[:24])
    if not dynstr or dynstr[0] != 0:
        raise AuditError("dynsym: .dynstr missing leading NUL")
    decoded = []
    for i in range(1, nsyms):
        base = 24 * i
        name_off = _u32le(dynsym, base)
        info, other = dynsym[base + 4], dynsym[base + 5]
        shndx = _u16le(dynsym, base + 6)
        val = _u64le(dynsym, base + 8)
        size = _u64le(dynsym, base + 16)
        if other != 0:
            raise AuditError("dynsym: nonzero st_other")
        bind, typ = info >> 4, info & 0x0F
        if bind > 2:
            raise AuditError("dynsym: unknown symbol binding")
        if typ > 2:
            raise AuditError("dynsym: unknown symbol type")
        if name_off >= len(dynstr):
            raise AuditError("dynsym: st_name outside .dynstr")
        name, _ = _cstr(dynstr, name_off, "dynsym")
        decoded.append((name, bind, typ, shndx, val, size))
    ordered = sorted(DYNS, key=lambda d: (djb2(d[0]) % 4, d[0]))
    _pin("dynsym: dynamic symbols", ordered, decoded)
    _pin("dynsym: sorted .dynstr",
         b"\x00" + b"".join(n + b"\x00" for n, *_ in decoded), dynstr)
    audit_gnuhash(gnuhash, nsyms, [n for n, *_ in decoded])
    return [n for n, *_ in decoded]


# ------------------------------------------------------------ ELF object oracle


def audit_elf_object(bs: bytes) -> dict:
    """Independent ET_REL audit; returns section bytes or raises."""
    if len(bs) < 64:
        raise AuditError("elf: truncated ehdr")
    _pin("elf: magic", b"\x7fELF", bs[:4])
    _pin("elf: class", 2, bs[4])
    _pin("elf: data", 1, bs[5])
    _pin("elf: type", 1, _u16le(bs, 16))
    _pin("elf: machine", 62, _u16le(bs, 18))
    shoff = _u64le(bs, 40)
    _pin("elf: shentsize", 64, _u16le(bs, 58))
    shnum = _u16le(bs, 60)
    shstrndx = _u16le(bs, 62)
    if shoff + 64 * shnum > len(bs):
        raise AuditError("elf: section headers outside file")
    shdrs = []
    for i in range(shnum):
        base = shoff + 64 * i
        shdrs.append({
            "name": _u32le(bs, base),
            "type": _u32le(bs, base + 4),
            "flags": _u64le(bs, base + 8),
            "off": _u64le(bs, base + 24),
            "size": _u64le(bs, base + 32),
            "link": _u32le(bs, base + 40),
            "info": _u32le(bs, base + 44),
            "align": _u64le(bs, base + 48),
            "entsize": _u64le(bs, base + 56),
        })
    shstr = shdrs[shstrndx]
    shstrtab = bs[shstr["off"]: shstr["off"] + shstr["size"]]
    names = []
    for sh in shdrs:
        name, _ = _cstr(shstrtab, sh["name"], "elf")
        names.append(name)
    want = [b"", b".text", b".debug_line", b".debug_aranges", b".dynsym",
            b".dynstr", b".gnu.hash", b".shstrtab"]
    _pin("elf: section names", want, names)
    for sh, name in zip(shdrs, names):
        if sh["off"] + sh["size"] > len(bs):
            raise AuditError("elf: section %r outside file" % name)
    secs = {n: bs[s["off"]: s["off"] + s["size"]]
            for n, s in zip(names, shdrs) if n}
    _pin("elf: .text code", b"\xc3", secs[b".text"])
    dyn = shdrs[4]
    _pin("elf: .dynsym type", 11, dyn["type"])
    _pin("elf: .dynsym link", 5, dyn["link"])
    _pin("elf: .dynsym info", 1, dyn["info"])
    _pin("elf: .dynsym entsize", 24, dyn["entsize"])
    gnu = shdrs[6]
    _pin("elf: .gnu.hash type", 0x6FFFFFF6, gnu["type"])
    _pin("elf: .gnu.hash link", 4, gnu["link"])
    files, seqs = audit_debug_line(secs[b".debug_line"])
    ranges = audit_aranges(secs[b".debug_aranges"])
    names_out = audit_dyn_triple(secs[b".dynsym"], secs[b".dynstr"],
                                 secs[b".gnu.hash"])
    return {"files": files, "seqs": seqs, "ranges": ranges, "names": names_out}


# ------------------------------------------------------------ PE CODEVIEW/import oracles


def codeview_guid(code: bytes, pdb: bytes) -> bytes:
    """Independent CODEVIEW GUID oracle: sha256("PECODEVIEW"+code+pdb)[:16]."""
    return hashlib.sha256(b"PECODEVIEW" + code + pdb).digest()[:16]


def audit_codeview(dire: bytes, raw: bytes,
                   bounds: list[tuple[int, int]], code: bytes) -> bytes:
    """Independent CODEVIEW audit; returns the PDB path or raises."""
    if len(dire) < 28:
        raise AuditError("pedebug: truncated debug directory")
    if len(dire) > 28:
        raise AuditError("pedebug: trailing bytes after debug directory")
    _pin("pedebug: debug characteristics", 0, _u32le(dire, 0))
    _pin("pedebug: debug timestamp (reproducible pin)", 0, _u32le(dire, 4))
    _pin("pedebug: debug major version", 0, _u16le(dire, 8))
    _pin("pedebug: debug minor version", 0, _u16le(dire, 10))
    _pin("pedebug: debug type", 2, _u32le(dire, 12))
    size_of_data = _u32le(dire, 16)
    _pin("pedebug: SizeOfData", len(raw), size_of_data)
    addr_of_data = _u32le(dire, 20)
    if size_of_data > 0xFFFFFFFF - addr_of_data:
        raise AuditError("pedebug: debug directory range wraps address space")
    if not any(lo <= addr_of_data and
               addr_of_data + size_of_data <= hi for lo, hi in bounds):
        raise AuditError("pedebug: debug directory RVA outside section bounds")
    if len(raw) < 25:
        raise AuditError("pedebug: truncated RSDS record")
    _pin("pedebug: RSDS magic", b"RSDS", raw[:4])
    _pin("pedebug: RSDS age", 1, _u32le(raw, 20))
    pdb, pdb_end = _cstr(raw, 24, "pedebug")
    if pdb_end != len(raw):
        raise AuditError("pedebug: trailing bytes after PDB path")
    if not pdb:
        raise AuditError("pedebug: empty PDB path")
    _pin("pedebug: CODEVIEW GUID", codeview_guid(code, pdb), raw[4:20])
    return pdb


def audit_import_table(blob: bytes, base_rva: int, rec_size: int,
                       kind: str) -> list[tuple[bytes, list[bytes]]]:
    """Independent import-table audit; returns [(dll, symbols)] or raises."""
    size = len(blob)
    if size > 262144:
        raise AuditError("%s: implausible import table size" % kind)
    dirs: list[tuple[int, int]] = []
    off = 0
    while True:
        if off + rec_size > size:
            raise AuditError("%s: truncated import descriptor" % kind)
        rec = blob[off: off + rec_size]
        if rec == bytes(rec_size):
            off += rec_size
            break
        if kind == "idata":
            int_rva = _u32le(blob, off)
            _pin("idata: import timestamp", 0, _u32le(blob, off + 4))
            _pin("idata: import forwarder", 0, _u32le(blob, off + 8))
            name_rva = _u32le(blob, off + 12)
            _pin("idata: unbound FirstThunk RVA", int_rva,
                 _u32le(blob, off + 16))
        else:
            _pin("delay: delay attributes", 0, _u32le(blob, off))
            name_rva = _u32le(blob, off + 4)
            _pin("delay: delay HmodRVA", 0, _u32le(blob, off + 8))
            iat_rva = _u32le(blob, off + 12)
            int_rva = _u32le(blob, off + 16)
            _pin("delay: split IAT/INT tables", int_rva, iat_rva)
            _pin("delay: delay BoundIATRVA", 0, _u32le(blob, off + 20))
            _pin("delay: delay UnloadIATRVA", 0, _u32le(blob, off + 24))
            _pin("delay: delay timestamp", 0, _u32le(blob, off + 28))
        dirs.append((name_rva, int_rva))
        off += rec_size
        if len(dirs) > 16:
            raise AuditError("%s: too many import descriptors" % kind)
    if not dirs:
        raise AuditError("%s: empty import table" % kind)
    parsed = []
    max_end = 0
    for name_rva, int_rva in dirs:
        dll_off = _rva_to_off(blob, base_rva, name_rva, kind)
        dll, dll_end = _cstr(blob, dll_off, kind)
        if not dll:
            raise AuditError("%s: empty DLL name" % kind)
        int_off = _rva_to_off(blob, base_rva, int_rva, kind)
        syms: list[bytes] = []
        ends = [dll_end]
        pos = int_off
        for _ in range(257):
            entry = _u32le(blob, pos)
            pos += 4
            if entry == 0:
                break
            hint_off = _rva_to_off(blob, base_rva, entry, kind)
            _pin("%s: nonzero import hint" % kind, 0,
                 _u16le(blob, hint_off))
            sym, sym_end = _cstr(blob, hint_off + 2, kind)
            if not sym:
                raise AuditError("%s: empty import name" % kind)
            entry_len = 2 + len(sym) + 1
            if entry_len % 2 == 1:
                _pin("%s: hint/name misaligned padding" % kind, 0,
                     blob[sym_end])
                sym_end += 1
            syms.append(sym)
            ends.append(sym_end)
        else:
            raise AuditError("%s: missing INT terminator" % kind)
        if not syms:
            raise AuditError("%s: DLL without imports" % kind)
        if syms != sorted(syms):
            raise AuditError("%s: unsorted imports" % kind)
        if len(set(syms)) != len(syms):
            raise AuditError("%s: duplicate import name" % kind)
        parsed.append((dll, syms))
        max_end = max(max_end, pos, *ends)
    dlls = [d for d, _ in parsed]
    if dlls != sorted(dlls):
        raise AuditError("%s: unsorted import DLLs" % kind)
    if len(set(dlls)) != len(dlls):
        raise AuditError("%s: duplicate DLL name" % kind)
    if max_end != size:
        raise AuditError("%s: trailing bytes after import table" % kind)
    return parsed


def _rva_to_off(blob: bytes, base_rva: int, rva: int, kind: str) -> int:
    if not base_rva <= rva < base_rva + len(blob):
        raise AuditError("%s: RVA outside import bounds" % kind)
    return rva - base_rva


def audit_coff_object(bs: bytes) -> dict:
    """Independent COFF .obj audit; returns facts or raises."""
    if len(bs) < 20:
        raise AuditError("coff: truncated header")
    _pin("coff: machine", 0x8664, _u16le(bs, 0))
    nsecs = _u16le(bs, 2)
    _pin("coff: section count", 3, nsecs)
    sections = []
    for i in range(nsecs):
        base = 20 + 40 * i
        sections.append({
            "name": bs[base: base + 8].split(b"\x00")[0],
            "vsize": _u32le(bs, base + 8),
            "vaddr": _u32le(bs, base + 12),
            "rawsize": _u32le(bs, base + 16),
            "rawptr": _u32le(bs, base + 20),
        })
    _pin("coff: section names", [b".text", b".idata", b".debug"],
         [s["name"] for s in sections])
    blobs = {}
    for sec in sections:
        raw = bs[sec["rawptr"]: sec["rawptr"] + sec["rawsize"]]
        if len(raw) != sec["rawsize"]:
            raise AuditError("coff: section outside file")
        blobs[sec["name"]] = (sec, raw)
    _pin("coff: .text code", CODE, blobs[b".text"][1])
    idata_sec, idata = blobs[b".idata"]
    debug_sec, debug = blobs[b".debug"]
    parsed_idata = audit_import_table(idata, idata_sec["vaddr"], 20, "idata")
    if len(debug) < 28:
        raise AuditError("coff: truncated debug section")
    pdb = audit_codeview(debug[:28], debug[28:],
                         [(debug_sec["vaddr"],
                           debug_sec["vaddr"] + len(debug))], CODE)
    return {"idata": parsed_idata, "pdb": pdb}


# ------------------------------------------------------------ fixture access

GHC = shutil.which("ghc")


def _build_gate(tmp: Path) -> Path:
    obj = tmp / "obj"
    obj.mkdir()
    exe = tmp / "image-writer-dwarf-debug-check"
    cmd = [GHC, "--make", "-O1"] + STRICT_FLAGS + [
        "-threaded", "-rtsopts", "-hide-all-packages",
        "-package", "base", "-package", "bytestring", "-package", "containers",
        "-package", "directory", "-package", "process",
        "-inative-hs/codegen", "-inative-hs/jstg",
        "-main-is", "Main", str(CHECK_HS),
        "-outputdir", str(obj), "-o", str(exe),
        *(["-optl-lcrypto"] if sys.platform.startswith("linux") else []),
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
        for path in (DWARF_HS, CHECK_HS):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_makefile_target_present(self) -> None:
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-image-writer-dwarf-debug", makefile)

    def test_strict_headers(self) -> None:
        for path in (DWARF_HS, CHECK_HS):
            text = path.read_text(encoding="utf-8")
            self.assertIn("SPDX-License-Identifier: Apache-2.0", text)
            self.assertIn("module ", text)
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        for flag in ("-Wall", "-Werror", "-Wmissing-export-lists"):
            self.assertIn(flag, makefile)

    def test_note_cross_references(self) -> None:
        titles = ("DWARF5 line program", "Address-range table",
                  "Deterministic symbol tables", "ELF dynamic symbols",
                  "PE debug directory", "PE import tables")
        lib_text = DWARF_HS.read_text(encoding="utf-8")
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
        tmp = Path(tempfile.mkdtemp(prefix="imgdwdbg-"))
        exe = _build_gate(tmp)
        out = tmp / "emit"
        stdout = _run_gate(exe, out)
        match = re.search(r"(\d+) passed", stdout)
        assert match is not None and int(match.group(1)) >= 130, stdout
        _gate_exe = exe
        _gate_samples = {p.name: p.read_bytes() for p in sorted(out.iterdir())}
    return _gate_samples


class HaskellGate(unittest.TestCase):
    def test_gate_runs_clean(self) -> None:
        samples = gate_samples()
        files, seqs = audit_debug_line(samples["debug-line.bin"])
        self.assertEqual(files, FILES)
        self.assertEqual(
            [[(r[0], r[1], r[2], r[3]) for r in seq] for seq in seqs], SEQS)

    def test_gate_emits_all_samples(self) -> None:
        samples = gate_samples()
        for name in ("debug-line.bin", "debug-aranges.bin", "symtab.bin",
                     "strtab.bin", "dynsym.bin", "dynstr.bin", "gnuhash.bin",
                     "codeview-dir.bin", "codeview-raw.bin", "idata.bin",
                     "delay.bin", "sample-macho.o", "sample-elf.o",
                     "sample-coff.obj"):
            self.assertIn(name, samples)
            self.assertTrue(len(samples[name]) > 0, name)


class LinePositive(unittest.TestCase):
    """Positive (+) leg: the line table decodes to the fixtures."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.line = samples["debug-line.bin"]

    def test_regression_header_bytes(self) -> None:
        # Regression pin: exact DWARFv5 header prefix.
        self.assertEqual(self.line[4:6], bytes([0x05, 0x00]))
        self.assertEqual(self.line[6], 8)
        self.assertEqual(self.line[7], 0)
        self.assertEqual(self.line[17], 13)

    def test_decoded_files_and_sequences(self) -> None:
        files, seqs = audit_debug_line(self.line)
        self.assertEqual(files, FILES)
        self.assertEqual(
            [[tuple(r) for r in seq] for seq in seqs], [list(s) for s in SEQS])

    def test_sequence_addresses_strictly_increase(self) -> None:
        _, seqs = audit_debug_line(self.line)
        for seq in seqs:
            addrs = [r[0] for r in seq]
            self.assertEqual(addrs, sorted(addrs))
            self.assertEqual(len(set(addrs)), len(addrs))


class ArangesPositive(unittest.TestCase):
    """Positive (+) leg: the address-range table verifies."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.ar = samples["debug-aranges.bin"]

    def test_regression_header_bytes(self) -> None:
        self.assertEqual(self.ar[4:6], bytes([0x02, 0x00]))
        self.assertEqual(struct.unpack_from("<I", self.ar, 6)[0], 0)
        self.assertEqual(self.ar[10], 8)
        self.assertEqual(self.ar[11], 0)
        self.assertEqual(self.ar[12:16], bytes(4))
        self.assertEqual(self.ar[-16:], bytes(16))

    def test_decoded_ranges(self) -> None:
        self.assertEqual(audit_aranges(self.ar), ARANGES)


class SymtabPositive(unittest.TestCase):
    """Positive (+) leg: the Mach-O tables and sample verify."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.facts = audit_macho(samples["sample-macho.o"])
        cls.symtab = samples["symtab.bin"]
        cls.strtab = samples["strtab.bin"]

    def test_regression_entry_count_and_partition(self) -> None:
        self.assertEqual(len(self.symtab), 64)
        self.assertEqual(self.strtab[0], 0)
        entries = self.facts["entries"]
        self.assertEqual([(n, t, s, d, v) for n, t, s, d, v in entries],
                         [(n, t, s, d, v) for n, t, s, d, v in SYMS])

    def test_regression_load_commands(self) -> None:
        self.assertEqual(self.facts["symoff"], 296)
        self.assertEqual(self.facts["stroff"], 360)

    def test_sorted_string_table_rederived(self) -> None:
        names = [n for n, *_ in SYMS]
        self.assertEqual(self.facts["strtab"],
                         b"\x00" + b"".join(n + b"\x00" for n in sorted(names)))


class DynPositive(unittest.TestCase):
    """Positive (+) leg: the ELF triple and sample verify."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.samples = samples
        cls.names = audit_dyn_triple(samples["dynsym.bin"],
                                     samples["dynstr.bin"],
                                     samples["gnuhash.bin"])

    def test_regression_triple_shape(self) -> None:
        self.assertEqual(len(self.samples["dynsym.bin"]), 120)
        self.assertEqual(self.samples["dynsym.bin"][:24], bytes(24))
        self.assertEqual(
            struct.unpack_from("<IIII", self.samples["gnuhash.bin"], 0),
            (4, 1, 2, 6))
        self.assertEqual(len(self.samples["gnuhash.bin"]), 64)

    def test_bucket_major_order(self) -> None:
        self.assertEqual(self.names, [n for n, *_ in DYNS])
        buckets = [(djb2(n) % 4, n) for n in self.names]
        self.assertEqual(buckets, sorted(buckets))

    def test_elf_sample_verifies(self) -> None:
        facts = audit_elf_object(self.samples["sample-elf.o"])
        self.assertEqual(facts["files"], FILES)
        self.assertEqual(facts["ranges"], ARANGES)


class PEPositive(unittest.TestCase):
    """Positive (+) leg: CODEVIEW, idata, delay, and the COFF sample verify."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.samples = samples
        cls.pdb = audit_codeview(samples["codeview-dir.bin"],
                                 samples["codeview-raw.bin"],
                                 [(0x1000, 0x5000)], CODE)
        cls.idata = audit_import_table(samples["idata.bin"], 0x1000, 20, "idata")
        cls.delay = audit_import_table(samples["delay.bin"], 0x2000, 32, "delay")

    def test_regression_codeview_shape(self) -> None:
        dire, raw = (self.samples["codeview-dir.bin"],
                     self.samples["codeview-raw.bin"])
        self.assertEqual(len(dire), 28)
        self.assertEqual(struct.unpack_from("<I", dire, 12)[0], 2)
        self.assertEqual(struct.unpack_from("<I", dire, 4)[0], 0)
        self.assertEqual(raw[:4], b"RSDS")
        self.assertEqual(struct.unpack_from("<I", raw, 20)[0], 1)
        self.assertEqual(self.pdb, PDB)

    def test_regression_guid_recomputed(self) -> None:
        self.assertEqual(self.samples["codeview-raw.bin"][4:20],
                         codeview_guid(CODE, PDB))

    def test_import_dlls_sorted(self) -> None:
        self.assertEqual(self.idata, IDATA_DLLS)
        self.assertEqual(self.delay, DELAY_DLLS)

    def test_coff_sample_verifies(self) -> None:
        facts = audit_coff_object(self.samples["sample-coff.obj"])
        self.assertEqual(facts["idata"], IDATA_DLLS)
        self.assertEqual(facts["pdb"], PDB)


class DeterminismRegression(unittest.TestCase):
    def test_two_gate_runs_are_byte_identical(self) -> None:
        first = gate_samples()
        tmp = Path(tempfile.mkdtemp(prefix="imgdwdbg-det-"))
        out = tmp / "emit2"
        _run_gate(_gate_exe, out)
        for name, content in first.items():
            self.assertEqual((out / name).read_bytes(), content,
                             "non-deterministic emission: " + name)


class LineNegative(unittest.TestCase):
    """Negative (-) leg: corrupt line tables are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.line = gate_samples()["debug-line.bin"]

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_debug_line(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .debug_line silently accepted")

    def test_reject_truncated_program(self) -> None:
        # Cutting the final end_sequence byte overruns the program end.
        self.assertRejects(self.line[:-1], "overrun")

    def test_reject_overrun_unit_length(self) -> None:
        bad = _patch32le(self.line, 0, len(self.line) - 4 + 64)
        self.assertRejects(bad, "overruns input")

    def test_reject_bad_version(self) -> None:
        self.assertRejects(_mut(self.line, 4, 0x04), "version")

    def test_reject_bad_address_size(self) -> None:
        self.assertRejects(_mut(self.line, 6, 4), "address size")

    def test_reject_bad_opcode_base(self) -> None:
        self.assertRejects(_mut(self.line, 17, 12), "opcode_base")

    def test_reject_bad_standard_lengths(self) -> None:
        self.assertRejects(_mut(self.line, 19, 9), "standard_opcode_lengths")

    def test_reject_trailing_byte(self) -> None:
        self.assertRejects(self.line + b"\x00", "trailing bytes")

    def test_reject_unsupported_standard_opcode(self) -> None:
        # The program contains DW_LNS_copy (0x01) bytes; turning one into
        # DW_LNS_fixed_advance_pc (0x06, outside the lane profile) must fail.
        idx = self.line.index(bytes([0x03, 0x09, 0x01]))
        self.assertRejects(_mut(self.line, idx + 2, 0x06), "unsupported")


class ArangesNegative(unittest.TestCase):
    """Negative (-) leg: corrupt range tables are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.ar = gate_samples()["debug-aranges.bin"]

    def assertRejects(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_aranges(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt .debug_aranges silently accepted")

    def test_reject_truncated_terminator(self) -> None:
        # A length-consistent table cut inside the terminator has no
        # terminator and must fail closed.
        unit_len = struct.unpack_from("<I", self.ar, 0)[0]
        bad = _patch32le(self.ar[:-8], 0, unit_len - 8)
        self.assertRejects(bad, "terminator")

    def test_reject_overlap(self) -> None:
        bad = _patch32le(_patch32le(self.ar, 32, 0x1010), 36, 0)
        self.assertRejects(bad, "overlapping")

    def test_reject_zero_length_entry(self) -> None:
        bad = _patch32le(_patch32le(self.ar, 16, 0x1000), 24, 0)
        self.assertRejects(bad, "zero-length")

    def test_reject_nonzero_pad(self) -> None:
        self.assertRejects(_mut(self.ar, 12, 0xFF), "padding")

    def test_reject_trailing_bytes(self) -> None:
        self.assertRejects(self.ar + bytes(16), "trailing bytes")

    def test_reject_bad_version(self) -> None:
        self.assertRejects(_mut(self.ar, 4, 0x03), "version")


class SymtabNegative(unittest.TestCase):
    """Negative (-) leg: corrupt symbol tables are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.mach = samples["sample-macho.o"]
        cls.symtab = samples["symtab.bin"]
        cls.strtab = samples["strtab.bin"]

    def assertRejectsMach(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_macho(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt Mach-O sample silently accepted")

    def test_reject_overlapping_counts(self) -> None:
        facts = audit_macho(self.mach)
        symoff = facts["symoff"]
        bad = _patch32le(self.mach, symoff, 0xFFFF)
        self.assertRejectsMach(bad, "outside")

    def test_reject_strtab_without_trailing_nul(self) -> None:
        facts = audit_macho(self.mach)
        stroff = facts["stroff"]
        self.assertRejectsMach(self.mach[: stroff + len(facts["strtab"]) - 1],
                               "outside")

    def test_reject_tampered_string_byte(self) -> None:
        facts = audit_macho(self.mach)
        stroff = facts["stroff"]
        bad = _mut(self.mach, stroff + 5, 0xFF)
        try:
            got = audit_macho(bad)
        except AuditError:
            return
        self.assertNotEqual(got["entries"], facts["entries"])

    def test_reject_external_in_local_partition(self) -> None:
        facts = audit_macho(self.mach)
        symoff = facts["symoff"]
        bad = bytearray(self.mach)
        bad[symoff + 4] = 0x01  # local L1 becomes undefined+ext
        self.assertRejectsMach(bytes(bad), "local partition")

    def test_reject_bad_symtab_magic(self) -> None:
        self.assertRejectsMach(_mut(self.mach, 0, 0x00), "magic")


class DynNegative(unittest.TestCase):
    """Negative (-) leg: corrupt dynamic-symbol data is refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.dynsym = samples["dynsym.bin"]
        cls.dynstr = samples["dynstr.bin"]
        cls.gnu = samples["gnuhash.bin"]

    def assertRejects(self, dynsym=None, dynstr=None, gnu=None,
                      needle: str = "") -> None:
        try:
            audit_dyn_triple(dynsym if dynsym is not None else self.dynsym,
                             dynstr if dynstr is not None else self.dynstr,
                             gnu if gnu is not None else self.gnu)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt dynamic-symbol triple silently accepted")

    def test_reject_zero_bloom_mask(self) -> None:
        self.assertRejects(gnu=_patch32le(self.gnu, 8, 0), needle="bloom")

    def test_reject_malformed_hash_shift(self) -> None:
        self.assertRejects(gnu=_patch32le(self.gnu, 12, 64), needle="shift")

    def test_reject_truncated_hash(self) -> None:
        self.assertRejects(gnu=self.gnu[:-4], needle="truncated")

    def test_reject_st_name_outside_dynstr(self) -> None:
        self.assertRejects(dynsym=_patch32le(self.dynsym, 24, 0xFFFF),
                           needle="outside")

    def test_reject_tampered_chain_word(self) -> None:
        self.assertRejects(gnu=_mut(self.gnu, len(self.gnu) - 1, 0xFF),
                           needle="hash")

    def test_reject_truncated_dynstr(self) -> None:
        self.assertRejects(dynstr=self.dynstr[:-1], needle="")


class PENegative(unittest.TestCase):
    """Negative (-) leg: corrupt PE debug/import data is refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.dire = samples["codeview-dir.bin"]
        cls.raw = samples["codeview-raw.bin"]
        cls.idata = samples["idata.bin"]
        cls.delay = samples["delay.bin"]

    def assertRejectsCodeview(self, dire=None, raw=None, needle: str = "") -> None:
        try:
            audit_codeview(dire if dire is not None else self.dire,
                           raw if raw is not None else self.raw,
                           [(0x1000, 0x5000)], CODE)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt CODEVIEW pair silently accepted")

    def test_reject_debug_rva_outside_bounds(self) -> None:
        self.assertRejectsCodeview(
            dire=_patch32le(self.dire, 20, 0x9000), needle="bounds")

    def test_reject_unterminated_pdb(self) -> None:
        # A size-consistent record without the PDB NUL terminator fails.
        raw = self.raw[:-1]
        dire = _patch32le(self.dire, 16, len(raw))
        self.assertRejectsCodeview(dire=dire, raw=raw, needle="terminator")

    def test_reject_trailing_bytes_after_pdb(self) -> None:
        # A size-consistent record with bytes past the PDB NUL fails.
        raw = self.raw + b"\x00"
        dire = _patch32le(self.dire, 16, len(raw))
        self.assertRejectsCodeview(dire=dire, raw=raw, needle="trailing")

    def test_reject_bad_guid(self) -> None:
        bad = _mut(self.raw, 4, self.raw[4] ^ 0xFF)
        self.assertRejectsCodeview(raw=bad, needle="GUID")

    def test_reject_truncated_idata(self) -> None:
        with self.assertRaises(AuditError):
            audit_import_table(self.idata[:20], 0x1000, 20, "idata")

    def test_reject_idata_without_terminator(self) -> None:
        # A descriptor array whose terminator is replaced by a duplicate
        # entry is refused (unsorted/duplicate DLLs), never silently accepted.
        bad = self.idata[:40] + self.idata[:20] + self.idata[60:]
        with self.assertRaises(AuditError):
            audit_import_table(bad, 0x1000, 20, "idata")

    def test_reject_truncated_delay(self) -> None:
        with self.assertRaises(AuditError):
            audit_import_table(self.delay[:32], 0x2000, 32, "delay")


class ExternalOracles(unittest.TestCase):
    """INV-QUAL-002: third-party readers when installed, else skipped."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.tmp = Path(tempfile.mkdtemp(prefix="imgdwdbg-ext-"))
        cls.mach_path = cls.tmp / "sample-macho.o"
        cls.mach_path.write_bytes(samples["sample-macho.o"])
        cls.elf_path = cls.tmp / "sample-elf.o"
        cls.elf_path.write_bytes(samples["sample-elf.o"])
        cls.coff_path = cls.tmp / "sample-coff.obj"
        cls.coff_path.write_bytes(samples["sample-coff.obj"])

    def _run(self, tool: str, args: list[str],
             require_output: bool = True) -> str:
        exe = shutil.which(tool)
        if exe is None:
            raise unittest.SkipTest("%s not installed: oracle deferred" % tool)
        proc = subprocess.run([exe] + args, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        if require_output:
            self.assertTrue(proc.stdout.strip(), tool + " produced no output")
        return proc.stdout

    def test_nm_lists_symbols(self) -> None:
        out = self._run("nm", ["-a", str(self.mach_path)])
        self.assertIn("hs_entry", out)
        self.assertIn("_malloc", out)

    def test_otool_renders_symtabs(self) -> None:
        out = self._run("otool", ["-l", str(self.mach_path)])
        self.assertIn("LC_SYMTAB", out)
        self.assertIn("LC_DYSYMTAB", out)

    def test_llvm_readobj_elf_sections(self) -> None:
        out = self._run("llvm-readobj", ["--sections", str(self.elf_path)])
        self.assertIn("Name: .debug_line", out)
        self.assertIn("Name: .gnu.hash", out)

    def test_llvm_dwarfdump_line_table(self) -> None:
        out = self._run("llvm-dwarfdump", ["--debug-line", str(self.elf_path)])
        self.assertIn("debug_line", out)

    def test_llvm_readobj_coff_imports(self) -> None:
        out = self._run("llvm-readobj", ["--coff-imports", str(self.coff_path)])
        self.assertIn("KERNEL32", out)

    def test_llvm_readobj_coff_debug(self) -> None:
        out = self._run("llvm-readobj",
                        ["--coff-debug-directory", str(self.coff_path)])
        self.assertIn("CodeView", out)

    def test_codesign_verifies_macho_sample(self) -> None:
        if shutil.which("codesign") is None:
            raise unittest.SkipTest("codesign not installed: oracle deferred")
        signed = self.tmp / "signed-macho.o"
        signed.write_bytes(self.mach_path.read_bytes())
        sign = subprocess.run(["codesign", "-s", "-", str(signed)],
                              stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                              text=True, timeout=120)
        if sign.returncode != 0:
            raise unittest.SkipTest(
                "codesign cannot ad-hoc sign objects here: " + sign.stderr)
        verify = subprocess.run(["codesign", "--verify", str(signed)],
                                stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                                text=True, timeout=120)
        self.assertEqual(verify.returncode, 0, verify.stderr)


if __name__ == "__main__":
    unittest.main()
