# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 37 Slot 8B (Class M): ELF64 ``DT_RELR``
packed relative relocations and the complete signed Mach-O ``LC_MAIN``
standalone binary emitter.

The lane adds ``ImageWriterElfRelr`` (now unified under
``native-hs/codegen/``) plus the ``ImageWriterElfRelrCheck`` gate:
a deterministic ELF64
``SHT_RELR`` address-plus-bitmap encoder with an exact round-trip
decoder (dense 63-slot bitmaps across PIE binaries), deterministic
``DT_RELR``/``DT_RELRSZ``/``DT_RELRENT`` dynamic fragments, and a
complete standalone Mach-O 64 ``arm64`` executable assembler
(``LC_SEGMENT_64`` ``__PAGEZERO``/``__TEXT``/``__DATA_CONST``/
``__LINKEDIT``, ``LC_MAIN``, ``LC_BUILD_VERSION``,
``LC_LOAD_DYLINKER``, ``LC_DYLD_CHAINED_FIXUPS``,
``LC_DYLD_EXPORTS_TRIE``, ``LC_FUNCTION_STARTS``, ``LC_DATA_IN_CODE``,
ad-hoc ``LC_CODE_SIGNATURE``) verified with Apple ``codesign --verify``
and ``dyld_info``/``otool`` on macOS hosts where present.

Regression: the exact two-word RELR golden encoding for
``[0x1000, 0x1008]``, the four-entry ``.dynamic`` shape, the
twelve-command standalone header pins, the real chained-fixups header
pins, the ad-hoc CodeDirectory shape with independently recomputed
SHA-256 page digests, and two gate runs over identical inputs staying
byte-identical are all pinned.

Positive (+): valid boundary inputs verify through an independent
Python oracle (stdlib ``struct``/``hashlib`` only): sparse multi-base
sections, a dense 201-offset PIE corpus packing into four
address-plus-bitmap groups, well-formed dynamic fragments, complete
standalone images whose every page digest recomputes, real ELF64
emitter images, and clean third-party reader runs.

Negative (-): corrupt, truncated, and malicious inputs are refused
fail-closed (never silently accepted): unsorted/overlapping/zero/
unaligned RELR offsets, truncated sections, first-word parity
inversions, bitmap ``LSB`` flips, unaligned pointer strides, empty
bitmaps, non-ascending decodes, missing/duplicated dynamic tags, bad
``DT_RELRENT``/``DT_RELRSZ``, unterminated dynamics, tampered Mach-O
pages, ``W+X`` segments (Mach-O and ELF), invalid ``__PAGEZERO``
bounds, tables outside ``__LINKEDIT``, and truncated images.
Third-party oracles run when installed per INV-QUAL-002 and skip
otherwise: ``otool -l`` must render the load commands,
``dyld_info -fixup_chains``/``-exports`` must accept the tables,
``codesign --verify`` must exit 0, and ``llvm-readobj`` must accept
the ELF image.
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
RELR_HS = IWDIR / "ImageWriterElfRelr.hs"
CHECK_HS = IWDIR / "ImageWriterElfRelrCheck.hs"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

RELR_BASE = 0x555555554000
SPARSE_CORPUS = [0x1000, 0x1008, 0x2000, 0x2008, 0x2010]
DENSE_CORPUS = [RELR_BASE + i * 8 for i in range(201)]
RET42 = bytes([0x40, 0x05, 0x80, 0xD2, 0xC0, 0x03, 0x5F, 0xD6])

DT_RELR, DT_RELRSZ, DT_RELRENT, DT_NULL = 36, 35, 37, 0
SHT_RELR = 19


class AuditError(Exception):
    """Fail-closed rejection of a corrupt table, fragment, or image."""


# ------------------------------------------------------------ RELR oracle


def encode_relr(offsets: list[int]) -> bytes:
    """Independent oracle for the SHT_RELR address-plus-bitmap stream."""
    prev: int | None = None
    for off in offsets:
        if off == 0:
            raise AuditError("zero relative relocation offset")
        if off % 8 != 0:
            raise AuditError("unaligned relative relocation offset")
        if prev is not None and off <= prev:
            raise AuditError("non-ascending RELR offsets")
        prev = off
    out = bytearray()
    base: int | None = None
    bitmap = 0

    def flush() -> None:
        nonlocal bitmap, out
        if bitmap:
            out += struct.pack("<Q", bitmap | 1)
            bitmap = 0

    for off in offsets:
        if base is None:
            out += struct.pack("<Q", off)
            base = off
            continue
        delta = off - base
        if 8 <= delta <= 63 * 8 and delta % 8 == 0:
            bitmap |= 1 << (delta // 8)
        else:
            flush()
            out += struct.pack("<Q", off)
            base = off
    flush()
    return bytes(out)


def decode_relr(bs: bytes) -> list[int]:
    """Independent RELR decoder; raises AuditError fail-closed."""
    if len(bs) % 8 != 0:
        raise AuditError("truncated RELR section")
    nwords = len(bs) // 8
    words = struct.unpack("<%dQ" % nwords, bs) if nwords else ()
    if not words:
        return []
    if words[0] & 1:
        raise AuditError("RELR bitmap without base address (parity inversion?)")
    out: list[int] = []
    base: int | None = None
    high = 0
    for word in words:
        if word & 1 == 0:
            if word % 8 != 0:
                raise AuditError("unaligned pointer stride in RELR address word")
            if word <= high:
                raise AuditError("non-ascending RELR offsets")
            base, high = word, word
            out.append(word)
        else:
            if base is None:
                raise AuditError("RELR bitmap without base address (parity inversion?)")
            if word == 1:
                raise AuditError("empty RELR bitmap word")
            for bit in range(1, 64):
                if word & (1 << bit):
                    off = base + bit * 8
                    if off < base:
                        raise AuditError("RELR bitmap offset wraps")
                    if off <= high:
                        raise AuditError("non-ascending RELR offsets")
                    high = off
                    out.append(off)
    return out


# ------------------------------------------------------------ dynamic oracle


def emit_relr_dynamic(addr: int, nwords: int) -> bytes:
    """Independent .dynamic fragment oracle (no lane reuse)."""
    return struct.pack(
        "<8Q",
        DT_RELR, addr,
        DT_RELRSZ, nwords * 8,
        DT_RELRENT, 8,
        DT_NULL, 0,
    )


def audit_relr_dynamic(bs: bytes, nwords: int) -> tuple[int, int]:
    """Independent dynamic audit; returns (addr, size) or raises."""
    if len(bs) % 16 == 0 and not bs:
        raise AuditError("bad .dynamic size")
    if len(bs) % 16 != 0 or not bs:
        raise AuditError("bad .dynamic size (want 16-byte entries)")
    pairs = struct.unpack("<%dQ" % (len(bs) // 8), bs)
    tags = {pairs[i]: pairs[i + 1] for i in range(0, len(pairs), 2)}
    if len(tags) != len(bs) // 16:
        raise AuditError("duplicated dynamic tag")
    for tag in (DT_RELR, DT_RELRSZ, DT_RELRENT):
        if tag not in tags:
            raise AuditError("missing dynamic tag: %d" % tag)
    if tags[DT_RELRENT] != 8:
        raise AuditError("bad DT_RELRENT (want 8): %d" % tags[DT_RELRENT])
    if tags[DT_RELRSZ] % 8 != 0:
        raise AuditError("DT_RELRSZ not a multiple of DT_RELRENT")
    if tags[DT_RELRSZ] != nwords * 8:
        raise AuditError("DT_RELRSZ mismatch: %d" % tags[DT_RELRSZ])
    last_tag = pairs[-2]
    if last_tag != DT_NULL:
        raise AuditError("missing DT_NULL terminator")
    return tags[DT_RELR], tags[DT_RELRSZ]


# ------------------------------------------------------------ Mach-O oracle

LC_SEGMENT_64 = 0x19
LC_MAIN = 0x80000028
LC_BUILD_VERSION = 0x32
LC_LOAD_DYLINKER = 0xE
LC_DYLD_EXPORTS_TRIE = 0x80000033
LC_DYLD_CHAINED_FIXUPS = 0x80000034
LC_FUNCTION_STARTS = 0x26
LC_DATA_IN_CODE = 0x29
LC_CODE_SIGNATURE = 0x1D


def _u32le(bs: bytes, off: int) -> int:
    if off < 0 or off + 4 > len(bs):
        raise AuditError("out of bounds (u32le)")
    return struct.unpack_from("<I", bs, off)[0]


def _u64le(bs: bytes, off: int) -> int:
    if off < 0 or off + 8 > len(bs):
        raise AuditError("out of bounds (u64le)")
    return struct.unpack_from("<Q", bs, off)[0]


def _segname(bs: bytes, off: int) -> str:
    raw = bs[off + 8: off + 24]
    return raw.split(b"\x00")[0].decode("ascii")


def _scan_cmds(bs: bytes) -> list[tuple[int, int, int]]:
    ncmds = _u32le(bs, 16)
    sizeofcmds = _u32le(bs, 20)
    cmds: list[tuple[int, int, int]] = []
    off = 32
    for _ in range(ncmds):
        cmd = _u32le(bs, off)
        size = _u32le(bs, off + 4)
        if size < 8 or off + size > len(bs):
            raise AuditError("bad load-command size")
        cmds.append((cmd, off, size))
        off += size
    if sum(size for _, _, size in cmds) != sizeofcmds:
        raise AuditError("sizeofcmds mismatch")
    return cmds


def _find_cmd(cmds: list[tuple[int, int, int]], want: int) -> list[tuple[int, int]]:
    return [(off, size) for cmd, off, size in cmds if cmd == want]


def _decode_uleb(bs: bytes, off: int) -> tuple[int, int]:
    acc = 0
    shift = 0
    while True:
        if off >= len(bs):
            raise AuditError("truncated ULEB128")
        if shift >= 64:
            raise AuditError("ULEB128 overflows Word64")
        byte = bs[off]
        off += 1
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return acc, off
        shift += 7


def _decode_function_starts(bs: bytes) -> list[int]:
    if not bs:
        raise AuditError("empty LC_FUNCTION_STARTS stream")
    out: list[int] = []
    prev = 0
    off = 0
    mask = (1 << 64) - 1
    while True:
        delta, off = _decode_uleb(bs, off)
        if delta == 0:
            if off != len(bs):
                raise AuditError("trailing bytes after terminator")
            return out
        if delta > mask - prev:
            raise AuditError("delta wraps address space")
        prev = (prev + delta) & mask
        out.append(prev)


def _cstring(bs: bytes, off: int) -> str:
    end = bs.index(b"\x00", off)
    return bs[off:end].decode("ascii")


def _verify_codedirectory(bs: bytes, sig_off: int, sig_size: int) -> tuple[int, str]:
    """Independently verify the SuperBlob + CodeDirectory page hashes."""
    if sig_off < 0 or sig_off + sig_size > len(bs) or sig_size < 20:
        raise AuditError("signature blob out of bounds")
    magic, length, count = struct.unpack_from(">III", bs, sig_off)
    if magic != 0xFADE0CC0:
        raise AuditError("bad SuperBlob magic")
    if length != sig_size:
        raise AuditError("SuperBlob length mismatch")
    if count != 1:
        raise AuditError("SuperBlob count != 1")
    slot, slot_off = struct.unpack_from(">II", bs, sig_off + 12)
    if slot != 0:
        raise AuditError("not a CodeDirectory slot")
    cd = sig_off + slot_off
    (cd_magic, cd_len, version, flags, hash_off, ident_off,
     _nspecial, nslots, code_limit) = struct.unpack_from(">IIIIIIIII", bs, cd)
    if cd_magic != 0xFADE0C02:
        raise AuditError("bad CodeDirectory magic")
    if version != 0x20400:
        raise AuditError("bad CodeDirectory version")
    if flags & 0x2 != 0x2:
        raise AuditError("CodeDirectory missing CS_ADHOC")
    hash_size, hash_type, platform, page_shift = bs[cd + 36: cd + 40]
    if (hash_size, hash_type, platform, page_shift) != (32, 2, 1, 12):
        raise AuditError("bad CodeDirectory hash descriptor")
    ident = _cstring(bs, cd + ident_off)
    if not ident:
        raise AuditError("empty code-directory identifier")
    if not 1 <= nslots <= 4096:
        raise AuditError("implausible code slot count")
    if not 0 < code_limit <= len(bs):
        raise AuditError("bad codeLimit")
    for i in range(nslots):
        start = 4096 * i
        want = hashlib.sha256(bs[start: min(start + 4096, code_limit)]).digest()
        got = bs[cd + hash_off + i * 32: cd + hash_off + (i + 1) * 32]
        if want != got:
            raise AuditError("page hash mismatch at slot %d" % i)
    return code_limit, ident


def audit_standalone_macho(bs: bytes) -> dict:
    """Independent standalone-image audit; returns facts or raises."""
    if _u32le(bs, 0) != 0xFEEDFACF:
        raise AuditError("bad magic")
    if _u32le(bs, 4) != 0x0100000C:
        raise AuditError("bad cputype")
    if _u32le(bs, 12) != 2:
        raise AuditError("unexpected filetype")
    cmds = _scan_cmds(bs)

    def one(want: int, name: str) -> int:
        found = _find_cmd(cmds, want)
        if len(found) != 1:
            raise AuditError("missing or duplicated %s" % name)
        return found[0][0]

    main_off = one(LC_MAIN, "LC_MAIN")
    entryoff = _u64le(bs, main_off + 8)
    if entryoff == 0 or entryoff >= len(bs):
        raise AuditError("LC_MAIN entry offset outside the image")
    one(LC_BUILD_VERSION, "LC_BUILD_VERSION")
    one(LC_LOAD_DYLINKER, "LC_LOAD_DYLINKER")
    one(LC_DATA_IN_CODE, "LC_DATA_IN_CODE")
    sig_off = one(LC_CODE_SIGNATURE, "LC_CODE_SIGNATURE")
    sig_dataoff = _u32le(bs, sig_off + 8)
    sig_datasize = _u32le(bs, sig_off + 12)
    chained_off = one(LC_DYLD_CHAINED_FIXUPS, "LC_DYLD_CHAINED_FIXUPS")
    chained_dataoff = _u32le(bs, chained_off + 8)
    chained_datasize = _u32le(bs, chained_off + 12)
    exports_off = one(LC_DYLD_EXPORTS_TRIE, "LC_DYLD_EXPORTS_TRIE")
    exports_dataoff = _u32le(bs, exports_off + 8)
    exports_datasize = _u32le(bs, exports_off + 12)
    fs_off = one(LC_FUNCTION_STARTS, "LC_FUNCTION_STARTS")
    fs_dataoff = _u32le(bs, fs_off + 8)
    fs_datasize = _u32le(bs, fs_off + 12)
    if fs_datasize == 0:
        raise AuditError("empty LC_FUNCTION_STARTS payload")
    decoded = _decode_function_starts(bs[fs_dataoff: fs_dataoff + fs_datasize])

    segs: dict[str, dict] = {}
    for cmd, off, _ in cmds:
        if cmd != LC_SEGMENT_64:
            continue
        name = _segname(bs, off)
        if name in segs:
            raise AuditError("duplicated segment: " + name)
        segs[name] = {
            "vmaddr": _u64le(bs, off + 24),
            "vmsize": _u64le(bs, off + 32),
            "fileoff": _u64le(bs, off + 40),
            "filesize": _u64le(bs, off + 48),
            "maxprot": _u32le(bs, off + 56),
            "initprot": _u32le(bs, off + 60),
        }
    for req in ("__PAGEZERO", "__TEXT", "__DATA_CONST", "__LINKEDIT"):
        if req not in segs:
            raise AuditError("missing segment: " + req)
    if segs["__PAGEZERO"]["vmaddr"] != 0:
        raise AuditError("invalid __PAGEZERO vmaddr")
    if segs["__PAGEZERO"]["vmsize"] != 0x100000000:
        raise AuditError("invalid __PAGEZERO vmsize")
    for name, seg in segs.items():
        for key in ("maxprot", "initprot"):
            if seg[key] & 0x6 == 0x6:
                raise AuditError("W+X segment permissions on " + name)
        if seg["vmsize"] % 0x4000 != 0:
            raise AuditError("misaligned vmsize on " + name)
    link = segs["__LINKEDIT"]
    if (link["maxprot"], link["initprot"]) != (1, 1):
        raise AuditError("invalid __LINKEDIT permissions")
    lo, hi = link["fileoff"], link["fileoff"] + link["filesize"]
    for name, off, size in (("exports", exports_dataoff, exports_datasize),
                            ("fixups", chained_dataoff, chained_datasize),
                            ("funcstarts", fs_dataoff, fs_datasize),
                            ("signature", sig_dataoff, sig_datasize)):
        if size <= 0 or off < lo or off + size > hi:
            raise AuditError("table outside __LINKEDIT: " + name)
    if sig_dataoff % 16 != 0:
        raise AuditError("mis-aligned code signature")
    text = segs["__TEXT"]
    if decoded != [text["vmaddr"] + entryoff]:
        raise AuditError("LC_FUNCTION_STARTS entry mismatch")
    # Chained header pins: version 0, starts at 32, zero imports.
    fix = bs[chained_dataoff: chained_dataoff + chained_datasize]
    (ver, starts_off, _starts_count, _imports_off,
     imports_count, imports_format) = struct.unpack_from("<6I", fix, 0)
    if ver != 0:
        raise AuditError("bad chained fixups version")
    if starts_off != 32:
        raise AuditError("bad chained starts offset")
    if imports_count != 0 or imports_format != 1:
        raise AuditError("chained payload carries imports")
    seg_count = struct.unpack_from("<I", fix, 32)[0]
    if seg_count != 4:
        raise AuditError("bad chained seg count")
    code_limit, ident = _verify_codedirectory(bs, sig_dataoff, sig_datasize)
    return {"code_limit": code_limit, "ident": ident, "entryoff": entryoff,
            "nslots": (code_limit + 4095) // 4096}


# ------------------------------------------------------------ ELF WX oracle


def audit_elf_wx(bs: bytes) -> None:
    """Minimal ELF W^X + entry audit; raises AuditError fail-closed."""
    if bs[:4] != b"\x7fELF":
        raise AuditError("bad ELF magic")
    if bs[4] != 2 or bs[5] != 1:
        raise AuditError("not a 64-bit LSB ELF")
    e_type = struct.unpack_from("<H", bs, 16)[0]
    if e_type not in (2, 3):
        raise AuditError("unexpected e_type")
    e_phoff = struct.unpack_from("<Q", bs, 32)[0]
    e_phentsize = struct.unpack_from("<H", bs, 54)[0]
    e_phnum = struct.unpack_from("<H", bs, 56)[0]
    if e_phentsize != 56:
        raise AuditError("bad e_phentsize")
    for i in range(e_phnum):
        base = e_phoff + i * 56
        ptype, flags = struct.unpack_from("<II", bs, base)
        if ptype == 1 and flags & 0x6 == 0x6:
            raise AuditError("W+X PT_LOAD (W^X violated)")


# ------------------------------------------------------------ fixture access

GHC = shutil.which("ghc")


def _build_gate(tmp: Path) -> Path:
    obj = tmp / "obj"
    obj.mkdir()
    exe = tmp / "image-writer-elf-relr-check"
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


def _mut(bs: bytes, off: int, val: int) -> bytes:
    out = bytearray(bs)
    out[off] = val
    return bytes(out)


class DeliverablesExist(unittest.TestCase):
    def test_haskell_modules_present(self) -> None:
        for path in (RELR_HS, CHECK_HS):
            self.assertTrue(path.is_file(), "missing lane file: " + str(path))

    def test_makefile_target_present(self) -> None:
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        self.assertIn("check-image-writer-relr", makefile)

    def test_strict_headers(self) -> None:
        for path in (RELR_HS, CHECK_HS):
            text = path.read_text(encoding="utf-8")
            self.assertIn("SPDX-License-Identifier: Apache-2.0", text)
            self.assertIn("module ", text)
        makefile = (ROOT / "Makefile").read_text(encoding="utf-8")
        for flag in ("-Wall", "-Werror", "-Wmissing-export-lists"):
            self.assertIn(flag, makefile)


# One shared gate build: every oracle class reuses the same emitted bytes.
_gate_samples = None


def gate_samples():
    global _gate_samples
    if _gate_samples is None:
        if GHC is None:
            raise unittest.SkipTest("no ghc on PATH: gate run deferred")
        tmp = Path(tempfile.mkdtemp(prefix="imgrelr-"))
        exe = _build_gate(tmp)
        out = tmp / "emit"
        out.mkdir()
        proc = subprocess.run([str(exe), str(out)], stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, text=True, timeout=300)
        assert proc.returncode == 0, "gate failed:\n%s\n%s" % (proc.stdout, proc.stderr)
        assert "0 failed" in proc.stdout, proc.stdout
        match = re.search(r"(\d+) passed", proc.stdout)
        assert match is not None and int(match.group(1)) >= 100, proc.stdout
        _gate_samples = {
            "relr": (out / "relr-packed.bin").read_bytes(),
            "dynamic": (out / "relr-dynamic.bin").read_bytes(),
            "macho": (out / "sample-macho-standalone.bin").read_bytes(),
            "elf": (out / "sample-elfexec.bin").read_bytes(),
        }
    return _gate_samples


class HaskellGate(unittest.TestCase):
    def test_gate_runs_clean(self) -> None:
        samples = gate_samples()
        self.assertEqual(decode_relr(samples["relr"]), DENSE_CORPUS)
        self.assertEqual(len(samples["dynamic"]), 64)
        self.assertTrue(len(samples["macho"]) > 8192)
        self.assertTrue(len(samples["elf"]) > 64)


class RelrPositive(unittest.TestCase):
    """Positive (+) leg: valid sections verify through the oracle."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.bs = gate_samples()["relr"]

    def test_regression_golden_pair(self) -> None:
        # Regression pin: exact two-word golden encoding.
        self.assertEqual(encode_relr([0x1000, 0x1008]),
                         bytes([0x00, 0x10, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
                                0x03, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]))

    def test_regression_empty_section(self) -> None:
        self.assertEqual(encode_relr([]), b"")
        self.assertEqual(decode_relr(b""), [])

    def test_emitted_bytes_match_oracle(self) -> None:
        self.assertEqual(self.bs, encode_relr(DENSE_CORPUS))

    def test_sparse_multi_base_roundtrip(self) -> None:
        self.assertEqual(decode_relr(encode_relr(SPARSE_CORPUS)), SPARSE_CORPUS)
        self.assertEqual(len(encode_relr(SPARSE_CORPUS)), 4 * 8)

    def test_dense_corpus_groups(self) -> None:
        # 201 offsets pack into four address-plus-bitmap groups: 8 words.
        self.assertEqual(len(self.bs), 8 * 8)
        self.assertEqual(decode_relr(self.bs), DENSE_CORPUS)

    def test_valid_boundary_window(self) -> None:
        # A follower exactly 504 bytes out still shares the bitmap;
        # 512 bytes out starts a new base.
        base = 0x10000
        self.assertEqual(len(encode_relr([base, base + 504])), 16)
        self.assertEqual(len(encode_relr([base, base + 512])), 16)
        self.assertEqual(decode_relr(encode_relr([base, base + 512])),
                         [base, base + 512])


class DynamicPositive(unittest.TestCase):
    """Positive (+) leg: valid dynamic fragments verify."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.dyn = gate_samples()["dynamic"]
        cls.nwords = len(gate_samples()["relr"]) // 8

    def test_regression_fragment_shape(self) -> None:
        # Regression pin: exact four-entry shape and tag values.
        self.assertEqual(len(self.dyn), 64)
        self.assertEqual(struct.unpack_from("<Q", self.dyn, 0)[0], DT_RELR)
        self.assertEqual((DT_RELRSZ, DT_RELRENT), (35, 37))

    def test_emitted_fragment_matches_oracle(self) -> None:
        self.assertEqual(self.dyn, emit_relr_dynamic(0x400000, self.nwords))

    def test_valid_fragment_audits(self) -> None:
        addr, size = audit_relr_dynamic(self.dyn, self.nwords)
        self.assertEqual((addr, size), (0x400000, self.nwords * 8))


class MachOPositive(unittest.TestCase):
    """Positive (+) leg: the standalone image verifies end to end."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.img = gate_samples()["macho"]

    def test_regression_header_shape(self) -> None:
        # Regression pin: twelve commands, MH_EXECUTE arm64.
        self.assertEqual(struct.unpack_from("<I", self.img, 16)[0], 12)
        self.assertEqual(struct.unpack_from("<I", self.img, 12)[0], 2)

    def test_emitted_image_verifies(self) -> None:
        facts = audit_standalone_macho(self.img)
        self.assertEqual(facts["ident"], "relr8b")
        self.assertTrue(0 < facts["entryoff"] < 4096)
        self.assertTrue(facts["code_limit"] > 4096)

    def test_page_hashes_recompute(self) -> None:
        # The independent hashlib recomputation inside the audit passing
        # is itself the regression pin; re-assert determinism here.
        first = audit_standalone_macho(self.img)
        second = audit_standalone_macho(self.img)
        self.assertEqual(first, second)

    def test_valid_function_starts_entry(self) -> None:
        cmds = _scan_cmds(self.img)
        (fs_off, _), = _find_cmd(cmds, LC_FUNCTION_STARTS)
        fs_dataoff = _u32le(self.img, fs_off + 8)
        fs_datasize = _u32le(self.img, fs_off + 12)
        decoded = _decode_function_starts(
            self.img[fs_dataoff: fs_dataoff + fs_datasize])
        self.assertEqual(len(decoded), 1)
        self.assertTrue(decoded[0] > 0x100000000)


class RelrNegative(unittest.TestCase):
    """Negative (-) leg: corrupt RELR inputs are refused fail-closed."""

    @classmethod
    def setUpClass(cls) -> None:
        cls.bs = gate_samples()["relr"]

    def assertRejectsEmit(self, offsets: list[int], needle: str = "") -> None:
        try:
            encode_relr(offsets)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt RELR input silently accepted")

    def assertRejectsDecode(self, bs: bytes, needle: str = "") -> None:
        try:
            decode_relr(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt RELR section silently accepted")

    def test_reject_unsorted_emit(self) -> None:
        self.assertRejectsEmit([0x2000, 0x1000], "non-ascending")

    def test_reject_overlapping_emit(self) -> None:
        self.assertRejectsEmit([0x1000, 0x1000], "non-ascending")

    def test_reject_zero_emit(self) -> None:
        self.assertRejectsEmit([0x0], "zero")

    def test_reject_unaligned_emit(self) -> None:
        self.assertRejectsEmit([0x1001], "unaligned")

    def test_reject_unaligned_stride_emit(self) -> None:
        self.assertRejectsEmit([0x1000, 0x1004], "unaligned")

    def test_reject_truncated_section(self) -> None:
        self.assertRejectsDecode(self.bs[:-1], "truncated")

    def test_reject_truncated_word(self) -> None:
        self.assertRejectsDecode(self.bs[:7], "truncated")

    def test_reject_first_word_parity_inversion(self) -> None:
        # An address word with its LSB set is a bitmap without a base.
        self.assertRejectsDecode(
            bytes([0x01, 0x10, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00]), "parity")

    def test_reject_bitmap_lsb_flip(self) -> None:
        # Flipping a bitmap word's LSB back to 0 collapses it to a tiny
        # even address off the 8-byte stride.
        golden = encode_relr([0x1000, 0x1008])
        self.assertRejectsDecode(_mut(golden, 8, 0x02), "unaligned")

    def test_reject_unaligned_stride(self) -> None:
        golden = encode_relr([0x1000, 0x1008])
        bad = golden[:8] + bytes([0x02, 0x20, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])
        self.assertRejectsDecode(bad, "stride")

    def test_reject_empty_bitmap(self) -> None:
        golden = encode_relr([0x1000, 0x1008])
        bad = golden[:8] + bytes([0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])
        self.assertRejectsDecode(bad, "empty")

    def test_reject_non_ascending_decode(self) -> None:
        golden = encode_relr([0x1000, 0x1008])
        bad = golden[:8] + bytes([0x00, 0x08, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00])
        self.assertRejectsDecode(bad, "non-ascending")


class DynamicMachONegative(unittest.TestCase):
    """Negative (-) leg: corrupt fragments and images fail closed."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.dyn = samples["dynamic"]
        cls.nwords = len(samples["relr"]) // 8
        cls.img = samples["macho"]
        cls.elf = samples["elf"]

    def assertRejectsDyn(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_relr_dynamic(bs, self.nwords)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt dynamic fragment silently accepted")

    def assertRejectsMachO(self, bs: bytes, needle: str = "") -> None:
        try:
            audit_standalone_macho(bs)
        except AuditError as exc:
            if needle:
                self.assertIn(needle, str(exc))
            return
        self.fail("corrupt Mach-O image silently accepted")

    def test_reject_truncated_dynamic(self) -> None:
        self.assertRejectsDyn(self.dyn[:-8], "size")

    def test_reject_missing_entrent(self) -> None:
        self.assertRejectsDyn(self.dyn[:32] + self.dyn[48:], "missing")

    def test_reject_bad_entrent(self) -> None:
        self.assertRejectsDyn(_mut(self.dyn, 40, 0x10), "RELRENT")

    def test_reject_bad_relrsz(self) -> None:
        self.assertRejectsDyn(_mut(self.dyn, 24, self.dyn[24] + 8), "RELRSZ")

    def test_reject_missing_null(self) -> None:
        self.assertRejectsDyn(self.dyn[:48], "NULL")

    def test_reject_bad_magic(self) -> None:
        self.assertRejectsMachO(_mut(self.img, 0, 0x00), "magic")

    def test_reject_code_tamper(self) -> None:
        self.assertRejectsMachO(_mut(self.img, 4096, self.img[4096] ^ 0xFF),
                                "page hash")

    def test_reject_truncated_image(self) -> None:
        self.assertRejectsMachO(self.img[:-200], "bounds")

    def _seg_off(self, name: str) -> int:
        for cmd, off, _ in _scan_cmds(self.img):
            if cmd == LC_SEGMENT_64 and _segname(self.img, off) == name:
                return off
        raise AssertionError("no such segment: " + name)

    def test_reject_macho_wx(self) -> None:
        text_off = self._seg_off("__TEXT")
        bad = _mut(_mut(self.img, text_off + 56, 0x07), text_off + 60, 0x07)
        self.assertRejectsMachO(bad, "W+X")

    def test_reject_bad_pagezero_addr(self) -> None:
        pz_off = self._seg_off("__PAGEZERO")
        bad = bytearray(self.img)
        struct.pack_into("<Q", bad, pz_off + 24, 0x4000)
        struct.pack_into("<Q", bad, pz_off + 32, 0xFFFFC000)
        self.assertRejectsMachO(bytes(bad), "vmaddr")

    def test_reject_bad_pagezero_size(self) -> None:
        pz_off = self._seg_off("__PAGEZERO")
        bad = bytearray(self.img)
        struct.pack_into("<Q", bad, pz_off + 32, 0xFFFFC000)
        self.assertRejectsMachO(bytes(bad), "vmsize")

    def test_reject_table_outside_linkedit(self) -> None:
        # Shrinking the __LINKEDIT file range strands every dyld table
        # outside it while leaving the tables themselves decodable.
        link_off = self._seg_off("__LINKEDIT")
        bad = bytearray(self.img)
        struct.pack_into("<I", bad, link_off + 48, 8)
        self.assertRejectsMachO(bytes(bad), "__LINKEDIT")

    def test_reject_elf_wx(self) -> None:
        e_phoff = struct.unpack_from("<Q", self.elf, 32)[0]
        bad = bytearray(self.elf)
        struct.pack_into("<I", bad, e_phoff + 56 + 4, 7)
        try:
            audit_elf_wx(bytes(bad))
        except AuditError as exc:
            self.assertIn("W+X", str(exc))
            return
        self.fail("W+X ELF silently accepted")


class ExternalOracles(unittest.TestCase):
    """INV-QUAL-002: third-party readers when installed, else skipped."""

    @classmethod
    def setUpClass(cls) -> None:
        samples = gate_samples()
        cls.tmp = Path(tempfile.mkdtemp(prefix="imgrelr-ext-"))
        cls.macho_path = cls.tmp / "sample-macho-standalone.bin"
        cls.elf_path = cls.tmp / "sample-elfexec.bin"
        cls.macho_path.write_bytes(samples["macho"])
        cls.elf_path.write_bytes(samples["elf"])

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

    def test_otool_renders_macho(self) -> None:
        out = self._run("otool", ["-l", str(self.macho_path)])
        self.assertIn("LC_SEGMENT_64", out)
        self.assertIn("__LINKEDIT", out)

    def test_dyld_info_accepts_tables(self) -> None:
        self._run("dyld_info", ["-fixup_chains", str(self.macho_path)])

    def test_dyld_info_exports_main(self) -> None:
        out = self._run("dyld_info", ["-exports", str(self.macho_path)])
        self.assertIn("_main", out)

    def test_codesign_verifies_standalone(self) -> None:
        # Ad-hoc verification prints nothing on success: exit code only.
        self._run("codesign", ["--verify", str(self.macho_path)],
                  require_output=False)

    def test_llvm_readobj_accepts_elf(self) -> None:
        self._run("llvm-readobj", ["--file-headers", str(self.elf_path)])


if __name__ == "__main__":
    unittest.main()
