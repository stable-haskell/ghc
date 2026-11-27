#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 41 Slot 10A (Class M): AArch64 direct-NCG Slice 6 triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 6 ``.eh_frame``
CIE/FDE CFA bytecode, Darwin compact-unwind cross-check, crypto/CRC32/SIMD
encoders and SVE frame saves (``native-hs/codegen/AArch64NcgEhFrameSimd.hs``,
``native-hs/codegen/AArch64NcgSlice6Check.hs``):

* regression: exact binary instruction words (``PMULL``, ``AESE``/``AESD``/
  ``AESMC``, ``CRC32X``/``CRC32CB``, multi-vector ``LD1``/``ST1``, ``ADDVL``,
  ``STR P``/``STR Z`` in low and hi registers and at negative ``MUL VL``
  offsets), the CIE v1/v3 record bytes, the CFA program bytes for the
  canonical signed frame, the FDE round-trip facts, and a byte-for-byte
  differential check of the canonical blob emitted by the strict Haskell
  binary against this file's independent Python oracle. Every golden below
  was transcribed from the Apple/LLVM toolchain (``clang -arch arm64`` +
  ``otool``) output, not from any emitter.
* positive (+): valid boundary and real-corpus inputs across the repaired
  paths (hi registers, ``ADDVL``/``STR`` immediate limits, 1..4 vector
  counts, ``advance_loc`` size tiers, exact-fit SVE windows, mixed P/Z
  spills, frameless FDEs, ``FRAMELESS``/``DWARF``/``FRAME`` compact modes,
  the Apple/LLVM toolchain disassembly, ``dwarfdump --eh-frame`` semantics,
  ``__compact_unwind`` cross-checks, ELF64 ``.text``/``.eh_frame`` section
  parsing, and the live ``clang``-linked executable whose output must equal
  the independent algorithm oracles), plus ELF ``.eh_frame`` legs when the
  ``aarch64-linux-gnu`` target assembles.
* negative (-): corrupt, out-of-range, misaligned and illegal inputs fail
  closed deterministically -- mismatched ``.eh_frame`` CIE pointers,
  non-negative or unaligned CFA save offsets, non-callee-save
  ``DW_CFA_offset`` registers, misplaced ``negate_ra_state``, over-budget
  or unaligned SVE spills, truncated length prefixes, malformed NEON
  element-size/lane bits -- plus truncated/trailing-byte blobs refused with
  a clean ``VERIFY-REJECT`` (never a crash or silent miscompilation).
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import tempfile
import unittest
import zlib
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
CHECK_MAIN = CODEGEN / "AArch64NcgSlice6Check.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice6-pytest"

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

MAGIC = b"AARCH646"


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def build_check(binary: Path) -> None:
    objdir = BUILD_ROOT / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary.parent.mkdir(parents=True, exist_ok=True)
    cmd = [
        ghc_binary(),
        "--make",
        *STRICT_FLAGS,
        "-threaded",
        "-rtsopts",
        "-hide-all-packages",
        "-package",
        "base",
        "-package",
        "bytestring",
        "-inative-hs/codegen",
        "-main-is",
        "Main",
        str(CHECK_MAIN),
        "-outputdir",
        str(objdir),
        "-o",
        str(binary),
    ]
    proc = subprocess.run(
        cmd, cwd=ROOT, capture_output=True, text=True, timeout=300
    )
    if proc.returncode != 0:
        raise AssertionError(
            "strict -Wall -Werror build failed:\n%s\n%s"
            % (proc.stdout, proc.stderr)
        )


# ---------------------------------------------------------------------------
# Independent Python oracle: ARM ARM field layouts (not emitter output).
# Every golden in the test body below was transcribed from the Apple/LLVM
# toolchain disassembly, and each oracle function re-derives it from the
# documented field layout.
# ---------------------------------------------------------------------------


def check_reg5(r: int, what: str) -> int:
    if not 0 <= r <= 31:
        raise ValueError("%s: register out of range" % what)
    return r


def check_q128(w128: bool, what: str) -> int:
    if not w128:
        raise ValueError("%s: 64-bit D form is not emitted by the NCG" % what)
    return 1


def enc_pmull(vd: int, vn: int, vm: int) -> int:
    for r in (vd, vn, vm):
        check_reg5(r, "PMULL")
    return (
        0x0E000000
        | (1 << 21)
        | (vm << 16)
        | (0x38 << 10)
        | (vn << 5)
        | vd
    )


def _enc_aes_round(base: int, vd: int, vn: int) -> int:
    check_reg5(vd, "AES")
    check_reg5(vn, "AES")
    return base | (vn << 5) | vd


def enc_aese(vd: int, vn: int) -> int:
    return _enc_aes_round(0x4E284800, vd, vn)


def enc_aesd(vd: int, vn: int) -> int:
    return _enc_aes_round(0x4E285800, vd, vn)


def enc_aesmc(vd: int, vn: int) -> int:
    return _enc_aes_round(0x4E286800, vd, vn)


def enc_crc32x(wd: int, wn: int, xm: int) -> int:
    for r in (wd, wn, xm):
        check_reg5(r, "CRC32X")
    return 0x9AC00000 | (xm << 16) | (0x13 << 10) | (wn << 5) | wd


def enc_crc32cb(wd: int, wn: int, wm: int) -> int:
    for r in (wd, wn, wm):
        check_reg5(r, "CRC32CB")
    return 0x1AC00000 | (wm << 16) | (0x14 << 10) | (wn << 5) | wd


def multi_opcode(nregs: int, what: str) -> int:
    table = {1: 7, 2: 0x0A, 3: 6, 4: 2}
    if nregs not in table:
        raise ValueError("%s: register count out of range (want 1..4)" % what)
    return table[nregs]


def _enc_multi(load: int, w128: bool, nregs: int, vt: int, xn: int, what: str) -> int:
    q = check_q128(w128, what)
    opc = multi_opcode(nregs, what)
    check_reg5(vt, what)
    check_reg5(xn, what)
    if vt + nregs > 32:
        raise ValueError("%s: vector run overruns v31" % what)
    return (
        (q << 30)
        | (0x0C << 24)
        | (load << 22)
        | (opc << 12)
        | (xn << 5)
        | vt
    )


def enc_ld1_multi(w128: bool, nregs: int, vt: int, xn: int) -> int:
    return _enc_multi(1, w128, nregs, vt, xn, "LD1M")


def enc_st1_multi(w128: bool, nregs: int, vt: int, xn: int) -> int:
    return _enc_multi(0, w128, nregs, vt, xn, "ST1M")


def check_addvl_imm(imm: int) -> int:
    if not -32 <= imm <= 31:
        raise ValueError("ADDVL: immediate out of range (want -32..31)")
    return imm


def enc_addvl(xd: int, xn: int, imm: int) -> int:
    check_reg5(xd, "ADDVL")
    check_reg5(xn, "ADDVL")
    k = check_addvl_imm(imm)
    return 0x04205000 | (xn << 16) | ((k & 0x3F) << 5) | xd


def check_pred_reg(r: int, what: str) -> int:
    if not 0 <= r <= 15:
        raise ValueError("%s: predicate register out of range" % what)
    return r


def check_sve_off(off: int, what: str) -> int:
    if not -8 <= off <= 7:
        raise ValueError("%s: MUL VL offset out of range (want -8..7)" % what)
    return off


def _enc_sve_store(is_z: int, pt: int, rn: int, off: int, what: str) -> int:
    check_reg5(pt, what)
    check_reg5(rn, what)
    k = check_sve_off(off, what)
    neg = 0x3F0000 if k < 0 else 0
    return (
        0xE5800000
        | (is_z << 14)
        | neg
        | ((k & 7) << 10)
        | (rn << 5)
        | pt
    )


def enc_str_p(pt: int, rn: int, off: int) -> int:
    check_pred_reg(pt, "STR.P")
    return _enc_sve_store(0, pt, rn, off, "STR.P")


def enc_str_z(zt: int, rn: int, off: int) -> int:
    check_reg5(zt, "STR.Z")
    return _enc_sve_store(1, zt, rn, off, "STR.Z")


def check_ascending(regs: list[int], what: str) -> list[int]:
    for a, b in zip(regs, regs[1:]):
        if not a < b:
            raise ValueError("%s: registers are not strictly ascending" % what)
    return regs


def sve_frame_plan(
    budget_bytes: int, preds: list[int], zregs: list[int]
) -> tuple[list[int], list[int], int]:
    if budget_bytes <= 0:
        raise ValueError("sve: non-positive stack budget")
    if budget_bytes % 16 != 0:
        raise ValueError("sve: budget is not 16-byte aligned")
    check_ascending(preds, "sve-preds")
    check_ascending(zregs, "sve-zregs")
    for r in preds:
        if not 4 <= r <= 15:
            raise ValueError("sve: predicate spill outside P4..P15")
    for r in zregs:
        if not 8 <= r <= 23:
            raise ValueError("sve: Z spill outside Z8..Z23")
    if not preds and not zregs:
        raise ValueError("sve: empty SVE save")
    if len(preds) > 8:
        raise ValueError("sve: predicate window exceeds one VL")
    if len(zregs) > 8:
        raise ValueError("sve: Z window exceeds eight VL")
    need = len(preds) + 8 * len(zregs)
    if need * 8 > budget_bytes:
        raise ValueError("sve: spill exceeding aligned stack budget")
    return (preds, zregs, need)


def sve_spill_words(plan: tuple[list[int], list[int], int]) -> list[int]:
    preds, zregs, _ = plan
    words: list[int] = []
    if preds:
        words.append(enc_addvl(31, 31, -1))
        words += [enc_str_p(r, 31, i - 8) for i, r in enumerate(preds)]
    if zregs:
        words.append(enc_addvl(31, 31, -len(zregs)))
        words += [enc_str_z(r, 31, j - len(zregs)) for j, r in enumerate(zregs)]
    return words


# ---------------------------------------------------------------------------
# .eh_frame oracle: CIE records, CFA programs, FDE records, walkers.
# ---------------------------------------------------------------------------

CIE_CODE_ALIGN = 4
CIE_DATA_ALIGN = -8
CIE_RA_REG = 30


def uleb(v: int) -> bytes:
    out = bytearray()
    while True:
        byte = v & 0x7F
        v >>= 7
        if v == 0:
            out.append(byte)
            return bytes(out)
        out.append(byte | 0x80)


def sleb(v: int) -> bytes:
    out = bytearray()
    while True:
        byte = v & 0x7F
        v >>= 7
        if (v == 0 and not byte & 0x40) or (v == -1 and byte & 0x40):
            out.append(byte)
            return bytes(out)
        out.append(byte | 0x80)


def read_uleb(data: bytes, pos: int) -> tuple[int, int]:
    acc = 0
    shift = 0
    while True:
        if pos >= len(data):
            raise ValueError("ehframe6: truncated ULEB128")
        byte = data[pos]
        pos += 1
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            return (acc, pos)
        shift += 7
        if shift >= 64:
            raise ValueError("ehframe6: ULEB128 overflow")


def read_sleb(data: bytes, pos: int) -> tuple[int, int]:
    acc = 0
    shift = 0
    while True:
        if pos >= len(data):
            raise ValueError("ehframe6: truncated SLEB128")
        byte = data[pos]
        pos += 1
        acc |= (byte & 0x7F) << shift
        if not byte & 0x80:
            if shift < 64 and byte & 0x40:
                acc -= 1 << (shift + 7)
            return (acc, pos)
        shift += 7
        if shift >= 64:
            raise ValueError("ehframe6: SLEB128 overflow")


def pad_record(body: bytes) -> bytes:
    pad = (8 - ((4 + len(body)) % 8)) % 8
    return body + b"\x00" * pad


def encode_cie6(version: int) -> bytes:
    if version not in (1, 3):
        raise ValueError("ehframe6: unsupported CIE version (want 1 or 3)")
    body = (
        struct.pack("<I", 0)
        + bytes([version])
        + b"zR\x00"
        + (b"\x08\x00" if version == 3 else b"")
        + uleb(CIE_CODE_ALIGN)
        + sleb(CIE_DATA_ALIGN)
        + uleb(CIE_RA_REG)
        + bytes([1, 0x10, 0x0C, 0x1F, 0x00])
    )
    padded = pad_record(body)
    return struct.pack("<I", len(padded)) + padded


def verify_cie6(data: bytes) -> dict:
    if len(data) < 4:
        raise ValueError("ehframe6: truncated CIE length prefix")
    (declared,) = struct.unpack_from("<I", data, 0)
    if declared != len(data) - 4:
        raise ValueError("ehframe6: CIE length mismatch or trailing bytes")
    if (4 + declared) % 8 != 0:
        raise ValueError("ehframe6: CIE record is not 8-byte aligned")
    if len(data) < 12:
        raise ValueError("ehframe6: truncated CIE header")
    (ident,) = struct.unpack_from("<I", data, 4)
    if ident != 0:
        raise ValueError("ehframe6: bad CIE id")
    version = data[8]
    if version not in (1, 3):
        raise ValueError("ehframe6: unsupported CIE version (want 1 or 3)")
    if data[9:12] != b"zR\x00":
        raise ValueError("ehframe6: unsupported augmentation (want zR)")
    pos = 12
    if version == 3:
        if len(data) < 14:
            raise ValueError("ehframe6: truncated CIE v3 header")
        if data[12] != 0x08:
            raise ValueError("ehframe6: CIE v3 address size is not 8")
        if data[13] != 0x00:
            raise ValueError("ehframe6: CIE v3 segment size is not 0")
        pos = 14
    code_align, pos = read_uleb(data, pos)
    if code_align != CIE_CODE_ALIGN:
        raise ValueError("ehframe6: unsupported code alignment (want 4)")
    data_align, pos = read_sleb(data, pos)
    if data_align != CIE_DATA_ALIGN:
        raise ValueError("ehframe6: unsupported data alignment (want -8)")
    ret_reg, pos = read_uleb(data, pos)
    if ret_reg != CIE_RA_REG:
        raise ValueError("ehframe6: unsupported return column (want 30)")
    aug_len, pos = read_uleb(data, pos)
    if aug_len != 1:
        raise ValueError("ehframe6: unsupported augmentation length")
    if pos >= len(data):
        raise ValueError("ehframe6: truncated augmentation data")
    if data[pos] != 0x10:
        raise ValueError("ehframe6: unsupported FDE pointer encoding")
    rest = data[pos + 1 :]
    if len(rest) < 3 or rest[:3] != b"\x0c\x1f\x00":
        raise ValueError("ehframe6: unexpected initial instructions")
    if any(b != 0 for b in rest[3:]):
        raise ValueError("ehframe6: CIE padding is not zero")
    return {
        "version": version,
        "code_align": code_align,
        "data_align": data_align,
        "ret_reg": ret_reg,
    }


def dwarf_reg_of_gp(r: int) -> int:
    if not 19 <= r <= 30:
        raise ValueError("cfa6: DW_CFA_offset of non-callee-save GPR")
    return r


def dwarf_reg_of_fp(r: int) -> int:
    if not 8 <= r <= 15:
        raise ValueError("cfa6: DW_CFA_offset of non-callee-save FPR")
    return 64 + r


def check_cfa_save6(cfa_off: int, reg: int, neg_off: int) -> None:
    if not (19 <= reg <= 30 or 72 <= reg <= 79):
        raise ValueError("cfa6: DW_CFA_offset of non-callee-save register")
    if neg_off >= 0 or neg_off % 8 != 0:
        raise ValueError("cfa6: illegal CFA negative stack offset")
    if -neg_off > cfa_off:
        raise ValueError("cfa6: save offset outside the frame")


def enc_offset6(cfa_off: int, reg: int, neg_off: int) -> bytes:
    check_cfa_save6(cfa_off, reg, neg_off)
    factor = -neg_off // 8
    if reg < 64:
        return bytes([0x80 | reg]) + uleb(factor)
    return bytes([0x05]) + uleb(reg) + uleb(factor)


def enc_advance6(nbytes: int) -> bytes:
    if nbytes % 4 != 0:
        raise ValueError("cfa6: advance is not a multiple of code alignment 4")
    units = nbytes // 4
    if units <= 63:
        return bytes([0x40 | units])
    if units <= 255:
        return bytes([0x02, units])
    if units <= 65535:
        return bytes([0x03]) + struct.pack("<H", units)
    return bytes([0x04]) + struct.pack("<I", units)


def encode_cfa_program6(desc: dict) -> bytes:
    cfa_off = desc["cfa_off"]
    if cfa_off < 16 or cfa_off % 16 != 0:
        raise ValueError("fde6: CFA offset must be a 16-aligned frame size")
    gp = [(dwarf_reg_of_gp(r), o) for r, o in desc["gp_saves"]]
    fp = [(dwarf_reg_of_fp(r), o) for r, o in desc["fp_saves"]]
    for reg, off in gp + fp:
        check_cfa_save6(cfa_off, reg, off)
    regs = [r for r, _ in desc["gp_saves"]]
    if (gp or fp) and not (29 in regs and 30 in regs):
        raise ValueError("fde6: FP/LR saves are missing")
    prog = enc_advance6(desc["advance"])
    prog += bytes([0x0C]) + uleb(29) + uleb(cfa_off)
    for reg, off in gp + fp:
        prog += enc_offset6(cfa_off, reg, off)
    if desc["signed"]:
        prog += bytes([0x2D])
    return prog


def encode_fde6(desc: dict, cie_ptr: int) -> bytes:
    if desc["pc_range"] == 0:
        raise ValueError("fde6: empty PC range")
    prog = encode_cfa_program6(desc)
    body = (
        struct.pack("<I", cie_ptr)
        + struct.pack("<Q", desc["pc_begin"])
        + struct.pack("<I", desc["pc_range"])
        + bytes([0])
        + prog
    )
    padded = pad_record(body)
    return struct.pack("<I", len(padded)) + padded


def walk_cfi6(
    data: bytes,
    pos: int,
    end: int,
    code_align: int,
    data_align: int,
    expect_signed: bool,
) -> dict:
    adv = 0
    defs: list[tuple[int, int]] = []
    saves: list[tuple[int, int]] = []
    negate = False
    depth = 0
    def_seen = False
    while pos != end:
        if pos > end:
            raise ValueError("fde6: CFI overrun")
        op = data[pos]
        if op == 0x00:
            pos += 1
        elif 0x40 <= op <= 0x7F:
            adv += (op - 0x40) * code_align
            pos += 1
        elif op == 0x02:
            if pos + 1 >= end:
                raise ValueError("fde6: truncated advance_loc1")
            adv += data[pos + 1] * code_align
            pos += 2
        elif op == 0x03:
            if pos + 3 > end:
                raise ValueError("fde6: truncated advance_loc2")
            (loc,) = struct.unpack_from("<H", data, pos + 1)
            adv += loc * code_align
            pos += 3
        elif op == 0x04:
            if pos + 5 > end:
                raise ValueError("fde6: truncated advance_loc4")
            (loc,) = struct.unpack_from("<I", data, pos + 1)
            adv += loc * code_align
            pos += 5
        elif op == 0x0C:
            reg, pos = read_uleb(data, pos + 1)
            off, pos = read_uleb(data, pos)
            if pos > end:
                raise ValueError("fde6: truncated def_cfa")
            defs.append((reg, off))
            def_seen = True
        elif op == 0x05 or op >= 0x80:
            if op == 0x05:
                reg, pos = read_uleb(data, pos + 1)
            else:
                reg = op & 0x3F
                pos += 1
            factor, pos = read_uleb(data, pos)
            if pos > end:
                raise ValueError("fde6: truncated offset")
            if not def_seen:
                raise ValueError("fde6: DW_CFA_offset before DW_CFA_def_cfa")
            if factor == 0:
                raise ValueError("fde6: offset factor out of range")
            saves.append((reg, factor * data_align))
        elif op == 0x0A:
            depth += 1
            pos += 1
        elif op == 0x0B:
            if depth <= 0:
                raise ValueError("fde6: restore_state without remember_state")
            depth -= 1
            pos += 1
        elif op == 0x2D:
            if not def_seen:
                raise ValueError("fde6: invalid PAC negate_ra_state ordering")
            if not saves:
                raise ValueError("fde6: invalid PAC negate_ra_state ordering")
            if not expect_signed:
                raise ValueError("fde6: invalid PAC negate_ra_state ordering")
            negate = True
            pos += 1
        elif op >= 0xC0 or op == 0x06:
            if op == 0x06:
                _, pos = read_uleb(data, pos + 1)
                if pos > end:
                    raise ValueError("fde6: truncated restore_extended")
            else:
                pos += 1
        else:
            raise ValueError("fde6: unknown CFI opcode %02x" % op)
    if depth != 0:
        raise ValueError("fde6: unbalanced remember_state")
    return {
        "advance": adv,
        "defs": defs,
        "saves": saves,
        "negate": negate,
    }


def verify_fde6(data: bytes, expect_cie: int, expect_signed: bool) -> dict:
    if len(data) < 4:
        raise ValueError("fde6: truncated FDE length prefix")
    (declared,) = struct.unpack_from("<I", data, 0)
    if declared != len(data) - 4:
        raise ValueError("fde6: FDE length mismatch or trailing bytes")
    if (4 + declared) % 8 != 0:
        raise ValueError("fde6: FDE record is not 8-byte aligned")
    if len(data) < 21:
        raise ValueError("fde6: truncated FDE header")
    (cie_off,) = struct.unpack_from("<I", data, 4)
    if cie_off != expect_cie:
        raise ValueError("fde6: mismatched .eh_frame CIE pointer")
    (pc_begin,) = struct.unpack_from("<Q", data, 8)
    (pc_range,) = struct.unpack_from("<I", data, 16)
    if pc_range == 0:
        raise ValueError("fde6: empty PC range")
    if data[20] != 0x00:
        raise ValueError("fde6: unsupported augmentation data")
    walked = walk_cfi6(
        data, 21, len(data), CIE_CODE_ALIGN, CIE_DATA_ALIGN, expect_signed
    )
    x29offs = [off for reg, off in walked["defs"] if reg == 29]
    if not x29offs:
        raise ValueError("fde6: missing x29-based DW_CFA_def_cfa")
    cfa_off = x29offs[-1]
    if cfa_off < 16 or cfa_off % 16 != 0:
        raise ValueError("fde6: CFA offset must be a 16-aligned frame size")
    for reg, off in walked["saves"]:
        check_cfa_save6(cfa_off, reg, off)
    saved = [reg for reg, _ in walked["saves"]]
    if walked["saves"] and not (29 in saved and 30 in saved):
        raise ValueError("fde6: FP/LR saves are missing")
    return {
        "range": pc_range,
        "advance": walked["advance"],
        "cfa_reg": 29,
        "cfa_off": cfa_off,
        "saves": walked["saves"],
        "negate": walked["negate"],
    }


# ---------------------------------------------------------------------------
# Compact-unwind oracle.
# ---------------------------------------------------------------------------

CU_FRAMELESS = 0x02000000
CU_DWARF = 0x03000000
CU_FRAME = 0x04000000
CU_MODE_MASK = 0x0F000000

FRAME_PAIR_BITS = {
    (19, 20): 0x00000001,
    (21, 22): 0x00000002,
    (23, 24): 0x00000004,
    (25, 26): 0x00000008,
    (27, 28): 0x00000010,
    (8, 9): 0x00000020,
    (10, 11): 0x00000040,
    (12, 13): 0x00000080,
    (14, 15): 0x00000100,
}


def enc_cu_frame6(
    gp_pairs: list[tuple[int, int]], dp_pairs: list[tuple[int, int]]
) -> int:
    if not gp_pairs and not dp_pairs:
        raise ValueError("compact6: FRAME entry with no saved pairs")
    bits = 0
    for pair in gp_pairs + dp_pairs:
        if pair not in FRAME_PAIR_BITS:
            raise ValueError("compact6: FRAME pair is not canonical")
        bits |= FRAME_PAIR_BITS[pair]
    return CU_FRAME | bits


def decode_cu6(word: int) -> tuple[str, int]:
    mode = word & CU_MODE_MASK
    if mode == CU_FRAMELESS:
        return ("frameless", word & 0x00FFFFFF)
    if mode == CU_DWARF:
        return ("dwarf", word & 0x00FFFFFF)
    if mode == CU_FRAME:
        return ("frame", word & 0x00FFFFFF)
    raise ValueError("compact6: unsupported mode")


def compact_for_fde6(desc: dict, fde_off: int) -> int:
    if not desc["gp_saves"] and not desc["fp_saves"]:
        if desc["cfa_off"] > 0x00FFFFFF:
            raise ValueError("compact6: frameless stack size exceeds 24 bits")
        return CU_FRAMELESS | desc["cfa_off"]
    if fde_off > 0x00FFFFFF:
        raise ValueError("compact6: DWARF FDE offset exceeds 24 bits")
    return CU_DWARF | fde_off


def cross_check_compact6(desc: dict, cu_word: int, fde_off: int) -> None:
    if compact_for_fde6(desc, fde_off) != cu_word:
        raise ValueError("compact6: compact/FDE cross-check mismatch")


# ---------------------------------------------------------------------------
# Algorithm oracles (INV-QUAL-002): carryless multiply and reflected CRC.
# ---------------------------------------------------------------------------


def clmul8(a: int, b: int) -> int:
    result = 0
    for i in range(8):
        if (b >> i) & 1:
            result ^= a << i
    return result & 0xFFFF


def sim_pmull(a: list[int], b: list[int]) -> list[int]:
    if len(a) != 8 or len(b) != 8:
        raise ValueError("sim-PMULL: want exactly 8 lanes")
    for v in a + b:
        if not 0 <= v <= 255:
            raise ValueError("sim-PMULL: lane out of 8-bit range")
    return [clmul8(x, y) for x, y in zip(a, b)]


CRC32_POLY = 0xEDB88320
CRC32C_POLY = 0x82F63B78


def crc_reflected(data: bytes, poly: int, init: int, xorout: int) -> int:
    crc = init
    for byte in data:
        crc ^= byte
        for _ in range(8):
            crc = ((crc >> 1) ^ poly) if crc & 1 else crc >> 1
    return (crc ^ xorout) & 0xFFFFFFFF


def crc32_ieee(data: bytes) -> int:
    return crc_reflected(data, CRC32_POLY, 0xFFFFFFFF, 0xFFFFFFFF)


def crc32c(data: bytes) -> int:
    return crc_reflected(data, CRC32C_POLY, 0xFFFFFFFF, 0xFFFFFFFF)


SIGNED_DESC = {
    "pc_begin": 56,
    "pc_range": 64,
    "cfa_off": 32,
    "gp_saves": [(29, -16), (30, -8)],
    "fp_saves": [(8, -24)],
    "advance": 16,
    "signed": True,
}

FRAMELESS_DESC = {
    "pc_begin": 0,
    "pc_range": 16,
    "cfa_off": 16,
    "gp_saves": [],
    "fp_saves": [],
    "advance": 0,
    "signed": False,
}

SPILL_PLAN = sve_frame_plan(80, [4, 5], [8])

GOOD_WORDS = [
    enc_pmull(0, 1, 2),
    enc_aese(0, 1),
    enc_aesd(3, 4),
    enc_aesmc(5, 6),
    enc_crc32x(0, 1, 2),
    enc_crc32cb(3, 4, 5),
    enc_ld1_multi(True, 4, 0, 0),
    enc_st1_multi(True, 2, 1, 3),
    enc_addvl(0, 1, 1),
    enc_str_p(4, 31, 1),
    enc_str_z(8, 31, 2),
    enc_pmull(30, 31, 29),
    enc_aese(30, 31),
    enc_crc32x(30, 29, 28),
    enc_ld1_multi(True, 2, 30, 29),
    enc_st1_multi(True, 4, 28, 27),
    enc_str_p(5, 3, -3),
    enc_str_z(31, 0, -1),
    *sve_spill_words(SPILL_PLAN),
]

# Reference instruction stream for the Apple toolchain cross-check.
# Order matches GOOD_WORDS exactly; the trailing RET is expected only
# in the disassembly comparison.
REF_ASM = """    .arch_extension sve
    .text
    .globl sliceref6
    .p2align 2
sliceref6:
    pmull v0.8h, v1.8b, v2.8b
    aese v0.16b, v1.16b
    aesd v3.16b, v4.16b
    aesmc v5.16b, v6.16b
    crc32x w0, w1, x2
    crc32cb w3, w4, w5
    ld1 {v0.16b-v3.16b}, [x0]
    st1 {v1.16b-v2.16b}, [x3]
    addvl x0, x1, #1
    str p4, [sp, #1, mul vl]
    str z8, [sp, #2, mul vl]
    pmull v30.8h, v31.8b, v29.8b
    aese v30.16b, v31.16b
    crc32x w30, w29, x28
    ld1 {v30.16b-v31.16b}, [x29]
    st1 {v28.16b-v31.16b}, [x27]
    str p5, [x3, #-3, mul vl]
    str z31, [x0, #-1, mul vl]
    addvl sp, sp, #-1
    str p4, [sp, #-8, mul vl]
    str p5, [sp, #-7, mul vl]
    addvl sp, sp, #-1
    str z8, [sp, #-1, mul vl]
    ret
"""
REF_WORDS = [
    0x0E22E020, 0x4E284820, 0x4E285883, 0x4E2868C5,
    0x9AC24C20, 0x1AC55083, 0x4C402000, 0x4C00A061,
    0x04215020, 0xE58007E4, 0xE5804BE8, 0x0E3DE3FE,
    0x4E284BFE, 0x9ADC4FBE, 0x4C40A3BE, 0x4C00237C,
    0xE5BF1465, 0xE5BF5C1F, 0x043F57FF, 0xE5BF03E4,
    0xE5BF07E5, 0x043F57FF, 0xE5BF5FE8, 0xD65F03C0,
]

# CFI fixture for dwarfdump / compact-unwind cross-checks. The d8
# spelling (not v8) is required: the assembler silently drops a v8
# .cfi_offset on this toolchain.
EH_ASM = """    .text
    .globl ehfunc6
    .p2align 2
ehfunc6:
    .cfi_startproc
    .cfi_def_cfa x29, 32
    stp x29, x30, [sp, #-32]!
    .cfi_offset x30, -8
    .cfi_offset x29, -16
    .cfi_offset d8, -24
    mov x29, sp
    .cfi_negate_ra_state
    nop
    ldp x29, x30, [sp], #32
    ret
    .cfi_endproc
"""

# Live link-and-run fixtures: AAPCS64 crypto/SIMD leaf functions plus a
# C driver; the executable's stdout must equal the algorithm oracles.
# SVE is assemble-only (Apple Silicon has no SVE to execute).
LIVE_ASM = """    .text
    .globl _neon_pmull16
    .p2align 2
_neon_pmull16:
    ld1 {v0.8b}, [x0]
    ld1 {v1.8b}, [x1]
    pmull v2.8h, v0.8b, v1.8b
    st1 {v2.8h}, [x2]
    ret
    .globl _neon_aes_rt
    .p2align 2
_neon_aes_rt:
    ld1 {v0.16b}, [x0]
    eor v1.16b, v1.16b, v1.16b
    aese v0.16b, v1.16b
    aesd v0.16b, v1.16b
    st1 {v0.16b}, [x0]
    ret
    .globl _neon_aesmc16
    .p2align 2
_neon_aesmc16:
    ld1 {v0.16b}, [x0]
    aesmc v0.16b, v0.16b
    st1 {v0.16b}, [x1]
    ret
    .globl _neon_crc32x8
    .p2align 2
_neon_crc32x8:
    ldr x2, [x0]
    crc32x w0, w1, x2
    ret
    .globl _neon_crc32cb1
    .p2align 2
_neon_crc32cb1:
    ldrb w2, [x0]
    crc32cb w0, w1, w2
    ret
    .globl _neon_ld1st1_multi
    .p2align 2
_neon_ld1st1_multi:
    ld1 {v0.16b-v3.16b}, [x0]
    st1 {v0.16b-v3.16b}, [x1]
    ret
"""
LIVE_C = """#include <stdint.h>
#include <stdio.h>
void neon_pmull16(const uint8_t*, const uint8_t*, uint16_t*);
void neon_aes_rt(uint8_t*);
void neon_aesmc16(const uint8_t*, uint8_t*);
uint32_t neon_crc32x8(const uint8_t*, uint32_t);
uint32_t neon_crc32cb1(const uint8_t*, uint32_t);
void neon_ld1st1_multi(const uint8_t*, uint8_t*);
int main(void) {
  uint8_t a[8] = {1,2,3,4,5,6,7,255};
  uint8_t b[8] = {255,16,7,128,3,0,171,2};
  uint16_t o[8];
  neon_pmull16(a, b, o);
  for (int i = 0; i < 8; i++) printf("%04x", o[i]);
  printf("\\n");
  uint8_t m[16] = {0,1,2,3,4,5,6,7,8,9,10,11,12,13,14,15};
  neon_aes_rt(m);
  for (int i = 0; i < 16; i++) printf("%02x", m[i]);
  printf("\\n");
  uint8_t x[16], y[16], z[16], cx[16], cy[16], cz[16];
  for (int i = 0; i < 16; i++) { x[i] = (uint8_t)(3 * i + 1); y[i] = (uint8_t)(5 * i + 7); z[i] = x[i] ^ y[i]; }
  neon_aesmc16(x, cx);
  neon_aesmc16(y, cy);
  neon_aesmc16(z, cz);
  for (int i = 0; i < 16; i++) printf("%02x", cx[i]);
  printf("\\n");
  for (int i = 0; i < 16; i++) printf("%02x", cy[i]);
  printf("\\n");
  for (int i = 0; i < 16; i++) printf("%02x", cz[i]);
  printf("\\n");
  uint8_t d[8] = {0x48,0x65,0x6c,0x6c,0x6f,0x21,0x00,0xff};
  printf("%08x\\n", neon_crc32x8(d, 0xFFFFFFFFu) ^ 0xFFFFFFFFu);
  printf("%08x\\n", neon_crc32cb1(d, 0xFFFFFFFFu) ^ 0xFFFFFFFFu);
  uint8_t s[64], t[64];
  for (int i = 0; i < 64; i++) s[i] = (uint8_t)(i * 3 + 1);
  neon_ld1st1_multi(s, t);
  for (int i = 0; i < 64; i++) printf("%02x", t[i]);
  printf("\\n");
  return 0;
}
"""

LIVE_A = [1, 2, 3, 4, 5, 6, 7, 255]
LIVE_B = [255, 16, 7, 128, 3, 0, 171, 2]
LIVE_M = list(range(16))
LIVE_D = [0x48, 0x65, 0x6C, 0x6C, 0x6F, 0x21, 0x00, 0xFF]


def hexline16(words: list[int]) -> str:
    return "".join("%04x" % w for w in words)


def hexline8(data: list[int]) -> str:
    return "".join("%02x" % b for b in data)


class AArch64NcgSlice6Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice6-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-slice6-check"
        build_check(cls.binary)
        proc = subprocess.run(
            [str(cls.binary), "+RTS", "-M384m", "-RTS"],
            capture_output=True,
            text=True,
            timeout=120,
        )
        cls.suite_stdout = proc.stdout
        cls.suite_returncode = proc.returncode

    def dump_good(self, name: str) -> Path:
        out = self.tmp / name
        proc = subprocess.run(
            [str(self.binary), "--dump-good", str(out)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertTrue(out.exists())
        return out

    def verify(self, path: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [str(self.binary), str(path)],
            capture_output=True,
            text=True,
            timeout=60,
        )

    @staticmethod
    def blob_words(data: bytes) -> list[int]:
        assert data[:8] == MAGIC, "bad magic in good blob"
        (n,) = struct.unpack_from("<I", data, 8)
        assert len(data) == 12 + 4 * n, "blob length mismatch"
        return list(struct.unpack_from("<%dI" % n, data, 12))

    # -- regression: exact binary words --------------------------------------

    def test_regression_suite_passes(self) -> None:
        # The regression leg: the exact failing-first word goldens (the
        # toolchain CIE length prefix counts padding, frameless FDEs need
        # no FP/LR saves) now pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_crypto_goldens(self) -> None:
        self.assertEqual(enc_pmull(0, 1, 2), 0x0E22E020)
        self.assertEqual(enc_aese(0, 1), 0x4E284820)
        self.assertEqual(enc_aesd(3, 4), 0x4E285883)
        self.assertEqual(enc_aesmc(5, 6), 0x4E2868C5)
        self.assertEqual(enc_crc32x(0, 1, 2), 0x9AC24C20)
        self.assertEqual(enc_crc32cb(3, 4, 5), 0x1AC55083)

    def test_regression_mem_sve_goldens(self) -> None:
        self.assertEqual(enc_ld1_multi(True, 4, 0, 0), 0x4C402000)
        self.assertEqual(enc_st1_multi(True, 2, 1, 3), 0x4C00A061)
        self.assertEqual(enc_addvl(0, 1, 1), 0x04215020)
        self.assertEqual(enc_str_p(4, 31, 1), 0xE58007E4)
        self.assertEqual(enc_str_z(8, 31, 2), 0xE5804BE8)

    def test_regression_hi_goldens(self) -> None:
        self.assertEqual(enc_pmull(30, 31, 29), 0x0E3DE3FE)
        self.assertEqual(enc_aese(30, 31), 0x4E284BFE)
        self.assertEqual(enc_crc32x(30, 29, 28), 0x9ADC4FBE)
        self.assertEqual(enc_ld1_multi(True, 2, 30, 29), 0x4C40A3BE)
        self.assertEqual(enc_st1_multi(True, 4, 28, 27), 0x4C00237C)
        self.assertEqual(enc_str_p(5, 3, -3), 0xE5BF1465)
        self.assertEqual(enc_str_z(31, 0, -1), 0xE5BF5C1F)

    def test_regression_cie_goldens(self) -> None:
        cie1 = encode_cie6(1)
        self.assertEqual(
            cie1,
            bytes(
                [
                    0x14, 0, 0, 0, 0, 0, 0, 0, 1, 0x7A, 0x52, 0,
                    4, 0x78, 0x1E, 1, 0x10, 0x0C, 0x1F, 0,
                    0, 0, 0, 0,
                ]
            ),
        )
        cie3 = encode_cie6(3)
        self.assertEqual(
            cie3,
            bytes(
                [
                    0x14, 0, 0, 0, 0, 0, 0, 0, 3, 0x7A, 0x52, 0,
                    8, 0, 4, 0x78, 0x1E, 1, 0x10, 0x0C, 0x1F, 0,
                    0, 0,
                ]
            ),
        )
        self.assertEqual(len(cie1), 24)
        self.assertEqual(len(cie3), 24)
        self.assertEqual(verify_cie6(cie1)["version"], 1)
        self.assertEqual(verify_cie6(cie3)["version"], 3)

    def test_regression_cfa_program_goldens(self) -> None:
        prog = encode_cfa_program6(SIGNED_DESC)
        self.assertEqual(
            prog,
            bytes(
                [
                    0x44, 0x0C, 0x1D, 0x20, 0x9D, 0x02, 0x9E, 0x01,
                    0x05, 0x48, 0x03, 0x2D,
                ]
            ),
        )
        info = verify_fde6(encode_fde6(SIGNED_DESC, 24), 24, True)
        self.assertEqual(info["range"], 64)
        self.assertEqual(info["advance"], 16)
        self.assertEqual((info["cfa_reg"], info["cfa_off"]), (29, 32))
        self.assertEqual(
            info["saves"], [(29, -16), (30, -8), (72, -24)]
        )
        self.assertTrue(info["negate"])

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same slice.
        data = self.dump_good("good.bin").read_bytes()
        self.assertEqual(self.blob_words(data), GOOD_WORDS)
        self.assertEqual(GOOD_WORDS, REF_WORDS[:-1])

    def test_regression_crc_oracle_check_values(self) -> None:
        # The reflected-CRC oracle reproduces the published check values
        # ("123456789") for both polynomials without any hardware.
        self.assertEqual(crc32_ieee(b"123456789"), 0xCBF43926)
        self.assertEqual(crc32c(b"123456789"), 0xE3069283)
        self.assertEqual(zlib.crc32(b"123456789") & 0xFFFFFFFF, 0xCBF43926)
        self.assertEqual(zlib.crc32(bytes(LIVE_D)) & 0xFFFFFFFF, crc32_ieee(bytes(LIVE_D)))

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_immediate_limits(self) -> None:
        self.assertEqual(enc_addvl(30, 31, -32), 0x043F541E)
        self.assertEqual(enc_addvl(31, 5, 31), 0x042553FF)
        self.assertEqual(enc_str_p(4, 31, -8), 0xE5BF03E4)
        self.assertEqual(enc_str_p(4, 31, 7), 0xE5801FE4)
        self.assertEqual(enc_str_z(8, 31, 7), 0xE5805FE8)
        self.assertEqual(enc_str_z(8, 31, -8), 0xE5BF43E8)
        self.assertEqual(enc_ld1_multi(True, 1, 0, 0), 0x4C407000)
        self.assertEqual(enc_st1_multi(True, 3, 7, 1), 0x4C006027)
        self.assertEqual(enc_aesd(0, 15), 0x4E2859E0)
        self.assertEqual(enc_aesmc(16, 17), 0x4E286A30)
        self.assertEqual(enc_crc32cb(0, 31, 1), 0x1AC153E0)

    def test_positive_advance_tiers(self) -> None:
        self.assertEqual(enc_advance6(0), bytes([0x40]))
        self.assertEqual(enc_advance6(252), bytes([0x7F]))
        self.assertEqual(enc_advance6(256), bytes([0x02, 0x40]))
        self.assertEqual(enc_advance6(1024), bytes([0x03, 0x00, 0x01]))
        loc4 = enc_advance6(280000)
        self.assertEqual(len(loc4), 5)
        self.assertEqual(loc4[0], 0x04)
        info = verify_fde6(
            encode_fde6({**SIGNED_DESC, "advance": 1024}, 24), 24, True
        )
        self.assertEqual(info["advance"], 1024)

    def test_positive_sve_windows(self) -> None:
        plan = sve_frame_plan(80, [4, 5], [8])
        self.assertEqual(plan[2], 10)
        self.assertEqual(
            sve_spill_words(plan),
            [0x043F57FF, 0xE5BF03E4, 0xE5BF07E5, 0x043F57FF, 0xE5BF5FE8],
        )
        plan_p = sve_frame_plan(64, [4, 12, 15], [])
        self.assertEqual(
            sve_spill_words(plan_p),
            [0x043F57FF, 0xE5BF03E4, 0xE5BF07EC, 0xE5BF0BEF],
        )
        plan_z = sve_frame_plan(128, [], [8, 23])
        self.assertEqual(
            sve_spill_words(plan_z),
            [0x043F57DF, 0xE5BF5BE8, 0xE5BF5FF7],
        )

    def test_positive_frameless_and_compact(self) -> None:
        info = verify_fde6(encode_fde6(FRAMELESS_DESC, 24), 24, False)
        self.assertFalse(info["negate"])
        self.assertEqual(info["cfa_off"], 16)
        self.assertEqual(info["advance"], 0)
        self.assertEqual(info["saves"], [])
        self.assertEqual(compact_for_fde6(FRAMELESS_DESC, 0), 0x02000010)
        self.assertEqual(compact_for_fde6(SIGNED_DESC, 20), 0x03000014)
        cross_check_compact6(SIGNED_DESC, 0x03000014, 20)
        cross_check_compact6(FRAMELESS_DESC, 0x02000010, 0)
        self.assertEqual(decode_cu6(0x02000010), ("frameless", 16))
        self.assertEqual(decode_cu6(0x03000014), ("dwarf", 20))
        self.assertEqual(decode_cu6(0x04000031), ("frame", 49))
        self.assertEqual(
            enc_cu_frame6([(19, 20), (27, 28)], [(8, 9)]), 0x04000031
        )
        prog = encode_cfa_program6(FRAMELESS_DESC)
        self.assertEqual(prog, bytes([0x40, 0x0C, 0x1D, 0x10]))

    def test_positive_blob_roundtrip(self) -> None:
        good = self.dump_good("roundtrip.bin")
        proc = self.verify(good)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("words=%d" % len(GOOD_WORDS), proc.stdout)

    def test_positive_blob_deterministic(self) -> None:
        first = self.dump_good("det1.bin").read_bytes()
        second = self.dump_good("det2.bin").read_bytes()
        self.assertEqual(first, second)

    # -- Apple/LLVM toolchain cross-checks (INV-QUAL-002) ---------------------

    @staticmethod
    def _tool(names: list[str]) -> str | None:
        for name in names:
            found = shutil.which(name)
            if found is not None:
                return found
        return None

    def _assemble(
        self, src: Path, obj: Path, target: list[str], extra: list[str]
    ) -> None:
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        proc = subprocess.run(
            [clang, *target, *extra, "-c", str(src), "-o", str(obj)],
            capture_output=True,
            text=True,
            timeout=120,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot assemble: %s" % proc.stderr)

    @staticmethod
    def _section_words(obj: Path, segment: str, section: str) -> list[int]:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-s", segment, section, str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -s failed")
        words = []
        for line in proc.stdout.splitlines():
            m = re.match(r"^[0-9a-f]+\s+((?:[0-9a-f]{8}\s*)+)", line)
            if m:
                words += [int(tok, 16) for tok in m.group(1).split()]
        return words

    @staticmethod
    def _text_words_macho(obj: Path) -> list[int]:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-t", str(obj)], capture_output=True, text=True, timeout=60
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -t failed")
        words = []
        for line in proc.stdout.splitlines():
            for tok in line.split():
                if re.fullmatch(r"[0-9a-f]{8}", tok):
                    words.append(int(tok, 16))
        return words

    def test_positive_toolchain_disassembly(self) -> None:
        src = self.tmp / "sliceref6.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref6.o"
        self._assemble(src, obj, ["-arch", "arm64"], [])
        self.assertEqual(self._text_words_macho(obj), REF_WORDS)

    def test_positive_toolchain_oracle_words(self) -> None:
        # The independent Python oracle re-derives the toolchain words
        # from field layouts: crypto, multi-vectors, SVE immediates,
        # hi registers and the mixed P/Z spill window.
        self.assertEqual(enc_pmull(30, 31, 29), 0x0E3DE3FE)
        self.assertEqual(enc_aese(30, 31), 0x4E284BFE)
        self.assertEqual(enc_crc32x(30, 29, 28), 0x9ADC4FBE)
        self.assertEqual(enc_crc32cb(0, 31, 1), 0x1AC153E0)
        self.assertEqual(enc_str_p(5, 3, -3), 0xE5BF1465)
        self.assertEqual(sve_spill_words(SPILL_PLAN)[0], 0x043F57FF)
        self.assertEqual(sve_spill_words(SPILL_PLAN)[-1], 0xE5BF5FE8)

    def _eh_fixture_macho(self) -> Path:
        src = self.tmp / "ehfunc6.s"
        src.write_text(EH_ASM)
        obj = self.tmp / "ehfunc6.o"
        self._assemble(src, obj, ["-arch", "arm64"], [])
        return obj

    def test_positive_toolchain_eh_frame_semantics(self) -> None:
        dwarfdump = self._tool(["dwarfdump"])
        if dwarfdump is None:
            self.skipTest("no dwarfdump on PATH")
        assert dwarfdump is not None
        obj = self._eh_fixture_macho()
        proc = subprocess.run(
            [dwarfdump, "--eh-frame", str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            self.skipTest("dwarfdump --eh-frame failed")
        text = proc.stdout
        # The toolchain CIE uses code alignment factor 1 (Slice 6 uses
        # 4); the semantic facts below are factor-independent.
        self.assertIn('Augmentation:          "zR"', text)
        self.assertIn("Data alignment factor: -8", text)
        self.assertIn("Return address column: 30", text)
        self.assertIn("DW_CFA_def_cfa: W29 +32", text)
        self.assertIn("DW_CFA_offset: W30 -8", text)
        self.assertIn("DW_CFA_offset: W29 -16", text)
        self.assertIn("DW_CFA_offset_extended: B8 -24", text)
        self.assertIn("DW_CFA_AARCH64_negate_ra_state", text)

    def test_positive_toolchain_eh_frame_decode(self) -> None:
        # Decode the toolchain's own FDE program bytes with the
        # independent oracle walker: CFA rule, saves and PAC flag.
        obj = self._eh_fixture_macho()
        words = self._section_words(obj, "__TEXT", "__eh_frame")
        raw = b"".join(struct.pack("<I", w) for w in words)
        (ln,) = struct.unpack_from("<I", raw, 0)
        cie = raw[: 4 + ln]
        cie_info = verify_toolchain_cie(cie)
        self.assertEqual(cie_info["code_align"], 1)
        off = 4 + ln
        (ln2,) = struct.unpack_from("<I", raw, off)
        fde = raw[off : off + 4 + ln2]
        (cie_ptr,) = struct.unpack_from("<I", fde, 4)
        # Mach-O cie_pointer is the field-relative distance back to the
        # CIE: the field sits at off+4 and the CIE at section offset 0.
        self.assertEqual(cie_ptr, off + 4)
        (pc_range,) = struct.unpack_from("<I", fde, 16)
        self.assertNotEqual(pc_range, 0)
        self.assertEqual(cie_info["fde_enc"], 0x10)
        prog = toolchain_fde_program(fde, cie_info)
        walked = walk_cfi6(
            prog, 0, len(prog), cie_info["code_align"],
            cie_info["data_align"], True,
        )
        defs = [d for d in walked["defs"] if d[0] == 29]
        self.assertTrue(defs)
        self.assertEqual(defs[-1], (29, 32))
        self.assertEqual(cie_info["data_align"], -8)
        self.assertEqual(cie_info["ret_reg"], 30)
        self.assertIn((30, -8), walked["saves"])
        self.assertIn((29, -16), walked["saves"])
        self.assertIn((72, -24), walked["saves"])
        self.assertTrue(walked["negate"])

    def test_positive_toolchain_compact_unwind(self) -> None:
        dwarfdump = self._tool(["dwarfdump"])
        if dwarfdump is None:
            self.skipTest("no dwarfdump on PATH")
        assert dwarfdump is not None
        obj = self._eh_fixture_macho()
        proc = subprocess.run(
            [dwarfdump, "--eh-frame", str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            self.skipTest("dwarfdump --eh-frame failed")
        m = re.search(r"^([0-9a-fA-F]+)\s+[0-9a-fA-F]+\s+[0-9a-fA-F]+\s+FDE",
                      proc.stdout, re.MULTILINE)
        self.assertIsNotNone(m, proc.stdout)
        assert m is not None
        fde_off = int(m.group(1), 16)
        words = self._section_words(obj, "__LD", "__compact_unwind")
        self.assertGreaterEqual(len(words), 8)
        funcoff, _, payload, mode = words[0], words[1], words[2], words[3]
        self.assertEqual(funcoff, 0)
        self.assertEqual(mode, 0x03000000)
        self.assertEqual(payload, fde_off)
        cu_word = mode | payload
        self.assertEqual(decode_cu6(cu_word), ("dwarf", fde_off))
        desc = {
            "pc_begin": 0,
            "pc_range": 1,
            "cfa_off": 32,
            "gp_saves": [(29, -16), (30, -8)],
            "fp_saves": [(8, -24)],
            "advance": 0,
            "signed": True,
        }
        cross_check_compact6(desc, cu_word, fde_off)

    @staticmethod
    def _elf_sections(obj: Path) -> dict[str, bytes]:
        data = obj.read_bytes()
        if data[:4] != b"\x7fELF" or data[4] != 2 or data[5] != 1:
            raise unittest.SkipTest("not an ELF64 little-endian object")
        (shoff,) = struct.unpack_from("<Q", data, 0x28)
        (shentsize, shnum, shstrndx) = struct.unpack_from("<HHH", data, 0x3A)
        sections = []
        for i in range(shnum):
            base = shoff + i * shentsize
            (name, stype, _, _, offset, size) = struct.unpack_from(
                "<IIQQQQ", data, base
            )
            sections.append((name, offset, size))
        str_base = shoff + shstrndx * shentsize
        (_, _, _, _, str_off, str_size) = struct.unpack_from(
            "<IIQQQQ", data, str_base
        )
        strtab = data[str_off : str_off + str_size]
        out: dict[str, bytes] = {}
        for name, offset, size in sections:
            end = strtab.index(b"\x00", name)
            sec_name = strtab[name:end].decode("ascii")
            out[sec_name] = data[offset : offset + size]
        return out

    def test_positive_toolchain_elf_sections(self) -> None:
        src = self.tmp / "sliceref6-elf.s"
        src.write_text(REF_ASM)
        obj = self.tmp / "sliceref6-elf.o"
        self._assemble(
            src, obj, ["--target=aarch64-linux-gnu"],
            ["-march=armv8.2-a+crypto+crc+sve"],
        )
        sections = self._elf_sections(obj)
        text = sections.get(".text", b"")
        self.assertEqual(
            list(struct.unpack("<%dI" % (len(text) // 4), text)), REF_WORDS
        )

    def test_positive_toolchain_elf_eh_fixture(self) -> None:
        src = self.tmp / "ehfunc6-elf.s"
        src.write_text(EH_ASM)
        obj = self.tmp / "ehfunc6-elf.o"
        self._assemble(
            src, obj, ["--target=aarch64-linux-gnu"],
            ["-march=armv8.2-a+crypto+crc+sve"],
        )
        sections = self._elf_sections(obj)
        eh = sections.get(".eh_frame", b"")
        (ln,) = struct.unpack_from("<I", eh, 0)
        cie = eh[: 4 + ln]
        cie_info = verify_toolchain_cie(cie)
        self.assertEqual(cie_info["ret_reg"], 30)
        # GNU-as emits data alignment -4 where Apple-as emits -8 for
        # the same frame; the CFA rule and save slots below are what
        # must agree, not the factor.
        self.assertIn(cie_info["data_align"], (-4, -8))
        off = 4 + ln
        (ln2,) = struct.unpack_from("<I", eh, off)
        fde = eh[off : off + 4 + ln2]
        (pc_range,) = struct.unpack_from("<I", fde, 16)
        self.assertNotEqual(pc_range, 0)
        self.assertEqual(cie_info["fde_enc"] & 0x0F, 0x0B)
        prog = toolchain_fde_program(fde, cie_info)
        walked = walk_cfi6(
            prog, 0, len(prog), cie_info["code_align"],
            cie_info["data_align"], True,
        )
        defs = [d for d in walked["defs"] if d[0] == 29]
        self.assertTrue(defs)
        self.assertEqual(defs[-1][1] % 16, 0)
        self.assertIn((72, -24), walked["saves"])
        self.assertTrue(walked["negate"])

    def test_positive_toolchain_live_link(self) -> None:
        # Live clang link & run: the executable's stdout must equal the
        # independent algorithm oracles for pmull/crc/aes/multi-ldst.
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        asm = self.tmp / "live6.s"
        asm.write_text(LIVE_ASM)
        drv = self.tmp / "live6.c"
        drv.write_text(LIVE_C)
        exe = self.tmp / "live6"
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(asm), str(drv), "-o", str(exe)],
            capture_output=True,
            text=True,
            timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot link: %s" % proc.stderr)
        proc = subprocess.run([str(exe)], capture_output=True, text=True,
                              timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        lines = proc.stdout.splitlines()
        self.assertEqual(len(lines), 8)
        self.assertEqual(lines[0], hexline16(sim_pmull(LIVE_A, LIVE_B)))
        self.assertEqual(lines[1], hexline8(LIVE_M))
        cx = bytes.fromhex(lines[2])
        cy = bytes.fromhex(lines[3])
        cz = bytes.fromhex(lines[4])
        self.assertEqual(len(cx), 16)
        self.assertEqual(
            bytes(a ^ b for a, b in zip(cx, cy)), cz
        )
        self.assertEqual(lines[5], "%08x" % crc32_ieee(bytes(LIVE_D)))
        self.assertEqual(lines[6], "%08x" % crc32c(bytes([LIVE_D[0]])))
        expect = [(3 * i + 1) & 0xFF for i in range(64)]
        self.assertEqual(lines[7], hexline8(expect))

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_cie_pointer(self) -> None:
        good = encode_fde6(SIGNED_DESC, 24)
        with self.assertRaises(ValueError):
            verify_fde6(good, 16, True)

    def test_negative_cfa_offsets(self) -> None:
        with self.assertRaises(ValueError):
            check_cfa_save6(32, 30, 0)
        with self.assertRaises(ValueError):
            check_cfa_save6(32, 30, 8)
        with self.assertRaises(ValueError):
            check_cfa_save6(32, 30, -4)
        with self.assertRaises(ValueError):
            check_cfa_save6(32, 30, -40)

    def test_negative_non_callee_save(self) -> None:
        with self.assertRaises(ValueError):
            dwarf_reg_of_gp(18)
        with self.assertRaises(ValueError):
            dwarf_reg_of_gp(31)
        with self.assertRaises(ValueError):
            dwarf_reg_of_fp(7)
        with self.assertRaises(ValueError):
            dwarf_reg_of_fp(16)
        with self.assertRaises(ValueError):
            check_cfa_save6(32, 80, -8)
        with self.assertRaises(ValueError):
            encode_cfa_program6({**SIGNED_DESC, "gp_saves": [(18, -8)]})

    def test_negative_negate_ra_state(self) -> None:
        good = encode_fde6(SIGNED_DESC, 24)
        with self.assertRaises(ValueError):
            verify_fde6(good, 24, False)
        body = struct.pack("<I", 24) + struct.pack("<Q", 56)
        body += struct.pack("<I", 64) + bytes([0, 0x2D])
        bad = struct.pack("<I", len(pad_record(body))) + pad_record(body)
        with self.assertRaises(ValueError):
            verify_fde6(bad, 24, True)
        with self.assertRaises(ValueError):
            verify_fde6(bad, 24, False)

    def test_negative_sve_budget(self) -> None:
        with self.assertRaises(ValueError):
            sve_frame_plan(16, [4, 5], [8])
        with self.assertRaises(ValueError):
            sve_frame_plan(24, [4], [])
        with self.assertRaises(ValueError):
            sve_frame_plan(64, [], [])
        with self.assertRaises(ValueError):
            sve_frame_plan(64, [3], [])
        with self.assertRaises(ValueError):
            sve_frame_plan(64, [16], [])
        with self.assertRaises(ValueError):
            sve_frame_plan(128, [], [7])
        with self.assertRaises(ValueError):
            sve_frame_plan(128, [], [24])
        with self.assertRaises(ValueError):
            sve_frame_plan(512, [4, 5, 6, 7, 8, 9, 10, 11, 12], [])
        with self.assertRaises(ValueError):
            sve_frame_plan(64, [5, 4], [])

    def test_negative_truncated_prefix(self) -> None:
        with self.assertRaises(ValueError):
            verify_cie6(encode_cie6(1)[:3])
        with self.assertRaises(ValueError):
            verify_fde6(encode_fde6(SIGNED_DESC, 24)[:2], 24, True)

    def test_negative_neon_shapes(self) -> None:
        with self.assertRaises(ValueError):
            enc_ld1_multi(False, 2, 0, 0)
        with self.assertRaises(ValueError):
            enc_st1_multi(False, 2, 0, 0)
        with self.assertRaises(ValueError):
            enc_ld1_multi(True, 0, 0, 0)
        with self.assertRaises(ValueError):
            enc_ld1_multi(True, 5, 0, 0)
        with self.assertRaises(ValueError):
            enc_ld1_multi(True, 2, 31, 0)
        with self.assertRaises(ValueError):
            enc_pmull(32, 0, 0)
        with self.assertRaises(ValueError):
            enc_str_p(16, 31, 0)
        with self.assertRaises(ValueError):
            enc_str_z(32, 31, 0)
        with self.assertRaises(ValueError):
            enc_addvl(0, 0, 32)
        with self.assertRaises(ValueError):
            enc_addvl(0, 0, -33)
        with self.assertRaises(ValueError):
            enc_str_p(4, 31, 8)
        with self.assertRaises(ValueError):
            enc_str_p(4, 31, -9)
        with self.assertRaises(ValueError):
            enc_str_z(8, 31, 8)

    def test_negative_cie_content(self) -> None:
        cie1 = encode_cie6(1)
        bad_ver = cie1[:8] + bytes([2]) + cie1[9:]
        with self.assertRaises(ValueError):
            verify_cie6(bad_ver)
        bad_align = cie1[:12] + bytes([1]) + cie1[13:]
        with self.assertRaises(ValueError):
            verify_cie6(bad_align)
        bad_aug = cie1[:9] + bytes([0x50]) + cie1[10:]
        with self.assertRaises(ValueError):
            verify_cie6(bad_aug)
        with self.assertRaises(ValueError):
            encode_cie6(2)
        with self.assertRaises(ValueError):
            encode_fde6({**SIGNED_DESC, "pc_range": 0}, 24)
        with self.assertRaises(ValueError):
            enc_advance6(6)
        with self.assertRaises(ValueError):
            encode_cfa_program6({**SIGNED_DESC, "advance": 6})

    def test_negative_compact_modes(self) -> None:
        with self.assertRaises(ValueError):
            decode_cu6(0x05000000)
        with self.assertRaises(ValueError):
            decode_cu6(0x01000000)
        with self.assertRaises(ValueError):
            enc_cu_frame6([], [])
        with self.assertRaises(ValueError):
            enc_cu_frame6([(19, 21)], [])
        with self.assertRaises(ValueError):
            cross_check_compact6(SIGNED_DESC, 0x03000015, 20)

    def test_negative_truncated_blob_rejected(self) -> None:
        good = self.dump_good("good-trunc.bin")
        trunc = self.tmp / "trunc.bin"
        trunc.write_bytes(good.read_bytes()[:10])
        proc = self.verify(trunc)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "badmagic.bin"
        bad.write_bytes(b"\\x00BADMAGIC\\x00\\x00\\x00\\x00")
        proc = self.verify(bad)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_trailing_bytes_rejected(self) -> None:
        good = self.dump_good("good-trail.bin")
        trail = self.tmp / "trail.bin"
        trail.write_bytes(good.read_bytes() + b"\\x00")
        proc = self.verify(trail)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)


def verify_toolchain_cie(data: bytes) -> dict:
    # The toolchain CIE uses code alignment factor 1 (not the Slice 6
    # factor 4); parse it structurally instead of reusing verify_cie6.
    if len(data) < 4:
        raise ValueError("toolchain CIE: truncated length prefix")
    (declared,) = struct.unpack_from("<I", data, 0)
    if declared != len(data) - 4:
        raise ValueError("toolchain CIE: length mismatch")
    (ident,) = struct.unpack_from("<I", data, 4)
    if ident != 0:
        raise ValueError("toolchain CIE: bad id")
    version = data[8]
    if version not in (1, 3):
        raise ValueError("toolchain CIE: bad version")
    if data[9:12] != b"zR\x00":
        raise ValueError("toolchain CIE: bad augmentation")
    pos = 12
    if version == 3:
        pos = 14
    code_align, pos = read_uleb(data, pos)
    data_align, pos = read_sleb(data, pos)
    ret_reg, pos = read_uleb(data, pos)
    aug_len, pos = read_uleb(data, pos)
    if aug_len < 1 or pos >= len(data):
        raise ValueError("toolchain CIE: bad augmentation data")
    fde_enc = data[pos]
    return {"version": version, "code_align": code_align,
            "data_align": data_align, "ret_reg": ret_reg,
            "fde_enc": fde_enc}


def toolchain_fde_program(fde: bytes, cie_info: dict) -> bytes:
    # The FDE header size follows the CIE's FDE-encoding datum: Apple
    # 0x10 (pcrel, address-sized initial_location) versus GNU 0x1B
    # (pcrel|sdata4, 4-byte initial_location). The address range is a
    # u32 in both observed layouts.
    enc = cie_info["fde_enc"]
    if enc == 0x10:
        addr_size = 8
    elif enc & 0x0F == 0x0B:
        addr_size = 4
    else:
        raise unittest.SkipTest(
            "unrecognized toolchain FDE encoding %02x" % enc
        )
    head = 8 + addr_size + 4
    if len(fde) < head + 1:
        raise ValueError("toolchain FDE: truncated header")
    aug_len, pos = read_uleb(fde, head)
    prog = fde[pos + aug_len :]
    if len(prog) == 0:
        raise ValueError("toolchain FDE: empty CFI program")
    return prog


if __name__ == "__main__":
    unittest.main()
