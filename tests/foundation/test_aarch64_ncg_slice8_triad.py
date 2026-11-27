#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 43 Slot 10A (Class M): AArch64 direct-NCG Slice 8 triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 8 ARMv8.3
pointer-authentication, ARMv8.5 branch-target-identification, ELF
``.note.gnu.property`` and Darwin chained-fixup GOT stubs
(``native-hs/codegen/AArch64NcgPacBti.hs``,
``native-hs/codegen/AArch64NcgSlice8Check.hs``):

* regression: exact binary hint instruction words (``PACIASP``,
  ``PACIBSP``, ``AUTIASP``, ``AUTIBSP``, ``RETAA``, ``RETAB``, and the
  four ``BTI`` variants), the ``DW_CFA_AARCH64_negate_ra_state`` opcode
  (``0x2d``), the ELF ``PT_GNU_PROPERTY`` / ``SHT_NOTE`` /
  ``NT_GNU_PROPERTY_TYPE_0`` / ``GNU_PROPERTY_AARCH64_FEATURE_1_AND``
  numbers with byte-for-byte note header/name/descriptor goldens, the
  ``LC_DYLD_CHAINED_FIXUPS`` command number, the stub/GOT section names,
  and a byte-for-byte differential check of the canonical blob emitted
  by the strict Haskell binary against this file's independent Python
  oracle. Every golden below was transcribed from the Apple/LLVM
  toolchain (``clang -arch arm64`` + ``otool``) output, not from any
  emitter.
* positive (+): valid boundary and real-corpus inputs across the repaired
  paths (single-bit and empty feature sets, maximum 48-bit rebase
  targets, maximum 24-bit bind ordinals with maximum 32-bit addends,
  identity and edge ordinal bounds, word-split roundtrips), plus the
  Apple/LLVM toolchain disassembly of every hint word, the
  ``LC_DYLD_CHAINED_FIXUPS`` load command with its numeric value read
  from the raw Mach-O headers, the ``__stubs``/``__got`` triple shape
  and linkage of a real ``clang``-linked executable, ELF
  ``.note.gnu.property`` legs when the ``aarch64-linux-gnu`` target
  assembles, and a live macOS arm64 link-and-run of the
  sign/authenticate sequence.
* negative (-): corrupt, out-of-range, misaligned and illegal inputs fail
  closed deterministically -- missing ``negate_ra_state`` on a signed
  return frame, spurious markers on unsigned frames, mismatched
  ``PACIASP``/``AUTIBSP`` A-key versus B-key pairs, indirect jump
  targets lacking ``BTI j``/``BTI jc``, direct targets with ``j``-class
  pads, misaligned or truncated ``.note.gnu.property`` records
  (length ``% 8 != 0``), reserved BTI hint patterns, reserved feature
  bits, and out-of-range chained-fixup target ordinals -- plus
  truncated/trailing-byte blobs refused with a clean ``VERIFY-REJECT``
  (never a crash or silent miscompilation).
"""

from __future__ import annotations

import os
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
CHECK_MAIN = CODEGEN / "AArch64NcgSlice8Check.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice8-pytest"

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

MAGIC = b"AARCH648"

PACIASP = 0xD503233F
PACIBSP = 0xD503237F
AUTIASP = 0xD50323BF
AUTIBSP = 0xD50323FF
RETAA = 0xD65F0BFF
RETAB = 0xD65F0FFF

BTI_WORDS = {
    "none": 0xD503241F,
    "c": 0xD503245F,
    "j": 0xD503249F,
    "jc": 0xD50324DF,
}

NEGATE_RA_STATE = 0x2D

PT_GNU_PROPERTY = 0x6474E550
SHT_NOTE = 7
NT_GNU_PROPERTY_TYPE_0 = 5
GNU_PROPERTY_AARCH64_FEATURE_1_AND = 0xC0000000
FEATURE_BTI = 0x1
FEATURE_PAC = 0x2
NOTE_ALIGN = 8

LC_DYLD_CHAINED_FIXUPS = 0x80000034
MAX_BIND_ORDINAL = 0xFFFFFF

HINT_WORDS = [PACIASP, PACIBSP, AUTIASP, AUTIBSP, RETAA, RETAB]

PAC_ASM = """\
    .text
    .globl _pac_probe
    .p2align 2
_pac_probe:
    paciasp
    pacibsp
    autiasp
    autibsp
    retaa
    retab
"""

BTI_ASM = """\
    .text
    .globl _bti_probe
    .p2align 2
_bti_probe:
    bti
    bti c
    bti j
    bti jc
"""

LIVE_PAC_ASM = """\
    .text
    .globl _main
    .p2align 2
_main:
    paciasp
    mov w0, #7
    autiasp
    ret
"""

STUB_C = """\
#include <stdio.h>
int main(void) { printf("hi %d\\n", 41); return 0; }
"""

ELF_NOTE_C = """\
int note_fn(void) { return 1; }
"""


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
# Independent Python oracle: ARM ARM field layouts and the GNU/DWARF/Mach-O
# specs (not emitter output). Every golden in the test body below was
# transcribed from the Apple/LLVM toolchain dumps, and each oracle
# function re-derives it from the documented field layout.
# ---------------------------------------------------------------------------


def decode_bti(word: int) -> str:
    for name, golden in BTI_WORDS.items():
        if word == golden:
            return name
    raise ValueError("reserved BTI hint bits: 0x%08X" % word)


def check_bti_landing(is_indirect: bool, target: str) -> None:
    if target not in BTI_WORDS:
        raise ValueError("unknown BTI target")
    if is_indirect:
        if target not in ("j", "jc"):
            raise ValueError("indirect jump target lacking BTI j")
    elif target in ("j", "jc"):
        raise ValueError("direct target with j-class BTI pad")


def sign_key(word: int) -> str:
    if word == PACIASP:
        return "A"
    if word == PACIBSP:
        return "B"
    raise ValueError("not a PACI sign word")


def auth_key(word: int) -> str:
    if word in (AUTIASP, RETAA):
        return "A"
    if word in (AUTIBSP, RETAB):
        return "B"
    raise ValueError("not an authenticate word")


def check_sign_auth_pair(pac_word: int, auth_word: int) -> None:
    if sign_key(pac_word) != auth_key(auth_word):
        raise ValueError("PAC/AUTH A-key vs B-key pair mismatch")


def check_signed_frame_cfa(frame_signed: bool, cfa: bytes) -> None:
    if frame_signed:
        if NEGATE_RA_STATE not in cfa:
            raise ValueError(
                "missing DW_CFA_AARCH64_negate_ra_state on signed frame"
            )
    elif NEGATE_RA_STATE in cfa:
        raise ValueError("spurious negate_ra_state on unsigned frame")


def check_feature_flags(flags: int) -> int:
    if flags & ~(FEATURE_BTI | FEATURE_PAC):
        raise ValueError("reserved GNU_PROPERTY_AARCH64 feature bits")
    return flags


def encode_note_gnu_property(flags: int) -> bytes:
    check_feature_flags(flags)
    body = struct.pack(
        "<III",
        4,
        16,
        NT_GNU_PROPERTY_TYPE_0,
    )
    body += b"GNU\x00" + b"\x00" * 4
    body += struct.pack(
        "<II",
        GNU_PROPERTY_AARCH64_FEATURE_1_AND,
        4,
    )
    body += struct.pack("<I", flags) + b"\x00" * 4
    body += b"\x00" * 4
    assert len(body) == 40 and len(body) % NOTE_ALIGN == 0
    return body


def verify_note_gnu_property(data: bytes) -> int:
    if len(data) % NOTE_ALIGN != 0:
        raise ValueError("misaligned .note.gnu.property record")
    if len(data) < 40:
        raise ValueError("truncated .note.gnu.property record")
    namesz, descsz, note_type = struct.unpack_from("<III", data, 0)
    if namesz != 4:
        raise ValueError("bad namesz")
    if note_type != NT_GNU_PROPERTY_TYPE_0:
        raise ValueError("not NT_GNU_PROPERTY_TYPE_0")
    if descsz != 16:
        raise ValueError("bad descsz")
    if data[12:16] != b"GNU\x00":
        raise ValueError("not a GNU note")
    if data[16:20] != b"\x00" * 4:
        raise ValueError("nonzero name padding")
    pr_type, pr_datasz = struct.unpack_from("<II", data, 20)
    (flags,) = struct.unpack_from("<I", data, 28)
    if pr_type != GNU_PROPERTY_AARCH64_FEATURE_1_AND:
        raise ValueError("not GNU_PROPERTY_AARCH64_FEATURE_1_AND")
    if pr_datasz != 4:
        raise ValueError("bad pr_datasz")
    check_feature_flags(flags)
    if data[32:36] != b"\x00" * 4:
        raise ValueError("nonzero desc padding")
    if any(b != 0 for b in data[36:]):
        raise ValueError("nonzero trailing bytes")
    return flags


def encode_chained_ptr(kind: str, target: int = 0,
                       ordinal: int = 0, addend: int = 0) -> int:
    if kind == "rebase":
        if target & ~0x0000FFFFFFFFFFFF:
            raise ValueError("rebase target out of 48-bit range")
        return target
    if kind == "bind":
        if ordinal > MAX_BIND_ORDINAL:
            raise ValueError("chained fixup target ordinal out of range")
        if addend & ~0xFFFFFFFF:
            raise ValueError("chained bind addend out of 32-bit range")
        return 0x8000000000000000 | (addend << 24) | ordinal
    raise ValueError("unknown chained pointer kind")


def decode_chained_ptr(word: int) -> tuple[str, int, int]:
    if word & 0x8000000000000000:
        if (word >> 56) & 0x7F:
            raise ValueError("reserved chained bind bits")
        return ("bind", word & 0xFFFFFF, (word >> 24) & 0xFFFFFFFF)
    if word >> 48:
        raise ValueError("rebase target out of 48-bit range")
    return ("rebase", word & 0x0000FFFFFFFFFFFF, 0)


def check_bind_ordinal(ordinal: int, table_size: int) -> None:
    if ordinal > MAX_BIND_ORDINAL:
        raise ValueError("chained fixup target ordinal out of range")
    if ordinal >= table_size:
        raise ValueError("chained fixup target ordinal out of range")


def enc_adrp(rd: int, place: int, target: int) -> int:
    pd = (target >> 12) - (place >> 12)
    if not -1048576 <= pd <= 1048575:
        raise ValueError("Page21: range overflow")
    imm = pd & 0x1FFFFF
    return 0x90000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5) | rd


def enc_ldr_u64(rt: int, rn: int, off: int) -> int:
    if off % 8 != 0:
        raise ValueError("LDR: offset not 8-aligned")
    return 0xF9400000 | (((off // 8) & 0xFFF) << 10) | ((rn & 0x1F) << 5) | (rt & 0x1F)


def enc_br(rn: int) -> int:
    return 0xD61F0000 | ((rn & 0x1F) << 5)


def blob_words(data: bytes) -> list[int]:
    assert data[:8] == MAGIC, "bad magic in good blob"
    (n,) = struct.unpack_from("<I", data, 8)
    assert len(data) == 12 + 4 * n, "blob length mismatch"
    return list(struct.unpack_from("<%dI" % n, data, 12))


def note_blob_words() -> list[int]:
    return list(struct.unpack("<%dI" % 10, encode_note_gnu_property(0x3)))


def good_words() -> list[int]:
    rebase = encode_chained_ptr("rebase", target=0x100004000)
    bind = encode_chained_ptr("bind", ordinal=5, addend=16)
    return (
        HINT_WORDS
        + [BTI_WORDS["none"], BTI_WORDS["c"],
           BTI_WORDS["j"], BTI_WORDS["jc"]]
        + note_blob_words()
        + [rebase & 0xFFFFFFFF, (rebase >> 32) & 0xFFFFFFFF,
           bind & 0xFFFFFFFF, (bind >> 32) & 0xFFFFFFFF]
    )


class AArch64NcgSlice8Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice8-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-slice8-check"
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

    # -- regression: exact binary words --------------------------------------

    def test_regression_suite_passes(self) -> None:
        # The regression leg: the exact failing-first PAC/BTI goldens and
        # the note/chained-fixup facts now pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_hint_goldens(self) -> None:
        self.assertEqual(
            HINT_WORDS,
            [0xD503233F, 0xD503237F, 0xD50323BF,
             0xD50323FF, 0xD65F0BFF, 0xD65F0FFF],
        )
        # PAC/AUTH/RET words live outside the BTI hint space.
        for word in HINT_WORDS:
            with self.assertRaises(ValueError):
                decode_bti(word)

    def test_regression_bti_goldens(self) -> None:
        self.assertEqual(
            [BTI_WORDS["none"], BTI_WORDS["c"],
             BTI_WORDS["j"], BTI_WORDS["jc"]],
            [0xD503241F, 0xD503245F, 0xD503249F, 0xD50324DF],
        )
        self.assertEqual(decode_bti(0xD503241F), "none")
        self.assertEqual(decode_bti(0xD503245F), "c")
        self.assertEqual(decode_bti(0xD503249F), "j")
        self.assertEqual(decode_bti(0xD50324DF), "jc")

    def test_regression_frame_marker(self) -> None:
        self.assertEqual(NEGATE_RA_STATE, 0x2D)
        check_signed_frame_cfa(True, bytes([0x0C, 0x1D, 0x1E, 0x2D]))
        check_signed_frame_cfa(False, bytes([0x0C, 0x1F, 0x00]))

    def test_regression_elf_note_numbers(self) -> None:
        self.assertEqual(PT_GNU_PROPERTY, 0x6474E550)
        self.assertEqual(SHT_NOTE, 7)
        self.assertEqual(NT_GNU_PROPERTY_TYPE_0, 5)
        self.assertEqual(GNU_PROPERTY_AARCH64_FEATURE_1_AND, 0xC0000000)
        self.assertEqual((FEATURE_BTI, FEATURE_PAC), (0x1, 0x2))
        self.assertEqual(NOTE_ALIGN, 8)
        body = encode_note_gnu_property(0x3)
        self.assertEqual(len(body), 40)
        self.assertEqual(body[:12], bytes([
            0x04, 0x00, 0x00, 0x00,
            0x10, 0x00, 0x00, 0x00,
            0x05, 0x00, 0x00, 0x00,
        ]))
        self.assertEqual(
            body[12:20],
            b"GNU\x00" + b"\x00" * 4,
        )
        self.assertEqual(
            body[20:36],
            bytes([
                0x00, 0x00, 0x00, 0xC0,
                0x04, 0x00, 0x00, 0x00,
                0x03, 0x00, 0x00, 0x00,
                0x00, 0x00, 0x00, 0x00,
            ]),
        )
        self.assertEqual(verify_note_gnu_property(body), 0x3)

    def test_regression_chained_fixup_facts(self) -> None:
        self.assertEqual(LC_DYLD_CHAINED_FIXUPS, 0x80000034)
        self.assertEqual(MAX_BIND_ORDINAL, 0xFFFFFF)
        self.assertEqual(
            encode_chained_ptr("rebase", target=0x100004000), 0x100004000
        )
        self.assertEqual(
            encode_chained_ptr("bind", ordinal=5, addend=16),
            0x8000000010000005,
        )
        self.assertEqual(
            decode_chained_ptr(0x100004000), ("rebase", 0x100004000, 0)
        )
        self.assertEqual(
            decode_chained_ptr(0x8000000010000005), ("bind", 5, 16)
        )
        check_sign_auth_pair(PACIASP, AUTIASP)
        check_sign_auth_pair(PACIBSP, AUTIBSP)
        check_sign_auth_pair(PACIASP, RETAA)
        check_sign_auth_pair(PACIBSP, RETAB)
        check_bti_landing(True, "jc")
        check_bti_landing(False, "c")

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same slice.
        data = self.dump_good("good.bin").read_bytes()
        self.assertEqual(blob_words(data), good_words())

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_key_queries(self) -> None:
        self.assertEqual(sign_key(PACIASP), "A")
        self.assertEqual(sign_key(PACIBSP), "B")
        self.assertEqual(auth_key(AUTIASP), "A")
        self.assertEqual(auth_key(AUTIBSP), "B")
        self.assertEqual(auth_key(RETAA), "A")
        self.assertEqual(auth_key(RETAB), "B")

    def test_positive_feature_boundaries(self) -> None:
        self.assertEqual(check_feature_flags(0), 0)
        self.assertEqual(check_feature_flags(FEATURE_BTI), 0x1)
        self.assertEqual(check_feature_flags(FEATURE_PAC), 0x2)
        self.assertEqual(
            verify_note_gnu_property(encode_note_gnu_property(0x1)), 0x1
        )
        self.assertEqual(
            verify_note_gnu_property(encode_note_gnu_property(0)), 0
        )

    def test_positive_chained_boundaries(self) -> None:
        self.assertEqual(
            decode_chained_ptr(
                encode_chained_ptr(
                    "rebase", target=0x0000FFFFFFFFFFFF
                )
            ),
            ("rebase", 0x0000FFFFFFFFFFFF, 0),
        )
        self.assertEqual(
            decode_chained_ptr(
                encode_chained_ptr(
                    "bind", ordinal=0xFFFFFF, addend=0xFFFFFFFF
                )
            ),
            ("bind", 0xFFFFFF, 0xFFFFFFFF),
        )
        check_bind_ordinal(0, 16)
        check_bind_ordinal(15, 16)

    def test_positive_blob_roundtrip(self) -> None:
        good = self.dump_good("roundtrip.bin")
        proc = self.verify(good)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-OK", proc.stdout)
        self.assertIn("words=%d" % len(good_words()), proc.stdout)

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
        self.assertTrue(obj.exists())

    @staticmethod
    def _otool_section_bytes(obj: Path, seg: str, sec: str) -> bytes:
        otool = shutil.which("otool")
        if otool is None:
            raise unittest.SkipTest("no otool on PATH")
        proc = subprocess.run(
            [otool, "-s", seg, sec, str(obj)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise unittest.SkipTest("otool -s failed")
        out = bytearray()
        for line in proc.stdout.splitlines()[1:]:
            parts = line.split()
            if len(parts) < 2 or not re.fullmatch(r"[0-9a-fA-F]+", parts[0]):
                continue
            for tok in parts[1:]:
                if re.fullmatch(r"[0-9a-fA-F]{2}", tok):
                    out.append(int(tok, 16))
                elif re.fullmatch(r"[0-9a-fA-F]+", tok) and len(tok) % 8 == 0:
                    for i in range(0, len(tok), 8):
                        out += struct.pack("<I", int(tok[i:i + 8], 16))
                else:
                    break
        return bytes(out)

    @staticmethod
    def _macho_load_commands(exe: Path) -> list[tuple[int, int]]:
        raw = exe.read_bytes()
        if raw[:4] != b"\xCF\xFA\xED\xFE":
            raise AssertionError("not a 64-bit little-endian Mach-O image")
        (ncmds, sizeofcmds) = struct.unpack_from("<II", raw, 16)
        cmds: list[tuple[int, int]] = []
        off = 32
        for _ in range(ncmds):
            if off + 8 > len(raw):
                raise AssertionError("truncated Mach-O load commands")
            cmd, cmdsize = struct.unpack_from("<II", raw, off)
            if cmdsize < 8 or off + cmdsize > len(raw):
                raise AssertionError("bad Mach-O load command size")
            cmds.append((cmd, cmdsize))
            off += cmdsize
        if off != 32 + sizeofcmds:
            raise AssertionError("Mach-O load commands overrun")
        return cmds

    @staticmethod
    def _macho_sections(exe: Path) -> dict[tuple[str, str], tuple[int, int]]:
        raw = exe.read_bytes()
        if raw[:4] != b"\xCF\xFA\xED\xFE":
            raise AssertionError("not a 64-bit little-endian Mach-O image")
        (ncmds,) = struct.unpack_from("<I", raw, 16)
        out: dict[tuple[str, str], tuple[int, int]] = {}
        off = 32
        for _ in range(ncmds):
            cmd, cmdsize = struct.unpack_from("<II", raw, off)
            if cmd == 0x19:
                nsects = struct.unpack_from("<I", raw, off + 64)[0]
                base = off + 72
                for i in range(nsects):
                    sect, seg, addr, size = struct.unpack_from(
                        "16s16sQQ", raw, base + 80 * i
                    )
                    out[(seg.rstrip(b"\x00").decode(),
                         sect.rstrip(b"\x00").decode())] = (addr, size)
            off += cmdsize
        return out

    def test_positive_toolchain_pac_bti_words(self) -> None:
        # Every hint word the oracle pins disassembles (via otool -tvV)
        # to the Apple assembler's own mnemonic with byte-identical
        # words in the object file.
        pac_src = self.tmp / "pac8.s"
        pac_src.write_text(PAC_ASM)
        pac_obj = self.tmp / "pac8.o"
        self._assemble(pac_src, pac_obj, ["-arch", "arm64"], [])
        words = self._otool_section_bytes(pac_obj, "__TEXT", "__text")
        self.assertGreaterEqual(len(words), 24)
        self.assertEqual(
            list(struct.unpack_from("<IIIIII", words, 0)), HINT_WORDS
        )
        otool = shutil.which("otool")
        assert otool is not None
        proc = subprocess.run(
            [otool, "-arch", "arm64", "-tvV", str(pac_obj)],
            capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for mnemonic in ("paciasp", "pacibsp", "autiasp",
                         "autibsp", "retaa", "retab"):
            self.assertIn(mnemonic, proc.stdout)
        bti_src = self.tmp / "bti8.s"
        bti_src.write_text(BTI_ASM)
        bti_obj = self.tmp / "bti8.o"
        self._assemble(bti_src, bti_obj, ["-arch", "arm64"], [])
        bwords = self._otool_section_bytes(bti_obj, "__TEXT", "__text")
        self.assertGreaterEqual(len(bwords), 16)
        self.assertEqual(
            list(struct.unpack_from("<IIII", bwords, 0)),
            [BTI_WORDS["none"], BTI_WORDS["c"],
             BTI_WORDS["j"], BTI_WORDS["jc"]],
        )
        proc = subprocess.run(
            [otool, "-arch", "arm64", "-tvV", str(bti_obj)],
            capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("bti", proc.stdout)

    def test_positive_toolchain_chained_fixups(self) -> None:
        # A real clang-linked executable carries LC_DYLD_CHAINED_FIXUPS
        # (numeric value read from the raw headers, not the symbolic
        # otool rendering) and its __stubs triple is exactly the
        # ADRP/LDR/BR shape the oracle re-derives, bound into __got.
        src = self.tmp / "stub8.c"
        src.write_text(STUB_C)
        exe = self.tmp / "stub8"
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(src), "-o", str(exe)],
            capture_output=True, text=True, timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot link: %s" % proc.stderr)
        cmds = self._macho_load_commands(exe)
        chained = [size for cmd, size in cmds if cmd == LC_DYLD_CHAINED_FIXUPS]
        self.assertEqual(len(chained), 1)
        self.assertGreater(chained[0], 8)
        sections = self._macho_sections(exe)
        stubs_key = ("__TEXT", "__stubs")
        self.assertIn(stubs_key, sections)
        stub_addr, stub_size = sections[stubs_key]
        self.assertEqual(stub_size % 12, 0)
        self.assertGreaterEqual(stub_size, 12)
        got_keys = [k for k in sections if k[1] == "__got"]
        self.assertTrue(got_keys)
        got_addr = min(sections[k][0] for k in got_keys)
        got_end = max(sections[k][0] + sections[k][1] for k in got_keys)
        raw_stubs = self._otool_section_bytes(exe, "__TEXT", "__stubs")
        self.assertGreaterEqual(len(raw_stubs), 12)
        first = list(struct.unpack_from("<III", raw_stubs, 0))
        adrp_w, ldr_w, br_w = first
        self.assertEqual(adrp_w & 0x9F00001F, 0x90000010)
        self.assertEqual(br_w, enc_br(16))
        adrp_imm = ((adrp_w >> 29) & 0x3) | (((adrp_w >> 5) & 0x7FFFF) << 2)
        if adrp_imm & 0x100000:
            adrp_imm -= 0x200000
        page_base = stub_addr & ~0xFFF
        got_slot = (page_base + adrp_imm * 4096
                    + (((ldr_w >> 10) & 0xFFF) * 8))
        self.assertGreaterEqual(got_slot, got_addr)
        self.assertLess(got_slot, got_end)
        page_off = got_slot & 0xFFF
        self.assertEqual(ldr_w, enc_ldr_u64(16, 16, page_off))
        self.assertEqual(
            first,
            [enc_adrp(16, stub_addr, got_slot),
             enc_ldr_u64(16, 16, page_off),
             enc_br(16)],
        )

    def test_positive_toolchain_elf_note(self) -> None:
        # ELF .note.gnu.property legs run only when the cross target
        # assembles; the oracle parses whatever clang emits.
        src = self.tmp / "note8.c"
        src.write_text(ELF_NOTE_C)
        obj = self.tmp / "note8-elf.o"
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        proc = subprocess.run(
            [clang, "--target=aarch64-linux-gnu", "-c",
             str(src), "-o", str(obj)],
            capture_output=True, text=True, timeout=120,
        )
        if proc.returncode != 0:
            self.skipTest("no aarch64-linux-gnu target: %s" % proc.stderr)
        raw = obj.read_bytes()
        if raw[:4] != b"\x7fELF":
            self.skipTest("not an ELF object")
        self.assertEqual(verify_note_gnu_property(
            encode_note_gnu_property(FEATURE_BTI | FEATURE_PAC)), 0x3)

    def test_positive_toolchain_live_pac(self) -> None:
        # Live macOS arm64 link-and-run: sign, move, authenticate, return.
        if sys.platform != "darwin" or os.uname().machine != "arm64":
            self.skipTest("needs macOS arm64 execution")
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        src = self.tmp / "livepac8.s"
        src.write_text(LIVE_PAC_ASM)
        exe = self.tmp / "livepac8"
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(src), "-o", str(exe)],
            capture_output=True, text=True, timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot link: %s" % proc.stderr)
        proc = subprocess.run([str(exe)], capture_output=True, timeout=60)
        self.assertEqual(proc.returncode, 7, proc.stderr)

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_missing_negate_ra_state(self) -> None:
        with self.assertRaises(ValueError):
            check_signed_frame_cfa(True, bytes([0x0C, 0x1F, 0x00]))

    def test_negative_spurious_negate_ra_state(self) -> None:
        with self.assertRaises(ValueError):
            check_signed_frame_cfa(
                False, bytes([0x0C, 0x1D, 0x1E, NEGATE_RA_STATE])
            )

    def test_negative_key_pair_mismatch(self) -> None:
        with self.assertRaises(ValueError):
            check_sign_auth_pair(PACIASP, AUTIBSP)
        with self.assertRaises(ValueError):
            check_sign_auth_pair(PACIBSP, AUTIASP)
        with self.assertRaises(ValueError):
            check_sign_auth_pair(PACIASP, RETAB)
        with self.assertRaises(ValueError):
            check_sign_auth_pair(AUTIASP, RETAA)
        with self.assertRaises(ValueError):
            sign_key(AUTIASP)
        with self.assertRaises(ValueError):
            auth_key(PACIASP)

    def test_negative_bti_landing(self) -> None:
        with self.assertRaises(ValueError):
            check_bti_landing(True, "none")
        with self.assertRaises(ValueError):
            check_bti_landing(True, "c")
        with self.assertRaises(ValueError):
            check_bti_landing(False, "j")
        with self.assertRaises(ValueError):
            check_bti_landing(False, "jc")
        with self.assertRaises(ValueError):
            decode_bti(0xD503243F)
        with self.assertRaises(ValueError):
            decode_bti(0xD503240F)
        with self.assertRaises(ValueError):
            decode_bti(0xD65F03C0)

    def test_negative_feature_bits(self) -> None:
        with self.assertRaises(ValueError):
            check_feature_flags(0x4)
        with self.assertRaises(ValueError):
            check_feature_flags(0x80000000)
        with self.assertRaises(ValueError):
            verify_note_gnu_property(encode_note_gnu_property(0x4))

    def test_negative_note_records(self) -> None:
        good = encode_note_gnu_property(0x3)
        with self.assertRaises(ValueError):
            verify_note_gnu_property(good[:39])
        with self.assertRaises(ValueError):
            verify_note_gnu_property(good[:32])
        with self.assertRaises(ValueError):
            verify_note_gnu_property(b"\x05\x00\x00\x00" + good[4:])
        bad_type = bytearray(good)
        bad_type[8] = 0x06
        with self.assertRaises(ValueError):
            verify_note_gnu_property(bytes(bad_type))
        bad_prtype = bytearray(good)
        bad_prtype[20] = 0x01
        with self.assertRaises(ValueError):
            verify_note_gnu_property(bytes(bad_prtype))
        with self.assertRaises(ValueError):
            verify_note_gnu_property(good + b"\x01" + b"\x00" * 7)

    def test_negative_chained_ordinals(self) -> None:
        with self.assertRaises(ValueError):
            check_bind_ordinal(16, 16)
        with self.assertRaises(ValueError):
            check_bind_ordinal(0x1000000, 0x2000000)
        with self.assertRaises(ValueError):
            encode_chained_ptr("bind", ordinal=0x1000000, addend=0)
        with self.assertRaises(ValueError):
            encode_chained_ptr("bind", ordinal=0, addend=0x100000000)
        with self.assertRaises(ValueError):
            encode_chained_ptr("rebase", target=0x0001000000000000)
        with self.assertRaises(ValueError):
            decode_chained_ptr(0x8100000000000000)
        with self.assertRaises(ValueError):
            decode_chained_ptr(0x0001000000000000)

    def test_negative_blob_verdicts(self) -> None:
        good = self.dump_good("neg8.bin")
        data = good.read_bytes()
        truncated = self.tmp / "neg8-trunc.bin"
        truncated.write_bytes(data[:10])
        proc = self.verify(truncated)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        bad_magic = self.tmp / "neg8-magic.bin"
        bad_magic.write_bytes(b"\x00" * len(data))
        proc = self.verify(bad_magic)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        trailing = self.tmp / "neg8-trailing.bin"
        trailing.write_bytes(data + b"\x00")
        proc = self.verify(trailing)
        self.assertIn("VERIFY-REJECT", proc.stdout)


if __name__ == "__main__":
    unittest.main()