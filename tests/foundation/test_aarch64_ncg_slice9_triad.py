#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Batch 44 Slot 10A (Class M): AArch64 direct-NCG Slice 9 triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the Slice 9
large-code-model GOT relocations, the dynamic JIT W^X page seal, and
the Mach-O constructor table
(``native-hs/codegen/AArch64NcgJitWx.hs``,
``native-hs/codegen/AArch64NcgSlice9Check.hs``):

* regression: the exact ELF relocation numbers
  (``R_AARCH64_GOT_LD_PREL19 == 309``,
  ``R_AARCH64_LDST128_ABS_LO12_NC == 299`` re-derived from the LLVM
  ``ELFRelocs/AArch64.def`` table), the Mach-O
  ``ARM64_RELOC_POINTER_TO_GOT == 7`` and ``S_MOD_INIT_FUNC_POINTERS
  == 0x9`` facts from the Apple SDK headers, the
  ``DC CVAU``/``IC IVAU``/``DSB ISH``/``ISB`` coherency words, the
  Apple Silicon 16 KB / Linux 4 KB page granules, and a byte-for-byte
  differential check of the canonical blob emitted by the strict
  Haskell binary against this file's independent Python oracle.
  Every golden below was transcribed from the Apple/LLVM toolchain
  (``clang -arch arm64`` + ``otool``) output, not from any emitter.
* positive (+): valid boundary and real-corpus inputs across the
  repaired paths (``+/-1 MB`` GOT-literal edges, 16-aligned 128-bit
  offsets up to 65520, page round-ups, the writable-write-flush-seal-
  branch lifecycle on both macOS and Linux models, seal/reopen round
  trips through the ``pthread_jit_write_protect_np`` gate, ascending
  constructor tables with duplicates and the empty table), plus the
  Apple/LLVM toolchain disassembly of every cache-maintenance word,
  the raw-ELF ``.rela.text`` parse of a real ``clang
  --target=aarch64-linux-gnu`` GOT feed (309/311/312), the SDK-header
  probe of the Mach-O numbers, the linked-image shape of a real
  ``__DATA_CONST,__mod_init_func`` section, and a live on-device
  W^X mmap refusal plus ``MAP_JIT`` acceptance run.
* negative (-): corrupt, out-of-range, misaligned and illegal inputs
  fail closed deterministically -- simultaneous ``PROT_WRITE |
  PROT_EXEC`` requests, sealing or branching over an un-flushed page,
  writes through a sealed page or a closed Apple write gate, an
  unaligned 128-bit ``LDST128`` offset, a ``GOT_LD_PREL19`` displacement
  at or beyond 1 MB, a corrupt (non-multiple-of-8 or unordered)
  ``mod_init_func`` table -- plus truncated/trailing-byte blobs refused
  with a clean ``VERIFY-REJECT`` (never a crash or silent
  miscompilation).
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
CHECK_MAIN = CODEGEN / "AArch64NcgSlice9Check.hs"
BUILD_ROOT = ROOT / ".build" / "aarch64-ncg-slice9-pytest"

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

MAGIC = b"AARCH649"

R_AARCH64_GOT_LD_PREL19 = 309
R_AARCH64_LDST128_ABS_LO12_NC = 299
ARM64_RELOC_POINTER_TO_GOT = 7
S_MOD_INIT_FUNC_POINTERS = 0x9
MOD_INIT_SEG = "__DATA_CONST"
MOD_INIT_SEC = "__mod_init_func"
MOD_INIT_ENTRY_BYTES = 8

DC_CVAU_X0 = 0xD50B7B20
IC_IVAU_X0 = 0xD50B7520
DSB_ISH = 0xD5033B9F
ISB = 0xD5033FDF

PAGE_MACOS = 16384
PAGE_LINUX = 4096

PROT_READ = 1
PROT_WRITE = 2
PROT_EXEC = 4

CACHE_ASM = """\
    .text
    .globl _flush_probe
    .p2align 2
_flush_probe:
    dc cvau, x0
    ic ivau, x0
    dsb ish
    isb
    ret
"""

LOAD_ASM = """\
    .text
    .globl _got_probe
    .p2align 2
_got_probe:
    ldr x0, L_gotslot
    ldr q0, [x1, #32]
    ret
L_gotslot:
    .quad 0
"""

ELF_GOT_ASM = """\
    .text
    .globl got_fn
    .p2align 2
    .type got_fn,@function
got_fn:
    ldr x0, :got:ext_sym
    adrp x3, :got:ext_sym
    ldr x3, [x3, :got_lo12:ext_sym]
    ret
    .size got_fn, .-got_fn
"""

MACHO_CONSTANTS_C = """\
#include <stdio.h>
#include <mach-o/arm64/reloc.h>
#include <mach-o/loader.h>
int main(void) {
    printf("pointer_to_got=%d\\n", (int)ARM64_RELOC_POINTER_TO_GOT);
    printf("branch26=%d page21=%d pageoff12=%d\\n",
        (int)ARM64_RELOC_BRANCH26, (int)ARM64_RELOC_PAGE21,
        (int)ARM64_RELOC_PAGEOFF12);
    printf("mod_init=%d\\n", (int)S_MOD_INIT_FUNC_POINTERS);
    return 0;
}
"""

MOD_INIT_C = """\
#include <stdio.h>
static void c_low(void) { volatile int x = 1; (void)x; }
static void c_high(void) { volatile int x = 2; (void)x; }
typedef void (*ctor_t)(void);
__attribute__((section("__DATA_CONST,__mod_init_func"), used))
static ctor_t my_ctors[2] = { c_high, c_low };
int main(void) { printf("n=%d\\n", (int)(sizeof my_ctors / sizeof my_ctors[0])); return 0; }
"""

WX_PROBE_C = """\
#include <stdio.h>
#include <string.h>
#include <errno.h>
#include <sys/mman.h>
#if defined(__APPLE__)
#include <pthread.h>
#endif
int main(void) {
#if defined(__APPLE__)
    pthread_jit_write_protect_np(0);
    void *p = mmap(0, 16384, PROT_READ|PROT_WRITE|PROT_EXEC,
        MAP_PRIVATE|MAP_ANON, -1, 0);
    int refused = (p == MAP_FAILED);
    printf("wx-nojit: %s errno=%d\\n", refused ? "REFUSED" : "ALLOWED", errno);
    if (!refused) munmap(p, 16384);
    void *q = mmap(0, 16384, PROT_READ|PROT_WRITE,
        MAP_PRIVATE|MAP_ANON|MAP_JIT, -1, 0);
    printf("rw-jit: %s\\n", q == MAP_FAILED ? "REFUSED" : "MAPPED");
    if (q != MAP_FAILED) { pthread_jit_write_protect_np(1); munmap(q, 16384); }
    return refused ? 0 : 3;
#else
    return 0;
#endif
}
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
# Independent Python oracle: ARM ARM field layouts, the ELF AAarch64 and
# Mach-O specs (not emitter output). Every golden in the test body below
# was transcribed from the Apple/LLVM toolchain dumps, and each oracle
# function re-derives it from the documented field layout.
# ---------------------------------------------------------------------------


def check_got_ld_prel19_range(dist: int) -> int:
    if dist % 4 != 0:
        raise ValueError("GOT LDR literal not 4-byte aligned")
    q = dist // 4
    if q < -262144 or q > 262143:
        raise ValueError("GOT_LD_PREL19 range overflow (+/-1 MB)")
    return q


def enc_ldr_got_literal(rt: int, dist: int) -> int:
    if rt == 31:
        raise ValueError("LDR literal Rt=31 (XZR) is reserved")
    q = check_got_ld_prel19_range(dist)
    return 0x58000000 | ((q & 0x7FFFF) << 5) | rt


def check_ldst128_off(off: int) -> int:
    if off % 16 != 0:
        raise ValueError("LDST128 offset not 16-aligned")
    scaled = off // 16
    if scaled > 4095:
        raise ValueError("LDST128 offset out of range (max 65520)")
    return scaled


def enc_ldr_q128(rt: int, rn: int, off: int) -> int:
    scaled = check_ldst128_off(off)
    return 0x3DC00000 | ((scaled & 0xFFF) << 10) | ((rn & 0x1F) << 5) | rt


def verify_ldst128_lo12(addr: int, word: int) -> None:
    lo = addr & 0xFFF
    if lo % 16 != 0:
        raise ValueError("LDST128 LO12 not 16-aligned")
    if word & 0xFFC00000 != 0x3DC00000:
        raise ValueError("not an LDR (SIMD&FP, unsigned offset)")
    if ((word >> 10) & 0xFFF) != lo // 16:
        raise ValueError("LDST128 LO12 companion mismatch")


def enc_dc_cvau(rn: int) -> int:
    return 0xD50B7B20 | (rn & 0x1F)


def enc_ic_ivau(rn: int) -> int:
    return 0xD50B7520 | (rn & 0x1F)


def check_large_got_pair(elf_reloc: int, macho_reloc: int) -> None:
    if elf_reloc != R_AARCH64_GOT_LD_PREL19:
        raise ValueError("large-model GOT feed must be R_AARCH64_GOT_LD_PREL19")
    if macho_reloc != ARM64_RELOC_POINTER_TO_GOT:
        raise ValueError("large-model GOT feed must be ARM64_RELOC_POINTER_TO_GOT")


def check_prot_no_wx(prot: int) -> None:
    if prot & (PROT_WRITE | PROT_EXEC) == (PROT_WRITE | PROT_EXEC):
        raise ValueError("simultaneous PROT_WRITE|PROT_EXEC refused (W^X)")


def round_up_page(page: int, nbytes: int) -> int:
    if nbytes <= 0:
        raise ValueError("cannot map zero-length JIT buffer")
    return ((nbytes - 1) // page + 1) * page


def sort_mod_init_funcs(addrs: list[int]) -> list[int]:
    return sorted(addrs)


def encode_mod_init_func(addrs: list[int]) -> bytes:
    out = bytearray()
    for addr in sort_mod_init_funcs(addrs):
        out += struct.pack("<Q", addr)
    return bytes(out)


def verify_mod_init_func(data: bytes) -> list[int]:
    if len(data) % MOD_INIT_ENTRY_BYTES != 0:
        raise ValueError("corrupt mod_init_func element size")
    addrs = list(struct.unpack("<%dQ" % (len(data) // 8), data)) if data else []
    if addrs != sorted(addrs):
        raise ValueError("mod_init_func table not in deterministic order")
    return addrs


class JitBuffer:
    """Pure model of one JIT code buffer (mirrors the Haskell oracle)."""

    def __init__(self, os_name: str, base: int, size: int) -> None:
        self.os_name = os_name
        self.base = base
        self.size = size
        self.state = "rw"
        self.flushed = True

    @property
    def page(self) -> int:
        return PAGE_MACOS if self.os_name == "macos" else PAGE_LINUX


def map_jit(os_name: str, base: int, nbytes: int) -> JitBuffer:
    page = PAGE_MACOS if os_name == "macos" else PAGE_LINUX
    if base % page != 0:
        raise ValueError("JIT base not page-aligned")
    return JitBuffer(os_name, base, round_up_page(page, nbytes))


def write_jit_word(buf: JitBuffer, gate_on: bool, off: int) -> None:
    if buf.state != "rw":
        raise ValueError("write to sealed (RX) JIT page")
    if buf.os_name == "macos" and not gate_on:
        raise ValueError("Apple JIT writes need pthread_jit_write_protect_np(0)")
    if off < 0 or off + 4 > buf.size:
        raise ValueError("JIT write out of bounds")
    if off % 4 != 0:
        raise ValueError("JIT write not 4-byte aligned")
    buf.flushed = False


def seal_jit(buf: JitBuffer, gate_on: bool) -> None:
    if buf.state != "rw":
        raise ValueError("JIT page already sealed")
    if buf.os_name == "macos" and gate_on:
        raise ValueError("seal needs pthread_jit_write_protect_np(1) first")
    if not buf.flushed:
        raise ValueError("seal of un-flushed JIT page")
    buf.state = "rx"


def branch_to_jit(buf: JitBuffer) -> None:
    if buf.state != "rx":
        raise ValueError("branch into writable (non-sealed) JIT page")
    if not buf.flushed:
        raise ValueError("branch into un-flushed JIT page")


def blob_words(data: bytes) -> list[int]:
    assert data[:8] == MAGIC, "bad magic in good blob"
    (n,) = struct.unpack_from("<I", data, 8)
    assert len(data) == 12 + 4 * n, "blob length mismatch"
    return list(struct.unpack_from("<%dI" % n, data, 12))


def good_words() -> list[int]:
    lo1, hi1 = 0x100004000 & 0xFFFFFFFF, (0x100004000 >> 32) & 0xFFFFFFFF
    lo2, hi2 = 0x100004008 & 0xFFFFFFFF, (0x100004008 >> 32) & 0xFFFFFFFF
    return (
        [
            R_AARCH64_GOT_LD_PREL19,
            R_AARCH64_LDST128_ABS_LO12_NC,
            ARM64_RELOC_POINTER_TO_GOT,
            S_MOD_INIT_FUNC_POINTERS,
            DC_CVAU_X0,
            IC_IVAU_X0,
            DSB_ISH,
            ISB,
            enc_ldr_got_literal(0, 12),
            enc_ldr_q128(0, 1, 32),
            PAGE_MACOS,
            PAGE_LINUX,
        ]
        + [lo1, hi1, lo2, hi2]
    )


class AArch64NcgSlice9Triad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmp = Path(tempfile.mkdtemp(prefix="aarch64-ncg-slice9-triad-"))
        cls.binary = cls.tmp / "aarch64-ncg-slice9-check"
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

    # -- regression: exact relocation numbers and words ----------------------

    def test_regression_suite_passes(self) -> None:
        # The regression leg: the exact failing-first GOT/W^X goldens now
        # pass in the strict binary.
        self.assertEqual(self.suite_returncode, 0, self.suite_stdout)
        m = re.search(r"(\d+)/(\d+) checks passed", self.suite_stdout)
        self.assertIsNotNone(m, self.suite_stdout)
        assert m is not None
        self.assertEqual(m.group(1), m.group(2))

    def test_regression_elf_numbers(self) -> None:
        self.assertEqual(R_AARCH64_GOT_LD_PREL19, 309)
        self.assertEqual(R_AARCH64_LDST128_ABS_LO12_NC, 299)
        check_large_got_pair(309, 7)

    def test_regression_macho_numbers(self) -> None:
        self.assertEqual(ARM64_RELOC_POINTER_TO_GOT, 7)
        self.assertEqual(S_MOD_INIT_FUNC_POINTERS, 0x9)
        self.assertEqual((MOD_INIT_SEG, MOD_INIT_SEC),
                         ("__DATA_CONST", "__mod_init_func"))
        self.assertEqual(MOD_INIT_ENTRY_BYTES, 8)

    def test_regression_flush_words(self) -> None:
        self.assertEqual(enc_dc_cvau(0), 0xD50B7B20)
        self.assertEqual(enc_ic_ivau(0), 0xD50B7520)
        self.assertEqual(DSB_ISH, 0xD5033B9F)
        self.assertEqual(ISB, 0xD5033FDF)
        self.assertEqual(enc_dc_cvau(5), 0xD50B7B25)
        self.assertEqual(enc_ic_ivau(16), 0xD50B7530)

    def test_regression_load_words(self) -> None:
        self.assertEqual(enc_ldr_got_literal(0, 12), 0x58000060)
        self.assertEqual(enc_ldr_got_literal(16, -8), 0x58FFFFD0)
        self.assertEqual(enc_ldr_q128(0, 1, 32), 0x3DC00820)
        self.assertEqual(enc_ldr_q128(5, 2, 65520), 0x3DFFFC45)

    def test_regression_page_granules(self) -> None:
        self.assertEqual(PAGE_MACOS, 16384)
        self.assertEqual(PAGE_LINUX, 4096)
        self.assertEqual(round_up_page(PAGE_MACOS, 1), 16384)
        self.assertEqual(round_up_page(PAGE_MACOS, 16385), 32768)
        self.assertEqual(round_up_page(PAGE_LINUX, 4097), 8192)

    def test_regression_dump_matches_oracle(self) -> None:
        # Differential parity: every word of the Haskell-emitted blob
        # equals the independent Python oracle word for the same slice.
        data = self.dump_good("good.bin").read_bytes()
        self.assertEqual(blob_words(data), good_words())

    # -- positive (+): valid boundary inputs ----------------------------------

    def test_positive_got_boundaries(self) -> None:
        self.assertEqual(check_got_ld_prel19_range(1048572), 262143)
        self.assertEqual(check_got_ld_prel19_range(-1048576), -262144)
        self.assertEqual(enc_ldr_got_literal(0, 1048572), 0x587FFFE0)

    def test_positive_ldst128_boundaries(self) -> None:
        self.assertEqual(check_ldst128_off(0), 0)
        self.assertEqual(check_ldst128_off(65520), 4095)
        word = enc_ldr_q128(3, 7, 4080)
        verify_ldst128_lo12(0x100004FF0, word)

    def test_positive_jit_lifecycle(self) -> None:
        buf = map_jit("macos", 0x100000000, 100)
        self.assertEqual(buf.size, 16384)
        write_jit_word(buf, True, 0)
        self.assertFalse(buf.flushed)
        buf.flushed = True
        seal_jit(buf, False)
        branch_to_jit(buf)
        buf.state = "rw"
        buf.flushed = True
        seal_jit(buf, False)
        branch_to_jit(buf)

    def test_positive_jit_linux_no_gate(self) -> None:
        buf = map_jit("linux", 0x200000, 8192)
        self.assertEqual(buf.size, 8192)
        write_jit_word(buf, False, 8)
        buf.flushed = True
        seal_jit(buf, False)
        branch_to_jit(buf)

    def test_positive_prot_states(self) -> None:
        check_prot_no_wx(PROT_READ | PROT_WRITE)
        check_prot_no_wx(PROT_READ | PROT_EXEC)
        check_prot_no_wx(PROT_READ)

    def test_positive_mod_init_table(self) -> None:
        self.assertEqual(verify_mod_init_func(b""), [])
        self.assertEqual(
            verify_mod_init_func(
                encode_mod_init_func([0x100004008, 0x100004000])
            ),
            [0x100004000, 0x100004008],
        )
        self.assertEqual(
            verify_mod_init_func(
                encode_mod_init_func([0x100004000, 0x100004000])
            ),
            [0x100004000, 0x100004000],
        )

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
    def _macho_sections(exe: Path) -> dict[tuple[str, str], tuple[int, int, int]]:
        raw = exe.read_bytes()
        if raw[:4] != b"\xCF\xFA\xED\xFE":
            raise AssertionError("not a 64-bit little-endian Mach-O image")
        (ncmds,) = struct.unpack_from("<I", raw, 16)
        out: dict[tuple[str, str], tuple[int, int, int]] = {}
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
                    flags = struct.unpack_from("<I", raw, base + 80 * i + 64)[0]
                    out[(seg.rstrip(b"\x00").decode(),
                         sect.rstrip(b"\x00").decode())] = (addr, size, flags & 0xFF)
            off += cmdsize
        return out

    @staticmethod
    def _elf_relocs(obj: Path) -> tuple[list[int], list[tuple[int, int, int]]]:
        raw = obj.read_bytes()
        if raw[:4] != b"\x7fELF":
            raise AssertionError("not an ELF object")
        (e_type, e_machine, _e_ver, _e_entry, _e_phoff, e_shoff, _e_flags,
         _e_ehsize, _e_phentsize, _e_phnum, e_shentsize, e_shnum,
         _e_shstrndx) = struct.unpack_from("<HHIQQQIHHHHHH", raw, 0x10)
        if e_machine != 183:
            raise AssertionError("not an AArch64 ELF object")
        words: list[int] = []
        relocs: list[tuple[int, int, int]] = []
        for i in range(e_shnum):
            off = e_shoff + i * e_shentsize
            (_name, typ, _flags, _addr, offset, size, link, info, _al,
             entsize) = struct.unpack_from("<IIQQQQIIQQ", raw, off)
            if typ == 1 and size >= 4 and not words:
                words = list(struct.unpack("<%dI" % (size // 4),
                                           raw[offset:offset + size]))
            if typ in (4, 9):
                n = size // entsize
                for j in range(n):
                    if typ == 9:
                        (r_off, r_info, _add) = struct.unpack_from(
                            "<QQq", raw, offset + j * entsize)
                    else:
                        (r_off, r_info) = struct.unpack_from(
                            "<QQ", raw, offset + j * entsize)
                    relocs.append((r_off, r_info & 0xFFFFFFFF, info))
        return words, relocs

    def test_positive_toolchain_flush_words(self) -> None:
        # Every coherency word the oracle pins disassembles (via otool
        # -tvV) to the Apple assembler's own mnemonic with
        # byte-identical words in the object file.
        src = self.tmp / "flush9.s"
        src.write_text(CACHE_ASM)
        obj = self.tmp / "flush9.o"
        self._assemble(src, obj, ["-arch", "arm64"], [])
        words = self._otool_section_bytes(obj, "__TEXT", "__text")
        self.assertGreaterEqual(len(words), 16)
        self.assertEqual(
            list(struct.unpack_from("<IIII", words, 0)),
            [DC_CVAU_X0, IC_IVAU_X0, DSB_ISH, ISB],
        )
        otool = shutil.which("otool")
        assert otool is not None
        proc = subprocess.run(
            [otool, "-arch", "arm64", "-tvV", str(obj)],
            capture_output=True, text=True, timeout=60,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for mnemonic in ("dc\tcvau", "ic\tivau", "dsb\tish", "isb"):
            self.assertIn(mnemonic, proc.stdout)

    def test_positive_toolchain_load_words(self) -> None:
        # The GOT-literal and 128-bit load shapes assemble to exactly
        # the words the oracle re-derives from the ARM ARM field
        # layout.
        src = self.tmp / "load9.s"
        src.write_text(LOAD_ASM)
        obj = self.tmp / "load9.o"
        self._assemble(src, obj, ["-arch", "arm64"], [])
        words = self._otool_section_bytes(obj, "__TEXT", "__text")
        self.assertGreaterEqual(len(words), 12)
        got, qload, ret = struct.unpack_from("<III", words, 0)
        self.assertEqual(got, enc_ldr_got_literal(0, 12))
        self.assertEqual(qload, enc_ldr_q128(0, 1, 32))
        self.assertEqual(ret, 0xD65F03C0)

    def test_positive_toolchain_elf_got_relocs(self) -> None:
        # A real clang --target=aarch64-linux-gnu GOT feed carries
        # R_AARCH64_GOT_LD_PREL19 (309) on the LDR literal,
        # R_AARCH64_ADR_GOT_PAGE (311) on the ADRP, and
        # R_AARCH64_LD64_GOT_LO12_NC (312) on the companion; the
        # numbers are read from the raw .rela.text entries.
        src = self.tmp / "got9.s"
        src.write_text(ELF_GOT_ASM)
        obj = self.tmp / "got9-elf.o"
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
        words, relocs = self._elf_relocs(obj)
        by_off = {off: typ for off, typ, _sec in relocs}
        self.assertEqual(by_off.get(0), R_AARCH64_GOT_LD_PREL19)
        self.assertEqual(by_off.get(4), 311)
        self.assertEqual(by_off.get(8), 312)
        self.assertEqual(words[0], 0x58000000)
        self.assertEqual(words[3], 0xD65F03C0)

    def test_positive_toolchain_macho_constants(self) -> None:
        # The Mach-O numbers come from the Apple SDK headers
        # themselves: compile a probe including
        # <mach-o/arm64/reloc.h> and <mach-o/loader.h>.
        if sys.platform != "darwin":
            self.skipTest("needs Apple SDK headers")
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        src = self.tmp / "macho9.c"
        src.write_text(MACHO_CONSTANTS_C)
        exe = self.tmp / "macho9"
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(src), "-o", str(exe)],
            capture_output=True, text=True, timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("cannot compile SDK probe: %s" % proc.stderr)
        proc = subprocess.run([str(exe)], capture_output=True,
                              text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("pointer_to_got=%d" % ARM64_RELOC_POINTER_TO_GOT,
                      proc.stdout)
        self.assertIn("branch26=2 page21=3 pageoff12=4", proc.stdout)
        self.assertIn("mod_init=%d" % S_MOD_INIT_FUNC_POINTERS, proc.stdout)

    def test_positive_toolchain_mod_init_section(self) -> None:
        # A real clang-linked image carries the __DATA_CONST /
        # __mod_init_func section the oracle models; every entry is
        # one 8-byte pointer (size % 8 == 0).
        src = self.tmp / "mif9.c"
        src.write_text(MOD_INIT_C)
        exe = self.tmp / "mif9"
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
        sections = self._macho_sections(exe)
        key = (MOD_INIT_SEG, MOD_INIT_SEC)
        self.assertIn(key, sections)
        _addr, size, _flags = sections[key]
        self.assertGreaterEqual(size, 8)
        self.assertEqual(size % MOD_INIT_ENTRY_BYTES, 0)

    def test_positive_toolchain_live_wx(self) -> None:
        # Live on-device W^X check: without MAP_JIT a simultaneous
        # PROT_WRITE|PROT_EXEC mmap is refused (EACCES), while a
        # MAP_JIT RW mapping with the pthread_jit_write_protect_np
        # toggle succeeds.
        if sys.platform != "darwin" or os.uname().machine != "arm64":
            self.skipTest("needs macOS arm64 execution")
        clang = self._tool(["clang"])
        if clang is None:
            self.skipTest("no clang on PATH")
        assert clang is not None
        src = self.tmp / "wx9.c"
        src.write_text(WX_PROBE_C)
        exe = self.tmp / "wx9"
        proc = subprocess.run(
            [clang, "-arch", "arm64", str(src), "-o", str(exe)],
            capture_output=True, text=True, timeout=180,
        )
        if proc.returncode != 0:
            self.skipTest("clang cannot link: %s" % proc.stderr)
        proc = subprocess.run([str(exe)], capture_output=True,
                              text=True, timeout=60)
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        self.assertIn("wx-nojit: REFUSED", proc.stdout)
        self.assertIn("rw-jit: MAPPED", proc.stdout)

    # -- negative (-): refusal and adversarial inputs --------------------------

    def test_negative_got_range(self) -> None:
        with self.assertRaises(ValueError):
            check_got_ld_prel19_range(1048576)
        with self.assertRaises(ValueError):
            check_got_ld_prel19_range(-1048580)
        with self.assertRaises(ValueError):
            check_got_ld_prel19_range(14)
        with self.assertRaises(ValueError):
            enc_ldr_got_literal(31, 12)

    def test_negative_ldst128(self) -> None:
        with self.assertRaises(ValueError):
            check_ldst128_off(8)
        with self.assertRaises(ValueError):
            check_ldst128_off(65536)
        with self.assertRaises(ValueError):
            verify_ldst128_lo12(0x1005, 0x3DC00820)
        with self.assertRaises(ValueError):
            verify_ldst128_lo12(0x100000020, 0xF9400020)
        with self.assertRaises(ValueError):
            verify_ldst128_lo12(0x100000020, 0x3DC00C20)

    def test_negative_large_pair(self) -> None:
        with self.assertRaises(ValueError):
            check_large_got_pair(308, 7)
        with self.assertRaises(ValueError):
            check_large_got_pair(309, 6)

    def test_negative_wx_prot(self) -> None:
        with self.assertRaises(ValueError):
            check_prot_no_wx(PROT_READ | PROT_WRITE | PROT_EXEC)
        with self.assertRaises(ValueError):
            check_prot_no_wx(PROT_WRITE | PROT_EXEC)

    def test_negative_jit_writes(self) -> None:
        buf = map_jit("macos", 0x100000000, 100)
        with self.assertRaises(ValueError):
            write_jit_word(buf, False, 0)
        with self.assertRaises(ValueError):
            write_jit_word(buf, True, 16384)
        with self.assertRaises(ValueError):
            write_jit_word(buf, True, 2)
        write_jit_word(buf, True, 0)
        buf.flushed = True
        seal_jit(buf, False)
        with self.assertRaises(ValueError):
            write_jit_word(buf, True, 0)
        with self.assertRaises(ValueError):
            seal_jit(buf, False)

    def test_negative_jit_seal_branch(self) -> None:
        buf = map_jit("macos", 0x100000000, 100)
        with self.assertRaises(ValueError):
            branch_to_jit(buf)
        write_jit_word(buf, True, 0)
        with self.assertRaises(ValueError):
            seal_jit(buf, False)
        with self.assertRaises(ValueError):
            seal_jit(buf, True)
        stale = map_jit("macos", 0x100000000, 100)
        stale.state = "rx"
        stale.flushed = False
        with self.assertRaises(ValueError):
            branch_to_jit(stale)

    def test_negative_jit_map(self) -> None:
        with self.assertRaises(ValueError):
            map_jit("macos", 1, 100)
        with self.assertRaises(ValueError):
            map_jit("linux", 0x200000, 0)
        with self.assertRaises(ValueError):
            round_up_page(PAGE_LINUX, -5)

    def test_negative_mod_init_table(self) -> None:
        with self.assertRaises(ValueError):
            verify_mod_init_func(b"\x00" * 7)
        with self.assertRaises(ValueError):
            verify_mod_init_func(b"\x00" * 12)
        with self.assertRaises(ValueError):
            verify_mod_init_func(
                struct.pack("<Q", 0x100004008)
                + struct.pack("<Q", 0x100004000)
            )

    def test_negative_blob_verdicts(self) -> None:
        good = self.dump_good("neg9.bin")
        data = good.read_bytes()
        truncated = self.tmp / "neg9-trunc.bin"
        truncated.write_bytes(data[:10])
        proc = self.verify(truncated)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        bad_magic = self.tmp / "neg9-magic.bin"
        bad_magic.write_bytes(b"\x00" * len(data))
        proc = self.verify(bad_magic)
        self.assertIn("VERIFY-REJECT", proc.stdout)
        trailing = self.tmp / "neg9-trailing.bin"
        trailing.write_bytes(data + b"\x00")
        proc = self.verify(trailing)
        self.assertIn("VERIFY-REJECT", proc.stdout)


if __name__ == "__main__":
    unittest.main()
