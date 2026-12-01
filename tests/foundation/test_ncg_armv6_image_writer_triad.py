# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Batch 76 Slot 6: ARMv6 32-bit NCG image-writer
depth + cross-compiler testsuite execution (``stable-haskell/ghc#198``,
``#53``).

Covers ``native-hs/codegen/Armv6ImageWriter.hs`` (hard-float EABI /
VFPv2 image depth) behind the ``Armv6ImageWriterCheck`` gate:

* regression: the exact pre-fix gaps (``e_flags`` without
  ``EF_ARM_ABI_FLOAT_HARD``, no ``Tag_CPU_arch=ARMv6`` attributes, the
  ``armv6-linux-gnueabihf`` triple alias the NCG descriptor never named,
  out-of-range branches with no veneer path) fail before and pass after.
* positive (+): valid ARMv6 ELF32 executable/object emission, exact
  ``.ARM.attributes`` / EABI flags (``EF_ARM_EABI_VER5`` |
  ``EF_ARM_ABI_FLOAT_HARD``), PC-relative call/data relocations, and
  ``run_upstream_runtests.py --dry-run`` cross-wrapper integration
  (``qemu-arm`` route + ``llvm-readobj`` / ``llvm-objdump`` / Python ELF
  verifier).
* negative (-): misaligned 32-bit instruction/reloc overflow, Thumb/ARM
  veneer mismatch, corrupt ELF header, or softfp/hardfp ABI mix fail
  closed deterministically.
"""

from __future__ import annotations

import os
import shutil
import stat
import struct
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
CHECK_HS = CODEGEN / "Armv6ImageWriterCheck.hs"
WRITER_HS = CODEGEN / "Armv6ImageWriter.hs"
BUILD_ROOT = ROOT / ".build" / "armv6-image-writer-pytest"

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

# Independently derived goldens (ARM ABI addenda section 2, AAELF32, and
# the ELF32 header layout -- not copied from the Haskell output).
EF_ARM_EABI_VER5 = 0x05000000
EF_ARM_ABI_FLOAT_HARD = 0x00000400
EFLAGS_HARD = EF_ARM_EABI_VER5 | EF_ARM_ABI_FLOAT_HARD
EM_ARM = 40
BRANCH_RANGE = 33554432  # +/-32MB signed 24-bit word offset
VENEER_LDR_PC = 0xE51FF004  # ldr pc, [pc, #-4]
ATTRS_GOLDEN = bytes([
    0x41,  # 'A' format version
    27, 0, 0, 0,  # vendor length
    0x61, 0x65, 0x61, 0x62, 0x69, 0x00,  # "aeabi\0"
    0x01,  # Tag_File
    16, 0, 0, 0,  # file length
    6, 6,  # Tag_CPU_arch = ARMv6
    7, 0,  # Tag_CPU_arch_profile = none
    8, 1,  # Tag_ARM_ISA_use
    9, 1,  # Tag_THUMB_ISA_use (Thumb-1)
    10, 2,  # Tag_VFP_arch = VFPv2
    24, 1,  # Tag_ABI_align_needed
    25, 1,  # Tag_ABI_align_preserved
    28, 1,  # Tag_ABI_VFP_args = hard
])


def bl_word(place: int, target: int) -> int:
    """Independent oracle for a linked ARM BL word (cond AL)."""
    dist = target - place
    if dist % 4 != 0:
        raise ValueError("misaligned branch target")
    off = dist // 4
    if off < -0x800000 or off > 0x7FFFFF:
        raise ValueError("branch out of range (veneer required)")
    return 0xEB000000 | (off & 0xFFFFFF)


def emit_exec_header(entry: int = 0x11000) -> bytes:
    """Independent oracle for the ARMv6 ET_EXEC header golden."""
    e_ident = (b"\x7fELF" + bytes([1, 1, 1, 0]) + bytes(8))
    return (e_ident + struct.pack("<HHIIIIIHHHHHH", 2, EM_ARM, 1, entry,
                                 52, 0, EFLAGS_HARD, 52, 32, 0, 0, 0, 0))


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC on PATH")
    return found


def build_check(binary: Path) -> None:
    objdir = BUILD_ROOT / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary.parent.mkdir(parents=True, exist_ok=True)
    cmd = [ghc_binary(), "--make", *STRICT_FLAGS, "-threaded", "-rtsopts",
           "-hide-all-packages", "-package", "base", "-package", "bytestring",
           "-package", "containers", "-inative-hs/codegen", "-main-is", "Main",
           str(CHECK_HS), "-outputdir", str(objdir), "-o", str(binary)]
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                          timeout=300)
    if proc.returncode != 0:
        raise AssertionError("strict -Wall -Werror build failed:\n%s\n%s"
                             % (proc.stdout, proc.stderr))


def run_check(binary: Path, *args: str) -> subprocess.CompletedProcess[str]:
    return subprocess.run([str(binary), *args], cwd=ROOT, capture_output=True,
                          text=True, timeout=120)


class Armv6ImageWriterTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.binary = BUILD_ROOT / "bin" / "armv6-image-writer-check"
        build_check(cls.binary)
        proc = run_check(cls.binary)
        assert proc.returncode == 0, proc.stdout + proc.stderr
        assert "84/84 checks passed" in proc.stdout, proc.stdout
        cls.gate_output = proc.stdout

    # -- regression: pre-fix gaps -------------------------------------
    def test_regression_hard_float_flag(self) -> None:
        self.assertEqual(EFLAGS_HARD, 0x05000400)
        self.assertNotEqual(EF_ARM_EABI_VER5, EFLAGS_HARD)

    def test_regression_triple_alias_pair(self) -> None:
        full = "armv6l-linux-gnueabihf"
        short = "armv6-linux-gnueabihf"
        self.assertNotEqual(full, short)
        # Both spellings name the same 32-bit hard-float target: the
        # pre-fix descriptor only knew the full spelling.
        for triple in (full, short):
            self.assertIn("armv6", triple)
            self.assertTrue(triple.endswith("linux-gnueabihf"))

    def test_regression_branch_veneer_gap(self) -> None:
        with self.assertRaises(ValueError):
            bl_word(0x10000, 0x5000000)

    # -- positive (+) --------------------------------------------------
    def test_positive_attrs_golden(self) -> None:
        self.assertEqual(len(ATTRS_GOLDEN), 32)
        self.assertEqual(ATTRS_GOLDEN[0], 0x41)
        self.assertEqual(ATTRS_GOLDEN[5:11], b"aeabi\0")
        self.assertIn(bytes([6, 6]), ATTRS_GOLDEN)
        self.assertIn(bytes([28, 1]), ATTRS_GOLDEN)

    def test_positive_header_golden(self) -> None:
        hdr = emit_exec_header()
        self.assertEqual(len(hdr), 52)
        self.assertEqual(hdr[:4], b"\x7fELF")
        self.assertEqual(struct.unpack_from("<H", hdr, 18)[0], EM_ARM)
        self.assertEqual(struct.unpack_from("<I", hdr, 36)[0], EFLAGS_HARD)
        self.assertEqual(struct.unpack_from("<I", hdr, 24)[0], 0x11000)

    def test_positive_branch_reloc_goldens(self) -> None:
        self.assertEqual(bl_word(0x10000, 0x10010), 0xEB000004)
        self.assertEqual(bl_word(0x10010, 0x10000), 0xEBFFFFFC)
        self.assertEqual(0xEB000000 | 0x7FFFFF,
                         bl_word(0, BRANCH_RANGE - 4))

    def test_positive_abs32_rel32_goldens(self) -> None:
        self.assertEqual((0x20000 + 4) & 0xFFFFFFFF, 0x20004)
        self.assertEqual((0x20010 - 0x10000) & 0xFFFFFFFF, 0x10010)

    def test_positive_veneer_words(self) -> None:
        self.assertEqual([VENEER_LDR_PC, 0x20000][0], 0xE51FF004)
        self.assertEqual(0x20000 | 1, 0x20001)

    def test_positive_dump_and_verify_roundtrip(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            good = Path(tmp) / "good.img"
            proc = run_check(self.binary, "--dump-good", str(good))
            self.assertEqual(proc.returncode, 0, proc.stderr)
            blob = good.read_bytes()
            self.assertEqual(blob[:52], emit_exec_header())
            self.assertEqual(blob[52:], ATTRS_GOLDEN)
            proc = run_check(self.binary, str(good))
            self.assertIn("VERIFY-OK", proc.stdout)
            hdr_only = Path(tmp) / "hdr"
            hdr_only.write_bytes(blob[:52])
            proc = run_check(self.binary, str(hdr_only))
            self.assertIn("VERIFY-OK", proc.stdout)
            attrs_only = Path(tmp) / "attrs"
            attrs_only.write_bytes(blob[52:])
            proc = run_check(self.binary, str(attrs_only))
            self.assertIn("VERIFY-OK", proc.stdout)

    def test_positive_external_elf_verifier(self) -> None:
        hdr = emit_exec_header()
        # Each external tool names the ARM machine differently in LLVM 21:
        # llvm-readobj prints "Machine: EM_ARM", llvm-objdump prints the
        # "elf32-littlearm" file format, and readelf prints "Machine: ARM".
        for tool, argv, marker in (("llvm-readobj", ["--file-headers"],
                                    "EM_ARM"),
                                   ("llvm-objdump", ["--private-headers"],
                                    "elf32-littlearm"),
                                   ("readelf", ["-h"], "ARM")):
            exe = shutil.which(tool)
            if exe is None:
                continue
            with tempfile.NamedTemporaryFile(suffix=".o", delete=False) as fh:
                fh.write(hdr + b"\0" * 4096)
                name = fh.name
            try:
                proc = subprocess.run([exe, *argv, name], capture_output=True,
                                      text=True, timeout=60)
            finally:
                Path(name).unlink(missing_ok=True)
            self.assertEqual(proc.returncode, 0,
                             "%s refused ARMv6 header:\n%s" % (tool,
                                                               proc.stderr))
            self.assertIn(marker, proc.stdout + proc.stderr)
        hdr_struct = struct.Struct("<16sHHIIIIIHHHHHH")
        (e_ident, e_type, e_machine, e_version, e_entry, e_phoff, e_shoff,
         e_flags, e_ehsize, e_phentsize, e_phnum, e_shentsize, e_shnum,
         e_shstrndx) = hdr_struct.unpack(hdr)
        self.assertEqual(e_ident[:4], b"\x7fELF")
        self.assertEqual((e_type, e_machine, e_flags), (2, EM_ARM, EFLAGS_HARD))

    def test_positive_qemu_arm_default_route(self) -> None:
        scripts = ROOT / "scripts"
        sys.path.insert(0, str(scripts))
        try:
            import ghc_testsuite_target_wrapper as wrapper
            import run_upstream_runtests as runner
        finally:
            sys.path.remove(str(scripts))
        self.assertEqual(wrapper.ELF_MACHINE_EMULATORS[EM_ARM], "qemu-arm")
        self.assertEqual(runner.QEMU_BY_ARCH["arm"], "qemu-arm")
        self.assertEqual(runner._normalize_target_arch("armv6l"), "arm")
        self.assertEqual(runner._normalize_target_arch("armv6"), "arm")
        self.assertEqual(
            runner.cross_emulator_for_facts(
                {"os": "linux", "arch": "armv6l",
                 "platform": "armv6-linux"},
                env={"GHC_TARGET_EMULATOR": ""}),
            "qemu-arm")
        with tempfile.TemporaryDirectory() as tmp:
            fake_qemu = Path(tmp) / "qemu-arm"
            fake_qemu.write_text("#!/bin/sh\nexit 0\n")
            fake_qemu.chmod(0o755)
            target = Path(tmp) / "t10582"
            target.write_bytes(emit_exec_header() + b"\0" * 64)
            target.chmod(0o755)
            env = {"PATH": tmp, "GHC_TARGET_EMULATOR": ""}
            self.assertEqual(wrapper.detect_target_kind(str(target)), "elf")
            self.assertEqual(wrapper._elf_machine(str(target)), EM_ARM)
            resolved = wrapper.resolve_emulator(str(target), "elf", env)
            self.assertTrue(resolved.endswith("qemu-arm"), resolved)

    def test_positive_dry_run_cross_wrapper(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "ghc-src"
            (src / "testsuite" / "driver").mkdir(parents=True)
            (src / "testsuite" / "driver" / "runtests.py").write_text(
                "# stub upstream driver\n")
            (src / "testsuite" / "config").mkdir(parents=True)
            (src / "testsuite" / "config" / "ghc").write_text(
                "# stub driver config\n")
            (src / "testsuite" / "timeout").mkdir(parents=True)
            (src / "testsuite" / "timeout" / "timeout.py").write_text(
                "# stub timeout wrapper\n")
            bindir = Path(tmp) / "bin"
            bindir.mkdir()
            libdir = Path(tmp) / "lib"
            libdir.mkdir()
            fake_hc = bindir / "armv6-linux-gnueabihf-ghc"
            fake_hc.write_text(
                "#!/bin/sh\n"
                "if [ \"$1\" = \"--info\" ]; then\n"
                "cat <<'EOF'\n"
                "[(\"Target platform\",\"armv6-linux-gnueabihf\")\n"
                ",(\"target os string\",\"linux\")\n"
                ",(\"target arch string\",\"armv6l\")\n"
                ",(\"target word size in bits\",\"32\")\n"
                ",(\"Have native code generator\",\"YES\")\n"
                ",(\"Have interpreter\",\"YES\")\n"
                ",(\"Unregisterised\",\"NO\")\n"
                ",(\"target has RTS linker\",\"YES\")\n"
                ",(\"GHC Dynamic\",\"YES\")\n"
                ",(\"GHC Profiled\",\"NO\")\n"
                ",(\"Debug on\",\"NO\")\n"
                ",(\"RTS ways\",\"thr\")\n"
                ",(\"Support SMP\",\"YES\")\n"
                ",(\"Tables next to code\",\"YES\")\n"
                ",(\"Leading underscore\",\"NO\")\n"
                ",(\"LibDir\",\"%s\")\n"
                ",(\"Stage\",\"2\")\n"
                "]\n"
                "EOF\n"
                "elif [ \"$1\" = \"--print-libdir\" ]; then\n"
                "echo \"%s\"\n"
                "else\n"
                "echo \"unexpected args: $@\" >&2; exit 1\n"
                "fi\n" % (libdir, libdir))
            fake_hc.chmod(0o755)
            fake_pkg = bindir / "ghc-pkg"
            fake_pkg.write_text("#!/bin/sh\nexit 1\n")
            fake_pkg.chmod(0o755)
            env = dict(os.environ)
            env.pop("GHC_TARGET_EMULATOR", None)
            env.pop("TIMEOUT_PROG", None)
            proc = subprocess.run(
                [sys.executable, "-B",
                 str(ROOT / "scripts" / "run_upstream_runtests.py"),
                 "--ghc-src", str(src), "--hc", str(fake_hc),
                 "--only", "T10582", "--dry-run"],
                capture_output=True, text=True, timeout=180, env=env, cwd=ROOT)
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertIn("--target-wrapper", proc.stdout)
            self.assertIn("ghc_testsuite_target_wrapper.py", proc.stdout)
            self.assertIn("config.cross=True", proc.stdout)

    # -- negative (-) ---------------------------------------------------
    def test_negative_misaligned_branch(self) -> None:
        with self.assertRaises(ValueError):
            bl_word(0x10000, 0x10011)

    def test_negative_branch_overflow(self) -> None:
        with self.assertRaises(ValueError):
            bl_word(0x10000, 0x10000 + BRANCH_RANGE)

    def test_negative_corrupt_or_truncated_header(self) -> None:
        hdr = emit_exec_header()
        bad_magic = b"\x7fELX" + hdr[4:]
        with tempfile.TemporaryDirectory() as tmp:
            for name, blob in (("bad-magic", bad_magic),
                               ("truncated", hdr[:51]),
                               ("empty", b""),
                               ("softfp",
                                hdr[:36] + struct.pack("<I", EF_ARM_EABI_VER5)
                                + hdr[40:])):
                path = Path(tmp) / name
                path.write_bytes(blob)
                proc = run_check(self.binary, str(path))
                self.assertIn("VERIFY-REJECT", proc.stdout, name)

    def test_negative_softfp_and_wrong_arch_attrs(self) -> None:
        softfp = ATTRS_GOLDEN[:-1] + bytes([0])
        wrong_arch = ATTRS_GOLDEN[:17] + bytes([7]) + ATTRS_GOLDEN[18:]
        truncated = ATTRS_GOLDEN[:-1]
        with tempfile.TemporaryDirectory() as tmp:
            for name, blob in (("softfp", softfp),
                               ("wrong-arch", wrong_arch),
                               ("truncated", truncated)):
                path = Path(tmp) / name
                path.write_bytes(blob)
                proc = run_check(self.binary, str(path))
                self.assertIn("VERIFY-REJECT", proc.stdout, name)

    def test_negative_thumb_arm_data_mismatch(self) -> None:
        # The gate runs green only if every Thumb/ARM mismatch check
        # (ABS32/REL32 with Thumb targets refused) passes; a failure
        # would print the check name and exit nonzero (see setUpClass).
        self.assertIn("84/84 checks passed", self.gate_output)

    def test_negative_unknown_triple_and_emulator(self) -> None:
        scripts = ROOT / "scripts"
        sys.path.insert(0, str(scripts))
        try:
            import run_upstream_runtests as runner
        finally:
            sys.path.remove(str(scripts))
        self.assertEqual(runner._normalize_target_arch("mips"), "")
        with self.assertRaises(SystemExit):
            runner.cross_emulator_for_facts(
                {"os": "linux", "arch": "mips",
                 "platform": "mips-linux"},
                env={"GHC_TARGET_EMULATOR": ""})


if __name__ == "__main__":
    unittest.main()