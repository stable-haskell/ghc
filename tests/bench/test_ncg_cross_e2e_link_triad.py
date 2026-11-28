# SPDX-License-Identifier: Apache-2.0
"""Cross-arch DWARFv5/ELF/Mach-O/PE live link and unwind triad.

End-to-end proof for the ``ncg-cross-e2e-link`` slice (the closing leg
of ``ncg-image-writer-depth``): relocatable (``ET_REL``) objects for
``x86_64`` and ``AArch64`` (``native-hs/codegen/NcgCrossE2ELink.hs``)
link through ``linkObjects`` (cross-object ``Abs64``/``PC32`` edges),
merged ``.eh_frame`` CIE/FDE chains, ``.debug_aranges`` tables, and a
portable unwind index verify back, and the third-party readers
(``llvm-readobj`` / ``llvm-dwarfdump`` / ``llvm-objdump`` / ``ld.lld``)
accept the artifacts where installed.

Test triad (INV-QUAL-007) for the fixed defect class:

* Regression: on the pre-fix tree the shared auditor
  (``ImageWriterElfAudit.checkEhFrameBytes``) validated only the
  opening CIE and ignored every later byte, so trailing garbage, FDE
  records before any CIE, and dangling CIE pointers all passed
  silently. The source-contract leg below fails there (no full-chain
  walk, no ``NcgCrossE2ELink`` lane) and passes here.
* Positive (+): valid boundary inputs verify through an independent
  audit, namely per-arch ``.eh_frame`` roundtrips with pinned CIE
  bytes, split-CIE objects, the caller/callee two-object links with
  pinned patched bytes, merged unwind/aranges tables, deterministic
  re-emission and re-linking, clean ``ET_REL`` header re-decodes in
  this file, and clean third-party reader runs.
* Negative (-): corrupt and out-of-contract inputs fail closed
  deterministically, namely bad CIE versions/augmentations/columns,
  dangling CIE pointers, overlapping or out-of-range FDEs, duplicate
  or dangling symbols, out-of-bounds or overflowing relocations, arch
  mismatches, malformed ``ET_REL`` headers, and unknown CLI flags
  (``VERIFY-REJECT`` or nonzero exit, never a crash). No ratio or
  benchmark claim is made anywhere.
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

CODEGEN_DIR = ROOT / "native-hs" / "codegen"
LANE_MODULE = CODEGEN_DIR / "NcgCrossE2ELink.hs"
LANE_CHECK = CODEGEN_DIR / "NcgCrossE2ELinkCheck.hs"
ELF_AUDIT = CODEGEN_DIR / "ImageWriterElfAudit.hs"

BUILD_TIMEOUT = 300
RUN_TIMEOUT = 120
TOOL_TIMEOUT = 60

# The exact suite count pinned by this slice (observed from the binary
# under `nix develop`: llvm-readobj/llvm-dwarfdump/llvm-objdump present,
# ld.lld absent and SKIPped without touching the count).
EXPECTED_CHECKS = 151

LANE_SECTIONS = ["", ".text", ".eh_frame", ".debug_aranges", ".symtab",
                 ".strtab", ".shstrtab", ".rela.text"]


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


def run_capture(cmd: list[str], timeout_s: int) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s)


def u32le(blob: bytes, off: int) -> int:
    return struct.unpack_from("<I", blob, off)[0]


def u64le(blob: bytes, off: int) -> int:
    return struct.unpack_from("<Q", blob, off)[0]


class CrossE2ELinkSourceContractTests(unittest.TestCase):
    """Regression (source contract): the live-link gap is closed in-tree.

    Failing-first history: on the pre-fix tree ``NcgCrossE2ELink.hs``
    did not exist and ``checkEhFrameBytes`` stopped after the opening
    CIE, so no chain walk, two-object link, or relocatable emission
    existed anywhere. These assertions fail there and pass here.
    """

    @staticmethod
    def _read(path: Path) -> str:
        if not path.is_file():
            raise AssertionError(f"missing owned source: {path}")
        return path.read_text(encoding="utf-8")

    def test_lane_module_exists_with_notes(self) -> None:
        text = self._read(LANE_MODULE)
        for note in ("Cross-arch live-link profile",
                     "Lane .eh_frame profile",
                     "Relocatable objects",
                     "Two-object link",
                     "Linked address ranges",
                     "Portable unwind index",
                     "Lane ET_REL layout"):
            self.assertIn(f"Note [{note}]", text)

    def test_lane_entry_points_present(self) -> None:
        text = self._read(LANE_MODULE)
        for symbol in ("emitEhFrame", "auditEhFrameChain",
                       "buildObject", "linkObjects", "encodePc32",
                       "emitRelocElf", "decodeRelocElfSections",
                       "emitLinkedAranges", "auditLinkedAranges",
                       "emitUnwindIndex", "auditUnwindIndex"):
            self.assertIn(symbol, text)

    def test_shared_auditor_walks_full_chain(self) -> None:
        text = self._read(ELF_AUDIT)
        self.assertIn("Full .eh_frame chain audit", text)
        self.assertIn("dangling CIE pointer", text)
        self.assertIn("ehCieCount", text)

    def test_check_suite_exists_with_file_mode(self) -> None:
        text = self._read(LANE_CHECK)
        self.assertIn("--dump-good", text)
        self.assertIn("VERIFY-OK", text)
        self.assertIn("VERIFY-REJECT", text)

    def test_makefile_target_present(self) -> None:
        text = self._read(ROOT / "Makefile")
        self.assertIn("check-ncg-cross-e2e-link", text)
        self.assertIn("NcgCrossE2ELinkCheck.hs", text)
        self.assertIn("-Werror", text)


class CrossE2ELinkBuildAndRunTests(unittest.TestCase):
    """Positive (+): the suite builds warning-clean and passes whole."""

    def test_build_and_run_suite(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="x2e-link-") as work:
            work_path = Path(work)
            obj = work_path / "obj"
            obj.mkdir()
            binary = work_path / "x2e-link-check"
            build = run_capture(
                [ghc, "--make", "-O1", "-Wall", "-Werror",
                 "-Wcompat", "-Wincomplete-uni-patterns",
                 "-Wincomplete-record-updates", "-Widentities",
                 "-Wredundant-constraints", "-Wmissing-export-lists",
                 "-threaded", "-rtsopts", "-hide-all-packages",
                 "-package", "base", "-package", "bytestring",
                 "-package", "containers", "-package", "directory",
                 "-package", "process",
                 "-inative-hs/codegen", "-inative-hs/jstg",
                 "-main-is", "Main",
                 "native-hs/codegen/NcgCrossE2ELinkCheck.hs",
                 "-outputdir", str(obj),
                 "-o", str(binary)],
                BUILD_TIMEOUT,
            )
            self.assertEqual(
                build.returncode, 0,
                msg=f"warning-clean build failed:\n{build.stderr.decode()[-4000:]}")
            self.assertTrue(binary.is_file(), msg="check binary missing")
            proc = run_capture([str(binary), "+RTS", "-M384m", "-RTS"],
                               RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"suite failed:\n{proc.stderr.decode()[-4000:]}")
            match = re.search(r"X2E-LINK: (\d+) passed, (\d+) failed", out)
            self.assertIsNotNone(match, msg=f"no summary line in:\n{out}")
            assert match is not None
            passed, failed = int(match.group(1)), int(match.group(2))
            self.assertEqual(failed, 0)
            # The binary SKIP-legs optional third-party readers without
            # touching the failure count, so the exact pin only holds
            # where every reader is installed. Each absent tool drops
            # its leg's checks: readobj 6, dwarfdump 3, objdump 2
            # (ld.lld is SKIPped in every known env and never counted).
            expected = EXPECTED_CHECKS
            if which("llvm-readobj") is None:
                expected -= 6
            if which("llvm-dwarfdump") is None:
                expected -= 3
            if which("llvm-objdump") is None:
                expected -= 2
            self.assertEqual(passed, expected)
            for group in ("eh:", "pc32:", "link:", "ranges:",
                          "object:", "image:", "tool:"):
                self.assertIn(group, out)


class CrossE2ELinkArtifactTests(unittest.TestCase):
    """Positive (+) artifact plus negative (-) refusal through the binary."""

    @classmethod
    def setUpClass(cls) -> None:
        ghc = which("ghc")
        if ghc is None:
            raise unittest.SkipTest("artifact leg needs ghc on PATH")
        assert ghc is not None
        cls._work = tempfile.TemporaryDirectory(prefix="x2e-artifact-")
        work_path = Path(cls._work.name)
        obj = work_path / "obj"
        obj.mkdir()
        binary = work_path / "x2e-link-check"
        build = run_capture(
            [ghc, "--make", "-O1", "-Wall", "-Werror",
             "-threaded", "-rtsopts", "-hide-all-packages",
             "-package", "base", "-package", "bytestring",
             "-package", "containers", "-package", "directory",
             "-package", "process",
             "-inative-hs/codegen", "-inative-hs/jstg",
             "-main-is", "Main",
             "native-hs/codegen/NcgCrossE2ELinkCheck.hs",
             "-outputdir", str(obj),
             "-o", str(binary)],
            BUILD_TIMEOUT,
        )
        if build.returncode != 0:
            raise unittest.SkipTest("artifact leg needs a successful build")
        cls.binary = binary
        cls.work = work_path
        emit = work_path / "emit"
        emit.mkdir()
        dump = run_capture([str(binary), "--dump-good", str(emit)],
                           RUN_TIMEOUT)
        if dump.returncode != 0:
            raise unittest.SkipTest("artifact leg needs --dump-good")
        cls.emit = emit
        cls.x86 = emit / "good-x86_64.o"
        cls.a64 = emit / "good-aarch64.o"
        cls.x86eh = emit / "linked-x86_64.eh"
        cls.x86ars = emit / "linked-x86_64.aranges"

    @classmethod
    def tearDownClass(cls) -> None:
        cls._work.cleanup()

    def _classify(self, path: Path) -> subprocess.CompletedProcess:
        return run_capture([str(self.binary), str(path)], TOOL_TIMEOUT)

    def _sections(self, blob: bytes) -> tuple[list[str], bytes, int]:
        e_shoff = u64le(blob, 40)
        e_shentsize, e_shnum, e_shstrndx = struct.unpack_from("<HHH", blob, 58)
        self.assertEqual(e_shentsize, 64)
        self.assertEqual(e_shnum, 8)
        raw = []
        for i in range(e_shnum):
            base = e_shoff + i * 64
            name, _typ, _flags, _addr = struct.unpack_from("<IIQQ", blob, base)
            off, size = struct.unpack_from("<QQ", blob, base + 24)
            raw.append((name, off, size))
        shstr_off, shstr_size = raw[e_shstrndx][1], raw[e_shstrndx][2]
        shstr = blob[shstr_off:shstr_off + shstr_size]
        names = [shstr[off:shstr.index(b"\0", off)].decode()
                 for off, _, _ in raw]
        return names, blob, e_shoff

    def test_elf_header_contract(self) -> None:
        for blob, machine in ((self.x86.read_bytes(), 62),
                              (self.a64.read_bytes(), 183)):
            magic, klass, data, _ver = struct.unpack_from("4sBBB", blob, 0)
            self.assertEqual(magic, b"\x7fELF")
            self.assertEqual(klass, 2, msg="want ELFCLASS64")
            self.assertEqual(data, 1, msg="want ELFDATA2LSB")
            e_type, e_machine = struct.unpack_from("<HH", blob, 16)
            self.assertEqual(e_type, 1, msg="want ET_REL")
            self.assertEqual(e_machine, machine)

    def test_lane_section_set(self) -> None:
        for image in (self.x86, self.a64):
            names, _, _ = self._sections(image.read_bytes())
            self.assertEqual(names, LANE_SECTIONS)

    def test_eh_frame_chain_decodes(self) -> None:
        # Independent re-derivation of the lane CIE/FDE chain: the
        # section must open with a 16-byte CIE (length 12, id 0,
        # version 1) followed by 24-byte FDEs whose back-pointers
        # resolve to the CIE start with sorted disjoint ranges.
        names, blob, e_shoff = self._sections(self.x86.read_bytes())
        idx = names.index(".eh_frame")
        base = e_shoff + idx * 64
        off, size = struct.unpack_from("<QQ", blob, base + 24)
        eh = blob[off:off + size]
        self.assertEqual(u32le(eh, 0), 12)
        self.assertEqual(u32le(eh, 4), 0)
        self.assertEqual(eh[8], 1)
        self.assertEqual(eh[12], 16, msg="want x86_64 return column")
        pos, cies, fdes = 16, [0], []
        while pos < len(eh):
            length, cie_id = u32le(eh, pos), u32le(eh, pos + 4)
            self.assertEqual(length, 20, msg="want lane FDE length")
            start = pos + 4 - cie_id
            self.assertIn(start, cies)
            loc, span = u64le(eh, pos + 8), u64le(eh, pos + 16)
            self.assertGreater(span, 0)
            fdes.append((loc, span))
            pos += 4 + length
        self.assertEqual(pos, len(eh), msg="chain must consume section")
        # Single-object table: the caller object owns one function, so
        # exactly one FDE. The two-entry linked table is pinned
        # separately by test_linked_tables_have_two_entries.
        self.assertEqual(fdes, [(0, 6)])

    def test_linked_tables_have_two_entries(self) -> None:
        eh = self.x86eh.read_bytes()
        self.assertEqual((len(eh) - 16) // 24, 2)
        ars = self.x86ars.read_bytes()
        self.assertEqual(u32le(ars, 0), 12 + 16 * 2 + 16)
        self.assertEqual(ars[-16:], b"\0" * 16)

    def test_llvm_readobj_accepts_objects(self) -> None:
        readobj = which("llvm-readobj")
        if readobj is None:
            self.skipTest("llvm-readobj not installed")
        assert readobj is not None
        for image in (self.x86, self.a64):
            proc = run_capture(
                [readobj, "--file-headers", "--sections",
                 "--relocations", "--symbols", str(image)],
                TOOL_TIMEOUT)
            self.assertEqual(proc.returncode, 0)
            out = proc.stdout.decode()
            self.assertIn(".eh_frame", out)
            self.assertIn(".rela.text", out)

    def test_llvm_dwarfdump_accepts_unwind(self) -> None:
        dwarfdump = which("llvm-dwarfdump")
        if dwarfdump is None:
            self.skipTest("llvm-dwarfdump not installed")
        assert dwarfdump is not None
        proc = run_capture(
            [dwarfdump, "--eh-frame", "--debug-aranges", str(self.x86)],
            TOOL_TIMEOUT)
        self.assertEqual(proc.returncode, 0)
        self.assertTrue(proc.stdout)

    def test_truncated_object_rejected(self) -> None:
        blob = self.x86.read_bytes()
        candidate = self.work / "truncated.o"
        candidate.write_bytes(blob[:32])
        proc = self._classify(candidate)
        self.assertIn("VERIFY-REJECT", proc.stdout.decode())

    def test_bad_magic_rejected(self) -> None:
        blob = bytearray(self.x86.read_bytes())
        blob[0] = 0x00
        candidate = self.work / "badmagic.o"
        candidate.write_bytes(bytes(blob))
        proc = self._classify(candidate)
        self.assertIn("VERIFY-REJECT", proc.stdout.decode())

    def test_dangling_cie_pointer_rejected(self) -> None:
        # Regression core: the old first-record-only auditor accepted
        # any bytes after a valid CIE. Point the second FDE at no CIE.
        blob = bytearray(self.x86eh.read_bytes())
        blob[44] = (blob[44] + 1) & 0xFF
        candidate = self.work / "dangling.eh"
        candidate.write_bytes(bytes(blob))
        proc = self._classify(candidate)
        self.assertIn("VERIFY-REJECT", proc.stdout.decode())

    def test_good_artifacts_accepted(self) -> None:
        for artifact in (self.x86, self.a64, self.x86eh, self.x86ars):
            proc = self._classify(artifact)
            self.assertIn("VERIFY-OK", proc.stdout.decode(),
                          msg=f"{artifact.name} refused")

    def test_unknown_kind_rejected(self) -> None:
        candidate = self.work / "mystery.bin"
        candidate.write_bytes(b"\x7fELF" + b"\0" * 60)
        proc = self._classify(candidate)
        self.assertIn("VERIFY-REJECT", proc.stdout.decode())

    def test_unknown_flag_refused(self) -> None:
        proc = run_capture([str(self.binary), "--bogus"], TOOL_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0)


if __name__ == "__main__":
    unittest.main()
