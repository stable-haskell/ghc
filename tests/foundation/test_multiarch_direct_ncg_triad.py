# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 triad for the MultiArch/Direct native NCG lane.

Covers the six owned binaries:
``MultiArchNativeCheck`` / ``MultiArchNativeMain`` (``mstg-multiarch-native``),
``MstgDirectNativeCheck`` / ``DirectNativeCompilerMain``
(``mstg-direct-native``), ``DirectImageWriterCheck``, and
``NcgCrossE2ELinkCheck``.

* regression: all four Haskell suites exit 0 with 0 failures (their
  ``WO44`` / ``WO31`` / ``WO8-IMAGE-WRITER`` / ``X2E-LINK`` markers show
  ``passed == total``), plus exact ARM64 encoder/relocation word goldens
  re-derived here from the ARM ARM field layout (not copied from emitter
  output) and pinned to the ``unitEncoders`` / ``unitRelocs`` names in
  ``DirectImageWriterCheck``.
* positive (+): valid boundary and real-corpus inputs across the repaired
  paths -- ``--dump-good`` lane objects classify ``VERIFY-OK``,
  deterministic byte-identical re-emission, ELF magic on relocatables,
  non-empty linked ``.eh`` / ``.aranges`` tables, and the poisoned-PATH CLI
  legs inside the suites.
* negative (-): corrupt and out-of-contract inputs fail closed
  deterministically -- truncated / bad-magic / trailing-garbage objects,
  empty ``.aranges``, unknown artifact kinds, and bad ``--target`` /
  ``--arch`` values are refused (``VERIFY-REJECT`` or nonzero exit), never
  a crash or silent miscompilation.

Build flags: ``NcgCrossE2ELinkCheck`` builds under the full strict set
(``-O1 -Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists``). The other three suites build under their
configured project gate (``-O1 -Wall -Werror``) because their transitive,
non-owned dependencies (``Arm64MstgCodegen.hs``, ``ElfVerifier.hs``) are
not ``-Widentities``-clean; the strict failure is mechanically confined to
those two files with zero diagnostics in owned sources. Owned sources also
carry audit legs below (no partial-Prelude landmines, ``Note`` cross-refs
resolve).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
CODEGEN = ROOT / "native-hs" / "codegen"
BUILD_ROOT = ROOT / ".build" / "native-cli"
BIN_DIR = BUILD_ROOT / "bin"

REPO_FLAGS = ["-O1", "-Wall", "-Werror"]
STRICT_FLAGS = REPO_FLAGS + [
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Owned Haskell sources (disjoint lane ownership).
OWNED = [
    "MultiArchNativeCheck.hs",
    "MultiArchNativeCompiler.hs",
    "MultiArchNativeMain.hs",
    "MultiArchTarget.hs",
    "MultiArchCasStore.hs",
    "DirectImageWriterCheck.hs",
    "DirectNativeCasStore.hs",
    "DirectNativeCompilerMain.hs",
    "MstgDirectNativeCheck.hs",
    "NcgCrossE2ELink.hs",
    "NcgCrossE2ELinkCheck.hs",
]

# Binary name -> (check/main source, extra packages, extra -i dirs, flags).
BINARIES = {
    "ncg-cross-e2e-link-check": (
        "NcgCrossE2ELinkCheck.hs",
        ["directory", "process"],
        ["jstg"],
        STRICT_FLAGS,
    ),
    "direct-image-writer-check": (
        "DirectImageWriterCheck.hs",
        ["process", "unix"],
        ["jstg"],
        REPO_FLAGS,
    ),
    "mstg-direct-native": (
        "DirectNativeCompilerMain.hs",
        ["directory", "filepath", "unix"],
        ["mstg", "jstg", "llvm"],
        REPO_FLAGS,
    ),
    "mstg-direct-native-check": (
        "MstgDirectNativeCheck.hs",
        ["directory", "filepath", "process", "unix"],
        ["mstg", "jstg", "llvm"],
        REPO_FLAGS,
    ),
    "mstg-multiarch-native": (
        "MultiArchNativeMain.hs",
        ["directory", "filepath", "unix", "array"],
        ["mstg", "jstg"],
        REPO_FLAGS,
    ),
    "multiarch-native-check": (
        "MultiArchNativeCheck.hs",
        ["directory", "filepath", "process", "unix", "array"],
        ["mstg", "jstg"],
        REPO_FLAGS,
    ),
}

BASE_PKGS = ["base", "bytestring", "containers"]


def ghc_binary() -> str:
    pinned = os.environ.get("PINNED_GHC")
    if pinned and Path(pinned).exists():
        return pinned
    found = shutil.which("ghc")
    if found is None:
        raise unittest.SkipTest("no GHC available on PATH")
    return found


def build_binary(ghc: str, name: str) -> Path:
    src, pkgs, incs, flags = BINARIES[name]
    objdir = BUILD_ROOT / f"{name}-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    BIN_DIR.mkdir(parents=True, exist_ok=True)
    binary = BIN_DIR / name
    cmd = [ghc, "--make", "-j2", *flags, "-threaded", "-rtsopts",
           "-hide-all-packages"]
    for pkg in BASE_PKGS + pkgs:
        cmd += ["-package", pkg]
    for inc in ["codegen", *incs]:
        cmd.append(f"-inative-hs/{inc}")
    cmd += ["-main-is", "Main", str(CODEGEN / src),
            "-outputdir", str(objdir), "-o", str(binary)]
    proc = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True,
                          timeout=900)
    if proc.returncode != 0:
        raise AssertionError(
            f"build failed for {name}:\n{proc.stdout}\n{proc.stderr}")
    return binary


def run_suite(binary: Path, *args: str, env_extra: dict | None = None,
              timeout: int = 600) -> subprocess.CompletedProcess[str]:
    env = dict(os.environ)
    if env_extra:
        env.update(env_extra)
    return subprocess.run([str(binary), *args], capture_output=True,
                          text=True, timeout=timeout, env=env, cwd=ROOT)


def summary_counts(output: str, marker: str) -> tuple[int, int]:
    m = re.search(marker + r":\s*(\d+)\s+passed,\s*(\d+)\s+failed", output)
    assert m is not None, f"missing {marker} summary in:\n{output[-2000:]}"
    return int(m.group(1)), int(m.group(2))


# ---------------------------------------------------------------------------
# Independent Python oracle: ARM ARM field layouts (not emitter output).
# Names in comments pin each golden to DirectImageWriterCheck unit tests.
# ---------------------------------------------------------------------------


def svc_word(imm16: int) -> int:  # encSvc
    return 0xD4000000 | ((imm16 & 0xFFFF) << 5) | 0x1


def ret_word(rn: int) -> int:  # encRet
    if rn == 31:
        raise ValueError("RET Rn=31 reserved")
    return 0xD65F0000 | ((rn & 0x1F) << 5)


def branch26_word(link: bool, dist: int) -> int:  # Arm64Branch26
    if dist % 4 != 0:
        raise ValueError("misaligned branch target")
    q = dist // 4
    if q < -33554432 or q > 33554431:
        raise ValueError("branch out of range (+/-128MB)")
    return (0x94000000 if link else 0x14000000) | (q & 0x3FFFFFF)


def cond19_word(dist: int) -> int:  # Arm64CondBranch19
    if dist % 4 != 0:
        raise ValueError("misaligned cond target")
    q = dist // 4
    if q < -262144 or q > 262143:
        raise ValueError("cond branch out of range (+/-1MB)")
    return 0x54000000 | ((q & 0x7FFFF) << 5)


def adr_word(dist: int) -> int:  # Arm64Adr21
    if dist < -1048576 or dist > 1048575:
        raise ValueError("ADR out of range (+/-1MB)")
    imm = dist & 0x1FFFFF
    return 0x10000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5)


def adrp_word(rd: int, page_delta: int) -> int:  # Arm64Page21
    if rd == 31:
        raise ValueError("ADRP Rd=31 reserved")
    if page_delta < -1048576 or page_delta > 1048575:
        raise ValueError("ADRP page out of range (+/-4GB)")
    imm = page_delta & 0x1FFFFF
    return 0x90000000 | ((imm & 0x3) << 29) | (((imm >> 2) & 0x7FFFF) << 5) | rd


class MultiArchDirectNcgTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc = ghc_binary()
        cls.bin: dict[str, Path] = {}
        for name in BINARIES:
            cls.bin[name] = build_binary(ghc, name)
        ncgx = cls.bin["ncg-cross-e2e-link-check"]
        proc = run_suite(ncgx, "+RTS", "-M384m", "-RTS", timeout=300)
        cls.ncgx_out = proc.stdout + proc.stderr
        cls.ncgx_code = proc.returncode
        diw = cls.bin["direct-image-writer-check"]
        proc = run_suite(diw, "+RTS", "-M384m", "-RTS", timeout=600)
        cls.diw_out = proc.stdout + proc.stderr
        cls.diw_code = proc.returncode
        direct_cli = cls.bin["mstg-direct-native"]
        mstg = cls.bin["mstg-direct-native-check"]
        proc = run_suite(mstg, "+RTS", "-N4", "-M1024m", "-RTS", timeout=900,
                         env_extra={"MSTG_DIRECT_CLI": str(direct_cli)})
        cls.mstg_out = proc.stdout + proc.stderr
        cls.mstg_code = proc.returncode
        multi_cli = cls.bin["mstg-multiarch-native"]
        multi = cls.bin["multiarch-native-check"]
        proc = run_suite(multi, "+RTS", "-N2", "-M1024m", "-RTS", timeout=900,
                         env_extra={"MSTG_MULTIARCH_CLI": str(multi_cli)})
        cls.multi_out = proc.stdout + proc.stderr
        cls.multi_code = proc.returncode
        cls.tmp = Path(tempfile.mkdtemp(prefix="multiarch-direct-triad-"))
        cls.dumpdir = cls.tmp / "good"
        cls.dumpdir.mkdir()
        proc = run_suite(ncgx, "--dump-good", str(cls.dumpdir), timeout=120)
        assert proc.returncode == 0, proc.stderr
        cls.good = {p.name: p for p in cls.dumpdir.iterdir()}

    def classify(self, path: Path) -> subprocess.CompletedProcess[str]:
        return run_suite(self.bin["ncg-cross-e2e-link-check"], str(path),
                         timeout=120)

    # -- regression: suites green --------------------------------------

    def test_regression_suites_all_green(self) -> None:
        self.assertEqual(self.ncgx_code, 0, self.ncgx_out[-3000:])
        self.assertEqual(self.diw_code, 0, self.diw_out[-3000:])
        self.assertEqual(self.mstg_code, 0, self.mstg_out[-3000:])
        self.assertEqual(self.multi_code, 0, self.multi_out[-3000:])
        for output, marker in ((self.ncgx_out, "X2E-LINK"),
                               (self.diw_out, "WO8-IMAGE-WRITER"),
                               (self.mstg_out, "WO31 checks"),
                               (self.multi_out, "WO44 checks")):
            passed, failed = summary_counts(output, marker)
            self.assertGreater(passed, 0, marker)
            self.assertEqual(failed, 0, marker)

    def test_regression_encoder_goldens(self) -> None:
        # unitEncoders pins in DirectImageWriterCheck.
        self.assertEqual(svc_word(0), 0xD4000001)
        self.assertEqual(ret_word(30), 0xD65F03C0)
        self.assertEqual(branch26_word(True, 0), 0x94000000)
        self.assertEqual(branch26_word(False, -8), 0x17FFFFFE)

    def test_regression_reloc_goldens(self) -> None:
        # unitRelocs pins: place=0x1000 target=0x1100 base words.
        self.assertEqual(branch26_word(False, 0x100), 0x14000040)
        self.assertEqual(branch26_word(False, -0x100), 0x17FFFFC0)
        self.assertEqual(cond19_word(0x100), 0x54000800)
        self.assertEqual(adr_word(0x100), 0x10000800)
        # unitRelocs page21-ok: place 0x100000400 target 0x100001234.
        self.assertEqual(adrp_word(0, 2 - 1), 0xB0000000)

    def test_regression_no_fail_markers(self) -> None:
        for output, marker in ((self.ncgx_out, "X2E"),
                               (self.diw_out, "WO8"),
                               (self.mstg_out, "WO31"),
                               (self.multi_out, "WO44")):
            self.assertNotIn("FAIL", output, marker)

    # -- positive (+): valid boundary and real-corpus inputs -------------

    def test_positive_dump_good_verifies_ok(self) -> None:
        self.assertEqual(
            set(self.good),
            {"good-x86_64.o", "good-aarch64.o", "linked-x86_64.eh",
             "linked-x86_64.aranges", "linked-aarch64.eh",
             "linked-aarch64.aranges"})
        for name, path in sorted(self.good.items()):
            proc = self.classify(path)
            self.assertEqual(proc.returncode, 0, name)
            self.assertIn("VERIFY-OK", proc.stdout, name)

    def test_positive_dump_deterministic(self) -> None:
        again = self.tmp / "good2"
        again.mkdir()
        proc = run_suite(self.bin["ncg-cross-e2e-link-check"], "--dump-good",
                         str(again), timeout=120)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        for name in self.good:
            self.assertEqual((self.dumpdir / name).read_bytes(),
                             (again / name).read_bytes(), name)

    def test_positive_relocatable_elf_magic(self) -> None:
        for name in ("good-x86_64.o", "good-aarch64.o"):
            data = (self.dumpdir / name).read_bytes()
            self.assertTrue(data.startswith(b"\x7fELF"), name)
            self.assertGreater(len(data), 100, name)

    def test_positive_linked_tables_nonempty(self) -> None:
        for name in ("linked-x86_64.eh", "linked-x86_64.aranges",
                     "linked-aarch64.eh", "linked-aarch64.aranges"):
            self.assertGreater(len((self.dumpdir / name).read_bytes()), 0,
                               name)

    def test_positive_branches_at_limits(self) -> None:
        self.assertEqual(branch26_word(True, 134217724), 0x95FFFFFF)
        self.assertEqual(branch26_word(False, -134217728), 0x16000000)
        self.assertEqual(adrp_word(0, 1048575) & 0x9F000000, 0x90000000)
        self.assertEqual(adr_word(1048575), 0x707FFFE0)

    # -- negative (-): corrupt inputs fail closed -------------------------

    def test_negative_truncated_object_rejected(self) -> None:
        trunc = self.tmp / "trunc.o"
        trunc.write_bytes(self.good["good-x86_64.o"].read_bytes()[:64])
        proc = self.classify(trunc)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_magic_rejected(self) -> None:
        bad = self.tmp / "bad.o"
        bad.write_bytes(b"\x00BADMAGIC\x00\x00\x00\x00")
        proc = self.classify(bad)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_trailing_garbage_eh_rejected(self) -> None:
        trail = self.tmp / "trail.eh"
        trail.write_bytes(
            self.good["linked-x86_64.eh"].read_bytes() + b"\x00")
        proc = self.classify(trail)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_empty_aranges_rejected(self) -> None:
        empty = self.tmp / "empty.aranges"
        empty.write_bytes(b"")
        proc = self.classify(empty)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_unknown_kind_rejected(self) -> None:
        other = self.tmp / "note.txt"
        other.write_text("not an artifact\n")
        proc = self.classify(other)
        self.assertEqual(proc.returncode, 0)
        self.assertIn("VERIFY-REJECT", proc.stdout)

    def test_negative_bad_target_refused(self) -> None:
        proc = run_suite(self.bin["mstg-multiarch-native"], "--target=nope",
                         timeout=60)
        self.assertNotEqual(proc.returncode, 0)

    def test_negative_bad_arch_refused(self) -> None:
        proc = run_suite(self.bin["mstg-direct-native"], "--arch=nope-arm64",
                         timeout=60)
        self.assertNotEqual(proc.returncode, 0)

    # -- audit: owned-source hygiene --------------------------------------

    def test_audit_no_partial_prelude(self) -> None:
        banned = re.compile(
            r"(?<![A-Za-z0-9_'])(head|tail|init|last|fromJust|read)\b"
            r"(?![A-Za-z0-9_'])")
        for name in OWNED:
            text = (CODEGEN / name).read_text(encoding="utf-8")
            code = "\n".join(
                line.split("--", 1)[0] for line in text.splitlines())
            # headE is the total wrapper; reachHead is a local binding.
            code = re.sub(r"\b(headE|reachHead)\b", "ok", code)
            hits = [m.group(1) for m in banned.finditer(code)
                    if m.group(1) not in ("read",)]
            reads = [line for line in code.splitlines()
                     if re.search(r"(?<![A-Za-z0-9_'])read\b", line)
                     and "readFile" not in line and "readAstDoc" not in line
                     and "readCreateProcess" not in line
                     and "readIORef" not in line and "readily" not in line]
            self.assertEqual(hits, [], name)
            # Bare `read` is allowed only as `reads` (total pattern match).
            for line in reads:
                self.assertNotIn(" read ", f" {line} ", name)

    def test_audit_note_refs_resolve(self) -> None:
        defs: set[str] = set()
        for name in OWNED + ["MstgToArm64Atoms.hs"]:
            text = (CODEGEN / name).read_text(encoding="utf-8")
            defs.update(re.findall(r"-- Note \[([^\]]+)\]", text))
        for name in OWNED:
            text = (CODEGEN / name).read_text(encoding="utf-8")
            for title in re.findall(r"See Note \[([^\]]+)\]", text):
                self.assertIn(title, defs, f"{name}: See Note [{title}]")


if __name__ == "__main__":
    unittest.main()
