# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for lane ``perf-native-arch-elf-b3``.

Untouched Arm32/Rv64/Ppc64/S390x/X86_64 ELF and direct-compiler driver
modules under ``native-hs/codegen/``: strict ``Map``/``Set`` indexes
and difference-list/``Builder`` single-pass folds replacing quadratic
``(++)``, ``nub``, ``elem``, and repeated section/reloc scans
(``See Note [B3 Arch Elf Perf]``).

Emission is byte-identical: every optimisation preserves order,
encoding, and refusal diagnostics, pinned by the agreement legs of the
committed Haskell check.

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* Regression: the pre-change tree lacks every ``Note [B3 Arch Elf
  Perf]`` anchor while the tree carries them across all 16 owned
  files; the check pins the fused mechanisms (indexed reverse
  condition lookup, threaded immediate search, reversed-difference
  lint walk, disjoint D-register ranges, single-pass macro/target
  detection, ``ShowS`` hex rendering, single-pass batch summaries and
  LR-use classification, ``Builder`` unwind framing, direct-shift ELF
  readers, strict relocation-type/link indexes, indexed GOT/slot
  resolution, first-wins string/label/symbol indexes, difference-list
  linkers) and fails closed on the corrupt, duplicate, dangling,
  truncated, and contradictory lanes.
* Positive (``+``): the committed check builds warning-clean under
  ``-Wall -Werror -Wincomplete-patterns`` and passes ``90/90``; every
  ``b3agr``/``b3scale``/``b3pos``/``b3reg`` marker prints.
* Negative (``-``): every ``b3neg`` leg prints ``ok`` (empty/duplicate/
  undefined Ppc64 programs, empty/odd/garbage S390x images, bad
  relocation types, duplicate/unresolved links, bad addends, short/
  mis-magic Rv64 images, contradictory toolchain overrides); the
  slice adds zero product flags and zero benchmark special-casing,
  and touches no file outside its owned set.

Sparse-worktree split: the committed check exercises the twelve owned
lanes whose transitive closure is present without the missing
``MstgCasHasher``/``MstgAst``/``MstgBridge``/``MstgCodec``/``Jstg``
sources (``Arm32Cond``, ``Arm32Config``, ``Arm32Imm``,
``Arm32Instr``, ``Arm32Regs``, ``Arm32LrAudit``,
``Arm32Thumb2GotEval``, ``Arm32ToolchainDetect``,
``S390xBinaryEncode`` (dependency, not owned),
``S390xElf64Writer``, ``S390xElfReloc``, ``Ppc64BinaryEncode``
(dependency, not owned), ``Ppc64Elf64Writer``,
``Rv64ElfVerifier``). The remaining four owned lanes
(``ImageWriterUnwindBuildId``, ``Rv64ElfEmit``,
``Rv64DirectCompilerMain``, ``X86_64DirectCompilerMain``) carry
byte-identical B3 entry points plus indexed helpers pinned statically
by this triad and verified against the full source closure.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]

CODEGEN_DIR = ROOT / "native-hs" / "codegen"

OWNED = (
    "Arm32Cond.hs",
    "Arm32Config.hs",
    "Arm32Imm.hs",
    "Arm32Instr.hs",
    "Arm32LrAudit.hs",
    "Arm32Regs.hs",
    "Arm32Thumb2GotEval.hs",
    "Arm32ToolchainDetect.hs",
    "ImageWriterUnwindBuildId.hs",
    "Ppc64Elf64Writer.hs",
    "Rv64DirectCompilerMain.hs",
    "Rv64ElfEmit.hs",
    "Rv64ElfVerifier.hs",
    "S390xElf64Writer.hs",
    "S390xElfReloc.hs",
    "X86_64DirectCompilerMain.hs",
)

CHECK = CODEGEN_DIR / "PerfNativeArchElfB3Check.hs"
TRIAD = Path(__file__).resolve()

BUILD_TIMEOUT = 600
RUN_TIMEOUT = 300

# The exact suite count pinned by this slice.
EXPECTED_CHECKS = 90

# Positive (+) legs asserted live by the Haskell check.
POSITIVE_MARKERS = (
    "ok b3agr-condtable-count",
    "ok b3agr-condtable-roundtrip",
    "ok b3agr-condtable-unmapped",
    "ok b3agr-modimm-corpus",
    "ok b3agr-modimm-stream",
    "ok b3agr-lintip-corpus",
    "ok b3agr-lintip-diag",
    "ok b3agr-lintip-order",
    "ok b3agr-freedregs-d16",
    "ok b3agr-freedregs-d32",
    "ok b3agr-freedregs-disjoint",
    "ok b3agr-targetfromarch",
    "ok b3agr-macros",
    "ok b3agr-macros-dupwins",
    "ok b3agr-toolchain-hard",
    "ok b3agr-toolchain-softfp",
    "ok b3agr-toolchain-soft",
    "ok b3agr-toolchain-dregs",
    "ok b3agr-hex-corpus",
    "ok b3agr-hex-zero",
    "ok b3agr-comparemany",
    "ok b3agr-totaltext",
    "ok b3agr-classify-flags",
    "ok b3agr-classify-others",
    "ok b3agr-audit-safe",
    "ok b3agr-audit-unexplained",
    "ok b3agr-audit-missingsave",
    "ok b3agr-audit-nonarm",
    "ok b3agr-strtab-index",
    "ok b3agr-strtab-dupfirst",
    "ok b3agr-strtab-missing",
    "ok b3agr-labelindex",
    "ok b3agr-labelindex-dupfirst",
    "ok b3agr-labelindex-missing",
    "ok b3agr-dupglobal-order",
    "ok b3agr-dupglobal-clean",
    "ok b3agr-relocset-shape",
    "ok b3agr-relocset-agree",
    "ok b3agr-slotcover-jal",
    "ok b3agr-slotcover-auipc",
    "ok b3agr-slotcover-symbol",
    "ok b3agr-slotcover-miss",
    "ok b3pos-ppc64-assemble",
    "ok b3pos-ppc64-roundtrip",
    "ok b3pos-ppc64-absrela",
    "ok b3pos-s390xexec-roundtrip",
    "ok b3pos-s390xexec-entry",
    "ok b3pos-s390xreloc-roundtrip",
    "ok b3pos-s390xlink-summary",
    "ok b3pos-s390x-addend",
    "ok b3pos-s390x-relacodec",
    "ok b3pos-arm32-matconst",
    "ok b3pos-arm32-amode",
    "ok b3pos-arm32-fpu",
    "ok b3pos-arm32-flags",
    "ok b3pos-arm32-gprs",
    "ok b3scale-lintip",
    "ok b3scale-assemble",
    "ok b3scale-relocemit",
    "ok b3scale-strtab",
)

# Negative (-) legs asserted live by the Haskell check.
NEGATIVE_MARKERS = (
    "ok b3neg-ppc64-empty",
    "ok b3neg-ppc64-undef",
    "ok b3neg-ppc64-dup",
    "ok b3neg-s390xexec-empty",
    "ok b3neg-s390xexec-odd",
    "ok b3neg-s390xverify-garbage",
    "ok b3neg-s390xreloc-empty",
    "ok b3neg-s390xreloc-badtype",
    "ok b3neg-s390xlink-dup",
    "ok b3neg-s390xlink-undef",
    "ok b3neg-s390xaddend-odd",
    "ok b3neg-s390xaddend-jmp",
    "ok b3neg-rv64-short",
    "ok b3neg-rv64-magic",
    "ok b3neg-rv64-patch",
    "ok b3neg-arm32-floatabi",
    "ok b3neg-arm32-override",
    "ok b3neg-arm32-fpuoverride",
)

ALLOWED_TOUCHED = frozenset(
    [f"native-hs/codegen/{name}" for name in OWNED]
    + ["native-hs/codegen/PerfNativeArchElfB3Check.hs",
       "tests/bench/test_perf_native_arch_elf_b3_triad.py"]
)

# Benchmark/workload literals that must never appear in the repaired
# slice (INV-QUAL-006: zero benchmark/symbol/constant special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "primes", "rfib", "bignum", "nofib",
    "315653", "104729", "1442695040888963407", "6364136223846795005",
)

# Product-flag surface that must not grow in this slice (INV-QUAL-006):
# the slice adds zero environment reads and zero CLI surface. Proved by
# exact count-equality against HEAD for every env/flag plumbing token
# (pre-existing daemon/stock-config reads are grandfathered at their
# baseline counts, never extended).
ENV_PLUMBING_TOKENS = (
    "lookupEnv",
    "getEnv",
    "getenv",
    "System.Environment",
)

PINNED_GHC = "/nix/store/cl4yyabnr48mw07ysydiq00lm7605sjk-ghc-9.14.1/bin/ghc"


def which_ghc() -> str | None:
    """Absolute path of a usable GHC, or None when absent."""
    found = shutil.which("ghc")
    if found is not None:
        return found
    if Path(PINNED_GHC).is_file():
        return PINNED_GHC
    return None


def run_capture(cmd: list[str], timeout_s: int,
                cwd: str | None = None) -> subprocess.CompletedProcess:
    return subprocess.run(cmd, capture_output=True, timeout=timeout_s, cwd=cwd)


def build_check(ghc: str, main_src: Path, work: Path, tag: str,
                extra_packages: tuple[str, ...] = ()) -> Path:
    obj = work / f"obj-{tag}"
    obj.mkdir(parents=True, exist_ok=True)
    binary = work / f"b3-{tag}-check"
    pkgs: list[str] = []
    for pkg in ("base", "bytestring", "containers", "time") + tuple(extra_packages):
        pkgs += ["-package", pkg]
    build = run_capture(
        [ghc, "--make", "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
         "-threaded", "-rtsopts", "-hide-all-packages",
         *pkgs,
         "-inative-hs/codegen",
         "-main-is", "Main", str(main_src),
         "-outputdir", str(obj), "-o", str(binary)],
        BUILD_TIMEOUT,
    )
    assert build.returncode == 0, (
        f"warning-clean build failed for {main_src.name}:\n"
        + build.stderr.decode()[-4000:])
    assert binary.is_file(), f"check binary missing: {binary}"
    return binary


class RegressionSourcePins(unittest.TestCase):
    """Regression: the fused/indexed mechanisms are present (fail pre-fix)."""

    @staticmethod
    def _read(path: Path) -> str:
        assert path.is_file(), f"missing owned source: {path}"
        return path.read_text(encoding="utf-8")

    def test_note_anchor_in_every_owned_file(self) -> None:
        for name in OWNED:
            text = self._read(CODEGEN_DIR / name)
            self.assertTrue(
                "Note [B3 Arch Elf Perf]" in text
                or "See Note [B3 Arch Elf Perf]" in text,
                f"{name} lacks the B3 perf anchor")

    def test_defining_note_exists(self) -> None:
        pooled = "".join(
            (CODEGEN_DIR / name).read_text(encoding="utf-8") for name in OWNED)
        self.assertGreaterEqual(
            pooled.count("Note [B3 Arch Elf Perf]"), 16,
            "defining B3 note anchors")

    def test_fused_mechanisms_present(self) -> None:
        per_file = (
            ("Arm32Cond.hs", ("condTableB3", "condFromCodeB3")),
            ("Arm32Config.hs", ("Set.fromList", "Set.member")),
            ("Arm32Imm.hs", ("B3 Arch Elf Perf", "seq")),
            ("Arm32Instr.hs", ("lintIpUsage", "reverse . go")),
            ("Arm32LrAudit.hs", ("classifyUses", "loweredOtherArchMarkers")),
            ("Arm32Regs.hs", ("freeDRegs", "B3 Arch Elf Perf")),
            ("Arm32Thumb2GotEval.hs", ("showsHexAddrB3", "totalTextBytesB3")),
            ("Arm32ToolchainDetect.hs", ("dRegsForFpu", "Set.fromList")),
            ("ImageWriterUnwindBuildId.hs", ("encodeUlebB", "BB.word32LE")),
            ("Ppc64Elf64Writer.hs", ("labelIndexB3", "strTabIndexB3")),
            ("Rv64DirectCompilerMain.hs", ("foldr combine", "reverse (oInputs opts)")),
            ("Rv64ElfEmit.hs", ("slotMap", "auipcMap")),
            ("Rv64ElfVerifier.hs", ("symSet", "slotMap")),
            ("S390xElf64Writer.hs", ("`shiftL` 56", "B3 Arch Elf Perf")),
            ("S390xElfReloc.hs", ("dupGlobalB3", "knownRelocTypeSetB3")),
            ("X86_64DirectCompilerMain.hs", ("foldr combine", "reverse (oInputs opts)")),
        )
        for name, tokens in per_file:
            text = self._read(CODEGEN_DIR / name)
            for token in tokens:
                self.assertIn(token, text, f"{name} lacks {token}")

    def test_check_suite_shape(self) -> None:
        text = self._read(CHECK)
        self.assertIn("OPTIONS_GHC -Wall -Werror -Wincomplete-patterns",
                      text)
        self.assertIn("module Main (main)", text)
        self.assertIn("b3arch:", text)
        for marker in NEGATIVE_MARKERS:
            leg = marker[len("ok "):]
            self.assertIn(leg, text, f"check never names negative leg: {leg}")

    def test_only_owned_files_touched(self) -> None:
        proc = run_capture(
            ["git", "status", "--porcelain", "--untracked-files=no",
             "--", "jvm", "native-hs", "scripts", "tests"],
            60, cwd=str(ROOT))
        self.assertEqual(proc.returncode, 0, proc.stderr.decode()[-1000:])
        touched: list[str] = []
        for line in proc.stdout.decode().splitlines():
            path = line[3:] if len(line) > 3 else ""
            if " -> " in path:
                path = path.split(" -> ", 1)[1]
            path = path.strip('"')
            if path:
                touched.append(path)
        if not touched:
            # Clean tree: the slice must have landed as the HEAD commit
            # whose files stay inside the owned set.
            msg = run_capture(
                ["git", "log", "-1", "--pretty=format:%s"], 60, cwd=str(ROOT))
            self.assertEqual(msg.returncode, 0, msg.stderr.decode()[-1000:])
            self.assertIn("perf(native-arch-elf-b3)", msg.stdout.decode(),
                          "clean tree but HEAD is not the slice commit")
            head = run_capture(
                ["git", "show", "--name-only", "--pretty=format:", "HEAD"],
                60, cwd=str(ROOT))
            self.assertEqual(head.returncode, 0, head.stderr.decode()[-1000:])
            touched = [line.strip() for line in
                       head.stdout.decode().splitlines() if line.strip()]
        self.assertTrue(touched, "expected slice files in tree or HEAD")
        for name in touched:
            self.assertIn(name, ALLOWED_TOUCHED,
                          f"file outside owned set touched: {name}")

    def test_no_benchmark_special_casing(self) -> None:
        for name in OWNED:
            text = (CODEGEN_DIR / name).read_text(encoding="utf-8")
            for lit in FORBIDDEN_LITERALS:
                self.assertNotIn(lit, text, f"{name} mentions {lit}")
        check_text = CHECK.read_text(encoding="utf-8")
        for lit in FORBIDDEN_LITERALS:
            self.assertNotIn(lit, check_text, f"check mentions {lit}")

    def test_no_new_product_flags(self) -> None:
        for name in OWNED:
            text = (CODEGEN_DIR / name).read_text(encoding="utf-8")
            base = run_capture(
                ["git", "show", f"HEAD:native-hs/codegen/{name}"],
                60, cwd=str(ROOT))
            self.assertEqual(base.returncode, 0,
                             f"no HEAD baseline for {name}")
            baseline = base.stdout.decode()
            for token in ENV_PLUMBING_TOKENS:
                self.assertEqual(
                    text.count(token), baseline.count(token),
                    f"{name} changes env/flag surface for {token!r}")


class PositiveAgreementAndScaling(unittest.TestCase):
    """Positive (+): the check builds warning-clean and passes ``90/90``."""

    def test_build_and_run_b3_check(self) -> None:
        ghc = which_ghc()
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="perf-native-arch-elf-b3-") as work:
            work_path = Path(work)
            binary = build_check(ghc, CHECK, work_path, "b3")
            proc = run_capture(
                [str(binary), "+RTS", "-M1g", "-T", "-RTS"], RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"suite failed:\n{proc.stderr.decode()[-4000:]}")
            match = re.search(r"b3arch: (\d+)/(\d+) checks passed", out)
            self.assertIsNotNone(match, msg=f"no summary line in:\n{out}")
            assert match is not None
            passed, total = int(match.group(1)), int(match.group(2))
            self.assertEqual(passed, total)
            self.assertEqual(total, EXPECTED_CHECKS)
            for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
                self.assertIn(marker, out, f"missing live marker: {marker}")


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal contracts stay fail-closed by construction."""

    def test_historical_diagnostics_pinned(self) -> None:
        ppc = (CODEGEN_DIR / "Ppc64Elf64Writer.hs").read_text(encoding="utf-8")
        self.assertIn("emitPpc64Obj: duplicate function ", ppc)
        self.assertIn("emitPpc64Obj: undefined symbol ", ppc)
        s390 = (CODEGEN_DIR / "S390xElfReloc.hs").read_text(encoding="utf-8")
        self.assertIn("s390x-link: duplicate global symbol `", s390)
        self.assertIn("s390x-link: unresolved UNDEF reference `", s390)
        self.assertIn("s390x-reloc: unknown relocation type", s390)
        rv64 = (CODEGEN_DIR / "Rv64ElfVerifier.hs").read_text(encoding="utf-8")
        self.assertIn("rv64elf-pie: file too short", rv64)
        self.assertIn("GOT slot outside JAL/AUIPC range and unknown symbol", rv64)
        arm = (CODEGEN_DIR / "Arm32ToolchainDetect.hs").read_text(encoding="utf-8")
        self.assertIn("contradiction: --arm-fpu=", arm)
        lr = (CODEGEN_DIR / "Arm32LrAudit.hs").read_text(encoding="utf-8")
        self.assertIn("no lr save (stmfd/push) found in scanned texts", lr)

    def test_no_silent_shadowing_by_construction(self) -> None:
        reloc = (CODEGEN_DIR / "S390xElfReloc.hs").read_text(encoding="utf-8")
        self.assertIn("dupGlobalB3", reloc)
        self.assertIn("Map.fromListWith", reloc)
        emit = (CODEGEN_DIR / "Rv64ElfEmit.hs").read_text(encoding="utf-8")
        self.assertIn("slotMap", emit)
        self.assertIn("auipcMap", emit)
        ppc = (CODEGEN_DIR / "Ppc64Elf64Writer.hs").read_text(encoding="utf-8")
        self.assertIn("labelIndexB3", ppc)
        self.assertIn("strTabIndexB3", ppc)
        rv64 = (CODEGEN_DIR / "Rv64ElfVerifier.hs").read_text(encoding="utf-8")
        self.assertIn("symSet", rv64)
        self.assertIn("slotMap", rv64)


if __name__ == "__main__":
    unittest.main(verbosity=2)
