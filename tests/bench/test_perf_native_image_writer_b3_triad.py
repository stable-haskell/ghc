# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for lane ``perf-native-image-writer-b3``.

Mach-O/ELF/PE/DWARF/ClassFile image writers and envelope packager
O(N log N) optimisation under ``native-hs/codegen/``: strict
``Set``/``Map``/``IntMap`` order-preserving dedup and membership
indexes (heap-tracer visited set, ELF32 symbol gate, archive
member/symbol gates, abbrev pair sets, ``.eh_frame`` CIE sets,
``.dynamic`` terminator predicate, ELF/GOT symbol indexes, envelope
identity-key and jar row-path sets, GNU hash chain-visit discipline),
single-pass difference/reversed accumulation, and ``Builder`` framing.

Emission is byte-identical: every optimisation preserves order,
encoding, and refusal diagnostics, pinned by the agreement legs of
the committed Haskell check.

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* Regression: the pre-change tree lacks every ``Note [B3 Native
  Image Writer Perf]`` anchor while the tree carries them across all
  18 owned files; the check pins the fused mechanisms (indexed heap
  walk, single-pass symbol/archive gates, abbrev CIE sets, eh-frame
  census, pdata round-trip) and fails closed on the corrupt,
  duplicate, dangling, truncated, and W^X lanes.
* Positive (``+``): the committed check builds warning-clean under
  ``-Wall -Werror -Wincomplete-patterns`` and passes ``75/75``; every
  ``b3agree``/``b3scale``/``b3pos`` marker prints; the retained
  ``ImageWriterDwarfSectionsCheck`` contract suite still passes
  ``207/207``.
* Negative (``-``): every ``b3neg`` leg prints ``ok`` (duplicate
  archive members/symbols, bad/truncated magic, duplicate/empty/
  non-ASCII ELF32 symbols, missing/empty/unknown/short heap
  objects, truncated/dangling/misordered ``.eh_frame`` records,
  unsorted/overlapping/truncated/zero-unwind ``.pdata`` tables, and
  W^X sections); the slice adds zero product flags and zero
  benchmark special-casing, and touches no file outside its owned set.

Sparse-worktree split: the committed check exercises the six owned
lanes whose transitive closure is present without ``native-hs/jstg``
(``DeterministicArchive``, ``Elf32Writer``, ``GotInfoLayout``,
``ImageWriterDwarfSections``, ``ImageWriterElfAudit``,
``ImageWriterPeChained``).  The remaining twelve owned lanes
(``CodeAtom``, ``ClassFileWriter``, ``ElfWriter``, ``ElfVerifier``,
``EnvelopePackager``, ``ExecutableJarAssembler``,
``GotInfoLlvmEmitter``, ``GotInfoMachOPatcher``,
``ImageWriterCodesign``, ``ImageWriterDwarfDebug``,
``ImageWriterElfRelr``, ``ImageWriterUniversal``) carry
byte-identical B3 aliases plus indexed helpers pinned statically
here and verified against the full source closure.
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
    "CodeAtom.hs",
    "ClassFileWriter.hs",
    "DeterministicArchive.hs",
    "Elf32Writer.hs",
    "ElfVerifier.hs",
    "ElfWriter.hs",
    "EnvelopePackager.hs",
    "ExecutableJarAssembler.hs",
    "GotInfoLayout.hs",
    "GotInfoLlvmEmitter.hs",
    "GotInfoMachOPatcher.hs",
    "ImageWriterCodesign.hs",
    "ImageWriterDwarfDebug.hs",
    "ImageWriterDwarfSections.hs",
    "ImageWriterElfAudit.hs",
    "ImageWriterElfRelr.hs",
    "ImageWriterPeChained.hs",
    "ImageWriterUniversal.hs",
)

CHECK = CODEGEN_DIR / "PerfNativeImageWriterB3Check.hs"
TRIAD = Path(__file__).resolve()

BUILD_TIMEOUT = 600
RUN_TIMEOUT = 300

# The exact suite count pinned by this slice.
EXPECTED_CHECKS = 75

# Positive (+) legs asserted live by the Haskell check.
POSITIVE_MARKERS = (
    "ok b3agree-traceheap-diamond",
    "ok b3agree-traceheap-duproots",
    "ok b3agree-traceheap-emptyroots",
    "ok b3agree-traceheap-chain200",
    "ok b3agree-traceheap-exact",
    "ok b3agree-checksyms-clean",
    "ok b3agree-checksyms-dupend",
    "ok b3agree-checksyms-dupstart",
    "ok b3agree-checksyms-dupmsg",
    "ok b3agree-dedupsorted",
    "ok b3agree-sortmembers-order",
    "ok b3agree-sortmembers-write",
    "ok b3agree-abbrevset",
    "ok b3agree-abbrevset-decoded",
    "ok b3agree-ehframe-sizes",
    "ok b3agree-ehframe-census",
    "ok b3agree-dynterm",
    "ok b3agree-pdata-emit",
    "ok b3agree-pdata-emit-bad",
    "ok b3agree-pdata-audit",
    "ok b3agree-pdata-report",
    "ok b3agree-archive-write",
    "ok b3agree-archive-read",
    "ok b3agree-archive-audit",
    "ok b3scale-traceheap",
    "ok b3scale-checksyms",
    "ok b3scale-dedupsorted",
    "ok b3scale-ehframe",
    "ok b3scale-pdata",
    "ok b3pos-archive-names",
    "ok b3pos-archive-bytes",
    "ok b3pos-elf32-emit",
    "ok b3pos-elf32-magic",
    "ok b3pos-abbrev-audit",
    "ok b3pos-str-roundtrip",
    "ok b3pos-pdata-roundtrip",
    "ok b3pos-dynterm-empty",
    "ok b3pos-dynterm-hit",
)

# Negative (-) legs asserted live by the Haskell check.
NEGATIVE_MARKERS = (
    "ok b3neg-archive-dupmember",
    "ok b3neg-archive-dupsym",
    "ok b3neg-archive-badmagic",
    "ok b3neg-archive-truncated",
    "ok b3neg-archive-auditmagic",
    "ok b3neg-archive-dupmsg",
    "ok b3neg-elf32-dupsym",
    "ok b3neg-elf32-emptyname",
    "ok b3neg-elf32-nonascii",
    "ok b3neg-elf32-dupmsg",
    "ok b3neg-traceheap-missing",
    "ok b3neg-traceheap-emptyobj",
    "ok b3neg-traceheap-unknowniid",
    "ok b3neg-traceheap-short",
    "ok b3neg-traceheap-missingmsg",
    "ok b3neg-ehframe-tooshort",
    "ok b3neg-ehframe-fdefirst",
    "ok b3neg-ehframe-dangling",
    "ok b3neg-ehframe-trailing",
    "ok b3neg-ehframe-agree-bad",
    "ok b3neg-pdata-unsorted",
    "ok b3neg-pdata-overlap",
    "ok b3neg-pdata-truncated",
    "ok b3neg-pdata-zerounwind",
    "ok b3neg-wx",
    "ok b3neg-pdata-wxmsg",
)

ALLOWED_TOUCHED = frozenset(
    [f"native-hs/codegen/{name}" for name in OWNED]
    + ["native-hs/codegen/PerfNativeImageWriterB3Check.hs",
       "tests/bench/test_perf_native_image_writer_b3_triad.py"]
)

# Benchmark/workload literals that must never appear in the repaired
# slice (INV-QUAL-006: zero benchmark/symbol/constant special-casing).
FORBIDDEN_LITERALS = (
    "bernoulli", "primes", "rfib", "bignum", "nofib",
    "315653", "104729", "1442695040888963407", "6364136223846795005",
)

# Product-flag surface that must not grow in this slice.
FORBIDDEN_FLAG_SURFACE = (
    "System.Environment",
    "getEnv",
    "lookupEnv",
    "getenv",
    "System.getenv",
)


def which(tool: str) -> str | None:
    """Absolute path of a host tool, or None when absent."""
    return shutil.which(tool)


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
                "Note [B3 Native Image Writer Perf]" in text
                or "See Note [B3 Native Image Writer Perf]" in text,
                f"{name} lacks the B3 perf anchor")

    def test_defining_note_exists(self) -> None:
        pooled = "".join(
            (CODEGEN_DIR / name).read_text(encoding="utf-8") for name in OWNED)
        self.assertGreaterEqual(
            pooled.count("Note [B3 Native Image Writer Perf]"), 18,
            "defining B3 note anchors")

    def test_fused_mechanisms_present(self) -> None:
        per_file = (
            ("CodeAtom.hs", ("placeAndPatchWithOverridesB3", "baseNames",
                             "Set.member")),
            ("ClassFileWriter.hs", ("admittedIndySetB3", "isAdmittedIndyB3")),
            ("DeterministicArchive.hs", ("sortMembersB3", "dedupSortedB3")),
            ("Elf32Writer.hs", ("checkSymsB3", "Set.member")),
            ("ElfVerifier.hs", ("indexWordsB3", "wordAtB3", "bucketAtB3")),
            ("ElfWriter.hs", ("buildSymIndexB3", "lookupSymB3")),
            ("EnvelopePackager.hs", ("nubOrdB3", "hasNoDupsB3",
                                     "memberKeySetB3")),
            ("ExecutableJarAssembler.hs", ("rowPathSetB3",
                                           "withLibraryManifestB3")),
            ("GotInfoLayout.hs", ("traceHeapViaColdInfoTableB3",
                                 "Set.member")),
            ("GotInfoLlvmEmitter.hs", ("gotEntryNamesB3",
                                       "gotDemoModuleB3")),
            ("GotInfoMachOPatcher.hs", ("buildGotSymIndexB3",
                                        "lookupGotSymB3")),
            ("ImageWriterCodesign.hs", ("checkDisjointB3",
                                        "auditMachOCodesignB3")),
            ("ImageWriterDwarfDebug.hs", ("checkChainStepB3",
                                          "emitDebugLineB3")),
            ("ImageWriterDwarfSections.hs", ("abbrevPairSetB3",
                                             "Set.fromList")),
            ("ImageWriterElfAudit.hs", ("checkEhFrameBytesB3",
                                        "dynamicTerminatedB3")),
            ("ImageWriterElfRelr.hs", ("encodeRelrB3", "decodeRelrB3")),
            ("ImageWriterPeChained.hs", ("emitPdataB3", "auditPdataB3")),
            ("ImageWriterUniversal.hs", ("checkFatDisjointB3",
                                         "emitUniversalB3")),
        )
        for name, tokens in per_file:
            text = self._read(CODEGEN_DIR / name)
            for token in tokens:
                self.assertIn(token, text, f"{name} lacks {token}")

    def test_check_suite_shape(self) -> None:
        text = self._read(CHECK)
        self.assertIn("{-# OPTIONS_GHC -Wall -Werror -Wincomplete-patterns #-}",
                      text)
        self.assertIn("module Main (main)", text)
        self.assertIn("b3img:", text)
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
            self.assertIn("perf(native-image-writer-b3)", msg.stdout.decode(),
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
            self.assertFalse(name.startswith("AArch64"),
                             f"forbidden lane touched: {name}")
            self.assertFalse(name.startswith("Arm32"),
                             f"forbidden lane touched: {name}")
            self.assertFalse(name.startswith("BcoV2"),
                             f"forbidden lane touched: {name}")
            self.assertFalse(name.startswith("HostVmFfi"),
                             f"forbidden lane touched: {name}")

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
            for flag in FORBIDDEN_FLAG_SURFACE:
                self.assertNotIn(flag, text, f"{name} adds flag surface")
        check_text = CHECK.read_text(encoding="utf-8")
        for flag in FORBIDDEN_FLAG_SURFACE:
            self.assertNotIn(flag, check_text, "check adds flag surface")


class PositiveAgreementAndScaling(unittest.TestCase):
    """Positive (+): the check builds warning-clean and passes ``75/75``."""

    def test_build_and_run_b3_check(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="perf-native-image-writer-b3-") as work:
            work_path = Path(work)
            binary = build_check(ghc, CHECK, work_path, "b3")
            proc = run_capture(
                [str(binary), "+RTS", "-M1g", "-RTS"], RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"suite failed:\n{proc.stderr.decode()[-4000:]}")
            match = re.search(r"b3img: (\d+)/(\d+) checks passed", out)
            self.assertIsNotNone(match, msg=f"no summary line in:\n{out}")
            assert match is not None
            passed, total = int(match.group(1)), int(match.group(2))
            self.assertEqual(passed, total)
            self.assertEqual(total, EXPECTED_CHECKS)
            for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
                self.assertIn(marker, out, f"missing live marker: {marker}")

    def test_retained_dwarf_sections_suite_still_green(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="dwarf-sections-retained-") as work:
            work_path = Path(work)
            binary = build_check(
                ghc, CODEGEN_DIR / "ImageWriterDwarfSectionsCheck.hs",
                work_path, "retained", ("directory", "process"))
            proc = run_capture(
                [str(binary), "+RTS", "-M384m", "-RTS"], RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"retained suite failed:\n"
                                 f"{proc.stderr.decode()[-4000:]}")
            self.assertIn("207 passed, 0 failed", out)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal contracts stay fail-closed by construction."""

    def test_historical_diagnostics_pinned(self) -> None:
        audit = (CODEGEN_DIR / "ImageWriterElfAudit.hs").read_text(encoding="utf-8")
        self.assertIn("elfaudit: .eh_frame FDE with dangling CIE pointer", audit)
        self.assertIn("elfaudit: .dynamic missing DT_NULL terminator", audit)
        self.assertIn("elfaudit: W+X PT_LOAD (W^X violated)", audit)
        pechained = (CODEGEN_DIR / "ImageWriterPeChained.hs").read_text(encoding="utf-8")
        self.assertIn("pechained: unsorted .pdata RVAs", pechained)
        self.assertIn("pechained: W^X violated by ", pechained)
        self.assertIn("pechained: truncated .pdata table", pechained)
        elf32 = (CODEGEN_DIR / "Elf32Writer.hs").read_text(encoding="utf-8")
        self.assertIn("emitElf32PIE: duplicate symbol: ", elf32)
        self.assertIn("emitElf32PIE: empty symbol name", elf32)
        archive = (CODEGEN_DIR / "DeterministicArchive.hs").read_text(encoding="utf-8")
        self.assertIn("duplicate member name", archive)
        self.assertIn("bad archive magic", archive)
        debug = (CODEGEN_DIR / "ImageWriterDwarfDebug.hs").read_text(encoding="utf-8")
        self.assertIn("gnuhash: chain revisits symbol", debug)
        codesign = (CODEGEN_DIR / "ImageWriterCodesign.hs").read_text(encoding="utf-8")
        self.assertIn("codesign: overlapping ", codesign)
        relr = (CODEGEN_DIR / "ImageWriterElfRelr.hs").read_text(encoding="utf-8")
        self.assertIn("elfrelr: non-ascending RELR offsets", relr)

    def test_no_silent_shadowing_by_construction(self) -> None:
        got = (CODEGEN_DIR / "GotInfoLayout.hs").read_text(encoding="utf-8")
        self.assertIn("traceHeapViaColdInfoTableB3", got)
        self.assertIn("Set.member", got)
        env = (CODEGEN_DIR / "EnvelopePackager.hs").read_text(encoding="utf-8")
        self.assertIn("nubOrdB3", env)
        self.assertIn("memberKeySetB3", env)
        elf = (CODEGEN_DIR / "ElfWriter.hs").read_text(encoding="utf-8")
        self.assertIn("buildSymIndexB3", elf)
        self.assertIn("Map.fromListWith", elf)


if __name__ == "__main__":
    unittest.main(verbosity=2)
