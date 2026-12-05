# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for lane ``perf-ncg-arm32-b3``.

ARMv7-A 32-bit NCG encoding, register allocation, peephole, DWARF and ELF
relocation single-pass optimisation under ``native-hs/codegen/``: fused
difference-list emission (``encodeProcLabels``, right-associated
``append3`` chains, fused ``genStmts``/``genProc``), strict
``IntMap``/``IntSet``/``Map``/``Set`` indexes (linear-alloc ends table,
float-packer merge sort, ELF section/symbol maps, VFP occupancy bitmask,
``Seq`` move queue) and one fused peephole round.

Emission is byte-identical: every optimisation preserves instruction
order, relocation words, DWARF bytes and diagnostics, pinned by the
agreement legs of the committed Haskell check.

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* Regression: the pre-change tree lacks every ``Note [B3 Arm32 NCG
  Perf]`` anchor while the tree carries them across all 16 owned files;
  the check pins the fused mechanisms (single-pass encode/label fusion,
  fused peephole round, index-based allocation/linking) and fails closed
  on the out-of-contract relocation, pool, parse and allocation lanes.
* Positive (``+``): the committed check builds warning-clean under
  ``-Wall -Werror -Wincomplete-patterns`` and passes ``62/62``; every
  ``b3agree``/``b3scale``/``b3pos`` marker prints; the retained
  ``Arm32NcgCheck`` contract suite still passes ``510/510``.
* Negative (``-``): every ``b3neg`` leg prints ``ok`` (out-of-range and
  misaligned branches, literal-pool violations, pool misalign/overflow,
  bad MOVW destination, truncated/bad-magic objects, unknown/unresolved/
  missing/out-of-range relocations, W64 division, bad DWARF registers);
  the slice adds zero product flags and zero benchmark special-casing,
  and touches no file outside its owned set.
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
    "Arm32BinaryEncode.hs",
    "Arm32CmmAst.hs",
    "Arm32CodeGen.hs",
    "Arm32CodeGen64.hs",
    "Arm32CodeGenAtomic.hs",
    "Arm32CodeGenCall.hs",
    "Arm32CodeGenFloat.hs",
    "Arm32Dwarf.hs",
    "Arm32ElfInterwork.hs",
    "Arm32ElfRelocLoader.hs",
    "Arm32FloatPack.hs",
    "Arm32GraphColorRegAlloc.hs",
    "Arm32LinearRegAlloc.hs",
    "Arm32Peephole.hs",
    "Arm32Ppr.hs",
    "Arm32RelocEncode.hs",
)

CHECK = CODEGEN_DIR / "PerfNcgArm32B3Check.hs"
TRIAD = Path(__file__).resolve()

BUILD_TIMEOUT = 600
RUN_TIMEOUT = 300

# The exact suite count pinned by this slice.
EXPECTED_CHECKS = 62

# Positive (+) legs asserted live by the Haskell check.
POSITIVE_MARKERS = (
    "ok b3agree-peephole-300",
    "ok b3agree-peephole-edges",
    "ok b3agree-peephole-fixpoint",
    "ok b3agree-linearalloc",
    "ok b3agree-linearalloc-empty",
    "ok b3agree-linearalloc-single",
    "ok b3agree-assignargs",
    "ok b3agree-assignargs-soft",
    "ok b3agree-parallelmoves",
    "ok b3agree-packfloats-order",
    "ok b3agree-packfloats-proofhook",
    "ok b3agree-packfloats-det",
    "ok b3agree-encodeproc",
    "ok b3agree-encodelabels",
    "ok b3agree-encodefail",
    "ok b3agree-collectlabels-lenient",
    "ok b3agree-genstmts",
    "ok b3agree-genproc",
    "ok b3agree-graph-det",
    "ok b3agree-graph-lint",
    "ok b3scale-linearalloc",
    "ok b3scale-peephole",
    "ok b3scale-packfloats",
    "ok b3scale-linkobject",
    "ok b3pos-dwarf-numbers",
    "ok b3pos-dwarf-prologue",
    "ok b3pos-ppr-stm",
    "ok b3pos-ppr-ldm",
    "ok b3pos-movw-addend",
    "ok b3pos-movw-patch",
    "ok b3pos-branch-enc",
    "ok b3pos-branch-dec",
    "ok b3pos-branch-range",
    "ok b3pos-siteaddend-call",
    "ok b3pos-interwork-target",
    "ok b3pos-veneer",
    "ok b3pos-litpool",
    "ok b3pos-tailjump",
    "ok b3pos-usesvfp",
    "ok b3pos-link-patches",
    "ok b3pos-link-veneer",
    "ok b3pos-spilladdr",
    "ok b3pos-reloc-names",
    "ok b3pos-atomic",
)

# Negative (-) legs asserted live by the Haskell check.
NEGATIVE_MARKERS = (
    "ok b3neg-branch-range",
    "ok b3neg-branch-misalign",
    "ok b3neg-branch-condbits",
    "ok b3neg-branch-kind",
    "ok b3neg-litpool-range",
    "ok b3neg-litpool-misalign",
    "ok b3neg-pool-misalign",
    "ok b3neg-pool-overflow",
    "ok b3neg-movw-dst",
    "ok b3neg-parse-empty",
    "ok b3neg-parse-magic",
    "ok b3neg-link-unknownrel",
    "ok b3neg-link-unresolv",
    "ok b3neg-link-missingsec",
    "ok b3neg-link-oor",
    "ok b3neg-alloc-spillfree",
    "ok b3neg-divmod-w64",
    "ok b3neg-dwarf-badreg",
)

ALLOWED_TOUCHED = frozenset(
    [f"native-hs/codegen/{name}" for name in OWNED]
    + ["native-hs/codegen/PerfNcgArm32B3Check.hs",
       "tests/bench/test_perf_ncg_arm32_b3_triad.py"]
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


def build_check(ghc: str, main_src: Path, work: Path, tag: str) -> Path:
    obj = work / f"obj-{tag}"
    obj.mkdir(parents=True, exist_ok=True)
    binary = work / f"b3-{tag}-check"
    build = run_capture(
        [ghc, "--make", "-O1", "-Wall", "-Werror", "-Wincomplete-patterns",
         "-threaded", "-rtsopts", "-hide-all-packages",
         "-package", "base", "-package", "bytestring",
         "-package", "containers", "-package", "time",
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
                "Note [B3 Arm32 NCG Perf]" in text
                or "See Note [B3 Arm32 NCG Perf]" in text,
                f"{name} lacks the B3 perf anchor")

    def test_defining_note_exists(self) -> None:
        pooled = "".join(
            (CODEGEN_DIR / name).read_text(encoding="utf-8") for name in OWNED)
        self.assertGreaterEqual(
            pooled.count("Note [B3 Arm32 NCG Perf]"), 8,
            "defining B3 note anchors")

    def test_fused_mechanisms_present(self) -> None:
        per_file = (
            ("Arm32BinaryEncode.hs", ("encodeProcLabels", "difference lists")),
            ("Arm32Peephole.hs", ("peepholeStep", "skipMovIds")),
            ("Arm32LinearRegAlloc.hs", ("ends ::", "Set.notMember")),
            ("Arm32GraphColorRegAlloc.hs", ("annotated", "Set.disjoint")),
            ("Arm32CodeGen.hs", ("append3", "genStmts", "genProc")),
            ("Arm32CodeGenCall.hs", ("setBit", "testBit", "Seq.breakl")),
            ("Arm32FloatPack.hs", ("sortBy", "comparing")),
            ("Arm32ElfRelocLoader.hs", ("IntMap", "secMap", "symMap")),
            ("Arm32Dwarf.hs", ("renderCfi",)),
            ("Arm32CodeGen64.hs", ("load64", "store64")),
            ("Arm32Ppr.hs", ("intercalate",)),
        )
        for name, tokens in per_file:
            text = self._read(CODEGEN_DIR / name)
            for token in tokens:
                self.assertIn(token, text, f"{name} lacks {token}")

    @staticmethod
    def _code(path: Path) -> str:
        """Non-comment source lines (notes may name the old pattern)."""
        lines = []
        for line in path.read_text(encoding="utf-8").splitlines():
            stripped = line.lstrip()
            if stripped.startswith("--"):
                continue
            lines.append(line)
        return "\n".join(lines)

    def test_quadratic_patterns_gone_from_hot_paths(self) -> None:
        lin = self._code(CODEGEN_DIR / "Arm32LinearRegAlloc.hs")
        self.assertNotIn("notElem", lin, "linear scan membership remains")
        self.assertNotIn("endOf", lin, "linear endOf scan remains")
        call = self._code(CODEGEN_DIR / "Arm32CodeGenCall.hs")
        self.assertNotIn("replicate 16 False", call, "[Bool] occupancy remains")
        pack = self._code(CODEGEN_DIR / "Arm32FloatPack.hs")
        self.assertNotIn("sortOn", pack, "insertion sort remains")

    def test_check_suite_shape(self) -> None:
        text = self._read(CHECK)
        self.assertIn("{-# OPTIONS_GHC -Wall -Werror -Wincomplete-patterns #-}",
                      text)
        self.assertIn("module Main (main)", text)
        self.assertIn("b3arm32:", text)
        for marker in NEGATIVE_MARKERS:
            leg = marker[len("ok "):]
            self.assertIn(leg, text, f"check never names negative leg: {leg}")

    def test_only_owned_files_touched(self) -> None:
        proc = run_capture(["git", "status", "--porcelain"], 60,
                           cwd=str(ROOT))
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
            self.assertIn("perf(ncg-arm32-b3)", msg.stdout.decode(),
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
        for name in touched:
            self.assertFalse(name.startswith("AArch64"),
                             f"forbidden lane touched: {name}")
            self.assertNotIn("stash", name)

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
    """Positive (+): the check builds warning-clean and passes ``62/62``."""

    def test_build_and_run_b3_check(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="perf-ncg-arm32-b3-") as work:
            work_path = Path(work)
            binary = build_check(ghc, CHECK, work_path, "b3")
            proc = run_capture(
                [str(binary), "+RTS", "-M1g", "-RTS"], RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"suite failed:\n{proc.stderr.decode()[-4000:]}")
            match = re.search(r"b3arm32: (\d+)/(\d+) checks passed", out)
            self.assertIsNotNone(match, msg=f"no summary line in:\n{out}")
            assert match is not None
            passed, total = int(match.group(1)), int(match.group(2))
            self.assertEqual(passed, total)
            self.assertEqual(total, EXPECTED_CHECKS)
            for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
                self.assertIn(marker, out, f"missing live marker: {marker}")

    def test_retained_arm32_suite_still_green(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="arm32-ncg-retained-") as work:
            work_path = Path(work)
            binary = build_check(
                ghc, CODEGEN_DIR / "Arm32NcgCheck.hs", work_path, "retained")
            proc = run_capture(
                [str(binary), "+RTS", "-M384m", "-RTS"], RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"retained suite failed:\n"
                                 f"{proc.stderr.decode()[-4000:]}")
            self.assertIn("510/510 checks passed", out)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal contracts stay fail-closed by construction."""

    def test_historical_diagnostics_pinned(self) -> None:
        reloc = (CODEGEN_DIR / "Arm32RelocEncode.hs").read_text(encoding="utf-8")
        self.assertIn("branch out of range (linker veneer required)", reloc)
        self.assertIn("literal pool out of range", reloc)
        loader = (CODEGEN_DIR / "Arm32ElfRelocLoader.hs").read_text(encoding="utf-8")
        self.assertIn("unsupported relocation: ", loader)
        self.assertIn("unresolved symbol: ", loader)
        self.assertIn("relocation against missing section ", loader)
        self.assertIn("relocation offset past end of section", loader)

    def test_no_silent_shadowing_by_construction(self) -> None:
        encode = (CODEGEN_DIR / "Arm32BinaryEncode.hs").read_text(encoding="utf-8")
        self.assertIn("Maybe ([(Int, EncWord)], [(String, Int)])", encode)
        peep = (CODEGEN_DIR / "Arm32Peephole.hs").read_text(encoding="utf-8")
        self.assertIn("at most 5 rounds", peep)
        call = (CODEGEN_DIR / "Arm32CodeGenCall.hs").read_text(encoding="utf-8")
        self.assertIn("without clobbering", call)


if __name__ == "__main__":
    unittest.main(verbosity=2)
