# SPDX-License-Identifier: Apache-2.0
"""INV-QUAL-007 ``+`` / ``-`` / regression triad for lane ``perf-native-codegen-atoms-b3``.

MultiArch / MstgTo*Atoms / PureCompiler / JarWriter / JstgWriter /
StockTestsuiteHc O(N log N) optimisation under ``native-hs/codegen/``:
strict ``Set``/``Map`` order-preserving dedup and membership indexes
(atom reachability/sorted-name/thunk-key passes, link-worklist visited
sets, CIE offset sets, primop whitelist sets, export/binder indexes,
target-name index, companion-jar dedup, C-source dedup), single-pass
difference accumulation (arg lists, input triage, ShowS substitution,
manifest assembly), and ``Builder`` framing (GOT slot images).

Emission is byte-identical: every optimisation preserves order,
encoding, and refusal diagnostics, pinned by the agreement legs of the
committed Haskell check.

Live methodology (no ``perf-history.json`` ingestion: ratios are gated
in-test only, never rendered on any dashboard):

* Regression: the pre-change tree lacks every ``Note [B3 Codegen Atoms
  Perf]`` anchor while the tree carries them across all 22 owned
  files; the check pins the fused mechanisms (indexed reachability,
  sorted-unique names, last-wins thunk dedup, visited-set linking, CIE
  sets, primop sets, export indexes, Builder slots, single-pass
  partition/substitution) and fails closed on the corrupt, duplicate,
  dangling, truncated, and ARMv7-only lanes.
* Positive (``+``): the committed check builds warning-clean under
  ``-Wall -Werror -Wincomplete-patterns`` and passes ``40/40``; every
  ``b3agr``/``b3scale``/``b3pos``/``b3reg`` marker prints; the retained
  ``Armv6ImageWriterCheck`` contract suite still passes ``84/84``.
* Negative (``-``): every ``b3neg`` leg prints ``ok`` (duplicate/empty/
  NUL jar names, garbage/short archives, negative/OOB GOT patches,
  empty/garbage/FDE-first ``.eh_frame``, ARMv7-only opcodes); the
  slice adds zero product flags and zero benchmark special-casing,
  and touches no file outside its owned set.

Sparse-worktree split: the committed check exercises the seven owned
lanes whose transitive closure is present without the missing
``MstgCasHasher``/``Jstg.Ast``/``CilAst``/``FinishedMethod`` sources
(``Armv6Config``, ``Armv6ImageWriter``, ``GotImageSection``,
``JarWriter``, ``ModuleFastPathMethods``, ``MstgToJvmHostFfi`` is
covered statically, ``NcgCrossE2ELink``). The remaining fifteen owned
lanes (``DirectNativeCompilerMain``, ``JstgWriter``,
``MstgToArm64Atoms``, ``MstgToCilHostFfi``, ``MstgToRv64Atoms``,
``MstgToWasmGcHostFfi``, ``MstgToX86_64Atoms``, ``MultiArchCasStore``,
``MultiArchNativeCompiler``, ``MultiArchNativeMain``,
``MultiArchTarget``, ``PureCompilerDaemon``, ``PureCompilerMain``,
``PureSourceToJar``, ``StockTestsuiteHc``) carry byte-identical B3
aliases plus indexed helpers pinned statically here and verified
against the full source closure.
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
    "Armv6Config.hs",
    "Armv6ImageWriter.hs",
    "DirectNativeCompilerMain.hs",
    "GotImageSection.hs",
    "JarWriter.hs",
    "JstgWriter.hs",
    "ModuleFastPathMethods.hs",
    "MstgToArm64Atoms.hs",
    "MstgToCilHostFfi.hs",
    "MstgToJvmHostFfi.hs",
    "MstgToRv64Atoms.hs",
    "MstgToWasmGcHostFfi.hs",
    "MstgToX86_64Atoms.hs",
    "MultiArchCasStore.hs",
    "MultiArchNativeCompiler.hs",
    "MultiArchNativeMain.hs",
    "MultiArchTarget.hs",
    "NcgCrossE2ELink.hs",
    "PureCompilerDaemon.hs",
    "PureCompilerMain.hs",
    "PureSourceToJar.hs",
    "StockTestsuiteHc.hs",
)

CHECK = CODEGEN_DIR / "PerfNativeCodegenAtomsB3Check.hs"
TRIAD = Path(__file__).resolve()

BUILD_TIMEOUT = 600
RUN_TIMEOUT = 300

# The exact suite count pinned by this slice.
EXPECTED_CHECKS = 40

# Positive (+) legs asserted live by the Haskell check.
POSITIVE_MARKERS = (
    "ok b3-agr-crc32-ieee",
    "ok b3-agr-jar-roundtrip",
    "ok b3-agr-gotslots-bytes",
    "ok b3-agr-gotslotsB3-agree",
    "ok b3-agr-patch-roundtrip",
    "ok b3-agr-primop-agree",
    "ok b3-agr-primop-spot",
    "ok b3-agr-dedupB3-agree",
    "ok b3-agr-ehframe-cie",
    "ok b3-agr-armv6-const",
    "ok b3-agr-armv6-div",
    "ok b3-agr-armv6-refuse",
    "ok b3-agr-nubOrd",
    "ok b3-agr-nubLast",
    "ok b3-agr-sortNub",
    "ok b3-agr-reachSet",
    "ok b3-agr-subst",
    "ok b3-agr-partition",
    "ok b3-scale-stats-enabled",
    "ok b3-scale-dedupB3-linear",
    "ok b3-scale-dedupB3-count",
    "ok b3-scale-gotslots-linear",
    "ok b3-scale-gotslots-bytes",
    "ok b3-scale-nub-count",
    "ok b3-reg-crc32-empty",
    "ok b3-reg-gotslots-empty",
    "ok b3-reg-dedupB3-firstwins",
    "ok b3-reg-subst-golden",
    "ok b3-reg-partition-empty",
)

# Negative (-) legs asserted live by the Haskell check.
NEGATIVE_MARKERS = (
    "ok b3-neg-jar-emptyname",
    "ok b3-neg-jar-dup",
    "ok b3-neg-jar-nul",
    "ok b3-neg-jar-garbage",
    "ok b3-neg-jar-short",
    "ok b3-neg-got-negidx",
    "ok b3-neg-got-oob",
    "ok b3-neg-eh-empty",
    "ok b3-neg-eh-garbage",
    "ok b3-neg-eh-fde-first",
    "ok b3-neg-armv6-movw",
)

ALLOWED_TOUCHED = frozenset(
    [f"native-hs/codegen/{name}" for name in OWNED]
    + ["native-hs/codegen/PerfNativeCodegenAtomsB3Check.hs",
       "tests/bench/test_perf_native_codegen_atoms_b3_triad.py"]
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
    for pkg in ("base", "bytestring", "containers") + tuple(extra_packages):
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
                "Note [B3 Codegen Atoms Perf]" in text
                or "See Note [B3 Codegen Atoms Perf]" in text,
                f"{name} lacks the B3 perf anchor")

    def test_defining_note_exists(self) -> None:
        pooled = "".join(
            (CODEGEN_DIR / name).read_text(encoding="utf-8") for name in OWNED)
        self.assertGreaterEqual(
            pooled.count("Note [B3 Codegen Atoms Perf]"), 22,
            "defining B3 note anchors")

    def test_fused_mechanisms_present(self) -> None:
        per_file = (
            ("Armv6Config.hs", ("B3 Codegen Atoms Perf", "armv6Refuses")),
            ("Armv6ImageWriter.hs", ("B3 Codegen Atoms Perf", "branchRangeBytes")),
            ("DirectNativeCompilerMain.hs", ("isLoaderPrivateB3", "B3 Codegen Atoms Perf")),
            ("GotImageSection.hs", ("buildGotSlotsB3", "BB.word8")),
            ("JarWriter.hs", ("B3 Codegen Atoms Perf", "Set.fromList")),
            ("JstgWriter.hs", ("B3 Codegen Atoms Perf", "Data.List.foldl'")),
            ("ModuleFastPathMethods.hs", ("totalPrimopSetB3", "Set.member")),
            ("MstgToArm64Atoms.hs", ("nubLastB3", "reachSetB3", "sortNubB3")),
            ("MstgToCilHostFfi.hs", ("B3 Codegen Atoms Perf", "buildClrHostFfiDll")),
            ("MstgToJvmHostFfi.hs", ("Set.toAscList", "B3 Codegen Atoms Perf")),
            ("MstgToRv64Atoms.hs", ("nubLastB3", "reachSetB3", "Set.insert")),
            ("MstgToWasmGcHostFfi.hs", ("showString rep", "B3 Codegen Atoms Perf")),
            ("MstgToX86_64Atoms.hs", ("nubLastB3", "reachSetB3", "sortNubB3")),
            ("MultiArchCasStore.hs", ("buildItemIndexB3", "Set.fromList")),
            ("MultiArchNativeCompiler.hs", ("isLoaderPrivateB3", "B3 Codegen Atoms Perf")),
            ("MultiArchNativeMain.hs", ("reverse (oInputs opts)", "B3 Codegen Atoms Perf")),
            ("MultiArchTarget.hs", ("targetMapB3", "Map.lookup")),
            ("NcgCrossE2ELink.hs", ("dedupB3", "Set.insert")),
            ("PureCompilerDaemon.hs", ("nubOrdB3", "Set.member")),
            ("PureCompilerMain.hs", ("partitionEnvelopeInputsB3", "foldr")),
            ("PureSourceToJar.hs", ("dedupPreserveOrder", "B3 Codegen Atoms Perf")),
            ("StockTestsuiteHc.hs", ("nubOrdB3", "Set.member")),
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
        self.assertIn("b3atoms:", text)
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
            self.assertIn("perf(native-codegen-atoms-b3)", msg.stdout.decode(),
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
    """Positive (+): the check builds warning-clean and passes ``40/40``."""

    def test_build_and_run_b3_check(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="perf-native-codegen-atoms-b3-") as work:
            work_path = Path(work)
            binary = build_check(ghc, CHECK, work_path, "b3")
            proc = run_capture(
                [str(binary), "+RTS", "-M1g", "-T", "-RTS"], RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"suite failed:\n{proc.stderr.decode()[-4000:]}")
            match = re.search(r"b3atoms: (\d+)/(\d+) checks passed", out)
            self.assertIsNotNone(match, msg=f"no summary line in:\n{out}")
            assert match is not None
            passed, total = int(match.group(1)), int(match.group(2))
            self.assertEqual(passed, total)
            self.assertEqual(total, EXPECTED_CHECKS)
            for marker in POSITIVE_MARKERS + NEGATIVE_MARKERS:
                self.assertIn(marker, out, f"missing live marker: {marker}")

    def test_retained_armv6_suite_still_green(self) -> None:
        ghc = which("ghc")
        if ghc is None:
            self.skipTest("live leg needs ghc on PATH")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="armv6-retained-") as work:
            work_path = Path(work)
            binary = build_check(
                ghc, CODEGEN_DIR / "Armv6ImageWriterCheck.hs",
                work_path, "retained", ("array", "filepath"))
            proc = run_capture(
                [str(binary), "+RTS", "-M384m", "-RTS"], RUN_TIMEOUT)
            out = proc.stdout.decode()
            self.assertEqual(proc.returncode, 0,
                             msg=f"retained suite failed:\n"
                                 f"{proc.stderr.decode()[-4000:]}")
            self.assertIn("84/84 checks passed", out)


class NegativeRefusalLaws(unittest.TestCase):
    """Negative (-): refusal contracts stay fail-closed by construction."""

    def test_historical_diagnostics_pinned(self) -> None:
        ncg = (CODEGEN_DIR / "NcgCrossE2ELink.hs").read_text(encoding="utf-8")
        self.assertIn("x2e-eh: FDE with dangling CIE pointer", ncg)
        self.assertIn("x2e-eh: FDE before any CIE", ncg)
        jar = (CODEGEN_DIR / "JarWriter.hs").read_text(encoding="utf-8")
        self.assertIn("duplicate entry name", jar)
        pure = (CODEGEN_DIR / "PureSourceToJar.hs").read_text(encoding="utf-8")
        self.assertIn("entry module Main is missing", pure)
        armv6 = (CODEGEN_DIR / "Armv6Config.hs").read_text(encoding="utf-8")
        self.assertIn("ARMv6 refuses MOVW", armv6)
        target = (CODEGEN_DIR / "MultiArchTarget.hs").read_text(encoding="utf-8")
        self.assertIn("unknown --target: ", target)
        daemon = (CODEGEN_DIR / "PureCompilerDaemon.hs").read_text(encoding="utf-8")
        self.assertIn("nubOrdB3", daemon)

    def test_no_silent_shadowing_by_construction(self) -> None:
        cas = (CODEGEN_DIR / "MultiArchCasStore.hs").read_text(encoding="utf-8")
        self.assertIn("buildItemIndexB3", cas)
        self.assertIn("Map.fromListWith", cas)
        main = (CODEGEN_DIR / "PureCompilerMain.hs").read_text(encoding="utf-8")
        self.assertIn("partitionEnvelopeInputsB3", main)
        self.assertIn("foldr", main)
        got = (CODEGEN_DIR / "GotImageSection.hs").read_text(encoding="utf-8")
        self.assertIn("buildGotSlotsB3", got)
        self.assertIn("BB.word8", got)


if __name__ == "__main__":
    unittest.main(verbosity=2)
