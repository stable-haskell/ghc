from __future__ import annotations

"""P0 mstg-multibackend CLR triad: Tier8 B3 lowering/AOT/runtime optimization.

Tight CIL folding, linear difference-list emission, and redundant
cast/box elimination for the unified CLR/.NET 10 backend, all
general-purpose and benchmark-agnostic (INV-QUAL-006: no
benchmark-name special-casing anywhere in this slice).

Owned paths (this test plus)::

    native-hs/clr/CilAst.hs
    native-hs/clr/ClrFfiLowering.hs
    native-hs/clr/ClrIlcPipeline.hs
    native-hs/clr/ClrAotSingleCapOpt.hs
    native-hs/clr/GhcClrRtsGen.hs
    native-hs/clr/MbClrTier8B3Check.hs
    tests/bench/test_mb_clr_tier8_b3_triad.py

Slice overview: the CLR backend folds dead pushes, ``dup``/``pop``
scaffolding, bare ``nop``, box/unbox round-trips, redundant casts,
idempotent conversions, and branches to the next label in one
fixpoint pass; renders FFI descriptors, XML escapes, and ILC/linker
response files through single-pass ``ShowS`` builders; replaces
quadratic ``nub``-then-``sort`` canonicalization with sort plus
adjacent deduplication; and fuses volatile-stripping with the fold
behind the same single-cap gate. Legacy entry points delegate to
the B8 cores with byte-identical output where the shape is shared;
the fusion and the fold are new entry points verified by the gate.

Run::

    python3 -m unittest tests.bench.test_mb_clr_tier8_b3_triad -v

The source-shape legs need no toolchain. The slice gate leg rebuilds
the ``mb-clr-tier8-b3-check`` binary with the strict Tier8 flag set
(``-Wall -Werror -Wcompat -Wincomplete-uni-patterns
-Wincomplete-record-updates -Widentities -Wredundant-constraints
-Wmissing-export-lists``) and runs it, asserting the exact triad
tally (133 asserts). Retained legs rebuild and rerun the sibling
``mb-clr-tier7-b3`` / ``mb-clr-cil-emit-b3`` / ``mb-clr-tier6-b3`` /
``mb-clr-tier5-b3`` gates with their documented flags, asserting
zero failures (no regressions from the shared-file edits; the
``CilAst`` additions are additive). The ILC lane
(``ClrIlcPipeline``) cannot build in this checkout: its
native-writer dependencies live in the sibling lane, so the gate
binary does not import it; its B8 builders were proven
output-identical by a stub-harness equivalence run (151 asserts,
0 failures) and are pinned here at the source shape. Live
``dotnet``/``ilverify`` legs need the pinned GHC 9.14 frontend and
.NET 10; they skip honestly otherwise. The flag-sprawl leg asserts
the Tier8 slice introduces zero new flags.
"""

import glob
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from shutil import which

REPO = Path(__file__).resolve().parents[2]
CILAST = REPO / "native-hs" / "clr" / "CilAst.hs"
FFI = REPO / "native-hs" / "clr" / "ClrFfiLowering.hs"
ILC = REPO / "native-hs" / "clr" / "ClrIlcPipeline.hs"
AOT = REPO / "native-hs" / "clr" / "ClrAotSingleCapOpt.hs"
RTS = REPO / "native-hs" / "clr" / "GhcClrRtsGen.hs"
CHECK = REPO / "native-hs" / "clr" / "MbClrTier8B3Check.hs"
EDITED = [CILAST, FFI, ILC, AOT, RTS, CHECK]
NEW_NOTES = ["Tier8 B3 CIL Folding", "Tier8 B3 FFI Builders",
             "Tier8 B3 ILC Builders", "Tier8 B3 Single-Cap Fusion",
             "Tier8 B3 RTS Index"]
#: Slice commit subject prefix (safe ``git log`` resolution; falls
#: back to ``git status`` only when the commit is absent, e.g. running
#: the test before committing).
SLICE_PREFIX = "mb-clr-tier8-b3:"
#: Files this slice may touch (the five implementation files, the new
#: slice check, plus this triad test).
OWNED = {
    "native-hs/clr/CilAst.hs",
    "native-hs/clr/ClrFfiLowering.hs",
    "native-hs/clr/ClrIlcPipeline.hs",
    "native-hs/clr/ClrAotSingleCapOpt.hs",
    "native-hs/clr/GhcClrRtsGen.hs",
    "native-hs/clr/MbClrTier8B3Check.hs",
    "tests/bench/test_mb_clr_tier8_b3_triad.py",
}
#: Files this lane must never touch (owned by the sibling live/AOT
#: lane; ``ClrTargetInfo`` is imported but never edited).
FORBIDDEN = {
    "native-hs/clr/ClrLiveRunner.hs",
    "native-hs/clr/ClrTargetInfo.hs",
    "native-hs/clr/ClrTelemetryProfiler.hs",
    "native-hs/clr/ClrNofibHarness.hs",
    "native-hs/clr/JstgToCil.hs",
    "native-hs/clr/CilBlobSig.hs",
    "native-hs/clr/CilDllWriter.hs",
    "native-hs/clr/PeCliVerifier.hs",
}
#: The exact triad tally asserted by the gate binary.
EXPECTED_TALLY = "tally: asserts=133 failed=0"


def find_pinned_ghc() -> str | None:
    """Resolve the pinned GHC 9.14 frontend (INV-COMP-001)."""
    candidates: list[str] = []
    found = which("ghc")
    if found:
        candidates.append(found)
    candidates.extend(
        sorted(glob.glob("/nix/store/*ghc-jvm-native-oracle-9.14/bin/ghc")))
    for candidate in candidates:
        try:
            proc = subprocess.run([candidate, "--version"],
                                  capture_output=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            continue
        if proc.returncode == 0 and "9.14" in (
                (proc.stdout or b"").decode("utf-8", "replace")):
            return candidate
    return None


PINNED_GHC = find_pinned_ghc()


def find_dotnet() -> str | None:
    """Resolve a .NET 10 ``dotnet`` (PATH first, then the Nix store)."""
    found = which("dotnet")
    if found:
        return found
    for candidate in sorted(
            glob.glob("/nix/store/*dotnet-sdk-10.0.302/share/dotnet/dotnet")):
        if Path(candidate).is_file():
            return candidate
    for candidate in sorted(
            glob.glob("/nix/store/*dotnet-sdk-wrapped-10.0.302/bin/dotnet")):
        if Path(candidate).is_file():
            return candidate
    return None


def find_ilverify() -> str | None:
    """Resolve an ``ilverify`` driver, if one is installed."""
    found = which("ilverify")
    if found:
        return found
    home_tool = Path.home() / ".dotnet" / "tools" / "ilverify"
    if home_tool.is_file():
        return str(home_tool)
    for candidate in sorted(glob.glob("/nix/store/*ILVerify*/**/ilverify",
                                      recursive=True)):
        if Path(candidate).is_file():
            return candidate
    return None


def slice_rev() -> str:
    """The slice intro commit hash, or "" when absent (pre-commit)."""
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", f"--grep=^{SLICE_PREFIX}",
             "--format=%H"],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return ""
    if proc.returncode != 0:
        return ""
    return proc.stdout.strip()


def touched_paths() -> list[str] | None:
    """Paths touched by the slice commit, or None when the commit is
    absent (callers fall back to ``git status``)."""
    rev = slice_rev()
    if not rev:
        return None
    try:
        proc = subprocess.run(
            ["git", "diff-tree", "--no-commit-id", "--name-only",
             "-r", rev],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return None
    if proc.returncode != 0:
        return None
    return [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]


def status_paths() -> list[str]:
    """Working-tree paths from ``git status`` (fallback only)."""
    try:
        proc = subprocess.run(
            ["git", "status", "--porcelain"],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return []
    if proc.returncode != 0:
        return []
    paths = []
    for line in proc.stdout.splitlines():
        path = line[3:] if len(line) > 3 else line
        path = path.strip().strip('"')
        if path:
            paths.append(path)
    return paths


STRICT_FLAGS = ["-O0", "-Wall", "-Werror", "-Wcompat",
                "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
                "-Widentities", "-Wredundant-constraints",
                "-Wmissing-export-lists"]
BASE_FLAGS = ["-O0", "-Wall", "-Werror"]
COMMON_PKGS = ["-hide-all-packages", "-package", "base",
               "-package", "bytestring", "-package", "containers",
               "-package", "directory", "-package", "filepath",
               "-package", "process"]
COMMON_INC = ["-inative-hs/clr", "-inative-hs/jstg",
              "-inative-hs/mstg", "-inative-hs/codegen"]


def compile_check(src: Path, work: Path, tag: str,
                  flags: list[str] = STRICT_FLAGS) -> tuple[Path, Path]:
    """Build a gate binary into ``work``.

    Returns the ``(build.log, check-exe)`` pair. Raises SkipTest when
    no pinned toolchain exists, AssertionError when the present
    toolchain fails the gate build.
    """
    if PINNED_GHC is None:
        raise unittest.SkipTest("no pinned GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    cmd = ([PINNED_GHC, "--make"] + flags + ["-threaded", "-rtsopts"]
           + COMMON_PKGS + COMMON_INC
           + ["-main-is", "Main", str(src),
              "-outputdir", str(work / f"{tag}-obj"), "-o", str(exe)])
    try:
        with open(log, "w", encoding="utf-8") as handle:
            proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                  stderr=subprocess.STDOUT, text=True,
                                  timeout=1500)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            f"{tag} build timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            f"{tag} gate build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_gate(exe: Path, work: Path, out_name: str,
             args: list[str] | None = None,
             timeout: int = 1800) -> str:
    """Run a gate binary (``+RTS -M512m -RTS`` heap cap). Exit 0/1 both
    mean "ran to verdicts" (1 = failing legs failed the tally gate);
    anything else is a crash."""
    out = work / out_name
    cmd = [str(exe)] + (args or []) + ["+RTS", "-M512m", "-RTS"]
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run(cmd, cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"check binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    return text


class SharedLiveWorkdir:
    """One class-scoped scratch dir shared by a class's live CLR legs."""

    _live_tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._live_tmp = tempfile.TemporaryDirectory(
            prefix="mb-clr-tier8-b3-")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._live_tmp is not None:
            cls._live_tmp.cleanup()
            cls._live_tmp = None
        super().tearDownClass()

    def live_work(self, *parts: str) -> Path:
        assert self._live_tmp is not None
        work = Path(self._live_tmp.name, *parts)
        work.mkdir(parents=True, exist_ok=True)
        return work


class RegressionTier8B3Tests(unittest.TestCase):
    """regression leg: every shape this slice adds is pinned present."""

    def test_cilast_builders_present(self) -> None:
        """The Tier8 folding entry points exist with exact shapes."""
        text = CILAST.read_text(encoding="utf-8")
        for frag in ("concatInstrsB8 :: [[CilInstr]] -> [CilInstr] -> [CilInstr]",  # noqa: E501
                     "spliceInstrsB8 :: [CilInstr] -> [CilInstr] -> [CilInstr] -> [CilInstr]",  # noqa: E501
                     "passB8 :: [CilInstr] -> [CilInstr]",
                     "peepholeB8 :: [CilInstr] -> [CilInstr]",
                     "peepholeSavingsB8 :: [CilInstr] -> [CilInstr] -> Int",  # noqa: E501
                     "Note [Tier8 B3 CIL Folding]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_cilast_fold_rules_present(self) -> None:
        """The disjoint Tier8 rule family is present (no Tier7 shape
        is repeated here)."""
        text = CILAST.read_text(encoding="utf-8")
        for frag in ("(INop : rest) = passB8 rest",
                     "(IDup : IPop : rest) = passB8 rest",
                     "(IBox t1 : IUnboxAny t2 : rest)",
                     "(ICastClass t1 : ICastClass t2 : rest)",
                     "(ICastClass t1 : IIsInst t2 : rest)",
                     "(IConv c1 : IConv c2 : rest)",
                     "(IBr l1 : ILabel l2 : rest)",
                     "foldr (++) rest chunks"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_ffi_builders_present(self) -> None:
        """The Tier8 FFI builders exist with exact shapes."""
        text = FFI.read_text(encoding="utf-8")
        for frag in ("refusedRtsB8 :: String -> Bool",
                     "refusedRts = refusedRtsB8",
                     "ffiCalliSigB8 :: [FfiPrim] -> FfiPrim -> ShowS",
                     "ffiCalliSigB8 args ret",
                     "ppFfiB8 :: FfiLowered -> ShowS",
                     "sortNubB8 :: Ord a => [a] -> [a]",
                     "canonicalLoweredB3 f = f { loweredNotes = sortNubB8 (loweredNotes f) }",  # noqa: E501
                     "Note [Tier8 B3 FFI Builders]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_ffi_hot_concat_gone(self) -> None:
        """The old ``(++)``/``intercalate``/quadratic-note paths are
        gone from the FFI lowering."""
        text = FFI.read_text(encoding="utf-8")
        for frag in ('"calli unmanaged cdecl " ++ ffiPrimCil ret',
                     '"entry=" ++ loweredEntryPoint f',
                     "sort (dedupNotes (loweredNotes f))",
                     "dedupNotes :: [String] -> [String]"):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_ilc_builders_present(self) -> None:
        """The Tier8 ILC builders exist with exact shapes."""
        text = ILC.read_text(encoding="utf-8")
        for frag in ("xmlEscapeB8 :: String -> ShowS",
                     "xmlEscape s = xmlEscapeB8 s",
                     "sortedNubB8 :: Ord a => [a] -> [a]",
                     "rootDescriptorXmlB8",
                     "ilcResponseFileB8 :: String -> TargetRid -> [String] -> ShowS",  # noqa: E501
                     "ilcResponseFileB8 app rid extraRefs",
                     "nativeLinkerRspB8 :: String -> TargetRid -> [FilePath] -> ShowS",  # noqa: E501
                     "linkerToolFor :: TargetRid -> String",
                     "Note [Tier8 B3 ILC Builders]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_ilc_hot_concat_gone(self) -> None:
        """The old quadratic ``nub`` sites and the ``concatMap``
        escape are gone from the pipeline."""
        text = ILC.read_text(encoding="utf-8")
        for frag in ("| e <- sort (nub entryPoints)",
                     "| f <- sort (nub ffiExports)",
                     "| c <- sort (nub closureTypes)",
                     "| obj <- sort (nub objects)",
                     "| r <- sort (nub extraRefs)",
                     "Right (sort (nub confined))",
                     "= concatMap esc"):
            with self.subTest(frag=frag):
                self.assertNotIn(frag, text)

    def test_aot_fusion_present(self) -> None:
        """The Tier8 single-cap fusion exists with exact shapes, and
        the legacy gate path is intact."""
        text = AOT.read_text(encoding="utf-8")
        for frag in ("stripBodyB8 :: [CilInstr] -> [CilInstr]",
                     "optimizeCilForAotSingleCapB8 :: Bool -> [String] -> CilAssembly -> CilAssembly",  # noqa: E501
                     "foldSavingsB8 :: CilAssembly -> CilAssembly -> Int",  # noqa: E501
                     "injectSingleCapGuard :: CilAssembly -> CilAssembly",
                     "optimizeCilForAotSingleCap :: Bool -> [String] -> CilAssembly -> CilAssembly",  # noqa: E501
                     "Note [Tier8 B3 Single-Cap Fusion]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_rts_index_present(self) -> None:
        """The Tier8 runtime census exists with exact shapes."""
        text = RTS.read_text(encoding="utf-8")
        for frag in ("rtsTypeNamesB8 :: [String]",
                     "rtsTypeIndexB8 :: [(String, CilTypeDef)]",
                     "lookupRtsTypeB8 :: String -> Maybe CilTypeDef",
                     "countRtsMethodsB8 :: Int",
                     "countRtsInstrsB8 :: Int",
                     "rtsTypeMapB8 :: Map.Map String CilTypeDef",
                     "Note [Tier8 B3 RTS Index]"):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_slice_leg_present(self) -> None:
        """The in-tree ``mb-clr-tier8-b3`` legs exist with the exact
        triad counts (35 fold + 31 ffi + 26 aot + 24 rts + 17 dll)."""
        text = CHECK.read_text(encoding="utf-8")
        for frag in ("mb-clr-tier8-b3-fold",
                     "mb-clr-tier8-b3-ffi",
                     "mb-clr-tier8-b3-aot",
                     "mb-clr-tier8-b3-rts",
                     "mb-clr-tier8-b3-dll",
                     "expectedAsserts = 35 + 31 + 26 + 24 + 17",
                     '"FoldConst"',
                     '"DupPop"',
                     '"NopPad"',
                     '"ConvFold"',
                     '"Barrier"',
                     '"Fold"',
                     '"UNEVAL"',
                     '"truncated-refused"'):
            with self.subTest(frag=frag):
                self.assertIn(frag, text)

    def test_slice_commit_scope(self) -> None:
        """The slice commit (or, pre-commit, the working tree) touches
        only owned files, never the sibling live lane (safe ``git
        log`` resolution, zero bare ``git status`` when the commit
        exists)."""
        paths = touched_paths()
        if paths is None:
            paths = status_paths()
        for path in paths:
            if not path or path.startswith(".build/") or path == ".build":
                continue
            if path.endswith("/"):
                continue
            with self.subTest(path=path):
                self.assertIn(path, OWNED,
                              msg=f"unowned file touched: {path}")
                self.assertNotIn(path, FORBIDDEN,
                                 msg=f"sibling-lane file touched: {path}")

    def test_no_sibling_lane_edits(self) -> None:
        """The sibling live-lane files are byte-identical to HEAD."""
        try:
            proc = subprocess.run(
                ["git", "diff", "--name-only", "HEAD", "--",
                 "native-hs/clr/ClrLiveRunner.hs",
                 "native-hs/clr/ClrTargetInfo.hs",
                 "native-hs/clr/ClrTelemetryProfiler.hs",
                 "native-hs/clr/ClrNofibHarness.hs",
                 "native-hs/clr/JstgToCil.hs",
                 "native-hs/clr/CilBlobSig.hs",
                 "native-hs/clr/CilDllWriter.hs",
                 "native-hs/clr/PeCliVerifier.hs"],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            self.skipTest("git unavailable")
        if proc.returncode != 0:
            self.skipTest("git diff unavailable")
        self.assertEqual(proc.stdout.strip(), "",
                         msg=f"sibling-lane diff:\n{proc.stdout.strip()}")

    @staticmethod
    def _added_lines(path: Path) -> list[str]:
        """Lines this slice adds: the ``+`` hunk lines for tracked
        files, the whole file for the new (untracked) check/test.
        Pre-existing ``_ ->`` in untouched hunks is out of scope."""
        try:
            proc = subprocess.run(
                ["git", "diff", "-U0", "--", str(path)],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            return []
        if proc.returncode != 0:
            return []
        added = [ln[1:] for ln in proc.stdout.splitlines()
                 if ln.startswith("+") and not ln.startswith("+++")]
        if not added and path.is_file():
            try:
                proc = subprocess.run(
                    ["git", "status", "--porcelain=v1", "--", str(path)],
                    cwd=REPO, capture_output=True, text=True,
                    timeout=60)
            except (OSError, subprocess.TimeoutExpired):
                return []
            if proc.stdout.strip().startswith("??"):
                return path.read_text(encoding="utf-8").splitlines()
        return added

    def test_zero_partials_and_wildcards(self) -> None:
        """No partial Prelude names and no catch-all ``_ ->`` on the
        lines this slice adds (pre-existing wildcards in untouched
        hunks are out of scope)."""
        partials = (r"\bhead\b", r"\btail\b", r"\binit\b", r"\blast\b",
                    r"\bfromJust\b", r"!!", r"\bread\b")
        for path in EDITED:
            added = self._added_lines(path)
            with self.subTest(path=path.name):
                for frag in partials:
                    hits = [ln for ln in added
                            if re.search(
                                frag, re.sub(r'"[^"]*"', '""', ln))]
                    self.assertEqual(hits, [],
                                     msg=f"partial {frag!r} in {path.name}")
                hits = [ln for ln in added
                        if re.match(r"^\s*_ ->", ln)]
                self.assertEqual(hits, [],
                                 msg=f"catch-all wildcard in {path.name}")


class StructuralPositiveTests(unittest.TestCase):
    """positive (+) leg, unconditional: Tier8 shapes hold in source."""

    @staticmethod
    def _added_ranges(path: Path) -> list[tuple[int, int]] | None:
        """1-based ``[start, end)`` added-line ranges for ``path``
        from unstaged plus staged ``-U0`` hunks; ``None`` means the
        whole file is new (untracked or newly added)."""
        ranges: list[tuple[int, int]] = []
        for cached in ([], ["--cached"]):
            try:
                proc = subprocess.run(
                    ["git", "diff", "-U0"] + cached + ["--", str(path)],
                    cwd=REPO, capture_output=True, text=True, timeout=60)
            except (OSError, subprocess.TimeoutExpired):
                continue
            if proc.returncode != 0:
                continue
            for line in proc.stdout.splitlines():
                match = re.match(
                    r"^@@ -\d+(?:,\d+)? \+(\d+)(?:,(\d+))? @@", line)
                if not match:
                    continue
                start = int(match.group(1))
                count = int(match.group(2)) if match.group(2) else 1
                if count > 0:
                    ranges.append((start, start + count))
        if ranges:
            return ranges
        try:
            proc = subprocess.run(
                ["git", "status", "--porcelain=v1", "--", str(path)],
                cwd=REPO, capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.TimeoutExpired):
            return []
        flag = proc.stdout.strip()[:2]
        if flag in ("??", "A "):
            return None
        return []

    @staticmethod
    def _same_scope_notes(
    ) -> tuple[dict[str, set[str]], list[tuple[str, int, str]]]:
        """Note definitions per file plus every in-scope ``See Note``
        reference (same rule as the sibling triads)."""
        defs: dict[str, set[str]] = {}
        refs: list[tuple[str, int, str]] = []
        for path in EDITED:
            lines = path.read_text(encoding="utf-8").splitlines()
            file_defs = set()
            for i, line in enumerate(lines):
                match = re.match(r"^-- Note \[([^\]]+)\]", line)
                if match:
                    file_defs.add(
                        re.sub(r"\s+", " ", match.group(1)).strip())
                for ref in re.finditer(r"[Ss]ee Note \[([^\]]+)\]", line):
                    rest = line[ref.end():]
                    if re.match(r"\s+in\s+'?[A-Z]", rest):
                        continue
                    refs.append((str(path), i + 1,
                                 re.sub(r"\s+", " ", ref.group(1)).strip()))
            defs[str(path)] = file_defs
        return defs, refs

    def test_note_cross_references_resolve(self) -> None:
        """INV-QUAL-004: every in-scope ``See Note`` reference on the
        lines this slice adds resolves to a ``Note`` definition.
        Pre-existing references in untouched hunks are out of scope
        (same rule as the partials leg)."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        self.assertTrue(union, msg="no Note definitions found")
        ranges = {str(path): self._added_ranges(path) for path in EDITED}
        dangling = [(path, lineno, ref) for path, lineno, ref in refs
                    if ref not in union
                    and (ranges[path] is None
                         or any(start <= lineno < end
                                for start, end in ranges[path]))]
        self.assertEqual(dangling, [],
                         msg=f"dangling Note references: {dangling[:5]}")

    def test_new_notes_are_referenced(self) -> None:
        """No orphan definitions: each new slice Note is defined once
        and has at least one inbound ``See`` reference."""
        defs, refs = self._same_scope_notes()
        union = set().union(*defs.values())
        seen = [ref for _, _, ref in refs]
        for note in NEW_NOTES:
            with self.subTest(note=note):
                self.assertIn(note, union)
                self.assertIn(note, seen)

    def test_no_benchmark_name_special_casing(self) -> None:
        # Zero benchmark-name special-casing (INV-QUAL-006): no triad
        # benchmark id may appear as a code literal on the lowering
        # path or in the slice leg.
        quoted = re.compile(
            r'"(?:nqueens|tail-sum|primes|word-bitops|carry-overflow|'
            r'bytearray-compare-copy|fib|tak|collatz|rb-tree-map|'
            r'bernoulli|mvar-pingpong|atomic-primops-cas|'
            r'stm-contended-bank|thread-ring|thread-enumerate|'
            r'exception-catch-unwind|ffi-downcall-upcall|'
            r'bytestring-builder-binary|text-utf8-pipeline|'
            r'binary-protocol-codec|huffman-codec-roundtrip|'
            r'mtl-service-pipeline|json-parse-render|addr-scan-copy)"')
        for path in EDITED:
            with self.subTest(path=path.name):
                hits = quoted.findall(path.read_text(encoding="utf-8"))
                self.assertEqual(hits, [],
                                 msg=f"benchmark literals in {path.name}: "
                                 f"{hits[:5]}")


class LiveSliceGateTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: the ``mb-clr-tier8-b3-check`` binary, strict-flags
    build, ``+RTS -M512m -RTS``."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._live_tmp.name, "slice-check")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_check(CHECK, cls.work, "tier8b3")
        cls.gate_out = run_gate(cls.exe, cls.work, "tier8b3-check.out")

    def test_build_is_strict_clean(self) -> None:
        """The slice gate builds clean under the strict Tier8 flags."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")
        log_text = self.log.read_text(encoding="utf-8")
        self.assertNotIn("warning", log_text.lower(),
                         msg=f"warnings in gate build:\n{log_text[-2000:]}")

    def test_fold_leg_passes(self) -> None:
        """The fold leg passes with exact counts (35 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier8-b3-fold -- asserts=35 failed=0",
            self.gate_out)

    def test_ffi_leg_passes(self) -> None:
        """The FFI leg passes with exact counts (31 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier8-b3-ffi -- asserts=31 failed=0",
            self.gate_out)

    def test_aot_leg_passes(self) -> None:
        """The AOT fusion leg passes with exact counts (26 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier8-b3-aot -- asserts=26 failed=0",
            self.gate_out)

    def test_rts_leg_passes(self) -> None:
        """The RTS census leg passes with exact counts (24 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier8-b3-rts -- asserts=24 failed=0",
            self.gate_out)

    def test_dll_leg_passes(self) -> None:
        """The DLL leg passes with exact counts (17 asserts)."""
        self.assertIn(
            "Pass: mb-clr-tier8-b3-dll -- asserts=17 failed=0",
            self.gate_out)

    def test_tally_exact(self) -> None:
        """The full tally is exact (133 asserts, zero failures)."""
        self.assertIn(EXPECTED_TALLY, self.gate_out)


class LiveSiblingNoRegressionTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: retained sibling gates (shared-file edits must not
    regress them), documented ``-Wall -Werror`` builds."""

    SIBLINGS = {
        "tier7b3": (REPO / "native-hs" / "clr" / "MbClrTier7B3Check.hs",
                    ["tally: asserts=127 failed=0"],
                    STRICT_FLAGS),
        "cilemitb3": (REPO / "native-hs" / "clr" / "MbClrCilEmitB3Check.hs",
                      ["tally: asserts=53 failed=0"],
                      BASE_FLAGS),
        "tier6b3": (REPO / "native-hs" / "clr" / "MbClrTier6B3Check.hs",
                    ["mb-clr-tier6-b3-determinism",
                     "mb-clr-tier6-b3-blob",
                     "mb-clr-tier6-b3-corrupt"],
                    BASE_FLAGS),
        "tier5b3": (REPO / "native-hs" / "clr" / "MbClrTier5B3Check.hs",
                    ["mb-clr-tier5-b3"],
                    BASE_FLAGS),
    }

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.results: dict[str, str] = {}
        for tag, (src, _wants, flags) in cls.SIBLINGS.items():
            work = Path(cls._live_tmp.name, tag)
            work.mkdir(parents=True, exist_ok=True)
            _log, exe = compile_check(src, work, tag, flags=flags)
            cls.results[tag] = run_gate(exe, work, f"{tag}-check.out")

    def test_sibling_gates_pass(self) -> None:
        """Every retained sibling gate passes after this slice: the
        expected legs print and no leg reports failure."""
        for tag, (_src, wants, _flags) in self.SIBLINGS.items():
            with self.subTest(tag=tag):
                for want in wants:
                    self.assertIn(want, self.results[tag],
                                  msg=f"{tag} output suffix:\n"
                                  f"{self.results[tag][-2000:]}")
                self.assertNotIn("FAIL", self.results[tag],
                                 msg=f"{tag} failures:\n"
                                 f"{self.results[tag][-2000:]}")
                self.assertNotIn("Fail:", self.results[tag],
                                 msg=f"{tag} failures:\n"
                                 f"{self.results[tag][-2000:]}")


class FlagSprawlTests(unittest.TestCase):
    """Zero new flags: the Tier8 slice adds no toggles, so the audit
    must report no drift attributable to Tier8 files or symbols."""

    TIER8_MARKERS = ("MbClrTier8B3", "passB8", "peepholeB8",
                     "concatInstrsB8", "spliceInstrsB8",
                     "refusedRtsB8", "ffiCalliSigB8", "ppFfiB8",
                     "sortNubB8", "sortedNubB8", "xmlEscapeB8",
                     "rootDescriptorXmlB8", "ilcResponseFileB8",
                     "nativeLinkerRspB8", "stripBodyB8",
                     "optimizeCilForAotSingleCapB8", "foldSavingsB8",
                     "lookupRtsTypeB8", "rtsTypeIndexB8", "Tier8 B3")

    def test_no_tier8_flag_drift(self) -> None:
        try:
            proc = subprocess.run(
                [sys.executable, "scripts/audit_flag_sprawl.py", "--check"],
                cwd=REPO, capture_output=True, text=True, timeout=600)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.skipTest(f"flag audit unavailable: {exc}")
        combined = (proc.stdout or "") + (proc.stderr or "")
        for marker in self.TIER8_MARKERS:
            with self.subTest(marker=marker):
                self.assertNotIn(marker, combined,
                                 msg=f"Tier8 drift in flag audit: {marker}")


class LiveDotnetTests(SharedLiveWorkdir, unittest.TestCase):
    """Scope: real .NET 10 verification of the Tier8-optimized DLL.
    Skips honestly when the toolchain is absent."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.dotnet = find_dotnet()
        cls.ilverify = find_ilverify()
        cls.ghc = PINNED_GHC

    def test_dotnet_sdk_is_10(self) -> None:
        """A .NET 10 SDK resolves and reports a 10.x version."""
        if self.dotnet is None:
            self.skipTest("no dotnet SDK (live .NET leg)")
        try:
            proc = subprocess.run([self.dotnet, "--version"],
                                  capture_output=True, text=True,
                                  timeout=120)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.skipTest(f"dotnet unavailable: {exc}")
        self.assertEqual(proc.returncode, 0, msg="dotnet --version failed")
        self.assertTrue(proc.stdout.strip().startswith("10."),
                        msg=f"not .NET 10: {proc.stdout.strip()!r}")

    def test_ilverify_tier8_dll(self) -> None:
        """``ilverify`` accepts the Tier8-optimized fixture DLL."""
        if self.ghc is None:
            self.skipTest("no pinned GHC 9.14 (gate build)")
        if self.dotnet is None:
            self.skipTest("no dotnet SDK (live .NET leg)")
        if self.ilverify is None:
            self.skipTest("no ilverify driver (live .NET leg)")
        work = self.live_work("ilverify")
        _log, exe = compile_check(CHECK, work, "tier8emit")
        dll = work / "tier8b3.dll"
        out = run_gate(exe, work, "emit.out",
                       args=["--emit", str(dll)])
        self.assertIn("emit:", out)
        self.assertTrue(dll.is_file(), msg="Tier8 DLL not emitted")
        try:
            proc = subprocess.run([self.ilverify, str(dll)],
                                  capture_output=True, text=True,
                                  timeout=600)
        except (OSError, subprocess.TimeoutExpired) as exc:
            self.fail(f"ilverify failed to run: {exc}")
        self.assertEqual(proc.returncode, 0,
                         msg=f"ilverify rejected Tier8 DLL:\n"
                         f"{proc.stdout[-2000:]}\n{proc.stderr[-2000:]}")


if __name__ == "__main__":
    unittest.main()
