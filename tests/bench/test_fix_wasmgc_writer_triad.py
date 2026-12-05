#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 WasmGC writer fix triad (INV-QUAL-007): shared-thunk memoization
plus no-escape suspension refusal in ``MstgToWasmGc``.

Defects (observed as 3 pre-existing ``WasmGcWriterCheck`` failures):

* ``thunkForces==1 bytes diamondLazy@6`` (want 1, got 0) and the
  matching ``module`` line: the 6-pass ``MstgOpt`` pipeline folds the
  shared ``20 +# 9`` thunk body to the literal ``29``, and the
  backend's own ``optCopyProp`` then propagated the
  ``MThunk (MLit 29)`` cell into both use sites and dropped the let.
  The stock lowering materializes a literal thunk as a memoized
  ``thunk$`` cell (``LCMemo``) whose exactly-once forcing the writer
  check pins at every opt level, so deleting the cell changed the
  observed forcing ``1 -> 0``. The pass Note claimed entry counts
  were unchanged, which holds for variable aliases (they delegate to
  the aliased cell) but is false once the cell itself is gone.
* ``refuse let-no-escape`` (expected failure, got success): the
  backend lowered single-binding nonrecursive ``MLetNoEscape`` over a
  suspension (``MThunk``/``MSingleEntry``) exactly like an ordinary
  let, silently discarding the join-point discipline. Suspensions are
  heap-allocated cells entered through the force/update protocol and
  can never be jump targets, so the annotation is unsatisfiable and
  every analyzing pass now fails it closed
  (``checkNoEscapeRhs``); value/function right-hand sides keep riding
  the ordinary let path, mirroring ``JvmProductionLower``.

Fix (``native-hs/wasmgc/MstgToWasmGc.hs`` only):

* ``copyOf`` no longer treats ``MThunk (MLit _)`` as a copy (new
  ``copyOfThunkBody`` admits only ``MVar``); ``MSingleEntry``
  copies and ``MThunk``-of-variable copies propagate exactly as
  before, so the Tier-4 B3 copy census is unchanged.
* ``checkNoEscapeRhs`` refuses ``MThunk``/``MSingleEntry`` under
  single-binding nonrecursive ``MLetNoEscape`` at every analyzing
  pass (inference, tail lanes, constraint collection, layout,
  scratch layout, straight-line check, code generation).

Triad layout (INV-QUAL-007):

* regression: the pre-change tree (parent of the commit that
  introduces ``checkNoEscapeRhs``, resolved dynamically via
  ``git log --reverse --format=%P -S``; skips honestly while
  uncommitted) has neither new marker; the fixed tree defines both
  markers plus the refusal string and keeps both revised Notes. The
  runtime reproducers are the writer-check shapes themselves:
  pre-fix ``diamondLazy@6`` forces ``0`` and the let-no-escape
  plant compiles; post-fix the forces read ``1`` and the plant is
  refused.
* positive (+): the fixed pipeline compiles unmodified
  ``diamondLazy`` at both opt levels with value ``[841]`` and
  exactly one thunk force; the full ``WasmGcWriterCheck`` binary
  (strict ``-Wall -Werror`` build) passes with zero ``FAIL`` lines;
  ``wasm-tools validate`` and ``wasmtime compile`` accept the
  emitted bytes; the Tier-8 B3 full-gate class (writer, heap,
  canonical, Tier-6/7 B3) stays green.
* negative (-): ``MLetNoEscape`` over ``MThunk`` and over
  ``MSingleEntry`` both fail closed with ``refuse-wasmgc:`` (never
  a crash, never a success); the audit reports no new flag surface
  referencing the touched files.

The fixtures name canonical program shapes only as test targets
(never as lowering special-cases); no benchmark, workload, or
library symbol is matched (INV-QUAL-006). ``WasmGcRepNorm`` is
untouched (sibling lane).
"""

from __future__ import annotations

import glob
import re
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from shutil import which

REPO = Path(__file__).resolve().parents[2]
WASMGHC = REPO / "native-hs" / "wasmgc"
LOWER_SRC = WASMGHC / "MstgToWasmGc.hs"
WRITER_CHECK = WASMGHC / "WasmGcWriterCheck.hs"
SELF = Path("tests/bench/test_fix_wasmgc_writer_triad.py")

MARKERS = ("checkNoEscapeRhs", "copyOfThunkBody")
REFUSAL = "no-escape lets over suspensions are unsupported"
NOTES = ("Note [Copy propagation in WasmGC]", "Note [No-escape lets in WasmGC]")
# Suite35 pins this accepting line verbatim; the fix keeps it while
# adding the suspension guard beside it.
SUITE35_LINE = "MLetNoEscape False binds body -> mapM_ checkRhs binds"

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat", "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates", "-Widentities",
    "-Wredundant-constraints", "-Wmissing-export-lists",
]
GATE_FLAGS = ["-Wall", "-Werror"]
GATE_PKGS = ["containers", "directory", "filepath", "process"]
GATE_INC = ["-inative-hs/wasmgc", "-inative-hs/mstg", "-inative-hs/jstg"]

# Probe Haskell source: exercises the fixed shapes through the real
# pipeline (opt + compileModule + sim oracle) and prints verdict
# lines the test asserts exactly.
PROBE_SRC = r"""
module Main (main) where

import qualified Data.ByteString as BS
import Data.List (isInfixOf)
import MstgAst
import MstgOpt (defaultOptEnv, defaultPipeline, runMstgPipeline)
import MstgToWasmGc (compileModule)
import System.Environment (getArgs)
import WasmGcBinaryWriter (writeWasm)
import WasmGcPrograms (WasmProgram (..), canonicalPrograms)
import WasmGcSimOracle (SimOutcome (..), SimStats (..), runWasmBytes)

byName :: String -> WasmProgram
byName name = case [p | p <- canonicalPrograms, wpName p == name] of
  p : _ -> p
  [] -> error ("missing canonical program: " ++ name)

applyOpt :: Int -> MstgModule -> MstgModule
applyOpt 0 mm =
  case runMstgPipeline (defaultOptEnv wasmGcProfile) [] mm of
    Right m -> m
    Left errs -> error ("0-pass pipeline failed: " ++ show (length errs))
applyOpt _ mm =
  case runMstgPipeline (defaultOptEnv wasmGcProfile) defaultPipeline mm of
    Right m -> m
    Left errs -> error ("6-pass pipeline failed: " ++ show (length errs))

-- | Rewrite every let to no-escape; when asked, thunks become
-- single-entry cells first.
escape :: Bool -> MstgExpr -> MstgExpr
escape single = go
  where
    go (MLet rec binds body) =
      MLetNoEscape rec (map goBind binds) (go body)
    go (MLetNoEscape rec binds body) =
      MLetNoEscape rec (map goBind binds) (go body)
    go (MCase s b t alts) =
      MCase (go s) b t (map goAlt alts)
    go (MTick tag sub) = MTick tag (go sub)
    go (MChargeBytes n sub) = MChargeBytes n (go sub)
    go (MSpeculativeEval n f s) = MSpeculativeEval n (go f) (go s)
    go e = e
    goBind (MstgBind b rhs) = MstgBind b (goRhs rhs)
    goRhs (MClosure u c free args body tr dd) =
      MClosure u c free args (go body) tr dd
    goRhs (MThunk sub)
      | single = MSingleEntry (go sub)
      | otherwise = MThunk (go sub)
    goRhs (MSingleEntry sub) = MSingleEntry (go sub)
    goRhs rhs = rhs
    goAlt (MstgAlt c bs body) = MstgAlt c bs (go body)

escapeMod :: Bool -> MstgModule -> MstgModule
escapeMod single mm = mm { mstgItems = map escapeItem (mstgItems mm) }
  where
    escapeItem (MBindGroup rec binds) =
      MBindGroup rec (map escapeBind binds)
    escapeItem item@(MStringItem _ _) = item
    escapeBind (MstgBind b rhs) = MstgBind b (escapeRhs rhs)
    escapeRhs (MClosure u c free args body tr dd) =
      MClosure u c free args (escape single body) tr dd
    escapeRhs (MThunk sub) = MThunk (escape single sub)
    escapeRhs (MSingleEntry sub) = MSingleEntry (escape single sub)
    escapeRhs rhs = rhs

simLine :: String -> MstgModule -> MstgIdent -> IO ()
simLine tag mm entry = case compileModule wasmGcProfile mm entry of
  Left err -> putStrLn (tag ++ " compile refused: " ++ err)
  Right wmod -> case runWasmBytes (writeWasm wmod) [] of
    Left err -> putStrLn (tag ++ " sim failed: " ++ err)
    Right out -> putStrLn
      (tag ++ " forces=" ++ show (statForces out)
        ++ " values=" ++ show (outValues out))
  where
    statForces = statThunkForces . outStats

refuseLine :: String -> MstgModule -> MstgIdent -> IO ()
refuseLine tag mm entry = case compileModule wasmGcProfile mm entry of
  Left err
    | "refuse-wasmgc:" `isInfixOf` err -> putStrLn (tag ++ " refused")
    | otherwise -> putStrLn (tag ++ " wrong refusal: " ++ err)
  Right _ -> putStrLn (tag ++ " UNEXPECTEDLY ACCEPTED")

main :: IO ()
main = do
  args <- getArgs
  let outPath = case args of
        [p] -> p
        _ -> error "usage: probe <out.wasm>"
      prog = byName "diamondLazy"
      mm0 = wpModule prog
      entry = wpEntry prog
  simLine "E0" (applyOpt 0 mm0) entry
  let mm6 = applyOpt 6 mm0
  simLine "E6" mm6 entry
  case compileModule wasmGcProfile mm6 entry of
    Left err -> putStrLn ("E6 compile refused: " ++ err)
    Right wmod -> BS.writeFile outPath (writeWasm wmod)
  refuseLine "R1" (escapeMod False mm0) entry
  refuseLine "R2" (escapeMod True mm0) entry
  putStrLn "PROBE-OK"
"""


def find_pinned_ghc() -> str | None:
    """Resolve a GHC 9.14 (``PATH`` first, then ghcup, then Nix)."""
    candidates: list[str] = []
    found = which("ghc")
    if found:
        candidates.append(found)
    ghcup = Path.home() / ".ghcup" / "bin" / "ghc"
    if ghcup.is_file():
        candidates.append(str(ghcup))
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


def find_validator(tool: str) -> str | None:
    """Resolve ``wasmtime``/``wasm-tools`` (``PATH``, then Nix store)."""
    found = which(tool)
    if found:
        return found
    for candidate in sorted(
            glob.glob(f"/nix/store/*-{tool}-*/bin/{tool}")):
        if Path(candidate).is_file():
            return candidate
    return None


PINNED_GHC = find_pinned_ghc()


def slice_rev() -> str:
    """The fix commit hash, or "" when uncommitted."""
    try:
        proc = subprocess.run(
            ["git", "log", "-n", "1", "--format=%H",
             "-S", MARKERS[0], "--", str(LOWER_SRC.relative_to(REPO))],
            cwd=REPO, capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.TimeoutExpired):
        return ""
    if proc.returncode != 0:
        return ""
    return proc.stdout.strip().splitlines()[0] if proc.stdout.strip() else ""


def compile_hs(src: Path, work: Path, tag: str,
               flags: list[str]) -> tuple[Path, Path]:
    """Build a gate binary (``-O0``) into ``work``; SkipTest without
    a pinned toolchain, AssertionError when the present toolchain
    fails the build."""
    if PINNED_GHC is None:
        raise unittest.SkipTest("no GHC 9.14 (gate build)")
    log = work / f"{tag}-build.log"
    exe = work / f"{tag}-check"
    cmd = ([PINNED_GHC, "--make", "-O0", "-threaded", "-rtsopts",
            "-hide-all-packages", "-package", "base",
            "-package", "bytestring"]
           + sum((["-package", p] for p in GATE_PKGS), [])
           + flags + GATE_INC
           + ["-main-is", "Main", str(src),
              "-outputdir", str(work / f"{tag}-obj"), "-o", str(exe)])
    try:
        with open(log, "w", encoding="utf-8") as handle:
            proc = subprocess.run(cmd, cwd=REPO, stdout=handle,
                                  stderr=subprocess.STDOUT, text=True,
                                  timeout=1500)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(f"{tag} build timed out: {exc}")
    if proc.returncode != 0 or not exe.is_file():
        raise AssertionError(
            f"{tag} build failed:\n"
            + log.read_text(encoding="utf-8")[-4000:])
    return log, exe


def run_gate(exe: Path, work: Path, out_name: str,
             timeout: int = 1800) -> str:
    """Run a gate binary (``+RTS -M512m -RTS`` heap cap). Exit 0/1
    both mean "ran to verdicts" (1 = counted failures); anything else
    is a crash."""
    out = work / out_name
    with open(out, "w", encoding="utf-8") as handle:
        proc = subprocess.run([str(exe), "+RTS", "-M512m", "-RTS"],
                              cwd=work, stdout=handle,
                              stderr=subprocess.STDOUT, text=True,
                              timeout=timeout)
    text = out.read_text(encoding="utf-8")
    if proc.returncode not in (0, 1):
        raise AssertionError(
            f"gate binary crashed (rc={proc.returncode}):\n{text[-3000:]}")
    return text


class SharedWorkdir:
    """One class-scoped scratch dir per gate class."""

    _tmp = None

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls._tmp = tempfile.TemporaryDirectory(prefix="fix-wasmgc-writer-")

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._tmp is not None:
            cls._tmp.cleanup()
            cls._tmp = None
        super().tearDownClass()

    def gate_work(self, *parts: str) -> Path:
        assert self._tmp is not None
        work = Path(self._tmp.name, *parts)
        work.mkdir(parents=True, exist_ok=True)
        return work


class RegressionMarkerTests(unittest.TestCase):
    """regression leg: the fix markers are introduced by this slice
    and absent pre-slice; the revised Notes resolve."""

    def test_markers_present(self) -> None:
        """Both fix markers plus the refusal string exist."""
        text = LOWER_SRC.read_text(encoding="utf-8")
        for marker in MARKERS:
            with self.subTest(marker=marker):
                self.assertIn(marker, text)
        self.assertIn('"%s"' % REFUSAL, text)

    def test_notes_present_once(self) -> None:
        """Both revised Notes are defined exactly once."""
        text = LOWER_SRC.read_text(encoding="utf-8")
        for note in NOTES:
            with self.subTest(note=note):
                self.assertEqual(text.count("-- " + note), 1)

    def test_suite35_accepting_line_intact(self) -> None:
        """The straight-line no-escape traversal the Suite35 triad
        pins verbatim is untouched."""
        self.assertIn(SUITE35_LINE,
                      LOWER_SRC.read_text(encoding="utf-8"))

    def test_markers_absent_pre_change(self) -> None:
        """The pre-slice tree has neither marker (skips honestly
        while the fix is uncommitted)."""
        rev = slice_rev()
        if not rev:
            self.skipTest("fix uncommitted (no marker commit)")
        try:
            parents = subprocess.run(
                ["git", "log", "--reverse", "--format=%P",
                 "-S", MARKERS[0], "--",
                 str(LOWER_SRC.relative_to(REPO))],
                cwd=REPO, capture_output=True, text=True,
                timeout=120)
        except (OSError, subprocess.TimeoutExpired):
            self.skipTest("git log unavailable")
        toks = (parents.stdout or "").strip().split()
        if not toks:
            self.skipTest("marker history unresolvable")
        try:
            show = subprocess.run(
                ["git", "show",
                 f"{toks[0]}:{LOWER_SRC.relative_to(REPO)}"],
                cwd=REPO, capture_output=True, text=True,
                timeout=120)
        except (OSError, subprocess.TimeoutExpired):
            self.skipTest("git show unavailable")
        if show.returncode != 0:
            self.skipTest("pre-change source unavailable")
        for marker in MARKERS:
            with self.subTest(marker=marker):
                self.assertNotIn(marker, show.stdout)


class WriterGateTests(SharedWorkdir, unittest.TestCase):
    """Slice gate: the committed ``WasmGcWriterCheck`` binary builds
    warning-clean and passes with zero ``FAIL`` lines."""

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._tmp.name, "writer-gate")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.log, cls.exe = compile_hs(
            WRITER_CHECK, cls.work, "writer", GATE_FLAGS)
        cls.gate_out = run_gate(cls.exe, cls.work, "writer.out")

    def test_build_is_warning_clean(self) -> None:
        """The gate source builds clean under the warning set."""
        self.assertTrue(self.exe.is_file(), msg="gate binary missing")

    def test_zero_fail_lines(self) -> None:
        """Zero ``FAIL`` lines anywhere in the gate output."""
        fails = [ln for ln in self.gate_out.splitlines()
                 if ln.startswith("FAIL")]
        self.assertEqual(fails, [],
                         msg=f"gate failures: {fails[:10]}")

    def test_gate_reports_zero_failures(self) -> None:
        """The gate tally reports 0 failures over a full budget."""
        self.assertIn("0 failures", self.gate_out)
        self.assertNotIn("expected failure, got success", self.gate_out)
        self.assertNotIn("thunkForces", self.gate_out)


class FixedBehaviorProbeTests(SharedWorkdir, unittest.TestCase):
    """positive (+) and negative (-) legs through the real
    pipeline: fixed forcing, closed refusal, clean externals."""

    EXPECTED_LINES = (
        "E0 forces=1 values=[841]",
        "E6 forces=1 values=[841]",
        "R1 refused",
        "R2 refused",
        "PROBE-OK",
    )

    @classmethod
    def setUpClass(cls) -> None:
        super().setUpClass()
        cls.work = Path(cls._tmp.name, "probe")
        cls.work.mkdir(parents=True, exist_ok=True)
        cls.probe_src = cls.work / "Probe.hs"
        cls.probe_src.write_text(PROBE_SRC, encoding="utf-8")
        _, cls.exe = compile_hs(
            cls.probe_src, cls.work, "probe", GATE_FLAGS)
        cls.wasm = cls.work / "diamond6.wasm"
        out = cls.work / "probe.out"
        with open(out, "w", encoding="utf-8") as handle:
            proc = subprocess.run(
                [str(cls.exe), str(cls.wasm)], cwd=cls.work,
                stdout=handle, stderr=subprocess.STDOUT, text=True,
                timeout=900)
        cls.probe_out = out.read_text(encoding="utf-8")
        if proc.returncode != 0:
            raise AssertionError(
                f"probe crashed (rc={proc.returncode}):\n"
                f"{cls.probe_out[-3000:]}")
        cls.wasm_bytes = cls.wasm.read_bytes() if cls.wasm.is_file() else b""
        cls.wasm_tools = find_validator("wasm-tools")
        cls.wasmtime = find_validator("wasmtime")

    def test_shared_thunk_forces_once(self) -> None:
        """regression (+): ``diamondLazy`` forces exactly once at
        both opt levels with value ``841``."""
        for line in self.EXPECTED_LINES[:2]:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_suspension_noescape_refused(self) -> None:
        """negative (-): no-escape over thunk and over single-entry
        both fail closed."""
        for line in self.EXPECTED_LINES[2:4]:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)
        self.assertNotIn("UNEXPECTEDLY ACCEPTED", self.probe_out)
        self.assertNotIn("wrong refusal", self.probe_out)

    def test_probe_completes(self) -> None:
        """The probe runs end to end and emits the binary."""
        self.assertIn("PROBE-OK", self.probe_out)
        self.assertTrue(self.wasm.is_file(), msg="no bytes emitted")
        self.assertTrue(self.wasm.stat().st_size > 8)

    def test_wasm_tools_validate(self) -> None:
        """INV-QUAL-002: ``wasm-tools validate`` accepts the fixed
        bytes (honest SKIP when the validator is absent)."""
        if self.wasm_tools is None:
            self.skipTest("wasm-tools unavailable")
        proc = subprocess.run(
            [self.wasm_tools, "validate", "--features", "all",
             str(self.wasm)],
            capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         msg=f"validate failed:\n{proc.stderr[-2000:]}")

    def test_wasmtime_compile(self) -> None:
        """INV-QUAL-002: ``wasmtime compile`` accepts the fixed
        bytes (honest SKIP when the tool is absent)."""
        if self.wasmtime is None:
            self.skipTest("wasmtime unavailable")
        proc = subprocess.run(
            [self.wasmtime, "compile", str(self.wasm), "-o",
             str(self.work / "diamond6.cwasm")],
            capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         msg=f"compile failed:\n{proc.stderr[-2000:]}")


class Tier8WriterSubtestTests(unittest.TestCase):
    """The Tier-8 B3 full-gate class (writer, heap, canonical,
    Tier-6/7 B3) stays green with the fix."""

    def test_tier8_full_gates_still_pass(self) -> None:
        """Runs the committed Tier-8 writer-subtest class end to
        end and requires exit 0."""
        if PINNED_GHC is None:
            self.skipTest("no GHC 9.14 (gate build)")
        proc = subprocess.run(
            [sys.executable, "-m", "unittest",
             "tests.bench.test_mb_wasmgc_tier8_b3_triad"
             ".LiveFullGateNoRegressionTests"],
            cwd=REPO, capture_output=True, text=True,
            timeout=1750)
        self.assertEqual(
            proc.returncode, 0,
            msg="tier8 full gates failed:\n"
            + (proc.stdout or "")[-2000:]
            + (proc.stderr or "")[-2000:])


class FlagSprawlTests(unittest.TestCase):
    """negative (-): zero new flag surface from this slice."""

    def test_no_new_flags(self) -> None:
        """The mandated audit reports no problem referencing the
        touched files, and the diff adds no flag-surface tokens."""
        out = subprocess.run(
            [sys.executable, str(REPO / "scripts" / "audit_flag_sprawl.py"),
             "--check"],
            cwd=REPO, capture_output=True, text=True, timeout=120)
        report = (out.stdout or "") + (out.stderr or "")
        owned_names = [LOWER_SRC.name, Path(SELF).name]
        hits = [name for name in owned_names if name in report]
        self.assertEqual(hits, [],
                         msg=f"audit problems reference owned files: {hits}")
        flag_tokens = re.compile(r"ghcjvm\.|GHC_JVM_")
        found = []
        for path in (LOWER_SRC, REPO / SELF):
            for i, line in enumerate(
                    path.read_text(encoding="utf-8").splitlines(), 1):
                if "flag_tokens = re.compile" in line:
                    continue
                if flag_tokens.search(line):
                    found.append(f"{path.name}:{i}:{line.strip()}")
        self.assertEqual(found, [],
                         msg=f"flag surface in owned files: {found[:5]}")


if __name__ == "__main__":
    unittest.main()
