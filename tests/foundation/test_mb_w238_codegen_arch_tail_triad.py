#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""P0 codegen totality triad: PPC64/S390x/RV64/ARM64/PureCompiler (w238).

Defect (fixed in this slice, INV-QUAL-004):

* ``native-hs/codegen/MstgToRv64Atoms.hs`` threaded every builder
  update through lazy ``foldl`` (8 sites: call-arg/apply-arg/tuple-lane
  restores, tuple binds, payload stores, function-arg spills, entry
  zeroing, constructor staging), building one thunk per element.
  The constructor-staging site additionally ranged over
  ``[0 .. length args - 1]``; it now uses the visibly-total
  ``take (length args) [0 ..]`` spelling (identical indices on every
  input).
* ``native-hs/codegen/Ppc64Elf64Writer.hs`` sized ``.got`` with the
  partial ``maximum [off + 8 | ...]`` at two sites
  (``emitPpc64DynObj`` / ``emitPpc64DynObjIFunc``).

Fix (same two owned files; the other eight owned files audit clean
and are unchanged):

* ``foldStrictB3``: total strict left fold (accumulator forced at
  every step; see Note [B3 Rv64 strict total folds]); all 8 sites
  use it, and the staging range is
  ``take (length args) [(0 :: Int) ..]`` (``[]`` for zero fields,
  identical for ``n >= 1``).
* ``gotMaxEndB3``: total explicit recursion (``0`` on ``[]``,
  identical maxima on non-empty; see Note [B3 Arch Elf Perf]).

Triad layout (INV-QUAL-007), pinned to pre-fix ancestor
``9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d`` (never ``HEAD``):

* regression: the ancestor carries the exact defect patterns while
  the worktree is clean; the probe pins the zero-field range identity
  and the strict-fold/got-size identities;
* positive (+): total helpers and neighboring total lookups behave
  on valid inputs (dedup, selector/index lookups, ULEB roundtrip);
* negative (-): out-of-range indices, empty images, oversized
  selectors, and the empty ``.got`` case all refuse closed.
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

# Pre-fix ancestor pin (never HEAD: the worktree under test carries
# the fix, so HEAD content must differ from this commit).
ANCESTOR = "9d51e9bd6a4c41dcaf7138e28a61786c4522ef0d"

OWNED = [
    "native-hs/codegen/Ppc64SimOracle.hs",
    "native-hs/codegen/Ppc64Elf64Writer.hs",
    "native-hs/codegen/S390xSimOracle.hs",
    "native-hs/codegen/MstgToRv64Atoms.hs",
    "native-hs/codegen/Arm64MstgCodegen.hs",
    "native-hs/codegen/ImageWriterDwarfDebug.hs",
    "native-hs/codegen/StockTestsuiteHc.hs",
    "native-hs/codegen/PureSourceToJar.hs",
    "native-hs/codegen/PureCompilerMain.hs",
    "native-hs/codegen/PureCompilerDaemon.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]

# Banned outside comments/string literals: partial Prelude calls,
# partial list extrema, bare Read, (!!), lazy foldl, error.
BANNED = [
    r"\bhead\b", r"\btail\b", r"\binit\b", r"\blast\b",
    r"\bfromJust\b", r"\bundefined\b",
    r"\bmaximum\b", r"\bminimum\b", r"\bread\b",
    r"!!", r"\bfoldl\b(?!')", r"\berror\b",
]

REGRESSION_LINES = (
    "PASS regression/foldStrict-sums-1to100000",
    "PASS regression/foldStrict-empty-is-identity",
    "PASS regression/zero-field-range-is-empty",
    "PASS regression/gotMaxEnd-empty-is-zero",
    "PASS regression/gotMaxEnd-takes-highest-end",
)

POSITIVE_LINES = (
    "PASS positive/nubOrd-first-wins",
    "PASS positive/sortNub-ascending-unique",
    "PASS positive/nubLast-last-wins",
    "PASS positive/selector-zero-accepts",
    "PASS positive/indexReg-zero-total",
    "PASS positive/uleb128-roundtrip",
)

NEGATIVE_LINES = (
    "PASS negative/selector-underflow-refuses",
    "PASS negative/selector-huge-refuses",
    "PASS negative/indexReg-oob-refuses",
    "PASS negative/assembleText-empty-refuses",
    "PASS negative/emitPpc64Obj-empty-refuses",
)

PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w238 probe: strict total folds, total GOT sizing, fail-closed edges.
module Main (main) where

import Data.Word (Word64)
import System.Exit (exitFailure, exitSuccess)

import MstgToRv64Atoms
  ( checkSelectorIndex
  , foldStrictB3
  , indexReg
  , argRegs
  , nubLastB3
  , nubOrdB3
  , sortNubB3
  )
import Ppc64Elf64Writer
  ( GotKind (..)
  , assembleText
  , emitPpc64Obj
  , getULEB
  , gotMaxEndB3
  , uleb128
  )

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> return True
check name False = putStrLn ("FAIL " ++ name) >> return False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

main :: IO ()
main = do
  results <- sequence
    [ check "regression/foldStrict-sums-1to100000"
        (foldStrictB3 (+) (0 :: Int) [1 .. 100000] == 5000050000)
    , check "regression/foldStrict-empty-is-identity"
        (foldStrictB3 (+) (0 :: Int) [] == 0)
    , check "regression/zero-field-range-is-empty"
        (take (length ([] :: [Int])) [(0 :: Int) ..] == []
          && ([0 .. length ([] :: [Int]) - 1] :: [Int]) == [])
    , check "regression/gotMaxEnd-empty-is-zero"
        (gotMaxEndB3 [] == 0)
    , check "regression/gotMaxEnd-takes-highest-end"
        (gotMaxEndB3 [("a", 0, GotRelative 0), ("b", 16, GotRelative 0), ("c", 8, GotJump "x")] == 24)
    , check "positive/nubOrd-first-wins"
        (nubOrdB3 ([3, 1, 2, 1, 3] :: [Int]) == [3, 1, 2])
    , check "positive/sortNub-ascending-unique"
        (sortNubB3 ([3, 1, 2, 1] :: [Int]) == [1, 2, 3])
    , check "positive/nubLast-last-wins"
        (nubLastB3 ([3, 1, 2, 1, 3] :: [Int]) == [2, 1, 3])
    , check "positive/selector-zero-accepts"
        (checkSelectorIndex 0 == Right 0)
    , check "positive/indexReg-zero-total"
        (case indexReg "probe" argRegs 0 of Right _ -> True; Left _ -> False)
    , check "positive/uleb128-roundtrip"
        (getULEB (uleb128 300) == Right (300 :: Word64, []))
    , check "negative/selector-underflow-refuses"
        (isLeft (checkSelectorIndex (-1)))
    , check "negative/selector-huge-refuses"
        (isLeft (checkSelectorIndex 100000))
    , check "negative/indexReg-oob-refuses"
        (isLeft (indexReg "probe" argRegs 8))
    , check "negative/assembleText-empty-refuses"
        (isLeft (assembleText []))
    , check "negative/emitPpc64Obj-empty-refuses"
        (isLeft (emitPpc64Obj [] [] []))
    ]
  if and results then exitSuccess else exitFailure
"""


def _strip_hs(text: str) -> str:
    """Drop ``--`` comments and string/char literals (code stays)."""
    out: list[str] = []
    for line in text.splitlines():
        buf: list[str] = []
        i = 0
        in_str = False
        in_chr = False
        while i < len(line):
            c = line[i]
            if in_str:
                if c == "\\":
                    i += 2
                    continue
                if c == '"':
                    in_str = False
                i += 1
                continue
            if in_chr:
                if c == "\\":
                    i += 2
                    continue
                if c == "'":
                    in_chr = False
                i += 1
                continue
            if c == '"':
                in_str = True
                i += 1
                continue
            if c == "'" and i + 2 < len(line) and line[i + 2] == "'":
                i += 3
                continue
            if c == "-" and i + 1 < len(line) and line[i + 1] == "-":
                break
            buf.append(c)
            i += 1
        out.append("".join(buf))
    return "\n".join(out)


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _resolve_ghc(name: str) -> str | None:
    candidates = [
        shutil.which(name),
        os.path.expanduser(f"~/.ghcup/bin/{name}"),
    ]
    for cand in candidates:
        if cand and _safe_is_file(Path(cand)) and os.access(cand, os.X_OK):
            return cand
    return None


def _include_flags() -> list[str]:
    return [f"-i{d}" for d in sorted((ROOT / "native-hs").iterdir())
            if d.is_dir()]


def _strict_compile(ghc: str, tmp: Path) -> subprocess.CompletedProcess[str]:
    objdir = tmp / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    return subprocess.run(
        [ghc, "--make", "-fno-code", *STRICT_FLAGS, *_include_flags(),
         *(str(ROOT / f) for f in OWNED),
         "-outputdir", str(objdir), "-hidir", str(objdir),
         "-odir", str(objdir), "-stubdir", str(objdir)],
        capture_output=True, text=True, timeout=1200, cwd=str(ROOT),
    )


def _build_probe(ghc: str, tmp: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    tmp.mkdir(parents=True, exist_ok=True)
    src = tmp / "MbW238Probe.hs"
    src.write_text(PROBE, encoding="utf-8")
    objdir = tmp / "probe-obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = tmp / "probe"
    build = subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS, *_include_flags(),
         str(src), "-outputdir", str(objdir), "-o", str(binary)],
        capture_output=True, text=True, timeout=1200, cwd=str(ROOT),
    )
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=300,
    )
    return build, run


def _git_show(commit: str, rel: str) -> str:
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "show", f"{commit}:{rel}"],
        capture_output=True, text=True, timeout=60,
    )
    assert proc.returncode == 0, f"git show {commit}:{rel} failed"
    return proc.stdout


class MbW238CodegenArchTailTriad(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        # GHC 9.8.4 is the required baseline (the class errors when it is
        # absent); GHC 9.14.1 is optional (its strict leg skips with
        # "GHC 9.14.1 unavailable on this host").
        cls.ghc984 = _resolve_ghc("ghc-9.8.4")
        cls.ghc9141 = _resolve_ghc("ghc-9.14.1")
        assert cls.ghc984 is not None, "ghc-9.8.4 not found (PATH/~/.ghcup/bin)"
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        cls.strict984 = _strict_compile(cls.ghc984, tmp / "s984")
        cls.strict9141 = (_strict_compile(cls.ghc9141, tmp / "s9141")
                          if cls.ghc9141 is not None else None)
        cls.probe_build, cls.probe_run = _build_probe(cls.ghc984, tmp / "p")
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    # -- static guard: zero partials / lazy folds in owned code ----

    def test_static_guard_zero_partials(self) -> None:
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            code = _strip_hs(text)
            with self.subTest(file=rel):
                for pat in BANNED:
                    self.assertIsNone(
                        re.search(pat, code),
                        msg=f"{rel}: banned pattern {pat!r} in code",
                    )

    def test_static_guard_no_leaked_build_products(self) -> None:
        leaked: list[str] = []
        for base in (ROOT / "native-hs", ROOT / "tests"):
            for p in base.rglob("*"):
                if p.suffix in (".hi", ".o", ".dyn_hi", ".dyn_o",
                                ".p_hi", ".p_o"):
                    leaked.append(str(p.relative_to(ROOT)))
        self.assertEqual(leaked, [])

    def test_fix_notes_present(self) -> None:
        mstg = (ROOT / "native-hs/codegen/MstgToRv64Atoms.hs").read_text(
            encoding="utf-8")
        self.assertIn("Note [B3 Rv64 strict total folds]", mstg)
        self.assertIn("foldStrictB3", mstg)
        self.assertGreaterEqual(
            mstg.count("See Note [B3 Rv64 strict total folds]"), 8)
        writer = (ROOT / "native-hs/codegen/Ppc64Elf64Writer.hs").read_text(
            encoding="utf-8")
        self.assertIn("gotMaxEndB3", writer)
        self.assertIn("Note [B3 Arch Elf Perf]", writer)

    # -- regression: ancestor carried the defects, worktree is clean -

    def test_ancestor_pins_prefix_defects(self) -> None:
        mstg_old = _git_show(
            ANCESTOR, "native-hs/codegen/MstgToRv64Atoms.hs")
        self.assertGreaterEqual(
            len(re.findall(r"\bfoldl\b(?!')", _strip_hs(mstg_old))), 8)
        self.assertIn("[0 .. length args - 1]", mstg_old)
        writer_old = _git_show(
            ANCESTOR, "native-hs/codegen/Ppc64Elf64Writer.hs")
        self.assertEqual(
            writer_old.count("maximum [off + 8"), 2)
        mstg_new = (ROOT / "native-hs/codegen/MstgToRv64Atoms.hs").read_text(
            encoding="utf-8")
        self.assertNotIn("[0 .. length args - 1]", _strip_hs(mstg_new))
        writer_new = (
            ROOT / "native-hs/codegen/Ppc64Elf64Writer.hs").read_text(
            encoding="utf-8")
        self.assertNotIn("maximum [off + 8", _strip_hs(writer_new))

    # -- live strict compilation under both GHCs -------------------

    def test_strict_compile_ghc_984(self) -> None:
        self.assertEqual(
            self.strict984.returncode, 0,
            msg="ghc-9.8.4 strict build failed:\n"
            + (self.strict984.stdout + self.strict984.stderr)[-4000:],
        )

    def test_ghc9141_present_or_skip(self) -> None:
        """GHC 9.14.1 is optional: skip exactly its legs when absent."""
        if self.ghc9141 is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")

    def test_strict_compile_ghc_9141(self) -> None:
        if self.strict9141 is None:
            raise unittest.SkipTest("GHC 9.14.1 unavailable on this host")
        self.assertEqual(
            self.strict9141.returncode, 0,
            msg="ghc-9.14.1 strict build failed:\n"
            + (self.strict9141.stdout + self.strict9141.stderr)[-4000:],
        )

    # -- probe: build clean, run green -----------------------------

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed:\n"
            + (self.probe_build.stdout + self.probe_build.stderr)[-4000:],
        )

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg="probe failed:\n" + self.probe_out[-4000:],
        )
        self.assertNotIn("FAIL ", self.probe_out)

    def test_regression_lines(self) -> None:
        for line in REGRESSION_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_positive_lines(self) -> None:
        for line in POSITIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)

    def test_negative_lines_fail_closed(self) -> None:
        for line in NEGATIVE_LINES:
            with self.subTest(line=line):
                self.assertIn(line, self.probe_out)


if __name__ == "__main__":
    unittest.main()
