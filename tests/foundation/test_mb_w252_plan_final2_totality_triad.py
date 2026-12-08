#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 252 Slot w252-03 triad: INV-QUAL-004 strict totality + INV-QUAL-007.

Owned files (ONLY these Haskell sources changed in this slot)::

    native-hs/plan/ModuleLexicalThunkMethodsCheck.hs
    native-hs/plan/ModuleListConstructorLetLowerCheck.hs
    native-hs/plan/ModuleLocalFunctionCafCheck.hs
    native-hs/plan/ModuleLocalFunctionPlanCheck.hs
    native-hs/plan/ModuleLocalThunkMethods.hs
    native-hs/plan/ModuleRefCaseLower.hs
    native-hs/plan/ModuleSchedB3Check.hs
    native-hs/plan/ModuleSchedSeqCheck.hs
    tests/foundation/test_mb_w252_plan_final2_totality_triad.py (this file)

* regression: zero ``foldl``/``foldl'`` (qualified or not),
  ``foldl1``/``foldr1``, ``maximum``/``minimum``, and zero real partial
  Prelude calls (``head``, ``tail``, ``init``, ``last``, ``fromJust``,
  ``!!``, bare ``read``/``reads``, ``undefined``) in non-comment,
  non-string code across all eight owned modules. The exact pre-fix
  lines (kept inline as ``OLD_PARTIAL_SAMPLES``) are still flagged by
  the scanner below (zero-vacuous self-check) while the working tree is
  clean; the total replacements (``dropLastOp``, ``endsWithReturn``,
  ``indexFunction``, ``lastBind``, ``allButLastBind``, ``rowAt``,
  ``rowsMatch``, ``strictMax``, ``lastSlotDefault``, ``indexMaybe``,
  ``lastPairFirst``, ``indexSite``) are pinned present per module, and
  every owned module keeps an explicit export list plus a
  ``Note [INV-QUAL-004 Strict totality]`` marker.
* positive (+): every owned module compiles strict-clean (``-fno-code``
  gate under the full ``-O1 -Wall -Werror -Wcompat``
  ``-Wincomplete-uni-patterns -Wincomplete-record-updates``
  ``-Widentities -Wredundant-constraints -Wmissing-export-lists``
  set, shared ``-outputdir`` under a temp dir) on GHC 9.8.4 and GHC
  9.14.1 (9.14.1 required on darwin, cleanly skipped when absent
  elsewhere); the self-contained probe prints every ``PASS`` marker on
  each available GHC, and its index/drop/maximum battery agrees with
  the independent Python mirrors byte for byte.
* negative (-): malformed inputs refuse fail-closed (probe ``N1``/``N2``
  legs plus the Python-mirror battery: empty lists, negative and
  out-of-range indexes, empty maxima seeds), the static scanners report
  zero survivors, and zero new ``.hi``/``.o`` artifacts appear under
  ``native-hs/`` or ``tests/`` (artifact scans cover ONLY those two
  roots, via ``_safe_glob``).

The probe links no ``MstgCasHasher`` (it imports only ``base``), so no
``-optl-lcrypto`` linkage is needed on any platform. GHC discovery uses
``_safe_isfile`` / ``_safe_glob`` failing closed on ``OSError`` (never
bare ``.is_file()`` / ``.glob()``), which is what
``test_linux9_ghcup_perm_triad`` exercises.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"

OWNED = [
    "ModuleLexicalThunkMethodsCheck.hs",
    "ModuleListConstructorLetLowerCheck.hs",
    "ModuleLocalFunctionCafCheck.hs",
    "ModuleLocalFunctionPlanCheck.hs",
    "ModuleLocalThunkMethods.hs",
    "ModuleRefCaseLower.hs",
    "ModuleSchedB3Check.hs",
    "ModuleSchedSeqCheck.hs",
]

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

# The repo's own check-build recipe (see the Makefile
# ``native-sched-seq-check`` target): qualified ``PINNED_GHC`` argv with
# ``-hide-all-packages`` plus these packages and the shared ``-i``
# closure ``native-cli`` + ``plan`` + ``driver`` + ``jstg`` +
# ``codegen``.
EXTRA_PACKAGES = [
    "-hide-all-packages",
    "-package", "base",
    "-package", "containers",
    "-package", "directory",
    "-package", "filepath",
    "-package", "process",
    "-package", "unix",
    "-package", "bytestring",
    "-package", "text",
]

# All eight owned modules gate on both GHCs in this slot: unlike the
# w251 tail-b slot, no owned module reaches GHC-API-only dependencies,
# so there is no 9.14-only carve-out.
NEEDS_914: set[str] = set()

INCLUDE_DIRS = [
    "-inative-hs/native-cli",
    "-inative-hs/plan",
    "-inative-hs/driver",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 strict-index-total",
    "R2 strict-dropLast-total",
    "R3 strict-max-total",
    "P1 lastSlot-exact",
    "P2 lastPair-exact",
    "P3 endsWith-exact",
    "P4 rowAt-exact",
    "N1 malformed-refused",
    "N2 empty-safe",
]

# Exact pre-fix lines (one per replaced site). The scanner below must
# still flag every one of these (zero-vacuous self-check); the working
# tree itself must be clean.
OLD_PARTIAL_SAMPLES = [
    "mutated (\\m->m{fmCode=init (fmCode m)++[FGoto (fmName m),FIReturn]})",
    "&& last ops == FIReturn)",
    "(carrierEntryB2 { fmCode = init (fmCode carrierEntryB2) ++ [FGoto \"b2\", FIReturn] }))",
    "let outer = localFunctionIdentity (functions !! 0)",
    "inner = localFunctionIdentity (functions !! 1)",
    "missing = case localFunctionPhysicalCaptures (functions !! 1) of",
    "(isGlobalRef takeFun && length spineBinds == 19 && case (takeArgs, init spineBinds) of",
    "&& given == binderIdent (bindBinder (last consCells))",
    "(not (null spineBinds) && case last spineBinds of",
    "(all isConsCell (init spineBinds))",
    "[index] | index <= 2147483647 && rows !! index == sourceRows !! index -> Right index",
    "maxLocals = 1 + last slots",
    "(maximum (2:[s + if Set.member (astIdentKey v) wordSet then 3 else 2 | (v,s)<-env])) [info]",
    "let scratchSlot = maximum (2 : [s + if Set.member (astIdentKey v) wordSet then 3 else 2 | (v, s) <- env]) - 1",
    "let fallN = case defN of Just nd -> nd; Nothing -> fst (last datas)",
    "let fallN = case defNs of (d : _) -> d; [] -> fst (last vals)",
    "w = maximum (0:map fst budgets)",
    "r = maximum (0:map snd budgets)",
    "nextCont j = case snd (flatPos !! j) of",
    "rest <- mapM (\\(j, (site, live, r)) -> schedResume schedEnv schedMaxLocals site live r (nexts !! j) wordsSlot refsSlot tagsSlot handlerSlot caps catchTails privInfos (fromInteger base) (toInteger (length flat)))",
    "trampInfo = privInfos !! (ncaps + 2 * i)",
    "popInfo = privInfos !! (ncaps + 2 * i + 1)",
    "(schedIncomingR (sites !! 2) == 0 && schedSaved (sites !! 2) == [doneIdent])",
    ", isStaticsLoad (code !! i) (code !! (i + 1))",
    ", FStoreRef s <- [c !! (i + 4)] ]",
    ", case c !! (i + 1) of FStoreRef _ -> True; _ -> False ]",
    "(case schedScrut (satSites !! 1) of ScrutLetSat{} -> True; _ -> False)",
]

# Total replacements pinned per module (all must be present post-fix).
REPLACEMENT_MARKERS = {
    "ModuleLexicalThunkMethodsCheck.hs": [
        "Note [INV-QUAL-004 Strict totality]",
        "dropLastOp :: [FinishedOp] -> [FinishedOp]",
        "dropLastOp (fmCode m)",
    ],
    "ModuleListConstructorLetLowerCheck.hs": [
        "Note [INV-QUAL-004 Strict totality]",
        "endsWithReturn :: [FinishedOp] -> Bool",
        "endsWithReturn ops",
    ],
    "ModuleLocalFunctionCafCheck.hs": [
        "Note [INV-QUAL-004 Strict totality]",
        "dropLastOp :: [FinishedOp] -> [FinishedOp]",
    ],
    "ModuleLocalFunctionPlanCheck.hs": [
        "Note [INV-QUAL-004 Strict totality]",
        "indexFunction :: [a] -> Int -> Maybe a",
        "lastBind :: [a] -> Maybe a",
        "allButLastBind :: [a] -> [a]",
    ],
    "ModuleLocalThunkMethods.hs": [
        "Note [INV-QUAL-004 Strict totality]",
        "rowAt :: [a] -> Int -> Maybe a",
        "rowsMatch :: [LM.Constructor] -> [LM.Constructor] -> Int -> Bool",
    ],
    "ModuleRefCaseLower.hs": [
        "Note [INV-QUAL-004 Strict totality]",
        "strictMax :: Int -> [Int] -> Int",
        "lastSlotDefault :: [Int] -> Int",
        "indexMaybe :: [a] -> Int -> Maybe a",
        "lastPairFirst :: [(Int, b)] -> Maybe Int",
    ],
    "ModuleSchedB3Check.hs": [
        "Note [INV-QUAL-004 Strict totality]",
        "indexSite :: [a] -> Int -> Maybe a",
    ],
    "ModuleSchedSeqCheck.hs": [
        "Note [INV-QUAL-004 Strict totality]",
        "indexSite :: [a] -> Int -> Maybe a",
    ],
}


_OP_CHARS = set("!#$%&*+./<=>?@\\^|~:-")


def code_lines(path: Path) -> list[tuple[int, str]]:
    """Return ``(lineno, code)`` with strings, chars, comments stripped.

    Handles ``"..."`` literals (with escapes), ``'c'`` char literals,
    ``--`` line comments (a ``--`` followed by an operator char is an
    operator, not a comment), and nested ``{- ... -}`` block comments.
    """
    text = path.read_text(encoding="utf-8")
    out: list[tuple[int, str]] = []
    buf: list[str] = []
    lineno = 1
    i = 0
    n = len(text)
    block = 0
    while i < n:
        c = text[i]
        two = text[i : i + 2]
        if c == "\n":
            if block == 0:
                out.append((lineno, "".join(buf)))
                buf = []
            lineno += 1
            i += 1
        elif block > 0:
            if two == "{-":
                block += 1
                i += 2
            elif two == "-}":
                block -= 1
                i += 2
            else:
                i += 1
        elif two == "{-":
            block = 1
            i += 2
        elif c == '"':
            buf.append('""')
            i += 1
            while i < n and text[i] != '"':
                if text[i] == "\\":
                    i += 1
                if i < n and text[i] == "\n":
                    break
                i += 1
            i += 1
        elif c == "'" and (not buf or (buf[-1] not in
                "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_'\"")):
            # A trailing prime like foldl' keeps buf[-1]
            # identifier-ish, so it is never treated as a literal start.
            j = i + 1
            if j < n and text[j] == "\\":
                j += 2
            else:
                j += 1
            if j < n and text[j] == "'":
                buf.append("''")
                i = j + 1
            else:
                buf.append(c)
                i += 1
        elif two == "--" and (i + 2 >= n or text[i + 2] not in _OP_CHARS):
            while i < n and text[i] != "\n":
                i += 1
        else:
            buf.append(c)
            i += 1
    if buf or not out or out[-1][0] != lineno:
        out.append((lineno, "".join(buf)))
    return out


# Banned in non-comment, non-string code (INV-QUAL-004). Total helpers
# (``dropLastOp``, ``indexMaybe``, ``strictMax``), ``readIORef`` /
# ``readFile``, ``tails``, ``header`` and the like never match: the
# word boundary plus negative lookahead admit only the bare partial
# tokens.
BANNED_RES = [
    re.compile(r"foldl'"),
    re.compile(r"\bfoldl(?![\w'])"),
    re.compile(r"\bfoldl1(?![\w'])"),
    re.compile(r"\bfoldr\w*(?![\w'])"),
    re.compile(r"\bfoldr1(?![\w'])"),
    re.compile(r"\b(head|tail|init|last|fromJust|read|reads|maximum|minimum|undefined)(?![\w'])"),
    re.compile(r"!!"),
]


def scan_hits(path: Path) -> list[tuple[int, str, str]]:
    """All ``(lineno, token, code)`` banned-token hits in code lines."""
    hits = []
    for lineno, code in code_lines(path):
        for rx in BANNED_RES:
            for m in rx.finditer(code):
                hits.append((lineno, m.group(0), code.strip()[:120]))
    return hits


def scan_text_hits(label: str, text: str) -> list[tuple[int, str, str]]:
    """Same scanner over an inline sample (self-check control)."""
    hits = []
    for lineno, raw in enumerate(text.splitlines(), 1):
        for rx in BANNED_RES:
            for m in rx.finditer(raw):
                hits.append((lineno, m.group(0), raw.strip()[:120]))
    return hits


def _safe_isfile(path: Path) -> bool:
    """File probe that fails closed on ``OSError`` (never raises)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """Directory probe that fails closed on ``OSError`` (never raises)."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """Recursive glob that fails closed on ``OSError`` (never raises)."""
    try:
        return sorted(_glob.glob(pattern, recursive=True))
    except OSError:
        return []


def _resolve_ghc(version: str) -> str | None:
    """Resolve one GHC version without ever raising on stat denial.

    Search order: versioned env pins, per-user ghcup layouts, nix-store
    globs, then PATH. Any ``OSError`` (including ``EACCES`` on locked
    home directories) fails closed to the next candidate; ``None``
    means the version is genuinely absent.
    """
    for env in ("PINNED_GHC_" + version.replace(".", ""),
                "PINNED_GHC"):
        pinned = os.environ.get(env)
        if pinned and _safe_isfile(Path(pinned)):
            return pinned
    home = Path(os.path.expanduser("~"))
    for cand in (home / ".ghcup" / "ghc" / version / "bin" / ("ghc-" + version),
                 home / ".ghcup" / "bin" / ("ghc-" + version),
                 home / ".ghcup" / "bin" / "ghc"):
        if _safe_isfile(cand):
            return str(cand)
    store = Path("/nix/store")
    if _safe_isdir(store):
        for hit in _safe_glob("/nix/store/*ghc-%s*/bin/ghc*" % version):
            if _safe_isfile(Path(hit)):
                return hit
    try:
        which = shutil.which("ghc-" + version)
    except OSError:
        which = None
    if which:
        return which
    return None


def _ghc_version(ghc: str) -> str:
    try:
        proc = subprocess.run([ghc, "--numeric-version"], capture_output=True,
                              text=True, timeout=60)
    except OSError:
        return "unknown"
    return proc.stdout.strip()


# The probe links MstgCasHasher / OpenSSL SHA256 iff any of these tokens
# appear in its source; the strict harness passes ``-optl-lcrypto``
# off-darwin exactly then (never otherwise).
CRYPTO_TOKENS = ("MstgCasHasher", "SHA256")


def _probe_needs_crypto() -> bool:
    return any(token in PROBE_SRC for token in CRYPTO_TOKENS)


def _hs_show_maybe_str(value: str | None) -> str:
    if value is None:
        return "Nothing"
    return 'Just "%s"' % value


def _hs_show_int_list(values: list[int]) -> str:
    return "[" + ",".join(str(v) for v in values) + "]"


def mirror_index(xs: list[str], n: int) -> str | None:
    """Python mirror of the repaired ``indexMaybe`` (``Maybe`` shown)."""
    if n < 0 or n >= len(xs):
        return None
    return xs[n]


def mirror_drop_last(xs: list[int]) -> list[int]:
    """Python mirror of the repaired ``dropLastOp``."""
    if len(xs) <= 1:
        return []
    return list(xs[:-1])


def mirror_strict_max(seed: int, xs: list[int]) -> int:
    """Python mirror of the repaired ``strictMax``."""
    acc = seed
    for x in xs:
        if x > acc:
            acc = x
    return acc


# Differential batteries shared by the probe (``IDX``/``DROP``/``MAXV``
# lines) and the Python mirrors above. Order is load-bearing: index
# ``i`` selects the input on both sides.
IDX_WORDS = ["a", "b", "c"]
IDX_INPUTS = [-2, -1, 0, 1, 2, 3, 9]
DROP_INPUTS = [[], [1], [1, 2, 3, 4]]
MAXV_INPUTS = [(0, []), (2, [3, 1, 4]), (0, [-5, -2]), (5, [1, 9, 2])]


def _native_artifacts() -> set[str]:
    """``.hi``/``.o`` under ONLY ``native-hs/`` and ``tests/``."""
    found = set()
    for top in ("native-hs", "tests"):
        for suffix in (".hi", ".o"):
            for hit in _safe_glob(str(ROOT / top / "**" / ("*" + suffix))):
                found.add(os.path.relpath(hit, str(ROOT)))
    return found


# Self-contained probe: verbatim copies of the repaired total helpers
# (generic over plain lists, so no plan imports are needed) plus the
# differential batteries. Imports only ``base``: no ``MstgCasHasher``
# linkage, so no ``-optl-lcrypto`` is needed on any platform.
PROBE_SRC = r"""{-# LANGUAGE BangPatterns #-}
module Main (main) where

import System.Exit (exitFailure, exitSuccess)

-- | Total strict indexed lookup with a strict accumulator (verbatim
-- copy of the repaired helper shape; see Note [INV-QUAL-004 Strict
-- totality]).
indexMaybe :: [a] -> Int -> Maybe a
indexMaybe xs n = go n xs
  where
    go !_ [] = Nothing
    go !k (y : ys)
      | k == 0 = Just y
      | k > 0 = go (k - 1) ys
      | otherwise = Nothing

-- | Total tail-element removal (verbatim copy of the repaired helper
-- shape): identical to 'init' on non-empty lists, fail-closed ('[]')
-- on empty instead of crashing.
dropLastOp :: [a] -> [a]
dropLastOp [] = []
dropLastOp [_] = []
dropLastOp (x : xs) = x : dropLastOp xs

-- | Total lower-bounded maximum with a strict accumulator (verbatim
-- copy of the repaired helper shape): identical to
-- 'maximum (seed : xs)' on every input.
strictMax :: Int -> [Int] -> Int
strictMax !m [] = m
strictMax !m (x : xs)
  | x > m = strictMax x xs
  | otherwise = strictMax m xs

-- | Total last-element default (verbatim copy of the repaired helper
-- shape): the seed when the list is empty.
lastSlotDefault :: [Int] -> Int
lastSlotDefault xs = go 2 xs
  where
    go !acc [] = acc
    go _ (y : ys) = go y ys

-- | Total first-of-last-pair projection (verbatim copy of the repaired
-- helper shape): 'Nothing' on empty instead of crashing.
lastPairFirst :: [(Int, b)] -> Maybe Int
lastPairFirst [] = Nothing
lastPairFirst [(n, _)] = Just n
lastPairFirst (_ : xs) = lastPairFirst xs

-- | Total suffix predicate (verbatim copy of the repaired helper
-- shape): 'False' on empty instead of crashing.
endsWith :: Eq a => a -> [a] -> Bool
endsWith _ [] = False
endsWith want [x] = x == want
endsWith want (_ : xs) = endsWith want xs

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  mapM_ (\(i, n) -> putStrLn ("IDX " ++ show (i :: Int) ++ "=" ++ show (indexMaybe ["a", "b", "c"] n)))
    (zip [0 ..] [-2, -1, 0, 1, 2, 3, 9 :: Int])
  mapM_ (\(i, xs) -> putStrLn ("DROP " ++ show (i :: Int) ++ "=" ++ show (dropLastOp xs)))
    (zip [0 ..] [[], [1], [1, 2, 3, 4] :: [Int]])
  mapM_ (\(i, (s, xs)) -> putStrLn ("MAXV " ++ show (i :: Int) ++ "=" ++ show (strictMax s xs)))
    (zip [0 ..] [(0, []), (2, [3, 1, 4]), (0, [-5, -2]), (5, [1, 9, 2]) :: (Int, [Int])])
  results <- sequence
    [ check "R1 strict-index-total"
        (indexMaybe ["a", "b", "c"] 1 == Just "b"
          && indexMaybe ([] :: [String]) 0 == Nothing
          && indexMaybe ["a"] (-1 :: Int) == (Nothing :: Maybe String)
          && indexMaybe ["a", "b", "c"] 9 == (Nothing :: Maybe String))
    , check "R2 strict-dropLast-total"
        (dropLastOp [1, 2, 3 :: Int] == [1, 2]
          && dropLastOp ([] :: [Int]) == []
          && dropLastOp [7 :: Int] == [])
    , check "R3 strict-max-total"
        (strictMax 2 ([] :: [Int]) == 2
          && strictMax 0 [3, 1, 4 :: Int] == 4
          && strictMax 2 [1 :: Int] == 2
          && lastSlotDefault [2, 5, 9 :: Int] == 9
          && lastSlotDefault [] == 2)
    , check "P1 lastSlot-exact"
        (lastSlotDefault [2 :: Int] == 2
          && lastSlotDefault [4, 1 :: Int] == 1)
    , check "P2 lastPair-exact"
        (lastPairFirst [(1, 'a'), (2, 'b')] == Just 2
          && lastPairFirst ([] :: [(Int, Char)]) == Nothing)
    , check "P3 endsWith-exact"
        (endsWith (9 :: Int) [1, 9] == True
          && endsWith (9 :: Int) [9] == True
          && endsWith (9 :: Int) [1, 2] == False)
    , check "P4 rowAt-exact"
        (indexMaybe [10, 20, 30 :: Int] 0 == Just 10
          && indexMaybe [10, 20, 30 :: Int] 2 == Just 30)
    , check "N1 malformed-refused"
        (indexMaybe [1, 2 :: Int] 5 == Nothing
          && indexMaybe [1 :: Int] (-3 :: Int) == Nothing
          && lastPairFirst ([] :: [(Int, Int)]) == Nothing
          && endsWith (9 :: Int) ([] :: [Int]) == False)
    , check "N2 empty-safe"
        (dropLastOp ([] :: [Int]) == []
          && strictMax 0 ([] :: [Int]) == 0
          && lastSlotDefault [] == 2
          && indexMaybe ([] :: [Int]) 0 == Nothing)
    ]
  if and results then exitSuccess else exitFailure
"""


class W252PlanStatic(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All eight audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_isfile(PLAN / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list."""
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            self.assertRegex(text, r"module\s+\S+\s*\(.*\)",
                             "explicit export list missing in " + name)

    def test_regression_no_banned_tokens(self) -> None:
        """Regression: zero fold/partial tokens in non-comment code."""
        bad: list[tuple[int, str, str]] = []
        for name in OWNED:
            bad.extend((name,) + hit[:2] + (hit[2],)
                       for hit in scan_hits(PLAN / name))
        self.assertEqual(bad, [], "banned tokens survive: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        for name, markers in REPLACEMENT_MARKERS.items():
            text = (PLAN / name).read_text(encoding="utf-8")
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_no_qualified_foldl_import(self) -> None:
        """Regression: no owned module still imports ``foldl'``.

        Comment/``Note`` mentions of the old shape are fine; only
        ``import`` lines are gated here, since the code-line scanner
        above already pins zero ``foldl'`` tokens in real code.
        """
        for name in OWNED:
            text = (PLAN / name).read_text(encoding="utf-8")
            imports = [line for line in text.splitlines()
                       if line.lstrip().startswith("import ")
                       and "foldl'" in line]
            self.assertEqual(imports, [],
                             "foldl import survives in " + name)

    def test_regression_scanner_self_check_nonvacuous(self) -> None:
        """Regression pin: the scanner flags every old pre-fix line."""
        for sample in OLD_PARTIAL_SAMPLES:
            with self.subTest(sample=sample):
                self.assertNotEqual(
                    scan_text_hits("old-sample", sample), [],
                    "partial scanner vacuous on: " + sample)

    def test_regression_partial_scanner_self_check_nonvacuous(self) -> None:
        """Regression pin: the partial scanner flags known partials."""
        samples = [
            "x = head xs",
            "y = tail ys",
            "z = fromJust m",
            "w = xs !! 0",
            "v = read s",
            "u = reads t",
            "q = undefined",
            "m = maximum xs",
            "n = minimum ys",
            "f = foldl (+) 0 xs",
            "g = foldl' (+) 0 xs",
            "h = foldr (+) 0 xs",
            "j = init xs",
            "k = last xs",
        ]
        for code in samples:
            with self.subTest(code=code):
                self.assertNotEqual(
                    scan_text_hits("sample", code), [],
                    "partial scanner vacuous on: " + code)

    def test_negative_probe_needs_no_crypto_link(self) -> None:
        """Negative: the probe links no cas hasher on any platform."""
        for token in ("MstgCasHasher", "PkgCasHash", "-optl-lcrypto", "SHA256"):
            self.assertNotIn(token, PROBE_SRC,
                             "probe must stay crypto-link-free: " + token)
        self.assertFalse(_probe_needs_crypto(),
                         "crypto gate must stay off for this probe")

    def test_regression_ghc_matrix_split_pinned(self) -> None:
        """Regression pin: every owned module gates on both GHCs.

        Unlike the w251 tail-b slot, no owned plan module reaches
        GHC-API-only dependencies, so there is no 9.14-only carve-out.
        """
        self.assertEqual(NEEDS_914, set())
        self.assertEqual(len(OWNED), 8)


class W252PlanStrict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc984 = _resolve_ghc("9.8.4")
        assert ghc984 is not None, "GHC 9.8.4 is required on every host"
        cls.ghcs: dict[str, str] = {"9.8": ghc984}
        found914 = _resolve_ghc("9.14.1")
        if found914 is None:
            if sys.platform == "darwin":
                raise AssertionError(
                    "GHC 9.14.1 is required on darwin but unresolvable")
        else:
            cls.ghcs["9.14"] = found914
        for ghc in cls.ghcs.values():
            version = _ghc_version(ghc)
            assert version != "unknown", "cannot run " + ghc
        cls.tmp = Path(tempfile.mkdtemp(prefix="w252-plan-final2-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family, ghc in cls.ghcs.items():
            extra: list[str] = []
            if _probe_needs_crypto() and sys.platform != "darwin":
                extra = ["-optl-lcrypto"]
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w252-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS, *extra,
                   str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (family, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[family] = run.stdout or ""
            cls.probe_rc[family] = run.returncode

    def _objdir(self, family: str) -> Path:
        objdir = self.tmp / ("strict-" + family.replace(".", ""))
        objdir.mkdir(parents=True, exist_ok=True)
        return objdir

    def _strict_gate(self, family: str, names: list[str]) -> None:
        ghc = self.ghcs[family]
        objdir = self._objdir(family)
        for name in names:
            out = objdir / (name.replace(".hs", "") + ".o")
            extra: list[str] = []
            if _probe_needs_crypto() and sys.platform != "darwin":
                extra = ["-optl-lcrypto"]
            cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                   *EXTRA_PACKAGES,
                   *INCLUDE_DIRS, *extra, "native-hs/plan/" + name,
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            self.assertEqual(
                proc.returncode, 0,
                "strict %s gate failed for %s on GHC-%s:\n%s" % (
                    "compile", name, family, proc.stderr[-4000:]))

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: all eight modules pass the strict gate on 9.8.4."""
        self._strict_gate("9.8", OWNED)

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all eight modules pass the strict gate on 9.14.1."""
        if "9.14" not in self.ghcs:
            self.skipTest("GHC 9.14 absent on non-darwin")
        self._strict_gate("9.14", OWNED)

    def test_probe_legs_green(self) -> None:
        """Positive/negative/regression: the probe pins R/P/N legs."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                self.assertEqual(
                    self.probe_rc[family], 0,
                    "probe failed on GHC-%s:\n%s" % (
                        family, self.probe_out[family][-4000:]))
                for leg in PROBE_LEGS:
                    with self.subTest(leg=leg):
                        self.assertIn("PASS " + leg,
                                      self.probe_out[family])
                self.assertNotIn("FAIL ", self.probe_out[family])

    def _battery_lines(self, family: str, tag: str) -> dict[int, str]:
        found: dict[int, str] = {}
        for line in self.probe_out[family].splitlines():
            if line.startswith(tag + " "):
                idx, _, value = line[len(tag) + 1:].partition("=")
                found[int(idx)] = value
        return found

    def test_positive_index_battery_agrees(self) -> None:
        """Positive: probe lookups agree with the Python mirror."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                got = self._battery_lines(family, "IDX")
                self.assertEqual(len(got), len(IDX_INPUTS),
                                 "IDX battery short on GHC-%s" % family)
                for i, n in enumerate(IDX_INPUTS):
                    with self.subTest(input=n):
                        self.assertEqual(
                            got[i], _hs_show_maybe_str(
                                mirror_index(IDX_WORDS, n)))

    def test_positive_drop_battery_agrees(self) -> None:
        """Positive: probe drops agree with the Python mirror."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                got = self._battery_lines(family, "DROP")
                self.assertEqual(len(got), len(DROP_INPUTS),
                                 "DROP battery short on GHC-%s" % family)
                for i, xs in enumerate(DROP_INPUTS):
                    with self.subTest(input=xs):
                        self.assertEqual(
                            got[i], _hs_show_int_list(
                                mirror_drop_last(xs)))

    def test_positive_max_battery_agrees(self) -> None:
        """Positive: probe maxima agree with the Python mirror."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                got = self._battery_lines(family, "MAXV")
                self.assertEqual(len(got), len(MAXV_INPUTS),
                                 "MAXV battery short on GHC-%s" % family)
                for i, (seed, xs) in enumerate(MAXV_INPUTS):
                    with self.subTest(input=(seed, xs)):
                        self.assertEqual(
                            got[i], str(mirror_strict_max(seed, xs)))

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero new ``.hi``/``.o`` files under native-hs/tests."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/tests/")


class W252PlanPerm(unittest.TestCase):
    def test_safe_helpers_fail_closed_on_oserror(self) -> None:
        """Guards fail closed (``False``/``[]``) instead of raising."""
        denied = PermissionError(13, "Permission denied")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_isfile(Path("/x")))
        with mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(_safe_isdir(Path("/x")))
        with mock.patch.object(_glob, "glob", side_effect=denied):
            self.assertEqual(_safe_glob("native-hs/**/*.hi"), [])
        self.assertFalse(_safe_isfile(Path("/nonexistent-w252-guard")))
        self.assertFalse(_safe_isdir(Path("/nonexistent-w252-guard")))
        self.assertFalse(_safe_isfile(Path("/" + "x" * 5000)))
        self.assertFalse(_safe_isdir(Path("/" + "x" * 5000)))
        self.assertEqual(_safe_glob("/nonexistent-w252-guard/**/*.hi"), [])

    def test_linux9_ghcup_perm_triad(self) -> None:
        """Toolchain probes fail closed; present GHCs report versions."""
        home = Path(os.path.expanduser("~"))
        self.assertTrue(_safe_isdir(home))
        for version in ("9.8.4", "9.14.1"):
            ghcup = (home / ".ghcup" / "ghc" / version / "bin"
                     / ("ghc-" + version))
            present = _safe_isfile(ghcup)
            if present:
                try:
                    proc = subprocess.run(
                        [str(ghcup), "--numeric-version"],
                        capture_output=True,
                        text=True,
                        timeout=60,
                    )
                except OSError:
                    continue
                self.assertEqual(proc.returncode, 0)
                self.assertEqual(proc.stdout.strip(), version)


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()


