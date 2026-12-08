#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 251 Slot w251-03 triad: INV-QUAL-004 strict totality + INV-QUAL-007.

Owned files (ONLY these Haskell sources changed in this slot)::

    native-hs/mstg/MstgR5ProjProbe.hs
    native-hs/mstg/MstgR6CollapseProbe.hs
    native-hs/mstg/PerfNativeMstgDriverB3Check.hs
    native-hs/mstg/PerfNativeMstgEvalAbiB3Check.hs
    native-hs/mstg/PerfNativeMstgProbesB3Check.hs
    native-hs/mstg/PerfNativePkgcasSlicesB3Check.hs
    native-hs/mstg/PerfNativePureThMstgB3Check.hs
    native-hs/mstg/PkgCasCheck.hs
    native-hs/mstg/PkgCasSlice10Check.hs
    native-hs/mstg/PureThCheck.hs
    native-hs/mstg/UnifiedMstgDriverCheck.hs
    tests/foundation/test_unified_w251_mstg_tail_b_totality_triad.py (this file)

* regression: zero ``foldl``/``foldl'`` (qualified or not), zero
  ``foldr``/``foldr1``, and zero real partial Prelude calls (``head``,
  ``tail``, ``init``, ``last``, ``fromJust``, ``!!``, bare
  ``read``/``reads``, ``maximum``/``minimum``, ``undefined``) in
  non-comment, non-string code across all eleven owned modules. The
  exact pre-fix lines (kept inline as ``OLD_FOLD_SAMPLES``) are still
  flagged by the scanner below (zero-vacuous self-check) while the
  working tree is clean; the total replacements (``foldStrict``,
  ``goFNV``, ``keepLast``, ``goInsert``, ``goDeep``, ``endBrackets``,
  ``goPatch``, ``strictMax``, ``goNub``, ``parseJsonInt``) are pinned
  present per module, and every owned module keeps an explicit
  ``module Main (main)`` export list.
* positive (+): every owned module compiles strict-clean (``-fno-code``
  gate under the full ``-O1 -Wall -Werror -Wcompat``
  ``-Wincomplete-uni-patterns -Wincomplete-record-updates``
  ``-Widentities -Wredundant-constraints -Wmissing-export-lists``
  set plus ``-package ghc`` per the repo's own check-build recipe,
  shared ``-outputdir`` under a temp dir) on GHC 9.8.4 and GHC
  9.14.1 (9.14.1 required on darwin, cleanly skipped when absent
  elsewhere), except ``UnifiedMstgDriverCheck``, which gates on 9.14
  only: its transitive ``RealGhcHi`` dependency (via
  ``UnifiedGhcdDaemon``, pristine at HEAD) imports GHC 9.14-only API
  with no version guards; the self-contained probe prints every
  ``PASS`` marker on each available GHC, and its FNV/integer-parse
  battery agrees with the independent Python mirrors byte for byte.
* negative (-): malformed inputs refuse fail-closed (probe ``N1``/``N2``
  legs plus the Python-mirror battery: empty/non-digit/sign-only/
  overflowing magnitudes, empty brackets, out-of-range indexes), the
  static scanners report zero survivors, and zero new ``.hi``/``.o``/
  ``.dyn_*`` artifacts appear under ``native-hs/`` or ``tests/``
  (artifact scans cover ONLY those two roots, via ``_safe_glob``).

The probe links no ``MstgCasHasher`` (it imports only ``base`` plus
the dependency-free ``MstgTotal``), so no ``-optl-lcrypto`` handling
is needed on any platform. GHC discovery uses ``_safe_isfile`` /
``_safe_glob`` failing closed on ``OSError`` (never bare
``.is_file()`` / ``.glob()``), which is what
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
MSTG = ROOT / "native-hs" / "mstg"

OWNED = [
    "MstgR5ProjProbe.hs",
    "MstgR6CollapseProbe.hs",
    "PerfNativeMstgDriverB3Check.hs",
    "PerfNativeMstgEvalAbiB3Check.hs",
    "PerfNativeMstgProbesB3Check.hs",
    "PerfNativePkgcasSlicesB3Check.hs",
    "PerfNativePureThMstgB3Check.hs",
    "PkgCasCheck.hs",
    "PkgCasSlice10Check.hs",
    "PureThCheck.hs",
    "UnifiedMstgDriverCheck.hs",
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

# The repo's own check builds pass ``-package ghc`` (see the Makefile
# ``check-cas-slice4-build`` recipe): dependency modules such as
# ``StgToMstg`` import the compiler API, which is hidden by default.
EXTRA_PACKAGES = [
    "-package",
    "ghc",
]

# ``UnifiedMstgDriverCheck`` reaches ``RealGhcHi`` (via
# ``UnifiedGhcdDaemon``), whose unguarded imports (``CompressionIFace``,
# ``mkIfLclName``, ``sortAvails``, ``JumpedTo``) exist only in the GHC
# 9.14 API (pristine at HEAD, outside this slot's owned set), so its
# strict gate runs on GHC 9.14 only. The other ten owned modules gate
# on both GHCs.
NEEDS_914 = {"UnifiedMstgDriverCheck.hs"}

OWNED_98 = [name for name in OWNED if name not in NEEDS_914]

# Every owned module resolves its sibling imports from these roots.
INCLUDE_DIRS = [
    "-inative-hs/mstg",
    "-inative-hs/jstg",
    "-inative-hs/codegen",
    "-inative-hs/clr",
    "-inative-hs/llvm",
    "-inative-hs/wasmgc",
    "-inative-hs/driver",
    "-inative-hs/native-cli",
    "-inative-hs/frontend-tools",
    "-inative-hs/plan",
    "-inative-hs/ghcd",
    "-inative-hs/declscc",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 strict-fnv-goldens",
    "R2 strict-nub-last-order",
    "R3 strict-max-bounds",
    "P1 parse-json-int-exact",
    "P2 end-brackets-exact",
    "P3 patch-exact",
    "P4 nub-count-exact",
    "P5 index-total",
    "N1 malformed-refused",
    "N2 empty-safe",
]

# Exact pre-fix lines (one per replaced site). The scanner below must
# still flag every one of these (zero-vacuous self-check); the working
# tree itself must be clean.
OLD_FOLD_SAMPLES = [
    "countMCase mm = Data.List.foldl' addItem 0 (mstgItems mm)",
    "naiveFNV s = naiveHex (Data.List.foldl' step 14695981039346656037 (concatMap naiveUtf8 s))",
    "nubNaive = foldr (\\x acc -> if x `memberOf` acc then acc else x : acc) []",
    "hexAt n salt = mapMaybe parseHashHex (replicate n (hexes !! (salt `mod` 3)))",
    'check tally "tally-sum-agrees" (foldl\' (+) 0 vals == sumNaive vals)',
    "cache = Data.List.foldl' (\\c t -> S10.cacheInsert ck t c) S10.emptyCache tks",
    "deepApp n = foldr (\\_ acc -> AppE acc (LitE (IntegerL 1))) (VarE (qName \"f\")) [1 .. n]",
    "checkEq ref \"wide render brackets\" ('[', last renderedWide) ('[', ']')",
    "patched = foldl",
    "show (maximum (0 : steps))",
    "cache4 = foldl (\\c tk -> cacheInsert ck tk c) cache0 s10Keys",
    "nubLen xs = length (foldr (\\x acc -> if x `elem` acc then acc else x : acc) [] xs)",
    "| prefix `isPrefixOf` s = case reads (drop (length prefix) s) of",
]

# Total replacements pinned per module (all must be present post-fix).
REPLACEMENT_MARKERS = {
    "MstgR5ProjProbe.hs": [
        "foldStrict :: (b -> a -> b) -> b -> [a] -> b",
        "foldStrict _ !acc [] = acc",
        "countMCase mm = foldStrict addItem 0 (mstgItems mm)",
    ],
    "MstgR6CollapseProbe.hs": [
        "foldStrict :: (b -> a -> b) -> b -> [a] -> b",
        "countMLet mm = foldStrict addItem 0 (mstgItems mm)",
        "countMCase mm = foldStrict addItem 0 (mstgItems mm)",
    ],
    "PerfNativeMstgEvalAbiB3Check.hs": [
        "goFNV :: Word64 -> [Word8] -> Word64",
        "goFNV !h [] = h",
    ],
    "PerfNativeMstgProbesB3Check.hs": [
        "foldStrict :: (b -> a -> b) -> b -> [a] -> b",
        "nubNaive xs = foldStrict keepLast [] (reverse xs)",
        "case indexList hexes (salt `mod` 3) of",
    ],
    "PerfNativePkgcasSlicesB3Check.hs": [
        "goInsert ck !c (t : rest) =",
        "cache = goInsert ck S10.emptyCache tks",
    ],
    "PerfNativePureThMstgB3Check.hs": [
        "goDeep !acc [] = acc",
        "deepApp n = goDeep (VarE (qName \"f\")) [1 .. n]",
        "endBrackets :: String -> Maybe (Char, Char)",
        "checkEq ref \"wide render brackets\" (endBrackets renderedWide) (Just ('[', ']'))",
    ],
    "PkgCasCheck.hs": [
        "goPatch n !acc ((off, val) : rest)",
        "strictMax :: Int -> [Int] -> Int",
        "show (strictMax 0 steps)",
    ],
    "PkgCasSlice10Check.hs": [
        "goInsert ck !c (tk : rest) =",
        "cache4 = goInsert ck cache0 s10Keys",
    ],
    "PureThCheck.hs": [
        "goNub !n _ [] = n",
    ],
    "UnifiedMstgDriverCheck.hs": [
        "parseJsonInt :: String -> Maybe Int",
        "parseJsonInt (drop (length prefix) s)",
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
            # char literal (a trailing prime like foldl' keeps buf[-1]
            # identifier-ish, so it is never treated as a literal start)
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


# Banned in non-comment, non-string code (INV-QUAL-004). ``foldStrict``,
# ``goFNV``, ``readIORef``/``readFile``, ``tails``, ``header`` and the
# like never match: the word boundary plus negative lookahead admit
# only the bare partial tokens.
BANNED_RES = [
    re.compile(r"foldl'"),
    re.compile(r"\bfoldl(?![\w'])"),
    re.compile(r"\bfoldr\w*(?![\w'])"),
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


def mirror_fnv1a64hex(text: str) -> str:
    """Python mirror of the repaired ``naiveFNV``: FNV-1a over UTF-8."""
    acc = 14695981039346656037
    for byte in text.encode("utf-8"):
        acc = ((acc ^ byte) * 1099511628211) % 2**64
    return "%016x" % acc


INT64_MAX = 2**63 - 1


def _is_ascii_digit(ch: str) -> bool:
    return "0" <= ch <= "9"


def _is_float_cont(rest: str) -> bool:
    """Digit run continued as a float token: refuse like ``reads``."""
    if len(rest) >= 2 and rest[0] == "." and _is_ascii_digit(rest[1]):
        return True
    if len(rest) >= 2 and rest[0] in "eE" and _is_ascii_digit(rest[1]):
        return True
    if (len(rest) >= 3 and rest[0] in "eE"
            and rest[1] in "+-" and _is_ascii_digit(rest[2])):
        return True
    return False


def mirror_parse_json_int(text: str) -> str | None:
    """Python mirror of the repaired ``parseJsonInt`` (``Maybe`` shown).

    Returns ``"Just <n>"`` or ``None`` (for Haskell ``Nothing``):
    leading ASCII whitespace skipped, one optional ``-`` (``+``-led
    inputs refuse), at least one ASCII digit, trailing input ignored
    unless the digit run continues as a float token, out-of-``Int``-
    range magnitudes refused.
    """
    t = text.lstrip(" \t\n\r\f\v")
    neg = False
    if t.startswith("-"):
        neg = True
        t = t[1:]
    elif t.startswith("+"):
        return None
    digits = []
    rest_at = 0
    for ch in t:
        if "0" <= ch <= "9":
            digits.append(ch)
            rest_at += 1
        else:
            break
    if not digits:
        return None
    rest = t[rest_at:]
    if _is_float_cont(rest):
        return None
    value = int("".join(digits))
    # Match Haskell ``show``: negatives print parenthesised.
    if neg:
        return ("Just (%d)" % -value) if value <= INT64_MAX + 1 else None
    return ("Just %d" % value) if value <= INT64_MAX else None


# Differential battery shared by the probe (``PINT <i>=`` lines) and
# the Python mirror above. Order is load-bearing: index ``i`` selects
# the input on both sides.
PINT_BATTERY = [
    "",
    "42",
    "  12",
    "+7x",
    "-5",
    "abc",
    "-",
    "+",
    "0x10",
    "12 34",
    "9223372036854775807",
    "9223372036854775808",
    "-9223372036854775808",
    "-9223372036854775809",
    "99999999999999999999999",
    "\t\n -42!",
    "007",
    "12.5",
    "1e3",
    "5e+3",
    "0.5",
    "12e",
    "0o17",
    "- 5",
]

# Hand-computed goldens (FNV-1a spec vectors + reads-equivalent
# integers): the probe asserts these internally, the test asserts the
# full battery differentially.
FNV_GOLDENS = {
    "": "cbf29ce484222325",
    "foobar": "85944171f73967e8",
}

FNV_BATTERY = [
    "",
    "a",
    "foobar",
    "hello",
    "123456789",
    "caf\u00e9",
    "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA",
]


def _native_artifacts() -> set[str]:
    """``.hi``/``.o``/``.dyn_*`` under ONLY ``native-hs/`` and ``tests/``."""
    found = set()
    for top in ("native-hs", "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            for hit in _safe_glob(str(ROOT / top / "**" / ("*" + suffix))):
                found.add(os.path.relpath(hit, str(ROOT)))
    return found


# Self-contained probe: verbatim copies of the repaired total helpers
# (only the cache-key loop shape is mirrored over plain pairs, since
# ``ArtifactCache`` needs the package store) plus the dependency-free
# ``MstgTotal.indexList`` used by the repaired ``hexAt``. Imports only
# ``base`` + ``MstgTotal``: no ``MstgCasHasher`` linkage, so no
# ``-optl-lcrypto`` is needed on any platform.
PROBE_SRC = r"""module Main (main) where

import Data.Bits ((.&.), shiftR, xor)
import Data.Char (isSpace, ord)
import Data.Word (Word64, Word8)
import MstgTotal (indexList)
import System.Exit (exitFailure, exitSuccess)

-- | Total strict left fold with a strict accumulator (verbatim copy of
-- the repaired helper; see Note [INV-QUAL-004 Total strict folds]).
foldStrict :: (b -> a -> b) -> b -> [a] -> b
foldStrict _ !acc [] = acc
foldStrict f !acc (x : xs) =
  let !acc' = f acc x
  in foldStrict f acc' xs

-- Verbatim copy of the repaired FNV reference.
naiveFNV :: String -> String
naiveFNV s = naiveHex (goFNV 14695981039346656037 (concatMap naiveUtf8 s))
  where
    step :: Word64 -> Word8 -> Word64
    step h b = (h `xor` fromIntegral b) * 1099511628211
    goFNV :: Word64 -> [Word8] -> Word64
    goFNV !h [] = h
    goFNV !h (b : bs) =
      let !h' = step h b
      in goFNV h' bs
    naiveHex :: Word64 -> String
    naiveHex w = [naiveDigit ((w `shiftR` sh) .&. 0xF) | sh <- [60, 56 .. 0]]
    naiveDigit :: Word64 -> Char
    naiveDigit d
      | d < 10 = toEnum (fromEnum '0' + fromIntegral d)
      | otherwise = toEnum (fromEnum 'a' + fromIntegral d - 10)

-- Verbatim copy of the repaired local UTF-8 encoder.
naiveUtf8 :: Char -> [Word8]
naiveUtf8 c
  | n < 0x80 = [fromIntegral n]
  | n < 0x800 =
      [ fromIntegral (0xC0 + (n `div` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  | n < 0x10000 =
      [ fromIntegral (0xE0 + (n `div` 4096))
      , fromIntegral (0x80 + ((n `div` 64) `mod` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  | otherwise =
      [ fromIntegral (0xF0 + (n `div` 262144))
      , fromIntegral (0x80 + ((n `div` 4096) `mod` 64))
      , fromIntegral (0x80 + ((n `div` 64) `mod` 64))
      , fromIntegral (0x80 + (n `mod` 64))
      ]
  where
    n = ord c

-- Verbatim copy of the repaired order-preserving dedup.
nubNaive :: (Eq a) => [a] -> [a]
nubNaive xs = foldStrict keepLast [] (reverse xs)
  where
    keepLast acc y = if y `memberOf` acc then acc else y : acc
    memberOf _ [] = False
    memberOf y (z : zs) = y == z || memberOf y zs

-- Verbatim copy of the repaired lower-bounded maximum.
strictMax :: Int -> [Int] -> Int
strictMax !m [] = m
strictMax !m (x : xs)
  | x > m = strictMax x xs
  | otherwise = strictMax m xs

-- Verbatim copy of the repaired total JSON integer parse.
parseJsonInt :: String -> Maybe Int
parseJsonInt s0 = case dropWhile isSpace s0 of
  ('-' : rest) -> negOf rest
  skipped -> posOf skipped
  where
    posOf ds = case digits ds of
      Just (v, rest)
        | v <= toInteger (maxBound :: Int)
        , not (isFloatCont rest) ->
            Just (fromInteger v)
      _ -> Nothing
    negOf ds = case digits ds of
      Just (v, rest)
        | v <= toInteger (maxBound :: Int) + 1
        , not (isFloatCont rest) ->
            Just (negate (fromInteger v))
      _ -> Nothing
    digits :: String -> Maybe (Integer, String)
    digits (c : cs)
      | isDec c = Just (goDigits (digitVal c) cs)
      | otherwise = Nothing
    digits [] = Nothing
    goDigits :: Integer -> String -> (Integer, String)
    goDigits !acc [] = (acc, [])
    goDigits !acc (d : ds)
      | isDec d = goDigits (acc * 10 + digitVal d) ds
      | otherwise = (acc, d : ds)
    -- A digit run continued as a float token ('reads' lexes '12.5' /
    -- '1e3' as one float and refuses the 'Int' parse): refuse, exactly
    -- like the old code, instead of truncating the fraction.
    isFloatCont :: String -> Bool
    isFloatCont s = case s of
      '.' : _ -> startsDec (drop 1 s)
      e : _ | e == 'e' || e == 'E' ->
        startsDec (drop 1 s) || startsSignedDec (drop 1 s)
      _ -> False
      where
        startsDec (d : _) = isDec d
        startsDec _ = False
        startsSignedDec (sgn : d : _) =
          (sgn == '+' || sgn == '-') && isDec d
        startsSignedDec _ = False
    isDec c = '0' <= c && c <= '9'
    digitVal c = toInteger (fromEnum c - fromEnum '0')

-- Verbatim copy of the repaired total first/last bracket probe.
endBrackets :: String -> Maybe (Char, Char)
endBrackets [] = Nothing
endBrackets s@(c : _) = Just (c, goLast c s)
  where
    goLast l [] = l
    goLast _ (x : xs) = goLast x xs

-- Verbatim copy of the repaired strict patch loop.
goPatch :: Int -> [Word8] -> [(Int, Word8)] -> [Word8]
goPatch _ !acc [] = acc
goPatch n !acc ((off, val) : rest)
  | off < 0 || off >= n = goPatch n acc rest
  | otherwise =
      let !acc' = take off acc ++ val : drop (off + 1) acc
      in goPatch n acc' rest

-- Verbatim copy of the repaired distinct-count (generalised signature).
nubLen :: (Eq a) => [a] -> Int
nubLen xs = goNub 0 [] xs
  where
    goNub !n _ [] = n
    goNub !n seen (y : ys)
      | y `elem` seen = goNub n seen ys
      | otherwise = goNub (n + 1) (y : seen) ys

fnvInputs :: [String]
fnvInputs =
  [ ""
  , "a"
  , "foobar"
  , "hello"
  , "123456789"
  , "caf\233"
  , "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
  ]

pintInputs :: [String]
pintInputs =
  [ ""
  , "42"
  , "  12"
  , "+7x"
  , "-5"
  , "abc"
  , "-"
  , "+"
  , "0x10"
  , "12 34"
  , "9223372036854775807"
  , "9223372036854775808"
  , "-9223372036854775808"
  , "-9223372036854775809"
  , "99999999999999999999999"
  , "\t\n -42!"
  , "007"
  , "12.5"
  , "1e3"
  , "5e+3"
  , "0.5"
  , "12e"
  , "0o17"
  , "- 5"
  ]

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

main :: IO ()
main = do
  mapM_ (\(i, s) -> putStrLn ("FNV " ++ show (i :: Int) ++ "=" ++ naiveFNV s))
    (zip [0 ..] fnvInputs)
  mapM_ (\(i, s) -> putStrLn ("PINT " ++ show (i :: Int) ++ "=" ++ show (parseJsonInt s)))
    (zip [0 ..] pintInputs)
  results <- sequence
    [ check "R1 strict-fnv-goldens"
        (naiveFNV "" == "cbf29ce484222325"
          && naiveFNV "foobar" == "85944171f73967e8")
    , check "R2 strict-nub-last-order"
        (nubNaive [3, 1, 2, 1, 3, 2 :: Int] == [1, 3, 2]
          && nubNaive ([] :: [Int]) == []
          && nubNaive [7, 7 :: Int] == [7])
    , check "R3 strict-max-bounds"
        (strictMax 0 [] == 0
          && strictMax 0 [3, 1, 4, 1, 5 :: Int] == 5
          && strictMax 0 [-2, -7 :: Int] == 0)
    , check "P1 parse-json-int-exact"
        (parseJsonInt "42" == Just 42
          && parseJsonInt "-9223372036854775808" == Just (minBound :: Int)
          && parseJsonInt "9223372036854775807" == Just (maxBound :: Int))
    , check "P2 end-brackets-exact"
        (endBrackets "[abc]" == Just ('[', ']')
          && endBrackets "q" == Just ('q', 'q'))
    , check "P3 patch-exact"
        (goPatch 3 [10, 20, 30] [(1, 99)] == [10, 99, 30]
          && goPatch 3 [10, 20, 30] [(9, 1), (-1, 2)] == [10, 20, 30]
          && goPatch 3 [1, 2] [] == [1, 2])
    , check "P4 nub-count-exact"
        (nubLen [1, 2, 1, 3, 2 :: Int] == 3
          && nubLen ([] :: [Int]) == 0)
    , check "P5 index-total"
        (indexList ["a", "b", "c"] 1 == Just "b"
          && indexList ["a"] 5 == (Nothing :: Maybe String)
          && indexList ([] :: [String]) 0 == Nothing)
    , check "N1 malformed-refused"
        (parseJsonInt "" == Nothing
          && parseJsonInt "abc" == Nothing
          && parseJsonInt "-" == Nothing
          && parseJsonInt "99999999999999999999999" == (Nothing :: Maybe Int)
          && parseJsonInt "9223372036854775808" == Nothing
          && parseJsonInt "-9223372036854775809" == Nothing
          && parseJsonInt "+7x" == Nothing
          && parseJsonInt "12.5" == Nothing
          && parseJsonInt "1e3" == Nothing)
    , check "N2 empty-safe"
        (endBrackets "" == (Nothing :: Maybe (Char, Char))
          && goPatch 2 [1, 2] [(5, 9)] == [1, 2]
          && strictMax 0 [] == 0)
    ]
  if and results then exitSuccess else exitFailure
"""


class W251Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All eleven audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_isfile(MSTG / name),
                            "missing owned module: " + name)

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-O1", "-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries ``module Main (main)``."""
        for name in OWNED:
            text = (MSTG / name).read_text(encoding="utf-8")
            self.assertRegex(text, r"module\s+Main\s*\(main\)")

    def test_regression_no_banned_tokens(self) -> None:
        """Regression: zero fold/partial tokens in non-comment code."""
        bad: list[tuple[int, str, str]] = []
        for name in OWNED:
            bad.extend((name,) + hit[:2] + (hit[2],)
                       for hit in scan_hits(MSTG / name))
        self.assertEqual(bad, [], "banned tokens survive: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old fold sites."""
        for name, markers in REPLACEMENT_MARKERS.items():
            text = (MSTG / name).read_text(encoding="utf-8")
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_no_qualified_foldl_import(self) -> None:
        """Regression: no owned module still imports ``foldl'``.

        Comment/``Note`` mentions of the old shape (as in the w250
        precedent) are fine; only ``import`` lines are gated here,
        since the code-line scanner above already pins zero ``foldl'``
        tokens in real code.
        """
        for name in OWNED:
            text = (MSTG / name).read_text(encoding="utf-8")
            imports = [line for line in text.splitlines()
                       if line.lstrip().startswith("import ")
                       and "foldl'" in line]
            self.assertEqual(imports, [],
                             "foldl import survives in " + name)

    def test_regression_driver_stays_clean(self) -> None:
        """Regression pin: the untouched driver carries no new helper."""
        text = (MSTG / "PerfNativeMstgDriverB3Check.hs").read_text(
            encoding="utf-8")
        for token in ("foldStrict", "goFNV", "parseJsonInt", "strictMax",
                      "endBrackets", "goPatch", "goNub", "foldl"):
            self.assertNotIn(token, text,
                             "unexpected helper drift in driver check")

    def test_regression_scanner_self_check_nonvacuous(self) -> None:
        """Regression pin: the scanner flags every old pre-fix line."""
        for sample in OLD_FOLD_SAMPLES:
            with self.subTest(sample=sample):
                self.assertNotEqual(
                    scan_text_hits("old-sample", sample), [],
                    "fold scanner vacuous on: " + sample)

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
        ]
        for code in samples:
            with self.subTest(code=code):
                self.assertNotEqual(
                    scan_text_hits("sample", code), [],
                    "partial scanner vacuous on: " + code)

    def test_negative_probe_needs_no_crypto_link(self) -> None:
        """Negative: the probe links no cas hasher on any platform."""
        for token in ("MstgCasHasher", "PkgCasHash", "-optl-lcrypto"):
            self.assertNotIn(token, PROBE_SRC,
                             "probe must stay crypto-link-free: " + token)

    def test_regression_ghc_matrix_split_pinned(self) -> None:
        """Regression pin: only the Unified driver needs GHC 9.14.

        The split exists because the pristine ``RealGhcHi`` dependency
        (reached via ``UnifiedGhcdDaemon``) imports GHC 9.14-only API
        with no version guards; widening or narrowing the carve-out
        without updating the reason fails here.
        """
        self.assertEqual(NEEDS_914, {"UnifiedMstgDriverCheck.hs"})
        self.assertEqual(OWNED_98,
                         [name for name in OWNED if name not in NEEDS_914])
        self.assertEqual(len(OWNED_98), len(OWNED) - 1)
        real = (ROOT / "native-hs" / "mstg" / "RealGhcHi.hs").read_text(
            encoding="utf-8")
        for token in ("CompressionIFace", "mkIfLclName", "sortAvails"):
            self.assertIn(token, real,
                          "RealGhcHi lost its 9.14-only import: " + token)


class W251Strict(unittest.TestCase):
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
        cls.tmp = Path(tempfile.mkdtemp(prefix="w251-mstg-tail-b-"))
        cls.addClassCleanup(shutil.rmtree, str(cls.tmp), True)
        cls.before = _native_artifacts()
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        for family, ghc in cls.ghcs.items():
            probe_dir = cls.tmp / ("probe-" + family.replace(".", ""))
            probe_dir.mkdir(parents=True, exist_ok=True)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = probe_dir / "obj"
            objdir.mkdir(parents=True, exist_ok=True)
            out = probe_dir / "w251-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS, *INCLUDE_DIRS,
                   str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\\n%s"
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
            cmd = [ghc, "--make", "-fno-code", *STRICT_FLAGS,
                   *EXTRA_PACKAGES,
                   *INCLUDE_DIRS, "native-hs/mstg/" + name,
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            self.assertEqual(
                proc.returncode, 0,
                "strict %s gate failed for %s on GHC-%s:\\n%s" % (
                    "compile", name, family, proc.stderr[-4000:]))

    def test_positive_strict_compile_ghc98(self) -> None:
        """Positive: the ten 9.8-clean modules pass the gate on 9.8.4."""
        self._strict_gate("9.8", OWNED_98)

    def test_positive_strict_compile_ghc914(self) -> None:
        """Positive: all eleven modules pass the strict gate on 9.14.1."""
        if "9.14" not in self.ghcs:
            self.skipTest("GHC 9.14 absent on non-darwin")
        self._strict_gate("9.14", OWNED)

    def test_probe_legs_green(self) -> None:
        """Positive/negative/regression: the probe pins R/P/N legs."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                self.assertEqual(
                    self.probe_rc[family], 0,
                    "probe failed on GHC-%s:\\n%s" % (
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

    def test_positive_fnv_battery_agrees(self) -> None:
        """Positive: probe FNV bytes agree with the Python mirror."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                got = self._battery_lines(family, "FNV")
                self.assertEqual(len(got), len(FNV_BATTERY),
                                 "FNV battery short on GHC-%s" % family)
                for i, text in enumerate(FNV_BATTERY):
                    with self.subTest(input=text):
                        self.assertEqual(got[i], mirror_fnv1a64hex(text))
                for text, golden in FNV_GOLDENS.items():
                    self.assertEqual(mirror_fnv1a64hex(text), golden)

    def test_positive_pint_battery_agrees(self) -> None:
        """Positive: probe parses agree with the Python mirror."""
        for family in self.ghcs:
            with self.subTest(ghc_family=family):
                got = self._battery_lines(family, "PINT")
                self.assertEqual(len(got), len(PINT_BATTERY),
                                 "PINT battery short on GHC-%s" % family)
                for i, text in enumerate(PINT_BATTERY):
                    with self.subTest(input=text):
                        want = mirror_parse_json_int(text)
                        self.assertEqual(
                            got[i], "Nothing" if want is None else want)

    def test_no_native_artifacts_leaked(self) -> None:
        """Negative: zero new ``.hi``/``.o`` files under native-hs/tests."""
        self.assertEqual(_native_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs/tests/")


class W251Perm(unittest.TestCase):
    def test_safe_helpers_fail_closed_on_oserror(self) -> None:
        """Guards fail closed (``False``/``[]``) instead of raising."""
        denied = PermissionError(13, "Permission denied")
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_isfile(Path("/x")))
        with mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(_safe_isdir(Path("/x")))
        with mock.patch.object(_glob, "glob", side_effect=denied):
            self.assertEqual(_safe_glob("native-hs/**/*.hi"), [])
        self.assertFalse(_safe_isfile(Path("/nonexistent-w251-guard")))
        self.assertFalse(_safe_isdir(Path("/nonexistent-w251-guard")))
        self.assertFalse(_safe_isfile(Path("/" + "x" * 5000)))
        self.assertFalse(_safe_isdir(Path("/" + "x" * 5000)))
        self.assertEqual(_safe_glob("/nonexistent-w251-guard/**/*.hi"), [])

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
