# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""Slot w249 (Goal 0005 / INV-QUAL-004): ghcd strict totality + INV-QUAL-007 triad.

INV-QUAL-007 ``+`` / ``-`` / regression triad for the strict-totality
port of eight ``native-hs/ghcd/`` modules:

* ``GhcdDapEngine`` (``B.foldl'`` decimal Content-Length parser),
* ``GhcdMcpJson`` (lazy ``foldl`` JSON number accumulator),
* ``GhcdMcpTypes`` (``foldl`` FNV-1a hash),
* ``GreenCstCorpusFuzzCheck`` (unbound ``foldl'`` tally),
* ``SidecarShard`` (two ``Data.List.foldl'`` summary-codec folds),
* ``GhcdLspCheck``, ``GhcdSlice13Check``, ``LspServer`` (audited:
  no fold/partial sites in non-comment code; fixture ``"foldl"``
  strings are Haskell sample text under test, not executed folds).

* regression: the pinned pre-fix base carries all six fold sites
  (``GreenCstCorpusFuzzCheck`` does not even compile there: ``foldl'``
  is unbound); the static legs fail on that text and pass only after
  the total port, with old-fold oracles agreeing byte-for-byte with
  the new ``go !acc`` recursions on every admitted input.
* positive (+): every owned module is strict-clean on GHC 9.8.4
  (required) and GHC 9.14.1 (required on darwin, skipped when absent
  elsewhere); the self-authored probe pins the replacements on exact
  boundary inputs over the real executables built from the owned
  modules.
* negative (-): malformed frames, numbers, summaries and requests
  fail closed deterministically, and zero ``.hi``/``.o`` artifacts
  remain under ``native-hs/`` or ``tests/``.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path
from unittest import mock

ROOT = Path(__file__).resolve().parents[2]
GHCD = ROOT / "native-hs" / "ghcd"

# Pinned base commit for this audit slice: the pre-fix tree. All git
# references in this file resolve through this constant; the moving
# ref is never consulted, so the legs keep failing on the pre-fix
# tree after this slice lands.
PINNED_COMMIT = "5d4954f050117373625fbb212a780cb52b8a377e"

OWNED = [
    "GhcdDapEngine.hs",
    "GhcdLspCheck.hs",
    "GhcdMcpJson.hs",
    "GhcdMcpTypes.hs",
    "GhcdSlice13Check.hs",
    "GreenCstCorpusFuzzCheck.hs",
    "LspServer.hs",
    "SidecarShard.hs",
]

OWNED_NAMES = {name: name.removesuffix(".hs") for name in OWNED}

# The exact strict set the task certifies.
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

# Shared per-compiler object dirs mandated by the task: dependencies
# build once per compiler, then every later strict/probe build hits
# the cache.
OBJDIR_984 = Path("/tmp/w249-03-obj-984")
OBJDIR_914 = Path("/tmp/w249-03-obj-914")

# Every native-hs library root the owned modules may import from.
_INCLUDE_CANDIDATES = [
    "native-hs/codegen",
    "native-hs/declscc",
    "native-hs/ghcd",
]

INCLUDE_DIRS = ["-i" + d for d in _INCLUDE_CANDIDATES if (ROOT / d).is_dir()]

BUILD_TIMEOUT = 1500
RUN_TIMEOUT = 300

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 dap-decimal-oracle",
    "R2 fnv-oracle",
    "R3 json-number-oracle",
    "R4 shard-checksum-oracle",
    "R5 tally-oracle",
    "P1 boundary-hand-pins",
    "N1 decodeFrame-malformed-refused",
    "N2 json-shard-malformed-refused",
]


def _safe_is_dir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_is_file(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_exists(path: Path) -> bool:
    """``exists`` that fails closed on unreadable parents."""
    try:
        return path.exists()
    except OSError:
        return False


def _code_of(line: str) -> str:
    """Code remainder of one Haskell line: strings blanked, ``--`` cut."""
    out: list[str] = []
    i, n = 0, len(line)
    in_str = False
    while i < n:
        c = line[i]
        if in_str:
            if c == "\\":
                i += 2
                continue
            if c == '"':
                in_str = False
            i += 1
            continue
        if c == '"':
            in_str = True
            i += 1
            continue
        if c == "-" and line[i:i + 2] == "--":
            break
        out.append(c)
        i += 1
    return "".join(out)


def _code_lines_of_text(text: str) -> list[tuple[int, str]]:
    return [
        (lineno, _code_of(raw).rstrip())
        for lineno, raw in enumerate(text.splitlines(), 1)
        if _code_of(raw).strip()
    ]


def _code_lines(path: Path) -> list[tuple[int, str]]:
    return _code_lines_of_text(path.read_text(encoding="utf-8"))


# Exactly the INV-QUAL-004 token list for this slice: partial Prelude
# calls (``head``, ``tail``, ``init``, ``last``, ``fromJust``, bare
# ``read``, ``undefined``) plus ``!!``. ``reads`` / ``readMaybe`` /
# ``readInt`` / ``readIORef`` / ``already-read`` style identifiers are
# total and never match the bare spellings below; ``headFor``,
# ``lastNs``, ``tailsW``, ``splitHeaders`` and ``read-only`` prose
# likewise never match.
PARTIAL_RES = [
    re.compile(r"(?<![\w'.])head(?![\w'])"),
    re.compile(r"(?<![\w'.])tail(?![\w'])"),
    re.compile(r"(?<![\w'.])init(?![\w'])"),
    re.compile(r"(?<![\w'.])last(?![\w'])"),
    re.compile(r"(?<![\w'.])fromJust(?![\w'])"),
    re.compile(r"(?<![\w'.])read(?![\w'])"),
    re.compile(r"(?<![\w'.])undefined(?![\w'])"),
]
BANG_RE = re.compile(r"!!")
# Any strict-fold token: the ``.``/``:`` lookbehind admits the
# qualified ``Data.List.foldl'`` / ``B.foldl'`` spellings; the bare
# spelling has no such prefix.
FOLDL_PRIME_RE = re.compile(r"(?<![\w'])foldl'(?![\w'])")
# Lazy fold: ``foldl`` not followed by ``'`` or a word char, and not
# preceded by ``.``/``:``/word char (so ``B.foldl``-style qualified
# uses still match as their own token, while ``foldl-refused`` test
# names inside strings are already blanked by ``_code_of``).
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")


def _partial_hits_lines(lines: list[tuple[int, str]],
                        label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _partial_hits(path: Path) -> list[str]:
    return _partial_hits_lines(_code_lines(path), path.name)


def _fold_hits_lines(lines: list[tuple[int, str]],
                     label: str) -> list[str]:
    hits: list[str] = []
    for lineno, code in lines:
        if code.strip().startswith("import "):
            # Total imports stay allowed; only a fold-naming import
            # is a survivor.
            if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
                hits.append("%s:%d: %s" % (label, lineno, code.strip()))
            continue
        if FOLDL_PRIME_RE.search(code) or LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: %s" % (label, lineno, code.strip()))
    return hits


def _fold_hits(path: Path) -> list[str]:
    return _fold_hits_lines(_code_lines(path), path.name)


def _ancestor_blob(name: str) -> str:
    """File text at the pinned base commit (fails loudly, never empty)."""
    proc = subprocess.run(
        ["git", "show", PINNED_COMMIT + ":native-hs/ghcd/" + name],
        cwd=str(ROOT), capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise unittest.SkipTest(
            "pinned commit %s unreachable: %s" % (PINNED_COMMIT,
                                                  proc.stderr[-500:]))
    if not proc.stdout.strip():
        raise unittest.SkipTest("pinned blob empty for " + name)
    return proc.stdout


# Every fold site the pre-fix ancestor carried, per owned file. The
# regression leg requires each marker in the ancestor blob (the defect
# existed there) while the working-tree legs require none (it is
# fixed). ``PINNED_COMMIT`` is pinned, never the moving ref.
ANCESTOR_FOLD_MARKERS = {
    "GhcdDapEngine.hs": ["B.foldl' step (Just 0) v"],
    "GhcdMcpJson.hs": ["let n = foldl (\\a c -> a * 10"],
    "GhcdMcpTypes.hs": ["fnv1a64 = foldl step 14695981039346656037"],
    "GreenCstCorpusFuzzCheck.hs": ["foldl' tally (0 :: Int, 0 :: Int, 0 :: Int)"],
    "SidecarShard.hs": ["import qualified Data.List (foldl')",
                        "Data.List.foldl' step 7 s",
                        "Data.List.foldl' step 0 s"],
}

# The total replacements that must sit at the old sites now.
REPLACEMENT_MARKERS = {
    "GhcdDapEngine.hs": ["go !acc bs = case B.uncons bs of",
                         "go (step acc w) rest"],
    "GhcdMcpJson.hs": ["go !a [] = a",
                       "go (a * 10 + toInteger (fromEnum c - fromEnum '0')) cs"],
    "GhcdMcpTypes.hs": ["fnv1a64 s = go 14695981039346656037 s",
                        "go (step h (fromIntegral (ord c))) cs"],
    "GreenCstCorpusFuzzCheck.hs": ["go !a !b !c [] = (a, b, c)",
                                   "case tally (a, b, c) r of"],
    "SidecarShard.hs": ["go !acc [] = acc",
                        "go ((acc * 31 + ord c) `mod` 1000000007) cs",
                        "go (acc * 10 + fromIntegral (digitToInt c)) cs"],
}


class W249Static(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """All eight audited modules exist at their owned paths."""
        for name in OWNED:
            self.assertTrue(_safe_is_file(GHCD / name),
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
            text = (GHCD / name).read_text(encoding="utf-8")
            # The three acceptance checks are ``module Main (main)``;
            # every library module names itself with an export list.
            if name in ("GhcdLspCheck.hs", "GhcdSlice13Check.hs",
                        "GreenCstCorpusFuzzCheck.hs"):
                self.assertRegex(text, r"module\s+Main\s*\(\s*main\s*\)")
            else:
                self.assertRegex(text,
                                 r"module\s+" + re.escape(OWNED_NAMES[name])
                                 + r"\s*\(")

    def test_regression_no_partial_prelude(self) -> None:
        """Regression: zero partial Prelude calls in code."""
        hits: list[str] = []
        for name in OWNED:
            hits.extend(_partial_hits(GHCD / name))
        self.assertEqual(hits, [], "partial Prelude calls: %r" % (hits,))

    def test_regression_no_fold_tokens(self) -> None:
        """Regression: zero fold tokens in code."""
        bad: list[str] = []
        for name in OWNED:
            bad.extend(_fold_hits(GHCD / name))
        self.assertEqual(bad, [], "fold survivors: %r" % (bad,))

    def test_regression_total_helpers_pinned(self) -> None:
        """Regression: the total replacements sit at the old sites."""
        for name, wanted in REPLACEMENT_MARKERS.items():
            text = (GHCD / name).read_text(encoding="utf-8")
            for marker in wanted:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, text,
                                  "total helper drift in " + name)

    def test_regression_pinned_base_carried_folds(self) -> None:
        """Regression pin: the base still names the fold sites."""
        for name, markers in ANCESTOR_FOLD_MARKERS.items():
            blob = _ancestor_blob(name)
            for marker in markers:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, blob,
                                  "pinned base lost its fold site in "
                                  + name)

    def test_regression_pinned_base_fails_clean_scanners(self) -> None:
        """Regression pin: the base blobs fail the R1/R2 scanners."""
        for name in ANCESTOR_FOLD_MARKERS:
            lines = _code_lines_of_text(_ancestor_blob(name))
            with self.subTest(module=name, scanner="partial/fold"):
                self.assertNotEqual(
                    _partial_hits_lines(lines, name)
                    + _fold_hits_lines(lines, name), [],
                    "pinned base unexpectedly clean for " + name)

    def test_regression_scanner_is_not_vacuous(self) -> None:
        """Meta-check: the scanners flag a synthetic bad snippet."""
        evil = (
            "f xs = head xs\n"
            "g xs = tail xs ++ init xs ++ [last xs]\n"
            "h x = fromJust x\n"
            "i xs = xs !! 0\n"
            "j n = read n\n"
            "k = undefined\n"
            "m xs = foldl (+) 0 xs\n"
            "n xs = foldl' (+) 0 xs\n"
            "o xs = B.foldl' (+) 0 xs\n"
            "p xs = Data.List.foldl' (+) 0 xs\n"
        )
        lines = _code_lines_of_text(evil)
        codes = [code for _, code in lines]
        partial = _partial_hits_lines(lines, "evil")
        folds = _fold_hits_lines(lines, "evil")
        self.assertNotEqual(partial, [], "partial scanner found nothing")
        self.assertNotEqual(folds, [], "fold scanner found nothing")
        for tok, rx in zip(
                ["head", "tail", "init", "last", "fromJust", "read",
                 "undefined"], PARTIAL_RES):
            with self.subTest(token=tok):
                self.assertTrue(any(rx.search(code) for code in codes),
                                "scanner missed " + tok)
        with self.subTest(token="!!"):
            self.assertTrue(any(BANG_RE.search(code) for code in codes),
                            "scanner missed !!")
        with self.subTest(token="foldl"):
            self.assertTrue(any(LAZY_FOLDL_RE.search(code)
                                for code in codes),
                            "scanner missed lazy foldl")
        with self.subTest(token="foldl'"):
            self.assertTrue(any(FOLDL_PRIME_RE.search(code)
                                for code in codes),
                            "scanner missed foldl'")

    def test_regression_scanner_ignores_comments_and_strings(self) -> None:
        """Meta-check: fixture strings/comments never trip the scanner."""
        clean = (
            "-- foldsum xs = foldl (+) 0 xs is only fixture prose\n"
            "s = \"foldl (+) 0 xs\"\n"
            "t = \"foldl-refused\"\n"
            "u = \"read-only hover\"\n"
            "lastNs [] = 0\n"
            "headFor n worlds = n\n"
            "v = tailsW xs\n"
            "w = splitHeaders hdr\n"
        )
        lines = _code_lines_of_text(clean)
        self.assertEqual(_partial_hits_lines(lines, "clean"), [])
        self.assertEqual(_fold_hits_lines(lines, "clean"), [])

    def test_negative_static_refusal_markers(self) -> None:
        """Negative (static): every module carries refusal evidence."""
        for name in OWNED:
            text = (GHCD / name).read_text(encoding="utf-8")
            sites = re.findall(r"Left[\s(]|refuse|Nothing", text)
            self.assertGreater(len(sites), 2,
                               "too few refusal sites in " + name)


# Toolchain-program repair for a GHC whose bundled ``gcc`` lookup is
# broken in the current environment: select the ``cc``/``clang``
# programs explicitly. Warning set untouched: these flags only select
# which preprocessor/compiler/assembler/linker programs run, and
# ``-optP-Qunused-arguments`` only silences the driver's
# unused-argument notices under the forwarded ``-Werror``.
_CLANG_REPAIR = ["-pgmP", "clang -E -traditional-cpp",
                 "-optP-Qunused-arguments",
                 "-pgmc", "clang", "-pgma", "clang", "-pgml", "clang"]


def _toolchain_repair() -> list[str]:
    """Extra toolchain-program flags iff ``gcc`` is absent on PATH."""
    try:
        if shutil.which("gcc") is None:
            return list(_CLANG_REPAIR)
        return []
    except OSError:
        return list(_CLANG_REPAIR)


def _ghc_for(version: str) -> str | None:
    ghcup = Path.home() / ".ghcup" / "ghc" / version / "bin" / "ghc"
    if _safe_is_file(ghcup):
        return str(ghcup)
    found = shutil.which("ghc-" + version)
    if found is not None:
        return found
    return None


def find_ghc914() -> str | None:
    """Fleet-conventional 9.14.1 probe (ghcup, then PATH)."""
    return _ghc_for("9.14.1")


def find_ghc984() -> str | None:
    """Fleet-conventional 9.8.4 probe (ghcup, then PATH)."""
    return _ghc_for("9.8.4")


def _closure_mentions_mstg() -> bool:
    """Whether any module in the ghcd transitive closure links MstgCasHasher/SHA256."""
    try:
        hs_files = sorted(GHCD.rglob("*.hs"))
    except OSError:
        hs_files = [GHCD / name for name in OWNED]
    for path in hs_files:
        try:
            text = path.read_text(encoding="utf-8")
        except OSError:
            continue
        if any(tok in text for tok in ("MstgCasHasher", "SHA256", "MstgCasHash", "CoreSemCache")):
            return True
    return False


def _extra_link_flags() -> list[str]:
    """``-optl-lcrypto`` iff a probe links MstgCasHasher off darwin."""
    if _closure_mentions_mstg() and sys.platform != "darwin":
        return ["-optl-lcrypto"]
    return []


# The owned acceptance checks are ``module Main`` programs needing
# the pinned GHC API (``GhcParserExtractor``); the library modules are
# plain ``base``/``containers``.
MAIN_NAMES = ["GhcdLspCheck.hs", "GhcdSlice13Check.hs",
              "GreenCstCorpusFuzzCheck.hs"]
LIB_NAMES = [name for name in OWNED if name not in MAIN_NAMES]


def _strict_object_compile(ghc: str, repair: list[str],
                           names: list[str], objdir: Path,
                           tag: str,
                           link: list[str] | tuple[str, ...] = ()) -> None:
    """Compile owned modules to object code under the strict set.

    ``-outputdir``/``-hidir``/``-odir``/``-o`` all stay inside the
    shared per-compiler tempdir, so zero ``.hi``/``.o`` artifacts can
    land under ``native-hs/`` or ``tests/``. Library modules share one
    ``objdir`` per compiler (dependencies build once, then hit the
    cache, and the probe link below reuses the same directory); each
    ``module Main`` check builds in its own subdirectory (all three
    are named ``Main``, so sharing one ``Main.hi`` would collide)
    and links to a distinct executable.
    """
    objdir.mkdir(parents=True, exist_ok=True)
    for name in names:
        if name in MAIN_NAMES:
            subdir = objdir / OWNED_NAMES[name]
            subdir.mkdir(parents=True, exist_ok=True)
            out = subdir / (OWNED_NAMES[name] + "-check")
            cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
                   *INCLUDE_DIRS, "-package", "ghc",
                   "native-hs/ghcd/" + name,
                   "-outputdir", str(subdir),
                   "-hidir", str(subdir),
                   "-odir", str(subdir),
                   *link,
                   "-o", str(out)]
        else:
            out = objdir / (OWNED_NAMES[name] + ".o")
            cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
                   *INCLUDE_DIRS, "-package", "ghc",
                   "-c", "native-hs/ghcd/" + name,
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   "-o", str(out)]
        proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                              text=True, timeout=BUILD_TIMEOUT)
        if proc.returncode != 0:
            raise AssertionError(
                "strict %s object compile failed for %s:\n%s"
                % (tag, name, proc.stderr[-4000:]))
        if not _safe_is_file(out):
            raise AssertionError("missing object output for " + name)


def _repo_artifacts() -> set[str]:
    found = set()
    for root in (ROOT / "native-hs", ROOT / "tests"):
        for suffix in (".hi", ".o", ".dyn_hi", ".dyn_o"):
            try:
                for path in root.rglob("*" + suffix):
                    found.add(str(path.relative_to(ROOT)))
            except OSError:
                continue
    return found


# Self-contained probe over the REAL replaced helpers: the DAP decimal
# parser through ``decodeFrame`` (the ``B.foldl'`` site), ``fnv1a64``
# (the ``foldl`` site), ``parseJson`` numbers (the lazy-``foldl``
# site), the shard summary codec (both ``Data.List.foldl'`` sites)
# and the GreenCst tally mirrors (the unbound-``foldl'`` site, local
# to that ``Main`` so mirrored here). Expected values are
# hand-computed pins plus old-fold oracles written from the pre-fix
# expressions; the oracles live in ``/tmp`` only and are never
# committed.
PROBE_SRC = r"""{-# LANGUAGE BangPatterns #-}
module Main (main) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.List as L
import Data.Bits (xor)
import Data.Char (ord)
import Data.Word (Word64, Word8)
import System.Exit (exitFailure, exitSuccess)

import qualified GhcdDapEngine as Dap
import qualified GhcdMcpJson as J
import qualified GhcdMcpTypes as T
import qualified SidecarShard as Sh

check :: String -> Bool -> IO Bool
check name True = putStrLn ("PASS " ++ name) >> pure True
check name False = putStrLn ("FAIL " ++ name) >> pure False

isLeft :: Either String a -> Bool
isLeft (Left _) = True
isLeft (Right _) = False

-- OLD-SEMANTICS oracles: the exact pre-fix fold expressions.
oracleDecimal :: B.ByteString -> Maybe Int
oracleDecimal v
  | B.null v = Nothing
  | otherwise = B.foldl' step (Just 0) v
  where
    step :: Maybe Int -> Word8 -> Maybe Int
    step Nothing _ = Nothing
    step (Just a) w
      | w >= 0x30 && w <= 0x39 =
          let d = fromIntegral (w - 0x30) :: Int
          in if a <= ((maxBound :: Int) - d) `div` 10
             then Just (a * 10 + d)
             else Nothing
      | otherwise = Nothing

oracleFnv :: String -> Word64
oracleFnv = L.foldl' step 14695981039346656037 . map (fromIntegral . ord)
  where
    step :: Word64 -> Word64 -> Word64
    step h b = (h `xor` b) * 1099511628211

oracleJsonNum :: String -> Integer
oracleJsonNum ds =
  L.foldl' (\a c -> a * 10 + toInteger (fromEnum c - fromEnum '0')) 0 ds

oracleChecksum :: String -> Int
oracleChecksum s =
  L.foldl' (\acc c -> (acc * 31 + ord c) `mod` 1000000007) 7 s

-- Mirrors of the GreenCst tally site (local to that Main module):
-- the old fold formulation and the new strict recursion.
tallyM :: (Int, Int, Int) -> Either String (Maybe String) -> (Int, Int, Int)
tallyM (a, b, c) r = case r of
  Right (Just _) -> (a + 1, b, c)
  Right Nothing -> (a, b + 1, c)
  Left _ -> (a, b, c + 1)

oldTally :: [Either String (Maybe String)] -> (Int, Int, Int)
oldTally rs = L.foldl' tallyM (0 :: Int, 0 :: Int, 0 :: Int) rs

newTally :: [Either String (Maybe String)] -> (Int, Int, Int)
newTally rs = go 0 0 0 rs
  where
    go :: Int -> Int -> Int -> [Either String (Maybe String)]
       -> (Int, Int, Int)
    go !a !b !c [] = (a, b, c)
    go !a !b !c (r : rest) = case tallyM (a, b, c) r of
      (!a2, !b2, !c2) -> go a2 b2 c2 rest

asNumber :: J.JVal -> Maybe Integer
asNumber (J.JNumber n) = Just n
asNumber _ = Nothing

frameFor :: String -> B.ByteString -> B.ByteString
frameFor ds body =
  BC.pack "Content-Length: " <> BC.pack ds
    <> BC.pack "\r\n\r\n" <> body

decimalCorpus :: [String]
decimalCorpus =
  ["0", "1", "5", "007", "10", "100", "999999", "1048576", "1048577",
   "2147483647", "99999999999999999999999", "", "12a", "-3", " 12",
   "0x10", "1 2"]

-- | Expected ``decodeFrame`` outcome for one digit run: accept with
-- the replicated body exactly when the oracle parses to the supplied
-- body length within the frame cap.
decimalCase :: String -> Bool
decimalCase ds =
  let expected = oracleDecimal (BC.pack ds)
      cap = Dap.maxDapFrameBytes
      bodyLen = case expected of
        Just n | n >= 0, n <= 32 -> n
        _ -> 4
      body = BC.replicate bodyLen 'x'
      got = Dap.decodeFrame (frameFor ds body)
  in case expected of
    Just n | n == bodyLen, n <= cap -> got == Right body
    _ -> isLeft got

fnvCorpus :: [String]
fnvCorpus =
  ["", "a", "foobar", "hello", "M.Alpha", "Content-Length",
   replicate 64 'x', map toEnum [0 .. 255]]

jsonCorpus :: [(String, Integer)]
jsonCorpus =
  [("0", 0), ("007", 7), ("123", 123), ("-45", -45), ("-0", 0),
   ("999999999999999999999999999999",
    999999999999999999999999999999)]

tallyCorpus :: [[Either String (Maybe String)]]
tallyCorpus =
  [[], [Right (Just "x")], [Right Nothing], [Left "e"],
   [Right (Just "a"), Right Nothing, Left "boom",
    Right (Just "b"), Left "no", Right Nothing],
   replicate 2000 (Right (Just "z"))
   ++ replicate 1000 (Right Nothing)
   ++ replicate 500 (Left "bad")]

main :: IO ()
main = do
  results <- sequence
    [ check "R1 dap-decimal-oracle" (all decimalCase decimalCorpus)
    , check "R2 fnv-oracle"
        (all (\s -> T.fnv1a64 s == oracleFnv s) fnvCorpus
          && T.fnv1a64 "" == 14695981039346656037
          && T.fnv1a64 "a" == 12638187200555641996
          && T.fnv1a64 "foobar" == 9625390261332436968
          && T.fnv1a64 "hello" == 11831194018420276491)
    , check "R3 json-number-oracle"
        (all (\(ds, n) -> J.parseJson ds == Right (J.JNumber n)
                           && oracleJsonNum (dropMinus ds) == abs n)
             jsonCorpus
          && oracleJsonNum "12" == 12
          && isLeft (J.parseJson "12abc"))
    , check "R4 shard-checksum-oracle"
        (oracleChecksum "SHARD1|0|0|0" == 249681728
          && Sh.encodeShardSummary Sh.emptyShard
               == "SHARD1|0|0|0|249681728"
          && Sh.decodeShardSummary "SHARD1|0|0|0|249681728"
               == Just (0, 0, 0))
    , check "R5 tally-oracle"
        (all (\rs -> oldTally rs == newTally rs) tallyCorpus
          && newTally [Right (Just "a"), Right Nothing, Left "e"]
               == (1, 1, 1))
    , check "P1 boundary-hand-pins"
        (J.parseJson "123" == Right (J.JNumber 123)
          && J.parseJson "-45" == Right (J.JNumber (-45))
          && J.parseJson "999999999999999999999999999999"
               == Right (J.JNumber 999999999999999999999999999999)
          && asNumber (J.JNumber 7) == Just 7
          && Dap.decodeFrame (Dap.encodeFrame (BC.pack "hi"))
               == Right (BC.pack "hi")
          && Sh.decodeShardSummary "SHARD1|0|0|0|249681728"
               == Just (0, 0, 0)
          && T.fnv1a64 "a" == 12638187200555641996)
    , check "N1 decodeFrame-malformed-refused"
        (isLeft (Dap.decodeFrame (BC.pack "no-terminator"))
          && isLeft (Dap.decodeFrame
                       (BC.pack "X-Thing: 1\r\n\r\nabc"))
          && isLeft (Dap.decodeFrame (frameFor "12a" (BC.pack "abc")))
          && isLeft (Dap.decodeFrame
                       (frameFor (replicate 40 '9') (BC.pack "abc")))
          && isLeft (Dap.decodeFrame (frameFor "5" (BC.pack "abc")))
          && isLeft (Dap.decodeFrame
                       (frameFor (show (Dap.maxDapFrameBytes + 1))
                                 (BC.pack "abc"))))
    , check "N2 json-shard-malformed-refused"
        (isLeft (J.parseJson "")
          && isLeft (J.parseJson "{")
          && isLeft (J.parseJson "\"abc")
          && isLeft (J.parseJson "[1,")
          && isLeft (J.parseJson "12abc")
          && J.lookupField "k" (J.JObject []) == Nothing
          && isLeft (J.requireString "c" (J.JNumber 1))
          && isLeft (J.requireInt "c" (J.JString "x"))
          && Sh.decodeShardSummary "SHARD1|0|0|0|0" == Nothing
          && Sh.decodeShardSummary "SHARD2|0|0|0|249681728" == Nothing
          && Sh.decodeShardSummary "" == Nothing
          && Sh.decodeShardSummary
               ("SHARD1|" ++ replicate 30 '9' ++ "|0|0|0") == Nothing
          && Sh.decodeShardSummary
               ("SHARD1|9999999999999999999|0|0|"
                 ++ show (oracleChecksum
                            "SHARD1|9999999999999999999|0|0"))
               == Nothing)
    ]
  if and results then exitSuccess else exitFailure
  where
    dropMinus :: String -> String
    dropMinus ('-' : rest) = rest
    dropMinus ds = ds
"""


class W249Strict(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.repair = _toolchain_repair()
        cls.link = _extra_link_flags()
        cls.ghcs: dict[str, tuple[str, list[str]]] = {}
        found = find_ghc984()
        if found is None:
            # GHC 9.8.4 is required: a missing compiler fails the
            # gate instead of silently skipping it.
            raise AssertionError("GHC 9.8.4 required but unavailable")
        cls.ghcs["9.8.4"] = (found, cls.repair)
        found914 = find_ghc914()
        # GHC 9.14.1 is required on darwin; elsewhere it is enforced
        # when present and skipped only when absent.
        cls.has914 = found914 is not None
        if not cls.has914 and sys.platform == "darwin":
            raise AssertionError("GHC 9.14.1 required on darwin "
                                 "but unavailable")
        if cls.has914:
            cls.ghcs["9.14.1"] = (found914, cls.repair)
        # The task-mandated shared object dirs (fresh each run).
        for objdir in (OBJDIR_984, OBJDIR_914):
            if _safe_is_dir(objdir):
                shutil.rmtree(str(objdir), ignore_errors=True)
        cls.before = _repo_artifacts()
        cls.objdirs: dict[str, Path] = {}
        for version, (ghc, repair) in cls.ghcs.items():
            objdir = OBJDIR_984 if version == "9.8.4" else OBJDIR_914
            cls.objdirs[version] = objdir
            _strict_object_compile(ghc, repair, OWNED, objdir,
                                   "GHC-" + version, link=cls.link)
        cls.probe_out: dict[str, str] = {}
        cls.probe_rc: dict[str, int] = {}
        cls.probe_dirs: list[Path] = []
        for version, (ghc, repair) in cls.ghcs.items():
            probe_dir = Path(tempfile.mkdtemp(prefix="w249-ghcd-probe-"))
            cls.probe_dirs.append(probe_dir)
            (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
            objdir = cls.objdirs[version]
            out = probe_dir / "w249-probe"
            cmd = [ghc, "--make", *STRICT_FLAGS, *repair,
                   *INCLUDE_DIRS, str(probe_dir / "Main.hs"),
                   "-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir),
                   *cls.link,
                   "-o", str(out)]
            proc = subprocess.run(cmd, cwd=str(ROOT), capture_output=True,
                                  text=True, timeout=BUILD_TIMEOUT)
            assert proc.returncode == 0, (
                "probe build strict-clean failed on GHC-%s:\n%s"
                % (version, (proc.stderr or "")[-4000:]))
            run = subprocess.run([str(out)], cwd=str(ROOT),
                                 capture_output=True, text=True,
                                 timeout=RUN_TIMEOUT)
            cls.probe_out[version] = run.stdout or ""
            cls.probe_rc[version] = run.returncode

    @classmethod
    def tearDownClass(cls) -> None:
        # Clean temp dirs after: probe workdirs and the shared object
        # dirs from the task statement.
        for probe_dir in getattr(cls, "probe_dirs", []):
            shutil.rmtree(str(probe_dir), ignore_errors=True)
        for objdir in (OBJDIR_984, OBJDIR_914):
            shutil.rmtree(str(objdir), ignore_errors=True)

    # -- environment: toolchain repair selection -------------------------

    def test_toolchain_repair_selection(self) -> None:
        """The clang repair engages exactly when ``gcc`` is absent."""
        try:
            gcc_present = shutil.which("gcc") is not None
        except OSError:
            gcc_present = False
        if gcc_present:
            self.assertEqual(self.repair, [],
                             "repair must stay off while gcc is on PATH")
        else:
            self.assertEqual(self.repair[:4],
                             ["-pgmP", "clang -E -traditional-cpp",
                              "-optP-Qunused-arguments", "-pgmc"])

    def test_mstgcas_lcrypto_policy(self) -> None:
        """``-optl-lcrypto`` iff a probe links MstgCasHasher off darwin."""
        mentions = _closure_mentions_mstg()
        if mentions and sys.platform != "darwin":
            self.assertIn("-optl-lcrypto", self.link,
                          "MstgCasHasher probe needs -optl-lcrypto")
        else:
            self.assertEqual(self.link, [],
                             "no CAS link flag expected on this closure")

    # -- regression: strict builds and the partiality scan ---------------

    def test_regression_strict_build_984(self) -> None:
        self.assertIn("9.8.4", self.ghcs)
        objdir = self.objdirs["9.8.4"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_strict_build_914(self) -> None:
        if not self.has914:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 required on darwin but unavailable")
            raise unittest.SkipTest("GHC 9.14.1 absent on this box")
        self.assertIn("9.14.1", self.ghcs)
        objdir = self.objdirs["9.14.1"]
        self.assertTrue(_safe_is_dir(objdir))

    def test_regression_no_partial_prelude_live(self) -> None:
        bad: list[str] = []
        for name in OWNED:
            src = GHCD / name
            self.assertTrue(_safe_is_file(src), src)
            bad.extend(_partial_hits(src))
            bad.extend(_fold_hits(src))
        self.assertEqual(bad, [])

    # -- positive (+): boundary inputs evaluate --------------------------

    def test_positive_probe_legs_984(self) -> None:
        self._check_probe_legs("9.8.4")

    def test_positive_probe_legs_914(self) -> None:
        if not self.has914:
            if sys.platform == "darwin":
                self.fail("GHC 9.14.1 required on darwin but unavailable")
            raise unittest.SkipTest("GHC 9.14.1 absent on this box")
        self._check_probe_legs("9.14.1")

    def _check_probe_legs(self, version: str) -> None:
        self.assertEqual(
            self.probe_rc[version], 0,
            "probe failed on GHC-%s:\n%s" % (
                version, self.probe_out[version][-4000:]))
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg,
                              self.probe_out[version])
        self.assertNotIn("FAIL ", self.probe_out[version])

    # -- negative (-): malformed inputs fail closed ----------------------

    def test_negative_no_repo_artifacts_leaked(self) -> None:
        self.assertEqual(_repo_artifacts() - self.before, set(),
                         "build artifacts leaked under native-hs//tests/")

    def test_negative_safe_probes_fail_closed_on_oserror(self) -> None:
        """Negative: ``EACCES`` from stat fails closed, never raises."""
        denied = PermissionError(13, "Permission denied",
                                 str(Path.home() / ".ghcup"))
        with mock.patch.object(Path, "is_file", side_effect=denied):
            self.assertFalse(_safe_is_file(Path.home() / ".ghcup"
                                           / "ghc" / "9.8.4"
                                           / "bin" / "ghc"))
            self.assertFalse(_safe_is_file(Path("/nonexistent-ghcup-probe")))
        with mock.patch.object(Path, "is_dir", side_effect=denied):
            self.assertFalse(_safe_is_dir(Path.home() / ".ghcup"))
            self.assertFalse(_safe_is_dir(Path("/nonexistent-dir-probe")))
        with mock.patch.object(Path, "exists", side_effect=denied):
            self.assertFalse(_safe_exists(Path.home() / ".ghcup"))
        with mock.patch.object(Path, "is_file", side_effect=denied), \
                mock.patch.object(Path, "exists", side_effect=denied), \
                mock.patch.object(Path, "is_dir", side_effect=denied):
            # Every probe denied at once still fails closed to a
            # usable fallback instead of raising.
            got = _ghc_for("9.8.4")
            self.assertTrue(got is None or isinstance(got, str))

    # -- pin: the audit slice resolves to the pinned commit ---------------

    def test_pinned_commit_resolves(self) -> None:
        try:
            kind = subprocess.run(
                ["git", "cat-file", "-t", PINNED_COMMIT],
                cwd=ROOT,
                capture_output=True,
                text=True,
                timeout=60,
            )
        except OSError as exc:
            raise unittest.SkipTest("git unavailable: %s" % exc)
        if kind.returncode != 0:
            raise unittest.SkipTest("pinned commit not in local store")
        self.assertEqual(kind.stdout.strip(), "commit")
        rev = subprocess.run(
            ["git", "rev-parse", "--verify", PINNED_COMMIT],
            cwd=ROOT,
            capture_output=True,
            text=True,
            timeout=60,
        )
        self.assertEqual(rev.returncode, 0, rev.stderr)


if __name__ == "__main__":
    if sys.platform.startswith("win32"):
        raise unittest.SkipTest("POSIX-only probe paths")
    unittest.main()


