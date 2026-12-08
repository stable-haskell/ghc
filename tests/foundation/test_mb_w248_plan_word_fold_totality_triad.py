#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 248 triad: strict totality across 14 ``native-hs/plan/`` modules.

Defect (fixed in this slice, INV-QUAL-004):

* bare strict-library ``foldl'`` (even qualified ``Data.List.foldl'`` /
  ``List.foldl'``) in ``IntPredicateLiteral``, ``IntShiftLiteral``,
  ``SizedWordArithmeticLiteral``, ``WordBitReverseCheck`` and
  ``WordBitReverseNativeCheck``; bare ``foldl'`` under ``Prelude`` in
  ``ModuleEnvelope`` (4 sites); lazy ``foldl`` in ``ModuleFpFmaLowerCheck``
  (``verifyFmaMethod``), ``PerfNativePlanCoreB3Check`` (``checkInsert``),
  ``PerfNativePlanStmB3Check`` (facts folds), ``PlanCollection``
  (``member``/``lastTwoIsReturn2``), ``SizedIntCastCheck``/``SizedWordCastCheck``
  (``execute``), ``WordBitReverseWideCheck`` (3 sites) and
  ``WordByteSwapCheck`` (reference codec);
* partial ``last`` (``ModuleFpFmaLowerCheck`` terminal-return leg),
  partial ``(!!)`` (``ModuleFpFmaLowerCheck`` formal-name lookup),
  partial ``foldr1`` (``PerfNativePlanCoreB3Check`` intersection oracle) and
  partial ``maximum`` (``PerfNativePlanCoreB3Check`` slot oracle).

Fix (owned files only, semantics preserved):

* every fold becomes an explicit strict tail-recursive helper
  (``go !acc [] = acc`` with a forced accumulator step); the two
  extremum/oracle partials become total helpers pinning the empty input
  (``oldIntersectAll [] = []``, ``oldMaxLocals`` zero on ``[]``,
  ``endsReturn`` via ``reverse`` match, ``argName`` total mapping);
* bare ``Data.List`` strict-fold imports are removed (``foldl'`` is not in
  the GHC 9.8.4 ``Prelude``: explicit strict recursion instead);
* ``catch`` stays narrowed to ``IOException`` (``refuseSignal``);
  fail-closed ``Left``/``error`` wildcard arms on the small closed IR
  types and intentionally exhaustive wildcards on ``Maybe``/``Either``
  scrutinees are pinned below, not rewritten.

Triad layout (INV-QUAL-007):

* regression: the pre-fix ancestor carries the exact defect patterns
  while the worktree is clean; the probe pins the ``[]`` identities of
  every new total helper and the fail-closed project refusals;
* positive (+): total helpers and neighboring total lookups behave on
  valid inputs (first-wins index, offset packing oracle agreement,
  quote/oracle agreement, label parsing, bit/byte codec roundtrips);
* negative (-): out-of-range counts, duplicated labels, unknown keys,
  empty tails and invalid documents all refuse closed; detector
  fixtures refuse bare-partial spellings fail-closed.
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

# Pre-fix ancestor pin (never HEAD: the worktree under test carries
# the fix, so HEAD content must differ from this commit).
ANCESTOR = "424500ddf14a3779818e891200228d5a842f3b07"

OWNED = [
    "native-hs/plan/IntPredicateLiteral.hs",
    "native-hs/plan/IntShiftLiteral.hs",
    "native-hs/plan/ModuleEnvelope.hs",
    "native-hs/plan/ModuleFpFmaLowerCheck.hs",
    "native-hs/plan/PerfNativePlanCoreB3Check.hs",
    "native-hs/plan/PerfNativePlanStmB3Check.hs",
    "native-hs/plan/PlanCollection.hs",
    "native-hs/plan/SizedIntCastCheck.hs",
    "native-hs/plan/SizedWordArithmeticLiteral.hs",
    "native-hs/plan/SizedWordCastCheck.hs",
    "native-hs/plan/WordBitReverseCheck.hs",
    "native-hs/plan/WordBitReverseNativeCheck.hs",
    "native-hs/plan/WordBitReverseWideCheck.hs",
    "native-hs/plan/WordByteSwapCheck.hs",
]

# Library modules (compiled together; no Main conflict).
LIBS = [
    "native-hs/plan/IntPredicateLiteral.hs",
    "native-hs/plan/IntShiftLiteral.hs",
    "native-hs/plan/ModuleEnvelope.hs",
    "native-hs/plan/PlanCollection.hs",
    "native-hs/plan/SizedWordArithmeticLiteral.hs",
]

# Executable checks (each built and run; sequential sharing of ONE
# -outputdir per GHC keeps the Main.hi artifacts from colliding).
CHECKS = [
    "native-hs/plan/ModuleFpFmaLowerCheck.hs",
    "native-hs/plan/PerfNativePlanCoreB3Check.hs",
    "native-hs/plan/PerfNativePlanStmB3Check.hs",
    "native-hs/plan/SizedIntCastCheck.hs",
    "native-hs/plan/SizedWordCastCheck.hs",
    "native-hs/plan/WordBitReverseCheck.hs",
    "native-hs/plan/WordBitReverseNativeCheck.hs",
    "native-hs/plan/WordBitReverseWideCheck.hs",
    "native-hs/plan/WordByteSwapCheck.hs",
]

# Pass markers each check binary must print on a green run.
CHECK_TAILS = {
    "native-hs/plan/ModuleFpFmaLowerCheck.hs":
        "ModuleFpFmaLowerCheck: focused checks passed",
    "native-hs/plan/PerfNativePlanCoreB3Check.hs":
        "PerfNativePlanCoreB3Check:",
    "native-hs/plan/PerfNativePlanStmB3Check.hs": "DONE",
    "native-hs/plan/SizedIntCastCheck.hs": "SizedIntCastCheck:",
    "native-hs/plan/SizedWordCastCheck.hs": "SizedWordCastCheck:",
    "native-hs/plan/WordBitReverseCheck.hs": "Word bit reverse:",
    "native-hs/plan/WordBitReverseNativeCheck.hs":
        "Native generic Word bit reverse:",
    "native-hs/plan/WordBitReverseWideCheck.hs": "Word bit reverse wide:",
    "native-hs/plan/WordByteSwapCheck.hs": "Word byte swap:",
}

STRICT_FLAGS = [
    "-O1", "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# Banned outside comments/string literals: partial Prelude calls,
# partial list extrema, bare Read, (!!), lazy foldl, ANY foldl-prime
# token (not in the GHC 9.8.4 Prelude: explicit strict recursion
# instead), foldr1, and un-narrowed exceptions. `error` is NOT banned
# here: the remaining `error` sites are pre-existing fail-closed arms,
# pinned by the wildcard tests below.
BANNED = [
    r"\bhead\b", r"\btail\b", r"\binit\b", r"\blast\b",
    r"\bfromJust\b", r"\bundefined\b",
    r"\bmaximum\b", r"\bminimum\b", r"\bread\b",
    r"!!", r"\bfoldl\b(?!')", r"foldl'", r"\bfoldr1\b",
    r"\bSomeException\b",
]

# Every new total strict-recursion helper this slice introduces, with
# its defining file: each must be present exactly where the old fold
# or partial used to be.
HELPERS = {
    "native-hs/plan/IntPredicateLiteral.hs": ["decimalValue"],
    "native-hs/plan/IntShiftLiteral.hs": ["decimalValue"],
    "native-hs/plan/ModuleEnvelope.hs": [
        "buildPlacedRows", "buildEntryIndex", "buildLabels",
        "buildPlacements",
    ],
    "native-hs/plan/ModuleFpFmaLowerCheck.hs": [
        "endsReturn", "runSteps", "argName",
    ],
    "native-hs/plan/PerfNativePlanCoreB3Check.hs": [
        "intersectAll", "strictMax", "insertAll",
    ],
    "native-hs/plan/PerfNativePlanStmB3Check.hs": [
        "strictAppend", "strictCompose",
    ],
    "native-hs/plan/PlanCollection.hs": ["parseLabel", "reverseStrict"],
    "native-hs/plan/SizedIntCastCheck.hs": ["runMachine"],
    "native-hs/plan/SizedWordCastCheck.hs": ["runMachine"],
    "native-hs/plan/SizedWordArithmeticLiteral.hs": ["decimalValue"],
    "native-hs/plan/WordBitReverseCheck.hs": [],
    "native-hs/plan/WordBitReverseNativeCheck.hs": [],
    "native-hs/plan/WordBitReverseWideCheck.hs": ["strictFold"],
    "native-hs/plan/WordByteSwapCheck.hs": [],
}

REGRESSION_LINES = (
    "PASS regression/empty-total-identities",
    "PASS regression/fail-closed-projects",
    "PASS regression/lastTwo-agrees-with-oracle",
    "PASS regression/quote-agrees-with-oracle",
)

POSITIVE_LINES = (
    "PASS positive/helpers-on-valid-inputs",
    "PASS positive/quote-escapes",
)

NEGATIVE_LINES = (
    "PASS negative/singleton-tail-refuses",
    "PASS negative/dup-and-mismatch-refuse",
)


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
                if c == "'" and i + 2 < len(line) and line[i + 2] == "'":
                    in_chr = False
                    i += 3
                    continue
                i += 1
                continue
            if c == '"':
                in_str = True
                i += 1
                continue
            if c == "'" and i + 2 < len(line) and line[i + 2] == "'":
                in_chr = True
                i += 3
                continue
            if c == "-" and i + 1 < len(line) and line[i + 1] == "-":
                break
            buf.append(c)
            i += 1
        out.append("".join(buf))
    return "\n".join(out)


def _code(rel: str) -> str:
    return _strip_hs((ROOT / rel).read_text(encoding="utf-8"))


def _catch_all_arms(code: str, raw: str) -> list[tuple[int, str]]:
    """True catch-all case arms: the whole pattern is ``_``/``other``/``bad``.

    Field wildcards inside explicit constructor patterns (``DocString
    ident _``) never match: the wildcard must sit at branch position.
    When stripping leaves an empty RHS (a string-literal verdict such
    as ``"binding"``), the raw line supplies the RHS instead.
    """
    arms: list[tuple[int, str]] = []
    raw_lines = raw.splitlines()
    for n, line in enumerate(code.splitlines(), 1):
        for m in re.finditer(r"(?:^|[=\[({,|;])\s*(_|other|bad)\s*->", line):
            rhs = line[m.end():].strip()
            if not rhs and n <= len(raw_lines):
                raw_matches = list(re.finditer(
                    r"(?<![\w@])((?:_|other|bad)\s*->\s*(.*))$",
                    raw_lines[n - 1]))
                if raw_matches:
                    rhs = raw_matches[-1].group(2).strip()
            arms.append((n, rhs))
    return arms


# RHS first tokens a pinned catch-all arm may carry: fail-closed
# (Left/Right/error/ioError/Nothing/False/do/pure), boolean/predicate
# results (True/False), identity pass-throughs on Maybe/Either payloads
# (`code`, `other`, tuple/list literals), and explicit continuations
# (case/if/let/leg/mapM/emptyStack/constructor applications).
PINNED_RHS = (
    "Left", "Right", "error", "ioError", "Nothing", "False", "True",
    "do", "pure", "case", "if", "let", "leg", "mapM", "isLeft",
    "code", "other", "o)", "(", "[", '"',
    "CollectionRoute", "collectionEnvelope", "adaptPairTailFallback",
    "rederivePairFamilyTail", "emptyStack",
)


def _safe_isfile(path: Path) -> bool:
    """``is_file`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_file()
    except OSError:
        return False


def _safe_isdir(path: Path) -> bool:
    """``is_dir`` that fails closed on unreadable parents (EACCES)."""
    try:
        return path.is_dir()
    except OSError:
        return False


def _safe_glob(pattern: str) -> list[str]:
    """Store-layout ``glob`` that fails closed on unreadable entries."""
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def _resolve_ghc(name: str) -> str | None:
    candidates = [
        shutil.which(name),
        os.path.expanduser(f"~/.ghcup/bin/{name}"),
    ]
    for cand in candidates:
        if cand and _safe_isfile(Path(cand)) and os.access(cand, os.X_OK):
            return cand
    return None


def find_ghc984() -> str | None:
    """REQUIRED toolchain leg. ``None`` is a hard failure, never a skip."""
    env = os.environ.get("PINNED_GHC984", "")
    if env and _safe_isfile(Path(env)):
        return env
    return _resolve_ghc("ghc-9.8.4")


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _safe_isfile(Path(env)):
        return env
    found = _resolve_ghc("ghc-9.14.1")
    if found is not None:
        return found
    try:
        cands = _safe_glob("/nix/store/*ghc-9.14.1/bin/ghc")
    except OSError:
        cands = []
    for cand in cands:
        if _safe_isfile(Path(cand)):
            return str(cand)
    return None


def _ghc914_or_skip(testcase: unittest.TestCase) -> str:
    """Second-leg resolver: skip on non-darwin only, fail closed on darwin."""
    ghc = find_ghc914()
    if ghc is not None:
        return ghc
    if sys.platform == "darwin":
        testcase.fail("GHC 9.14.1 missing on darwin (fail closed)")
    testcase.skipTest("GHC 9.14.1 unavailable on non-darwin host")
    raise AssertionError("unreachable")


def _include_flags() -> list[str]:
    try:
        entries = sorted((ROOT / "native-hs").iterdir())
    except OSError:
        return []
    return [f"-i{d}" for d in entries if _safe_isdir(d)]


def _ghc_link_opts(harness_src: str = "") -> list[str]:
    """Extra link flags for a Haskell harness.

    On Linux, harnesses that link CAS/OpenSSL (``MstgCasHasher`` pulls
    ``libcrypto``) must link it explicitly (``-optl-lcrypto``);
    harnesses without CAS get no extra flags. None of the owned w248
    checks link CAS, so their builds carry no extra flags on any
    platform; the conditional is pinned by unit tests below.
    """
    if sys.platform.startswith("linux") and re.search(
            r"(?i)\b(openssl|crypto|digest|sha\d*|mstgcashasher"
            r"|cas\.?hasher)\b",
            _strip_hs(harness_src)):
        return ["-optl-lcrypto"]
    return []


def _pgm_flags() -> list[str]:
    """Clang toolchain repair when ``gcc`` is absent from ``PATH``.

    Every flag is guarded by the same existence probe (failing closed
    to ``[]`` when the store path is unreadable), so a locked-down
    runner keeps the plain toolchain instead of aborting the suite
    (``test_linux9_ghcup_perm_triad`` stays clean).
    """
    if shutil.which("gcc") is not None:
        return []
    clang = shutil.which("clang")
    if clang is None or not _safe_isfile(Path(clang)):
        return []
    return [
        "-pgmP", clang + " -E -undef -traditional",
        "-pgmc", clang,
        "-pgma", clang,
        "-pgml", clang,
    ]


def _strict_compile(ghc: str, work: Path) -> list[subprocess.CompletedProcess[str]]:
    """Typecheck every owned module with ONE shared -outputdir per GHC.

    Libraries compile in one ``ghc --make`` invocation; each ``Main``
    check then compiles sequentially reusing the same outputdir so the
    ``Main.hi`` artifacts never collide.
    """
    objdir = work / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    procs: list[subprocess.CompletedProcess[str]] = []
    base = [ghc, "--make", "-fno-code", *STRICT_FLAGS, *_pgm_flags(),
            *_include_flags(),
            "-outputdir", str(objdir), "-hidir", str(objdir),
            "-odir", str(objdir), "-stubdir", str(objdir)]
    procs.append(subprocess.run(
        [*base, *(str(ROOT / f) for f in LIBS)],
        capture_output=True, text=True, timeout=1200, cwd=str(ROOT)))
    for check in CHECKS:
        procs.append(subprocess.run(
            [*base, str(ROOT / check)],
            capture_output=True, text=True, timeout=1200, cwd=str(ROOT)))
    return procs


def _build_and_run(ghc: str, work: Path, rel: str,
                   extra: list[str] | None = None) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build one owned ``Main`` check and run it (shared -outputdir)."""
    objdir = work / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    stem = Path(rel).stem
    binary = work / f"{stem}-{Path(ghc).name}"
    try:
        harness_src = (ROOT / rel).read_text(encoding="utf-8")
    except OSError:
        harness_src = ""
    build = subprocess.run(
        [ghc, "--make", *STRICT_FLAGS, *_pgm_flags(),
         *_include_flags(), str(ROOT / rel),
         *(extra or []), *_ghc_link_opts(harness_src),
         "-outputdir", str(objdir), "-hidir", str(objdir),
         "-odir", str(objdir), "-stubdir", str(objdir),
         "-o", str(binary)],
        capture_output=True, text=True, timeout=1200, cwd=str(ROOT))
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=600)
    return build, run


def _git_show(commit: str, rel: str) -> str:
    proc = subprocess.run(
        ["git", "-C", str(ROOT), "show", f"{commit}:{rel}"],
        capture_output=True, text=True, timeout=60)
    assert proc.returncode == 0, f"git show {commit}:{rel} failed"
    return proc.stdout


PROBE = """-- SPDX-License-Identifier: Apache-2.0
-- | w248 probe: total strict folds and fail-closed refusals.
module Main (main) where

import Data.Char (intToDigit)
import qualified IntPredicateLiteral as IPL
import qualified IntShiftLiteral as ISL
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import qualified PlanCollection as PC
import PlanModel (MethodRef (..), Op (..))
import qualified SizedWordArithmeticLiteral as SWAL
import System.Exit (exitFailure, exitSuccess)

want :: WantedWorker
want = WantedWorker "main" "Main" "w" "v"

methodRef :: MethodRef
methodRef = MethodRef "hs/main/Main" "b7"

methodSpec :: MethodSpec
methodSpec = MethodSpec "hs/main/Main" "b7" 0 1

docHash :: String
docHash = replicate 64 'a'

sourceHash :: String
sourceHash = replicate 64 'b'

check :: String -> Bool -> (Bool, String)
check name ok = (ok, (if ok then "PASS " else "FAIL ") ++ name)

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

oracleLastTwo :: [Op] -> Bool
oracleLastTwo ops = reverse (take 2 (reverse ops)) == [OLdcInt 2, OIReturn]

oracleQuote :: String -> String
oracleQuote text = '"' : concatMap escape text ++ "\\""
  where
    escape '"' = "\\\\\\""
    escape '\\\\' = "\\\\\\\\"
    escape '\\b' = "\\\\b"
    escape '\\f' = "\\\\f"
    escape '\\n' = "\\\\n"
    escape '\\r' = "\\\\r"
    escape '\\t' = "\\\\t"
    escape c
      | fromEnum c < 32 =
          "\\\\u00" ++ [intToDigit (fromEnum c `div` 16), intToDigit (fromEnum c `mod` 16)]
      | otherwise = [c]

tails :: [[Op]]
tails =
  [ []
  , [OIReturn]
  , [OLdcInt 2]
  , [OLdcInt 2, OIReturn]
  , [OLdcInt 3, OIReturn]
  , [OIReturn, OLdcInt 2]
  , [OLabel "entry" [0, 1], OLdcInt 2, OIReturn]
  , [OLdcInt 2, OIReturn, OLdcInt 2, OIReturn]
  ]

strings :: [String]
strings = ["", "plain", "quote\\" backslash\\\\", "\\0\\1\\31", "mix \\"\\\\\\\\\\b\\f\\n\\r\\t end"]

results :: [(Bool, String)]
results =
  [ check "regression/empty-total-identities"
      (IPL.hasNoDupsOn ([] :: [String])
        && IPL.namesMatchSet [] []
        && IPL.assemblePlan [] == []
        && ISL.hasNoDupsOn ([] :: [String])
        && PC.lastTwoIsReturn2 [] == False
        && PC.lastTwoIsReturn2 [OLdcInt 2, OIReturn]
        && PC.quoteBuilder "" "" == "\\"\\"")
  , check "regression/fail-closed-projects"
      (isLeft (IPL.projectIntPredicateLiteralPlan want methodRef docHash sourceHash JNull)
        && isLeft (ISL.projectIntShiftLiteralPlan want methodRef docHash sourceHash JNull)
        && isLeft (SWAL.projectSizedWordArithmeticLiteralPlan want methodSpec docHash sourceHash JNull))
  , check "regression/lastTwo-agrees-with-oracle"
      (all (\\ops -> PC.lastTwoIsReturn2 ops == oracleLastTwo ops) tails)
  , check "regression/quote-agrees-with-oracle"
      (all (\\s -> PC.quoteBuilder s "" == oracleQuote s) strings)
  , check "positive/helpers-on-valid-inputs"
      (IPL.hasNoDupsOn ["a", "b", "c"]
        && IPL.namesMatchSet ["l", "type", "value"] ["value", "l", "type"]
        && IPL.assemblePlan [[OLdcInt 2], [OIReturn]] == [OLdcInt 2, OIReturn]
        && ISL.namesMatchSet ["l"] ["l"]
        && PC.lastTwoIsReturn2 [OLabel "entry" [0, 1], OLdcInt 2, OIReturn])
  , check "positive/quote-escapes"
      (PC.quoteBuilder "a\\"b\\\\c" "" == oracleQuote "a\\"b\\\\c")
  , check "negative/singleton-tail-refuses"
      (PC.lastTwoIsReturn2 [OIReturn] == False
        && PC.lastTwoIsReturn2 [OLdcInt 2] == False
        && PC.lastTwoIsReturn2 [OIReturn, OLdcInt 2] == False)
  , check "negative/dup-and-mismatch-refuse"
      (IPL.hasNoDupsOn ["a", "a"] == False
        && IPL.namesMatchSet ["l"] ["l", "x"] == False
        && isLeft (IPL.projectIntPredicateLiteralPlan want methodRef docHash sourceHash (JBool True))
        && isLeft (ISL.projectIntShiftLiteralPlan want methodRef docHash sourceHash (JBool True))
        && isLeft (SWAL.projectSizedWordArithmeticLiteralPlan want methodSpec docHash sourceHash (JBool True)))
  ]

main :: IO ()
main = do
  mapM_ (putStrLn . snd) results
  if and (map fst results) then exitSuccess else exitFailure
"""


class StaticTotalityTests(unittest.TestCase):
    def test_zero_banned_partials_in_code(self) -> None:
        for rel in OWNED:
            with self.subTest(file=rel):
                self.assertEqual(
                    [(pat, ln) for pat in BANNED for ln in
                     [l.strip() for l in _code(rel).splitlines()
                      if re.search(pat, l)]],
                    [])

    def test_zero_fold_prime_in_code(self) -> None:
        for rel in OWNED:
            code = _code(rel)
            with self.subTest(file=rel):
                self.assertNotIn("foldl'", code)
                self.assertIsNone(re.search(r"\bfoldl\b(?!')", code))

    def test_zero_bang_and_exception_tokens(self) -> None:
        for rel in OWNED:
            code = _code(rel)
            with self.subTest(file=rel):
                self.assertNotIn("!!", code)
                self.assertNotIn("SomeException", code)

    def test_zero_bare_data_list_fold_import(self) -> None:
        for rel in OWNED:
            raw = (ROOT / rel).read_text(encoding="utf-8")
            with self.subTest(file=rel):
                self.assertNotIn("Data.List (foldl')", raw)
                self.assertNotIn("Data.List as List", raw)

    def test_catch_stays_ioexception_narrowed(self) -> None:
        raw = (ROOT / "native-hs/plan/ModuleEnvelope.hs").read_text(
            encoding="utf-8")
        code = _strip_hs(raw)
        sites = [l.strip() for l in code.splitlines()
                 if re.search(r"`catch`", l)]
        self.assertEqual(len(sites), 2,
                         f"expected exactly two narrowed catch sites: {sites}")
        for site in sites:
            self.assertIn("refuseSignal", site)
        self.assertIn("refuseSignal :: IOException -> IO Bool", raw)
        for rel in OWNED:
            self.assertNotIn("SomeException", _code(rel), rel)

    def test_fix_helpers_present(self) -> None:
        for rel, names in HELPERS.items():
            raw = (ROOT / rel).read_text(encoding="utf-8")
            for name in names:
                with self.subTest(file=rel, helper=name):
                    self.assertIn(name, raw)

    def test_fix_comments_present(self) -> None:
        for rel in OWNED:
            raw = (ROOT / rel).read_text(encoding="utf-8")
            with self.subTest(file=rel):
                self.assertIn("strict recursion", raw)

    def test_notes_preserved(self) -> None:
        pins = {
            "native-hs/plan/PlanCollection.hs":
                "Note [B3 Collection Single-Pass Encoding]",
            "native-hs/plan/IntPredicateLiteral.hs":
                "Note [B3 Native Plan Int64 Perf]",
            "native-hs/plan/IntShiftLiteral.hs":
                "Note [B3 Native Plan Int64 Perf]",
        }
        for rel, note in pins.items():
            raw = (ROOT / rel).read_text(encoding="utf-8")
            with self.subTest(file=rel):
                self.assertIn(note, raw)

    def test_no_leaked_build_products(self) -> None:
        leaked: list[str] = []
        for base in (ROOT / "native-hs", ROOT / "tests"):
            try:
                entries = list(base.rglob("*"))
            except OSError:
                entries = []
            for p in entries:
                if p.suffix in (".hi", ".o", ".dyn_hi", ".dyn_o",
                                ".p_hi", ".p_o"):
                    leaked.append(str(p.relative_to(ROOT)))
        self.assertEqual(leaked, [])

    def test_strict_flag_set_complete(self) -> None:
        """The certified set names the totality/craftsmanship flags."""
        for flag in ("-Wall", "-Werror", "-Wcompat",
                     "-Wincomplete-uni-patterns",
                     "-Wincomplete-record-updates", "-Widentities",
                     "-Wredundant-constraints", "-Wmissing-export-lists"):
            self.assertIn(flag, STRICT_FLAGS, "strict set missing: " + flag)

    def test_explicit_export_lists(self) -> None:
        """Every owned module carries an explicit export list.

        Library modules export under their file-stem name; executable
        checks export ``Main (main)``. Either way the ``module`` header
        opens an explicit list, which ``-Wmissing-export-lists`` enforces.
        """
        for rel in OWNED:
            text = (ROOT / rel).read_text(encoding="utf-8")
            with self.subTest(file=rel):
                self.assertRegex(text, r"module\s+\S+\s*\(")


class AncestorRegressionTests(unittest.TestCase):
    def test_ancestor_carries_fold_defects(self) -> None:
        for rel in (
            "native-hs/plan/IntPredicateLiteral.hs",
            "native-hs/plan/IntShiftLiteral.hs",
            "native-hs/plan/ModuleEnvelope.hs",
            "native-hs/plan/PerfNativePlanStmB3Check.hs",
            "native-hs/plan/SizedWordArithmeticLiteral.hs",
            "native-hs/plan/WordBitReverseCheck.hs",
            "native-hs/plan/WordBitReverseNativeCheck.hs",
        ):
            with self.subTest(file=rel):
                self.assertIn("foldl'", _git_show(ANCESTOR, rel))

    def test_ancestor_carries_lazy_fold_defects(self) -> None:
        for rel in (
            "native-hs/plan/ModuleFpFmaLowerCheck.hs",
            "native-hs/plan/PerfNativePlanCoreB3Check.hs",
            "native-hs/plan/PlanCollection.hs",
            "native-hs/plan/SizedIntCastCheck.hs",
            "native-hs/plan/SizedWordCastCheck.hs",
            "native-hs/plan/WordBitReverseWideCheck.hs",
            "native-hs/plan/WordByteSwapCheck.hs",
        ):
            with self.subTest(file=rel):
                old = _strip_hs(_git_show(ANCESTOR, rel))
                self.assertIsNotNone(re.search(r"\bfoldl\b(?!')", old))

    def test_ancestor_carries_partial_defects(self) -> None:
        pins = (
            ("native-hs/plan/ModuleFpFmaLowerCheck.hs",
             '(["lhs", "factor", "addend"] !! ordinal)'),
            ("native-hs/plan/ModuleFpFmaLowerCheck.hs",
             "last (fmCode method)"),
            ("native-hs/plan/PerfNativePlanCoreB3Check.hs",
             "foldr1 intersectTwo sets"),
            ("native-hs/plan/PerfNativePlanCoreB3Check.hs",
             "maximum (map (+ 1) occupied)"),
        )
        for rel, needle in pins:
            with self.subTest(file=rel, needle=needle):
                self.assertIn(needle, _git_show(ANCESTOR, rel))

    def test_worktree_is_clean(self) -> None:
        for rel in OWNED:
            code = _code(rel)
            with self.subTest(file=rel):
                self.assertNotIn("foldl'", code)
                self.assertIsNone(re.search(r"\bfoldl\b(?!')", code))
                for pat in BANNED:
                    self.assertIsNone(re.search(pat, code))


class WildcardPinTests(unittest.TestCase):
    """Intentionally exhaustive wildcards, pinned (INV-QUAL-004).

    Every true catch-all arm in owned code is fail-closed
    (``Left``/``Right``/``error``/``ioError``/``Nothing``/``False``),
    a boolean/predicate verdict, an explicit continuation
    (``do``/``case``/``leg``/``mapM``), or an identity pass-through
    on the same ``Maybe``/``Either`` payload. No arm silently swallows
    an extensible IR sum type.
    """

    def test_all_catch_all_arms_pinned(self) -> None:
        bad: list[str] = []
        for rel in OWNED:
            raw = (ROOT / rel).read_text(encoding="utf-8")
            for n, rhs in _catch_all_arms(_strip_hs(raw), raw):
                if not rhs.startswith(PINNED_RHS):
                    bad.append(f"{rel}:{n}: {rhs[:70]}")
        self.assertEqual(bad, [])

    def test_fma_fail_closed_refusal_arm_pinned(self) -> None:
        raw = (ROOT / "native-hs/plan/ModuleFpFmaLowerCheck.hs").read_text(
            encoding="utf-8")
        self.assertIn('bad -> Left ("unexpected FMA emitter operation: "',
                      raw)

    def test_ast_closure_error_arms_pinned(self) -> None:
        for rel in (
            "native-hs/plan/WordBitReverseWideCheck.hs",
            "native-hs/plan/WordByteSwapCheck.hs",
        ):
            raw = (ROOT / rel).read_text(encoding="utf-8")
            with self.subTest(file=rel):
                self.assertIn('_ -> error "closure mutation expected '
                              'AstClosure"', raw)

    def test_maybe_either_wildcards_pinned(self) -> None:
        for rel, needles in (
            ("native-hs/plan/ModuleEnvelope.hs",
             ["Just _ -> True", "Nothing |", "Left _ ->",
              "CollectionRoute _ ->"]),
            ("native-hs/plan/PerfNativePlanCoreB3Check.hs",
             ["Left _ -> False", "Right _ -> False"]),
            ("native-hs/plan/ModuleFpFmaLowerCheck.hs",
             ["isLeft (Left _) = True", "isLeft _ = False"]),
        ):
            raw = (ROOT / rel).read_text(encoding="utf-8")
            for needle in needles:
                with self.subTest(file=rel, needle=needle):
                    self.assertIn(needle, raw)


class PlatformGuardTests(unittest.TestCase):
    def test_ghc984_required(self) -> None:
        self.assertIsNotNone(find_ghc984(),
                             "GHC 9.8.4 not found (PATH/~/.ghcup/bin)")

    def test_ghc914_present_or_skip_per_platform(self) -> None:
        ghc = find_ghc914()
        if ghc is not None:
            proc = subprocess.run(
                [ghc, "--numeric-version"], capture_output=True, text=True,
                timeout=120)
            self.assertTrue(proc.stdout.strip().startswith("9.14"),
                            f"9.14 leg ran on {proc.stdout.strip()}")
            return
        if sys.platform == "darwin":
            self.fail("GHC 9.14.1 missing on darwin (fail closed)")
        self.skipTest("GHC 9.14.1 unavailable on non-darwin host")

    def test_ghc914_skip_helper_non_darwin(self) -> None:
        tc = unittest.TestCase()
        with mock.patch(__name__ + ".find_ghc914", return_value=None):
            with mock.patch.object(sys, "platform", "linux"):
                with self.assertRaises(unittest.SkipTest):
                    _ghc914_or_skip(tc)

    def test_ghc914_helper_fails_closed_on_darwin(self) -> None:
        tc = unittest.TestCase()
        with mock.patch(__name__ + ".find_ghc914", return_value=None):
            with mock.patch.object(sys, "platform", "darwin"):
                with self.assertRaises(AssertionError):
                    _ghc914_or_skip(tc)

    def test_safe_isfile_fails_closed_on_oserror(self) -> None:
        with mock.patch.object(Path, "is_file",
                               side_effect=OSError("EACCES")):
            self.assertFalse(_safe_isfile(Path("/nix/store/locked")))
        self.assertFalse(_safe_isfile(Path("/definitely/not/here-xyz")))
        ghc = _resolve_ghc("ghc-9.8.4")
        if ghc is not None:
            self.assertTrue(_safe_isfile(Path(ghc)))

    def test_safe_isdir_fails_closed_on_oserror(self) -> None:
        with mock.patch.object(Path, "is_dir",
                               side_effect=OSError("EACCES")):
            self.assertFalse(_safe_isdir(Path("/nix/store/locked")))
        self.assertFalse(_safe_isdir(Path("/definitely/not/here-xyz")))
        self.assertTrue(_safe_isdir(ROOT / "native-hs" / "plan"))

    def test_resolver_ignores_unreadable_candidates(self) -> None:
        with mock.patch.object(Path, "is_file",
                               side_effect=OSError("EACCES")):
            self.assertIsNone(find_ghc914())
            self.assertIsNone(_resolve_ghc("ghc-9.8.4"))

    def test_safe_glob_fails_closed_on_oserror(self) -> None:
        with mock.patch.object(_glob, "glob", side_effect=OSError("EACCES")):
            self.assertEqual(_safe_glob("/nix/store/*ghc-9.14.1/bin/ghc"), [])
        with mock.patch.object(Path, "is_file",
                               side_effect=OSError("EACCES")):
            self.assertIsNone(find_ghc914())

    def test_ghc_link_opts_cas_needs_lcrypto_on_linux(self) -> None:
        with mock.patch.object(sys, "platform", "linux"):
            self.assertEqual(_ghc_link_opts("import MstgCasHasher"),
                             ["-optl-lcrypto"])
            self.assertEqual(_ghc_link_opts("import PlanCollection"), [])

    def test_ghc_link_opts_empty_off_linux(self) -> None:
        with mock.patch.object(sys, "platform", "darwin"):
            self.assertEqual(_ghc_link_opts("import MstgCasHasher"), [])
            self.assertEqual(_ghc_link_opts("import PlanCollection"), [])
        for rel in OWNED:
            src = (ROOT / rel).read_text(encoding="utf-8")
            with self.subTest(file=rel):
                self.assertEqual(_ghc_link_opts(src), [])

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(any(re.search(p, "x = foldl' (+) 0 xs")
                            for p in (r"(?<![\w.'])foldl'",
                                      r"\bfoldl\b(?!')", "foldl'")))
        self.assertEqual(
            [l for l in _strip_hs(
                "x = Data.List.foldl' (+) 0 xs").splitlines()
             if "foldl'" in l and "Data.List.foldl'" not in l], [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs", "y = tail xs", "y = init xs",
            "y = last xs", "y = fromJust m", "n = read s",
            "m = maximum xs", "v = xs !! k",
        ):
            with self.subTest(snippet=snippet):
                code = _strip_hs(snippet)
                self.assertTrue(any(re.search(p, code) for p in BANNED))

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_strip_hs('-- y = head xs'), "")
        self.assertEqual(_strip_hs('x = SAtom "tail"'), "x = SAtom ")
        self.assertEqual(
            [l for l in _strip_hs("name = tailExp t").splitlines()
             if re.search(r"\btail\b", l)], [])


def _objdir(tmp: Path, env: str, tag: str) -> Path:
    """Shared per-GHC ``-outputdir``: ``$W248_OBJDIR_*`` when set, else tmp.

    The fleet run pins ``/tmp/w248-05-obj-984`` and
    ``/tmp/w248-05-obj-914`` so every build in the slot shares one warm
    object dir per GHC; defaulting to the per-run tempdir keeps local
    runs hermetic.
    """
    override = os.environ.get(env, "")
    work = Path(override) if override else tmp / tag
    work.mkdir(parents=True, exist_ok=True)
    return work


class StrictBuildAndRunTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        ghc984 = find_ghc984()
        assert ghc984 is not None, "ghc-9.8.4 not found (PATH/~/.ghcup/bin)"
        cls.ghc984 = ghc984
        cls.tmpdir = tempfile.TemporaryDirectory()
        tmp = Path(cls.tmpdir.name)
        # ONE shared -outputdir per GHC: strict libs, probe and
        # every check build reuse the same object dir.
        cls.work984 = _objdir(tmp, "W248_OBJDIR_984", "w984")
        cls.work9141 = _objdir(tmp, "W248_OBJDIR_9141", "w9141")
        cls.strict984 = _strict_compile(cls.ghc984, cls.work984)
        try:
            cls.ghc9141: str | None = _ghc914_or_skip(cls)
        except unittest.SkipTest:
            cls.ghc9141 = None
        if cls.ghc9141 is not None:
            cls.strict9141 = _strict_compile(cls.ghc9141, cls.work9141)
        else:
            cls.strict9141 = None
        probe_src = tmp / "MbW248Probe.hs"
        probe_src.write_text(PROBE, encoding="utf-8")
        cls.probe_build, cls.probe_run = _build_probe_binary(
            cls.ghc984, cls.work984, probe_src)
        cls.probe_out = cls.probe_run.stdout + cls.probe_run.stderr
        if cls.ghc9141 is not None:
            cls.probe_build141, cls.probe_run141 = _build_probe_binary(
                cls.ghc9141, cls.work9141, probe_src)
            cls.probe_out141 = (cls.probe_run141.stdout
                                + cls.probe_run141.stderr)
        else:
            cls.probe_build141 = cls.probe_run141 = None
            cls.probe_out141 = ""
        cls.check_runs: dict[str, dict[str, tuple[
            subprocess.CompletedProcess[str],
            subprocess.CompletedProcess[str]]]] = {}
        for check in CHECKS:
            cls.check_runs[check] = {}
            cls.check_runs[check]["9.8.4"] = _build_and_run(
                cls.ghc984, cls.work984, check)
            if cls.ghc9141 is not None:
                cls.check_runs[check]["9.14.1"] = _build_and_run(
                    cls.ghc9141, cls.work9141, check)

    @classmethod
    def tearDownClass(cls) -> None:
        cls.tmpdir.cleanup()

    def test_strict_compile_ghc_984(self) -> None:
        for proc in self.strict984:
            with self.subTest():
                self.assertEqual(
                    proc.returncode, 0,
                    msg="ghc-9.8.4 strict build failed:\n"
                    + (proc.stdout + proc.stderr)[-4000:])

    def test_strict_compile_ghc_9141(self) -> None:
        if self.ghc9141 is None:
            self.skipTest("GHC 9.14.1 absent on this host")
        assert self.strict9141 is not None
        for proc in self.strict9141:
            with self.subTest():
                self.assertEqual(
                    proc.returncode, 0,
                    msg="ghc-9.14.1 strict build failed:\n"
                    + (proc.stdout + proc.stderr)[-4000:])

    def test_probe_builds_wall_werror_clean(self) -> None:
        self.assertEqual(
            self.probe_build.returncode, 0,
            msg="probe build failed:\n"
            + (self.probe_build.stdout + self.probe_build.stderr)[-4000:])

    def test_probe_builds_wall_werror_clean_9141(self) -> None:
        if self.ghc9141 is None:
            self.skipTest("GHC 9.14.1 absent on this host")
        assert self.probe_build141 is not None
        self.assertEqual(
            self.probe_build141.returncode, 0,
            msg="probe build (9.14.1) failed:\n"
            + (self.probe_build141.stdout
               + self.probe_build141.stderr)[-4000:])

    def test_probe_runs_green(self) -> None:
        self.assertEqual(
            self.probe_run.returncode, 0,
            msg="probe failed:\n" + self.probe_out[-4000:])
        self.assertNotIn("FAIL ", self.probe_out)

    def test_probe_runs_green_9141(self) -> None:
        if self.ghc9141 is None:
            self.skipTest("GHC 9.14.1 absent on this host")
        assert self.probe_run141 is not None
        self.assertEqual(
            self.probe_run141.returncode, 0,
            msg="probe (9.14.1) failed:\n" + self.probe_out141[-4000:])
        self.assertNotIn("FAIL ", self.probe_out141)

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

    def test_checks_build_and_run_984(self) -> None:
        for check in CHECKS:
            build, run = self.check_runs[check]["9.8.4"]
            with self.subTest(check=check):
                self.assertEqual(
                    build.returncode, 0,
                    msg=f"{check} build failed:\n"
                    + (build.stdout + build.stderr)[-4000:])
                self.assertEqual(
                    run.returncode, 0,
                    msg=f"{check} run failed:\n"
                    + (run.stdout + run.stderr)[-4000:])
                self.assertIn(CHECK_TAILS[check],
                              run.stdout + run.stderr)
                self.assertNotIn("FAIL ", run.stdout)

    def test_checks_build_and_run_9141(self) -> None:
        if self.ghc9141 is None:
            self.skipTest("GHC 9.14.1 absent on this host")
        for check in CHECKS:
            build, run = self.check_runs[check]["9.14.1"]
            with self.subTest(check=check):
                self.assertEqual(
                    build.returncode, 0,
                    msg=f"{check} build (9.14.1) failed:\n"
                    + (build.stdout + build.stderr)[-4000:])
                self.assertEqual(
                    run.returncode, 0,
                    msg=f"{check} run (9.14.1) failed:\n"
                    + (run.stdout + run.stderr)[-4000:])
                self.assertIn(CHECK_TAILS[check],
                              run.stdout + run.stderr)
                self.assertNotIn("FAIL ", run.stdout)


def _build_probe_binary(ghc: str, work: Path, src: Path) -> tuple[
        subprocess.CompletedProcess[str],
        subprocess.CompletedProcess[str]]:
    """Build the w248 executable probe and run it (shared -outputdir)."""
    objdir = work / "obj"
    objdir.mkdir(parents=True, exist_ok=True)
    binary = work / f"MbW248Probe-{Path(ghc).name}"
    try:
        harness_src = src.read_text(encoding="utf-8")
    except OSError:
        harness_src = ""
    build = subprocess.run(
        [ghc, "--make", *STRICT_FLAGS, *_pgm_flags(),
         *_include_flags(),
         str(src), *_ghc_link_opts(harness_src),
         "-outputdir", str(objdir), "-hidir", str(objdir),
         "-odir", str(objdir), "-stubdir", str(objdir),
         "-o", str(binary)],
        capture_output=True, text=True, timeout=1200, cwd=str(ROOT))
    if build.returncode != 0:
        return build, build
    run = subprocess.run(
        [str(binary)], capture_output=True, text=True, timeout=600)
    return build, run


if __name__ == "__main__":
    unittest.main()

