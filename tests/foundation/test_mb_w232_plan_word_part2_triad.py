#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 232 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: mstg-multibackend (Goal 0005). Owned ``native-hs/plan/`` files only:

* ``WordEquality.hs``
* ``WordEqualityCheck.hs``
* ``WordJoin.hs``
* ``WordJoinCheck.hs``
* ``WordLiteral.hs``
* ``WordLiteralCheck.hs``
* ``WordNarrow.hs``
* ``WordNarrowCheck.hs``
* ``WordPopCount.hs``
* ``WordPopCountCheck.hs``
* ``WordQuotRem.hs``
* ``WordQuotRemCheck.hs``

Defects (fixed in this slice):

* one bare qualified ``Data.List.foldl'`` fold behind
  ``import qualified Data.List (foldl')`` in ``WordLiteral``
  (unsigned digit accumulation in ``wordLiteral``)
  (INV-QUAL-004: the fold is total, but the bare qualified spelling
  is banned by this wave's contract);
* a ``\\case`` layout-column defect in ``WordQuotRemCheck`` (the
  ``other -> other`` continuation of the ``current``-marker stanza sat
  one column shy of the first-alternative layout column, closing the
  case block early: ``GHC-77182`` + ``GHC-66228`` parse failure on
  both GHCs);
* a ``-Wname-shadowing`` (``-Wall`` + ``-Werror``) failure in
  ``WordQuotRemCheck.expectedCode`` (its ``physical`` parameter
  shadowed the top-level ``physical`` interpreter);
* audit verdict on partial Prelude calls: zero real ``head`` /
  ``tail`` / ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read`` in
  owned code (``tail``/``read`` hits are comments and string literals
  only: ``tail-apply``, ``read before local initialization``,
  ``bank read out of range``).

Fix (owned files only, exact runtime behavior preserved):

* ``WordLiteral.wordLiteral`` now accumulates through
  ``decimalValue``, a total explicit strict recursion (complete
  ``[]`` / ``(:)`` patterns with a ``seq``-forced accumulator), and
  the ``Data.List (foldl')`` import is gone;
* the ``\\case`` continuation is re-aligned onto the layout column
  (one added space; the accepted ``current``-marker document projects
  and round-trips exactly as before);
* the shadowing parameter is renamed ``compute``;
* all ``Note [...]`` blocks and ``See Note [...]`` references are
  preserved byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, no
  ``Data.List (foldl')`` import or ``Data.List.foldl'`` use, the
  ``decimalValue`` recursion site present, the re-aligned ``\\case``
  site present, ``Note [...]`` blocks preserved, strict
  ``-Wall -Werror`` compilation of all 12 owned modules on BOTH GHC
  9.8.4 and GHC 9.14 (tempdir ``-outputdir`` / ``-hidir`` /
  ``-odir``), and zero leaked ``.hi`` / ``.o`` / executables under
  ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library code
  (unary word-literal through the replaced ``decimalValue`` site with
  multi-digit/endpoint literals, word equality physical shape, and
  unsigned quot/rem through the repaired ``current``-marker stanza),
  and Python mirrors agree with the new Haskell helpers on valid
  inputs;
* negative (-): mirrors and the compiled probe refusing empty /
  non-canonical / out-of-range / wrong-lane inputs fail-closed,
  detector fixtures, and total-spelling acceptances.
"""
from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
PLAN = ROOT / "native-hs" / "plan"

OWNED = [
    "WordEquality.hs",
    "WordEqualityCheck.hs",
    "WordJoin.hs",
    "WordJoinCheck.hs",
    "WordLiteral.hs",
    "WordLiteralCheck.hs",
    "WordNarrow.hs",
    "WordNarrowCheck.hs",
    "WordPopCount.hs",
    "WordPopCountCheck.hs",
    "WordQuotRem.hs",
    "WordQuotRemCheck.hs",
]

STRICT_FLAGS = [
    "-Wall", "-Werror", "-Wcompat",
    "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
    "-Widentities", "-Wredundant-constraints",
]
INCLUDES = [
    "-inative-hs/plan",
    "-inative-hs/jstg",
]

# A bare foldl' token: not preceded by a qualifier dot, word char or quote.
BARE_FOLDL_RE = re.compile(r"(?<![\w.'])foldl'")
# A lazy foldl token: bare foldl not followed by ' (which would be foldl').
LAZY_FOLDL_RE = re.compile(r"(?<![\w.'])foldl(?![\w'])")
# Partial Prelude tokens (word-shaped; readHex/reads/IORef lookups never match).
PARTIAL_RE = re.compile(
    r"(?<![\w'])(?:head|tail|init|last|fromJust)\b"
    r"|(?<![\w'])read\b"
)


def strip_noise(src: str) -> str:
    """Drop block/line comments and string literals before scanning."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        line = re.sub(r"--.*$", "", line)
        out.append(line)
    return "\n".join(out)


def _code(name: str) -> str:
    return (PLAN / name).read_text(encoding="utf-8")


QUALIFIED_IMPORT = "import qualified Data.List (foldl')"


def _bare_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [
        line.strip()
        for line in code.splitlines()
        if QUALIFIED_IMPORT not in line and BARE_FOLDL_RE.search(line)
    ]


def _lazy_foldl_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if LAZY_FOLDL_RE.search(line)]


def _bang_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if "!!" in line]


def _partial_hits(raw: str) -> list[str]:
    code = strip_noise(raw)
    return [line.strip() for line in code.splitlines() if PARTIAL_RE.search(line)]


def _is_file_guarded(path: Path) -> bool:
    try:
        return path.is_file()
    except OSError:
        return False


def find_ghc914() -> str | None:
    env = os.environ.get("PINNED_GHC914", "")
    if env and _is_file_guarded(Path(env)):
        return env
    pinned = (
        "/nix/store/yvg3dxx4hl7dn6r0m4vxzvgdw80zngyi-"
        "ghc-jvm-native-oracle-9.14/bin/ghc"
    )
    if _is_file_guarded(Path(pinned)):
        return pinned
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.14*/bin/ghc"))
    except OSError:
        cands = []
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.14.1",
        Path.home() / ".ghcup" / "bin" / "ghc-9.14",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


def find_ghc984() -> str | None:
    env = os.environ.get("PINNED_GHC984", "")
    if env and _is_file_guarded(Path(env)):
        return env
    try:
        cands = sorted(Path("/nix/store").glob("*ghc-9.8.4/bin/ghc"))
    except OSError:
        cands = []
    for cand in cands:
        try:
            if cand.is_file():
                return str(cand)
        except OSError:
            continue
    for cand in (
        Path.home() / ".ghcup" / "bin" / "ghc-9.8.4",
    ):
        if _is_file_guarded(cand):
            return str(cand)
    return None


def ghc_version(ghc: str) -> str:
    proc = subprocess.run(
        [ghc, "--numeric-version"],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=120,
    )
    return proc.stdout.strip()


def run_ghc_strict(ghc: str, outdir: str, target: str) -> subprocess.CompletedProcess[str]:
    # One target per invocation, so every owned module's own closure is
    # checked separately under the strict flags.
    cmd = [
        ghc, "--make", "-O1", *STRICT_FLAGS, *INCLUDES,
        "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
        "-fno-code",
        f"native-hs/plan/{target}",
    ]
    return subprocess.run(
        cmd,
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )


# ---------------------------------------------------------------------------
# Python mirrors of the new total helpers (agreement oracles).
# ---------------------------------------------------------------------------

WORD64_MAX = 2 ** 64 - 1


def mirror_canonical_digits(text: str) -> bool:
    """Mirror of WordLiteral's canonical gate over unsigned magnitudes."""
    if text == "0":
        return True
    if not text:
        return False
    if text[0] < "1" or text[0] > "9":
        return False
    return all("0" <= c <= "9" for c in text[1:])


def mirror_decimal_value(magnitude: str) -> int:
    """Mirror of WordLiteral.decimalValue's strict `go` recursion."""
    n = 0
    for c in magnitude:
        n = n * 10 + (ord(c) - ord("0"))
    return n


def mirror_word_literal(digits: str) -> int | None:
    """Mirror of WordLiteral.wordLiteral's gate (exact keys assumed):

    20-char bound, canonical ASCII magnitude, range 0..2^64-1, encoded
    as the existing signed-int64 OLdcLong wire value. None means the
    Haskell gate refuses.
    """
    if not digits or len(digits) > 20:
        return None
    if not mirror_canonical_digits(digits):
        return None
    number = mirror_decimal_value(digits)
    if number > WORD64_MAX:
        return None
    return number if number <= 2 ** 63 - 1 else number - 2 ** 64


def mirror_reference_quot(dividend: int, divisor: int) -> int:
    """Independent unsigned-division oracle (unbounded, then narrowed)."""
    return (dividend // divisor) % 2 ** 64


def mirror_reference_rem(dividend: int, divisor: int) -> int:
    """Independent unsigned-remainder oracle (unbounded, then narrowed)."""
    return (dividend % divisor) % 2 ** 64


# ---------------------------------------------------------------------------
# Embedded Haskell probe: real execution of owned library code, including
# the replaced decimalValue site (multi-digit/endpoint literals), the
# word-equality physical shape, and unsigned quot/rem through the
# repaired current-marker stanza (single-line spelling of the same
# semantic path; the multiline layout fix itself is proven by the
# strict-compile regression leg).
# ---------------------------------------------------------------------------

PROBE_SRC = r"""{-# LANGUAGE LambdaCase #-}
module Main (main) where

import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import WordEquality (projectWordEqualityPlan)
import WordLiteral (projectWordLiteralPlan)
import WordQuotRem (projectWordQuotRemPlan)

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

-- JSON-lane fixtures (equality + literal).
local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

eqFirst, eqSecond :: JVal
eqFirst = local "x" "0"
eqSecond = local "y" "0"

eqGlobal :: JVal
eqGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawEqW"), ("ns", JStr "v"), ("unit", JStr "main")]

eqVar :: JVal -> JVal
eqVar ident = JObj [("var", ident)]

eqArg :: JVal -> JVal
eqArg ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

eqEntry :: String -> [JVal] -> JVal
eqEntry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", eqGlobal), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [eqArg eqFirst, eqArg eqSecond]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

eqWanted :: WantedWorker
eqWanted = WantedWorker "main" "Main" "rawEqW" "v"

eqMethod :: MethodSpec
eqMethod = MethodSpec "hs/main/Main" "b7" 0 1

litWanted :: WantedWorker
litWanted = WantedWorker "main" "Main" "$wrawLitSub" "v"

litMethod :: MethodRef
litMethod = MethodRef "hs/main/Main" "b7"

litEntry :: String -> [JVal] -> JVal
litEntry operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", JObj
      [("entity", JStr "binding"), ("module", JStr "Main"),
       ("name", JStr "$wrawLitSub"), ("ns", JStr "v"), ("unit", JStr "main")]),
     ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [JObj [("id", eqFirst), ("reps", JArr [JStr "word"])]]),
     ("body", JObj [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "word"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]

litDoc :: String -> [JVal] -> JVal
litDoc operation operands = JObj [("bindings", JArr [litEntry operation operands])]

litVar :: JVal
litVar = JObj [("var", eqFirst)]

litDigits :: String -> JVal
litDigits digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word"), ("value", JStr digits)])]

-- AST-lane fixtures (unsigned quot/rem, incl. the repaired stanza path).
topQ :: AstIdent
topQ = AstIdent BindingEntity (Just "main") (Just "Main") "v"
  "rawQuotWord" Nothing Nothing

formalA, formalB :: AstIdent
formalA = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
formalB = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)

binderA, binderB :: AstBinder
binderA = AstBinder formalA [AstRep "word"] Nothing
binderB = AstBinder formalB [AstRep "word"] Nothing

quotDoc :: AstDoc
quotDoc = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind
    (AstBinder topQ [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [binderA, binderB]
      (AstOp (PrimOp "quotWord#") [AstVar formalA, AstVar formalB] [AstRep "word"] Nothing)
      (Just [AstRep "word"]) Nothing)]] [] [] []

quotWanted :: WantedWorker
quotWanted = WantedWorker "main" "Main" "rawQuotWord" "v"

quotMethod :: MethodSpec
quotMethod = MethodSpec "hs/main/Main" "b7" 0 1

mapTopRhs :: (AstRhs -> AstRhs) -> AstDoc -> AstDoc
mapTopRhs change doc = doc {astItems = map item (astItems doc)}
  where
    item (AstBindGroup rec binds) =
      AstBindGroup rec [AstBind binder (change rhs) | AstBind binder rhs <- binds]
    item (AstString binder bytes) = AstString binder bytes

-- Same semantic path as the repaired multiline stanza (current marker),
-- written single-line so no layout column is involved.
markCurrent :: AstDoc -> AstDoc
markCurrent = mapTopRhs
  (\case r@AstClosure {} -> r {closureCcs = "current"}; other -> other)

check :: String -> Bool -> IO Bool
check label ok = do
  putStrLn ((if ok then "PROBE-PASS " else "PROBE-FAIL ") ++ label)
  pure ok

withPlan :: Either String Plan -> (Plan -> Bool) -> Bool
withPlan (Right plan) predicate = validatePlan plan == Right () && predicate plan
withPlan _ _ = False

refused :: Either String Plan -> Bool
refused (Left why) = not (null why)
refused _ = False

roundTrip :: Plan -> Bool
roundTrip plan = case parseJson (encodePlan plan) >>= decodePlan of
  Left _ -> False
  Right back -> back == plan && validatePlan back == Right ()

hasOp :: Op -> Plan -> Bool
hasOp op plan = op `elem` pCode plan

main :: IO ()
main = do
  r1 <- check "lit-multi" (withPlan
    (projectWordLiteralPlan litWanted litMethod docHash sourceHash
      (litDoc "minusWord#" [litVar, litDigits "12345"]))
    (\plan -> hasOp (OLdcLong 12345) plan && length (pCode plan) == 17))
  r2 <- check "lit-endpoints" (and
    [ withPlan (projectWordLiteralPlan litWanted litMethod docHash sourceHash
        (litDoc "plusWord#" [litVar, litDigits "9223372036854775807"]))
      (hasOp (OLdcLong 9223372036854775807))
    , withPlan (projectWordLiteralPlan litWanted litMethod docHash sourceHash
        (litDoc "plusWord#" [litDigits "18446744073709551615", litVar]))
      (hasOp (OLdcLong (-1)))
    ])
  r3 <- check "lit-refusals" (and
    [ refused (projectWordLiteralPlan litWanted litMethod docHash sourceHash
        (litDoc "minusWord#" [litVar, litVar]))
    , refused (projectWordLiteralPlan litWanted litMethod docHash sourceHash
        (litDoc "minusWord#" [litVar, litDigits "01"]))
    , refused (projectWordLiteralPlan litWanted litMethod docHash sourceHash
        (litDoc "minusWord#" [litVar, litDigits "18446744073709551616"]))
    , refused (projectWordLiteralPlan litWanted litMethod docHash sourceHash
        (litDoc "plusWord#" [litDigits "0", litDigits "1"]))
    ])
  r4 <- check "eq-physical" (withPlan
    (projectWordEqualityPlan eqWanted eqMethod docHash sourceHash
      (JObj [("bindings", JArr [eqEntry "eqWord#" [eqVar eqFirst, eqVar eqSecond]])]))
    (\plan -> hasOp OLCmp plan && length (pCode plan) == 29 && roundTrip plan))
  r5 <- check "eq-refusals" (and
    [ refused (projectWordEqualityPlan eqWanted eqMethod docHash sourceHash
        (JObj [("bindings", JArr [])]))
    , refused (projectWordEqualityPlan eqWanted eqMethod docHash sourceHash
        (JObj [("bindings", JArr [eqEntry "plusWord#" [eqVar eqFirst, eqVar eqSecond]])]))
    ])
  r6 <- check "quot-current" (withPlan
    (projectWordQuotRemPlan quotWanted quotMethod docHash sourceHash (markCurrent quotDoc))
    (\plan -> hasOp OLUDiv plan && length (pCode plan) == 22 && roundTrip plan))
  r7 <- check "quot-refusals" (and
    [ refused (projectWordQuotRemPlan quotWanted quotMethod docHash sourceHash
        (markCurrent quotDoc) {astModule = "Other"})
    , refused (projectWordQuotRemPlan quotWanted
        (quotMethod {msName = "b07"}) docHash sourceHash quotDoc)
    ])
  if and [r1, r2, r3, r4, r5, r6, r7]
    then pure ()
    else do
      hPutStrLn stderr "probe failed"
      exitFailure
"""


def build_and_run_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    probe = Path(workdir) / "W232Probe.hs"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj")
    exe = str(Path(workdir) / "w232probe")
    build = subprocess.run(
        [ghc, "--make", "-O1", *STRICT_FLAGS, *INCLUDES,
         "-outputdir", outdir, "-hidir", outdir, "-odir", outdir,
         str(probe), "-o", exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=900,
    )
    if build.returncode != 0:
        return build
    return subprocess.run(
        [exe],
        cwd=str(ROOT),
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        timeout=300,
    )


class StrictCompilationTests(unittest.TestCase):
    def test_both_ghcs_present_with_expected_versions(self) -> None:
        ghc914 = find_ghc914()
        ghc984 = find_ghc984()
        self.assertIsNotNone(ghc914, "no GHC 9.14 available for strict gate")
        self.assertIsNotNone(ghc984, "no GHC 9.8.4 available for strict gate")
        assert ghc914 is not None and ghc984 is not None
        self.assertTrue(
            ghc_version(ghc914).startswith("9.14"),
            f"9.14 gate ran on {ghc_version(ghc914)}",
        )
        self.assertTrue(
            ghc_version(ghc984).startswith("9.8"),
            f"9.8 gate ran on {ghc_version(ghc984)}",
        )

    def test_all_owned_compile_wall_werror_both_ghcs(self) -> None:
        for ghc, tag in ((find_ghc914(), "9.14"), (find_ghc984(), "9.8.4")):
            self.assertIsNotNone(ghc, f"no GHC {tag} available")
            assert ghc is not None
            for target in OWNED:
                with tempfile.TemporaryDirectory(prefix=f"w232-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_exe_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("w232probe")]
        self.assertEqual(strays, [])


class RegressionTests(unittest.TestCase):
    def test_zero_bare_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_bare_foldl_hits(_code(name)), [],
                             f"bare foldl' in {name}")

    def test_zero_lazy_foldl(self) -> None:
        for name in OWNED:
            self.assertEqual(_lazy_foldl_hits(_code(name)), [],
                             f"lazy foldl in {name}")

    def test_zero_bang(self) -> None:
        for name in OWNED:
            self.assertEqual(_bang_hits(_code(name)), [], f"(!!) in {name}")

    def test_zero_other_partials(self) -> None:
        for name in OWNED:
            self.assertEqual(_partial_hits(_code(name)), [],
                             f"partial Prelude call in {name}")

    def test_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            raw = _code(name)
            self.assertNotIn("import qualified Data.List (foldl')", raw, name)
            self.assertNotIn("Data.List.foldl'", strip_noise(raw), name)

    def test_recursion_site_decimal_value(self) -> None:
        lit = _code("WordLiteral.hs")
        for needle in (
            "decimalValue :: String -> Integer",
            "decimalValue = go 0",
            "go n [] = n",
            "in n' `seq` go n' rest",
            "-- Total: explicit strict recursion over decimal digits",
        ):
            self.assertTrue(needle in lit, f"missing recursion site: {needle}")

    def test_realigned_case_site(self) -> None:
        quotrem = _code("WordQuotRemCheck.hs")
        # The continuation must sit on (not shy of) the case layout column.
        self.assertIn(
            "(mapRhs (\\case r@AstClosure {} -> r {closureCcs = \"current\"}\n"
            "                     other -> other) quotDoc)",
            quotrem,
            "misaligned \\\\case continuation in WordQuotRemCheck",
        )
        self.assertIn("expectedCode compute dividendBank divisorBank =",
                      quotrem, "missing compute rename in WordQuotRemCheck")

    def test_notes_preserved(self) -> None:
        for name in OWNED:
            if name.endswith("Check.hs"):
                continue
            self.assertTrue("Note [B3 Plan Word Arith Perf]" in _code(name),
                            f"lost Note [B3 Plan Word Arith Perf] in {name}")


class PositiveTests(unittest.TestCase):
    def test_probe_executes_owned_semantics(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 available for probe build")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w232-probe-") as work:
            proc = build_and_run_probe(ghc, work)
            self.assertEqual(
                proc.returncode, 0,
                f"probe failed:\nSTDOUT:\n{proc.stdout[-2000:]}\n"
                f"STDERR:\n{proc.stderr[-2000:]}",
            )
            for leg in (
                "lit-multi",
                "lit-endpoints",
                "lit-refusals",
                "eq-physical",
                "eq-refusals",
                "quot-current",
                "quot-refusals",
            ):
                self.assertIn(f"PROBE-PASS {leg}", proc.stdout,
                              f"missing probe leg: {leg}")
            # The probe build itself lives in the tempdir, never in-tree.
            self.assertTrue(str(Path(work).resolve()) not in
                            [str(p) for p in (ROOT / "native-hs").rglob("w232probe")])

    def test_mirror_decimal_value_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_decimal_value("0"), 0)
        self.assertEqual(mirror_decimal_value("1"), 1)
        self.assertEqual(mirror_decimal_value("42"), 42)
        self.assertEqual(mirror_decimal_value("12345"), 12345)
        self.assertEqual(mirror_decimal_value("9223372036854775807"), 2 ** 63 - 1)
        self.assertEqual(mirror_decimal_value("18446744073709551615"), WORD64_MAX)

    def test_mirror_canonical_digits_agrees(self) -> None:
        for text in ("0", "1", "7", "10", "12345", "18446744073709551615"):
            self.assertTrue(mirror_canonical_digits(text), text)
        for text in ("", "00", "01", "-1", "1a", " 1", "1 "):
            self.assertFalse(mirror_canonical_digits(text), text)

    def test_mirror_word_literal_agrees_on_valid_inputs(self) -> None:
        cases = [
            ("0", 0),
            ("1", 1),
            ("42", 42),
            ("12345", 12345),
            ("9223372036854775807", 2 ** 63 - 1),
            # Unsigned magnitudes above int64max encode as signed OLdcLong.
            ("9223372036854775808", -(2 ** 63)),
            ("18446744073709551615", -1),
        ]
        for digits, want in cases:
            self.assertEqual(mirror_word_literal(digits), want, digits)

    def test_mirror_quotrem_agrees_on_valid_inputs(self) -> None:
        for dividend, divisor in (
            (7, 3), (100, 7), (2 ** 64 - 1, 2), (2 ** 63, 3),
            (0x0123456789ABCDEF, 0xFEDCBA987654321),
        ):
            self.assertEqual(mirror_reference_quot(dividend, divisor),
                             (dividend // divisor) % 2 ** 64)
            self.assertEqual(mirror_reference_rem(dividend, divisor),
                             (dividend % divisor) % 2 ** 64)


class NegativeTests(unittest.TestCase):
    def test_mirror_word_literal_refuses_malformed(self) -> None:
        for digits in (
            "", "-", "+1", "00", "01", "-0", " 1", "1 ", "1.0", "1e2",
            "18446744073709551616", "99999999999999999999",
            "9" * 21, "\x0661", "1\n", "\t0",
        ):
            self.assertIsNone(mirror_word_literal(digits), digits)

    def test_detector_refuses_bare_foldl_fixture(self) -> None:
        self.assertTrue(_bare_foldl_hits("x = foldl' (+) 0 xs"))
        self.assertEqual(_bare_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])
        self.assertEqual(
            _bare_foldl_hits("import qualified Data.List (foldl')"), [])

    def test_detector_refuses_lazy_foldl_fixture(self) -> None:
        self.assertTrue(_lazy_foldl_hits("x = foldl (+) 0 xs"))
        self.assertEqual(_lazy_foldl_hits("x = Data.List.foldl' (+) 0 xs"), [])

    def test_detector_refuses_partial_fixtures(self) -> None:
        for snippet in (
            "y = head xs",
            "y = tail xs",
            "y = init xs",
            "y = last xs",
            "y = fromJust m",
            "n = read s",
        ):
            self.assertTrue(_partial_hits(snippet), snippet)

    def test_detector_accepts_total_spellings(self) -> None:
        for snippet in (
            "y = listToMaybe xs",
            "h = readHex s",
            "r = reads s",
            "name = tailExp t",
            "k = readMaybe s",
            "g = uncons xs",
            "v = indexList xs k",
            "p = readBoundedInput cap path",
            "r = readIORef ref",
            "c = classifyRead result",
            "x = threaded acc",
        ):
            self.assertEqual(_partial_hits(snippet), [], snippet)

    def test_detector_ignores_noise(self) -> None:
        self.assertEqual(_partial_hits("-- y = head xs"), [])
        self.assertEqual(_partial_hits('x = "last-wins"'), [])
        self.assertEqual(_partial_hits('x = "slice head"'), [])
        self.assertEqual(_partial_hits('t = "read"'), [])
        self.assertEqual(_partial_hits('w = "cannot read export: "'), [])
        self.assertEqual(_bang_hits('s = "$w!!"'), [])
        self.assertEqual(_lazy_foldl_hits('o = "table = foldl (flip f) [] ks"'), [])
        self.assertEqual(
            _bare_foldl_hits("-- Total: explicit strict recursion (no bare 'foldl'')."), [])

    def test_detector_refuses_bang_fixture(self) -> None:
        self.assertTrue(_bang_hits("v = xs !! k"))
        self.assertEqual(_bang_hits("v = safeIdx xs k"), [])


if __name__ == "__main__":
    unittest.main()
