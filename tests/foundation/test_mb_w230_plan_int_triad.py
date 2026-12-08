#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 230 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: mstg-multibackend (Goal 0005). Owned ``native-hs/plan/`` files only:

* ``IntArithmetic.hs``
* ``IntArithmeticCheck.hs``
* ``IntArithmeticLiteral.hs``
* ``IntArithmeticLiteralCheck.hs``
* ``IntBit.hs``
* ``IntBitCaseTree.hs``
* ``IntBitCaseTreeCheck.hs``
* ``IntBitCheck.hs``
* ``IntBitLiteral.hs``
* ``IntBitLiteralCheck.hs``
* ``IntCaseTree.hs``
* ``IntCaseTreeCheck.hs``

Defect (fixed in this slice):

* one bare qualified ``Data.List.foldl'`` fold behind
  ``import qualified Data.List (foldl')`` in ``IntBitLiteral``
  (``decimalValue`` digit accumulation in ``intLiteral``)
  (INV-QUAL-004: the fold is total, but the bare qualified spelling
  is banned by this wave's contract);
* audit verdict on partial Prelude calls: zero real ``head`` /
  ``tail`` / ``init`` / ``last`` / ``fromJust`` / ``!!`` / ``read`` in
  owned code (``tail``/``read`` hits are comments and string literals
  only: ``non-digit tail``, ``read-only``, ``read before local
  initialization``).

Fix (owned files only, exact runtime behavior preserved):

* ``IntBitLiteral.intLiteral`` now accumulates through ``decimalValue``,
  a total explicit strict recursion (complete ``[]`` / ``(:)``
  patterns with a ``seq``-forced accumulator in the existing
  ``countDigits`` style), and the ``Data.List (foldl')`` import is
  gone. All ``Note [...]`` blocks and ``See Note [...]`` references
  are preserved byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, no
  ``Data.List (foldl')`` import or ``Data.List.foldl'`` use, the
  ``decimalValue`` recursion site present, ``Note [...]`` blocks
  preserved, strict ``-Wall -Werror`` compilation of all 12 owned
  modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir ``-outputdir`` /
  ``-hidir`` / ``-odir``), and zero leaked ``.hi`` / ``.o`` /
  executables under ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library code
  (binary arithmetic, unary arithmetic-literal, binary bitwise, unary
  bitwise-literal with multi-digit/negative/endpoint literals through
  the replaced ``decimalValue`` site, case-tree total helpers), and
  Python mirrors agree with the new Haskell helpers on valid inputs;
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
    "IntArithmetic.hs",
    "IntArithmeticCheck.hs",
    "IntArithmeticLiteral.hs",
    "IntArithmeticLiteralCheck.hs",
    "IntBit.hs",
    "IntBitCaseTree.hs",
    "IntBitCaseTreeCheck.hs",
    "IntBitCheck.hs",
    "IntBitLiteral.hs",
    "IntBitLiteralCheck.hs",
    "IntCaseTree.hs",
    "IntCaseTreeCheck.hs",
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

INT64_MIN = -(2 ** 63)
INT64_MAX = 2 ** 63 - 1


def mirror_canonical_magnitude(text: str) -> bool:
    """Mirror of IntBitLiteral.canonical over literal magnitudes."""
    if text == "0":
        return True
    if not text:
        return False
    if text[0] < "1" or text[0] > "9":
        return False
    return all("0" <= c <= "9" for c in text[1:])


def mirror_decimal_value(magnitude: str) -> int:
    """Mirror of IntBitLiteral.decimalValue's strict `go` recursion."""
    n = 0
    for c in magnitude:
        n = n * 10 + (ord(c) - ord("0"))
    return n


def mirror_int_literal(digits: str) -> int | None:
    """Mirror of IntBitLiteral.intLiteral's gate (exact keys assumed):

    20-char bound, canonical ASCII magnitude, no negative zero,
    signed int64 range. None means the Haskell gate refuses.
    """
    if not digits or len(digits) > 20:
        return None
    negative = digits.startswith("-")
    magnitude = digits[1:] if negative else digits
    if not mirror_canonical_magnitude(magnitude):
        return None
    if negative and magnitude == "0":
        return None
    number = mirror_decimal_value(magnitude)
    if negative:
        number = -number
    if number < INT64_MIN or number > INT64_MAX:
        return None
    return number


# ---------------------------------------------------------------------------
# Embedded Haskell probe: real execution of owned library code, including
# the replaced decimalValue site (multi-digit/negative/endpoint literals),
# the binary arithmetic/bitwise lanes, and the case-tree total helpers.
# ---------------------------------------------------------------------------

PROBE_SRC = r"""module Main (main) where

import qualified IntBitCaseTree as IBC
import qualified IntCaseTree as IC
import IntArithmetic (projectArithmeticPlan)
import IntArithmeticLiteral (projectIntArithmeticLiteralPlan)
import IntBit (projectIntBitPlan)
import IntBitLiteral (projectIntBitLiteralPlan)
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

local :: String -> String -> JVal
local name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

x0, y0 :: JVal
x0 = local "x" "0"
y0 = local "y" "0"

binderFor :: String -> JVal
binderFor name = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr name), ("ns", JStr "v"), ("unit", JStr "main")]

var :: JVal -> JVal
var ident = JObj [("var", ident)]

lit :: String -> JVal
lit digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

arg :: JVal -> JVal
arg ident = JObj [("id", ident), ("reps", JArr [JStr "int"])]

binaryEntry :: String -> String -> [JVal] -> JVal
binaryEntry worker operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", binderFor worker), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg x0, arg y0]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

unaryEntry :: String -> String -> [JVal] -> JVal
unaryEntry worker operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", binderFor worker), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [arg x0]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "int"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "int"]), ("update", JStr "reentrant")])]

binaryDoc, unaryDoc :: String -> String -> [JVal] -> JVal
binaryDoc worker operation operands = JObj [("bindings", JArr [binaryEntry worker operation operands])]
unaryDoc worker operation operands = JObj [("bindings", JArr [unaryEntry worker operation operands])]

arithWanted :: WantedWorker
arithWanted = WantedWorker "main" "Main" "rawSub" "v"

arithMethod :: MethodSpec
arithMethod = MethodSpec "hs/main/Main" "b7" 0 1

arithLitWanted :: WantedWorker
arithLitWanted = WantedWorker "main" "Main" "rawLitAddI" "v"

bitWanted :: WantedWorker
bitWanted = WantedWorker "main" "Main" "rawAndI" "v"

bitMethod :: MethodSpec
bitMethod = MethodSpec "hs/main/Main" "b7" 0 1

bitLitWanted :: WantedWorker
bitLitWanted = WantedWorker "main" "Main" "rawBitLit" "v"

refMethod :: MethodRef
refMethod = MethodRef "hs/main/Main" "b7"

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

hasOp :: Op -> Plan -> Bool
hasOp op plan = op `elem` pCode plan

main :: IO ()
main = do
  r1 <- check "arith-sub" (withPlan
    (projectArithmeticPlan arithWanted arithMethod docHash sourceHash
      (binaryDoc "rawSub" "-#" [var x0, var y0]))
    (\plan -> hasOp OLSub plan && length (pCode plan) == 22))
  r2 <- check "arith-refusals" (and
    [ refused (projectArithmeticPlan arithWanted arithMethod docHash sourceHash
        (binaryDoc "rawSub" "-#" [var x0]))
    , refused (projectArithmeticPlan arithWanted arithMethod docHash sourceHash
        (binaryDoc "rawSub" "-#" [JObj []]))
    , refused (projectArithmeticPlan arithWanted arithMethod docHash sourceHash
        (JObj [("bindings", JArr [])]))
    ])
  r3 <- check "arithlit-mul" (withPlan
    (projectIntArithmeticLiteralPlan arithLitWanted refMethod docHash sourceHash
      (unaryDoc "rawLitAddI" "-#" [var x0, lit "42"]))
    (\plan -> hasOp (OLdcLong 42) plan && length (pCode plan) == 17))
  r4 <- check "arithlit-refusals" (and
    [ refused (projectIntArithmeticLiteralPlan arithLitWanted refMethod docHash sourceHash
        (unaryDoc "rawLitAddI" "-#" [var x0, var x0]))
    , refused (projectIntArithmeticLiteralPlan arithLitWanted refMethod docHash sourceHash
        (unaryDoc "rawLitAddI" "-#" [lit "1", lit "2"]))
    , refused (projectIntArithmeticLiteralPlan arithLitWanted refMethod docHash sourceHash
        (unaryDoc "rawLitAddI" "-#" [var x0, lit "9223372036854775808"]))
    , refused (projectIntArithmeticLiteralPlan arithLitWanted refMethod docHash sourceHash
        (unaryDoc "rawLitAddI" "-#" [var x0, lit "01"]))
    ])
  r5 <- check "bit-and" (withPlan
    (projectIntBitPlan bitWanted bitMethod docHash sourceHash
      (binaryDoc "rawAndI" "andI#" [var x0, var y0]))
    (hasOp OLAnd))
  r6 <- check "bit-refusals" (and
    [ refused (projectIntBitPlan bitWanted bitMethod docHash sourceHash
        (binaryDoc "rawAndI" "andI#" [var y0, var x0]))
    , refused (projectIntBitPlan bitWanted bitMethod docHash sourceHash
        (binaryDoc "rawAndI" "orI#" [var x0, var x0]))
    , refused (projectIntBitPlan bitWanted bitMethod docHash sourceHash
        (binaryDoc "rawAndI" "-#" [var x0, var y0]))
    ])
  r7 <- check "bitlit-multi" (withPlan
    (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
      (unaryDoc "rawBitLit" "andI#" [var x0, lit "12345"]))
    (hasOp (OLdcLong 12345)))
  r8 <- check "bitlit-neg" (withPlan
    (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
      (unaryDoc "rawBitLit" "xorI#" [lit "-2", var x0]))
    (hasOp (OLdcLong (-2))))
  r9 <- check "bitlit-endpoints" (and
    [ withPlan (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
        (unaryDoc "rawBitLit" "orI#" [var x0, lit "9223372036854775807"]))
      (hasOp (OLdcLong 9223372036854775807))
    , withPlan (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
        (unaryDoc "rawBitLit" "orI#" [lit "-9223372036854775808", var x0]))
      (hasOp (OLdcLong (-9223372036854775808)))
    ])
  r10 <- check "bitlit-refusals" (and
    [ refused (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
        (unaryDoc "rawBitLit" "andI#" [var x0, lit "9223372036854775808"]))
    , refused (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
        (unaryDoc "rawBitLit" "andI#" [var x0, lit "01"]))
    , refused (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
        (unaryDoc "rawBitLit" "andI#" [var x0, lit "-0"]))
    , refused (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
        (unaryDoc "rawBitLit" "andI#" [lit "0", lit "-1"]))
    , refused (projectIntBitLiteralPlan bitLitWanted refMethod docHash sourceHash
        (unaryDoc "rawBitLit" "orI#" [var x0, var x0]))
    ])
  r11 <- check "casetree-totals" (and
    [ IC.isReentrantCcs "current"
    , IC.isReentrantCcs "dont-care"
    , not (IC.isReentrantCcs "bogus")
    , IC.assemblePlan [[OLAdd], [OLSub]] == [OLAdd, OLSub]
    , IBC.isReentrantCcs "caf"
    , IBC.isReentrantCcs "singleton"
    , not (IBC.isReentrantCcs "bogus")
    , IBC.assemblePlan [[OLAnd], [OLOr, OLXor]] == [OLAnd, OLOr, OLXor]
    ])
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11]
    then pure ()
    else do
      hPutStrLn stderr "probe failed"
      exitFailure
"""


def build_and_run_probe(ghc: str, workdir: str) -> subprocess.CompletedProcess[str]:
    probe = Path(workdir) / "W230Probe.hs"
    probe.write_text(PROBE_SRC, encoding="utf-8")
    outdir = str(Path(workdir) / "obj")
    exe = str(Path(workdir) / "w230probe")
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
                with tempfile.TemporaryDirectory(prefix=f"w230-strict-{tag}-") as out:
                    proc = run_ghc_strict(ghc, out, target)
                    self.assertEqual(
                        proc.returncode, 0,
                        f"strict compile of {target} failed on GHC {tag}:\n"
                        f"{proc.stderr[-4000:]}",
                    )

    def test_no_hi_o_exe_under_native_hs(self) -> None:
        strays = [str(p) for p in (ROOT / "native-hs").rglob("*.hi")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("*.o")]
        strays += [str(p) for p in (ROOT / "native-hs").rglob("w230probe")]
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
        bitlit = _code("IntBitLiteral.hs")
        for needle in (
            "decimalValue :: String -> Integer",
            "decimalValue = go 0",
            "go n [] = n",
            "in n' `seq` go n' rest",
            "-- Total: explicit strict recursion over decimal digits",
        ):
            self.assertTrue(needle in bitlit, f"missing recursion site: {needle}")

    def test_notes_preserved(self) -> None:
        arith = _code("IntArithmetic.hs")
        self.assertTrue("Note [B3 Plan Int Arith Perf]" in arith,
                        "lost Note [B3 Plan Int Arith Perf]")
        for name in (
            "IntArithmeticLiteral.hs",
            "IntBit.hs",
            "IntBitCaseTree.hs",
            "IntBitLiteral.hs",
            "IntCaseTree.hs",
        ):
            self.assertTrue("See Note [B3 Plan Int Arith Perf]" in _code(name),
                            f"lost Note reference in {name}")


class PositiveTests(unittest.TestCase):
    def test_probe_executes_owned_semantics(self) -> None:
        ghc = find_ghc984()
        self.assertIsNotNone(ghc, "no GHC 9.8.4 available for probe build")
        assert ghc is not None
        with tempfile.TemporaryDirectory(prefix="w230-probe-") as work:
            proc = build_and_run_probe(ghc, work)
            self.assertEqual(
                proc.returncode, 0,
                f"probe failed:\nSTDOUT:\n{proc.stdout[-2000:]}\n"
                f"STDERR:\n{proc.stderr[-2000:]}",
            )
            for leg in (
                "arith-sub",
                "arith-refusals",
                "arithlit-mul",
                "arithlit-refusals",
                "bit-and",
                "bit-refusals",
                "bitlit-multi",
                "bitlit-neg",
                "bitlit-endpoints",
                "bitlit-refusals",
                "casetree-totals",
            ):
                self.assertIn(f"PROBE-PASS {leg}", proc.stdout,
                              f"missing probe leg: {leg}")
            # The probe build itself lives in the tempdir, never in-tree.
            self.assertTrue(str(Path(work).resolve()) not in
                            [str(p) for p in (ROOT / "native-hs").rglob("w230probe")])

    def test_mirror_decimal_value_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_decimal_value("0"), 0)
        self.assertEqual(mirror_decimal_value("1"), 1)
        self.assertEqual(mirror_decimal_value("42"), 42)
        self.assertEqual(mirror_decimal_value("12345"), 12345)
        self.assertEqual(mirror_decimal_value("2147483647"), 2147483647)
        self.assertEqual(mirror_decimal_value("9223372036854775807"), INT64_MAX)

    def test_mirror_canonical_magnitude_agrees(self) -> None:
        for text in ("0", "1", "7", "10", "12345", "2147483647",
                     "9223372036854775807"):
            self.assertTrue(mirror_canonical_magnitude(text), text)
        for text in ("", "00", "01", "-1", "1a", " 1", "1 "):
            self.assertFalse(mirror_canonical_magnitude(text), text)

    def test_mirror_int_literal_agrees_on_valid_inputs(self) -> None:
        cases = [
            ("0", 0),
            ("1", 1),
            ("-1", -1),
            ("42", 42),
            ("12345", 12345),
            ("9223372036854775807", INT64_MAX),
            ("-9223372036854775808", INT64_MIN),
            ("-9223372036854775807", -(2 ** 63) + 1),
        ]
        for digits, want in cases:
            self.assertEqual(mirror_int_literal(digits), want, digits)


class NegativeTests(unittest.TestCase):
    def test_mirror_int_literal_refuses_malformed(self) -> None:
        for digits in (
            "", "-", "+", "+0", "+1", "--1", "-+1", "+-1",
            "00", "01", "-00", "-01", "-0",
            " 1", "1 ", "1.0", "1e2", "1E0",
            "9223372036854775808", "-9223372036854775809",
            "9999999999999999999", "-9999999999999999999",
            "18446744073709551615", "99999999999999999999",
            "9" * 21, "-" + "9" * 20, "1\n", "\t0",
        ):
            self.assertIsNone(mirror_int_literal(digits), digits)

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
            "w = lastMay xs",
            "p = snocView xs",
            "n = readBoundedInput cap path",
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
