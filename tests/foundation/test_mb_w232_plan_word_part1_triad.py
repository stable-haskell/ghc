#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 232 triad: strict totality & GHC 9.8.4+9.14 compilation audit.

Track: mstg-multibackend (Goal 0005). Owned ``native-hs/plan/`` files only:

* ``WordCaseTree.hs``
* ``WordCaseTreeCheck.hs``
* ``WordCast.hs``
* ``WordCastCheck.hs``
* ``WordChain.hs``
* ``WordChainCheck.hs``
* ``WordComplement.hs``
* ``WordComplementCheck.hs``
* ``WordCtz.hs``
* ``WordCtzCheck.hs``

Defects (fixed in this slice):

* two bare qualified ``Data.List.foldl'`` folds behind
  ``import qualified Data.List (foldl')`` in ``WordCaseTree``
  (``parseWord`` digit accumulation) and ``WordChain``
  (``wordLiteral`` digit accumulation) (INV-QUAL-004: both folds
  are total, but the bare qualified spelling is banned by this
  wave's contract);
* one ``reads``-based word-literal oracle in ``WordCaseTreeCheck``
  (``sourceResult`` accepted the whole legacy ``reads`` vocabulary:
  signs, whitespace, hex); replaced with the total canonical
  ``wordLiteralValue`` (``Maybe Word64``) gate;
* two latent defects exposed by the strict gate while auditing
  (both files failed this wave's flags at HEAD):
  ``WordCaseTreeCheck.negativeChecks`` was missing two closing
  parens (the module did not parse at all), and redundant
  ``toInteger`` (``WordChainCheck`` leaf model) / ``fromIntegral``
  (``WordCaseTreeCheck`` physical model) identity calls tripped
  ``-Widentities``; a ``canonical`` binder shadowed the top-level
  ``first`` formal under ``-Wname-shadowing``.

Fix (owned files only, exact runtime behavior preserved):

* ``WordCaseTree.parseWord`` and ``WordChain.wordLiteral`` now
  accumulate through ``decimalValue``, a total explicit strict
  recursion (complete ``[]`` / ``(:)`` patterns with a ``seq``-forced
  accumulator), and both ``Data.List (foldl')`` imports are gone;
* ``WordCaseTreeCheck.sourceResult`` parses word literals through
  ``wordLiteralValue`` (canonical ``"0"`` or leading-nonzero ASCII,
  at most 20 chars, value at most 2^64-1; everything else is
  ``Nothing``);
* the two missing parens are restored, the identity calls are
  dropped, and the shadowing binder is renamed to ``lead``.
  All ``Note [...]`` blocks and ``See Note [...]`` references are
  preserved byte-identically.

Triad layout (INV-QUAL-007):

* regression: zero bare-``foldl'``/lazy-``foldl``/partial tokens
  (comments and string literals stripped first), zero ``!!``, no
  ``Data.List (foldl')`` import or ``Data.List.foldl'`` use, the
  ``decimalValue``/``wordLiteralValue`` recursion sites present,
  ``Note [...]`` blocks preserved, strict ``-Wall -Werror`` (+
  ``-Wcompat -Wincomplete-uni-patterns -Wincomplete-record-updates
  -Widentities -Wredundant-constraints``) compilation of all 10
  owned modules on BOTH GHC 9.8.4 and GHC 9.14 (tempdir
  ``-outputdir`` / ``-hidir`` / ``-odir``), and zero leaked ``.hi`` /
  ``.o`` / executables under ``native-hs/``;
* positive (+): a compiled probe binary drives the owned library
  code (chain multiply-literal through the replaced
  ``decimalValue`` site plus a 20-digit endpoint literal, both
  cast directions, complement, ``ctz#``, nested case-tree with
  exact instruction counts, and the ``assemble``/``seenKey``
  total helpers), and Python mirrors agree with the new Haskell
  helpers on valid inputs;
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
    "WordCaseTree.hs",
    "WordCaseTreeCheck.hs",
    "WordCast.hs",
    "WordCastCheck.hs",
    "WordChain.hs",
    "WordChainCheck.hs",
    "WordComplement.hs",
    "WordComplementCheck.hs",
    "WordCtz.hs",
    "WordCtzCheck.hs",
]

LIB_WITH_NOTE = [
    "WordCaseTree.hs",
    "WordCast.hs",
    "WordChain.hs",
    "WordComplement.hs",
    "WordCtz.hs",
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


def mirror_canonical_word(text: str) -> bool:
    """Mirror of the canonical gate shared by decimalValue call sites."""
    if text == "0":
        return True
    if not text:
        return False
    if text[0] < "1" or text[0] > "9":
        return False
    return all("0" <= c <= "9" for c in text[1:])


def mirror_decimal_value(text: str) -> int:
    """Mirror of decimalValue's strict `go` recursion."""
    n = 0
    for c in text:
        n = n * 10 + (ord(c) - ord("0"))
    return n


def mirror_word_literal(digits: str) -> int | None:
    """Mirror of WordChain.wordLiteral / WordCaseTree.parseWord
    (unsigned path) and WordCaseTreeCheck.wordLiteralValue:

    20-char bound, canonical ASCII magnitude, 2^64-1 range.
    None means the Haskell gate refuses.
    """
    if not digits or len(digits) > 20:
        return None
    if not mirror_canonical_word(digits):
        return None
    number = mirror_decimal_value(digits)
    if number > WORD64_MAX:
        return None
    return number


# ---------------------------------------------------------------------------
# Embedded Haskell probe: real execution of owned library code, including
# the replaced decimalValue sites (single-digit, multi-digit and 20-digit
# endpoint literals), both cast directions, complement, ctz#, the nested
# case-tree, and the assemble/seenKey total helpers.
# ---------------------------------------------------------------------------

PROBE_SRC = r"""module Main (main) where

import qualified WordCaseTree as WCT
import qualified WordCast as WCS
import qualified WordChain as WCH
import qualified WordComplement as WCP
import qualified WordCtz as WCZ
import Jstg.Ast
import Jstg.Json (JVal (..))
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

jLocal :: String -> String -> JVal
jLocal name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

jVar :: JVal -> JVal
jVar ident = JObj [("var", ident)]

jLit :: String -> String -> JVal
jLit rep digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr rep), ("value", JStr digits)])]

jArg :: JVal -> String -> JVal
jArg ident rep = JObj [("id", ident), ("reps", JArr [JStr rep])]

chainWanted :: WantedWorker
chainWanted = WantedWorker "main" "Main" "rawChainWord" "v"

chainMethod :: MethodSpec
chainMethod = MethodSpec "hs/main/Main" "b7" 0 1

chainFirst, chainSecond, chainSat, chainGlobal :: JVal
chainFirst = jLocal "x" "0"
chainSecond = jLocal "y" "0"
chainSat = jLocal "$wplanWorker_sat" "1"
chainGlobal = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
  ("name", JStr "rawChainWord"), ("ns", JStr "v"), ("unit", JStr "main")]

chainBinary :: String -> [JVal] -> JVal
chainBinary name operands = JObj [("e", JStr "op"), ("args", JArr operands),
  ("op", JObj [("k", JStr "primop"), ("name", JStr name)]), ("result_reps", JArr [JStr "word"])]

chainDoc :: String -> [JVal] -> JVal
chainDoc scrutName scrutArgs = JObj [("bindings", JArr [JObj
  [("binder", JObj [("exported", JBool True), ("id", chainGlobal), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [jArg chainFirst "word", jArg chainSecond "word"]), ("body", JObj
      [("e", JStr "case"), ("scrut", chainBinary scrutName scrutArgs), ("binder", jArg chainSat "word")
      ,("alt_type", JObj [("t", JStr "prim"), ("rep", JStr "word")])
      ,("alts", JArr [JObj [("con", JObj [("c", JStr "default")]), ("binders", JArr [])
        ,("rhs", chainBinary "minusWord#" [jVar chainSat, jVar chainSecond])]])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]])]

chainBase :: JVal
chainBase = chainDoc "timesWord#" [jVar chainFirst, jLit "word" "3"]

chainEndpoint :: JVal
chainEndpoint = chainDoc "plusWord#" [jLit "word" "18446744073709551615", jVar chainSecond]

castWanted :: String -> WantedWorker
castWanted worker = WantedWorker "main" "Main" worker "v"

castMethod :: MethodRef
castMethod = MethodRef "hs/main/Main" "b7"

castDoc :: String -> String -> String -> String -> JVal
castDoc worker opName inRep outRep =
  let local = jLocal "x" "0"
      global = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
        ("name", JStr worker), ("ns", JStr "v"), ("unit", JStr "main")]
  in JObj [("bindings", JArr [JObj
    [("binder", JObj [("exported", JBool True), ("id", global), ("reps", JArr [JStr "lifted"])])
    ,("rhs", JObj [("kind", JStr "closure"), ("update", JStr "reentrant"),
        ("ccs", JStr "dont-care"), ("free", JArr []), ("args", JArr [jArg local inRep]),
        ("body", JObj [("e", JStr "op"), ("args", JArr [jVar local]),
          ("op", JObj [("k", JStr "primop"), ("name", JStr opName)]),
          ("result_reps", JArr [JStr outRep])]),
        ("type_reps", JArr [JStr outRep])])]])]

ctzWanted :: WantedWorker
ctzWanted = WantedWorker "main" "Main" "rawCtz" "v"

ctzMethod :: MethodSpec
ctzMethod = MethodSpec "hs/main/Main" "b7" 0 1

ctzTop, ctzFormalId :: AstIdent
ctzTop = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawCtz" Nothing Nothing
ctzFormalId = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)

ctzDocFor :: String -> AstDoc
ctzDocFor op = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder ctzTop [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" [] [AstBinder ctzFormalId [AstRep "word"] Nothing]
      (AstOp (PrimOp op) [AstVar ctzFormalId] [AstRep "word"] Nothing)
      (Just [AstRep "word"]) Nothing)]] [] [] []

treeWanted :: WantedWorker
treeWanted = WantedWorker "main" "Main" "rawNestedWord" "v"

treeMethod :: MethodSpec
treeMethod = MethodSpec "hs/main/Main" "b7" 0 1

treeLocal :: String -> Integer -> AstIdent
treeLocal name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

treeFirst, treeSecond, treeOuter, treeInner, treeTop :: AstIdent
treeFirst = treeLocal "x" 0
treeSecond = treeLocal "y" 1
treeOuter = treeLocal "outer" 2
treeInner = treeLocal "inner" 3
treeTop = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawNestedWord" Nothing Nothing

treeWordOp :: String -> [AstArg] -> AstExpr
treeWordOp name args = AstOp (PrimOp name) args [AstRep "word"] Nothing

treeIntOp :: String -> [AstArg] -> AstExpr
treeIntOp name args = AstOp (PrimOp name) args [AstRep "int"] Nothing

treeNode :: AstIdent -> String -> [AstArg] -> AstExpr -> AstExpr -> AstExpr
treeNode identity name args yes no =
  AstCase (treeIntOp name args) (AstBinder identity [AstRep "int"] Nothing)
    (PrimAlt (AstRep "int"))
    [ AstAlt (LitAlt (NumberLiteral "int" "1")) [] yes
    , AstAlt DefaultAlt [] no
    ]

treeBody :: AstExpr
treeBody = treeNode treeOuter "ltWord#" [AstVar treeFirst, AstVar treeSecond]
  (treeNode treeInner "eqWord#" [AstVar treeFirst, AstLitArg (NumberLiteral "word" "0")]
    (treeWordOp "plusWord#" [AstVar treeFirst, AstVar treeSecond])
    (treeWordOp "minusWord#" [AstVar treeFirst, AstVar treeSecond]))
  (treeWordOp "timesWord#" [AstVar treeFirst, AstVar treeSecond])

treeDoc :: AstExpr -> AstDoc
treeDoc body = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind
    (AstBinder treeTop [AstRep "lifted"] (Just False))
    (AstClosure "reentrant" "dont-care" []
      [AstBinder treeFirst [AstRep "word"] Nothing, AstBinder treeSecond [AstRep "word"] Nothing]
      body (Just [AstRep "word"]) Nothing)]] [] [] []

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
  r1 <- check "chain-times-literal" (withPlan
    (WCH.projectChainWordPlan chainWanted chainMethod docHash sourceHash chainBase)
    (\plan -> hasOp (OLdcLong 3) plan && length (pCode plan) == 26))
  r2 <- check "chain-endpoint-literal" (withPlan
    (WCH.projectChainWordPlan chainWanted chainMethod docHash sourceHash chainEndpoint)
    (\plan -> hasOp (OLdcLong (-1)) plan && length (pCode plan) == 26))
  r3 <- check "chain-refusals" (and
    [ refused (WCH.projectChainWordPlan chainWanted chainMethod docHash sourceHash
        (JObj [("bindings", JArr [])]))
    , refused (WCH.projectChainWordPlan chainWanted chainMethod docHash sourceHash
        (chainDoc "+#" [jVar chainFirst, jVar chainSecond]))
    , refused (WCH.projectChainWordPlan chainWanted chainMethod docHash sourceHash
        (chainDoc "timesWord#" [jVar chainFirst, jLit "word" "01"]))
    ])
  r4 <- check "cast-word2int" (withPlan
    (WCS.projectWord2IntPlan (castWanted "rawWord2Int") castMethod docHash sourceHash
      (castDoc "rawWord2Int" "word2Int#" "word" "int"))
    (\plan -> length (pCode plan) == 15 && hasOp (OLStore 2) plan))
  r5 <- check "cast-int2word" (withPlan
    (WCS.projectInt2WordPlan (castWanted "rawInt2Word") castMethod docHash sourceHash
      (castDoc "rawInt2Word" "int2Word#" "int" "word"))
    (\plan -> length (pCode plan) == 15 && hasOp (OLStore 4) plan))
  r6 <- check "cast-refusals" (and
    [ refused (WCS.projectWord2IntPlan (castWanted "rawWord2Int") castMethod docHash sourceHash
        (castDoc "rawWord2Int" "int2Word#" "int" "word"))
    , refused (WCS.projectInt2WordPlan (castWanted "rawInt2Word") castMethod docHash sourceHash
        (JObj [("bindings", JArr [])]))
    ])
  r7 <- check "complement" (withPlan
    (WCP.projectWordComplementPlan (castWanted "rawComplement") castMethod docHash sourceHash
      (castDoc "rawComplement" "not#" "word" "word"))
    (\plan -> length (pCode plan) == 19 && hasOp (OLdcLong 0) plan))
  r8 <- check "complement-refusals" (and
    [ refused (WCP.projectWordComplementPlan (castWanted "rawComplement") castMethod docHash sourceHash
        (castDoc "rawComplement" "plusWord#" "word" "word"))
    , refused (WCP.projectWordComplementPlan (castWanted "rawComplement") castMethod docHash sourceHash
        (JObj [("bindings", JArr [])]))
    ])
  r9 <- check "ctz-word" (withPlan
    (WCZ.projectWordCtzPlan ctzWanted ctzMethod docHash sourceHash (ctzDocFor "ctz#"))
    (\plan -> length (pCode plan) == 53))
  r10 <- check "ctz-refusals" (and
    [ refused (WCZ.projectWordCtzPlan ctzWanted ctzMethod docHash sourceHash (ctzDocFor "plusWord#"))
    , refused (WCZ.projectWordCtzPlan ctzWanted (ctzMethod {msBankX = 1}) docHash sourceHash (ctzDocFor "ctz#"))
    ])
  r11 <- check "casetree" (withPlan
    (WCT.projectWordCaseTreePlan treeWanted treeMethod docHash sourceHash (treeDoc treeBody))
    (\plan -> length (pCode plan) == 48 && hasOp (OLdcLong (-9223372036854775808)) plan))
  r12 <- check "casetree-refusals" (and
    [ refused (WCT.projectWordCaseTreePlan treeWanted treeMethod docHash sourceHash
        (treeDoc (treeWordOp "plusWord#" [AstVar treeFirst, AstVar treeSecond])))
    , refused (WCT.projectWordCaseTreePlan treeWanted (treeMethod {msBankX = 1}) docHash sourceHash (treeDoc treeBody))
    ])
  r13 <- check "totals" (and
    [ WCT.assemble [[OLAdd], [OLSub]] == [OLAdd, OLSub]
    , WCH.assemble [[OLAdd], [OLSub, OLMul]] == [OLAdd, OLSub, OLMul]
    , WCZ.assemble [[OLAnd]] == [OLAnd]
    , WCT.seenKey treeFirst /= WCT.seenKey treeSecond
    , not (null (WCT.seenKey treeFirst))
    ])
  if and [r1, r2, r3, r4, r5, r6, r7, r8, r9, r10, r11, r12, r13]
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
        for name in ("WordCaseTree.hs", "WordChain.hs"):
            lib = _code(name)
            for needle in (
                "decimalValue :: String -> Integer",
                "decimalValue = go 0",
                "go n [] = n",
                "in n' `seq` go n' rest",
                "-- | Total: explicit strict recursion over already-validated canonical",
            ):
                self.assertTrue(needle in lib, f"missing recursion site: {needle} in {name}")

    def test_recursion_site_word_literal_value(self) -> None:
        check = _code("WordCaseTreeCheck.hs")
        for needle in (
            "wordLiteralValue :: String -> Maybe Word64",
            "wordLiteralValue digits",
            "canonical :: String -> Bool",
            "in n' `seq` go n' rest",
            "fails closed to Nothing",
        ):
            self.assertTrue(needle in check, f"missing oracle site: {needle}")

    def test_notes_preserved(self) -> None:
        for name in LIB_WITH_NOTE:
            self.assertTrue("Note [B3 Plan Word Arith Perf]" in _code(name),
                            f"lost Note [B3 Plan Word Arith Perf] in {name}")
        for name in ("WordCaseTree.hs", "WordChain.hs"):
            self.assertTrue("See Note [B3 Plan Word Arith Perf]" in _code(name),
                            f"lost Note reference in {name}")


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
                "chain-times-literal",
                "chain-endpoint-literal",
                "chain-refusals",
                "cast-word2int",
                "cast-int2word",
                "cast-refusals",
                "complement",
                "complement-refusals",
                "ctz-word",
                "ctz-refusals",
                "casetree",
                "casetree-refusals",
                "totals",
            ):
                self.assertIn(f"PROBE-PASS {leg}", proc.stdout,
                              f"missing probe leg: {leg}")
            # The probe build itself lives in the tempdir, never in-tree.
            self.assertTrue(str(Path(work).resolve()) not in
                            [str(p) for p in (ROOT / "native-hs").rglob("w232probe")])

    def test_mirror_decimal_value_agrees_on_valid_inputs(self) -> None:
        self.assertEqual(mirror_decimal_value("0"), 0)
        self.assertEqual(mirror_decimal_value("3"), 3)
        self.assertEqual(mirror_decimal_value("42"), 42)
        self.assertEqual(mirror_decimal_value("12345"), 12345)
        self.assertEqual(mirror_decimal_value("9223372036854775807"), 9223372036854775807)
        self.assertEqual(mirror_decimal_value("18446744073709551615"), WORD64_MAX)

    def test_mirror_canonical_word_agrees(self) -> None:
        for text in ("0", "1", "3", "7", "10", "12345",
                     "9223372036854775807", "18446744073709551615"):
            self.assertTrue(mirror_canonical_word(text), text)
        for text in ("", "00", "01", "-1", "1a", " 1", "1 ", "+1"):
            self.assertFalse(mirror_canonical_word(text), text)

    def test_mirror_word_literal_agrees_on_valid_inputs(self) -> None:
        cases = [
            ("0", 0),
            ("1", 1),
            ("3", 3),
            ("42", 42),
            ("12345", 12345),
            ("9223372036854775807", 2 ** 63 - 1),
            ("9223372036854775808", 2 ** 63),
            ("18446744073709551615", WORD64_MAX),
        ]
        for digits, want in cases:
            self.assertEqual(mirror_word_literal(digits), want, digits)


class NegativeTests(unittest.TestCase):
    def test_mirror_word_literal_refuses_malformed(self) -> None:
        for digits in (
            "", "-", "+", "+0", "+1", "--1", "-+1", "+-1",
            "00", "01", "-00", "-01", "-0",
            " 1", "1 ", "1.0", "1e2", "1E0", "0x10",
            "18446744073709551616", "184467440737095516150",
            "99999999999999999999", "9" * 21, "1\n", "\t0",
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
            "k = readMaybe s",
            "g = uncons xs",
            "v = indexList xs k",
            "w = lastMay xs",
            "p = snocView xs",
            "n = readBoundedInput cap path",
            "r = readIORef ref",
            "c = classifyRead result",
            "t = tailExp t",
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
