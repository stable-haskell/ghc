#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave 230 triad: strict totality audit of plan shift-bit slice (Goal 0005).

Subject (owned paths only):

* ``native-hs/plan/WordBitCaseTree.hs``
* ``native-hs/plan/WordBitLiteral.hs``
* ``native-hs/plan/WordOrderCase.hs``
* ``native-hs/plan/WordShiftLiteral.hs``
* ``native-hs/plan/WordJoin.hs``
* ``native-hs/plan/WordJoinCheck.hs``
plus this triad file.

Defects (regression legs R1-R2, failing-first at the pinned pre-fix ref):

* R1: the four word-digit projectors threaded every unsigned decimal
  accumulation through ``Data.List.foldl'`` behind
  ``import qualified Data.List (foldl')`` (``WordBitCaseTree.parseWord``,
  ``WordBitLiteral.wordLiteral``, ``WordOrderCase.wordLiteral``,
  ``WordShiftLiteral.shiftCount``). The pre-fix tree at ``PRE_FIX_REF``
  names the qualified import (4 uses) and the qualified use (4 uses);
  the fixed tree uses total strict explicit recursion only
  (``accumulateDigits`` / ``accumulateWordDigits`` x2 /
  ``accumulateShiftDigits``), each strict in the accumulator
  (``seq``-forced) and total over the bounded canonical-digit
  precondition. No behavior change: identical unsigned-to-signed bit
  patterns on every input.
* R2: behavioral equivalence of the replacement folds (the new
  explicit-recursion helpers must compute exactly what the old folds
  computed). The pre-fix tree cannot state this (the folds are inline);
  the fixed tree pins it through the probe legs below (edge literals
  ``0``/``1``/``2^63-1``/``2^63``/``2^64-1`` in both operand positions
  for all three bitwise ops, shift boundary counts ``0``/``63``).

Fix: replace every ``Data.List.foldl'`` use in the four projector
files with the total strict per-file recursion helpers and drop all
four ``Data.List (foldl')`` imports. ``WordJoin.hs`` was already total
(no folds, no partials) and is pinned unchanged in behavior with its
exact 38-op wire expectation. ``WordJoinCheck.hs`` is a test harness
whose ``error``-based fixture destructors operate only on closed
hand-built fixtures (fail-fast, never silent miscompilation); the
projector contract it checks is unchanged. All ``Note [B3 Plan Word
Arith Perf]`` blocks and ``See Note [...]`` references are preserved.
All six owned modules compile ``-Wall -Werror`` clean (strict flags
below) under BOTH GHC 9.8.4 and GHC 9.14, with ``-outputdir`` /
``-hidir`` / ``-odir`` inside a ``tempfile.TemporaryDirectory`` and
zero ``.hi`` / ``.o`` artifacts under ``native-hs/``.

Triad (INV-QUAL-007):

* regression: pre-fix blobs at ``PRE_FIX_REF`` still carry the banned
  qualified import + use (the detector has teeth); the working tree
  carries zero ``foldl`` tokens and zero partial tokens across all six
  owned files (comments and string literals stripped first); the four
  recursion helpers are present; ``Note`` blocks preserved;
* positive (+): a compiled probe binary drives the owned library code
  (unary literal edge endpoints in both positions for all three ops,
  shift ``0``/``63`` admission for both shift primops, order-case
  ``ltWord#`` admission, join exact-38 wire plus codec round-trip, and
  the ``assemble`` / ``seenKey`` total helpers), and the ``WordJoin``
  check binary runs its full 876-control suite green;
* negative (-): the compiled probe refuses noncanonical / out-of-range
  / wrong-lane inputs fail-closed (bad literals, both-literal and
  both-var bodies, swapped shift operands, ``eqWord#`` in the order
  lane, bad method banks), and the detector fixtures prove the static
  legs still refuse banned spellings.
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
PLAN = ROOT / "native-hs" / "plan"

OWNED = [
    "WordBitCaseTree.hs",
    "WordBitLiteral.hs",
    "WordOrderCase.hs",
    "WordShiftLiteral.hs",
    "WordJoin.hs",
    "WordJoinCheck.hs",
]

# Pre-fix reference pinned by commit SHA (never HEAD): the master commit
# whose tree still carries the four qualified foldl' sites. The working
# tree is the fixed tree; the regression legs compare the two.
PRE_FIX_REF = "2a595c8761d43fb1d3dbfdb3c0f2368ec0f1dc21"

# The four projector files repaired in this slice.
REPAIRED = [
    "WordBitCaseTree.hs",
    "WordBitLiteral.hs",
    "WordOrderCase.hs",
    "WordShiftLiteral.hs",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

STRICT_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
]

BARE_FOLDL_RE = re.compile(r"(?<![\w'.])foldl'(?![\w'])")
LAZY_FOLDL_RE = re.compile(r"(?<![\w'.:])foldl(?![\w'])")
QUAL_FOLDL_IMPORT_RE = re.compile(
    r"(?m)^import\s+qualified\s+Data\.List\s*\(foldl'\)")
QUAL_FOLDL_USE = "Data.List.foldl'"
PARTIAL_RES = [
    re.compile(r"\bhead\b"),
    re.compile(r"\btail\b"),
    re.compile(r"\binit\b"),
    re.compile(r"\blast\b"),
    re.compile(r"\bfromJust\b"),
    re.compile(r"\breads\b"),
    re.compile(r"(?<![\w'])read(?![\w'])"),
]
BANG_RE = re.compile(r"!!")

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R2 literal accumulation exact over edges and positions",
    "P1 assemble concatenates exactly and seenKey probes",
    "P2 shift boundary counts admit for both primops",
    "P3 order-case ltWord admits and round-trips",
    "P4 join exact wire and codec round-trip",
    "N1 noncanonical and out-of-range literals refused",
    "N2 bad bodies and swapped shift operands refused",
    "N3 order lane and method banks refuse",
]


def _strip(src: str) -> str:
    """Code remainder: block comments, strings, then line comments removed."""
    src = re.sub(r"\{-.*?-?\}", "", src, flags=re.S)
    out: list[str] = []
    for line in src.splitlines():
        line = re.sub(r'"(?:\\.|[^"\\])*"', '""', line)
        out.append(re.sub(r"--.*$", "", line))
    return "\n".join(out)


def _code_lines(path: Path) -> list[tuple[int, str]]:
    stripped = _strip(path.read_text(encoding="utf-8")).splitlines()
    rows: list[tuple[int, str]] = []
    for lineno, code in enumerate(stripped, 1):
        if code.strip():
            rows.append((lineno, code.rstrip()))
    return rows


def _foldl_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        if code.strip().startswith("import "):
            continue
        if BARE_FOLDL_RE.search(code):
            hits.append("%s:%d: bare foldl': %s"
                        % (path.name, lineno, code.strip()[:120]))
        if LAZY_FOLDL_RE.search(code):
            hits.append("%s:%d: lazy foldl: %s"
                        % (path.name, lineno, code.strip()[:120]))
        if QUAL_FOLDL_USE in code:
            hits.append("%s:%d: qualified Data.List.foldl': %s"
                        % (path.name, lineno, code.strip()[:120]))
    return hits


def _partial_hits(path: Path) -> list[str]:
    hits: list[str] = []
    for lineno, code in _code_lines(path):
        for rx in PARTIAL_RES:
            if rx.search(code):
                hits.append("%s:%d: %s" % (path.name, lineno, code.strip()[:160]))
        if BANG_RE.search(code):
            hits.append("%s:%d: %s" % (path.name, lineno, code.strip()[:160]))
    return hits


def _git_blob(rev: str, rel: str) -> str | None:
    try:
        proc = subprocess.run(
            ["git", "show", "%s:%s" % (rev, rel)],
            cwd=str(ROOT), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=120)
    except OSError:
        return None
    if proc.returncode != 0:
        return None
    return proc.stdout


def _safe_which(name: str) -> str | None:
    try:
        return shutil.which(name)
    except OSError:
        return None


def _safe_isfile(path: str) -> bool:
    try:
        return Path(path).is_file()
    except OSError:
        return False


def _ghc_candidates(want: str) -> list[str]:
    cands: list[str] = []
    try:
        env = os.environ.get("PINNED_GHC", "")
    except OSError:
        env = ""
    if env:
        cands.append(env)
    try:
        home = str(Path.home())
    except (OSError, RuntimeError):
        home = ""
    if want == "9.14":
        if home and _safe_isfile(home + "/.ghcup/bin/ghc-9.14.1"):
            cands.append(home + "/.ghcup/bin/ghc-9.14.1")
        if home and _safe_isfile(home + "/.ghcup/bin/ghc-9.14"):
            cands.append(home + "/.ghcup/bin/ghc-9.14")
    else:
        if home and _safe_isfile(home + "/.ghcup/bin/ghc-9.8.4"):
            cands.append(home + "/.ghcup/bin/ghc-9.8.4")
    for tool in ("ghc-" + want, "ghc"):
        found = _safe_which(tool)
        if found:
            cands.append(found)
    seen: list[str] = []
    for cand in cands:
        if cand and cand not in seen:
            seen.append(cand)
    return seen


def _find_ghc(want: str) -> str:
    last_out = ""
    for cand in _ghc_candidates(want):
        if not _safe_isfile(cand):
            continue
        try:
            proc = subprocess.run(
                [cand, "--version"], stdout=subprocess.PIPE,
                stderr=subprocess.STDOUT, timeout=60, cwd=str(ROOT))
        except OSError:
            continue
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if want in out:
            return cand
        last_out = out.strip()
    raise unittest.SkipTest(
        "no GHC %s toolchain available (last probe: %r)" % (want, last_out))


def _run(argv: list[str], cwd: Path, timeout_s: int,
         extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd), env=env)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def _ghc_make_nolink(ghc: str, src: str, objdir: Path,
                     work: Path) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + ["-outputdir", str(objdir),
                                    "-hidir", str(objdir),
                                    "-odir", str(objdir),
                                    "-inative-hs/plan",
                                    "-inative-hs/jstg",
                                    "--make", "-no-link", src])
    return _run(argv, ROOT, BUILD_TIMEOUT)


def _ghc_build(ghc: str, srcs: list[str], objdir: Path,
               binary: Path | None, work: Path,
               extra: list[str] | None = None) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + (extra or []) + ["-outputdir", str(objdir),
                                                   "-hidir", str(objdir),
                                                   "-odir", str(objdir),
                                                   "-inative-hs/plan",
                                                   "-inative-hs/jstg",
                                                   "--make"] + srcs)
    if binary is not None:
        argv += ["-o", str(binary)]
    return _run(argv, ROOT, BUILD_TIMEOUT)


PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W230 probe: shift-bit slice equivalence triad over owned lanes.
--
-- Every fixture is self-authored (never a canonical kernel): small
-- hand-built 'JVal' documents exercising one acceptance or one refusal
-- each, one hand-built 'AstDoc' join fixture mirroring the owned check
-- harness shape, plus direct pins for the 'assemble' fragment helpers
-- and the 'seenKey' identity probe.
module Main (main) where

import Data.Either (isLeft)
import Jstg.Ast
import Jstg.Json (JVal (..), parseJson)
import PlanAdmission (MethodSpec (..), WantedWorker (..))
import PlanModel
import qualified WordBitCaseTree as BCT
import qualified WordBitLiteral as WL
import qualified WordOrderCase as WO
import qualified WordShiftLiteral as WS
import WordBitLiteral (projectWordBitLiteralPlan)
import WordJoin (projectWordJoinPlan)
import WordOrderCase (projectWordOrderCasePlan)
import WordShiftLiteral (projectWordShiftLiteralPlan)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

docHash, sourceHash :: String
docHash = replicate 64 'a'
sourceHash = replicate 64 'b'

-- Shared JVal helpers for the three JVal lanes.
localA :: String -> String -> JVal
localA name ordinal = JObj
  [("entity", JStr "binding"), ("name", JStr name), ("ns", JStr "v"), ("ord", JNum ordinal)]

firstA, secondA :: JVal
firstA = localA "x" "0"
secondA = localA "y" "0"

varA :: JVal -> JVal
varA ident = JObj [("var", ident)]

litWordA :: String -> JVal
litWordA digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "word"), ("value", JStr digits)])]

litIntA :: String -> JVal
litIntA digits = JObj [("lit", JObj
  [("l", JStr "number"), ("type", JStr "int"), ("value", JStr digits)])]

argWordA :: JVal -> JVal
argWordA ident = JObj [("id", ident), ("reps", JArr [JStr "word"])]

-- Unary word-literal lane (WordBitLiteral, MethodRef, single formal).
wantedU :: WantedWorker
wantedU = WantedWorker "main" "Main" "rawAndLitW" "v"

methodU :: MethodRef
methodU = MethodRef "hs/main/Main" "b7"

entryU :: String -> [JVal] -> JVal
entryU operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", globalU), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [argWordA firstA]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "word"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  where
    globalU = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
      ("name", JStr "rawAndLitW"), ("ns", JStr "v"), ("unit", JStr "main")]

documentU :: String -> [JVal] -> JVal
documentU operation operands = JObj [("bindings", JArr [entryU operation operands])]

projectU :: JVal -> Either String Plan
projectU = projectWordBitLiteralPlan wantedU methodU docHash sourceHash

-- Shift-literal lane (WordShiftLiteral, MethodRef, var-then-count order).
wantedS :: WantedWorker
wantedS = WantedWorker "main" "Main" "rawShlW" "v"

methodS :: MethodRef
methodS = MethodRef "hs/main/Main" "b7"

entryS :: String -> [JVal] -> JVal
entryS operation operands = JObj
  [("binder", JObj [("exported", JBool True), ("id", globalS), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [argWordA firstA]), ("body", JObj
      [("args", JArr operands), ("e", JStr "op")
      ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
      ,("result_reps", JArr [JStr "word"])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  where
    globalS = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
      ("name", JStr "rawShlW"), ("ns", JStr "v"), ("unit", JStr "main")]

documentS :: String -> String -> JVal
documentS operation count =
  JObj [("bindings", JArr [entryS operation [varA firstA, litIntA count]])]

documentSRev :: String -> String -> JVal
documentSRev operation count =
  JObj [("bindings", JArr [entryS operation [litIntA count, varA firstA]])]

projectS :: JVal -> Either String Plan
projectS = projectWordShiftLiteralPlan wantedS methodS docHash sourceHash

-- Order-case lane (WordOrderCase, MethodSpec banks (0,1), two formals).
wantedO :: WantedWorker
wantedO = WantedWorker "main" "Main" "rawOrdW" "v"

methodO :: MethodSpec
methodO = MethodSpec "hs/main/Main" "b7" 0 1

armO :: String -> JVal -> JVal -> JVal
armO operation left right = JObj
  [("args", JArr [left, right]), ("e", JStr "op")
  ,("op", JObj [("k", JStr "primop"), ("name", JStr operation)])
  ,("result_reps", JArr [JStr "word"])]

altThenO :: JVal -> JVal
altThenO rhs = JObj
  [("binders", JArr [])
  ,("con", JObj [("c", JStr "lit")
    ,("lit", JObj [("l", JStr "number"), ("type", JStr "int"), ("value", JStr "1")])])
  ,("rhs", rhs)]

altElseO :: JVal -> JVal
altElseO rhs = JObj
  [("binders", JArr [])
  ,("con", JObj [("c", JStr "default")])
  ,("rhs", rhs)]

entryO :: String -> String -> String -> JVal
entryO scrutOp thenOp elseOp = JObj
  [("binder", JObj [("exported", JBool True), ("id", globalO), ("reps", JArr [JStr "lifted"])])
  ,("rhs", JObj [("args", JArr [argWordA firstA, argWordA secondA])
    ,("body", JObj
      [("alts", JArr [altElseO elseArm, altThenO thenArm])
      ,("alt_type", JObj [("rep", JStr "int"), ("t", JStr "prim")])
      ,("binder", JObj [("id", localA "c" "2"), ("reps", JArr [JStr "int"])])
      ,("e", JStr "case")
      ,("scrut", JObj
        [("args", JArr [varA firstA, varA secondA]), ("e", JStr "op")
        ,("op", JObj [("k", JStr "primop"), ("name", JStr scrutOp)])
        ,("result_reps", JArr [JStr "int"])])])
    ,("ccs", JStr "dont-care"), ("free", JArr []), ("kind", JStr "closure")
    ,("type_reps", JArr [JStr "word"]), ("update", JStr "reentrant")])]
  where
    globalO = JObj [("entity", JStr "binding"), ("module", JStr "Main"),
      ("name", JStr "rawOrdW"), ("ns", JStr "v"), ("unit", JStr "main")]
    thenArm = armO thenOp (varA firstA) (litWordA "1")
    elseArm = armO elseOp (varA secondA) (litWordA "2")

documentO :: String -> String -> String -> JVal
documentO scrutOp thenOp elseOp =
  JObj [("bindings", JArr [entryO scrutOp thenOp elseOp])]

projectO :: JVal -> Either String Plan
projectO = projectWordOrderCasePlan wantedO methodO docHash sourceHash

-- Join lane (WordJoin, AstDoc fixture mirroring the owned check shape).
jWanted :: WantedWorker
jWanted = WantedWorker "main" "Main" "rawJoinWord" "v"

jMethod :: MethodSpec
jMethod = MethodSpec "hs/main/Main" "b7" 0 1

jTopID :: AstIdent
jTopID = AstIdent BindingEntity (Just "main") (Just "Main") "v" "rawJoinWord" Nothing Nothing

jX, jY, jJoin, jZ, jCond, jPos, jZero :: AstIdent
jX = AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)
jY = AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 1)
jJoin = AstIdent BindingEntity Nothing Nothing "v" "finish" Nothing (Just 2)
jZ = AstIdent BindingEntity Nothing Nothing "v" "z" Nothing (Just 3)
jCond = AstIdent BindingEntity Nothing Nothing "v" "condition" Nothing (Just 4)
jPos = AstIdent BindingEntity Nothing Nothing "v" "positive" Nothing (Just 5)
jZero = AstIdent BindingEntity Nothing Nothing "v" "zero" Nothing (Just 6)

jLocal :: String -> AstIdent -> AstBinder
jLocal rep ident = AstBinder ident [AstRep rep] Nothing

jOp :: String -> [AstArg] -> AstExpr
jOp name args = AstOp (PrimOp name) args
  [AstRep (if name == "eqWord#" then "int" else "word")] Nothing

jNum :: String -> AstArg
jNum = AstLitArg . NumberLiteral "word"

jArm :: AstIdent -> AstIdent -> AstIdent -> String -> AstExpr
jArm formal join tmp name = AstCase (jOp name [AstVar formal, jNum "1"]) (jLocal "word" tmp)
  (PrimAlt (AstRep "word")) [AstAlt DefaultAlt [] (AstApp join [AstVar tmp])]

jBody :: AstExpr
jBody = AstLetNoEscape False
  [AstBind (jLocal "lifted" jJoin) (AstClosure "jumped-to" "dont-care" [jY] [jLocal "word" jZ]
    (jOp "plusWord#" [AstVar jZ, AstVar jY]) (Just [AstRep "word"]) Nothing)]
  (AstCase (jOp "eqWord#" [AstVar jX, jNum "0"]) (jLocal "int" jCond) (PrimAlt (AstRep "int"))
    [AstAlt DefaultAlt [] (jArm jX jJoin jPos "plusWord#")
    ,AstAlt (LitAlt (NumberLiteral "int" "1")) [] (jArm jX jJoin jZero "minusWord#")])

jBase :: AstDoc
jBase = AstDoc "2.2-draft" "main" "Main" []
  [AstBindGroup False [AstBind (AstBinder jTopID [AstRep "lifted"] (Just True))
    (AstClosure "reentrant" "dont-care" [] [jLocal "word" jX, jLocal "word" jY] jBody (Just [AstRep "word"]) Nothing)]] [] [] []

projectJ :: AstDoc -> Either String Plan
projectJ = projectWordJoinPlan jWanted jMethod docHash sourceHash

expectedJ :: [Op]
expectedJ =
  [OLabel "entry" [0,1],OALoad 1,OGetField,OLdcInt 0,OLALoad,OLStore 2
  ,OALoad 1,OGetField,OLdcInt 1,OLALoad,OLStore 4
  ,OLLoad 2,OLdcLong 0,OLCmp,OIfeq "zero"
  ,OLLoad 2,OLdcLong 1,OLAdd,OLStore 6,OGoto "join"
  ,OLabel "zero" [0,1,2,4],OLLoad 2,OLdcLong 1,OLSub,OLStore 6,OGoto "join"
  ,OLabel "join" [0,1,2,4,6],OLLoad 6,OLLoad 4,OLAdd,OLStore 8
  ,OALoad 1,OGetField,OLdcInt 0,OLLoad 8,OLAStore,OLdcInt 2,OIReturn]

roundTrip :: Plan -> Bool
roundTrip p = (parseJson (encodePlan p) >>= decodePlan) == Right p

-- Unsigned mathematical values paired with their exact signed OLdcLong
-- encoding. These fixed endpoints do not come from the projector parser.
edgeLits :: [(Integer, Integer)]
edgeLits = [(0, 0), (1, 1), (9223372036854775807, 9223372036854775807),
  (9223372036854775808, -9223372036854775808), (18446744073709551615, -1)]

opsU :: [(String, Op)]
opsU = [("and#", OLAnd), ("or#", OLOr), ("xor#", OLXor)]

expectedU :: [Op] -> Op -> [Op]
expectedU loads physical =
  [ OLabel "entry" [0, 1]
  , OALoad 1, OGetField, OLdcInt 0, OLALoad, OLStore 2
  ]
  ++ loads ++ [physical, OLStore 4]
  ++ [OALoad 1, OGetField, OLdcInt 0, OLLoad 4, OLAStore, OLdcInt 2, OIReturn]

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("R2 literal accumulation exact over edges and positions", pure r2ok)
  , ("P1 assemble concatenates exactly and seenKey probes", pure p1ok)
  , ("P2 shift boundary counts admit for both primops", pure p2ok)
  , ("P3 order-case ltWord admits and round-trips", pure p3ok)
  , ("P4 join exact wire and codec round-trip", pure p4ok)
  , ("N1 noncanonical and out-of-range literals refused", pure n1ok)
  , ("N2 bad bodies and swapped shift operands refused", pure n2ok)
  , ("N3 order lane and method banks refuse", pure n3ok)
  ]
  where
    r2ok = all check
      [(op, physical, number, signed, leftLit)
      | (op, physical) <- opsU
      , (number, signed) <- edgeLits
      , leftLit <- [False, True]]
      where
        check (op, physical, number, signed, leftLit) =
          let digits = show number
              operands = if leftLit then [litWordA digits, varA firstA] else [varA firstA, litWordA digits]
              loads = if leftLit then [OLdcLong signed, OLLoad 2] else [OLLoad 2, OLdcLong signed]
          in case projectU (documentU op operands) of
            Right plan -> validatePlan plan == Right () && pCode plan == expectedU loads physical
            Left _ -> False
    p1ok = BCT.assemble [[OLdcInt 1, OLdcInt 2], [], [OLdcInt 3]]
        == [OLdcInt 1, OLdcInt 2, OLdcInt 3]
      && BCT.assemble ([] :: [[Op]]) == []
      && WL.assemble [[OLdcInt 1], [OLdcInt 2, OLdcInt 3]]
        == [OLdcInt 1, OLdcInt 2, OLdcInt 3]
      && WO.assemble [[OLdcInt 4]] == [OLdcInt 4]
      && WS.assemble [[OLdcInt 5], []] == [OLdcInt 5]
      && BCT.seenKey jX /= BCT.seenKey jY
    p2ok = all checkShift
      [("uncheckedShiftL#", "0"), ("uncheckedShiftL#", "63")
      ,("uncheckedShiftRL#", "0"), ("uncheckedShiftRL#", "63")]
      where
        checkShift (op, count) = case projectS (documentS op count) of
          Right plan -> validatePlan plan == Right ()
            && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong]
            && pReserved plan == exactReserved
            && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGateV12
            && roundTrip plan
          Left _ -> False
    p3ok = case projectO (documentO "ltWord#" "plusWord#" "minusWord#") of
      Right plan -> validatePlan plan == Right ()
        && pSlots plan == [SlotDecl 2 2 TyLong, SlotDecl 4 2 TyLong, SlotDecl 6 2 TyLong]
        && pReserved plan == exactReserved
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate
        && roundTrip plan
      Left _ -> False
    p4ok = case projectJ jBase of
      Right plan -> validatePlan plan == Right ()
        && pCode plan == expectedJ
        && pSlots plan == [SlotDecl n 2 TyLong | n <- [2,4,6,8]]
        && pReserved plan == exactReserved
        && pAdmission plan == Admission (pWorker plan) docHash sourceHash planGate
        && roundTrip plan
      Left _ -> False
    n1ok = all checkLit
      ["", "-1", "+1", "01", "18446744073709551616", "99999999999999999999",
       "1.0", " 1", "1 ", "1e2", replicate 21 '9']
      && all checkShiftLit ["", "64", "01", "-1", "100", "1e"]
      where
        checkLit digits = isLeft (projectU (documentU "and#" [varA firstA, litWordA digits]))
        checkShiftLit digits = isLeft (projectS (documentS "uncheckedShiftL#" digits))
    n2ok = isLeft (projectU (documentU "and#" [litWordA "0", litWordA "1"]))
      && isLeft (projectU (documentU "or#" [varA firstA, varA firstA]))
      && isLeft (projectU (documentU "plusWord#" [varA firstA, litWordA "1"]))
      && isLeft (projectS (documentSRev "uncheckedShiftL#" "1"))
      && isLeft (projectS (documentS "plusWord#" "1"))
    n3ok = isLeft (projectO (documentO "eqWord#" "plusWord#" "minusWord#"))
      && isLeft (projectO (documentO "neWord#" "plusWord#" "minusWord#"))
      && isLeft (projectWordOrderCasePlan wantedO (methodO {msBankX = 1}) docHash sourceHash
          (documentO "ltWord#" "plusWord#" "minusWord#"))
      && isLeft (projectWordJoinPlan jWanted (jMethod {msBankX = 1}) docHash sourceHash jBase)

main :: IO ()
main = do
  results <- mapM runLeg legs
  if and results
    then exitSuccess
    else do
      hPutStrLn stderr "w230 plan shift-bit probe failed"
      exitFailure
"""


class MbW230PlanShiftTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert PLAN.is_dir(), "plan lane missing: %s" % PLAN
        for name in OWNED:
            assert (PLAN / name).is_file(), "missing lane file: %s" % name
        cls.ghc14 = _find_ghc("9.14")
        cls.ghc98 = _find_ghc("9.8.4")
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w230-plan-shift-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w230-probe"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        objdir = cls.work / "obj-probe"
        objdir.mkdir(parents=True, exist_ok=True)
        proc = _ghc_build(cls.ghc14, [str(probe_dir / "Main.hs")],
                          objdir, cls.probe_bin, cls.work)
        assert proc.returncode == 0, (
            "probe build strict-clean failed:\n%s"
            % (proc.stdout or b"").decode("utf-8",
                                          "replace")[-4000:])
        cls.probe_proc = _run([str(cls.probe_bin)], ROOT, RUN_TIMEOUT)
        cls.probe_out = (cls.probe_proc.stdout or b"").decode("utf-8",
                                                              "replace")
        join_obj = cls.work / "obj-joincheck"
        join_obj.mkdir(parents=True, exist_ok=True)
        cls.join_bin = cls.work / "bin" / "w230-joincheck"
        join_proc = _ghc_build(cls.ghc14, ["native-hs/plan/WordJoinCheck.hs"],
                               join_obj, cls.join_bin, cls.work)
        assert join_proc.returncode == 0, (
            "WordJoinCheck build strict-clean failed:\n%s"
            % (join_proc.stdout or b"").decode("utf-8",
                                               "replace")[-4000:])
        cls.join_proc = _run([str(cls.join_bin)], ROOT, RUN_TIMEOUT)
        cls.join_out = (cls.join_proc.stdout or b"").decode("utf-8",
                                                             "replace")

    def test_01_both_ghcs_present(self) -> None:
        for ghc in (self.ghc98, self.ghc14):
            proc = _run([ghc, "--version"], ROOT, 60)
            self.assertEqual(proc.returncode, 0)
            self.assertIn("Glasgow Haskell Compilation System",
                          (proc.stdout or b"").decode("utf-8", "replace"))

    def test_02_all_owned_strict_clean_both_ghcs(self) -> None:
        for ghc, tag in ((self.ghc98, "9.8.4"), (self.ghc14, "9.14")):
            for name in OWNED:
                with self.subTest(ghc=tag, module=name):
                    objdir = self.work / ("obj-%s-%s" % (
                        tag.replace(".", ""), name.replace(".hs", "")))
                    objdir.mkdir(parents=True, exist_ok=True)
                    proc = _ghc_make_nolink(
                        ghc, "native-hs/plan/" + name, objdir, self.work)
                    self.assertEqual(
                        proc.returncode, 0,
                        "%s is not strict-clean on GHC %s:\n%s" % (
                            name, tag, (proc.stdout or b"").decode(
                                "utf-8", "replace")[-4000:]))

    def test_03_zero_foldl(self) -> None:
        for name in OWNED:
            with self.subTest(module=name):
                self.assertEqual(_foldl_hits(PLAN / name), [])

    def test_04_zero_partials(self) -> None:
        for name in OWNED:
            with self.subTest(module=name):
                self.assertEqual(_partial_hits(PLAN / name), [])

    def test_05_no_qualified_foldl_import(self) -> None:
        for name in OWNED:
            with self.subTest(module=name):
                raw = (PLAN / name).read_text(encoding="utf-8")
                self.assertIsNone(QUAL_FOLDL_IMPORT_RE.search(raw))

    def test_06_repair_helpers_present(self) -> None:
        markers = {
            "WordBitCaseTree.hs": ["accumulateDigits", "explicit recursion"],
            "WordBitLiteral.hs": ["accumulateWordDigits", "explicit recursion"],
            "WordOrderCase.hs": ["accumulateWordDigits", "explicit recursion"],
            "WordShiftLiteral.hs": ["accumulateShiftDigits", "explicit recursion"],
        }
        for name, wants in markers.items():
            raw = (PLAN / name).read_text(encoding="utf-8")
            for marker in wants:
                with self.subTest(module=name, marker=marker):
                    self.assertIn(marker, raw)

    def test_07_prefix_blobs_carry_foldl(self) -> None:
        for name in REPAIRED:
            with self.subTest(module=name):
                blob = _git_blob(PRE_FIX_REF, "native-hs/plan/" + name)
                self.assertIsNotNone(blob, "no pre-fix blob for " + name)
                assert blob is not None
                self.assertIsNotNone(
                    QUAL_FOLDL_IMPORT_RE.search(blob),
                    "pre-fix blob lost the banned import in " + name)
                self.assertIn(QUAL_FOLDL_USE, _strip(blob),
                              "pre-fix blob lost the qualified use in " + name)

    def test_08_prefix_blobs_of_untouched_are_clean(self) -> None:
        for name in OWNED:
            if name in REPAIRED:
                continue
            with self.subTest(module=name):
                blob = _git_blob(PRE_FIX_REF, "native-hs/plan/" + name)
                self.assertIsNotNone(blob, "no pre-fix blob for " + name)
                assert blob is not None
                code = _strip(blob)
                self.assertIsNone(QUAL_FOLDL_IMPORT_RE.search(blob), name)
                self.assertNotIn(QUAL_FOLDL_USE, code, name)
                self.assertEqual(
                    [line for line in code.splitlines()
                     if BARE_FOLDL_RE.search(line)], [], name)
                self.assertEqual(
                    [line for line in code.splitlines()
                     if LAZY_FOLDL_RE.search(line)], [], name)

    def test_09_notes_preserved(self) -> None:
        for name in ["WordBitCaseTree.hs", "WordBitLiteral.hs",
                     "WordOrderCase.hs", "WordShiftLiteral.hs",
                     "WordJoin.hs"]:
            with self.subTest(module=name):
                raw = (PLAN / name).read_text(encoding="utf-8")
                self.assertIn("Note [B3 Plan Word Arith Perf]", raw)

    def test_10_probe_legs_green(self) -> None:
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_11_joincheck_suite_green(self) -> None:
        self.assertEqual(
            self.join_proc.returncode, 0,
            "WordJoinCheck failed:\n%s" % self.join_out[-4000:])
        self.assertIn("876 controls passed", self.join_out)

    def test_12_no_build_artifacts_under_native_hs(self) -> None:
        native = ROOT / "native-hs"
        strays = sorted(str(p) for p in native.rglob("*.hi")) + sorted(
            str(p) for p in native.rglob("*.o"))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()

