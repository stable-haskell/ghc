# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 14: ``#param`` stringification, blue-paint
self-referential macro hiding, and pure ``[p| ... |]`` pattern splices
with pure ``Lift`` dictionaries.

Advances the Slice 13 gate (radix literals, short-circuiting,
declaration splices) toward real Stackage 9.14 packages and the pinned
``clang -E`` oracle, which normalize stringified arguments, hide
self-referential macros, and match patterns and lift values through
Template Haskell:

* Normalized stringification: a lone ``#param`` (or ``#__VA_ARGS__``)
  renders the POSIX/ISO C99 spelling -- blank edges stripped, interior
  blank runs collapsed to one space, ``\\`` and ``"`` escaped -- so
  ``S(hello   world)`` renders ``"hello world"`` and ``V(1,  2,   3)``
  renders ``"1, 2, 3"``, each byte-identical to ``clang -E``.
  Single-space, quote-free arguments render exactly as before, so
  every Slice 12 shape is unchanged.
* Blue paint: a fixpoint sweep that reproduces an earlier line state
  returns it instead of looping, so ``#define F(x) F(x)`` calls and
  mutually recursive ``#define A B`` / ``#define B A`` uses expand
  finitely -- byte-identical to the oracle (``F(1)``, ``A``) -- without
  consuming ``MAX_CPP_EXPAND_DEPTH``/``BYTES``. Genuine fan-out
  (``#define BOMB BOMB BOMB``) never repeats a state and keeps the
  Slice 11 budget refusal.
* Pattern splices and Lift dictionaries: closed ``[p| ... |]`` quotes
  pass once their payload is pure (``hasPatSplice`` recognises them,
  ``purePatSplices`` names the pure ``Q Pat`` builders, ``pureLiftDicts``
  names ``Lift`` / ``DeriveLift`` / ``DerivingLift`` / ``lift`` /
  ``liftTyped``) while ``runIO``, ``qRunIO``, ``unsafePerformIO``,
  ``qAddForeignFile*``, ``qAddModFinalizer``, and ``..`` escapes keep
  their fail-closed refusals.

Oracle scope (INV-TEST-002: verified facts, labelled as such):

* Pinned GHC 9.14 preprocesses with clang: the exact stringification
  and blue-paint renderings below were probed against ``clang -E``
  during slice development and are asserted byte-for-byte. ``clang -E``
  on the shared ``CLANG14_C`` fixture renders the identical lines the
  gate expansion renders on both sides.
* The real TH fixtures (a ``[p| _ |]`` pattern quote, cross-module
  ``DeriveLift``/``lift``/``liftTyped`` value splices) compile and run
  natively under the pinned 9.14 oracle with byte-exact stdout
  (``S14_ORACLE_EXPECTED``). The stringified-``runIO`` shape compiles
  natively (it is only a string) while the gate refuses it under
  ``CatRunIO``: the gate stays conservative where an effect-named
  string could feed a splice (documented divergence, asserted on the
  gate side only).
* Residual divergences (asserted, never silent): fan-out still fails
  closed under ``CatCppError`` where the oracle renders; growing
  self-nestings (``G(x) G((x))``) keep the budget refusal. Neither
  divergence moves a verdict the oracle itself moves.

Regression: Slice 13 rendered multi-blank stringify arguments verbatim
(``STR14_BAD`` now renders the oracle spelling) and refused mutually
recursive macros under ``CatCppError`` (``BLUE14_BAD`` now passes);
fan-out still refuses (``BOMB14_BAD`` re-pinned). Slice 13 verdicts
that already agreed (radix literals, short-circuiting, decl splices,
dependency aliases, macro bombs) are re-pinned unchanged.

Positive (+): normalized stringify shapes (spaces, edges, VA packs,
quotes, backslashes), self-referential and mutually recursive macros,
pattern quotes and builders, and Lift dictionaries pass on both sides
with no subprocess, no socket, and no ``iserv``; the GHC-compiled
fixtures execute for real under the pinned 9.14 oracle
(``S14_ORACLE_EXPECTED``, byte-exact), and the stringify program
additionally runs on the JVM when installed pipeline resources are
present.

Negative (-): stringified and macro-carried ``runIO``, ``qRunIO`` and
``unsafePerformIO`` inside lift and pattern splices, ``qAddForeignFile*``,
``qAddModFinalizer``, ``..`` traversal, and fan-out bombs fail closed
deterministically (Haskell ``Left PhaseHookRefusal``; Java
``HookRefusal``; end-to-end pipeline ``REFUSED`` with exit 3 and no
published artifact), every refusal attributed with ``(no iserv)``.

Zero-``iserv`` (``INV-QUAL-006``): static hermetic legs assert the
committed hook sources spawn no processes, open no sockets, never
self-bind, and name ``iserv`` only as the refused banned-table
symbol, in doc markup naming that refused effect, or inside the
``(no iserv)`` attribution; the live legs assert every refusal
carries it.
"""

from __future__ import annotations

import glob
import json
import os
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HS_HOOK = ROOT / "frontend/src/GhcJvm/Frontend/PureThSplice.hs"
JAVA_HOOK = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java"
AST_GATE = ROOT / "native-hs/pure-th/PureThImpurityGate.hs"

STRICT_HS_FLAGS = [
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

# (label, module name, source): pure Slice 14 shapes, all must pass the
# header-blind unit verdict on both sides.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper14",
     "module Helper14 where\nmkTwo14 = 1 + 2\n"),
    ("str-spaces", "StrSpaces14",
     "module StrSpaces14 where\nimport Language.Haskell.TH\n"
     "#define S14(x) #x\n"
     "a14 = S14(hello   world)\n"
     "val14 = $(litE (integerL 1))\n"),
    ("str-edges", "StrEdges14",
     "module StrEdges14 where\nimport Language.Haskell.TH\n"
     "#define S14(x) #x\n"
     "b14 = S14(  spaced   out  )\n"
     "val14 = $(litE (integerL 1))\n"),
    ("str-va", "StrVa14",
     "module StrVa14 where\nimport Language.Haskell.TH\n"
     "#define V14(...) #__VA_ARGS__\n"
     "c14 = V14(1,  2,   3)\n"
     "val14 = $(litE (integerL 1))\n"),
    ("str-escaped", "StrEscaped14",
     "module StrEscaped14 where\nimport Language.Haskell.TH\n"
     "#define S14(x) #x\n"
     "d14 = S14(\"a\\\"b\"  c)\n"
     "val14 = $(litE (integerL 1))\n"),
    ("blue-self", "BlueSelf14",
     "module BlueSelf14 where\nimport Language.Haskell.TH\n"
     "#define F14(x) F14(x)\n"
     "u14 = F14(1)\n"
     "val14 = $(litE (integerL 1))\n"),
    ("blue-mutual", "BlueMutual14",
     "module BlueMutual14 where\nimport Language.Haskell.TH\n"
     "#define A14 B14\n"
     "#define B14 A14\n"
     "v14 = A14\n"
     "val14 = $(litE (integerL 1))\n"),
    ("blue-mutual-func", "BlueMutualFunc14",
     "module BlueMutualFunc14 where\nimport Language.Haskell.TH\n"
     "#define F14a(x) G14a(x)\n"
     "#define G14a(x) F14a(x)\n"
     "w14 = F14a(1)\n"
     "val14 = $(litE (integerL 1))\n"),
    ("pat-quote", "PatQuote14",
     "module PatQuote14 where\nimport Language.Haskell.TH\n"
     "f14 = $(lamE [[p| _ |]] [| 7 |])\n"),
    ("pat-builders", "PatBuilders14",
     "module PatBuilders14 where\nimport Language.Haskell.TH\n"
     "g14 = $(lamE [conP (mkName \"Just\") [varP (mkName \"x14\")],"
     " tupP [wildP, listP []], litP (IntegerL 1)] [| 1 |])\n"),
    ("pat-sig-view", "PatSigView14",
     "module PatSigView14 where\nimport Language.Haskell.TH\n"
     "h14 = $(lamE [sigP wildP (ConT (mkName \"Int\")),"
     " viewP (varE (mkName \"f14\")) wildP, tildeP wildP,"
     " bangP (Bang NoSourceUnpackedness NoSourceStrictness) wildP] [| 2 |])\n"),
    ("lift-derive", "LiftDerive14",
     "module LiftDerive14 where\nimport Language.Haskell.TH\n"
     "{-# LANGUAGE DeriveLift #-}\n"
     "data P14 = P14 Int Int deriving Lift\n"
     "v14 = $(lift (P14 1 2))\n"
     "w14 = $$(liftTyped (P14 3 4))\n"),
]

# (label, module name, source, banned token, category): Slice 14
# impure shapes, all refused at the header-blind unit level.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-str-runio", "BadStrRun14",
     "module BadStrRun14 where\nimport Language.Haskell.TH\n"
     "#define S14(x) #x\n"
     "s14 = S14(runIO  x)\n"
     "val14 = $(litE (integerL 1))\n",
     "runIO", "CatRunIO"),
    ("bad-blue-runio", "BadBlueRun14",
     "module BadBlueRun14 where\nimport Language.Haskell.TH\n"
     "#define A14 B14\n"
     "#define B14 runIO\n"
     "v14 = $(A14)\n",
     "runIO", "CatRunIO"),
    ("bad-pat-runio", "BadPatRun14",
     "module BadPatRun14 where\nimport Language.Haskell.TH\n"
     "v14 = $(do { p <- [p| Just x14 |]; _ <- runIO (return 1); lift (1 :: Int) })\n",
     "runIO", "CatRunIO"),
    ("bad-lift-qrunio", "BadLiftQRun14",
     "module BadLiftQRun14 where\nimport Language.Haskell.TH\n"
     "v14 = $(do { _ <- qRunIO getLine; lift (1 :: Int) })\n",
     "qRunIO", "CatRunIO"),
    ("bad-lift-unsafe", "BadLiftUnsafe14",
     "module BadLiftUnsafe14 where\nimport Language.Haskell.TH\n"
     "v14 = $(lift (unsafePerformIO (return 1)))\n",
     "unsafePerformIO", "CatUnsafePerform"),
    ("bad-lift-finalizer", "BadLiftFinalizer14",
     "module BadLiftFinalizer14 where\nimport Language.Haskell.TH\n"
     "v14 = $(do { qAddModFinalizer (return ()); lift (1 :: Int) })\n",
     "qAddModFinalizer", "CatRunIO"),
    ("bad-lift-foreign", "BadLiftForeign14",
     "module BadLiftForeign14 where\nimport Language.Haskell.TH\n"
     "setup14 = $(do { qAddForeignFile \"c14\" \"o14\"; litE (integerL 1) })\n",
     "qAddForeignFile", "CatFileIO"),
    ("bad-lift-foreign-path", "BadLiftForeignPath14",
     "module BadLiftForeignPath14 where\nimport Language.Haskell.TH\n"
     "setup14 = $(do { qAddForeignFilePath \"c14\" \"o14\"; litE (integerL 1) })\n",
     "qAddForeignFilePath", "CatFileIO"),
    ("bad-pat-traverse", "BadPatTraverse14",
     "module BadPatTraverse14 where\nimport Language.Haskell.TH\n"
     "v14 = $(do { addDependentFile \"../evil14.txt\"; lift (1 :: Int) })\n",
     "addDependentFile", "CatFileIO"),
    ("bad-bomb", "BadBomb14",
     "module BadBomb14 where\nimport Language.Haskell.TH\n"
     "#define BOMB14 BOMB14 BOMB14\nval14 = $(BOMB14)\n",
     "error", "CatCppError"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The Slice 14 regression reproducers. Slice 13 rendered multi-blank
# stringify arguments verbatim (``STR14_BAD`` now renders the oracle
# spelling ``"hello world"``), refused mutually recursive macros under
# ``CatCppError`` (``BLUE14_BAD`` now passes with the repeated state),
# and failed fan-out under the budget (``BOMB14_BAD`` still refuses, so
# the blue-paint fix never neuters the bomb budget).
STR14_BAD = (
    "module StrBad14 where\nimport Language.Haskell.TH\n"
    "#define S14(x) #x\n"
    "a14 = S14(hello   world)\n"
    "val14 = $(litE (integerL 1))\n"
)
BLUE14_BAD = (
    "module BlueBad14 where\nimport Language.Haskell.TH\n"
    "#define A14 B14\n"
    "#define B14 A14\n"
    "v14 = A14\n"
    "val14 = $(litE (integerL 1))\n"
)
BOMB14_BAD = (
    "module BombBad14 where\nimport Language.Haskell.TH\n"
    "#define BOMB14 BOMB14 BOMB14\n"
    "val14 = $(BOMB14)\n"
)

# The ``clang -E`` stringification/blue-paint oracle fixture: every
# line renders byte-for-byte with the gate expansion on both sides.
CLANG14_C = (
    "#define S14(x) #x\n"
    "#define V14(...) #__VA_ARGS__\n"
    "#define F14(x) F14(x)\n"
    "#define A14 B14\n"
    "#define B14 A14\n"
    "#define F14a(x) G14a(x)\n"
    "#define G14a(x) F14a(x)\n"
    "a = S14(hello   world)\n"
    "b = S14(  spaced   out  )\n"
    "c = V14(1,  2,   3)\n"
    "d = S14(\"a\\\"b\"  c)\n"
    "u = F14(1)\n"
    "v = A14\n"
    "w = F14a(1)\n"
)
CLANG14_EXPECTED = [
    'a = "hello world"',
    'b = "spaced out"',
    'c = "1, 2, 3"',
    'd = "\\"a\\\\\\"b\\" c"',
    'u = F14(1)',
    'v = A14',
    'w = F14a(1)',
]


def _hs_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _hs_id(label: str) -> str:
    return label.replace("-", "_")


def _hs_check_program() -> str:
    """Generate the Haskell discriminator from the shared corpus."""
    lines = [
        "-- SPDX-License-Identifier: Apache-2.0",
        "-- Discriminator for Slice 14, generated into scratch; never committed.",
        "module Main (main) where",
        "",
        "import GhcJvm.Frontend.PhaseHooks",
        "import GhcJvm.Frontend.PureThSplice",
        "import System.Exit (exitFailure)",
        "import System.IO (hPutStrLn, stderr)",
        "",
        "check :: String -> Bool -> IO ()",
        "check _ok True = pure ()",
        "check label False = do",
        "  hPutStrLn stderr (\"FAIL: \" ++ label)",
        "  exitFailure",
        "",
        "isIn :: String -> String -> Bool",
        "isIn needle hay = any (isPre needle) (tails hay)",
        "  where",
        "    tails [] = [[]]",
        "    tails xs@(_ : rest) = xs : tails rest",
        "    isPre [] _ = True",
        "    isPre _ [] = False",
        "    isPre (a : as) (b : bs) = a == b && isPre as bs",
        "",
        "startsHash :: String -> Bool",
        "startsHash ('#' : _) = True",
        "startsHash _other = False",
        "",
    ]
    for label, _mod, src in PASS_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    for label, _mod, src, _tok, _cat in REFUSE_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    lines.append("str14_bad :: String")
    lines.append("str14_bad = " + '"' + _hs_escape(STR14_BAD) + '"')
    lines.append("blue14_bad :: String")
    lines.append("blue14_bad = " + '"' + _hs_escape(BLUE14_BAD) + '"')
    lines.append("bomb14_bad :: String")
    lines.append("bomb14_bad = " + '"' + _hs_escape(BOMB14_BAD) + '"')
    lines.append("clang14_shape :: String")
    lines.append("clang14_shape = " + '"' + _hs_escape(CLANG14_C) + '"')
    lines += [
        "",
        "expectPure :: String -> String -> String -> IO ()",
        "expectPure label modName source = do",
        "  check (label ++ \" passes\") (pureThSpliceHook modName source == Right source)",
        "  check (label ++ \" impurity-clean\")",
        "    (findImpurity source == Nothing)",
        "  check (label ++ \" deterministic\")",
        "    (pureThSpliceHook modName source == pureThSpliceHook modName source)",
        "  putStrLn (\"VERDICT \" ++ label ++ \" PASS\")",
        "",
        "expectFree :: String -> String -> String -> IO ()",
        "expectFree label modName source = do",
        "  check (label ++ \" marker-free\") (not (hasSpliceMarkers source))",
        "  check (label ++ \" passes\") (pureThSpliceHook modName source == Right source)",
        "  check (label ++ \" no directives\") (not (hasCppDirectives source))",
        "  putStrLn (\"VERDICT \" ++ label ++ \" PASS\")",
        "",
        "expectRefused :: String -> String -> String -> String -> String -> IO ()",
        "expectRefused label modName token cat source = case pureThSpliceHook modName source of",
        "  Right kept -> do",
        "    hPutStrLn stderr (\"FAIL (passed impure): \" ++ label ++ \" kept \" ++ kept)",
        "    exitFailure",
        "  Left refusal -> do",
        "    check (label ++ \" names stage\") (phrStage refusal == \"fphSplicePureTh\")",
        "    check (label ++ \" names symbol\") (token `isIn` phrReason refusal)",
        "    check (label ++ \" names category\") (cat `isIn` phrReason refusal)",
        "    check (label ++ \" hermetic\") (\"no iserv\" `isIn` phrReason refusal)",
        "    check (label ++ \" deterministic\")",
        "      (pureThSpliceHook modName source == pureThSpliceHook modName source)",
        "    putStrLn (\"VERDICT \" ++ label ++ \" REFUSE\")",
        "",
        "main :: IO ()",
        "main = do",
        "  check \"noop splice slot identity\"",
        "    (fphSplicePureTh noopFrontendPhaseHooks \"M\" \"src\" == Right \"src\")",
        "  check \"hook record marker-free identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper14\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"pat-splice vocabulary named\"",
        "    (purePatSplices == [\"conP\", \"varP\", \"tupP\", \"listP\", \"wildP\",",
        "      \"litP\", \"sigP\", \"viewP\", \"tildeP\", \"bangP\"])",
        "  check \"lift vocabulary named\"",
        "    (pureLiftDicts == [\"Lift\", \"DeriveLift\", \"DerivingLift\",",
        "      \"lift\", \"liftTyped\"])",
        "  check \"decl-splice vocabulary untouched\"",
        "    (pureDeclSplices == [\"qNewName\", \"newName\", \"addDependentFile\"])",
        "  check \"reify vocabulary untouched\"",
        "    (pureReifyQueries == [\"qReify\", \"reify\", \"qLookupName\", \"reifyInstances\"])",
        "  check \"typed vocabulary untouched\"",
        "    (pureTypedQueries == [\"unsafeCodeCoerce\", \"examineCode\",",
        "      \"Lift_ByteArray\"])",
        "  check \"quote vocabulary untouched\"",
        "    (pureQuoteReify == [\"AppTypeE\", \"ConE\", \"RecUpdE\",",
        "      \"NormalC\", \"RecC\", \"InfixC\", \"FieldExp\",",
        "      \"Lift\", \"DeriveLift\", \"lift\"])",
        "  check \"chain queries untouched\"",
        "    (pureChainQueries == [\"Quote\", \"Code\", \"liftCode\",",
        "      \"unTypeQ\", \"reifyModule\", \"TExp\"])",
        "  check \"name queries untouched\"",
        "    (pureNameQueries == [\"mkName\", \"newName\", \"qNewName\",",
        "      \"lookupTypeName\", \"lookupValueName\", \"reifyType\", \"reifyRoles\"])",
        "  check \"fixity queries untouched\"",
        "    (pureFixityQueries == [\"qReifyFixity\"])",
        "  check \"older env queries untouched\"",
        "    (pureEnvQueries == [\"qReifyInstances\", \"qLocation\", \"qLookupName\", \"qReify\"])",
        "  check \"older decl builders untouched\"",
        "    (pureDeclBuilders == [\"instanceD\", \"dataD\", \"newtypeD\", \"tySynD\"])",
        "  check \"older quasi directions untouched\"",
        "    (pureQuasiDirections == [\"quoteExp\", \"quotePat\"])",
        "  check \"older top decls untouched\"",
        "    (pureTopDecls == [\"qAddTopDecls\"])",
        "  check \"stringify collapses blank runs\"",
        "    (stringifyGateArg \"hello   world\" == \"\\\"hello world\\\"\")",
        "  check \"stringify strips edges\"",
        "    (stringifyGateArg \"  spaced   out  \" == \"\\\"spaced out\\\"\")",
        "  check \"stringify normalizes va packs\"",
        "    (stringifyGateArg \"1,  2,   3\" == \"\\\"1, 2, 3\\\"\")",
        "  check \"stringify escapes quotes\"",
        "    (stringifyGateArg \"\\\"a\\\\\\\"b\\\"  c\" == \"\\\"\\\\\\\"a\\\\\\\\\\\\\\\"b\\\\\\\" c\\\"\")",
        "  check \"stringify empty\"",
        "    (stringifyGateArg \"\" == \"\\\"\\\"\")",
        "  check \"stringify plain unchanged\"",
        "    (stringifyGateArg \"hello\" == \"\\\"hello\\\"\")",
        "  check \"closed pattern quote recognized\"",
        "    (hasPatSplice \"f = $(lamE [[p| _ |]] [| 7 |])\")",
        "  check \"unclosed pattern quote not recognized\"",
        "    (not (hasPatSplice \"f = $(lamE [p| _ ])\"))",
        "  check \"plain splice has no pattern quote\"",
        "    (not (hasPatSplice \"x = $(1 + 2)\"))",
        "  check \"self-reference converges\"",
        "    (let expanded = expandCppForGateFull [] [] str14_mutual_shape",
        "      in \"u = F14(1)\" `isIn` expanded)",
        "  check \"mutual recursion returns the repeated state\"",
        "    (let expanded = expandCppForGateFull [] [] str14_mutual_shape",
        "      in \"v = A14\" `isIn` expanded)",
        "  check \"mutual function recursion terminates\"",
        "    (let expanded = expandCppForGateFull [] [] str14_mutual_shape",
        "      in \"w = F14a(1)\" `isIn` expanded)",
        "  check \"blue shapes consume no budget\"",
        "    (cppErrorOf [] [] str14_mutual_shape == Nothing)",
        "  check \"regression: multi-blank stringify renders the oracle spelling\"",
        "    (let expanded = expandCppForGateFull [] [] str14_bad",
        "      in \"\\\"hello world\\\"\" `isIn` expanded",
        "        && not (\"\\\"hello   world\\\"\" `isIn` expanded))",
        "  check \"regression: mutual recursion now passes\"",
        "    (findImpurity blue14_bad == Nothing)",
        "  check \"regression: fan-out still breaches\"",
        "    (case findImpurity bomb14_bad of",
        "      Just hit -> hitCategory hit == \"CatCppError\" && hitSymbol hit == \"error\"",
        "      Nothing -> False)",
        "  mapM_ putStrLn",
        "    [\"CLANGLINE \" ++ line | line <- lines",
        "      (expandCppForGateFull [] [] clang14_shape),",
        "      not (null line), not (startsHash line)]",
        "  putStrLn \"regression: Slice 13 gap shapes decided at unit level\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 14 stringify, blue paint, and pattern splices pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: stringified and macro-carried effects fail closed\"")
    lines.append("  putStrLn \"Slice14SpliceCheck: all legs green\"")
    # The shared blue-paint shape both the unit checks and the
    # regression legs expand; defined last so every use sees it.
    lines.append("  where")
    lines.append("    str14_mutual_shape = \"#define F14(x) F14(x)\\n\"")
    lines.append("      ++ \"#define A14 B14\\n\"")
    lines.append("      ++ \"#define B14 A14\\n\"")
    lines.append("      ++ \"#define F14a(x) G14a(x)\\n\"")
    lines.append("      ++ \"#define G14a(x) F14a(x)\\n\"")
    lines.append("      ++ \"u = F14(1)\\n\"")
    lines.append("      ++ \"v = A14\\n\"")
    lines.append("      ++ \"w = F14a(1)\\n\"")
    lines.append("      ++ \"val = $(litE (integerL 1))\\n\"")
    return "\n".join(lines) + "\n"


def _verdicts_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("VERDICT ")]


def _clanglines_of(output: str) -> list[str]:
    return [line.split(" ", 1)[1]
            for line in output.splitlines() if line.startswith("CLANGLINE ")]


class HaskellSlice14Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 14 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing: " + str(HS_HOOK))
        with tempfile.TemporaryDirectory(prefix="pureth-slice14-obj-") as tmp:
            seed = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs"),
                    "-o", str(Path(tmp) / "PhaseHooks.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(seed.returncode, 0,
                             "seam seed compile failed:\n" + seed.stderr[-4000:])
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(HS_HOOK), "-o", str(Path(tmp) / "PureThSplice.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict compile failed:\n" + proc.stderr[-4000:])

    def test_check_program_runs_green(self) -> None:
        """Triad on the Haskell side; records VERDICTs and CLANGLINEs."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook run deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice14-check-") as tmp:
            check_src = Path(tmp) / "Slice14SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice14-splice-check"
            seed = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs"),
                    "-o", str(Path(tmp) / "PhaseHooks.o"),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(seed.returncode, 0,
                             "seam seed compile failed:\n" + seed.stderr[-4000:])
            build = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-O1", "-ifrontend/src", "-outputdir", tmp,
                    str(check_src), "-o", str(binary),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "check build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "check program failed:\n" + run.stderr[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "regression: Slice 13 gap shapes decided at unit level",
            "positive: Slice 14 stringify, blue paint, and pattern splices pass deterministically",
            "negative: stringified and macro-carried effects fail closed",
            "Slice14SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")
        self.assertEqual(_clanglines_of(run.stdout), CLANG14_EXPECTED,
                         "Haskell branch selection mismatch the asserted oracle lines")


def _pinned_ghc() -> Path | None:
    """Pinned 9.14 frontend compiler, store path first, PATH fallback."""
    try:
        manifest = json.loads((ROOT / "artifacts/native-ghc/manifest.json").read_text())
        candidate = Path(str(manifest["binary_path"]))
        if candidate.is_file():
            return candidate
    except (OSError, ValueError, KeyError, TypeError):
        pass
    found = shutil.which("ghc")
    return Path(found) if found else None


def _java_home() -> Path | None:
    """JDK 25 home: JAVA_HOME, then PATH java, then the Nix Temurin cellar."""
    raw = os.environ.get("JAVA_HOME", "")
    if raw and Path(raw, "bin", "javac").is_file():
        return Path(raw)
    probed = _gate_path_java(shutil.which("javac"), shutil.which("java"))
    if probed is not None:
        return probed
    for javac in sorted(glob.glob("/nix/store/*temurin-bin-25*/bin/javac")):
        java = str(Path(javac).parent / "java")
        probed = _gate_path_java(javac, java)
        if probed is not None:
            return probed
    return None


def _gate_path_java(javac: str | None, java: str | None) -> Path | None:
    if not javac or not java:
        return None
    try:
        probe = subprocess.run(
            [java, "-version"], capture_output=True, text=True, timeout=60)
    except (OSError, subprocess.SubprocessError):
        return None
    combined = (probe.stdout or "") + (probe.stderr or "")
    if 'version "25' not in combined:
        return None
    return Path(javac).resolve().parents[1]


def _java_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _src_of(label: str) -> str:
    """Corpus source by label (refuse rows first, then pass rows)."""
    for row in REFUSE_ITEMS:
        if row[0] == label:
            return row[2]
    for row in PASS_ITEMS:
        if row[0] == label:
            return row[2]
    raise KeyError(label)


def _java_harness() -> str:
    """Generate the Java discriminator from the shared corpus."""
    rows = []
    for label, mod, src in PASS_ITEMS:
        kind = "FREE" if label in MARKER_FREE_LABELS else "PASS"
        rows.append('      new String[]{"' + label + '", "' + mod + '", "'
                    + _java_escape(src) + '", "' + kind + '", ""}')
    for label, mod, src, tok, cat in REFUSE_ITEMS:
        rows.append('      new String[]{"' + label + '", "' + mod + '", "'
                    + _java_escape(src) + '", "REFUSE", "'
                    + _java_escape(tok) + "|" + cat + '"}')
    corpus = ",\n".join(rows)
    str_bad = _java_escape(STR14_BAD)
    blue_bad = _java_escape(BLUE14_BAD)
    bomb_bad = _java_escape(BOMB14_BAD)
    clang_shape = _java_escape(CLANG14_C)
    expected_clang = ",\n".join('      "' + _java_escape(line) + '"'
                               for line in CLANG14_EXPECTED)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 14, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Normalized stringification, blue paint, pattern splices, Lift. */
public final class Slice14ThCppCheck {
  private Slice14ThCppCheck() {}

  public static void main(String[] args) throws Exception {
    List<String[]> corpus = List.of(
""" + corpus + """
    );
    for (String[] row : corpus) {
      String label = row[0];
      String moduleName = row[1];
      String source = row[2];
      String kind = row[3];
      String detail = row[4];
      boolean marked = PureThPhaseHook.hasSpliceMarkers(source);
      Optional<DriverPhaseHooks.HookRefusal> first =
          PureThPhaseHook.evaluateSource(moduleName, source);
      Optional<DriverPhaseHooks.HookRefusal> second =
          PureThPhaseHook.evaluateSource(moduleName, source);
      assertEquals(first, second, label + " deterministic");
      if (kind.equals("FREE")) {
        assertTrue(!marked, label + " marker-free");
        assertTrue(!PureThPhaseHook.hasCppDirectives(source), label + " directive-free");
        assertTrue(first.isEmpty(), label + " passes");
      } else if (kind.equals("PASS")) {
        assertTrue(marked, label + " has markers");
        assertTrue(first.isEmpty(), label + " passes");
        assertTrue(PureThPhaseHook.findImpurity(source).isEmpty(),
            label + " impurity-clean");
      } else if (kind.equals("REFUSE")) {
        int bar = detail.indexOf('|');
        String token = detail.substring(0, bar);
        String category = detail.substring(bar + 1);
        assertTrue(marked, label + " has markers");
        assertTrue(first.isPresent(), label + " refuses");
        assertEquals("beforeFrontend", first.get().stage(), label + " stage");
        assertTrue(first.get().reason().contains(token), label + " symbol");
        assertTrue(first.get().reason().contains(category), label + " category");
        assertTrue(first.get().reason().contains("no iserv"), label + " hermetic");
      } else {
        throw new IllegalStateException("bad kind: " + kind);
      }
      System.out.println("VERDICT " + label + " " + verdictOf(kind));
    }
    System.out.println("corpus: " + corpus.size() + " upstream shapes agree");
    slice14Extras();
    clangLeg();
    driverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice14ThCppCheck: all legs green");
  }

  private static void slice14Extras() {
    assertEquals(List.of("conP", "varP", "tupP", "listP", "wildP",
        "litP", "sigP", "viewP", "tildeP", "bangP"),
        PureThPhaseHook.purePatSplicesForCheck(), "pat-splice vocabulary named");
    assertEquals(List.of("Lift", "DeriveLift", "DerivingLift", "lift", "liftTyped"),
        PureThPhaseHook.pureLiftDictsForCheck(), "lift vocabulary named");
    assertEquals(List.of("qNewName", "newName", "addDependentFile"),
        PureThPhaseHook.pureDeclSplicesForCheck(), "decl-splice vocabulary untouched");
    assertEquals(List.of("qReify", "reify", "qLookupName", "reifyInstances"),
        PureThPhaseHook.pureReifyQueriesForCheck(), "reify vocabulary untouched");
    assertEquals(List.of("unsafeCodeCoerce", "examineCode", "Lift_ByteArray"),
        PureThPhaseHook.pureTypedQueriesForCheck(), "typed vocabulary untouched");
    assertEquals(List.of("AppTypeE", "ConE", "RecUpdE", "NormalC",
        "RecC", "InfixC", "FieldExp", "Lift", "DeriveLift", "lift"),
        PureThPhaseHook.pureQuoteReifyForCheck(), "quote vocabulary untouched");
    assertEquals(List.of("Quote", "Code", "liftCode", "unTypeQ",
        "reifyModule", "TExp"),
        PureThPhaseHook.pureChainQueriesForCheck(), "chain queries untouched");
    assertEquals(List.of("mkName", "newName", "qNewName", "lookupTypeName",
        "lookupValueName", "reifyType", "reifyRoles"),
        PureThPhaseHook.pureNameQueriesForCheck(), "name queries untouched");
    assertEquals(List.of("qReifyFixity"),
        PureThPhaseHook.pureFixityQueriesForCheck(), "older fixity queries untouched");
    assertEquals(List.of("qReifyInstances", "qLocation", "qLookupName", "qReify"),
        PureThPhaseHook.pureEnvQueriesForCheck(), "older env queries untouched");
    assertEquals(List.of("instanceD", "dataD", "newtypeD", "tySynD"),
        PureThPhaseHook.pureDeclBuildersForCheck(), "decl builders untouched");
    assertEquals(List.of("quoteExp", "quotePat"),
        PureThPhaseHook.pureQuasiDirectionsForCheck(), "quasi directions untouched");
    assertEquals(List.of("qAddTopDecls"),
        PureThPhaseHook.pureTopDeclsForCheck(), "top decls untouched");
    assertEquals("\\"hello world\\"",
        PureThPhaseHook.stringifyGateArg("hello   world"), "blank runs collapse");
    assertEquals("\\"spaced out\\"",
        PureThPhaseHook.stringifyGateArg("  spaced   out  "), "blank edges strip");
    assertEquals("\\"1, 2, 3\\"",
        PureThPhaseHook.stringifyGateArg("1,  2,   3"), "va pack normalizes");
    assertEquals("\\"\\\\\\"a\\\\\\\\\\\\\\"b\\\\\\" c\\"",
        PureThPhaseHook.stringifyGateArg("\\"a\\\\\\"b\\"  c"), "quotes escape");
    assertEquals("\\"\\"", PureThPhaseHook.stringifyGateArg(""), "empty stringifies");
    assertEquals("\\"hello\\"",
        PureThPhaseHook.stringifyGateArg("hello"), "plain arguments unchanged");
    assertTrue(PureThPhaseHook.hasPatSplice("f14 = $(lamE [[p| _ |]] [| 7 |])"),
        "closed [p|] recognized");
    assertTrue(!PureThPhaseHook.hasPatSplice("f14 = $(lamE [p| _ ])"),
        "unclosed [p|] not recognized");
    assertTrue(!PureThPhaseHook.hasPatSplice("x14 = $(1 + 2)"),
        "plain splice has no pattern quote");
    String blueSrc = "#define F14(x) F14(x)\\n#define A14 B14\\n#define B14 A14\\n"
        + "#define F14a(x) G14a(x)\\n#define G14a(x) F14a(x)\\n"
        + "u14 = F14(1)\\nv14 = A14\\nw14 = F14a(1)\\nval14 = $(litE (integerL 1))\\n";
    String blueExpanded = PureThPhaseHook.expandCppForGate(
        new PureThPhaseHook.CppDefineEnv(), blueSrc);
    assertTrue(blueExpanded.contains("u14 = F14(1)"), "self-reference converges");
    assertTrue(blueExpanded.contains("v14 = A14"), "mutual recursion terminates");
    assertTrue(blueExpanded.contains("w14 = F14a(1)"), "mutual functions terminate");
    assertTrue(PureThPhaseHook.cppErrorForCheck(
        new PureThPhaseHook.CppDefineEnv(), blueSrc).isEmpty(), "no budget consumed");
    assertTrue(PureThPhaseHook.evaluateSource("M", blueSrc).isEmpty(),
        "blue-paint shapes pass");
    assertTrue(PureThPhaseHook.findImpurity(\"""" + blue_bad + """\").isEmpty(),
        "regression: mutual recursion now passes");
    String strExpanded = PureThPhaseHook.expandCppForGate(
        new PureThPhaseHook.CppDefineEnv(), \"""" + str_bad + """\");
    assertTrue(strExpanded.contains("\\"hello world\\""),
        "regression: multi-blank stringify renders the oracle spelling");
    assertTrue(!strExpanded.contains("\\"hello   world\\""),
        "regression: verbatim multi-blanks are gone");
    assertEquals("CatCppError",
        PureThPhaseHook.findImpurity(\"""" + bomb_bad + """\").get().category(),
        "regression: fan-out still breaches");
    System.out.println("slice14 vocabulary, stringify, blue paint, and pat/lift agree");
  }

  private static void clangLeg() {
    String shape = \"""" + clang_shape + """\";
    String expanded = PureThPhaseHook.expandCppForGate(
        new PureThPhaseHook.CppDefineEnv(), shape);
    List<String> lines = new ArrayList<>();
    for (String line : expanded.split("\\n")) {
      if (!line.isEmpty() && !line.startsWith("#")) {
        lines.add(line);
      }
    }
    List<String> expected = List.of(
""" + expected_clang + """
    );
    for (String line : lines) {
      System.out.println("CLANGLINE " + line);
    }
    assertEquals(expected, lines, "rendering matches the asserted oracle lines");
    System.out.println("rendering matches the asserted oracle lines");
  }

  private static void driverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("driver14");
    Files.createDirectories(dir);
    String blueSrc =
        "module Blue14 where\\nimport Language.Haskell.TH\\n"
        + "#define A14 B14\\n#define B14 A14\\nv14 = A14\\nval14 = $(litE (integerL 1))\\n";
    Files.write(dir.resolve("Blue14.hs"), blueSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request blueRequest = new SourceDriver.Request(
        "Blue14.hs",
        dir.toAbsolutePath(),
        dir.resolve("blue-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of(), List.of("-XTemplateHaskell"));
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(blueRequest))).isEmpty(),
        "blue-paint shapes pass the file-reading gate");
    String strSrc =
        "module StrPass14 where\\nimport Language.Haskell.TH\\n"
        + "#define S14(x) #x\\ns14 = S14(hello   world)\\nval14 = $(litE (integerL 1))\\n";
    Files.write(dir.resolve("StrPass14.hs"), strSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request strRequest = new SourceDriver.Request(
        "StrPass14.hs",
        dir.toAbsolutePath(),
        dir.resolve("str-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of(), List.of("-XTemplateHaskell"));
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(strRequest))).isEmpty(),
        "normalized stringify passes the file-reading gate");
    String strRunSrc =
        "module StrRun14 where\\nimport Language.Haskell.TH\\n"
        + "#define S14(x) #x\\ns14 = S14(runIO  x)\\nval14 = $(litE (integerL 1))\\n";
    Files.write(dir.resolve("StrRun14.hs"), strRunSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request strRunRequest = new SourceDriver.Request(
        "StrRun14.hs",
        dir.toAbsolutePath(),
        dir.resolve("str-run-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of(), List.of("-XTemplateHaskell"));
    SourceDriver.Result strRunRefused =
        DriverPipeline.run(strRunRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, strRunRefused.status(),
        "stringified runIO REFUSED at the driver gate");
    assertEquals(3, strRunRefused.exitCode(), "refusal exit");
    assertTrue(strRunRefused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(strRunRefused.message().contains("CatRunIO"), "category named");
    assertTrue(strRunRefused.message().contains("runIO"), "symbol named");
    assertTrue(strRunRefused.message().contains("StrRun14"), "module named");
    assertTrue(strRunRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("str-run-out.jar")), "no artifact");
    String blueRunSrc =
        "module BlueRun14 where\\nimport Language.Haskell.TH\\n"
        + "#define A14 B14\\n#define B14 runIO\\nv14 = $(A14)\\n";
    Files.write(dir.resolve("BlueRun14.hs"), blueRunSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request blueRunRequest = new SourceDriver.Request(
        "BlueRun14.hs",
        dir.toAbsolutePath(),
        dir.resolve("blue-run-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of(), List.of("-XTemplateHaskell"));
    SourceDriver.Result blueRunRefused =
        DriverPipeline.run(blueRunRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, blueRunRefused.status(),
        "macro-carried runIO REFUSED at the driver gate");
    assertEquals(3, blueRunRefused.exitCode(), "refusal exit");
    assertTrue(blueRunRefused.message().contains("CatRunIO"), "category named");
    assertTrue(blueRunRefused.message().contains("runIO"), "symbol named");
    assertTrue(blueRunRefused.message().contains("BlueRun14"), "module named");
    assertTrue(blueRunRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("blue-run-out.jar")), "no artifact");
    System.out.println("E2E stringify and blue-paint gates agree with attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("stringify-branch");
    Files.createDirectories(dir);
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "module Main where\\n"
        + "#define S14(x) #x\\n"
        + "#define V14(...) #__VA_ARGS__\\n"
        + "msg :: String\\n"
        + "msg = S14(hello   world)\\n"
        + "val :: String\\n"
        + "val = V14(1,  2,   3)\\n"
        + "main :: IO ()\\n"
        + "main = do\\n"
        + "  putStrLn msg\\n"
        + "  putStrLn val\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("stringify-branch-out.jar");
    SourceDriver.Request request = new SourceDriver.Request(
        "Main.hs",
        dir.toAbsolutePath(),
        out.toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(600),
        false,
        false,
        false,
        false,
        false,
        List.of("-XCPP"));
    SourceDriver.Result result =
        DriverPipeline.run(request, PureThPhaseHook.hooks());
    if (result.status() != SourceDriver.Status.OK) {
      throw new IllegalStateException("full pipeline failed: " + result.message());
    }
    String java = System.getProperty("java.home") + "/bin/java";
    Process child =
        new ProcessBuilder(java, "-jar", out.toString()).redirectErrorStream(true).start();
    String text =
        new String(child.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
    int exit = child.waitFor();
    assertEquals(0, exit, "jar exit, output was: " + text);
    assertTrue(text.strip().equals("hello world\\n1, 2, 3"), "jar prints " + text);
    System.out.println("FULL PIPELINE STRINGIFY ON JVM: hello world / 1, 2, 3");
  }

  private static String verdictOf(String kind) {
    if (kind.equals("REFUSE")) {
      return "REFUSE";
    }
    if (kind.equals("PASS") || kind.equals("FREE")) {
      return "PASS";
    }
    throw new IllegalStateException("bad kind: " + kind);
  }

  private static void assertTrue(boolean condition, String label) {
    if (!condition) {
      throw new IllegalStateException("FAILED: " + label);
    }
  }

  private static void assertEquals(Object want, Object got, String label) {
    if (!Objects.equals(want, got)) {
      throw new IllegalStateException(
          "FAILED " + label + ": want=" + want + " got=" + got);
    }
  }
}
"""


class JavaSlice14Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 14 gate never spawns processes or sockets and stays opt-in."""
        self.assertTrue(HS_HOOK.is_file(), "missing Haskell hook: " + str(HS_HOOK))
        self.assertTrue(JAVA_HOOK.is_file(), "missing Java hook: " + str(JAVA_HOOK))
        self.assertTrue(AST_GATE.is_file(), "missing AST gate: " + str(AST_GATE))
        hook = JAVA_HOOK.read_text(encoding="utf-8")
        for token in ("evaluateSource", "evaluateSourceWithFlags",
                      "evaluateSourceWithEnv", "definedFromFlags",
                      "hasCppDirectives", "hasCppPragma", "cppFileDefines",
                      "expandCppForGate", "activeIncludes", "activeQuoteIncludes",
                      "quoteIncludes", "importsOfText",
                      "importedModules", "includedFiles", "findImpurity",
                      "findImpurityWithDefines", "hasSpliceMarkers",
                      "hasPatSplice", "expandOnce", "checkSiblingSources",
                      "beforeFrontend",
                      "HookRefusal", "hasNestedTyped", "pureDeclBuilders",
                      "pureEnvQueries", "pureFixityQueries", "pureNameQueries",
                      "pureChainQueries", "pureQuoteReify", "pureTypedQueries",
                      "pureReifyQueries", "pureReifyQueriesForCheck",
                      "pureDeclSplices", "pureDeclSplicesForCheck",
                      "purePatSplices", "pureLiftDicts",
                      "purePatSplicesForCheck", "pureLiftDictsForCheck",
                      "pureQuasiDirections", "pureTopDecls",
                      "unitCacheKey", "unitCacheKeyIncludes",
                      "stripKeyNewlines", "isSandboxedDepPath", "stripSandboxedDeps",
                      "headerDefinesOf", "threadHeaderDefines",
                      "includeGraphError", "resolveQuoteInclude",
                      "includeDepOrder", "includeDepError", "fnv1aHash",
                      "normalizeIncludePath", "applyVaCommaSwallow",
                      "evaluateFileWithHeaders", "cppDirectiveWordsForCheck",
                      "pureFixityQueriesForCheck", "pureNameQueriesForCheck",
                      "pureChainQueriesForCheck", "pureQuoteReifyForCheck",
                      "pureTypedQueriesForCheck",
                      "cppErrorForCheck", "cppWarningsForCheck",
                      "formatPureThLogForCheck",
                      "joinLogicalLines", "endsWithJoin", "evalGateIf",
                      "evalGateIfError", "evalGateCompound", "evalMinVersion",
                      "evalBareIf", "parseFuncDefine", "parseDefinedQuery",
                      "takeFuncCallArgs", "GateOutcome", "gateVal",
                      "gateUndecided", "gateErr", "orOutcome", "andOutcome",
                      "combineGateOp", "applyGateOp", "shiftGate",
                      "isVariadicParams", "isDecDigit", "isOctDigit",
                      "isBaseDigit", "isGateSuffix", "suffixEnd",
                      "baseValue", "digitVal",
                      "fixedParamsOf", "joinVaArgs",
                      "parseMinVersionArgs", "parseDecHead", "normNum",
                      "compareNums", "parseDottedTriple",
                      "stripGateQuotes", "stringifyGateArg",
                      "maskHaskellLexemes", "applyTokenPaste", "hasDanglingPaste",
                      "includeExprOf", "pairedLogicalLines", "GateExpansion",
                      "MAX_CPP_EXPAND_DEPTH", "MAX_CPP_EXPAND_BYTES",
                      "MAX_SIBLING_FILES", "MAX_THREADED_HEADERS", "via ",
                      "qRunIO", "qAddModFinalizer", "qAddDependentFile",
                      "addDependentFile",
                      "qAddTopDecls", "qReifyFixity", "qNewName",
                      "mkName", "newName", "lookupTypeName", "lookupValueName",
                      "reifyType", "reifyRoles", "MIN_VERSION_", "VERSION_",
                      "reifyModule", "liftCode", "unTypeQ",
                      "quoteExp", "quotePat", "no iserv",
                      "__VA_ARGS__", "CatCppError", "functionLike",
                      "cyclic include", "missing include",
                      "AppTypeE", "RecC", "DeriveLift", "DerivingLift",
                      "conP", "liftTyped", "blue paint",
                      "stringification", "self-referential", "seen",
                      "unsafeCodeCoerce", "examineCode", "Lift_ByteArray",
                      "qReify", "reifyInstances", "qLookupName",
                      "qAddForeignFile", "live CPP stops the build",
                      "division by zero", "remainder by zero"):
            self.assertIn(token, hook, "hook API missing: " + token)
        for banned in ("ProcessBuilder", "getRuntime().exec", "new Socket(",
                       "java.net.Socket", "java.lang.Process", "SocketChannel"):
            self.assertNotIn(banned, hook,
                             "hook must not spawn processes or sockets: " + banned)
        # Zero collision: the generic seam files and SourceDriver stay
        # hook-free, and the hook never binds itself ambiently; Batch 38
        # Slot 2B intentionally binds PureThPhaseHook in DriverPipeline.
        for path, needle in (
            (ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java", "PureTh"),
            (ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java", "PureTh"),
            (ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs", "PureThSplice"),
        ):
            self.assertNotIn(needle, path.read_text(encoding="utf-8"),
                             "seam file must stay unwired: " + str(path))
        self.assertNotIn("DriverPhaseHooks.bind", hook,
                         "hook must stay opt-in, never self-bind")
        # Slice 14 cross-reference: the Java mirror points at the Note
        # that defines the stringification, blue-paint, and
        # pattern-splice shapes in the Haskell hook (asserted in
        # halves: the doc wrapper reflows the long title).
        self.assertIn("See Note [PureTH Slice 14 stringification,",
                      hook,
                      "Java mirror must reference the Slice 14 Note")
        self.assertIn("blue paint, and pattern splices]",
                      hook,
                      "Java mirror must name the Slice 14 Note")
        self.assertIn("Note [PureTH Slice 14 stringification, blue paint, and pattern splices]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 14 Note")
        self.assertIn("purePatSplices",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 14 pattern vocabulary")
        self.assertIn("pureLiftDicts",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 14 Lift vocabulary")
        self.assertIn("stringifyGateArg",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 14 stringify query")
        self.assertIn("hasPatSplice",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 14 pattern recognizer")
        # All layers refuse the retained effects: runIO aliases, unsafe
        # IO, the finalizer, and foreign-file paths (the AST gate bans
        # the path-qualified foreign-file entry; the text-level hook
        # additionally bans the bare spelling, asserted above).
        for name in ("\"runIO\"", "\"qRunIO\"", "\"unsafePerformIO\"",
                     "\"qAddDependentFile\"", "\"qAddForeignFilePath\"",
                     "\"qAddModFinalizer\""):
            self.assertIn(name, AST_GATE.read_text(encoding="utf-8"),
                          "AST gate must retain the ban: " + name)
        self.assertIn("CatRunIO", AST_GATE.read_text(encoding="utf-8"))

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 14 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice14-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice14ThCppCheck.java"
            harness.write_text(_java_harness(), encoding="utf-8")
            driver_sources = sorted(
                str(p) for p in (ROOT / "jvm/compiler/src/ghcjvm/compiler/driver").glob("*.java"))
            main_sources = [str(ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java"),
                            str(ROOT / "jvm/compiler/src/ghcjvm/compiler/AssembleExecutable.java"),
                            *driver_sources]
            compile_main = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", classpath, "-d", str(main_out), *main_sources],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(compile_main.returncode, 0,
                             "hook compile failed:\n" + compile_main.stderr[-4000:])
            compile_test = subprocess.run(
                [javac, "--release", "25", "-Xlint:all", "-Werror",
                 "-cp", str(main_out) + ":" + classpath,
                 "-d", str(test_out), str(harness)],
                capture_output=True, text=True, timeout=300)
            self.assertEqual(compile_test.returncode, 0,
                             "check compile failed:\n" + compile_test.stderr[-4000:])
            scratch = Path(tmp) / "e2e"
            scratch.mkdir()
            run = subprocess.run(
                [java, "-Xmx1g",
                 "-cp", str(test_out) + ":" + str(main_out) + ":" + classpath,
                 "ghcjvm.compiler.driver.Slice14ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        self.assertEqual(_clanglines_of(run.stdout), CLANG14_EXPECTED,
                         "Java rendering mismatch the asserted oracle lines")
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice14 vocabulary, stringify, blue paint, and pat/lift agree",
            "rendering matches the asserted oracle lines",
            "E2E stringify and blue-paint gates agree with attribution",
            "Slice14ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


# Real TH + CPP fixtures executed by the pinned 9.14 oracle (native
# leg). The pattern module quotes a ``[p| _ |]`` wildcard and the Lift
# modules derive ``Lift`` across a module boundary and splice ``lift``
# and ``liftTyped`` values -- with byte-exact stdout. No mocks, no
# stubs: the real pinned GHC expands the real ``HsSyn`` splices after
# its own CPP.
S14_POINT_HS = (
    "{-# LANGUAGE DeriveLift #-}\n"
    "module S14Point14 (Point14(..)) where\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "data Point14 = Pt14 Int Int deriving (Show, Lift)\n"
)

S14_PAT_HS = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S14Pat14 (const14) where\n"
    "import Language.Haskell.TH\n"
    "const14 :: a -> Int\n"
    "const14 = $(lamE [[p| _ |]] [| 7 |])\n"
)

S14_LIFT_HS = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S14Lift14 (origin14, typed14) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (lift, liftTyped)\n"
    "import S14Point14 (Point14(..))\n"
    "origin14 :: Point14\n"
    "origin14 = $(lift (Pt14 3 4))\n"
    "typed14 :: Point14\n"
    "typed14 = $$(liftTyped (Pt14 1 2))\n"
)

S14_MAIN_HS = (
    "module Main where\n"
    "import S14Pat14 (const14)\n"
    "import S14Lift14 (origin14, typed14)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print (const14 ())\n"
    "  print origin14\n"
    "  print typed14\n"
)

S14_ORACLE_EXPECTED = ["7", "Pt14 3 4", "Pt14 1 2"]


class NativeOracleThCpp14(unittest.TestCase):
    """Positive (+): real pattern quotes and Lift splices run natively.

    A pattern-quote module (``[p| _ |]`` wildcard) plus a two-module
    ``DeriveLift``/``lift``/``liftTyped`` chain compile and run natively
    under the pinned GHC with byte-exact stdout. No mocks, no stubs:
    the real pinned GHC expands the real ``HsSyn`` splices after its
    own CPP.
    """

    def test_real_th_pattern_and_lift_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice14-oracle-") as tmp:
            work = Path(tmp)
            (work / "S14Point14.hs").write_text(S14_POINT_HS, encoding="utf-8")
            (work / "S14Pat14.hs").write_text(S14_PAT_HS, encoding="utf-8")
            (work / "S14Lift14.hs").write_text(S14_LIFT_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S14_MAIN_HS, encoding="utf-8")
            binary = work / "th-pat-lift-oracle14"
            build = subprocess.run(
                [str(ghc), "--make", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "native TH+Lift build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "native TH+Lift run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), S14_ORACLE_EXPECTED,
                         "native TH+Lift output mismatch")

    def test_clang_differential_stringify_and_blue_paint(self) -> None:
        """Differential parity with the ``clang -E`` oracle.

        Every stringify and blue-paint row renders byte-for-byte with
        the gate expansion on both sides: the same selected lines the
        ``CLANGLINE`` legs pin hook-against-hook.
        """
        clang = shutil.which("clang")
        if clang is None:
            self.skipTest("no clang on PATH: stringify differential deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice14-clang-") as tmp:
            work = Path(tmp)
            src = work / "str14.c"
            src.write_text(CLANG14_C, encoding="utf-8")
            run = subprocess.run(
                [clang, "-E", str(src)],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(run.returncode, 0,
                             "clang -E run failed:\n" + run.stderr[-4000:])
            rendered = [line for line in run.stdout.splitlines()
                        if line and not line.startswith("#")]
        self.assertEqual(rendered, CLANG14_EXPECTED,
                         "clang oracle output mismatch:\n" + "\n".join(rendered))


class FrontendExportThCpp14(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 14 fixtures to JSTG.

    Runs the built ``ghc-jvm-frontend`` (the pinned-GHC oracle export)
    over the same native-oracle fixtures and asserts every module
    yields a ``.jstg.json`` document. Skips loudly when the frontend
    binary is absent (``make frontend`` provides it).
    """

    def test_frontend_exports_th_pat_lift_fixtures_to_jstg(self) -> None:
        ghc = _pinned_ghc()
        frontend = ROOT / ".build" / "frontend" / "bin" / "ghc-jvm-frontend"
        if ghc is None:
            self.skipTest("no pinned compiler available; frontend export deferred")
        if not frontend.is_file():
            self.skipTest("no frontend binary under .build; run make frontend first")
        try:
            libdir = subprocess.run(
                [str(ghc), "--print-libdir"],
                capture_output=True, text=True, timeout=60)
        except (OSError, subprocess.SubprocessError):
            self.skipTest("cannot probe pinned GHC libdir")
        if libdir.returncode != 0 or not libdir.stdout.strip():
            self.skipTest("cannot probe pinned GHC libdir")
        with tempfile.TemporaryDirectory(prefix="pureth-slice14-export-") as tmp:
            work = Path(tmp)
            (work / "S14Point14.hs").write_text(S14_POINT_HS, encoding="utf-8")
            (work / "S14Pat14.hs").write_text(S14_PAT_HS, encoding="utf-8")
            (work / "S14Lift14.hs").write_text(S14_LIFT_HS, encoding="utf-8")
            (work / "S14Main14.hs").write_text(
                S14_MAIN_HS.replace("module Main where", "module S14Main14 where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XTemplateHaskell", "S14Main14.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S14Point14", "S14Pat14", "S14Lift14", "S14Main14"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint14(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice14", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots (regression: BootArchive.java defines
        # Note [Bound boot archive reuse] referenced by DriverPipeline.java).
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/BootArchive.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))

    def test_hook_note_cross_file_positive_and_negative(self) -> None:
        """Positive (+) resolved cross-file note vs negative (-) dangling note."""
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice14_pn", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        pos_findings, _ = mod.lint_roots([
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/BootArchive.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
        ])
        self.assertEqual(pos_findings, [])
        neg_findings, _ = mod.lint_roots([
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
        ])
        self.assertTrue(any(f.get("rule") == "note-dangling" for f in neg_findings))

    def test_ast_gate_compiles_strict(self) -> None:
        """The Slice 14 AST-gate rows stay warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST gate compile deferred")
        self.assertTrue(AST_GATE.is_file(), "AST gate module missing: " + str(AST_GATE))
        with tempfile.TemporaryDirectory(prefix="pureth-slice14-gate-") as tmp:
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-fno-code", "--make",
                    "PureThImpurityGate.hs", "-outputdir", tmp,
                ],
                cwd=str(ROOT / "native-hs/pure-th"),
                capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict AST gate typecheck failed:\n" + proc.stderr[-4000:])

    def test_ast_gate_keeps_pat_lift_vocabulary_pure(self) -> None:
        """The AST gate never bans the pure pattern/Lift names it keeps refusing effects for."""
        gate = AST_GATE.read_text(encoding="utf-8")
        for name in ("conP", "lift", "liftTyped", "DeriveLift", "DerivingLift"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure " + name)
        for name in ("\"runIO\"", "\"qRunIO\"", "\"unsafePerformIO\"",
                     "\"qAddDependentFile\"", "\"qAddForeignFilePath\"",
                     "\"qAddModFinalizer\""):
            self.assertIn(name, gate,
                          "AST gate must retain the ban: " + name)


if __name__ == "__main__":
    unittest.main()

