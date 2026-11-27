# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 13: ``#if`` radix/suffix literals, strict
right-hand short-circuiting, declaration splices, and the
``addDependentFile`` alias.

Advances the Slice 12 gate (cached ``#include`` DAGs, VA-ANSI rendering,
reify descriptors) toward real Stackage 9.14 packages and the upstream
``testsuite/tests/th/`` shapes named in the slice: version guards written
with prefixed and suffixed integer literals, configuration guards that
rely on short-circuit selection over failing branches, declaration
splices (``[d| ... |]``) with fresh names, and file dependencies
registered through either spelling -- while every effect stays
fail-closed.

* Radix and suffix literals: ``#if`` numbers read ``0x`` hexadecimal,
  ``0b`` binary, ``0`` octal, and decimal cores, each with an optional
  ``U``/``L`` suffix run (``1U``, ``1L``, ``1UL``), valued exactly as
  the clang-backed oracle values them (``010`` is 8, ``0b101`` is 5,
  ``0xFFul`` is 255). A malformed core (``08``, a bare ``0x``,
  ``0b102``) never parses, so the branch keeps the Slice 8 undecided
  reading; the oracle rejects the build either way, so no compiled
  impurity can hide there (documented divergence, asserted on both
  sides).
* Strict right-hand short-circuiting: ``&&`` with a zero left side and
  ``||`` with a nonzero left side decide without evaluating the right
  side, so ``0 && (1/0)``, ``1 || (1/0)``, and the unknown-macro twins
  select exactly as the oracle selects them. Unknown identifiers on an
  evaluated path stay undecided; a division or remainder by zero on an
  evaluated path is a live CPP error refused under ``CatCppError``,
  exactly as the oracle rejects the build. A div-zero inside a skipped
  (outer-dead or already-taken) branch stays inert. Negative and
  gigantic shifts keep the Slice 9 undecided reading.
* Declaration splices and fresh names: ``[d| ... |]`` bodies splice
  pure declaration groups while ``qNewName``/``newName`` freshen
  binders (``pureDeclSplices``). ``addDependentFile`` joins the banned
  table (``CatFileIO``) and the sandbox blanker, so an in-sandbox
  relative literal passes exactly like ``qAddDependentFile`` while
  ``..`` escapes, absolute paths, and non-literal arguments fail
  closed. The blanker runs on the unmasked source: the Slice 11 lexeme
  mask blanks string quotes, so stripping after expansion could never
  match (the Slice 6 regression this slice repairs -- ``dep-sandboxed``
  refused at the unit level before this slice and passes after).

Oracle scope (INV-TEST-002: verified facts, labelled as such):

* Pinned GHC 9.14 preprocesses with clang: the exact ``#if`` branch
  selection and the ``division by zero in preprocessor expression``
  / ``remainder by zero in preprocessor expression`` hard errors below
  were probed against the pinned oracle (``ghc -E -XCPP``) during slice
  development and are asserted byte-for-byte. ``clang -E`` on the
  shared ``CLANG13_C`` fixture renders the same selected lines as the
  gate expansion on both sides.
* The real TH fixtures (``[d| ... |]`` declaration groups, ``qNewName``
  / ``newName`` fresh binders, sandboxed ``addDependentFile``) compile
  and run natively under the pinned 9.14 oracle with byte-exact
  stdout (``S13_ORACLE_EXPECTED``); the evaluated-div-zero fixture
  fails the native build with the oracle's own ``division by zero``
  diagnostic while the gate refuses it under ``CatCppError`` (both
  sides fail closed, neither compiles past it).
* Residual divergences (asserted, never silent): a malformed core such
  as ``08`` or ``0b102`` is a hard oracle error but keeps the gate's
  undecided reading (the build fails either way, so no impurity can
  compile past either side); ``UNKNOWN || 1`` is live under the
  oracle's unknown-as-0 rule but stays undecided (inactive) at the
  gate -- conservative, never a pass. Neither divergence moves a
  verdict the oracle itself moves.

Regression: Slice 12 mishandled every Slice 13 shape below. Octal,
binary, and suffixed literals stayed undecided (``OCT13_BAD`` refused a
pure branch the oracle selects). ``0 && (1/0)`` and ``1 || (1/0)``
stayed undecided instead of selecting (``SHORT13_BAD`` refused a pure
branch the oracle selects). Evaluated div-zero passed silently
(``DIV13_BAD`` passed a build the oracle rejects). Sandboxed
``qAddDependentFile`` literals refused at the unit level (``DEP13_BAD``
failed while the oracle compiles the dependency edge fine), and the
bare ``addDependentFile`` alias passed silently on every path
(``ALIAS13_BAD`` was never classified). Slice 12 verdicts that already
agreed (hex literals, bitwise operators, unknown quoters, foreign-file
entries, macro bombs) are re-pinned unchanged.

Positive (+): radix/suffixed literals selecting pure branches,
short-circuited div-zero and unknown twins, skipped-branch div-zero
inertness, ``#elif`` radix selection, ``[d| ... |]`` groups, fresh
names, and sandboxed dependencies under both spellings pass on both
sides with no subprocess, no socket, and no ``iserv``; the
GHC-compiled fixtures execute for real under the pinned 9.14 oracle
(``S13_ORACLE_EXPECTED``, byte-exact), and the branch-selection fixture
additionally runs on the JVM when installed pipeline resources are
present.

Negative (-): evaluated division and remainder by zero (in ``#if`` and
in a taken ``#elif``), ``..`` traversal and absolute paths under both
dependency spellings, non-literal dependency arguments, ``runIO`` /
``qRunIO`` / ``unsafePerformIO`` / ``qAddForeignFile*`` (including
inside declaration splices) fail closed deterministically (Haskell
``Left PhaseHookRefusal``; Java ``HookRefusal``; end-to-end pipeline
``REFUSED`` with exit 3 and no published artifact), every refusal
attributed with ``(no iserv)``.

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

# (label, module name, source): pure Slice 13 shapes, all must pass the
# header-blind unit verdict on both sides.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper13",
     "module Helper13 where\nmkTwo13 = 1 + 2\n"),
    ("hex-live", "HexLive13",
     "module HexLive13 where\nimport Language.Haskell.TH\n"
     "#if 0x10 == 16\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("oct-live", "OctLive13",
     "module OctLive13 where\nimport Language.Haskell.TH\n"
     "#if 010 == 8\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("bin-live", "BinLive13",
     "module BinLive13 where\nimport Language.Haskell.TH\n"
     "#if 0b101 == 5\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("bin-upper-live", "BinUpperLive13",
     "module BinUpperLive13 where\nimport Language.Haskell.TH\n"
     "#if 0B11 == 3\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("suffix-u-live", "SuffixULive13",
     "module SuffixULive13 where\nimport Language.Haskell.TH\n"
     "#if 1U == 1\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("suffix-l-live", "SuffixLLive13",
     "module SuffixLLive13 where\nimport Language.Haskell.TH\n"
     "#if 1L == 1\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("suffix-ul-live", "SuffixUlLive13",
     "module SuffixUlLive13 where\nimport Language.Haskell.TH\n"
     "#if 1UL == 1\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("suffix-hex-live", "SuffixHexLive13",
     "module SuffixHexLive13 where\nimport Language.Haskell.TH\n"
     "#if 0xFFul == 255\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("hex-upper-live", "HexUpperLive13",
     "module HexUpperLive13 where\nimport Language.Haskell.TH\n"
     "#if 0XAB == 0xab\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("bit-not-live", "BitNotLive13",
     "module BitNotLive13 where\nimport Language.Haskell.TH\n"
     "#if ~0 == -1\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("bit-shift-live", "BitShiftLive13",
     "module BitShiftLive13 where\nimport Language.Haskell.TH\n"
     "#if (1 << 3) == 8 && (8 >> 2) == 2\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("bit-mask-live", "BitMaskLive13",
     "module BitMaskLive13 where\nimport Language.Haskell.TH\n"
     "#if (0xF0 & 0x0F) == 0 && (0xF0 | 0x0F) == 0xFF "
     "&& (0xFF ^ 0x0F) == 0xF0\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("short-or-div", "ShortOrDiv13",
     "module ShortOrDiv13 where\nimport Language.Haskell.TH\n"
     "#if 1 || (1/0)\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("short-and-div", "ShortAndDiv13",
     "module ShortAndDiv13 where\nimport Language.Haskell.TH\n"
     "#if 0 && (1/0)\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood13 = $(litE (integerL 1))\n#endif\n"),
    ("short-or-unknown", "ShortOrUnknown13",
     "module ShortOrUnknown13 where\nimport Language.Haskell.TH\n"
     "#if 1 || NOPE13X\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("short-and-unknown", "ShortAndUnknown13",
     "module ShortAndUnknown13 where\nimport Language.Haskell.TH\n"
     "#if 0 && NOPE13X\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood13 = $(litE (integerL 1))\n#endif\n"),
    ("elif-radix", "ElifRadix13",
     "module ElifRadix13 where\nimport Language.Haskell.TH\n"
     "#if 0\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#elif 010 == 8\ngood13 = $(litE (integerL 1))\n"
     "#else\nbad13b = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("elif-skip-div", "ElifSkipDiv13",
     "module ElifSkipDiv13 where\nimport Language.Haskell.TH\n"
     "#if 1\ngood13 = $(litE (integerL 1))\n"
     "#elif 1 && (1/0)\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\nbad13b = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("dead-nested-div", "DeadNestedDiv13",
     "module DeadNestedDiv13 where\nimport Language.Haskell.TH\n"
     "#if 0\n#if 1/0\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
     "#else\ngood13 = $(litE (integerL 1))\n#endif\n"),
    ("decl-d", "DeclD13",
     "module DeclD13 where\nimport Language.Haskell.TH\n"
     "$(do { ds <- [d| thing13 :: Int\n"
     "                 thing13 = 40 + 2 |]\n"
     "     ; return ds })\n"),
    ("fresh-qnew", "FreshQNew13",
     "module FreshQNew13 where\nimport Language.Haskell.TH\n"
     "val13 = $(do { n <- qNewName \"fresh13\"\n"
     "  ; m <- newName \"fresh13b\"\n"
     "  ; addDependentFile \"dep13.txt\"\n"
     "  ; litE (integerL 1) })\n"),
    ("dep-q-sandboxed", "DepQSandboxed13",
     "module DepQSandboxed13 where\nimport Language.Haskell.TH\n"
     "setup = qAddDependentFile \"data/vals13.txt\"\n"
     "val = $(litE (integerL 4))\n"),
    ("dep-alias-sandboxed", "DepAliasSandboxed13",
     "module DepAliasSandboxed13 where\nimport Language.Haskell.TH\n"
     "setup = addDependentFile \"dep13b.txt\"\n"
     "val = $(litE (integerL 4))\n"),
]

# (label, module name, source, banned token, category): Slice 13
# impure shapes, all refused at the header-blind unit level.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-div-evaluated", "BadDivEval13",
     "module BadDivEval13 where\nimport Language.Haskell.TH\n"
     "#if 1 && (1/0)\ngood13 = $(litE (integerL 1))\n"
     "#else\ngood13b = $(litE (integerL 2))\n#endif\n",
     "error", "CatCppError"),
    ("bad-mod-evaluated", "BadModEval13",
     "module BadModEval13 where\nimport Language.Haskell.TH\n"
     "#if (2 % 0) == 0\ngood13 = $(litE (integerL 1))\n"
     "#else\ngood13b = $(litE (integerL 2))\n#endif\n",
     "error", "CatCppError"),
    ("bad-div-elif", "BadDivElif13",
     "module BadDivElif13 where\nimport Language.Haskell.TH\n"
     "#if 0\ngood13 = $(litE (integerL 1))\n"
     "#elif 1 && (1/0)\ngood13b = $(litE (integerL 2))\n"
     "#else\ngood13c = $(litE (integerL 3))\n#endif\n",
     "error", "CatCppError"),
    ("bad-dep-traverse", "BadDepTraverse13",
     "module BadDepTraverse13 where\nimport Language.Haskell.TH\n"
     "val13 = $(do { addDependentFile \"../evil13.txt\"; litE (integerL 1) })\n",
     "addDependentFile", "CatFileIO"),
    ("bad-dep-absolute", "BadDepAbsolute13",
     "module BadDepAbsolute13 where\nimport Language.Haskell.TH\n"
     "val13 = $(do { addDependentFile \"/etc/passwd13\"; litE (integerL 1) })\n",
     "addDependentFile", "CatFileIO"),
    ("bad-qdep-traverse", "BadQDepTraverse13",
     "module BadQDepTraverse13 where\nimport Language.Haskell.TH\n"
     "val13 = $(do { qAddDependentFile \"../evil13q.txt\"; litE (integerL 1) })\n",
     "qAddDependentFile", "CatFileIO"),
    ("bad-dep-nonlit", "BadDepNonLit13",
     "module BadDepNonLit13 where\nimport Language.Haskell.TH\n"
     "val13 = $(do { addDependentFile depFile13; litE (integerL 1) })\n",
     "addDependentFile", "CatFileIO"),
    ("bad-runio", "BadRunIO13",
     "module BadRunIO13 where\nimport Language.Haskell.TH\n"
     "val13 = $(runIO (return (LitE (IntegerL 1))))\n",
     "runIO", "CatRunIO"),
    ("bad-qrunio", "BadQRunIO13",
     "module BadQRunIO13 where\nimport Language.Haskell.TH\n"
     "val13 = $(qRunIO getLine)\n",
     "qRunIO", "CatRunIO"),
    ("bad-unsafe", "BadUnsafe13",
     "module BadUnsafe13 where\nimport Language.Haskell.TH\n"
     "val13 = $(unsafePerformIO (return (LitE (IntegerL 1))))\n",
     "unsafePerformIO", "CatUnsafePerform"),
    ("bad-foreign-file", "BadForeignFile13",
     "module BadForeignFile13 where\nimport Language.Haskell.TH\n"
     "setup13 = $(do { qAddForeignFile \"c13\" \"o13\"; litE (integerL 1) })\n",
     "qAddForeignFile", "CatFileIO"),
    ("bad-foreign-file-path", "BadForeignFilePath13",
     "module BadForeignFilePath13 where\nimport Language.Haskell.TH\n"
     "setup13 = $(do { qAddForeignFilePath \"c13\" \"o13\"; litE (integerL 1) })\n",
     "qAddForeignFilePath", "CatFileIO"),
    ("bad-decl-runio", "BadDeclRunIO13",
     "module BadDeclRunIO13 where\nimport Language.Haskell.TH\n"
     "$(do { ds <- [d| thing13 :: Int\n"
     "                 thing13 = 40 + 2 |]\n"
     "     ; _ <- runIO (return (LitE (IntegerL 1)))\n"
     "     ; return ds })\n",
     "runIO", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The Slice 13 regression reproducers. Slice 12 refused pure branches
# guarded by octal/binary/suffixed literals (``OCT13_BAD`` now selects
# the pure ``#if`` branch), stayed undecided on short-circuited
# div-zero (``SHORT13_BAD`` now selects the live ``#else`` branch),
# passed evaluated div-zero silently (``DIV13_BAD`` now refuses under
# ``CatCppError``), refused sandboxed dependency literals at the unit
# level (``DEP13_BAD`` now passes), and never classified the bare
# ``addDependentFile`` alias (``ALIAS13_BAD`` now passes sandboxed and
# refuses ``../`` escapes).
OCT13_BAD = (
    "module OctBad13 where\nimport Language.Haskell.TH\n"
    "#if 010 == 8\ngood13 = $(litE (integerL 1))\n"
    "#else\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
SHORT13_BAD = (
    "module ShortBad13 where\nimport Language.Haskell.TH\n"
    "#if 0 && (1/0)\nbad13 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\ngood13 = $(litE (integerL 1))\n#endif\n"
)
DIV13_BAD = (
    "module DivBad13 where\nimport Language.Haskell.TH\n"
    "#if 1 && (1/0)\ngood13 = $(litE (integerL 1))\n"
    "#else\ngood13b = $(litE (integerL 2))\n#endif\n"
)
DEP13_BAD = (
    "module DepBad13 where\nimport Language.Haskell.TH\n"
    "setup = qAddDependentFile \"data/vals.txt\"\n"
    "val = $(litE (integerL 4))\n"
)
ALIAS13_BAD = (
    "module AliasBad13 where\nimport Language.Haskell.TH\n"
    "val13 = $(do { addDependentFile \"dep13.txt\"; litE (integerL 1) })\n"
)
ALIAS13_ESCAPE = (
    "module AliasEscape13 where\nimport Language.Haskell.TH\n"
    "val13 = $(do { addDependentFile \"../evil13.txt\"; litE (integerL 1) })\n"
)

# Hook-against-hook evaluation photons: every ``#if`` expression
# below must render the identical outcome line on both sides. The
# outcomes double as the asserted oracle lines (probed against pinned
# GHC 9.14 ``ghc -E -XCPP`` during slice development): radix and
# suffix literals decide by value, short-circuited sides never
# evaluate, evaluated div-zero is ``ERROR``, unknowns and malformed
# cores are ``UNDECIDED``.
EVAL13_ROWS: list[tuple[str, str]] = [
    ("0x10 == 16", "TRUE"),
    ("010 == 8", "TRUE"),
    ("0b101 == 5", "TRUE"),
    ("0B11 == 3", "TRUE"),
    ("1U == 1", "TRUE"),
    ("1L == 1", "TRUE"),
    ("1UL == 1", "TRUE"),
    ("0xFFul == 255", "TRUE"),
    ("0XAB == 0xab", "TRUE"),
    ("~0 == -1", "TRUE"),
    ("(1 << 3) == 8", "TRUE"),
    ("(8 >> 2) == 2", "TRUE"),
    ("(0xF0 & 0x0F) == 0", "TRUE"),
    ("(0xF0 | 0x0F) == 0xFF", "TRUE"),
    ("(0xFF ^ 0x0F) == 0xF0", "TRUE"),
    ("0 && (1/0)", "FALSE"),
    ("1 || (1/0)", "TRUE"),
    ("0 && NOPE13X", "FALSE"),
    ("1 || NOPE13X", "TRUE"),
    ("1 && (1/0)", "ERROR:division by zero in preprocessor expression"),
    ("0 || (1 % 0)", "ERROR:remainder by zero in preprocessor expression"),
    ("NOPE13X + 1", "UNDECIDED"),
    ("08 == 8", "UNDECIDED"),
    ("1ULx == 1", "UNDECIDED"),
]

# The ``clang -E`` branch-selection oracle fixture: the gate expansion
# of the same text must select the identical content lines on both
# sides (``e`` takes the ``#else`` arm everywhere).
CLANG13_C = (
    "#if 0x10 == 16\na = 1\n#else\na = 0\n#endif\n"
    "#if 010 == 8\nb = 1\n#else\nb = 0\n#endif\n"
    "#if 0b101 == 5\nc = 1\n#else\nc = 0\n#endif\n"
    "#if 1UL == 1\nd = 1\n#else\nd = 0\n#endif\n"
    "#if 0 && (1/0)\ne = 1\n#else\ne = 0\n#endif\n"
    "#if 1 || (1/0)\nf = 1\n#else\nf = 0\n#endif\n"
    "#if ~0 == -1\ng = 1\n#else\ng = 0\n#endif\n"
    "#if (1 << 3) == 8\nh = 1\n#else\nh = 0\n#endif\n"
)
CLANG13_EXPECTED = [
    "a = 1", "b = 1", "c = 1", "d = 1",
    "e = 0", "f = 1", "g = 1", "h = 1",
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
        "-- Discriminator for Slice 13, generated into scratch; never committed.",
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
    for const in ("OCT13_BAD", "SHORT13_BAD", "DIV13_BAD", "DEP13_BAD"):
        lines.append(_hs_id(const.lower()) + " :: String")
    lines.append("oct13_bad = " + '"' + _hs_escape(OCT13_BAD) + '"')
    lines.append("short13_bad = " + '"' + _hs_escape(SHORT13_BAD) + '"')
    lines.append("div13_bad = " + '"' + _hs_escape(DIV13_BAD) + '"')
    lines.append("dep13_bad = " + '"' + _hs_escape(DEP13_BAD) + '"')
    lines.append("alias13_bad :: String")
    lines.append("alias13_bad = " + '"' + _hs_escape(ALIAS13_BAD) + '"')
    lines.append("alias13_escape :: String")
    lines.append("alias13_escape = " + '"' + _hs_escape(ALIAS13_ESCAPE) + '"')
    lines.append("clang13_shape :: String")
    lines.append("clang13_shape = " + '"' + _hs_escape(CLANG13_C) + '"')
    lines.append("evals13 :: [String]")
    lines.append("evals13 = [" + ", ".join('"' + _hs_escape(expr) + '"'
                                          for expr, _ in EVAL13_ROWS) + "]")
    lines += [
        "",
        "renderEval13 :: String -> String",
        "renderEval13 expr = case evalGateIfError [] [] expr of",
        "  Just msg -> \"ERROR:\" ++ msg",
        "  Nothing -> case evalGateIfFull [] [] expr of",
        "    Just True -> \"TRUE\"",
        "    Just False -> \"FALSE\"",
        "    Nothing -> \"UNDECIDED\"",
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
        "      pureThSpliceHooks) \"Helper13\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"decl-splice vocabulary named\"",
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
        "  check \"hex decides\"",
        "    (evalGateIfFull [] [] \"0x10 == 16\" == Just True)",
        "  check \"octal decides\"",
        "    (evalGateIfFull [] [] \"010 == 8\" == Just True)",
        "  check \"binary decides\"",
        "    (evalGateIfFull [] [] \"0b101 == 5\" == Just True)",
        "  check \"suffix decides\"",
        "    (evalGateIfFull [] [] \"1UL == 1\" == Just True",
        "      && evalGateIfFull [] [] \"0xFFul == 255\" == Just True)",
        "  check \"bitwise decides\"",
        "    (evalGateIfFull [] [] \"~0 == -1\" == Just True",
        "      && evalGateIfFull [] [] \"(1 << 3) == 8\" == Just True",
        "      && evalGateIfFull [] [] \"(0xF0 & 0x0F) == 0\" == Just True)",
        "  check \"short-circuit && suppresses div-zero\"",
        "    (evalGateIfFull [] [] \"0 && (1/0)\" == Just False)",
        "  check \"short-circuit || suppresses div-zero\"",
        "    (evalGateIfFull [] [] \"1 || (1/0)\" == Just True)",
        "  check \"short-circuit suppresses unknowns\"",
        "    (evalGateIfFull [] [] \"0 && NOPE13X\" == Just False",
        "      && evalGateIfFull [] [] \"1 || NOPE13X\" == Just True)",
        "  check \"evaluated div-zero names the live error\"",
        "    (evalGateIfError [] [] \"1 && (1/0)\"",
        "      == Just \"division by zero in preprocessor expression\")",
        "  check \"evaluated remainder-by-zero names the live error\"",
        "    (evalGateIfError [] [] \"0 || (1 % 0)\"",
        "      == Just \"remainder by zero in preprocessor expression\")",
        "  check \"short-circuited div-zero raises nothing\"",
        "    (evalGateIfError [] [] \"0 && (1/0)\" == Nothing)",
        "  check \"unknowns raise no error\"",
        "    (evalGateIfError [] [] \"NOPE13X + 1\" == Nothing)",
        "  check \"malformed octal stays undecided\"",
        "    (evalGateIfFull [] [] \"08 == 8\" == Nothing",
        "      && evalGateIfError [] [] \"08 == 8\" == Nothing)",
        "  check \"sandbox predicates\"",
        "    (isSandboxedDepPath \"dep13.txt\"",
        "      && isSandboxedDepPath \"a/b.h\"",
        "      && not (isSandboxedDepPath \"../evil13.txt\")",
        "      && not (isSandboxedDepPath \"/etc/passwd13\")",
        "      && not (isSandboxedDepPath \"\")",
        "      && not (isSandboxedDepPath \"dep\\NUL.txt\"))",
        "  check \"strip blanks both spellings length-preserving\"",
        "    (let stripped = stripSandboxedDeps alias13_bad",
        "      in length stripped == length alias13_bad",
        "        && stripSandboxedDeps dep13_bad /= dep13_bad",
        "        && stripSandboxedDeps alias13_escape == alias13_escape)",
        "  check \"regression: octal now selects the pure branch\"",
        "    (findImpurity oct13_bad == Nothing)",
        "  check \"regression: short-circuit now selects the live else\"",
        "    (findImpurity short13_bad == Nothing)",
        "  check \"regression: evaluated div-zero refuses CatCppError\"",
        "    (case findImpurity div13_bad of",
        "      Just hit -> hitCategory hit == \"CatCppError\" && hitSymbol hit == \"error\"",
        "      Nothing -> False)",
        "  check \"regression: sandboxed dep now passes\"",
        "    (findImpurity dep13_bad == Nothing)",
        "  check \"regression: alias sandboxed passes, escape refuses\"",
        "    (findImpurity alias13_bad == Nothing",
        "      && case findImpurity alias13_escape of",
        "        Just hit -> hitCategory hit == \"CatFileIO\"",
        "          && hitSymbol hit == \"addDependentFile\"",
        "        Nothing -> False)",
        "  mapM_ (\\expr -> putStrLn (\"EVAL \" ++ expr ++ \" \" ++ renderEval13 expr)) evals13",
        "  mapM_ putStrLn",
        "    [\"CLANGLINE \" ++ line | line <- lines",
        "      (expandCppForGateFull [] [] clang13_shape),",
        "      not (null line), not (startsHash line)]",
        "  putStrLn \"regression: Slice 12 gap shapes decided at unit level\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 13 radix, short-circuit, and decl splices pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: evaluated div-zero, escapes, and effects fail closed\"")
    lines.append("  putStrLn \"Slice13SpliceCheck: all legs green\"")
    return "\n".join(lines) + "\n"


def _verdicts_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("VERDICT ")]


def _evals_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("EVAL ")]


def _clanglines_of(output: str) -> list[str]:
    return [line.split(" ", 1)[1]
            for line in output.splitlines() if line.startswith("CLANGLINE ")]


def _expected_evals() -> list[str]:
    return ["EVAL " + expr + " " + outcome for expr, outcome in EVAL13_ROWS]


class HaskellSlice13Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 13 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing: " + str(HS_HOOK))
        with tempfile.TemporaryDirectory(prefix="pureth-slice13-obj-") as tmp:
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
        """Triad on the Haskell side; records VERDICTs, EVALs, and CLANGLINEs."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook run deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice13-check-") as tmp:
            check_src = Path(tmp) / "Slice13SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice13-splice-check"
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
            "regression: Slice 12 gap shapes decided at unit level",
            "positive: Slice 13 radix, short-circuit, and decl splices pass deterministically",
            "negative: evaluated div-zero, escapes, and effects fail closed",
            "Slice13SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")
        self.assertEqual(_evals_of(run.stdout), _expected_evals(),
                         "Haskell EVAL photons mismatch the asserted oracle lines")
        self.assertEqual(_clanglines_of(run.stdout), CLANG13_EXPECTED,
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
    oct_bad = _java_escape(OCT13_BAD)
    short_bad = _java_escape(SHORT13_BAD)
    div_bad = _java_escape(DIV13_BAD)
    dep_bad = _java_escape(DEP13_BAD)
    alias_bad = _java_escape(ALIAS13_BAD)
    alias_escape = _java_escape(ALIAS13_ESCAPE)
    clang_shape = _java_escape(CLANG13_C)
    eval_rows = ",\n".join(
        '      new String[]{"' + _java_escape(expr) + '", "'
        + _java_escape(outcome) + '"}'
        for expr, outcome in EVAL13_ROWS)
    expected_clang = ",\n".join('      "' + _java_escape(line) + '"'
                               for line in CLANG13_EXPECTED)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 13, generated into scratch; never committed.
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

/** Radix literals, short-circuiting, decl splices, and the dep alias. */
public final class Slice13ThCppCheck {
  private Slice13ThCppCheck() {}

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
    slice13Extras();
    evalLeg();
    clangLeg();
    driverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice13ThCppCheck: all legs green");
  }

  private static void slice13Extras() {
    assertEquals(List.of("qNewName", "newName", "addDependentFile"),
        PureThPhaseHook.pureDeclSplicesForCheck(), "decl-splice vocabulary named");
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
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "0x10 == 16"), "hex decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "010 == 8"), "octal decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "0b101 == 5"), "binary decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "1UL == 1"), "suffix decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "~0 == -1"), "complement decides");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "(1 << 3) == 8"), "shift decides");
    assertEquals(Boolean.FALSE, PureThPhaseHook.evalGateIf(empty, "0 && (1/0)"),
        "short-circuit && suppresses div-zero");
    assertEquals(Boolean.TRUE, PureThPhaseHook.evalGateIf(empty, "1 || (1/0)"),
        "short-circuit || suppresses div-zero");
    assertTrue(PureThPhaseHook.evalGateIfError(empty, "1 && (1/0)") != null
        && PureThPhaseHook.evalGateIfError(empty, "1 && (1/0)").contains("division by zero"),
        "evaluated div-zero names the live CPP error");
    assertTrue(PureThPhaseHook.evalGateIfError(empty, "0 && (1/0)") == null,
        "short-circuited div-zero raises nothing");
    assertTrue(PureThPhaseHook.isSandboxedDepPath("dep13.txt"), "relative dep sandboxed");
    assertTrue(PureThPhaseHook.isSandboxedDepPath("a/b.h"), "nested dep sandboxed");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("../evil13.txt"), "traversal not sandboxed");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("/etc/passwd13"), "absolute not sandboxed");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath(""), "empty not sandboxed");
    String alias = \"""" + alias_bad + """\";
    String stripped = PureThPhaseHook.stripSandboxedDeps(alias);
    assertEquals(alias.length(), stripped.length(), "strip preserves length");
    assertTrue(!stripped.equals(alias), "strip blanks the sandboxed alias");
    assertEquals(\"""" + alias_escape + """\",
        PureThPhaseHook.stripSandboxedDeps(\"""" + alias_escape + """\"),
        "strip leaves escapes verbatim");
    assertTrue(PureThPhaseHook.findImpurity(\"""" + oct_bad + """\").isEmpty(),
        "regression: octal now selects the pure branch");
    assertTrue(PureThPhaseHook.findImpurity(\"""" + short_bad + """\").isEmpty(),
        "regression: short-circuit now selects the live else");
    assertEquals("CatCppError",
        PureThPhaseHook.findImpurity(\"""" + div_bad + """\").get().category(),
        "regression: evaluated div-zero refuses CatCppError");
    assertTrue(PureThPhaseHook.findImpurity(\"""" + dep_bad + """\").isEmpty(),
        "regression: sandboxed dep now passes");
    assertTrue(PureThPhaseHook.findImpurity(alias).isEmpty(),
        "regression: alias sandboxed passes");
    System.out.println("slice13 vocabulary, radix, short-circuit, and deps agree on both sides");
  }

  private static void evalLeg() {
    List<String[]> rows = List.of(
""" + eval_rows + """
    );
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    for (String[] row : rows) {
      String expr = row[0];
      String want = row[1];
      String err = PureThPhaseHook.evalGateIfError(empty, expr);
      String got;
      if (err != null) {
        got = "ERROR:" + err;
      } else {
        Boolean cond = PureThPhaseHook.evalGateIf(empty, expr);
        got = cond == null ? "UNDECIDED" : (cond ? "TRUE" : "FALSE");
      }
      assertEquals(want, got, "eval " + expr);
      System.out.println("EVAL " + expr + " " + got);
    }
    System.out.println("eval photons match the asserted oracle lines");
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
    assertEquals(expected, lines, "branch selection matches the asserted oracle lines");
    System.out.println("branch selection matches the asserted oracle lines");
  }

  private static void driverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("driver13");
    Files.createDirectories(dir);
    String divSrc = \"""" + div_bad + """\";
    Files.write(dir.resolve("DivZero13.hs"), divSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request divRequest = new SourceDriver.Request(
        "DivZero13.hs",
        dir.toAbsolutePath(),
        dir.resolve("div-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result divRefused =
        DriverPipeline.run(divRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, divRefused.status(),
        "evaluated div-zero REFUSED at the driver gate");
    assertEquals(3, divRefused.exitCode(), "refusal exit");
    assertTrue(divRefused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(divRefused.message().contains("CatCppError"), "category named");
    assertTrue(divRefused.message().contains("division by zero"), "error named");
    assertTrue(divRefused.message().contains("DivZero13"), "module named");
    assertTrue(divRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("div-out.jar")), "no artifact");
    String shortSrc = \"""" + short_bad + """\";
    Files.write(dir.resolve("Short13.hs"), shortSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request shortRequest = new SourceDriver.Request(
        "Short13.hs",
        dir.toAbsolutePath(),
        dir.resolve("short-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(shortRequest))).isEmpty(),
        "short-circuit pure else passes the file-reading gate");
    String depSrc = \"""" + alias_bad + """\";
    Files.write(dir.resolve("DepOk13.hs"), depSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request depRequest = new SourceDriver.Request(
        "DepOk13.hs",
        dir.toAbsolutePath(),
        dir.resolve("dep-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(depRequest))).isEmpty(),
        "sandboxed alias passes the file-reading gate");
    String travSrc = \"""" + alias_escape + """\";
    Files.write(dir.resolve("BadDep13.hs"), travSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request travRequest = new SourceDriver.Request(
        "BadDep13.hs",
        dir.toAbsolutePath(),
        dir.resolve("trav-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result travRefused =
        DriverPipeline.run(travRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, travRefused.status(),
        "traversal alias REFUSED at the driver gate");
    assertEquals(3, travRefused.exitCode(), "refusal exit");
    assertTrue(travRefused.message().contains("CatFileIO"), "category named");
    assertTrue(travRefused.message().contains("addDependentFile"), "alias named");
    assertTrue(travRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("trav-out.jar")), "no artifact");
    System.out.println("E2E div-zero, short-circuit, and dep alias agree with attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("radix-branch");
    Files.createDirectories(dir);
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "module Main where\\n"
        + "#if 0x10 == 16 && 010 == 8 && 0b101 == 5 && 1UL == 1\\n"
        + "two :: Int\\n"
        + "two = 40\\n"
        + "#else\\n"
        + "two :: Int\\n"
        + "two = 0\\n"
        + "#endif\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 2)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("radix-branch-out.jar");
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
    assertTrue(text.strip().equals("42"), "jar prints 42, got: " + text);
    System.out.println("FULL PIPELINE RADIX BRANCH ON JVM: 42");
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


class JavaSlice13Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 13 gate never spawns processes or sockets and stays opt-in."""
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
                      "expandOnce", "checkSiblingSources", "beforeFrontend",
                      "HookRefusal", "hasNestedTyped", "pureDeclBuilders",
                      "pureEnvQueries", "pureFixityQueries", "pureNameQueries",
                      "pureChainQueries", "pureQuoteReify", "pureTypedQueries",
                      "pureReifyQueries", "pureReifyQueriesForCheck",
                      "pureDeclSplices", "pureDeclSplicesForCheck",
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
                      "parseMinVersionArgs", "parseDecHead", "normNum", "compareNums",
                      "parseDottedTriple",
                      "stripGateQuotes",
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
                      "AppTypeE", "RecC", "DeriveLift",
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
        # Slice 13 cross-reference: the Java mirror points at the Note
        # that defines the radix, short-circuit, and decl-splice shapes
        # in the Haskell hook (asserted in halves: the doc wrapper reflows
        # the long title).
        self.assertIn("See Note [PureTH Slice 13 radix literals,",
                      hook,
                      "Java mirror must reference the Slice 13 Note")
        self.assertIn("short-circuit, and decl splices]",
                      hook,
                      "Java mirror must name the Slice 13 Note")
        self.assertIn("Note [PureTH Slice 13 radix literals, short-circuit, and decl splices]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 13 Note")
        self.assertIn("pureDeclSplices",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 13 vocabulary")
        self.assertIn("evalGateIfError",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 13 error query")
        # All layers refuse the retained effects: the finalizer, the
        # foreign-file entries, and the runIO aliases.
        self.assertIn('"qAddModFinalizer"',
                      AST_GATE.read_text(encoding="utf-8"),
                      "AST gate must ban the finalizer too")
        self.assertIn('"qAddForeignFilePath"',
                      AST_GATE.read_text(encoding="utf-8"),
                      "AST gate must ban foreign-file paths too")
        self.assertIn("CatRunIO", AST_GATE.read_text(encoding="utf-8"))

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 13 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice13-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice13ThCppCheck.java"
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
                 "ghcjvm.compiler.driver.Slice13ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        self.assertEqual(_evals_of(run.stdout), _expected_evals(),
                         "Java EVAL photons mismatch the asserted oracle lines")
        self.assertEqual(_clanglines_of(run.stdout), CLANG13_EXPECTED,
                         "Java branch selection mismatch the asserted oracle lines")
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice13 vocabulary, radix, short-circuit, and deps agree on both sides",
            "eval photons match the asserted oracle lines",
            "branch selection matches the asserted oracle lines",
            "E2E div-zero, short-circuit, and dep alias agree with attribution",
            "Slice13ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


# Real TH + CPP fixtures executed by the pinned 9.14 oracle (native
# leg) and exported by the real frontend. The declaration-splice
# module quotes a ``[d| ... |]`` group and freshens binders with
# ``qNewName`` / ``newName`` while registering the sandboxed
# ``addDependentFile`` edge; the branch module selects every arm with
# radix, suffixed, bitwise, and short-circuited guards. No mocks, no
# stubs: the real pinned GHC expands the real ``HsSyn`` splices after
# its own CPP.
S13_LIB_HS = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S13Lib13 (thing13) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (addDependentFile, qNewName)\n"
    "$(do { ds <- [d| thing13 :: Int\n"
    "                 thing13 = 40 + 2 |]\n"
    "     ; return ds })\n"
    "$(do { n <- qNewName \"fresh13\"\n"
    "     ; m <- newName \"fresh13b\"\n"
    "     ; addDependentFile \"dep13.txt\"\n"
    "     ; return [ ValD (VarP n) (NormalB (LitE (IntegerL 7))) []\n"
    "              , ValD (VarP m) (NormalB (LitE (IntegerL 8))) [] ] })\n"
)

S13_BRANCH_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "module S13Branch13 (branch13, dead13, live13, mask13) where\n"
    "#if 0x10 == 16 && 010 == 8 && 0b101 == 5 && 1UL == 1 && 0xFFul == 255\n"
    "branch13 :: Int\n"
    "branch13 = 40\n"
    "#else\n"
    "branch13 :: Int\n"
    "branch13 = 0\n"
    "#endif\n"
    "#if 0 && (1/0)\n"
    "dead13 :: Int\n"
    "dead13 = 0\n"
    "#else\n"
    "dead13 :: Int\n"
    "dead13 = 1\n"
    "#endif\n"
    "#if 1 || (1/0)\n"
    "live13 :: Int\n"
    "live13 = 2\n"
    "#else\n"
    "live13 :: Int\n"
    "live13 = 0\n"
    "#endif\n"
    "#if ~0 == -1 && (1 << 3) == 8 && (8 >> 2) == 2 "
    "&& (0xF0 & 0x0F) == 0 && (0xF0 | 0x0F) == 0xFF "
    "&& (0xFF ^ 0x0F) == 0xF0\n"
    "mask13 :: Int\n"
    "mask13 = 3\n"
    "#else\n"
    "mask13 :: Int\n"
    "mask13 = 0\n"
    "#endif\n"
)

S13_MAIN_HS = (
    "module Main where\n"
    "import S13Lib13 (thing13)\n"
    "import S13Branch13 (branch13, dead13, live13, mask13)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print thing13\n"
    "  print branch13\n"
    "  print dead13\n"
    "  print live13\n"
    "  print mask13\n"
)

S13_ORACLE_EXPECTED = ["42", "40", "1", "2", "3"]

# The evaluated-div-zero fixture: the oracle rejects the build with
# its own ``division by zero`` diagnostic while the gate refuses it
# under ``CatCppError`` (unit REFUSE rows above); neither side
# compiles past it.
S13_DIVZERO_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "module S13DivZero13 where\n"
    "#if 1 && (1/0)\n"
    "divzero13 :: Int\n"
    "divzero13 = 1\n"
    "#else\n"
    "divzero13 :: Int\n"
    "divzero13 = 0\n"
    "#endif\n"
)


class NativeOracleThCpp13(unittest.TestCase):
    """Positive (+): real decl splices and CPP branch selection run natively.

    A declaration-splice module (``[d| ... |]`` group, ``qNewName`` /
    ``newName`` fresh binders, sandboxed ``addDependentFile`` edge)
    plus a CPP branch-selection module (radix, suffix, bitwise, and
    short-circuited guards over every arm) compile and run natively
    under the pinned GHC with byte-exact stdout. A second leg asserts
    the oracle itself rejects evaluated div-zero, matching the gate's
    ``CatCppError`` refusal. No mocks, no stubs.
    """

    def test_real_th_decl_and_cpp_branches_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice13-oracle-") as tmp:
            work = Path(tmp)
            (work / "S13Lib13.hs").write_text(S13_LIB_HS, encoding="utf-8")
            (work / "S13Branch13.hs").write_text(S13_BRANCH_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S13_MAIN_HS, encoding="utf-8")
            (work / "dep13.txt").write_text("dep13\n", encoding="utf-8")
            binary = work / "th-decl-oracle13"
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "native TH+CPP build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "native TH+CPP run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), S13_ORACLE_EXPECTED,
                         "native TH+CPP output mismatch")

    def test_oracle_rejects_evaluated_div_zero(self) -> None:
        """Negative (-): the pinned oracle itself fails the div-zero build."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice13-divzero-") as tmp:
            work = Path(tmp)
            (work / "S13DivZero13.hs").write_text(S13_DIVZERO_HS, encoding="utf-8")
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-fno-code",
                 "S13DivZero13.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
        self.assertNotEqual(build.returncode, 0,
                            "oracle must reject evaluated div-zero")
        combined = (build.stdout or "") + (build.stderr or "")
        self.assertIn("division by zero", combined,
                      "oracle must name the div-zero diagnostic:\n" + combined[-2000:])

    def test_clang_differential_branch_selection(self) -> None:
        """Differential parity with the ``clang -E`` branch oracle.

        Every arm selects byte-for-byte with the gate expansion on
        both sides (``e`` takes the ``#else`` arm everywhere): the
        same selected lines the ``CLANGLINE`` legs pin hook-against-hook.
        """
        clang = shutil.which("clang")
        if clang is None:
            self.skipTest("no clang on PATH: branch differential deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice13-clang-") as tmp:
            work = Path(tmp)
            src = work / "branch13.c"
            src.write_text(CLANG13_C, encoding="utf-8")
            run = subprocess.run(
                [clang, "-E", str(src)],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(run.returncode, 0,
                             "clang -E run failed:\n" + run.stderr[-4000:])
            rendered = [line for line in run.stdout.splitlines()
                        if line and not line.startswith("#")]
        self.assertEqual(rendered, CLANG13_EXPECTED,
                         "clang oracle output mismatch:\n" + "\n".join(rendered))


class FrontendExportThCpp13(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 13 fixtures to JSTG.

    Runs the built ``ghc-jvm-frontend`` (the pinned-GHC oracle export)
    over the same native-oracle fixtures and asserts every module
    yields a ``.jstg.json`` document. Skips loudly when the frontend
    binary is absent (``make frontend`` provides it).
    """

    def test_frontend_exports_th_decl_fixtures_to_jstg(self) -> None:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice13-export-") as tmp:
            work = Path(tmp)
            (work / "S13Lib13.hs").write_text(S13_LIB_HS, encoding="utf-8")
            (work / "S13Branch13.hs").write_text(S13_BRANCH_HS, encoding="utf-8")
            (work / "S13Main13.hs").write_text(
                S13_MAIN_HS.replace("module Main where", "module S13Main13 where"),
                encoding="utf-8")
            (work / "dep13.txt").write_text("dep13\n", encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XTemplateHaskell", "S13Main13.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S13Lib13", "S13Branch13", "S13Main13"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint13(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice13", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 12 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 13 findings can remain.
        # The native-hs AST gate is excluded: its pre-existing
        # catch-all branches predate Slice 13 and are covered by that
        # package's own gates; the strict typecheck below covers the
        # Slice 13 rows instead.
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))

    def test_ast_gate_compiles_strict(self) -> None:
        """The Slice 13 AST-gate rows stay warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST gate compile deferred")
        self.assertTrue(AST_GATE.is_file(), "AST gate module missing: " + str(AST_GATE))
        with tempfile.TemporaryDirectory(prefix="pureth-slice13-gate-") as tmp:
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-fno-code", "--make",
                    "PureThImpurityGate.hs", "-outputdir", tmp,
                ],
                cwd=str(ROOT / "native-hs/pure-th"),
                capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict AST gate typecheck failed:\n" + proc.stderr[-4000:])

    def test_ast_gate_keeps_decl_vocabulary_pure(self) -> None:
        """The AST gate never bans the pure declaration-splice names."""
        gate = AST_GATE.read_text(encoding="utf-8")
        for name in ("qNewName", "newName"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure " + name)
        self.assertIn('"qAddDependentFile"', gate,
                      "AST gate must retain the dep-file ban")


if __name__ == "__main__":
    unittest.main()
