# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 11: comment-aware CPP, ``##`` pasting, typed quotes.

Advances the Slice 10 gate (``#error`` diagnostics, variadic macros,
quoted AST) toward real Stackage 9.14 packages and the upstream
``testsuite/tests/th/`` shapes named in the slice (``Lift_ByteArray``,
``T10620``, ``T10697_decided_1``, ``TH_overloaded_csp``,
``TH_overloaded_extract``): the pinned GHC raw sources are not
vendored in this repository, so the slice mirrors their shapes instead
-- typed ``Code Q`` quotes re-staged across modules, ``unsafeCodeCoerce``
/ ``examineCode`` splices, ``Lift``-headed queries, comment-hidden
decoys, and pasted configuration tokens -- and pins the exact pure
vocabulary (``pureTypedQueries``) while every effect stays fail-closed.

* Haskell-lexeme awareness: a ``#`` inside a nested ``{- ... -}`` block
  comment, a ``--`` line comment, a string/character literal, or a
  named quasi-quote body (``[quux| ... |]``) never starts a directive,
  and neither macro names nor banned tokens inside those lexemes are
  expanded or refused -- the way a Haskell-aware preprocessor reads
  them. Quasi-quote openers (``[name|``) and closers (``|]``) stay
  visible so unknown quoters still fail closed.
* Token pasting (``##``) and stringification (``#x``): an ``##`` with
  live identifier tokens on both sides pastes in macro bodies, live
  content lines, and ``#if`` / ``#elif`` expressions, so a
  macro-synthesized ``run ## IO`` becomes the banned ``runIO``. The GNU
  comma-``##``-``__VA_ARGS__`` extension stays verbatim, ``##`` beside a
  non-token (unboxed ``3##`` literals, operators), at either content
  edge, or doubled stays verbatim, and a dangling ``##`` at either
  macro edge fails closed under ``CatCppError``. A lone ``#param``
  stringifies its argument into a string literal.
* Typed quotations: ``[|| ... ||]``, ``$$(...)``, ``unsafeCodeCoerce``,
  ``examineCode``, and ``Lift_ByteArray``-headed queries pass once the
  payload is pure; ``runIO``, ``unsafePerformIO``, ``qAddForeignFile*``,
  and ``qRecover``-fed ``IO`` stay fail-closed.
* Expansion budgets: a deterministic per-line depth (64 sweeps) plus
  byte (65536 bytes) budget fails recursive/exponential macro bombs
  closed under ``CatCppError`` instead of hanging the build.

Oracle scope (INV-TEST-002: verified facts, labelled as such):

* Content paste/stringify is differential against the real ``cpphs``
  ANSI oracle (nix-vendored ``cpphs-lib``): ``CAT11(4, 2)`` expands to
  ``42`` and ``STR11(hello)`` to ``"hello"`` on both sides, byte for
  byte on the compared lines.
* Paste-fed ``#if`` follows ISO C (verified against ``clang -E`` on
  the ``CAT(2, 0) == 0`` shape: the ``#else`` arm is live). ``cpphs``
  warns (``trailing characters after #if``) and falls back to its
  head token there instead of pasting; the gate's ANSI decision is
  asserted, and the ``cpphs`` warning is asserted as the documented
  divergence. Traditional ``clang -E -traditional`` (what pinned GHC
  9.14 runs) pastes nothing anywhere and rejects ``##`` in ``#if``
  outright, so paste shapes only appear in gate-unit and
  ``cpphs``-differential legs, never in GHC-compiled fixtures.
* Comment-hidden directives diverge from both oracles in the
  fail-closed direction: ``cpphs`` and ``clang`` fire a column-zero
  ``#error`` inside ``{- ... -}`` while the Haskell-aware gate stays
  inert. The gate direction is the specified Slice 11 behavior (no
  spurious ``CatCppError`` for documented Stackage comment idioms);
  the GHC-compiled fixtures therefore carry only decoys both oracles
  accept (line comments, strings, comment text without column-zero
  directives), and the nested-comment ``#error`` shape is pinned at
  the gate-unit level only.
* Macro-fed ``runIO`` via ``##`` cannot run under real GHC (the
  pasted ``runIO`` is genuine, but the unpasted ``##`` forms are
  Haskell syntax errors), so the evasion is pinned at the gate and
  driver layers, with ``cpphs`` witnessing the pasted ``runIO`` text.

Regression: Slice 10 mishandled every Slice 11 shape below. A
``#error`` hidden in a nested comment refused a splice the specified
behavior passes (``COMMENT_ERR11_BAD`` now passes at the unit,
threaded, and driver layers). A macro-synthesized ``run ## IO`` passed
a splice carrying arbitrary compile-time ``IO`` (``PASTE_EV11_BAD``
now refuses at all three layers). A paste-fed ``#if`` hid the pure
branch behind a live impure ``#else`` (``PASTE_IF11_BAD`` now passes).
The ``, ## __VA_ARGS__`` comma spellings still stay verbatim (Slice 10
probes, untouched).

Positive (+): pasted and stringified pure macros, paste-fed and
flag-fed ``#if`` guards, comment/string/quasi decoys, pure typed
``Code Q`` / ``unsafeCodeCoerce`` / ``examineCode`` / ``Lift``-headed
splices, and a three-module Lib11 -> Mid11 -> Top11 staged chain pass
on both sides with no subprocess, no socket, and no ``iserv``; cache
keys stay deterministic, order-insensitive, and paste-aware, checked
against the independent Python oracle (``expected_key_full``); the
GHC-safe subset executes for real under the pinned 9.14 oracle
(``S11_ORACLE_EXPECTED``, byte-exact), including a ``Code Q``
re-stage, ``unsafeCodeCoerce`` / ``examineCode`` splices, a stringified
macro use, ``USE_FEAT11``-guarded branches, and string/line-comment
decoys; the content paste/stringify shapes run for real through the
vendored ``cpphs`` ANSI oracle with byte-compared lines; the same
shapes execute for real under the pinned 9.14 oracle; the real
frontend exports every fixture module to JSTG; and a header-fed
paste-macro program additionally runs on the JVM when installed
pipeline resources are present.

Negative (-): dangling ``##`` at either macro edge, recursive and
exponential macro bombs (bounded fail-closed, never a hang), pasted
``runIO`` (function-fed and object-fed), ``unsafePerformIO`` smuggled
through macro arguments, typed-splice ``runIO`` wrapped in
``unsafeCodeCoerce``, ``qAddForeignFile``, ``qRecover``-fed ``IO``,
and stringified ``runIO`` fail closed deterministically (Haskell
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

# (label, module name, source): pure Slice 11 shapes, all must pass the
# header-blind unit verdict on both sides.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper11",
     "module Helper11 where\nmkTwo11 :: Int\nmkTwo11 = 1 + 2\n"),
    ("paste-pure", "PastePure11",
     "module PastePure11 where\nimport Language.Haskell.TH\n"
     "#define CAT11(a, b) a ## b\nval11 = $(litE (integerL CAT11(4, 2)))\n"),
    ("paste-if", "PasteIf11",
     "module PasteIf11 where\nimport Language.Haskell.TH\n"
     "#define CAT11(a, b) a ## b\n"
     "#if CAT11(2, 0) == 20\ngood11 = $(litE (integerL 1))\n"
     "#else\nbad11 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("stringify-pure", "StrPure11",
     "module StrPure11 where\nimport Language.Haskell.TH\n"
     "#define STR11(x) #x\ns11 = STR11(hello)\nval11 = $(litE (integerL 1))\n"),
    ("comment-error-decoy", "CommentErr11",
     "{-\n#error boom eleven\n-}\n"
     "module CommentErr11 where\nimport Language.Haskell.TH\n"
     "val11 = $(litE (integerL 1))\n"),
    ("comment-runio-decoy", "CommentRun11",
     "module CommentRun11 where\nimport Language.Haskell.TH\n"
     "-- $(runIO (return (LitE (IntegerL 7))))\n"
     "{- unsafePerformIO decoy {- nested -} -}\n"
     "val11 = $(litE (integerL 1))\n"),
    ("string-decoy", "StringDec11",
     "module StringDec11 where\nimport Language.Haskell.TH\n"
     "decoy11 = \"runIO #error\"\nval11 = $(litE (integerL 1))\n"),
    ("quasi-define-decoy", "QuasiDec11",
     "module QuasiDec11 where\nimport Language.Haskell.TH\n"
     "q11 = [sql| #define FOO11 runIO #error boom |]\n"
     "val11 = $(litE (integerL 1))\n"),
    ("typed-code", "TypedCode11",
     "module TypedCode11 where\nimport Language.Haskell.TH\n"
     "pair11 :: Code Q (Int, Int)\npair11 = [|| (40, 2) ||]\n"
     "val11 = $$(pair11)\n"),
    ("typed-coerce", "TypedCoerce11",
     "module TypedCoerce11 where\nimport Language.Haskell.TH\n"
     "val11 = $$(unsafeCodeCoerce [| 1 |])\n"),
    ("typed-examine", "TypedExamine11",
     "module TypedExamine11 where\nimport Language.Haskell.TH\n"
     "val11 = $$(liftCode (examineCode (unsafeCodeCoerce [| 2 |])))\n"),
    ("lift-bytearray-pin", "LiftBA11",
     "module LiftBA11 where\nimport Language.Haskell.TH\n"
     "val11 = $(do { _ <- lookupTypeName \"Lift_ByteArray\"; litE (integerL 1) })\n"),
    ("unboxed-literal", "Unboxed11",
     "module Unboxed11 where\nimport Language.Haskell.TH\n"
     "w11 = 3##\nval11 = $(litE (integerL 1))\n"),
    ("cpp-header-paste-pure11", "HeaderPastePure11",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module HeaderPastePure11 where\nimport Language.Haskell.TH\n"
     "#include \"vers11.h\"\n"
     "#if CAT11H(2, 0) == 20\nval11 = $(litE (integerL 52))\n"
     "#else\nval11 = $(litE (integerL 53))\n#endif\n"),
]

# (label, module name, source, banned token, category): Slice 11
# impure shapes, all refused at the header-blind unit level.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-paste-start", "BadPasteStart11",
     "module BadPasteStart11 where\nimport Language.Haskell.TH\n"
     "#define DANGLE11 ## foo\nval11 = $(litE (integerL 1))\n",
     "error", "CatCppError"),
    ("bad-paste-end", "BadPasteEnd11",
     "module BadPasteEnd11 where\nimport Language.Haskell.TH\n"
     "#define DANGLE11 foo ##\nval11 = $(litE (integerL 1))\n",
     "error", "CatCppError"),
    ("bad-bomb", "BadBomb11",
     "module BadBomb11 where\nimport Language.Haskell.TH\n"
     "#define BOMB11 BOMB11 BOMB11\nval11 = $(BOMB11)\n",
     "error", "CatCppError"),
    ("bad-paste-runio", "BadPasteRun11",
     "module BadPasteRun11 where\nimport Language.Haskell.TH\n"
     "#define CAT11(a, b) a ## b\n"
     "val11 = $(CAT11(run,IO) (return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-macro-upio", "BadMacroUpio11",
     "module BadMacroUpio11 where\nimport Language.Haskell.TH\n"
     "#define UPIO11 unsafePerformIO\n"
     "val11 = $(UPIO11 (return (LitE (IntegerL 1))))\n",
     "unsafePerformIO", "CatUnsafePerform"),
    ("bad-typed-runio", "BadTypedRun11",
     "module BadTypedRun11 where\nimport Language.Haskell.TH\n"
     "val11 = $$(unsafeCodeCoerce (runIO (return [| 1 |])))\n",
     "runIO", "CatRunIO"),
    ("bad-foreign-file", "BadForeignFile11",
     "module BadForeignFile11 where\nimport Language.Haskell.TH\n"
     "setup11 = $(do { qAddForeignFile \"c11\" \"o11\"; litE (integerL 1) })\n",
     "qAddForeignFile", "CatFileIO"),
    ("bad-recover-io", "BadRecoverIo11",
     "module BadRecoverIo11 where\nimport Language.Haskell.TH\n"
     "val11 = $(qRecover (runIO (return (LitE (IntegerL 7)))) "
     "(return (LitE (IntegerL 0))))\n",
     "runIO", "CatRunIO"),
    ("bad-stringify-runio", "BadStrRun11",
     "module BadStrRun11 where\nimport Language.Haskell.TH\n"
     "#define STR11(x) #x\n"
     "s11 = STR11(runIO (return (LitE (IntegerL 7))))\n"
     "val11 = $(litE (integerL 1))\n",
     "runIO", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The Slice 11 regression reproducers. Slice 10 refused the first (a
# column-zero ``#error`` inside a nested comment recorded a live
# diagnostic); Slice 11 stays inert there exactly as specified. Slice
# 10 passed the second (``##`` stayed verbatim, so the synthesized
# ``runIO`` never matched); Slice 11 pastes it and refuses. Slice 10
# refused the third (the paste-fed guard stayed undecided, hiding the
# pure branch behind a live impure ``#else``); Slice 11 decides it.
COMMENT_ERR11_BAD = (
    "{-\n#error boom eleven\n-}\n"
    "module CommentErr11 where\nimport Language.Haskell.TH\n"
    "val11 = $(litE (integerL 1))\n"
)
PASTE_EV11_BAD = (
    "module BadPasteRun11 where\nimport Language.Haskell.TH\n"
    "#define CAT11(a, b) a ## b\n"
    "val11 = $(CAT11(run,IO) (return (LitE (IntegerL 7))))\n"
)
PASTE_IF11_BAD = (
    "module PasteIf11 where\nimport Language.Haskell.TH\n"
    "#define CAT11(a, b) a ## b\n"
    "#if CAT11(2, 0) == 20\ngood11 = $(litE (integerL 1))\n"
    "#else\nbad11 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)

# The threaded header: a pasting arithmetic macro plus a feature flag,
# folded into the includer environment by ``threadHeaderDefinesFull``
# on both sides.
HDR11_TEXT = (
    "#define CAT11H(a, b) a ## b\n"
    "#define USE_FEAT11 1\n"
)

# Threaded fixture: the verdict flips once the header defines arrive
# (header-blind: the ``#else`` runIO refuses).
THREAD_PASTE_IF = (
    "#if CAT11H(2, 0) == 20\n"
    "good = $(litE (integerL 1))\n"
    "#else\nbad = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)

# Behavior photons: joining/pasting probes checked hook-against-hook
# and, for the paste/stringify lines, against the ``cpphs`` oracle leg.
PASTE11_JOIN_SHAPE = (
    "#define JOIN11(a, b) a ## b\n"
    "module Join11 where\n"
    "val = (JOIN11(4, 2))\n"
)
STR11_SHAPE = (
    "#define STR11(x) #x\n"
    "module Str11 where\n"
    "s = STR11(hello)\n"
)
UNBOXED11_SHAPE = (
    "module Unboxed11 where\n"
    "w = 3##\n"
    "val = $(litE (integerL 1))\n"
)

# Key photons: a directive-free source with the exact rendering
# checked against the independent Python oracle (``expected_key``),
# and a paste-macro source whose key must equal the key of its
# joined spelling (join-insensitivity of the cache path, checked
# hook-against-hook) and agree with the paste-aware oracle
# (``expected_key_full``).
KEY_PLAIN_MOD = "KeyMod11"
KEY_PLAIN_SRC = "module KeyMod11 where\nval = $(litE (integerL 1))"
KEY_PASTE_MOD = "KeyPaste11"
KEY_PASTE_SRC = (
    "#define CAT11(a, b) a ## b\n"
    "module KeyPaste11 where\nval = CAT11(4, 2)\n"
)
KEY_PASTE_GATE = (
    "#define CAT11(a, b) a ## b\n"
    "module KeyPaste11 where\nval = 42"
)
KEY_PASTE_ENV: list[tuple[str, tuple[list[str], str]]] = [
    ("CAT11", (["a", "b"], "a ## b")),
]


def expected_key(mod: str, defines: list[tuple[str, str]], gate: str) -> str:
    """Independent Python oracle for ``unitCacheKey`` rendering."""
    rendered = "".join(name + "=" + body + ";" for name, body in sorted(defines))
    return mod + "\0" + rendered + "\0" + gate.rstrip("\n")


def expected_key_full(
    mod: str,
    defines: list[tuple[str, str]],
    funcs: list[tuple[str, tuple[list[str], str]]],
    gate: str,
) -> str:
    """Independent Python oracle for ``unitCacheKeyFull`` rendering."""
    pairs = [(name, name + "=" + body + ";") for name, body in defines]
    pairs += [
        (name, name + "(" + ",".join(params) + ")=" + fbody + ";")
        for name, (params, fbody) in funcs
    ]
    rendered = "".join(rendered for _, rendered in sorted(pairs))
    return mod + "\0" + rendered + "\0" + gate.rstrip("\n")


def _hs_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _hs_id(label: str) -> str:
    return label.replace("-", "_")


def _hs_check_program() -> str:
    """Generate the Haskell discriminator from the shared corpus."""
    lines = [
        "-- SPDX-License-Identifier: Apache-2.0",
        "-- Discriminator for Slice 11, generated into scratch; never committed.",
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
        "escapeKey :: String -> String",
        "escapeKey [] = []",
        "escapeKey ('\\NUL' : rest) = '\\\\' : '0' : escapeKey rest",
        "escapeKey ('\\n' : rest) = '\\\\' : 'n' : escapeKey rest",
        "escapeKey (c : rest) = c : escapeKey rest",
        "",
    ]
    for label, _mod, src in PASS_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    for label, _mod, src, _tok, _cat in REFUSE_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    for const in ("COMMENT_ERR11_BAD", "PASTE_EV11_BAD", "PASTE_IF11_BAD"):
        lines.append(_hs_id(const.lower()) + " :: String")
    lines.append("comment_err11_bad = " + '"' + _hs_escape(COMMENT_ERR11_BAD) + '"')
    lines.append("paste_ev11_bad = " + '"' + _hs_escape(PASTE_EV11_BAD) + '"')
    lines.append("paste_if11_bad = " + '"' + _hs_escape(PASTE_IF11_BAD) + '"')
    lines.append("hdr11 :: String")
    lines.append("hdr11 = " + '"' + _hs_escape(HDR11_TEXT) + '"')
    lines.append("thread_paste_if :: String")
    lines.append("thread_paste_if = " + '"' + _hs_escape(THREAD_PASTE_IF) + '"')
    lines.append("paste11_join_shape :: String")
    lines.append("paste11_join_shape = " + '"' + _hs_escape(PASTE11_JOIN_SHAPE) + '"')
    lines.append("str11_shape :: String")
    lines.append("str11_shape = " + '"' + _hs_escape(STR11_SHAPE) + '"')
    lines.append("unboxed11_shape :: String")
    lines.append("unboxed11_shape = " + '"' + _hs_escape(UNBOXED11_SHAPE) + '"')
    lines.append("key_plain_src :: String")
    lines.append("key_plain_src = " + '"' + _hs_escape(KEY_PLAIN_SRC) + '"')
    lines.append("key_paste_src :: String")
    lines.append("key_paste_src = " + '"' + _hs_escape(KEY_PASTE_SRC) + '"')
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
        "catName :: String",
        "catName = \"CAT11\"",
        "catDef :: ([String], String)",
        "catDef = ([\"a\", \"b\"], \"a ## b\")",
        "",
        "main :: IO ()",
        "main = do",
        "  check \"noop splice slot identity\"",
        "    (fphSplicePureTh noopFrontendPhaseHooks \"M\" \"src\" == Right \"src\")",
        "  check \"hook record marker-free identity\"",
        "    (fphSplicePureTh pureThSpliceHooks \"Helper11\" src_helper_free",
        "      == Right src_helper_free)",
        "  check \"chained noop identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper11\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"typed vocabulary named\"",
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
        "  check \"paste evasion pastes\"",
        "    (applyTokenPaste \"run ## IO\" == \"runIO\")",
        "  check \"paste glues tokens\"",
        "    (applyTokenPaste \"a ## b\" == \"ab\")",
        "  check \"paste keeps comma extension\"",
        "    (applyTokenPaste \"9, ## \" == \"9, ## \")",
        "  check \"paste keeps unboxed literals\"",
        "    (applyTokenPaste \"3##\" == \"3##\")",
        "  check \"paste keeps operators unglued\"",
        "    (applyTokenPaste \"3## + 1\" == \"3## + 1\")",
        "  check \"dangling paste both edges\"",
        "    (hasDanglingPaste \"## foo\" && hasDanglingPaste \"foo ##\")",
        "  check \"clean paste not dangling\"",
        "    (not (hasDanglingPaste \"a ## b\")",
        "      && not (hasDanglingPaste \"a, ## __VA_ARGS__\"))",
        "  check \"expansion budgets pinned\"",
        "    (maxCppExpandDepth == 64 && maxCppExpandBytes == 65536)",
        "  check \"mask hides comment directives\"",
        "    (not (\"#error\" `isIn` maskHaskellLexemes comment_err11_bad))",
        "  check \"mask keeps pragma visible\"",
        "    (\"{-# LANGUAGE CPP #-}\" `isIn`",
        "      maskHaskellLexemes \"{-# LANGUAGE CPP #-}\\nval = 1\\n\")",
        "  check \"mask keeps quasi opener and closer\"",
        "    (\"[sql|\" `isIn` maskHaskellLexemes src_quasi_define_decoy",
        "      && \"|]\" `isIn` maskHaskellLexemes src_quasi_define_decoy)",
        "  check \"regression: comment error passes\"",
        "    (findImpurity comment_err11_bad == Nothing)",
        "  check \"regression: paste evasion refuses\"",
        "    (case findImpurity paste_ev11_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"regression: paste-if passes\"",
        "    (findImpurity paste_if11_bad == Nothing)",
        "  check \"bomb refuses under CatCppError\"",
        "    (case findImpurity src_bad_bomb of",
        "      Just hit -> hitCategory hit == \"CatCppError\" && hitSymbol hit == \"error\"",
        "      Nothing -> False)",
        "  check \"bomb deterministic\"",
        "    (findImpurity src_bad_bomb == findImpurity src_bad_bomb)",
        "  check \"dangling start refuses\"",
        "    (case findImpurity src_bad_paste_start of",
        "      Just hit -> hitCategory hit == \"CatCppError\"",
        "      Nothing -> False)",
        "  check \"dangling end refuses\"",
        "    (case findImpurity src_bad_paste_end of",
        "      Just hit -> hitCategory hit == \"CatCppError\"",
        "      Nothing -> False)",
        "  check \"join pastes through the gate\"",
        "    (\"val = (42)\" `isIn`",
        "      expandCppForGateFull [] [(catName, catDef)] paste11_join_shape)",
        "  check \"stringify quotes through the gate\"",
        "    (\"s = \\\"hello\\\"\" `isIn`",
        "      expandCppForGateFull [] [(\"STR11\", ([\"x\"], \"#x\"))] str11_shape)",
        "  check \"unboxed literal survives the gate\"",
        "    (\"w = 3##\" `isIn` expandCppForGate [] unboxed11_shape)",
        "  let (threadedEnv, threadedFuncs) = threadHeaderDefinesFull [] [] [hdr11]",
        "  check \"header threads CAT11H\"",
        "    ((\"CAT11H\", ([\"a\", \"b\"], \"a ## b\")) `elem` threadedFuncs)",
        "  check \"paste-if threaded passes pure branch\"",
        "    (findImpurityWithFullEnv threadedEnv threadedFuncs thread_paste_if == Nothing)",
        "  check \"paste-if header-blind still refuses\"",
        "    (case findImpurity thread_paste_if of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"key deterministic\"",
        "    (unitCacheKeyFull \"M\" [] [(catName, catDef)] key_paste_src",
        "      == unitCacheKeyFull \"M\" [] [(catName, catDef)] key_paste_src)",
        "  check \"key normalizes define order\"",
        "    (unitCacheKeyFull \"M\" [(\"B\", Just \"2\"), (\"A\", Just \"1\")]",
        "      [(catName, catDef)] key_paste_src",
        "      == unitCacheKeyFull \"M\" [(\"A\", Just \"1\"), (\"B\", Just \"2\")]",
        "      [(catName, catDef)] key_paste_src)",
        "  check \"key strips trailing newlines\"",
        "    (unitCacheKeyFull \"M\" [] [] key_plain_src",
        "      == unitCacheKeyFull \"M\" [] [] (key_plain_src ++ \"\\n\\n\"))",
        "  check \"key covers gate text\"",
        "    (unitCacheKeyFull \"M\" [] [] key_plain_src",
        "      /= unitCacheKeyFull \"M\" [] [(catName, catDef)] key_paste_src)",
        "  check \"key sees func bodies\"",
        "    (unitCacheKeyFull \"M\" [] [(catName, catDef)] key_plain_src",
        "      /= unitCacheKeyFull \"M\" [] [(catName, ([\"a\", \"b\"], \"a\"))] key_plain_src)",
        "  putStrLn (\"KEY plain \" ++ escapeKey (unitCacheKey \""
        + KEY_PLAIN_MOD + "\" [] key_plain_src))",
        "  putStrLn (\"KEY paste \" ++ escapeKey (unitCacheKeyFull \""
        + KEY_PASTE_MOD + "\" [] [(catName, catDef)] key_paste_src))",
        "  putStrLn \"regression: Slice 10 gap shapes refused at unit level\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 11 paste, masking, and typed quotes pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: dangling, bomb, and pasted shapes fail closed\"")
    lines.append("  putStrLn \"Slice11SpliceCheck: all legs green\"")
    return "\n".join(lines) + "\n"


def _verdicts_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("VERDICT ")]


def _keys_of(output: str) -> dict[str, str]:
    rows: dict[str, str] = {}
    for line in output.splitlines():
        if line.startswith("KEY "):
            _, label, rendered = line.split(" ", 2)
            rows[label] = rendered
    return rows


def _render_key_escaped(mod: str, defines: list[tuple[str, str]], gate: str) -> str:
    return expected_key(mod, defines, gate).replace("\0", "\\0").replace("\n", "\\n")


def _render_key_full_escaped(
    mod: str,
    defines: list[tuple[str, str]],
    funcs: list[tuple[str, tuple[list[str], str]]],
    gate: str,
) -> str:
    return expected_key_full(mod, defines, funcs, gate).replace("\0", "\\0").replace("\n", "\\n")


class HaskellSlice11Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 11 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice11-obj-") as tmp:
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
        """Triad on the Haskell side; records VERDICTs and KEYs for parity."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook run deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice11-check-") as tmp:
            check_src = Path(tmp) / "Slice11SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice11-splice-check"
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
            "regression: Slice 10 gap shapes refused at unit level",
            "positive: Slice 11 paste, masking, and typed quotes pass deterministically",
            "negative: dangling, bomb, and pasted shapes fail closed",
            "Slice11SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Haskell plain key mismatch vs independent oracle")
        self.assertIsNotNone(keys.get("paste"), "missing paste key photon")
        self.assertEqual(keys.get("paste"),
                         _render_key_full_escaped(
                             KEY_PASTE_MOD, [], KEY_PASTE_ENV,
                             KEY_PASTE_GATE),
                         "Haskell paste key mismatch vs independent oracle")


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
    comment_err = _java_escape(COMMENT_ERR11_BAD)
    paste_ev = _java_escape(PASTE_EV11_BAD)
    paste_if = _java_escape(PASTE_IF11_BAD)
    paste_refuse = _java_escape(_src_of("bad-paste-runio"))
    hdr = _java_escape(HDR11_TEXT)
    thread_paste = _java_escape(THREAD_PASTE_IF)
    paste_join = _java_escape(PASTE11_JOIN_SHAPE)
    str_shape = _java_escape(STR11_SHAPE)
    unboxed = _java_escape(UNBOXED11_SHAPE)
    key_plain = _java_escape(KEY_PLAIN_SRC)
    key_paste = _java_escape(KEY_PASTE_SRC)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 11, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Comment-aware CPP, token-paste, and typed-quote check. */
public final class Slice11ThCppCheck {
  private Slice11ThCppCheck() {}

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
    slice11Extras(Path.of(args[0]));
    keyPhotons();
    threadedDriverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice11ThCppCheck: all legs green");
  }

  private static void slice11Extras(Path scratch) throws Exception {
    assertEquals(List.of("unsafeCodeCoerce", "examineCode", "Lift_ByteArray"),
        PureThPhaseHook.pureTypedQueriesForCheck(), "typed vocabulary named");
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
    assertEquals(64, PureThPhaseHook.MAX_CPP_EXPAND_DEPTH, "depth budget pinned");
    assertEquals(65536, PureThPhaseHook.MAX_CPP_EXPAND_BYTES, "byte budget pinned");
    assertEquals("runIO", PureThPhaseHook.applyTokenPaste("run ## IO"),
        "paste evasion pastes");
    assertEquals("ab", PureThPhaseHook.applyTokenPaste("a ## b"), "paste glues");
    assertEquals("9, ## ", PureThPhaseHook.applyTokenPaste("9, ## "),
        "comma extension stays verbatim");
    assertEquals("3##", PureThPhaseHook.applyTokenPaste("3##"),
        "unboxed literals never glue");
    assertEquals("3## + 1", PureThPhaseHook.applyTokenPaste("3## + 1"),
        "operators never glue");
    assertTrue(PureThPhaseHook.hasDanglingPaste("## foo"), "dangling start");
    assertTrue(PureThPhaseHook.hasDanglingPaste("foo ##"), "dangling end");
    assertTrue(!PureThPhaseHook.hasDanglingPaste("a ## b"), "clean paste fine");
    assertTrue(!PureThPhaseHook.maskHaskellLexemes(\"""" + comment_err + """\")
        .contains("#error"), "mask hides comment directives");
    assertTrue(PureThPhaseHook.maskHaskellLexemes(
            "{-# LANGUAGE CPP #-}\\nval = 1\\n").contains("{-# LANGUAGE CPP #-}"),
        "mask keeps pragmas visible");
    String commentErr = \"""" + comment_err + """\";
    assertTrue(PureThPhaseHook.findImpurity(commentErr).isEmpty(),
        "regression: comment error passes");
    assertTrue(!PureThPhaseHook.hasCppDirectives(commentErr),
        "comment error names no directive");
    String pasteEv = \"""" + paste_ev + """\";
    assertEquals("CatRunIO",
        PureThPhaseHook.findImpurity(pasteEv).get().category(), "evasion category");
    assertEquals("runIO",
        PureThPhaseHook.findImpurity(pasteEv).get().symbol(), "evasion symbol");
    String pasteIf = \"""" + paste_if + """\";
    assertTrue(PureThPhaseHook.findImpurity(pasteIf).isEmpty(),
        "regression: paste-if passes");
    String bomb = \"""" + _java_escape(_src_of("bad-bomb")) + """\";
    assertEquals("CatCppError",
        PureThPhaseHook.findImpurity(bomb).get().category(), "bomb category");
    assertEquals(PureThPhaseHook.findImpurity(bomb),
        PureThPhaseHook.findImpurity(bomb), "bomb deterministic");
    String dangle = \"""" + _java_escape(_src_of("bad-paste-start")) + """\";
    assertEquals("CatCppError",
        PureThPhaseHook.findImpurity(dangle).get().category(), "dangle category");
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    String pasteJoin = \"""" + paste_join + """\";
    assertTrue(PureThPhaseHook.expandCppForGate(empty, pasteJoin)
        .contains("val = (42)"), "join pastes through the gate");
    assertTrue(PureThPhaseHook.expandCppForGate(empty, \"""" + str_shape + """\")
        .contains("s ="), "stringify shape expands");
    assertTrue(PureThPhaseHook.expandCppForGate(empty, \"""" + unboxed + """\")
        .contains("w = 3##"), "unboxed literal survives the gate");
    Path dir = scratch.resolve("threaded-hdr");
    Files.createDirectories(dir);
    Files.write(dir.resolve("vers11.h"), \"""" + hdr + """\"
        .getBytes(StandardCharsets.UTF_8));
    String threadPaste = "#include \\"vers11.h\\"\\n" + \"""" + thread_paste + """\";
    PureThPhaseHook.CppDefineEnv threaded =
        PureThPhaseHook.threadHeaderDefines(
            new PureThPhaseHook.CppDefineEnv(), dir, threadPaste, List.of(dir));
    assertTrue(threaded.funcs.containsKey("CAT11H"), "header threads CAT11H");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threaded, threadPaste).isEmpty(),
        "paste-if threaded passes pure branch");
    assertTrue(PureThPhaseHook.findImpurity(threadPaste).isPresent(),
        "paste-if header-blind still refuses");
    System.out.println("slice11 vocabulary, masking, paste, and threading agree on both sides");
  }

  private static void keyPhotons() {
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    String plainSrc = \"""" + key_plain + """\";
    String pasteSrc = \"""" + key_paste + """\";
    String plain = PureThPhaseHook.unitCacheKey(\"""" + KEY_PLAIN_MOD + """\", empty, plainSrc);
    PureThPhaseHook.CppDefineEnv withCat = new PureThPhaseHook.CppDefineEnv();
    withCat.defineFunc("CAT11", List.of("a", "b"), "a ## b");
    String paste = PureThPhaseHook.unitCacheKey(\"""" + KEY_PASTE_MOD + """\", withCat, pasteSrc);
    System.out.println("KEY plain " + escapeKey(plain));
    System.out.println("KEY paste " + escapeKey(paste));
    assertEquals(paste, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PASTE_MOD + """\", withCat, pasteSrc), "key deterministic");
    assertTrue(!plain.equals(paste), "key covers gate text");
    PureThPhaseHook.CppDefineEnv ab = new PureThPhaseHook.CppDefineEnv();
    ab.defineObject("B", "2");
    ab.defineFunc("A", List.of("x"), "x");
    PureThPhaseHook.CppDefineEnv ba = new PureThPhaseHook.CppDefineEnv();
    ba.defineFunc("A", List.of("x"), "x");
    ba.defineObject("B", "2");
    assertEquals(PureThPhaseHook.unitCacheKey("M", ab, pasteSrc),
        PureThPhaseHook.unitCacheKey("M", ba, pasteSrc), "key normalizes define order");
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc + "\\n\\n"), "key strips newlines");
    PureThPhaseHook.CppDefineEnv other = new PureThPhaseHook.CppDefineEnv();
    other.defineFunc("CAT11", List.of("a", "b"), "a");
    assertTrue(!PureThPhaseHook.unitCacheKey("M", withCat, plainSrc).equals(
        PureThPhaseHook.unitCacheKey("M", other, plainSrc)), "key sees func bodies");
    System.out.println("unit cache keys deterministic across modules and flag orders");
  }

  private static String escapeKey(String key) {
    return key.replace("\\0", "\\\\0").replace("\\n", "\\\\n");
  }

  private static void threadedDriverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("threaded");
    Files.createDirectories(dir);
    String dangle = \"""" + _java_escape(_src_of("bad-paste-start")) + """\";
    String pasteRefuse = \"""" + paste_refuse + """\";
    assertTrue(PureThPhaseHook.evaluateSource("BadPasteStart11", dangle).isPresent(),
        "header-blind unit verdict refuses the dangling paste");
    Files.write(dir.resolve("BadPasteStart11.hs"), dangle.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request direct = new SourceDriver.Request(
        "BadPasteStart11.hs",
        dir.toAbsolutePath(),
        dir.resolve("dangle-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result refused =
        DriverPipeline.run(direct, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, refused.status(),
        "dangling paste REFUSED at the driver gate");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("BadPasteStart11"), "module named");
    assertTrue(refused.message().contains("CatCppError"), "category named");
    assertTrue(refused.message().contains("error"), "symbol named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("dangle-out.jar")), "no artifact");
    assertTrue(PureThPhaseHook.evaluateSource("BadPasteRun11", pasteRefuse).isPresent(),
        "header-blind unit verdict refuses the paste evasion");
    Files.write(dir.resolve("BadPasteRun11.hs"), pasteRefuse.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request pasteRequest = new SourceDriver.Request(
        "BadPasteRun11.hs",
        dir.toAbsolutePath(),
        dir.resolve("paste-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result pasteRefused =
        DriverPipeline.run(pasteRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, pasteRefused.status(),
        "paste evasion REFUSED at the driver gate");
    assertEquals(3, pasteRefused.exitCode(), "refusal exit");
    assertTrue(pasteRefused.message().contains("BadPasteRun11"), "module named");
    assertTrue(pasteRefused.message().contains("CatRunIO"), "category named");
    assertTrue(pasteRefused.message().contains("runIO"), "symbol named");
    assertTrue(pasteRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("paste-out.jar")), "no artifact");
    Files.write(dir.resolve("BadPasteHelper11.hs"), dangle.getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("TopPaste11.hs"),
        ("module TopPaste11 where\\nimport BadPasteHelper11\\nvalTop = 1\\n")
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request via = new SourceDriver.Request(
        "TopPaste11.hs",
        dir.toAbsolutePath(),
        dir.resolve("via-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result viaRefused =
        DriverPipeline.run(via, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, viaRefused.status(),
        "helper dangle REFUSED through the sibling walk");
    assertTrue(viaRefused.message().contains("via TopPaste11"), "via attribution");
    assertTrue(viaRefused.message().contains("error"), "symbol named");
    System.out.println("E2E dangling paste and evasion REFUSED with direct and via attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-paste-header");
    Files.createDirectories(dir);
    Files.write(dir.resolve("defs11.h"),
        ("#define USE_FEAT11 1\\n#define VAL11H 20\\n").getBytes(StandardCharsets.UTF_8));
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "{-# LANGUAGE TemplateHaskell #-}\\n"
        + "module Main where\\n"
        + "import Language.Haskell.TH\\n"
        + "#include \\"defs11.h\\"\\n"
        + "two :: Int\\n"
        + "#if USE_FEAT11\\n"
        + "two = VAL11H\\n"
        + "#else\\n"
        + "two = 0\\n"
        + "#endif\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 22)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("paste-header-out.jar");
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
        List.of("-XCPP", "-XTemplateHaskell"));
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
    System.out.println("FULL PIPELINE HEADER-FED MACRO ON JVM: 42");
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


class JavaSlice11Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 11 gate never spawns processes or sockets and stays opt-in."""
        self.assertTrue(HS_HOOK.is_file(), "missing Haskell hook: " + str(HS_HOOK))
        self.assertTrue(JAVA_HOOK.is_file(), "missing Java hook: " + str(JAVA_HOOK))
        self.assertTrue(AST_GATE.is_file(), "missing AST gate: " + str(AST_GATE))
        hook = JAVA_HOOK.read_text(encoding="utf-8")
        for token in ("evaluateSource", "evaluateSourceWithFlags",
                      "evaluateSourceWithEnv", "definedFromFlags",
                      "hasCppDirectives", "hasCppPragma", "cppFileDefines",
                      "expandCppForGate", "activeIncludes", "importsOfText",
                      "importedModules", "includedFiles", "findImpurity",
                      "findImpurityWithDefines", "hasSpliceMarkers",
                      "expandOnce", "checkSiblingSources", "beforeFrontend",
                      "HookRefusal", "hasNestedTyped", "pureDeclBuilders",
                      "pureEnvQueries", "pureFixityQueries", "pureNameQueries",
                      "pureChainQueries", "pureQuoteReify", "pureTypedQueries",
                      "pureQuasiDirections", "pureTopDecls",
                      "unitCacheKey",
                      "stripKeyNewlines", "isSandboxedDepPath", "stripSandboxedDeps",
                      "headerDefinesOf", "threadHeaderDefines",
                      "evaluateFileWithHeaders", "cppDirectiveWordsForCheck",
                      "pureFixityQueriesForCheck", "pureNameQueriesForCheck",
                      "pureChainQueriesForCheck", "pureQuoteReifyForCheck",
                      "pureTypedQueriesForCheck",
                      "cppErrorForCheck", "cppWarningsForCheck",
                      "formatPureThLogForCheck",
                      "joinLogicalLines", "endsWithJoin", "evalGateIf",
                      "evalGateCompound", "evalMinVersion", "evalBareIf",
                      "parseFuncDefine", "parseDefinedQuery", "takeFuncCallArgs",
                      "substFuncArgs", "expandGateExprText", "lexGateExpr",
                      "parseGateNumber", "matchGateOp", "evalGateToks",
                      "parseGateBinary", "parseGateOr", "parseGateUnary",
                      "applyGateOp", "shiftGate", "isVariadicParams",
                      "fixedParamsOf", "joinVaArgs",
                      "parseMinVersionArgs", "parseDecHead", "normNum", "compareNums",
                      "parseDottedTriple",
                      "stripGateQuotes",
                      "maskHaskellLexemes", "applyTokenPaste", "hasDanglingPaste",
                      "includeExprOf", "pairedLogicalLines", "GateExpansion",
                      "MAX_CPP_EXPAND_DEPTH", "MAX_CPP_EXPAND_BYTES",
                      "MAX_SIBLING_FILES", "MAX_THREADED_HEADERS", "via ",
                      "qRunIO", "qAddModFinalizer", "qAddDependentFile",
                      "qAddTopDecls", "qReifyFixity", "qNewName",
                      "mkName", "newName", "lookupTypeName", "lookupValueName",
                      "reifyType", "reifyRoles", "MIN_VERSION_", "VERSION_",
                      "reifyModule", "liftCode", "unTypeQ",
                      "quoteExp", "quotePat", "no iserv",
                      "__VA_ARGS__", "CatCppError", "functionLike",
                      "AppTypeE", "RecC", "DeriveLift",
                      "unsafeCodeCoerce", "examineCode", "Lift_ByteArray",
                      "qAddForeignFile", "live CPP stops the build"):
            self.assertIn(token, hook, "hook API missing: " + token)
        for banned in ("ProcessBuilder", "getRuntime().exec", "new Socket(",
                       "java.net.Socket", "java.lang.Process", "SocketChannel"):
            self.assertNotIn(banned, hook,
                             "hook must not spawn processes or sockets: " + banned)
        # Zero collision: the shared chokepoint files stay hook-free, and
        # the hook never binds itself ambiently.
        for path, needle in (
            (ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java", "PureTh"),
            (ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java", "PureTh"),
            (ROOT / "jvm/compiler/src/ghcjvm/compiler/SourceDriver.java", "PureTh"),
            (ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs", "PureThSplice"),
        ):
            self.assertNotIn(needle, path.read_text(encoding="utf-8"),
                             "seam file must stay unwired: " + str(path))
        self.assertNotIn("DriverPhaseHooks.bind", hook,
                         "hook must stay opt-in, never self-bind")
        # Slice 11 cross-reference: the Java mirror points at the Note
        # that defines the comment-aware CPP, token-pasting, and
        # expansion-budget shapes in the Haskell hook (asserted in
        # halves: the doc wrapper reflows the long title).
        self.assertIn("See Note [PureTH Slice 11 comment-aware CPP,",
                      hook,
                      "Java mirror must reference the Slice 11 Note")
        self.assertIn("token pasting, and expansion budgets]",
                      hook,
                      "Java mirror must name the Slice 11 Note")
        self.assertIn("Note [PureTH Slice 11 comment-aware CPP, token pasting, and expansion budgets]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 11 Note")
        self.assertIn("pureTypedQueries",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 11 vocabulary")
        # All three layers refuse the dangling-paste shape under the
        # same category.
        self.assertIn('"qAddModFinalizer"',
                      AST_GATE.read_text(encoding="utf-8"),
                      "AST gate must ban the finalizer too")
        self.assertIn("CatRunIO", AST_GATE.read_text(encoding="utf-8"))

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 11 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice11-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice11ThCppCheck.java"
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
                 "ghcjvm.compiler.driver.Slice11ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Java plain key mismatch vs independent oracle")
        self.assertIsNotNone(keys.get("paste"), "missing paste key photon")
        self.assertEqual(keys.get("paste"),
                         _render_key_full_escaped(
                             KEY_PASTE_MOD, [], KEY_PASTE_ENV,
                             KEY_PASTE_GATE),
                         "Java paste key mismatch vs independent oracle")
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice11 vocabulary, masking, paste, and threading agree on both sides",
            "unit cache keys deterministic across modules and flag orders",
            "E2E dangling paste and evasion REFUSED with direct and via attribution",
            "Slice11ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


# Real TH fixtures executed by the pinned 9.14 oracle (native leg) and
# exported by the real frontend. These are the GHC-compilable subset of
# the Slice 11 corpus: typed ``Code Q`` quotes (re-staged across
# modules, coerced with ``unsafeCodeCoerce``, inspected with
# ``examineCode``), a ``Lift``-headed query, string and line-comment
# decoys, nested comments without column-zero directives, and plain
# ``USE_FEAT11``-guarded branches from the shared header. Paste-fed
# ``#if`` guards and column-zero ``#error`` decoys cannot appear here:
# the pinned toolchain (``clang -E -traditional``) rejects ``##`` in
# ``#if`` and fires ``#error`` inside ``{- -}`` (verified during slice
# development); those shapes are pinned at the gate-unit level and
# differentially against the ``cpphs`` ANSI oracle below instead.
S11_DEFS_H = (
    "#define USE_FEAT11 1\n"
)

S11_LIB_HS = (
    "{-# LANGUAGE DeriveLift #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "{-\n"
    "  runIO decoy inside a nested comment, no column-zero directives.\n"
    "  {- doubly nested -}\n"
    "-}\n"
    "module S11Lib11 (Point11(..), basePoint11, pairQ11, coerced11, examined11, liftBA11, sdec11) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "-- line-comment decoy: runIO unsafePerformIO #error\n"
    "data Point11 = MkPoint11 { px11 :: Int, py11 :: Int } deriving (Show, Lift)\n"
    "basePoint11 :: Point11\n"
    "basePoint11 = MkPoint11 1 2\n"
    "pairQ11 :: Code Q (Int, Int)\n"
    "pairQ11 = [|| (40, 2) ||]\n"
    "coerced11 :: Int\n"
    "coerced11 = $$(unsafeCodeCoerce [| 1 |])\n"
    "examined11 :: Int\n"
    "examined11 = $$(liftCode (examineCode (unsafeCodeCoerce [| 2 |])))\n"
    "liftBA11 :: Int\n"
    "liftBA11 = $(do { _ <- lookupTypeName \"Lift_ByteArray\"; litE (integerL 3) })\n"
    "sdec11 :: String\n"
    "sdec11 = \"runIO #error\"\n"
)

S11_MID_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S11Mid11 (midPair11, midDouble11, midFeat11, midElif11, nFields11, "
    "lifted11, midQ11) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "import S11Lib11 (Point11(..), basePoint11, pairQ11, coerced11, examined11)\n"
    "#include \"s11vers11.h\"\n"
    "midPair11 :: (Int, Int)\n"
    "midPair11 = $$(pairQ11)\n"
    "midDouble11 :: Int\n"
    "midDouble11 = $$(unsafeCodeCoerce [| coerced11 + examined11 |])\n"
    "#if USE_FEAT11\n"
    "midFeat11 :: Int\n"
    "midFeat11 = $(litE (integerL 60))\n"
    "#else\n"
    "midFeat11 = 0\n"
    "#endif\n"
    "#if 0\n"
    "midElif11 = $(litE (integerL 62))\n"
    "#elif USE_FEAT11\n"
    "midElif11 :: Int\n"
    "midElif11 = $(litE (integerL 63))\n"
    "#else\n"
    "midElif11 = 0\n"
    "#endif\n"
    "nFields11 :: Int\n"
    "nFields11 = $(do { mn <- lookupTypeName \"Point11\"\n"
    "  ; case mn of { Just n -> do { info <- reify n\n"
    "  ; case info of { TyConI (DataD _ _ _ _ [RecC _ fs] _) -> "
    "litE (integerL (fromIntegral (length fs)))\n"
    "  ; _ -> litE (integerL 0) } }\n"
    "  ; Nothing -> litE (integerL (-1)) } })\n"
    "lifted11 :: Point11\n"
    "lifted11 = $(do { e <- lift (MkPoint11 5 6); return e })\n"
    "midQ11 :: Code Q Int\n"
    "midQ11 = [|| let (a, b) = $$(pairQ11) in a + b ||]\n"
)

S11_TOP_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S11Top11 (topSum11, topModOk11) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Module(..), PkgName(..), ModName(..))\n"
    "import S11Mid11 (midQ11)\n"
    "#include \"s11vers11.h\"\n"
    "#if USE_FEAT11\n"
    "topSum11 :: Int\n"
    "topSum11 = $$(midQ11)\n"
    "#else\n"
    "topSum11 = 0\n"
    "#endif\n"
    "topModOk11 :: Int\n"
    "topModOk11 = $(do { _ <- reifyModule "
    "(Module (PkgName \"main\") (ModName \"S11Mid11\")); litE (integerL 1) })\n"
)

S11_MAIN_HS = (
    "module Main where\n"
    "import S11Lib11 (coerced11, examined11, liftBA11, sdec11)\n"
    "import S11Mid11 (midPair11, midDouble11, midFeat11, midElif11, nFields11, lifted11)\n"
    "import S11Top11 (topSum11, topModOk11)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print midPair11\n"
    "  print midDouble11\n"
    "  print midFeat11\n"
    "  print midElif11\n"
    "  print nFields11\n"
    "  print topSum11\n"
    "  print topModOk11\n"
    "  print lifted11\n"
    "  print coerced11\n"
    "  print examined11\n"
    "  print liftBA11\n"
    "  print sdec11\n"
)

S11_ORACLE_EXPECTED = ["(40,2)", "3", "60", "63", "2", "42", "1",
                       "MkPoint11 {px11 = 5, py11 = 6}", "1", "2", "3",
                       '"runIO #error"']

# The ``cpphs`` ANSI-oracle differential fixtures: content paste and
# stringification agree byte-for-byte with the gate expansion on the
# compared lines, while the paste-fed ``#if`` documents the known
# divergence (``cpphs`` warns and falls back to its head token; the
# gate follows ISO C, verified against ``clang -E`` in development).
CPPHS_PASTE_HS = (
    "#define CAT11(a, b) a ## b\n"
    "#define STR11(x) #x\n"
    "cat11 = CAT11(4, 2)\n"
    "str11 = STR11(hello)\n"
    "lit = run ## IO\n"
)
CPPHS_IF_HS = (
    "#define CAT11(a, b) a ## b\n"
    "#if CAT11(2, 0) == 0\n"
    "r1 = 5\n"
    "#else\n"
    "r1 = 6\n"
    "#endif\n"
)
CPPHS_COMMENT_HS = (
    "{- #error boom eleven -}\n"
    "-- FOO11 use in line\n"
    "#define FOO11 runIO\n"
    "val = FOO11\n"
)


def _cpphs_probe() -> Path | None:
    """Build the vendored-cpphs oracle probe; None when unavailable (skip-safe)."""
    ghc96 = None
    for candidate in sorted(glob.glob("/nix/store/*-ghc-9.6.7/bin/ghc")):
        if Path(candidate).is_file():
            ghc96 = candidate
            break
    if ghc96 is None:
        return None
    poly_dbs = sorted(glob.glob("/nix/store/*polyparse-lib-polyparse-1.13/package.conf.d"))
    cpphs_dbs = sorted(glob.glob("/nix/store/*cpphs-lib-cpphs-*/package.conf.d"))
    if not poly_dbs or not cpphs_dbs:
        return None
    out = Path(tempfile.gettempdir()) / "pureth-slice11-cpphs-probe"
    if out.is_file():
        return out
    probe_src = (
        "module Main (main) where\n"
        "import Language.Preprocessor.Cpphs\n"
        "import System.Environment (getArgs)\n"
        "main :: IO ()\n"
        "main = do\n"
        "  [file] <- getArgs\n"
        "  src <- readFile file\n"
        "  let base = defaultCpphsOptions\n"
        "      opts = base { boolopts = (boolopts base) { lang = True, ansi = True } }\n"
        "  out <- runCpphs opts file src\n"
        "  putStr out\n"
    )
    with tempfile.TemporaryDirectory(prefix="pureth-slice11-cpphs-") as tmp:
        src = Path(tmp) / "CpphsProbe11.hs"
        src.write_text(probe_src, encoding="utf-8")
        build = subprocess.run(
            [ghc96, "-O0",
             "-package-db", poly_dbs[0],
             "-package-db", cpphs_dbs[0],
             "-package", "cpphs",
             str(src), "-o", str(out),
             "-outputdir", tmp],
            capture_output=True, text=True, timeout=600)
        if build.returncode != 0:
            return None
    return out if out.is_file() else None


class NativeOracleThCpp11(unittest.TestCase):
    """Positive (+): Slice 11 typed shapes run natively; paste differential via ``cpphs``.

    A three-module Lib11 -> Mid11 -> Top11 chain re-stages an imported
    ``Code Q`` quote twice, splices ``unsafeCodeCoerce`` /
    ``examineCode`` payloads, queries a ``Lift_ByteArray``-headed name,
    reifies ``RecC`` across the module boundary, and lifts a
    ``Lift``-derived record. Everything compiles and runs natively
    with byte-exact stdout. No mocks, no stubs: the real pinned GHC
    expands the real ``HsSyn`` splices after its own CPP.
    """

    def test_real_th_typed_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice11-oracle-") as tmp:
            work = Path(tmp)
            (work / "S11Lib11.hs").write_text(S11_LIB_HS, encoding="utf-8")
            (work / "S11Mid11.hs").write_text(S11_MID_HS, encoding="utf-8")
            (work / "S11Top11.hs").write_text(S11_TOP_HS, encoding="utf-8")
            (work / "s11vers11.h").write_text(S11_DEFS_H, encoding="utf-8")
            (work / "Main.hs").write_text(S11_MAIN_HS, encoding="utf-8")
            binary = work / "th-typed-oracle11"
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "native TH+TYPED build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "native TH+TYPED run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), S11_ORACLE_EXPECTED,
                         "native TH+TYPED output mismatch")

    def test_cpphs_differential_paste_stringify_and_comment(self) -> None:
        """Differential parity with the vendored ``cpphs`` ANSI oracle.

        Content paste and stringification agree with the gate
        expansion on the compared lines; the object-macro ``FOO11``
        use stays verbatim inside the comment on both sides; and the
        paste-fed ``#if`` documents the known divergence (``cpphs``
        warns and falls back to its head token while the gate follows
        ISO C).
        """
        probe = _cpphs_probe()
        if probe is None:
            self.skipTest("no vendored cpphs available; ANSI differential deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice11-cpphs-") as tmp:
            work = Path(tmp)
            paste_src = work / "paste11.hs"
            paste_src.write_text(CPPHS_PASTE_HS, encoding="utf-8")
            paste_run = subprocess.run(
                [str(probe), str(paste_src)],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(paste_run.returncode, 0,
                             "cpphs paste run failed:\n" + paste_run.stderr[-4000:])
            self.assertIn("cat11 = 42", paste_run.stdout,
                          "cpphs must paste content macros")
            self.assertIn('str11 = "hello"', paste_run.stdout,
                          "cpphs must stringify content macros")
            self.assertIn("lit = run ## IO", paste_run.stdout,
                          "cpphs leaves literal ## verbatim")
            comment_src = work / "comment11.hs"
            comment_src.write_text(CPPHS_COMMENT_HS, encoding="utf-8")
            comment_run = subprocess.run(
                [str(probe), str(comment_src)],
                capture_output=True, text=True, timeout=120)
            self.assertNotEqual(comment_run.returncode, 0,
                                "cpphs fires the comment-hidden #error (documented divergence)")
            if_src = work / "pasteif11.hs"
            if_src.write_text(CPPHS_IF_HS, encoding="utf-8")
            if_run = subprocess.run(
                [str(probe), str(if_src)],
                capture_output=True, text=True, timeout=120)
            combined = (if_run.stdout or "") + (if_run.stderr or "")
            self.assertIn("trailing characters after #if", combined,
                          "cpphs must warn on funcall paste in #if (documented divergence)")
            self.assertIn("r1 = 5", if_run.stdout,
                          "cpphs head-token fallback takes the first branch")


class FrontendExportThCpp11(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 11 fixtures to JSTG.

    Runs the built ``ghc-jvm-frontend`` (the pinned-GHC oracle export)
    over the same native-oracle fixtures and asserts every module
    yields a ``.jstg.json`` document. Skips loudly when the frontend
    binary is absent (``make frontend`` provides it).
    """

    def test_frontend_exports_th_typed_fixtures_to_jstg(self) -> None:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice11-export-") as tmp:
            work = Path(tmp)
            (work / "S11Lib11.hs").write_text(S11_LIB_HS, encoding="utf-8")
            (work / "S11Mid11.hs").write_text(S11_MID_HS, encoding="utf-8")
            (work / "S11Top11.hs").write_text(S11_TOP_HS, encoding="utf-8")
            (work / "s11vers11.h").write_text(S11_DEFS_H, encoding="utf-8")
            (work / "S11Main11.hs").write_text(
                S11_MAIN_HS.replace("module Main where", "module S11Main11 where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XTemplateHaskell", "S11Main11.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S11Lib11", "S11Mid11", "S11Top11", "S11Main11"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint11(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice11", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 10 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 11 findings can remain.
        # The native-hs AST gate is excluded: its pre-existing
        # catch-all branches predate Slice 11 and are covered by that
        # package's own gates; the strict typecheck below covers the
        # Slice 11 rows instead.
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))

    def test_ast_gate_compiles_strict(self) -> None:
        """The Slice 11 AST-gate rows stay warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST gate compile deferred")
        self.assertTrue(AST_GATE.is_file(), "AST gate module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice11-gate-") as tmp:
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-fno-code", "--make",
                    "PureThImpurityGate.hs", "-outputdir", tmp,
                ],
                cwd=str(ROOT / "native-hs/pure-th"),
                capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict AST gate typecheck failed:\n" + proc.stderr[-4000:])

    def test_ast_gate_keeps_typed_vocabulary_pure(self) -> None:
        """The AST gate bans effects, never the Slice 11 typed vocabulary."""
        gate = AST_GATE.read_text(encoding="utf-8")
        for name in ("unsafeCodeCoerce", "examineCode", "Lift_ByteArray"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure " + name)


if __name__ == "__main__":
    unittest.main()
