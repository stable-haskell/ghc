# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 9: function-like CPP, elif chains, staged reification.

Advances the Slice 8 gate (name hygiene, continuations, versioned CPP)
toward real Stackage 9.14 packages in the three directions those
packages actually use:

* Function-like macros: ``#define F(x, y)`` calls expand with verbatim
  argument substitution in live content lines and inside ``#if`` /
  ``#elif`` expressions, to a bounded fixpoint, with literals
  shielded and identifier boundaries honoured. A malformed call
  (unterminated, arity mismatch) stays verbatim, so a bad call can
  only refuse, never pass. ``MIN_VERSION_*`` predicates never expand
  inside ``#if`` / ``#elif``: the Slice 8 version decision owns them.
* Compound conditionals: ``#if`` / ``#elif`` decide ``!``, ``&&``,
  ``||``, comparisons, and arithmetic over fully known macros with C
  precedence; an unknown name, a malformed ``defined``, an
  unexpandable call, a division by zero, or a parse failure stays
  undecided, keeping the Slice 8 reading (the ``#if`` group inactive,
  ``#else`` and undecided ``#elif`` live).
* Staged reification: ``Quote`` / ``Code`` / ``liftCode`` / ``unTypeQ``
  / ``reifyModule`` / ``TExp`` name the multi-stage vocabulary
  upstream splices chain with (``Code Q`` quotes exported from one
  local module and spliced with ``$$(...)`` in the next, resolved
  through ``lookupTypeName`` / ``reifyModule``); ``pureChainQueries``
  names the exact set (older vocabulary lists are untouched). Only a
  banned token refuses. The transitive driver sibling walk is
  unchanged: every local module in the chain is classified under its
  own header-threaded environment.

Regression: Slice 8 mishandled every Slice 9 shape below, in both
directions. Argument-dropping macros (``K9``), true compound guards
(``A9 && B9``, ``0 || B9``, ``!defined(SKIP9)``, ``(2 + 3) * 2``,
hex and shift arithmetic, ``#elif`` chains, and ``#if``-embedded
calls such as ``DOUBLE9(20) == 40``) hid pure branches behind the
unknown-as-0 reading, so Slice 8 refused splices the oracle compiles
(the exact reproducers ``K9_DROP_BAD``, ``AND9_BAD``,
``ELIF9_BAD``, ``PAREN9_BAD``, and ``FUNIF9_BAD`` now pass at the
unit, threaded, and driver levels). Conversely ``!defined``-,
``&&``-, and ``||``-guarded ``runIO`` stayed inactive under Slice 8,
so a gate pass hid the impure branch the oracle compiles (the exact
reproducers ``NOT9_ACTIVE_BAD`` and ``OR9_ACTIVE_BAD`` now refuse at
all three layers while the oracle still compiles and runs them).

Positive (+): staged ``Code`` / ``Quote`` / ``liftCode`` /
``unTypeQ`` / ``reifyModule`` splices, pure multi-argument and nested
function-like calls, argument-dropping macros, ``&&`` / ``||`` /
``!`` / comparison / arithmetic guards, multi-branch ``#elif``
chains, ``#ifndef`` guards, and header-fed function calls pass on
both sides with no subprocess, no socket, and no ``iserv``; cache
keys stay deterministic, join-insensitive, order-insensitive, and
function-aware, checked against the independent Python oracle
(``expected_key_full``); the same shapes execute for real under the
pinned 9.14 oracle (``S9_ORACLE_EXPECTED``, byte-exact), including a
three-module Lib9 -> Mid9 -> Top9 staged chain that re-stages an
imported ``Code Q`` quote, reifies across the module boundary, and
picks ``#elif`` / ``&&`` / ``!defined`` branches fed by a shared
header; the real frontend exports every fixture module to JSTG; and
a header-fed function-macro program additionally runs on the JVM
when installed pipeline resources are present.

Negative (-): ``!defined``-active, ``&&``-active, and
``||``-active ``runIO``, ``#elif``-selected ``runIO``,
argument-fed ``runIO`` (``APPLY9(runIO, ...)``), impure macro
bodies (``EVIL9``), environment probes smuggled through macro
arguments (``ID9(getEnv ...)``), and the carry-over finalizer /
empty-splice / unknown-quasiquoter shapes fail closed
deterministically (Haskell ``Left PhaseHookRefusal``; Java
``HookRefusal``; end-to-end pipeline ``REFUSED`` with exit 3 and no
published artifact), every refusal attributed with ``(no iserv)``.
The ``!defined``- and ``&&``-active ``runIO`` shapes compile and run
natively (exit 0, print ``7`` twice), proving the gate refusal is
conservatism, not oracle breakage.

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

# (label, module name, source): pure Slice 9 shapes, all must pass the
# header-blind unit verdict on both sides. The header-fed and
# compound-guard rows pass here because every branch that stays live
# is pure; the threaded legs below pin that the threaded verdict
# agrees with the oracle once the header defines arrive.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper9",
     "module Helper9 where\nmkTwo9 :: Int\nmkTwo9 = 1 + 2\n"),
    ("chain-quote", "ChainQuote9",
     "module ChainQuote9 where\nimport Language.Haskell.TH\n"
     "pair9 = $$( [|| (40 + 2, 1) ||] )\n"
     "val9 = $(unTypeQ [|| 7 ||])\n"),
    ("chain-reify-module", "ChainReify9",
     "module ChainReify9 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Module(..), PkgName(..), ModName(..))\n"
     "modOk9 = $(do { _ <- reifyModule\n"
     "  (Module (PkgName \"main\") (ModName \"ChainReify9\"))\n"
     "  ; litE (integerL 1) })\n"
     "found9 = $(do { mn <- lookupTypeName \"Box9\"\n"
     "  ; case mn of { Just _ -> litE (integerL 1)\n"
     "  ; Nothing -> litE (integerL 0) } })\n"
     "code9 :: Code Q Int\ncode9 = [|| 9 ||]\n"),
    ("chain-liftcode", "ChainLift9",
     "module ChainLift9 where\nimport Language.Haskell.TH\n"
     "seven9 :: Int\nseven9 = $(unTypeQ (liftCode (pure 7)))\n"
     "tee9 :: TExp Int\ntee9 = [|| 9 ||]\n"
     "val9 = $$(tee9)\n"),
    ("cpp-fun-pure", "FunPure9",
     "module FunPure9 where\nimport Language.Haskell.TH\n"
     "#define ID9(x) x\nval9 = $(ID9(litE (integerL 9)))\n"),
    ("cpp-fun-multiarg", "FunMulti9",
     "module FunMulti9 where\nimport Language.Haskell.TH\n"
     "#define ADD9(a, b) ((a) + (b))\nval9 = $$( [|| ADD9(40, 2) ||] )\n"),
    ("cpp-fun-drop", "FunDrop9",
     "module FunDrop9 where\nimport Language.Haskell.TH\n"
     "#define K9(x) 42\nval9 = $(K9(runIO (return (LitE (IntegerL 7)))))\n"),
    ("cpp-fun-nested", "FunNested9",
     "module FunNested9 where\nimport Language.Haskell.TH\n"
     "#define DOUBLE9(x) ((x) + (x))\n#define ID9(x) x\n"
     "val9 = $(litE (integerL DOUBLE9(ID9(21))))\n"),
    ("cpp-and-pure", "AndPure9",
     "module AndPure9 where\nimport Language.Haskell.TH\n"
     "#define A9 1\n#define B9 1\n"
     "#if A9 && B9\ngood9 = $(litE (integerL 1))\n"
     "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-or-pure", "OrPure9",
     "module OrPure9 where\nimport Language.Haskell.TH\n"
     "#define B9 1\n"
     "#if 0 || B9\ngood9 = $(litE (integerL 1))\n"
     "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-not-pure", "NotPure9",
     "module NotPure9 where\nimport Language.Haskell.TH\n"
     "#if !defined(SKIP9)\ngood9 = $(litE (integerL 1))\n"
     "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-elif-chain", "ElifChain9",
     "module ElifChain9 where\nimport Language.Haskell.TH\n"
     "#define E9 2\n"
     "#if E9 == 1\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#elif E9 == 2\ngood9 = $(litE (integerL 2))\n"
     "#else\nbad9b = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-ifndef-pure", "IfndefPure9",
     "module IfndefPure9 where\nimport Language.Haskell.TH\n"
     "#ifndef NOPE9\ngood9 = $(litE (integerL 3))\n"
     "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-paren-cmp", "ParenCmp9",
     "module ParenCmp9 where\nimport Language.Haskell.TH\n"
     "#if (2 + 3) * 2 == 10\ngood9 = $(litE (integerL 4))\n"
     "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-hex-shift", "HexShift9",
     "module HexShift9 where\nimport Language.Haskell.TH\n"
     "#define H9 0x10\n"
     "#if H9 == 16 && (1 << 4) == 16\ngood9 = $(litE (integerL 5))\n"
     "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-fundef-if", "FunIf9",
     "module FunIf9 where\nimport Language.Haskell.TH\n"
     "#define DOUBLE9(x) ((x) + (x))\n"
     "#if DOUBLE9(20) == 40\ngood9 = $(litE (integerL 6))\n"
     "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-version-active-pure9", "VerActivePure9b",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module VerActivePure9b where\nimport Language.Haskell.TH\n"
     "#define VERSION_acme \"4.18.0.0\"\n"
     "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
     "#if MIN_VERSION_acme(4,18,0)\n"
     "good9 = $(litE (integerL 50))\n"
     "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-header-both-pure9", "HeaderBothPure9",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module HeaderBothPure9 where\nimport Language.Haskell.TH\n"
     "#include \"vers9.h\"\n"
     "#if HEADER_FLAG9\nval9 = $(litE (integerL 52))\n"
     "#else\nval9 = $(litE (integerL 53))\n#endif\n"),
]

# (label, module name, source, banned token, category): Slice 9
# impure shapes, all refused at the header-blind unit level. The
# first five rows are the Slice 9 regression: Slice 8 passed every
# one of them (the ``!defined`` / ``&&`` / ``||`` guards stayed
# inactive under the unknown-as-0 reading and hid the impure branch
# the oracle compiles). Slice 9 refuses all five at the unit,
# threaded, and driver levels.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-not-active-runio", "BadNotActive9",
     "module BadNotActive9 where\nimport Language.Haskell.TH\n"
     "#if !defined(SKIP9)\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood9 = $(litE (integerL 2))\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-and-active-runio", "BadAndActive9",
     "module BadAndActive9 where\nimport Language.Haskell.TH\n"
     "#define A9 1\n#define B9 1\n"
     "#if A9 && B9\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood9 = $(litE (integerL 2))\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-or-active-runio", "BadOrActive9",
     "module BadOrActive9 where\nimport Language.Haskell.TH\n"
     "#define A9 1\n"
     "#if 0 || A9\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood9 = $(litE (integerL 2))\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-elif-active-runio", "BadElifActive9",
     "module BadElifActive9 where\nimport Language.Haskell.TH\n"
     "#define A9 1\n"
     "#if 0\ngood9 = $(litE (integerL 2))\n"
     "#elif A9\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood9b = $(litE (integerL 3))\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-elif-not-runio", "BadElifNot9",
     "module BadElifNot9 where\nimport Language.Haskell.TH\n"
     "#if 0\ngood9 = $(litE (integerL 2))\n"
     "#elif !defined(X9)\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood9b = $(litE (integerL 3))\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-fun-apply-runio", "BadFunApply9",
     "module BadFunApply9 where\nimport Language.Haskell.TH\n"
     "#define APPLY9(f,x) f x\n"
     "val9 = $(APPLY9(runIO, return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-fun-body-runio", "BadFunBody9",
     "module BadFunBody9 where\nimport Language.Haskell.TH\n"
     "#define EVIL9(x) runIO x\n"
     "val9 = $(EVIL9(return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-env-funarg", "BadEnvFunArg9",
     "module BadEnvFunArg9 where\nimport Language.Haskell.TH\n"
     "#define ID9(x) x\n"
     "val9 = $(ID9(getEnv \"HOME\"))\n",
     "getEnv", "CatEnvIO"),
    ("bad-finalizer-carry", "BadFinCarry9",
     "module BadFinCarry9 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Quasi(..))\n"
     "setup = $(do { qAddModFinalizer (return ())\n"
     "  ; litE (integerL 1) })\n",
     "qAddModFinalizer", "CatRunIO"),
    ("bad-empty-splice", "BadEmpty9",
     "module BadEmpty9 where\nx = $( )\n",
     "empty splice", "CatRunIO"),
    ("bad-unknown-qq", "BadUnknownQq9",
     "module BadUnknownQq9 where\nq = [evil9|select 1|]\n",
     "quasiquoter evil9", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The Slice 9 regression reproducers. Slice 8 refused the first four
# (the argument-dropping macro still showed its argument, and the
# compound guards stayed inactive under the unknown-as-0 reading, so
# the pure branch hid behind a live impure branch); Slice 9 passes
# all four exactly as the oracle compiles them. Slice 8 passed the
# last two (the inactive guards hid the impure branch); Slice 9
# refuses both, and the oracle still compiles and runs them.
K9_DROP_BAD = (
    "module FunDrop9 where\nimport Language.Haskell.TH\n"
    "#define K9(x) 42\nval9 = $(K9(runIO (return (LitE (IntegerL 7)))))\n"
)
AND9_BAD = (
    "module AndPure9 where\nimport Language.Haskell.TH\n"
    "#define A9 1\n#define B9 1\n"
    "#if A9 && B9\ngood9 = $(litE (integerL 1))\n"
    "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
ELIF9_BAD = (
    "module ElifChain9 where\nimport Language.Haskell.TH\n"
    "#define E9 2\n"
    "#if E9 == 1\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#elif E9 == 2\ngood9 = $(litE (integerL 2))\n"
    "#else\nbad9b = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
PAREN9_BAD = (
    "module ParenCmp9 where\nimport Language.Haskell.TH\n"
    "#if (2 + 3) * 2 == 10\ngood9 = $(litE (integerL 4))\n"
    "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
FUNIF9_BAD = (
    "module FunIf9 where\nimport Language.Haskell.TH\n"
    "#define DOUBLE9(x) ((x) + (x))\n"
    "#if DOUBLE9(20) == 40\ngood9 = $(litE (integerL 6))\n"
    "#else\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
NOT9_ACTIVE_BAD = (
    "module BadNotActive9 where\nimport Language.Haskell.TH\n"
    "#if !defined(SKIP9)\nbad9 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\ngood9 = $(litE (integerL 2))\n#endif\n"
)
OR9_ACTIVE_BAD = (
    "module BadOrActive9 where\nimport Language.Haskell.TH\n"
    "#define A9 1\n"
    "#if 0 || A9\nbad9 = $(runIO (return (LitE (IntegerL 7)))\n"
    "#else\ngood9 = $(litE (integerL 2))\n#endif\n"
)

# The threaded header: a function-like arithmetic macro, a bare
# feature flag, and Cabal-shaped version macros, folded into the
# includer environment by ``threadHeaderDefinesFull`` on both sides.
HDR9_TEXT = (
    "#define DOUBLE9(x) ((x) + (x))\n"
    "#define USE_FEAT9 1\n"
    "#define VERSION_acme \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
)

# Threaded fixtures: the verdict flips once the header defines
# arrive (header-blind in parentheses).
THREAD_FUN_IF = (
    "#if DOUBLE9(20) == 40\n"
    "good = $(litE (integerL 1))\n"
    "#else\nbad = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
THREAD_AND_IF = (
    "#if USE_FEAT9 && !defined(SKIP9)\n"
    "good = $(litE (integerL 2))\n"
    "#else\nbad = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)

# The malformed-call probes: an arity mismatch and an unterminated
# call stay verbatim in the gate text, so they can only refuse when
# they name an effect (both are pure here) and never hide one.
ARITY9_SHAPE = (
    "#define ID9(x,y) x\nmodule Arity9 where\n"
    "val = $(ID9(litE (integerL 1)))\n"
)
MINVER_CALL_SHAPE = (
    "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
    "module MinVerCall9 where\nval = MIN_VERSION_acme(4,18,0)\n"
)

# Key photons: a directive-free source with the exact rendering
# checked against the independent Python oracle (``expected_key``),
# and a function-macro source whose key must equal the key of its
# joined spelling (join-insensitivity of the cache path, checked
# hook-against-hook) and agree with the function-aware oracle
# (``expected_key_full``).
KEY_PLAIN_MOD = "KeyMod9"
KEY_PLAIN_SRC = "module KeyMod9 where\nval = $(litE (integerL 1))"
KEY_FUNC_MOD = "FuncKey9"
KEY_FUNC_SRC = (
    "#define ADD9(a, b) ((a) + \\\n (b))\n"
    "module FuncKey9 where\nval = ADD9(40, 2)\n"
)
KEY_FUNC_JOINED = (
    "#define ADD9(a, b) ((a) +  (b))\n"
    "module FuncKey9 where\nval = ((40) +  ( 2))\n"
)
KEY_FUNC_ENV: list[tuple[str, tuple[list[str], str]]] = [
    ("DOUBLE9", (["x"], "((x) + (x))")),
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
        "-- Discriminator for Slice 9, generated into scratch; never committed.",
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
    for const in ("K9_DROP_BAD", "AND9_BAD", "ELIF9_BAD", "PAREN9_BAD",
                  "FUNIF9_BAD", "NOT9_ACTIVE_BAD", "OR9_ACTIVE_BAD"):
        lines.append(_hs_id(const.lower()) + " :: String")
    lines.append("k9_drop_bad = " + '"' + _hs_escape(K9_DROP_BAD) + '"')
    lines.append("and9_bad = " + '"' + _hs_escape(AND9_BAD) + '"')
    lines.append("elif9_bad = " + '"' + _hs_escape(ELIF9_BAD) + '"')
    lines.append("paren9_bad = " + '"' + _hs_escape(PAREN9_BAD) + '"')
    lines.append("funif9_bad = " + '"' + _hs_escape(FUNIF9_BAD) + '"')
    lines.append("not9_active_bad = " + '"' + _hs_escape(NOT9_ACTIVE_BAD) + '"')
    lines.append("or9_active_bad = " + '"' + _hs_escape(OR9_ACTIVE_BAD) + '"')
    lines.append("hdr9 :: String")
    lines.append("hdr9 = " + '"' + _hs_escape(HDR9_TEXT) + '"')
    lines.append("thread_fun_if :: String")
    lines.append("thread_fun_if = " + '"' + _hs_escape(THREAD_FUN_IF) + '"')
    lines.append("thread_and_if :: String")
    lines.append("thread_and_if = " + '"' + _hs_escape(THREAD_AND_IF) + '"')
    lines.append("arity9_shape :: String")
    lines.append("arity9_shape = " + '"' + _hs_escape(ARITY9_SHAPE) + '"')
    lines.append("minver_call_shape :: String")
    lines.append("minver_call_shape = " + '"' + _hs_escape(MINVER_CALL_SHAPE) + '"')
    lines.append("key_plain_src :: String")
    lines.append("key_plain_src = " + '"' + _hs_escape(KEY_PLAIN_SRC) + '"')
    lines.append("key_func_src :: String")
    lines.append("key_func_src = " + '"' + _hs_escape(KEY_FUNC_SRC) + '"')
    lines.append("key_func_joined :: String")
    lines.append("key_func_joined = " + '"' + _hs_escape(KEY_FUNC_JOINED) + '"')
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
        "keyFuncName :: String",
        "keyFuncName = \"DOUBLE9\"",
        "keyFuncDef :: ([String], String)",
        "keyFuncDef = ([\"x\"], \"((x) + (x))\")",
        "",
        "main :: IO ()",
        "main = do",
        "  check \"noop splice slot identity\"",
        "    (fphSplicePureTh noopFrontendPhaseHooks \"M\" \"src\" == Right \"src\")",
        "  check \"hook record marker-free identity\"",
        "    (fphSplicePureTh pureThSpliceHooks \"Helper9\" src_helper_free",
        "      == Right src_helper_free)",
        "  check \"chained noop identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper9\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"chain queries named\"",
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
        "  check \"regression: K-drop passes\"",
        "    (findImpurity k9_drop_bad == Nothing)",
        "  check \"regression: and-pure passes\"",
        "    (findImpurity and9_bad == Nothing)",
        "  check \"regression: elif-chain passes\"",
        "    (findImpurity elif9_bad == Nothing)",
        "  check \"regression: paren-cmp passes\"",
        "    (findImpurity paren9_bad == Nothing)",
        "  check \"regression: fun-if passes\"",
        "    (findImpurity funif9_bad == Nothing)",
        "  check \"regression: not-active refuses\"",
        "    (case findImpurity not9_active_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"regression: or-active refuses\"",
        "    (case findImpurity or9_active_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"bare defined-&& stays decided\"",
        "    (findImpurityWithDefines [(\"A9\", \"1\"), (\"B9\", \"1\")]",
        "      (\"#if defined(A9) && B9\\ngood = $(litE (integerL 1))\\n\"",
        "        ++ \"#else\\nbad = $(runIO (return (LitE (IntegerL 7))))\\n#endif\\n\")",
        "      == Nothing)",
        "  check \"unknown compound keeps #if dead\"",
        "    (findImpurity",
        "      (\"#if FOO9 + 1\\nbad = $(runIO (return (LitE (IntegerL 7))))\\n\"",
        "        ++ \"#else\\ngood = $(litE (integerL 1))\\n#endif\\n\")",
        "      == Nothing)",
        "  check \"div-zero keeps #if dead\"",
        "    (findImpurity",
        "      (\"#if 1 / 0\\nbad = $(runIO (return (LitE (IntegerL 7))))\\n\"",
        "        ++ \"#else\\ngood = $(litE (integerL 1))\\n#endif\\n\")",
        "      == Nothing)",
        "  check \"div-zero #elif stays live\"",
        "    (case findImpurity",
        "      (\"#if 0\\ngood = $(litE (integerL 1))\\n\"",
        "        ++ \"#elif 1 / 0\\nbad = $(runIO (return (LitE (IntegerL 7))))\\n\"",
        "        ++ \"#else\\ngood2 = $(litE (integerL 2))\\n#endif\\n\") of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"arity mismatch stays verbatim and pure\"",
        "    (findImpurity arity9_shape == Nothing",
        "      && \"ID9(litE\" `isIn` expandCppForGate [] arity9_shape)",
        "  check \"minver call never expands in #if\"",
        "    (evalGateIf [(\"MIN_VERSION_acme\", Nothing),",
        "      (\"VERSION_acme\", Just \"\\\"4.18.0.0\\\"\")]",
        "      \"MIN_VERSION_acme(4,18,0)\" == Just True)",
        "  check \"minver call expands faithfully in content\"",
        "    (\"val = 1\" `isIn`",
        "      expandCppForGate [] minver_call_shape)",
        "  let (threadedEnv, threadedFuncs) = threadHeaderDefinesFull [] [] [hdr9]",
        "  check \"header threads DOUBLE9\"",
        "    ((\"DOUBLE9\", ([\"x\"], \"((x) + (x))\")) `elem` threadedFuncs)",
        "  check \"fun-if threaded passes pure branch\"",
        "    (findImpurityWithFullEnv threadedEnv threadedFuncs thread_fun_if == Nothing)",
        "  check \"fun-if header-blind still refuses\"",
        "    (case findImpurity thread_fun_if of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"and-if threaded passes pure branch\"",
        "    (findImpurityWithFullEnv threadedEnv threadedFuncs thread_and_if == Nothing)",
        "  check \"and-if header-blind still refuses\"",
        "    (case findImpurity thread_and_if of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"key deterministic\"",
        "    (unitCacheKeyFull \"M\" [] [] key_func_src",
        "      == unitCacheKeyFull \"M\" [] [] key_func_src)",
        "  check \"key join-insensitive\"",
        "    (unitCacheKeyFull \"" + KEY_FUNC_MOD + "\" [] [] key_func_src",
        "      == unitCacheKeyFull \"" + KEY_FUNC_MOD + "\" [] [] key_func_joined)",
        "  check \"key normalizes define order\"",
        "    (unitCacheKeyFull \"M\" [(\"B\", Just \"2\"), (\"A\", Just \"1\")]",
        "      [(keyFuncName, keyFuncDef)] key_func_src",
        "      == unitCacheKeyFull \"M\" [(\"A\", Just \"1\"), (\"B\", Just \"2\")]",
        "      [(keyFuncName, keyFuncDef)] key_func_src)",
        "  check \"key strips trailing newlines\"",
        "    (unitCacheKeyFull \"M\" [] [] key_plain_src",
        "      == unitCacheKeyFull \"M\" [] [] (key_plain_src ++ \"\\n\\n\"))",
        "  check \"key covers gate text\"",
        "    (unitCacheKeyFull \"M\" [] [] key_plain_src",
        "      /= unitCacheKeyFull \"M\" [] [] key_func_src)",
        "  check \"key sees func bodies\"",
        "    (unitCacheKeyFull \"M\" [] [(keyFuncName, keyFuncDef)] key_plain_src",
        "      /= unitCacheKeyFull \"M\" [] [(keyFuncName, ([\"y\"], \"y\"))] key_plain_src)",
        "  putStrLn (\"KEY plain \" ++ escapeKey (unitCacheKey \""
        + KEY_PLAIN_MOD + "\" [] key_plain_src))",
        "  putStrLn (\"KEY func \" ++ escapeKey (unitCacheKeyFull \""
        + KEY_FUNC_MOD + "\" [] [(keyFuncName, keyFuncDef)] key_func_src))",
        "  putStrLn (\"KEY joined \" ++ escapeKey (unitCacheKeyFull \""
        + KEY_FUNC_MOD + "\" [] [(keyFuncName, keyFuncDef)] key_func_joined))",
        "  putStrLn \"regression: Slice 8 gap shapes refused at unit level\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 9 function-like CPP and staged chains pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: compound-guard and fun-fed shapes fail closed\"")
    lines.append("  putStrLn \"Slice9SpliceCheck: all legs green\"")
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


class HaskellSlice9Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 9 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice9-obj-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice9-check-") as tmp:
            check_src = Path(tmp) / "Slice9SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice9-splice-check"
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
            "regression: Slice 8 gap shapes refused at unit level",
            "positive: Slice 9 function-like CPP and staged chains pass deterministically",
            "negative: compound-guard and fun-fed shapes fail closed",
            "Slice9SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Haskell plain key mismatch vs independent oracle")
        self.assertEqual(keys.get("func"), keys.get("joined"),
                         "Haskell func key must equal its joined spelling")
        self.assertIsNotNone(keys.get("func"), "missing func key photon")
        self.assertEqual(keys.get("func"),
                         _render_key_full_escaped(
                             KEY_FUNC_MOD, [], KEY_FUNC_ENV,
                             "#define ADD9(a, b) ((a) +  (b))\n"
                             "module FuncKey9 where\nval = ((40) +  ( 2))"),
                         "Haskell func key mismatch vs independent oracle")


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
    k_drop = _java_escape(K9_DROP_BAD)
    and_bad = _java_escape(AND9_BAD)
    elif_bad = _java_escape(ELIF9_BAD)
    paren_bad = _java_escape(PAREN9_BAD)
    funif_bad = _java_escape(FUNIF9_BAD)
    not_active = _java_escape(NOT9_ACTIVE_BAD)
    or_active = _java_escape(OR9_ACTIVE_BAD)
    hdr = _java_escape(HDR9_TEXT)
    thread_fun = _java_escape(THREAD_FUN_IF)
    thread_and = _java_escape(THREAD_AND_IF)
    arity = _java_escape(ARITY9_SHAPE)
    minver_call = _java_escape(MINVER_CALL_SHAPE)
    key_plain = _java_escape(KEY_PLAIN_SRC)
    key_func = _java_escape(KEY_FUNC_SRC)
    key_joined = _java_escape(KEY_FUNC_JOINED)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 9, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.math.BigInteger;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Upstream function-like CPP, elif-chain, and staged-reification check. */
public final class Slice9ThCppCheck {
  private Slice9ThCppCheck() {}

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
    slice9Extras(Path.of(args[0]));
    keyPhotons();
    threadedDriverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice9ThCppCheck: all legs green");
  }

  private static void slice9Extras(Path scratch) throws Exception {
    assertEquals(List.of("Quote", "Code", "liftCode", "unTypeQ",
        "reifyModule", "TExp"),
        PureThPhaseHook.pureChainQueriesForCheck(), "chain queries named");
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
    assertTrue(PureThPhaseHook.isSandboxedDepPath("data/vals.txt"),
        "sandbox rule unchanged");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("/etc/passwd"),
        "absolute dep still escapes");
    String kDrop = \"""" + k_drop + """\";
    assertTrue(PureThPhaseHook.findImpurity(kDrop).isEmpty(),
        "regression: K-drop passes");
    String andBad = \"""" + and_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(andBad).isEmpty(),
        "regression: and-pure passes");
    String elifBad = \"""" + elif_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(elifBad).isEmpty(),
        "regression: elif-chain passes");
    String parenBad = \"""" + paren_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(parenBad).isEmpty(),
        "regression: paren-cmp passes");
    String funIf = \"""" + funif_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(funIf).isEmpty(),
        "regression: fun-if passes");
    String notActive = \"""" + not_active + """\";
    assertTrue(PureThPhaseHook.findImpurity(notActive).isPresent(),
        "regression: not-active refuses");
    assertEquals("CatRunIO",
        PureThPhaseHook.findImpurity(notActive).get().category(), "not-active category");
    assertEquals("runIO",
        PureThPhaseHook.findImpurity(notActive).get().symbol(), "not-active symbol");
    String orActive = \"""" + or_active + """\";
    assertTrue(PureThPhaseHook.findImpurity(orActive).isPresent(),
        "regression: or-active refuses");
    PureThPhaseHook.CppDefineEnv ab = new PureThPhaseHook.CppDefineEnv();
    ab.defineObject("A9", "1");
    ab.defineObject("B9", "1");
    String definedAnd =
        "#if defined(A9) && B9\\ngood = $(litE (integerL 1))\\n"
        + "#else\\nbad = $(runIO (return (LitE (IntegerL 7))))\\n#endif\\n";
    assertTrue(PureThPhaseHook.findImpurityWithDefines(ab, definedAnd).isEmpty(),
        "bare defined-&& stays decided");
    String unknown =
        "#if FOO9 + 1\\nbad = $(runIO (return (LitE (IntegerL 7))))\\n"
        + "#else\\ngood = $(litE (integerL 1))\\n#endif\\n";
    assertTrue(PureThPhaseHook.findImpurity(unknown).isEmpty(),
        "unknown compound keeps #if dead");
    String divZero =
        "#if 1 / 0\\nbad = $(runIO (return (LitE (IntegerL 7))))\\n"
        + "#else\\ngood = $(litE (integerL 1))\\n#endif\\n";
    assertTrue(PureThPhaseHook.findImpurity(divZero).isEmpty(),
        "div-zero keeps #if dead");
    String divZeroElif =
        "#if 0\\ngood = $(litE (integerL 1))\\n"
        + "#elif 1 / 0\\nbad = $(runIO (return (LitE (IntegerL 7))))\\n"
        + "#else\\ngood2 = $(litE (integerL 2))\\n#endif\\n";
    assertTrue(PureThPhaseHook.findImpurity(divZeroElif).isPresent(),
        "div-zero #elif stays live");
    String arityShape = \"""" + arity + """\";
    assertTrue(PureThPhaseHook.findImpurity(arityShape).isEmpty(),
        "arity mismatch stays pure");
    assertTrue(PureThPhaseHook.expandCppForGate(
        new PureThPhaseHook.CppDefineEnv(), arityShape).contains("ID9(litE"),
        "arity mismatch stays verbatim");
    PureThPhaseHook.CppDefineEnv minVer = new PureThPhaseHook.CppDefineEnv();
    minVer.defineFunction("MIN_VERSION_acme");
    minVer.defineObject("VERSION_acme", "\\"4.18.0.0\\"");
    assertEquals(Boolean.TRUE,
        PureThPhaseHook.evalGateIf(minVer, "MIN_VERSION_acme(4,18,0)"),
        "minver decides, never expands in #if");
    String minVerCall = \"""" + minver_call + """\";
    assertTrue(PureThPhaseHook.expandCppForGate(
        new PureThPhaseHook.CppDefineEnv(), minVerCall).contains("val = 1"),
        "minver call expands faithfully in content");
    assertEquals(new BigInteger("14"),
        PureThPhaseHook.evalGateToks(
            PureThPhaseHook.lexGateExpr("2 + 3 * 4")),
        "compound evaluator respects C precedence");
    assertEquals(new BigInteger("1"),
        PureThPhaseHook.evalGateToks(
            PureThPhaseHook.lexGateExpr("2 + 3 * 4 == 14 && 1")),
        "compound evaluator folds booleans to 0/1");
    Path dir = scratch.resolve("threaded-hdr");
    Files.createDirectories(dir);
    Files.write(dir.resolve("vers9.h"), \"""" + hdr + """\"
        .getBytes(StandardCharsets.UTF_8));
    String threadFun = "#include \\"vers9.h\\"\\n" + \"""" + thread_fun + """\";
    PureThPhaseHook.CppDefineEnv threaded =
        PureThPhaseHook.threadHeaderDefines(
            new PureThPhaseHook.CppDefineEnv(), dir, threadFun, List.of(dir));
    assertTrue(threaded.funcs.containsKey("DOUBLE9"), "header threads DOUBLE9");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threaded, threadFun).isEmpty(),
        "fun-if threaded passes pure branch");
    assertTrue(PureThPhaseHook.findImpurity(threadFun).isPresent(),
        "fun-if header-blind still refuses");
    String threadAnd = "#include \\"vers9.h\\"\\n" + \"""" + thread_and + """\";
    PureThPhaseHook.CppDefineEnv threadedAnd =
        PureThPhaseHook.threadHeaderDefines(
            new PureThPhaseHook.CppDefineEnv(), dir, threadAnd, List.of(dir));
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threadedAnd, threadAnd).isEmpty(),
        "and-if threaded passes pure branch");
    assertTrue(PureThPhaseHook.findImpurity(threadAnd).isPresent(),
        "and-if header-blind still refuses");
    System.out.println("slice9 vocabulary, threading, and matrix agree on both sides");
  }

  private static void keyPhotons() {
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    String plainSrc = \"""" + key_plain + """\";
    String funcSrc = \"""" + key_func + """\";
    String joinedSrc = \"""" + key_joined + """\";
    String plain = PureThPhaseHook.unitCacheKey(\"""" + KEY_PLAIN_MOD + """\", empty, plainSrc);
    PureThPhaseHook.CppDefineEnv withFunc = new PureThPhaseHook.CppDefineEnv();
    withFunc.defineFunc("DOUBLE9", List.of("x"), "((x) + (x))");
    String func = PureThPhaseHook.unitCacheKey(\"""" + KEY_FUNC_MOD + """\", withFunc, funcSrc);
    String joined = PureThPhaseHook.unitCacheKey(\"""" + KEY_FUNC_MOD + """\", withFunc, joinedSrc);
    System.out.println("KEY plain " + escapeKey(plain));
    System.out.println("KEY func " + escapeKey(func));
    System.out.println("KEY joined " + escapeKey(joined));
    assertEquals(func, joined, "key join-insensitive across continuation spellings");
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc), "key deterministic");
    assertTrue(!plain.equals(PureThPhaseHook.unitCacheKey(
        "OtherMod9", empty, plainSrc)), "key separates units");
    PureThPhaseHook.CppDefineEnv ab = new PureThPhaseHook.CppDefineEnv();
    ab.defineObject("B", "2");
    ab.defineFunc("A", List.of("x"), "x");
    PureThPhaseHook.CppDefineEnv ba = new PureThPhaseHook.CppDefineEnv();
    ba.defineFunc("A", List.of("x"), "x");
    ba.defineObject("B", "2");
    assertEquals(PureThPhaseHook.unitCacheKey("M", ab, funcSrc),
        PureThPhaseHook.unitCacheKey("M", ba, funcSrc), "key normalizes define order");
    PureThPhaseHook.CppDefineEnv other = new PureThPhaseHook.CppDefineEnv();
    other.defineFunc("A", List.of("y"), "y");
    assertTrue(!PureThPhaseHook.unitCacheKey("M", ab, plainSrc).equals(
        PureThPhaseHook.unitCacheKey("M", other, plainSrc)), "key sees func bodies");
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc + "\\n\\n"), "key strips newlines");
    assertTrue(!plain.equals(func), "key covers gate text");
    System.out.println("unit cache keys deterministic across modules and flag orders");
  }

  private static String escapeKey(String key) {
    return key.replace("\\0", "\\\\0").replace("\\n", "\\\\n");
  }

  private static void threadedDriverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("threaded");
    Files.createDirectories(dir);
    String notActive = \"""" + not_active + """\";
    assertTrue(PureThPhaseHook.evaluateSource("BadNotActive9", notActive).isPresent(),
        "header-blind unit verdict refuses the !defined gap");
    Files.write(dir.resolve("BadNotActive9.hs"), notActive.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request direct = new SourceDriver.Request(
        "BadNotActive9.hs",
        dir.toAbsolutePath(),
        dir.resolve("not-out.jar").toAbsolutePath(),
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
        "!defined runIO REFUSED at the driver gate");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("BadNotActive9"), "module named");
    assertTrue(refused.message().contains("CatRunIO"), "category named");
    assertTrue(refused.message().contains("runIO"), "symbol named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("not-out.jar")), "no artifact");
    String orActive = \"""" + or_active + """\";
    Files.write(dir.resolve("BadOrActive9.hs"), orActive.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request orRequest = new SourceDriver.Request(
        "BadOrActive9.hs",
        dir.toAbsolutePath(),
        dir.resolve("or-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result orRefused =
        DriverPipeline.run(orRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, orRefused.status(),
        "||-active runIO REFUSED at the driver gate");
    assertEquals(3, orRefused.exitCode(), "refusal exit");
    assertTrue(orRefused.message().contains("BadOrActive9"), "module named");
    assertTrue(orRefused.message().contains("CatRunIO"), "category named");
    assertTrue(orRefused.message().contains("runIO"), "symbol named");
    assertTrue(orRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("or-out.jar")), "no artifact");
    Files.write(dir.resolve("BadNotHelper9.hs"), notActive.getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("TopNot9.hs"),
        ("module TopNot9 where\\nimport BadNotHelper9\\nvalTop = 1\\n")
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request via = new SourceDriver.Request(
        "TopNot9.hs",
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
        "helper !defined REFUSED through the sibling walk");
    assertTrue(viaRefused.message().contains("via TopNot9"), "via attribution");
    assertTrue(viaRefused.message().contains("runIO"), "symbol named");
    System.out.println("E2E !defined and ||-active REFUSED with direct and via attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-fun-macro");
    Files.createDirectories(dir);
    Files.write(dir.resolve("defs9.h"),
        ("#define DOUBLE9(x) ((x) + (x))\\n").getBytes(StandardCharsets.UTF_8));
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "{-# LANGUAGE TemplateHaskell #-}\\n"
        + "module Main where\\n"
        + "import Language.Haskell.TH\\n"
        + "#include \\"defs9.h\\"\\n"
        + "two :: Int\\n"
        + "two = $$(DOUBLE9(20))\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 2)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("fun-macro-out.jar");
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
    System.out.println("FULL PIPELINE HEADER FUN MACRO ON JVM: 42");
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


class JavaSlice9Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 9 gate never spawns processes or sockets and stays opt-in."""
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
                      "pureChainQueries", "pureQuasiDirections", "pureTopDecls",
                      "unitCacheKey",
                      "stripKeyNewlines", "isSandboxedDepPath", "stripSandboxedDeps",
                      "headerDefinesOf", "threadHeaderDefines",
                      "evaluateFileWithHeaders", "cppDirectiveWordsForCheck",
                      "pureFixityQueriesForCheck", "pureNameQueriesForCheck",
                      "pureChainQueriesForCheck",
                      "joinLogicalLines", "endsWithJoin", "evalGateIf",
                      "evalGateCompound", "evalMinVersion", "evalBareIf",
                      "parseFuncDefine", "parseDefinedQuery", "takeFuncCallArgs",
                      "substFuncArgs", "expandGateExprText", "lexGateExpr",
                      "parseGateNumber", "matchGateOp", "evalGateToks",
                      "parseGateBinary", "parseGateOr", "parseGateUnary",
                      "applyGateOp", "shiftGate",
                      "parseMinVersionArgs", "parseDecHead", "normNum", "compareNums",
                      "parseDottedTriple",
                      "stripGateQuotes",
                      "MAX_SIBLING_FILES", "MAX_THREADED_HEADERS", "via ",
                      "qRunIO", "qAddModFinalizer", "qAddDependentFile",
                      "qAddTopDecls", "qReifyFixity", "qNewName",
                      "mkName", "newName", "lookupTypeName", "lookupValueName",
                      "reifyType", "reifyRoles", "MIN_VERSION_", "VERSION_",
                      "reifyModule", "liftCode", "unTypeQ",
                      "quoteExp", "quotePat", "no iserv"):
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
        # Slice 9 cross-reference: the Java mirror points at the Note
        # that defines the function-like CPP, elif-chain, and staged
        # reification shapes in the Haskell hook.
        self.assertIn("See Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification]",
                      hook,
                      "Java mirror must reference the Slice 9 Note")
        self.assertIn("Note [PureTH Slice 9 function-like CPP, elif chains, and staged reification]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 9 Note")
        self.assertIn("pureChainQueries",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 9 vocabulary")
        # All three layers refuse the !defined shape under the same category.
        self.assertIn('"qAddModFinalizer"',
                      AST_GATE.read_text(encoding="utf-8"),
                      "AST gate must ban the finalizer too")
        self.assertIn("CatRunIO", AST_GATE.read_text(encoding="utf-8"))

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 9 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice9-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice9ThCppCheck.java"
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
                 "ghcjvm.compiler.driver.Slice9ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Java plain key mismatch vs independent oracle")
        self.assertEqual(keys.get("func"), keys.get("joined"),
                         "Java func key must equal its joined spelling")
        self.assertIsNotNone(keys.get("func"), "missing func key photon")
        self.assertEqual(keys.get("func"),
                         _render_key_full_escaped(
                             KEY_FUNC_MOD, [], KEY_FUNC_ENV,
                             "#define ADD9(a, b) ((a) +  (b))\n"
                             "module FuncKey9 where\nval = ((40) +  ( 2))"),
                         "Java func key mismatch vs independent oracle")
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice9 vocabulary, threading, and matrix agree on both sides",
            "unit cache keys deterministic across modules and flag orders",
            "E2E !defined and ||-active REFUSED with direct and via attribution",
            "Slice9ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


# Real TH+CPP fixtures executed by the pinned 9.14 oracle (native leg)
# and exported by the real frontend. S9Lib9 declares a record and a
# parameterised box with derived ``Lift`` and exports a staged
# ``Code Q`` quote; S9Mid9 re-stages the imported quote (a nested
# typed splice), feeds typed quotes from function-like macros,
# reifies across the module boundary, and picks ``&&`` /
# ``!defined`` / ``#elif`` branches from the shared local header (a
# fictional ``acme`` package, so the pinned toolchain's own
# ``VERSION_base`` macros never collide); S9Top9 stages the chain a
# third time and reifies the middle module. Every ``#if`` guard the
# gate decides differentially is mirrored here under the oracle's own
# CPP, and every printed value is byte-exact below.
S9_DEFS_H = (
    "#define USE_FEAT9 1\n"
    "#define DOUBLE9(x) ((x) + (x))\n"
    "#define VERSION_acme \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
)

S9_LIB_HS = (
    "{-# LANGUAGE DeriveLift #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S9Lib9 (Point9(..), Box9(..), mkPoint9, freshNine9, pairQ9, mkBoxVal9) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "data Point9 = MkPoint9 Int Int deriving (Show, Lift)\n"
    "data Box9 a = MkBox9 a deriving (Show, Lift)\n"
    "mkPoint9 :: Point9\n"
    "mkPoint9 = $(return (AppE (AppE (ConE (mkName \"MkPoint9\")) "
    "(LitE (IntegerL 3))) (LitE (IntegerL 4))))\n"
    "freshNine9 :: Int\n"
    "freshNine9 = $(do { x <- newName \"v9\"; "
    "return (AppE (LamE [VarP x] (VarE x)) (LitE (IntegerL 9))) })\n"
    "pairQ9 :: Code Q (Int, Int)\n"
    "pairQ9 = [|| (40, 2) ||]\n"
    "mkBoxVal9 :: Int\n"
    "mkBoxVal9 = 8\n"
)

S9_MID_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S9Mid9 (midPair9, midDouble9, midFeat9, midElif9, midFound9, "
    "midBoxArity9, lifted9, midQ9) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "import S9Lib9 (Point9(..), Box9(..), pairQ9, mkBoxVal9)\n"
    "#define DOUBLE9M(x) ((x) + (x))\n"
    "#include \"s9vers9.h\"\n"
    "midPair9 :: (Int, Int)\n"
    "midPair9 = $$(pairQ9)\n"
    "midDouble9 :: Int\n"
    "midDouble9 = $$( [|| DOUBLE9M(21) ||] )\n"
    "#if USE_FEAT9 && !defined(SKIP9)\n"
    "midFeat9 :: Int\n"
    "midFeat9 = $(litE (integerL 60))\n"
    "#else\n"
    "midFeat9 = $(litE (integerL 61))\n"
    "#endif\n"
    "#if 0\n"
    "midElif9 = $(litE (integerL 62))\n"
    "#elif DOUBLE9M(20) == 40\n"
    "midElif9 :: Int\n"
    "midElif9 = $(litE (integerL 63))\n"
    "#else\n"
    "midElif9 = $(litE (integerL 64))\n"
    "#endif\n"
    "midFound9 :: Int\n"
    "midFound9 = $(do { mn <- lookupTypeName \"Point9\"; "
    "case mn of { Just _ -> litE (integerL 1); Nothing -> litE (integerL 0) } })\n"
    "midBoxArity9 :: Int\n"
    "midBoxArity9 = $(do { rs <- reifyRoles (mkName \"Box9\"); "
    "litE (integerL (fromIntegral (length rs))) })\n"
    "lifted9 :: Point9\n"
    "lifted9 = $(do { e <- lift (MkPoint9 5 6); return e })\n"
    "midQ9 :: Code Q Int\n"
    "midQ9 = [|| let (a, b) = $$(pairQ9) in a + b ||]\n"
)

S9_TOP_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S9Top9 (topSum9, topModOk9) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Module(..), PkgName(..), ModName(..))\n"
    "import S9Mid9 (midQ9)\n"
    "#include \"s9vers9.h\"\n"
    "#if MIN_VERSION_acme(4,18,0)\n"
    "topSum9 :: Int\n"
    "topSum9 = $$(midQ9)\n"
    "#else\n"
    "topSum9 = 0\n"
    "#endif\n"
    "topModOk9 :: Int\n"
    "topModOk9 = $(do { _ <- reifyModule "
    "(Module (PkgName \"main\") (ModName \"S9Mid9\")); litE (integerL 1) })\n"
)

S9_MAIN_HS = (
    "module Main where\n"
    "import S9Lib9 (mkPoint9, freshNine9, mkBoxVal9)\n"
    "import S9Mid9 (midPair9, midDouble9, midFeat9, midElif9, midFound9, "
    "midBoxArity9, lifted9)\n"
    "import S9Top9 (topSum9, topModOk9)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print midPair9\n"
    "  print midDouble9\n"
    "  print midFeat9\n"
    "  print midElif9\n"
    "  print midFound9\n"
    "  print midBoxArity9\n"
    "  print topSum9\n"
    "  print topModOk9\n"
    "  print mkPoint9\n"
    "  print freshNine9\n"
    "  print lifted9\n"
    "  print mkBoxVal9\n"
)

S9_ORACLE_EXPECTED = ["(40,2)", "42", "60", "63", "1", "1",
                      "42", "1", "MkPoint9 3 4", "9", "MkPoint9 5 6", "8"]

# The conservatism witnesses: the oracle compiles and runs these
# (exit 0, print 7 twice) while every gate layer refuses them
# (CatRunIO). The splice payloads match the unit-level refusal shapes
# exactly (LitE-wrapped, so the oracle accepts them as Q Exp).
S9_FIN_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S9Fin9 (finNot9, finAnd9) where\n"
    "import Language.Haskell.TH\n"
    "#define A9 1\n"
    "#define B9 1\n"
    "#if !defined(SKIP9)\n"
    "finNot9 :: Int\n"
    "finNot9 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\n"
    "finNot9 = 0\n"
    "#endif\n"
    "#if A9 && B9\n"
    "finAnd9 :: Int\n"
    "finAnd9 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\n"
    "finAnd9 = 0\n"
    "#endif\n"
)

S9_FIN_MAIN_HS = (
    "module Main where\n"
    "import S9Fin9 (finNot9, finAnd9)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print finNot9\n"
    "  print finAnd9\n"
)


class NativeOracleThCpp9(unittest.TestCase):
    """Positive (+): Slice 9 staged chains run natively under -XCPP.

    A three-module Lib9 -> Mid9 -> Top9 chain re-stages an imported
    ``Code Q`` quote twice, feeds typed quotes from function-like
    macros, reifies across module boundaries, and picks ``&&`` /
    ``!defined`` / ``#elif`` / ``MIN_VERSION`` branches from a shared
    header. Everything compiles and runs natively with byte-exact
    stdout. No mocks, no stubs: the real pinned GHC expands the real
    ``HsSyn`` splices after its own CPP.
    """

    def test_real_th_cpp_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice9-oracle-") as tmp:
            work = Path(tmp)
            (work / "S9Lib9.hs").write_text(S9_LIB_HS, encoding="utf-8")
            (work / "S9Mid9.hs").write_text(S9_MID_HS, encoding="utf-8")
            (work / "S9Top9.hs").write_text(S9_TOP_HS, encoding="utf-8")
            (work / "s9vers9.h").write_text(S9_DEFS_H, encoding="utf-8")
            (work / "Main.hs").write_text(S9_MAIN_HS, encoding="utf-8")
            binary = work / "th-cpp-oracle9"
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
        self.assertEqual(run.stdout.splitlines(), S9_ORACLE_EXPECTED,
                         "native TH+CPP output mismatch")

    def test_oracle_accepts_guards_gate_refuses(self) -> None:
        """Negative-oracle leg: the oracle compiles and runs the
        ``!defined``- and ``&&``-active ``runIO`` shapes (gate
        conservatism, not oracle breakage)."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice9-fin-oracle-") as tmp:
            work = Path(tmp)
            (work / "S9Fin9.hs").write_text(S9_FIN_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S9_FIN_MAIN_HS, encoding="utf-8")
            binary = work / "fin-oracle9"
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "oracle must compile the refused shapes:\\n"
                             + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "oracle refusal-witness run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), ["7", "7"],
                         "oracle refusal-witness output mismatch")


class FrontendExportThCpp9(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 9 fixtures to JSTG.

    Runs the built ``ghc-jvm-frontend`` (the pinned-GHC oracle export)
    over the same native-oracle fixtures and asserts every module
    yields a ``.jstg.json`` document. Skips loudly when the frontend
    binary is absent (``make frontend`` provides it).
    """

    def test_frontend_exports_th_cpp_fixtures_to_jstg(self) -> None:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice9-export-") as tmp:
            work = Path(tmp)
            (work / "S9Lib9.hs").write_text(S9_LIB_HS, encoding="utf-8")
            (work / "S9Mid9.hs").write_text(S9_MID_HS, encoding="utf-8")
            (work / "S9Top9.hs").write_text(S9_TOP_HS, encoding="utf-8")
            (work / "s9vers9.h").write_text(S9_DEFS_H, encoding="utf-8")
            (work / "S9Main9.hs").write_text(
                S9_MAIN_HS.replace("module Main where", "module S9Main9 where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XTemplateHaskell", "S9Main9.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S9Lib9", "S9Mid9", "S9Top9", "S9Main9"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint9(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice9", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 8 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 9 findings can remain.
        # The native-hs AST gate is excluded: its pre-existing
        # catch-all branches predate Slice 9 and are covered by that
        # package's own gates; the strict typecheck below covers the
        # Slice 9 rows instead.
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))

    def test_ast_gate_compiles_strict(self) -> None:
        """The Slice 9 AST-gate rows stay warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST gate compile deferred")
        self.assertTrue(AST_GATE.is_file(), "AST gate module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice9-gate-") as tmp:
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-fno-code", "--make",
                    "PureThImpurityGate.hs", "-outputdir", tmp,
                ],
                cwd=str(ROOT / "native-hs/pure-th"),
                capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict AST gate typecheck failed:\n" + proc.stderr[-4000:])

    def test_ast_gate_keeps_chain_vocabulary_pure(self) -> None:
        """The AST gate bans effects, never the Slice 9 chain vocabulary."""
        gate = AST_GATE.read_text(encoding="utf-8")
        for name in ("Quote", "Code", "liftCode", "unTypeQ", "reifyModule", "TExp"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure " + name)
        for name in ("mkName", "newName", "qNewName", "lookupTypeName",
                     "lookupValueName", "reifyType", "reifyRoles"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure " + name)


if __name__ == "__main__":
    unittest.main()


