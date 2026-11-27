# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 10: #error/#warning, variadic macros, quoted AST.

Advances the Slice 9 gate (function-like macros, elif chains, staged
reification) toward real Stackage 9.14 packages in the three
directions those packages actually use:

* ``#error`` / ``#warning`` diagnostics: an ``#error`` on a live
  branch fails closed under ``CatCppError`` (the oracle rejects the
  build), while an ``#error`` / ``#warning`` inside a skipped ``#if
  0`` or unselected ``#elif`` arm stays inert. A live ``#warning``
  never refuses -- the oracle compiles past it -- but its message is
  observed in source order for the deterministic ``--pure-th-log``
  rendering.
* Variadic macros: ``#define DBG(fmt, ...)`` calls expand with the
  fixed arguments substituted verbatim and the trailing arguments
  joined with a single comma into ``__VA_ARGS__``, in live content
  lines and inside ``#if`` / ``#elif`` expressions, exactly as the
  pinned 9.14 oracle's preprocessor leaves them (``SHOW(9)`` expands
  to ``9, ## `` and ``SHOW(8, 7)`` to ``8, ##  7``: token pasting
  ``##`` stays verbatim). An arity shortfall or an unterminated call
  stays verbatim, so a bad call can only refuse, never pass.
* Quoted AST shapes: ``AppTypeE`` (explicit type applications),
  ``ConE`` / ``RecUpdE``, ``NormalC`` / ``RecC`` / ``InfixC``,
  ``FieldExp``, and the ``Lift`` / ``DeriveLift`` / ``lift``
  vocabulary name the quotation shapes ``deriveLift``-style
  cross-module quotes chain with (a ``Lift``-derived record lifted
  from an imported module and reified across the boundary);
  ``pureQuoteReify`` names the exact set (older vocabulary lists are
  untouched). Only a banned token refuses; host isolation is
  unchanged (no ``iserv``, no subprocess, no socket).

Regression: Slice 9 mishandled every Slice 10 shape below. The
argument-dropping variadic macro (``K10``) and the variadic-fed
``#if`` guard (``VIF10(20) == 20``) hid pure branches behind the
unknown-as-0 reading, so Slice 9 refused splices the oracle compiles
(the exact reproducers ``K10_DROP_BAD`` and ``VIF10_BAD`` now pass at
the unit, threaded, and driver layers). Conversely an active
``#error`` stayed invisible under Slice 9 (directive lines are
dropped), so Slice 9 passed a splice the oracle rejects (the exact
reproducer ``ERR10_ACTIVE_BAD`` now refuses at all three layers while
the oracle build fails on the same diagnostic).

Positive (+): ``AppTypeE`` / constructor / record / ``Lift`` quotes,
``TypeApplications`` use-sites, pure variadic and bare-variadic
calls, argument-dropping variadic macros, variadic-fed ``#if`` /
``#elif`` guards, empty ``__VA_ARGS__`` spells, shortfall-stays-pure
shapes, live ``#warning`` (passes and logs), dead ``#error`` /
``#warning`` (inert), header-fed variadic calls, and the multi-stage
``Code Q`` chain pass on both sides with no subprocess, no socket,
and no ``iserv``; cache keys stay deterministic, join-insensitive,
order-insensitive, and variadic-aware, checked against the
independent Python oracle (``expected_key_full``); the same shapes
execute for real under the pinned 9.14 oracle
(``S10_ORACLE_EXPECTED``, byte-exact), including a three-module Lib10
-> Mid10 -> Top10 staged chain that re-stages an imported ``Code Q``
quote, reifies ``RecC`` / ``NormalC`` across the module boundary,
lifts a ``Lift``-derived record, instantiates ``AppTypeE``, and
picks ``&&`` / ``!defined`` / ``#elif`` / ``MIN_VERSION`` branches
from a shared header; the oracle rejects the active-``#error``
witness with the same diagnostic the gate refuses, compiles the
``#warning`` witness with the same message the gate logs, and runs
the variadic-fed ``runIO`` witnesses (exit 0, print ``7`` twice);
the real frontend exports every fixture module to JSTG; and a
header-fed variadic-macro program additionally runs on the JVM when
installed pipeline resources are present.

Negative (-): active ``#error`` (plain, ``#if``-selected, and
``#elif``-selected, including an ``#error``-beats-``runIO`` shape
pinning refusal precedence), variadic-fed ``runIO``
(``APPLY10(runIO, ...)``, ``LOG10(runIO ...)``), impure variadic
bodies (``EVIL10``), variadic-decided ``#if``-active ``runIO``, and
the carry-over finalizer / empty-splice / unknown-quasiquoter shapes
fail closed deterministically (Haskell ``Left PhaseHookRefusal``;
Java ``HookRefusal``; end-to-end pipeline ``REFUSED`` with exit 3
and no published artifact), every refusal attributed with
``(no iserv)``.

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

# (label, module name, source): pure Slice 10 shapes, all must pass the
# header-blind unit verdict on both sides. The header-fed and
# variadic-guard rows pass here because every branch that stays live
# is pure; the threaded legs below pin that the threaded verdict
# agrees with the oracle once the header defines arrive.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper10",
     "module Helper10 where\nmkTwo10 :: Int\nmkTwo10 = 1 + 2\n"),
    ("chain-quote", "ChainQuote10",
     "module ChainQuote10 where\nimport Language.Haskell.TH\n"
     "pair10 = $$( [|| (40 + 2, 1) ||] )\n"
     "val10 = $(unTypeQ [|| 7 ||])\n"),
    ("chain-reify-module", "ChainReify10",
     "module ChainReify10 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Module(..), PkgName(..), ModName(..))\n"
     "modOk10 = $(do { _ <- reifyModule\n"
     "  (Module (PkgName \"main\") (ModName \"ChainReify10\"))\n"
     "  ; litE (integerL 1) })\n"
     "found10 = $(do { mn <- lookupTypeName \"Box10\"\n"
     "  ; case mn of { Just _ -> litE (integerL 1)\n"
     "  ; Nothing -> litE (integerL 0) } })\n"
     "code10 :: Code Q Int\ncode10 = [|| 10 ||]\n"),
    ("chain-liftcode", "ChainLift10",
     "module ChainLift10 where\nimport Language.Haskell.TH\n"
     "seven10 :: Int\nseven10 = $(unTypeQ (liftCode (pure 7)))\n"
     "tee10 :: TExp Int\ntee10 = [|| 10 ||]\nval10 = $$(tee10)\n"),
    ("quote-appty", "AppTy10",
     "module AppTy10 where\nimport Language.Haskell.TH\n"
     "appTy10 :: Int -> Int\n"
     "appTy10 = $(return (AppTypeE (VarE 'id) (ConT ''Int)))\n"),
    ("quote-con", "ConQuo10",
     "module ConQuo10 where\nimport Language.Haskell.TH\n"
     "mkCon10 = $(return (AppE (AppE (ConE (mkName \"MkCon10\")) "
     "(LitE (IntegerL 1))) (LitE (IntegerL 2))))\n"),
    ("quote-record-reify", "RecReify10",
     "module RecReify10 where\nimport Language.Haskell.TH\n"
     "nFields10 = $(do { mn <- lookupTypeName \"Point10\"\n"
     "  ; case mn of { Just n -> do { info <- reify n\n"
     "  ; case info of { TyConI (DataD _ _ _ _ [RecC _ fs] _) -> "
     "litE (integerL (fromIntegral (length fs)))\n"
     "  ; _ -> litE (integerL 0) } }\n"
     "  ; Nothing -> litE (integerL (-1)) } })\n"),
    ("quote-record-update", "RecUpd10",
     "module RecUpd10 where\nimport Language.Haskell.TH\n"
     "bumped10 = $(return (RecUpdE (VarE (mkName \"basePoint10\")) "
     "[(mkName \"px10\", LitE (IntegerL 9))]))\n"),
    ("quote-lift", "LiftQuo10",
     "module LiftQuo10 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Lift(..))\n"
     "lifted10 = $(do { e <- lift (MkPoint10 5 6); return e })\n"),
    ("quote-ta-use", "TaUse10",
     "{-# LANGUAGE TypeApplications #-}\n"
     "module TaUse10 where\nimport Language.Haskell.TH\n"
     "useTA10 = show (id @Int 41)\n"
     "val10 = $(litE (integerL 1))\n"),
    ("cpp-var-pure", "VarPure10",
     "module VarPure10 where\nimport Language.Haskell.TH\n"
     "#define DBG10(fmt, ...) fmt\nval10 = $(DBG10(litE (integerL 1)))\n"),
    ("cpp-var-vaargs", "VarVa10",
     "module VarVa10 where\nimport Language.Haskell.TH\n"
     "#define LOG10(...) __VA_ARGS__\nval10 = $(LOG10(litE (integerL 2)))\n"),
    ("cpp-var-drop", "VarDrop10",
     "module VarDrop10 where\nimport Language.Haskell.TH\n"
     "#define K10(x, ...) 42\nval10 = $(K10(runIO (return (LitE (IntegerL 7))), extra))\n"),
    ("cpp-var-empty", "VarEmpty10",
     "module VarEmpty10 where\nimport Language.Haskell.TH\n"
     "#define SHOW10(a, ...) a\nval10 = $(SHOW10(litE (integerL 3)))\n"),
    ("cpp-var-if", "VarIf10",
     "module VarIf10 where\nimport Language.Haskell.TH\n"
     "#define VIF10(x, ...) ((x) + 0)\n"
     "#if VIF10(20) == 20\ngood10 = $(litE (integerL 1))\n"
     "#else\nbad10 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-var-elif", "VarElif10",
     "module VarElif10 where\nimport Language.Haskell.TH\n"
     "#define VIF10(x, ...) ((x) + (x))\n"
     "#if 0\na10 = $(litE (integerL 1))\n"
     "#elif VIF10(20) == 40\ngood10 = $(litE (integerL 2))\n"
     "#else\nbad10 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-warn-active", "WarnActive10",
     "module WarnActive10 where\nimport Language.Haskell.TH\n"
     "#warning active warning ten\nval10 = $(litE (integerL 1))\n"),
    ("cpp-error-dead", "ErrorDead10",
     "module ErrorDead10 where\nimport Language.Haskell.TH\n"
     "#if 0\n#error dead error ten\n#endif\nval10 = $(litE (integerL 1))\n"),
    ("cpp-error-elif-dead", "ErrorElifDead10",
     "module ErrorElifDead10 where\nimport Language.Haskell.TH\n"
     "#define USE10 1\n"
     "#if USE10\ngood10 = $(litE (integerL 1))\n"
     "#elif USE10\n#error elif error ten\n"
     "#else\nbad10 = $(litE (integerL 2))\n#endif\n"),
    ("cpp-warn-dead", "WarnDead10",
     "module WarnDead10 where\nimport Language.Haskell.TH\n"
     "#if 0\n#warning dead warning ten\n#endif\nval10 = $(litE (integerL 3))\n"),
    ("cpp-header-var-pure10", "HeaderVarPure10",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module HeaderVarPure10 where\nimport Language.Haskell.TH\n"
     "#include \"vers10.h\"\n"
     "#if HEADER_VAR10\nval10 = $(litE (integerL 52))\n"
     "#else\nval10 = $(litE (integerL 53))\n#endif\n"),
    ("cpp-var-shortfall-pure", "VarShort10",
     "module VarShort10 where\nimport Language.Haskell.TH\n"
     "#define PAIR10(a, b, ...) (a)\nval10 = $(PAIR10(litE (integerL 1)))\n"),
]

# (label, module name, source, banned token, category): Slice 10
# impure shapes, all refused at the header-blind unit level. The
# first three rows are the Slice 10 regression in the fail-closed
# direction: Slice 9 dropped directive lines, so an active ``#error``
# passed a splice the oracle rejects (``ERR10_ACTIVE_BAD`` now
# refuses at the unit, threaded, and driver layers). The
# ``bad-error-beats-runio`` row pins refusal precedence: a live
# ``#error`` wins over a live banned token.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-error-active", "BadErrorActive10",
     "module BadErrorActive10 where\nimport Language.Haskell.TH\n"
     "#if 1\n#error active error ten\n#endif\nbad10 = $(litE (integerL 1))\n",
     "error", "CatCppError"),
    ("bad-error-plain", "BadErrorPlain10",
     "module BadErrorPlain10 where\nimport Language.Haskell.TH\n"
     "#error plain error ten\nbad10 = $(litE (integerL 1))\n",
     "error", "CatCppError"),
    ("bad-error-elif", "BadErrorElif10",
     "module BadErrorElif10 where\nimport Language.Haskell.TH\n"
     "#define U10 1\n"
     "#if 0\ngood10 = $(litE (integerL 2))\n"
     "#elif U10\n#error elif error ten\ngood10b = $(litE (integerL 4))\n"
     "#else\nbad10 = $(litE (integerL 3))\n#endif\n",
     "error", "CatCppError"),
    ("bad-error-beats-runio", "BadErrorBeats10",
     "module BadErrorBeats10 where\nimport Language.Haskell.TH\n"
     "#error first error ten\nbad10 = $(runIO (return (LitE (IntegerL 7))))\n",
     "error", "CatCppError"),
    ("bad-var-apply-runio", "BadVarApply10",
     "module BadVarApply10 where\nimport Language.Haskell.TH\n"
     "#define APPLY10(f, ...) f __VA_ARGS__\n"
     "val10 = $(APPLY10(runIO, return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-var-va-runio", "BadVarVa10",
     "module BadVarVa10 where\nimport Language.Haskell.TH\n"
     "#define LOG10(...) __VA_ARGS__\n"
     "val10 = $(LOG10(runIO (return (LitE (IntegerL 7)))))\n",
     "runIO", "CatRunIO"),
    ("bad-var-body-runio", "BadVarBody10",
     "module BadVarBody10 where\nimport Language.Haskell.TH\n"
     "#define EVIL10(fmt, ...) runIO fmt\n"
     "val10 = $(EVIL10(return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-var-if-runio", "BadVarIf10",
     "module BadVarIf10 where\nimport Language.Haskell.TH\n"
     "#define VIF10(x, ...) ((x) + 0)\n"
     "#if VIF10(20) == 20\nbad10 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood10 = $(litE (integerL 1))\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-finalizer-carry", "BadFinCarry10",
     "module BadFinCarry10 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Quasi(..))\n"
     "setup = $(do { qAddModFinalizer (return ())\n"
     "  ; litE (integerL 1) })\n",
     "qAddModFinalizer", "CatRunIO"),
    ("bad-empty-splice", "BadEmpty10",
     "module BadEmpty10 where\nx = $( )\n",
     "empty splice", "CatRunIO"),
    ("bad-unknown-qq", "BadUnknownQq10",
     "module BadUnknownQq10 where\nq = [evil10|select 1|]\n",
     "quasiquoter evil10", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The Slice 10 regression reproducers. Slice 9 refused the first two
# (the argument-dropping variadic macro kept its verbatim argument
# visible, and the variadic-fed guard stayed undecided under the
# unknown-as-0 reading, so the pure branch hid behind a live impure
# branch); Slice 10 passes both exactly as the oracle compiles them.
# Slice 9 passed the third (directive lines are dropped, hiding the
# diagnostic the oracle rejects with); Slice 10 refuses it. The
# fourth is the stability pin: a skipped ``#error`` stays inert on
# both sides, exactly as the oracle ignores it.
K10_DROP_BAD = (
    "module VarDrop10 where\nimport Language.Haskell.TH\n"
    "#define K10(x, ...) 42\nval10 = $(K10(runIO (return (LitE (IntegerL 7))), extra))\n"
)
VIF10_BAD = (
    "module VarIf10 where\nimport Language.Haskell.TH\n"
    "#define VIF10(x, ...) ((x) + 0)\n"
    "#if VIF10(20) == 20\ngood10 = $(litE (integerL 1))\n"
    "#else\nbad10 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
ERR10_ACTIVE_BAD = (
    "module BadErrorActive10 where\nimport Language.Haskell.TH\n"
    "#if 1\n#error active error ten\n#endif\nbad10 = $(litE (integerL 1))\n"
)
ERR10_DEAD_PASS = (
    "module ErrorDead10 where\nimport Language.Haskell.TH\n"
    "#if 0\n#error dead error ten\n#endif\nval10 = $(litE (integerL 1))\n"
)

# The threaded header: a variadic arithmetic macro, a bare feature
# flag, and Cabal-shaped version macros, folded into the includer
# environment by ``threadHeaderDefinesFull`` on both sides.
HDR10_TEXT = (
    "#define VDBG10(fmt, ...) fmt\n"
    "#define USE_FEAT10 1\n"
    "#define VERSION_acme10 \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme10(major1,major2,minor) 1\n"
)

# Threaded fixtures: the verdict flips once the header defines
# arrive (header-blind in parentheses).
THREAD_VAR_IF = (
    "#if VDBG10(20) == 20\n"
    "good = $(litE (integerL 1))\n"
    "#else\nbad = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
THREAD_AND_IF10 = (
    "#if USE_FEAT10 && !defined(SKIP10)\n"
    "good = $(litE (integerL 2))\n"
    "#else\nbad = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)

# The paste probes: ``__VA_ARGS__`` substitutes verbatim with ``##``
# left untouched, exactly as the oracle's preprocessor leaves them.
SHOW10_EMPTY_SHAPE = (
    "#define SHOW10(a, ...) a, ## __VA_ARGS__\n"
    "module ShowEmpty10 where\n"
    "val = (SHOW10(9))\n"
)
SHOW10_FULL_SHAPE = (
    "#define SHOW10(a, ...) a, ## __VA_ARGS__\n"
    "module ShowFull10 where\n"
    "val = (SHOW10(8, 7))\n"
)
# The shortfall probe: fewer arguments than fixed parameters stays
# verbatim (and pure here), so it can only refuse when it names an
# effect and never hide one.
SHORTFALL10_SHAPE = (
    "#define PAIR10(a, b, ...) (a)\nmodule ShortFall10 where\n"
    "val = $(PAIR10(litE (integerL 1)))\n"
)
# The two-warning probe: live warnings render in source order.
WARN10_TWO_SRC = (
    "#warning first warn ten\n#warning second warn ten\n"
    "module WarnTwo10 where\nval = $(litE (integerL 1))\n"
)
WARN10_DEAD_SRC = (
    "#if 0\n#warning dead warn ten\n#endif\n"
    "module WarnDead10 where\nval = $(litE (integerL 3))\n"
)

# Key photons: a directive-free source with the exact rendering
# checked against the independent Python oracle (``expected_key``),
# and a variadic-macro source whose key must equal the key of its
# joined spelling (join-insensitivity of the cache path, checked
# hook-against-hook) and agree with the variadic-aware oracle
# (``expected_key_full``).
KEY_PLAIN_MOD = "KeyMod10"
KEY_PLAIN_SRC = "module KeyMod10 where\nval = $(litE (integerL 1))"
KEY_VAR_MOD = "VarKey10"
KEY_VAR_SRC = (
    "#define VDBG10(fmt, ...) \\\n fmt\n"
    "module VarKey10 where\nval = VDBG10(40, 2)\n"
)
KEY_VAR_JOINED = (
    "#define VDBG10(fmt, ...)  fmt\n"
    "module VarKey10 where\nval = 40\n"
)
KEY_VAR_ENV: list[tuple[str, tuple[list[str], str]]] = [
    ("VDBG10", (["fmt", "..."], "fmt")),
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
        "-- Discriminator for Slice 10, generated into scratch; never committed.",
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
    for const in ("K10_DROP_BAD", "VIF10_BAD", "ERR10_ACTIVE_BAD",
                  "ERR10_DEAD_PASS"):
        lines.append(_hs_id(const.lower()) + " :: String")
    lines.append("k10_drop_bad = " + '"' + _hs_escape(K10_DROP_BAD) + '"')
    lines.append("vif10_bad = " + '"' + _hs_escape(VIF10_BAD) + '"')
    lines.append("err10_active_bad = " + '"' + _hs_escape(ERR10_ACTIVE_BAD) + '"')
    lines.append("err10_dead_pass = " + '"' + _hs_escape(ERR10_DEAD_PASS) + '"')
    lines.append("hdr10 :: String")
    lines.append("hdr10 = " + '"' + _hs_escape(HDR10_TEXT) + '"')
    lines.append("thread_var_if :: String")
    lines.append("thread_var_if = " + '"' + _hs_escape(THREAD_VAR_IF) + '"')
    lines.append("thread_and_if10 :: String")
    lines.append("thread_and_if10 = " + '"' + _hs_escape(THREAD_AND_IF10) + '"')
    lines.append("show10_empty_shape :: String")
    lines.append("show10_empty_shape = " + '"' + _hs_escape(SHOW10_EMPTY_SHAPE) + '"')
    lines.append("show10_full_shape :: String")
    lines.append("show10_full_shape = " + '"' + _hs_escape(SHOW10_FULL_SHAPE) + '"')
    lines.append("shortfall10_shape :: String")
    lines.append("shortfall10_shape = " + '"' + _hs_escape(SHORTFALL10_SHAPE) + '"')
    lines.append("warn10_two_src :: String")
    lines.append("warn10_two_src = " + '"' + _hs_escape(WARN10_TWO_SRC) + '"')
    lines.append("warn10_dead_src :: String")
    lines.append("warn10_dead_src = " + '"' + _hs_escape(WARN10_DEAD_SRC) + '"')
    lines.append("key_plain_src :: String")
    lines.append("key_plain_src = " + '"' + _hs_escape(KEY_PLAIN_SRC) + '"')
    lines.append("key_var_src :: String")
    lines.append("key_var_src = " + '"' + _hs_escape(KEY_VAR_SRC) + '"')
    lines.append("key_var_joined :: String")
    lines.append("key_var_joined = " + '"' + _hs_escape(KEY_VAR_JOINED) + '"')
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
        "keyVarName :: String",
        "keyVarName = \"VDBG10\"",
        "keyVarDef :: ([String], String)",
        "keyVarDef = ([\"fmt\", \"...\"], \"fmt\")",
        "",
        "main :: IO ()",
        "main = do",
        "  check \"noop splice slot identity\"",
        "    (fphSplicePureTh noopFrontendPhaseHooks \"M\" \"src\" == Right \"src\")",
        "  check \"hook record marker-free identity\"",
        "    (fphSplicePureTh pureThSpliceHooks \"Helper10\" src_helper_free",
        "      == Right src_helper_free)",
        "  check \"chained noop identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper10\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"quote vocabulary named\"",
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
        "  check \"variadic marker\"",
        "    (isVariadicParams [\"fmt\", \"...\"] && not (isVariadicParams [\"x\"]))",
        "  check \"parseFuncDefine accepts variadic\"",
        "    (parseFuncDefine \"DBG(fmt, ...) body\" == Just (\"DBG\", [\"fmt\", \"...\"], \"body\"))",
        "  check \"parseFuncDefine accepts bare variadic\"",
        "    (parseFuncDefine \"LOG(...) body\" == Just (\"LOG\", [\"...\"], \"body\"))",
        "  check \"parseFuncDefine rejects misplaced ellipsis\"",
        "    (parseFuncDefine \"F(..., x) b\" == Nothing)",
        "  check \"regression: K-drop passes\"",
        "    (findImpurity k10_drop_bad == Nothing)",
        "  check \"regression: var-if passes\"",
        "    (findImpurity vif10_bad == Nothing)",
        "  check \"regression: active error refuses\"",
        "    (case findImpurity err10_active_bad of",
        "      Just hit -> hitCategory hit == \"CatCppError\" && hitSymbol hit == \"error\"",
        "      Nothing -> False)",
        "  check \"stability: dead error stays inert\"",
        "    (findImpurity err10_dead_pass == Nothing)",
        "  check \"error beats runIO\"",
        "    (case findImpurity src_bad_error_beats_runio of",
        "      Just hit -> hitCategory hit == \"CatCppError\" && hitSymbol hit == \"error\"",
        "      Nothing -> False)",
        "  check \"warnings observed in source order\"",
        "    (cppWarningsOf [] [] warn10_two_src == [\"first warn ten\", \"second warn ten\"])",
        "  check \"dead warning stays inert\"",
        "    (cppWarningsOf [] [] warn10_dead_src == [])",
        "  check \"pure-th-log renders deterministically\"",
        "    (formatPureThLog \"M10\" [\"b warn ten\", \"a warn ten\"]",
        "      == [\"pure-th-log M10 warning: b warn ten\",",
        "        \"pure-th-log M10 warning: a warn ten\"])",
        "  check \"paste with empty varargs stays verbatim\"",
        "    (\"val = (9, ## )\" `isIn` expandCppForGate [] show10_empty_shape)",
        "  check \"paste with full varargs stays verbatim\"",
        "    (\"val = (8, ##  7)\" `isIn` expandCppForGate [] show10_full_shape)",
        "  check \"shortfall stays verbatim and pure\"",
        "    (findImpurity shortfall10_shape == Nothing",
        "      && \"PAIR10(litE\" `isIn` expandCppForGate [] shortfall10_shape)",
        "  let (threadedEnv, threadedFuncs) = threadHeaderDefinesFull [] [] [hdr10]",
        "  check \"header threads VDBG10\"",
        "    ((\"VDBG10\", ([\"fmt\", \"...\"], \"fmt\")) `elem` threadedFuncs)",
        "  check \"var-if threaded passes pure branch\"",
        "    (findImpurityWithFullEnv threadedEnv threadedFuncs thread_var_if == Nothing)",
        "  check \"var-if header-blind still refuses\"",
        "    (case findImpurity thread_var_if of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"and-if threaded passes pure branch\"",
        "    (findImpurityWithFullEnv threadedEnv threadedFuncs thread_and_if10 == Nothing)",
        "  check \"and-if header-blind still refuses\"",
        "    (case findImpurity thread_and_if10 of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"key deterministic\"",
        "    (unitCacheKeyFull \"M\" [] [] key_var_src",
        "      == unitCacheKeyFull \"M\" [] [] key_var_src)",
        "  check \"key join-insensitive\"",
        "    (unitCacheKeyFull \"" + KEY_VAR_MOD + "\" [] [] key_var_src",
        "      == unitCacheKeyFull \"" + KEY_VAR_MOD + "\" [] [] key_var_joined)",
        "  check \"key normalizes define order\"",
        "    (unitCacheKeyFull \"M\" [(\"B\", Just \"2\"), (\"A\", Just \"1\")]",
        "      [(keyVarName, keyVarDef)] key_var_src",
        "      == unitCacheKeyFull \"M\" [(\"A\", Just \"1\"), (\"B\", Just \"2\")]",
        "      [(keyVarName, keyVarDef)] key_var_src)",
        "  check \"key strips trailing newlines\"",
        "    (unitCacheKeyFull \"M\" [] [] key_plain_src",
        "      == unitCacheKeyFull \"M\" [] [] (key_plain_src ++ \"\\n\\n\"))",
        "  check \"key covers gate text\"",
        "    (unitCacheKeyFull \"M\" [] [] key_plain_src",
        "      /= unitCacheKeyFull \"M\" [] [] key_var_src)",
        "  check \"key sees func bodies\"",
        "    (unitCacheKeyFull \"M\" [] [(keyVarName, keyVarDef)] key_plain_src",
        "      /= unitCacheKeyFull \"M\" [] [(keyVarName, ([\"fmt\", \"...\"], \"arg\"))] key_plain_src)",
        "  putStrLn (\"KEY plain \" ++ escapeKey (unitCacheKey \""
        + KEY_PLAIN_MOD + "\" [] key_plain_src))",
        "  putStrLn (\"KEY var \" ++ escapeKey (unitCacheKeyFull \""
        + KEY_VAR_MOD + "\" [] [(keyVarName, keyVarDef)] key_var_src))",
        "  putStrLn (\"KEY joined \" ++ escapeKey (unitCacheKeyFull \""
        + KEY_VAR_MOD + "\" [] [(keyVarName, keyVarDef)] key_var_joined))",
        "  putStrLn \"regression: Slice 9 gap shapes refused at unit level\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 10 diagnostics, variadics, and quoted AST pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: error and variadic-fed shapes fail closed\"")
    lines.append("  putStrLn \"Slice10SpliceCheck: all legs green\"")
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


class HaskellSlice10Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 10 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-obj-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-check-") as tmp:
            check_src = Path(tmp) / "Slice10SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice10-splice-check"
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
            "regression: Slice 9 gap shapes refused at unit level",
            "positive: Slice 10 diagnostics, variadics, and quoted AST pass deterministically",
            "negative: error and variadic-fed shapes fail closed",
            "Slice10SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Haskell plain key mismatch vs independent oracle")
        self.assertEqual(keys.get("var"), keys.get("joined"),
                         "Haskell var key must equal its joined spelling")
        self.assertIsNotNone(keys.get("var"), "missing var key photon")
        self.assertEqual(keys.get("var"),
                         _render_key_full_escaped(
                             KEY_VAR_MOD, [], KEY_VAR_ENV,
                             "#define VDBG10(fmt, ...)  fmt\n"
                             "module VarKey10 where\nval = 40"),
                         "Haskell var key mismatch vs independent oracle")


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
    k_drop = _java_escape(K10_DROP_BAD)
    vif_bad = _java_escape(VIF10_BAD)
    var_refuse = _java_escape(_src_of("bad-var-if-runio"))
    err_active = _java_escape(ERR10_ACTIVE_BAD)
    err_dead = _java_escape(ERR10_DEAD_PASS)
    hdr = _java_escape(HDR10_TEXT)
    thread_var = _java_escape(THREAD_VAR_IF)
    thread_and = _java_escape(THREAD_AND_IF10)
    show_empty = _java_escape(SHOW10_EMPTY_SHAPE)
    show_full = _java_escape(SHOW10_FULL_SHAPE)
    shortfall = _java_escape(SHORTFALL10_SHAPE)
    warn_two = _java_escape(WARN10_TWO_SRC)
    warn_dead = _java_escape(WARN10_DEAD_SRC)
    key_plain = _java_escape(KEY_PLAIN_SRC)
    key_var = _java_escape(KEY_VAR_SRC)
    key_joined = _java_escape(KEY_VAR_JOINED)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 10, generated into scratch; never committed.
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

/** Upstream error-diagnostic, variadic-macro, and quoted-AST check. */
public final class Slice10ThCppCheck {
  private Slice10ThCppCheck() {}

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
    slice10Extras(Path.of(args[0]));
    keyPhotons();
    threadedDriverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice10ThCppCheck: all legs green");
  }

  private static void slice10Extras(Path scratch) throws Exception {
    assertEquals(List.of("AppTypeE", "ConE", "RecUpdE", "NormalC",
        "RecC", "InfixC", "FieldExp", "Lift", "DeriveLift", "lift"),
        PureThPhaseHook.pureQuoteReifyForCheck(), "quote vocabulary named");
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
    assertTrue(PureThPhaseHook.isSandboxedDepPath("data/vals.txt"),
        "sandbox rule unchanged");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("/etc/passwd"),
        "absolute dep still escapes");
    assertTrue(PureThPhaseHook.isVariadicParams(List.of("fmt", "...")),
        "variadic marker recognized");
    assertTrue(!PureThPhaseHook.isVariadicParams(List.of("x")),
        "fixed list not variadic");
    String[] variadic = PureThPhaseHook.parseFuncDefine("DBG(fmt, ...) body");
    assertTrue(variadic != null && variadic[0].equals("DBG")
        && variadic[1].equals("fmt,...") && variadic[2].equals("body"),
        "variadic define parses");
    String[] bareVariadic = PureThPhaseHook.parseFuncDefine("LOG(...) body");
    assertTrue(bareVariadic != null && bareVariadic[0].equals("LOG")
        && bareVariadic[1].equals("...") && bareVariadic[2].equals("body"),
        "bare variadic define parses");
    assertTrue(PureThPhaseHook.parseFuncDefine("F(..., x) b") == null,
        "misplaced ellipsis stays defined-only");
    String kDrop = \"""" + k_drop + """\";
    assertTrue(PureThPhaseHook.findImpurity(kDrop).isEmpty(),
        "regression: K-drop passes");
    String vifBad = \"""" + vif_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(vifBad).isEmpty(),
        "regression: var-if passes");
    String errActive = \"""" + err_active + """\";
    assertTrue(PureThPhaseHook.findImpurity(errActive).isPresent(),
        "regression: active error refuses");
    assertEquals("CatCppError",
        PureThPhaseHook.findImpurity(errActive).get().category(), "error category");
    assertEquals("error",
        PureThPhaseHook.findImpurity(errActive).get().symbol(), "error symbol");
    String errDead = \"""" + err_dead + """\";
    assertTrue(PureThPhaseHook.findImpurity(errDead).isEmpty(),
        "stability: dead error stays inert");
    assertTrue(PureThPhaseHook.evaluateSource("WarnActive10",
        "#warning active warning ten\\nval = $(litE (integerL 1))\\n").isEmpty(),
        "live warning passes");
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    assertEquals(List.of("first warn ten", "second warn ten"),
        PureThPhaseHook.cppWarningsForCheck(empty, \"""" + warn_two + """\"),
        "warnings observed in source order");
    assertTrue(PureThPhaseHook.cppWarningsForCheck(empty, \"""" + warn_dead + """\").isEmpty(),
        "dead warning stays inert");
    assertEquals(
        List.of("pure-th-log M10 warning: b warn ten",
            "pure-th-log M10 warning: a warn ten"),
        PureThPhaseHook.formatPureThLogForCheck("M10",
            List.of("b warn ten", "a warn ten")),
        "pure-th-log renders deterministically");
    String showEmpty = \"""" + show_empty + """\";
    assertTrue(PureThPhaseHook.expandCppForGate(empty, showEmpty).contains("val = (9, ## )"),
        "paste with empty varargs stays verbatim");
    String showFull = \"""" + show_full + """\";
    assertTrue(PureThPhaseHook.expandCppForGate(empty, showFull).contains("val = (8, ##  7)"),
        "paste with full varargs stays verbatim");
    String shortfall = \"""" + shortfall + """\";
    assertTrue(PureThPhaseHook.findImpurity(shortfall).isEmpty(),
        "shortfall stays pure");
    assertTrue(PureThPhaseHook.expandCppForGate(empty, shortfall).contains("PAIR10(litE"),
        "shortfall stays verbatim");
    assertEquals(new BigInteger("14"),
        PureThPhaseHook.evalGateToks(
            PureThPhaseHook.lexGateExpr("2 + 3 * 4")),
        "compound evaluator respects C precedence");
    Path dir = scratch.resolve("threaded-hdr");
    Files.createDirectories(dir);
    Files.write(dir.resolve("vers10.h"), \"""" + hdr + """\"
        .getBytes(StandardCharsets.UTF_8));
    String threadVar = "#include \\"vers10.h\\"\\n" + \"""" + thread_var + """\";
    PureThPhaseHook.CppDefineEnv threaded =
        PureThPhaseHook.threadHeaderDefines(
            new PureThPhaseHook.CppDefineEnv(), dir, threadVar, List.of(dir));
    assertTrue(threaded.funcs.containsKey("VDBG10"), "header threads VDBG10");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threaded, threadVar).isEmpty(),
        "var-if threaded passes pure branch");
    assertTrue(PureThPhaseHook.findImpurity(threadVar).isPresent(),
        "var-if header-blind still refuses");
    String threadAnd = "#include \\"vers10.h\\"\\n" + \"""" + thread_and + """\";
    PureThPhaseHook.CppDefineEnv threadedAnd =
        PureThPhaseHook.threadHeaderDefines(
            new PureThPhaseHook.CppDefineEnv(), dir, threadAnd, List.of(dir));
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threadedAnd, threadAnd).isEmpty(),
        "and-if threaded passes pure branch");
    assertTrue(PureThPhaseHook.findImpurity(threadAnd).isPresent(),
        "and-if header-blind still refuses");
    System.out.println("slice10 vocabulary, threading, and matrix agree on both sides");
  }

  private static void keyPhotons() {
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    String plainSrc = \"""" + key_plain + """\";
    String varSrc = \"""" + key_var + """\";
    String joinedSrc = \"""" + key_joined + """\";
    String plain = PureThPhaseHook.unitCacheKey(\"""" + KEY_PLAIN_MOD + """\", empty, plainSrc);
    PureThPhaseHook.CppDefineEnv withVar = new PureThPhaseHook.CppDefineEnv();
    withVar.defineFunc("VDBG10", List.of("fmt", "..."), "fmt");
    String var = PureThPhaseHook.unitCacheKey(\"""" + KEY_VAR_MOD + """\", withVar, varSrc);
    String joined = PureThPhaseHook.unitCacheKey(\"""" + KEY_VAR_MOD + """\", withVar, joinedSrc);
    System.out.println("KEY plain " + escapeKey(plain));
    System.out.println("KEY var " + escapeKey(var));
    System.out.println("KEY joined " + escapeKey(joined));
    assertEquals(var, joined, "key join-insensitive across continuation spellings");
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc), "key deterministic");
    assertTrue(!plain.equals(PureThPhaseHook.unitCacheKey(
        "OtherMod10", empty, plainSrc)), "key separates units");
    PureThPhaseHook.CppDefineEnv ab = new PureThPhaseHook.CppDefineEnv();
    ab.defineObject("B", "2");
    ab.defineFunc("A", List.of("x"), "x");
    PureThPhaseHook.CppDefineEnv ba = new PureThPhaseHook.CppDefineEnv();
    ba.defineFunc("A", List.of("x"), "x");
    ba.defineObject("B", "2");
    assertEquals(PureThPhaseHook.unitCacheKey("M", ab, varSrc),
        PureThPhaseHook.unitCacheKey("M", ba, varSrc), "key normalizes define order");
    PureThPhaseHook.CppDefineEnv other = new PureThPhaseHook.CppDefineEnv();
    other.defineFunc("VDBG10", List.of("fmt", "..."), "arg");
    assertTrue(!PureThPhaseHook.unitCacheKey("M", withVar, plainSrc).equals(
        PureThPhaseHook.unitCacheKey("M", other, plainSrc)), "key sees func bodies");
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc + "\\n\\n"), "key strips newlines");
    assertTrue(!plain.equals(var), "key covers gate text");
    System.out.println("unit cache keys deterministic across modules and flag orders");
  }

  private static String escapeKey(String key) {
    return key.replace("\\0", "\\\\0").replace("\\n", "\\\\n");
  }

  private static void threadedDriverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("threaded");
    Files.createDirectories(dir);
    String errActive = \"""" + err_active + """\";
    String varRefuse = \"""" + var_refuse + """\";
    assertTrue(PureThPhaseHook.evaluateSource("BadErrorActive10", errActive).isPresent(),
        "header-blind unit verdict refuses the active #error");
    Files.write(dir.resolve("BadErrorActive10.hs"), errActive.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request direct = new SourceDriver.Request(
        "BadErrorActive10.hs",
        dir.toAbsolutePath(),
        dir.resolve("err-out.jar").toAbsolutePath(),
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
        "active #error REFUSED at the driver gate");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("BadErrorActive10"), "module named");
    assertTrue(refused.message().contains("CatCppError"), "category named");
    assertTrue(refused.message().contains("error"), "symbol named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("err-out.jar")), "no artifact");
    assertTrue(PureThPhaseHook.evaluateSource("BadVarIf10", varRefuse).isPresent(),
        "header-blind unit verdict refuses the var-if gap");
    Files.write(dir.resolve("BadVarIf10.hs"), varRefuse.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request varRequest = new SourceDriver.Request(
        "BadVarIf10.hs",
        dir.toAbsolutePath(),
        dir.resolve("var-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result varRefused =
        DriverPipeline.run(varRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, varRefused.status(),
        "var-if-active runIO REFUSED at the driver gate");
    assertEquals(3, varRefused.exitCode(), "refusal exit");
    assertTrue(varRefused.message().contains("BadVarIf10"), "module named");
    assertTrue(varRefused.message().contains("CatRunIO"), "category named");
    assertTrue(varRefused.message().contains("runIO"), "symbol named");
    assertTrue(varRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("var-out.jar")), "no artifact");
    Files.write(dir.resolve("BadErrorHelper10.hs"), errActive.getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("TopErr10.hs"),
        ("module TopErr10 where\\nimport BadErrorHelper10\\nvalTop = 1\\n")
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request via = new SourceDriver.Request(
        "TopErr10.hs",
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
        "helper #error REFUSED through the sibling walk");
    assertTrue(viaRefused.message().contains("via TopErr10"), "via attribution");
    assertTrue(viaRefused.message().contains("error"), "symbol named");
    System.out.println("E2E active #error and var-if REFUSED with direct and via attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-var-macro");
    Files.createDirectories(dir);
    Files.write(dir.resolve("defs10.h"),
        ("#define VDBL10(x, ...) ((x) + (x))\\n").getBytes(StandardCharsets.UTF_8));
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "{-# LANGUAGE TemplateHaskell #-}\\n"
        + "module Main where\\n"
        + "import Language.Haskell.TH\\n"
        + "#include \\"defs10.h\\"\\n"
        + "two :: Int\\n"
        + "two = $$(VDBL10(20))\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 2)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("var-macro-out.jar");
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
    System.out.println("FULL PIPELINE HEADER VAR MACRO ON JVM: 42");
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


class JavaSlice10Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 10 gate never spawns processes or sockets and stays opt-in."""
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
                      "pureChainQueries", "pureQuoteReify", "pureQuasiDirections",
                      "pureTopDecls",
                      "unitCacheKey",
                      "stripKeyNewlines", "isSandboxedDepPath", "stripSandboxedDeps",
                      "headerDefinesOf", "threadHeaderDefines",
                      "evaluateFileWithHeaders", "cppDirectiveWordsForCheck",
                      "pureFixityQueriesForCheck", "pureNameQueriesForCheck",
                      "pureChainQueriesForCheck", "pureQuoteReifyForCheck",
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
                      "MAX_SIBLING_FILES", "MAX_THREADED_HEADERS", "via ",
                      "qRunIO", "qAddModFinalizer", "qAddDependentFile",
                      "qAddTopDecls", "qReifyFixity", "qNewName",
                      "mkName", "newName", "lookupTypeName", "lookupValueName",
                      "reifyType", "reifyRoles", "MIN_VERSION_", "VERSION_",
                      "reifyModule", "liftCode", "unTypeQ",
                      "quoteExp", "quotePat", "no iserv",
                      "__VA_ARGS__", "CatCppError", "functionLike",
                      "AppTypeE", "RecC", "DeriveLift"):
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
        # Slice 10 cross-reference: the Java mirror points at the Note
        # that defines the error-diagnostic, variadic-macro, and
        # quoted-AST shapes in the Haskell hook (asserted in halves:
        # the doc wrapper reflows the long title).
        self.assertIn("See Note [PureTH Slice 10 error diagnostics,",
                      hook,
                      "Java mirror must reference the Slice 10 Note")
        self.assertIn("variadic macros, and quoted AST shapes]",
                      hook,
                      "Java mirror must name the Slice 10 Note")
        self.assertIn("Note [PureTH Slice 10 error diagnostics, variadic macros, and quoted AST shapes]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 10 Note")
        self.assertIn("pureQuoteReify",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 10 vocabulary")
        # All three layers refuse the active-#error shape under the
        # same category.
        self.assertIn('"qAddModFinalizer"',
                      AST_GATE.read_text(encoding="utf-8"),
                      "AST gate must ban the finalizer too")
        self.assertIn("CatRunIO", AST_GATE.read_text(encoding="utf-8"))

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 10 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice10ThCppCheck.java"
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
                 "ghcjvm.compiler.driver.Slice10ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Java plain key mismatch vs independent oracle")
        self.assertEqual(keys.get("var"), keys.get("joined"),
                         "Java var key must equal its joined spelling")
        self.assertIsNotNone(keys.get("var"), "missing var key photon")
        self.assertEqual(keys.get("var"),
                         _render_key_full_escaped(
                             KEY_VAR_MOD, [], KEY_VAR_ENV,
                             "#define VDBG10(fmt, ...)  fmt\n"
                             "module VarKey10 where\nval = 40"),
                         "Java var key mismatch vs independent oracle")
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice10 vocabulary, threading, and matrix agree on both sides",
            "unit cache keys deterministic across modules and flag orders",
            "E2E active #error and var-if REFUSED with direct and via attribution",
            "Slice10ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


# Real TH+CPP fixtures executed by the pinned 9.14 oracle (native leg)
# and exported by the real frontend. S10Lib10 declares a record and a
# parameterised box with derived ``Lift``, instantiates an explicit
# type application, and exports a staged ``Code Q`` quote; S10Mid10
# re-stages the imported quote (a nested typed splice), feeds typed
# quotes from variadic macros, reifies ``RecC`` / ``NormalC`` across
# the module boundary, lifts a ``Lift``-derived record, updates a
# record through ``RecUpdE``, uses a ``TypeApplications`` site, and
# picks ``&&`` / ``!defined`` / ``#elif`` / ``MIN_VERSION`` branches
# from the shared local header (a fictional ``acme10`` package, so
# the pinned toolchain's own ``VERSION_base`` macros never collide);
# S10Top10 stages the chain a third time and reifies the middle
# module. Every ``#if`` guard the gate decides differentially is
# mirrored here under the oracle's own CPP, and every printed value
# is byte-exact below.
S10_DEFS_H = (
    "#define USE_FEAT10 1\n"
    "#define VDBL10(x, ...) ((x) + (x))\n"
    "#define VERSION_acme10 \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme10(major1,major2,minor) 1\n"
)

S10_LIB_HS = (
    "{-# LANGUAGE DeriveLift #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S10Lib10 (Point10(..), Box10(..), basePoint10, pairQ10, appTy10, mkBoxVal10) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "data Point10 = MkPoint10 { px10 :: Int, py10 :: Int } deriving (Show, Lift)\n"
    "data Box10 a = MkBox10 a deriving (Show, Lift)\n"
    "basePoint10 :: Point10\n"
    "basePoint10 = MkPoint10 1 2\n"
    "pairQ10 :: Code Q (Int, Int)\n"
    "pairQ10 = [|| (40, 2) ||]\n"
    "appTy10 :: Int -> Int\n"
    "appTy10 = $(return (AppTypeE (VarE 'id) (ConT ''Int)))\n"
    "mkBoxVal10 :: Int\n"
    "mkBoxVal10 = 8\n"
)

S10_MID_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "{-# LANGUAGE TypeApplications #-}\n"
    "module S10Mid10 (midPair10, midDouble10, midFeat10, midElif10, nFields10, "
    "boxArity10, bumped10, lifted10, useTA10, midQ10) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "import S10Lib10 (Point10(..), Box10(..), basePoint10, pairQ10, appTy10)\n"
    "#define VDBL10M(x, ...) ((x) + (x))\n"
    "#include \"s10vers10.h\"\n"
    "midPair10 :: (Int, Int)\n"
    "midPair10 = $$(pairQ10)\n"
    "midDouble10 :: Int\n"
    "midDouble10 = $$( [|| VDBL10M(21) ||] )\n"
    "#if USE_FEAT10 && !defined(SKIP10)\n"
    "midFeat10 :: Int\n"
    "midFeat10 = $(litE (integerL 60))\n"
    "#else\n"
    "midFeat10 = $(litE (integerL 61))\n"
    "#endif\n"
    "#if 0\n"
    "midElif10 = $(litE (integerL 62))\n"
    "#elif VDBL10M(20) == 40\n"
    "midElif10 :: Int\n"
    "midElif10 = $(litE (integerL 63))\n"
    "#else\n"
    "midElif10 = $(litE (integerL 64))\n"
    "#endif\n"
    "nFields10 :: Int\n"
    "nFields10 = $(do { mn <- lookupTypeName \"Point10\"; "
    "case mn of { Just n -> do { info <- reify n; "
    "case info of { TyConI (DataD _ _ _ _ [RecC _ fs] _) -> "
    "litE (integerL (fromIntegral (length fs))); _ -> litE (integerL 0) } }; "
    "Nothing -> litE (integerL (-1)) } })\n"
    "boxArity10 :: Int\n"
    "boxArity10 = $(do { mn <- lookupTypeName \"Box10\"; "
    "case mn of { Just n -> do { info <- reify n; "
    "case info of { TyConI (DataD _ _ _ _ [NormalC _ [(_, _)]] _) -> "
    "litE (integerL 1); _ -> litE (integerL 0) } }; "
    "Nothing -> litE (integerL (-1)) } })\n"
    "bumped10 :: Point10\n"
    "bumped10 = $(return (RecUpdE (VarE (mkName \"basePoint10\")) "
    "[(mkName \"px10\", LitE (IntegerL 9))]))\n"
    "lifted10 :: Point10\n"
    "lifted10 = $(do { e <- lift (MkPoint10 5 6); return e })\n"
    "useTA10 :: String\n"
    "useTA10 = show (id @Int 41)\n"
    "midQ10 :: Code Q Int\n"
    "midQ10 = [|| let (a, b) = $$(pairQ10) in a + b ||]\n"
)

S10_TOP_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S10Top10 (topSum10, topModOk10) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Module(..), PkgName(..), ModName(..))\n"
    "import S10Mid10 (midQ10)\n"
    "#include \"s10vers10.h\"\n"
    "#if MIN_VERSION_acme10(4,18,0)\n"
    "topSum10 :: Int\n"
    "topSum10 = $$(midQ10)\n"
    "#else\n"
    "topSum10 = 0\n"
    "#endif\n"
    "topModOk10 :: Int\n"
    "topModOk10 = $(do { _ <- reifyModule "
    "(Module (PkgName \"main\") (ModName \"S10Mid10\")); litE (integerL 1) })\n"
)

S10_MAIN_HS = (
    "module Main where\n"
    "import S10Lib10 (mkBoxVal10, appTy10)\n"
    "import S10Mid10 (midPair10, midDouble10, midFeat10, midElif10, nFields10, "
    "boxArity10, bumped10, lifted10, useTA10)\n"
    "import S10Top10 (topSum10, topModOk10)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print midPair10\n"
    "  print midDouble10\n"
    "  print midFeat10\n"
    "  print midElif10\n"
    "  print nFields10\n"
    "  print boxArity10\n"
    "  print topSum10\n"
    "  print topModOk10\n"
    "  print bumped10\n"
    "  print lifted10\n"
    "  print useTA10\n"
    "  print (appTy10 7)\n"
    "  print mkBoxVal10\n"
)

S10_ORACLE_EXPECTED = ["(40,2)", "42", "60", "63", "2", "1",
                      "42", "1", "MkPoint10 {px10 = 9, py10 = 2}",
                      "MkPoint10 {px10 = 5, py10 = 6}", '"41"', "7", "8"]

# The conservatism witnesses: the oracle compiles and runs these
# (exit 0, print 7 twice) while every gate layer refuses them
# (CatRunIO). The splice payloads match the unit-level refusal shapes
# exactly (LitE-wrapped, so the oracle accepts them as Q Exp).
S10_FIN_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S10Fin10 (finVar10, finLog10) where\n"
    "import Language.Haskell.TH\n"
    "#define VIF10(x, ...) ((x) + 0)\n"
    "#define LOG10(...) __VA_ARGS__\n"
    "#if VIF10(20) == 20\n"
    "finVar10 :: Int\n"
    "finVar10 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\n"
    "finVar10 = 0\n"
    "#endif\n"
    "finLog10 :: Int\n"
    "finLog10 = $(LOG10(runIO (return (LitE (IntegerL 7)))))\n"
)

S10_FIN_MAIN_HS = (
    "module Main where\n"
    "import S10Fin10 (finVar10, finLog10)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print finVar10\n"
    "  print finLog10\n"
)

# The diagnostic witnesses: the oracle rejects the active ``#error``
# with the same diagnostic the gate refuses (fail-closed agreement),
# and compiles the live ``#warning`` with the same message the gate
# logs (pass-and-observe agreement).
S10_ERR_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S10Err10 where\n"
    "import Language.Haskell.TH\n"
    "#if 1\n"
    "#error active error ten\n"
    "#endif\n"
    "errVal10 = $(litE (integerL 1))\n"
)

S10_WARN_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S10Warn10 (warnVal10) where\n"
    "import Language.Haskell.TH\n"
    "#warning active warning ten\n"
    "warnVal10 :: Int\n"
    "warnVal10 = $(litE (integerL 11))\n"
)

S10_WARN_MAIN_HS = (
    "module Main where\n"
    "import S10Warn10 (warnVal10)\n"
    "main :: IO ()\n"
    "main = print warnVal10\n"
)


class NativeOracleThCpp10(unittest.TestCase):
    """Positive (+): Slice 10 quoted chains run natively under -XCPP.

    A three-module Lib10 -> Mid10 -> Top10 chain re-stages an imported
    ``Code Q`` quote twice, feeds typed quotes from variadic macros,
    reifies ``RecC`` / ``NormalC`` across module boundaries, lifts a
    ``Lift``-derived record, instantiates ``AppTypeE``, and picks
    ``&&`` / ``!defined`` / ``#elif`` / ``MIN_VERSION`` branches from
    a shared header. Everything compiles and runs natively with
    byte-exact stdout. No mocks, no stubs: the real pinned GHC
    expands the real ``HsSyn`` splices after its own CPP.
    """

    def test_real_th_cpp_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-oracle-") as tmp:
            work = Path(tmp)
            (work / "S10Lib10.hs").write_text(S10_LIB_HS, encoding="utf-8")
            (work / "S10Mid10.hs").write_text(S10_MID_HS, encoding="utf-8")
            (work / "S10Top10.hs").write_text(S10_TOP_HS, encoding="utf-8")
            (work / "s10vers10.h").write_text(S10_DEFS_H, encoding="utf-8")
            (work / "Main.hs").write_text(S10_MAIN_HS, encoding="utf-8")
            binary = work / "th-cpp-oracle10"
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
        self.assertEqual(run.stdout.splitlines(), S10_ORACLE_EXPECTED,
                         "native TH+CPP output mismatch")

    def test_oracle_accepts_guards_gate_refuses(self) -> None:
        """Negative-oracle leg: the oracle compiles and runs the
        variadic-fed ``runIO`` shapes (gate conservatism, not oracle
        breakage)."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-fin-oracle-") as tmp:
            work = Path(tmp)
            (work / "S10Fin10.hs").write_text(S10_FIN_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S10_FIN_MAIN_HS, encoding="utf-8")
            binary = work / "fin-oracle10"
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

    def test_oracle_rejects_active_error_gate_refuses(self) -> None:
        """Fail-closed agreement: the oracle rejects the active
        ``#error`` with the same diagnostic the gate refuses."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-err-oracle-") as tmp:
            work = Path(tmp)
            (work / "S10Err10.hs").write_text(S10_ERR_HS, encoding="utf-8")
            proc = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XTemplateHaskell",
                 "-O1", "S10Err10.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
        self.assertNotEqual(proc.returncode, 0,
                            "oracle must reject the active #error")
        self.assertIn("active error ten", proc.stderr,
                      "oracle must name the refused diagnostic")

    def test_oracle_warns_gate_passes_and_logs(self) -> None:
        """Pass-and-observe agreement: the oracle compiles the live
        ``#warning`` with the same message the gate logs."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-warn-oracle-") as tmp:
            work = Path(tmp)
            (work / "S10Warn10.hs").write_text(S10_WARN_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S10_WARN_MAIN_HS, encoding="utf-8")
            binary = work / "warn-oracle10"
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "oracle must compile past the live #warning:\\n"
                             + build.stderr[-4000:])
            self.assertIn("active warning ten", build.stderr,
                          "oracle must emit the observed warning")
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "warning-witness run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), ["11"],
                         "warning-witness output mismatch")


class FrontendExportThCpp10(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 10 fixtures to JSTG.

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
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-export-") as tmp:
            work = Path(tmp)
            (work / "S10Lib10.hs").write_text(S10_LIB_HS, encoding="utf-8")
            (work / "S10Mid10.hs").write_text(S10_MID_HS, encoding="utf-8")
            (work / "S10Top10.hs").write_text(S10_TOP_HS, encoding="utf-8")
            (work / "s10vers10.h").write_text(S10_DEFS_H, encoding="utf-8")
            (work / "S10Main10.hs").write_text(
                S10_MAIN_HS.replace("module Main where", "module S10Main10 where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XTemplateHaskell", "S10Main10.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S10Lib10", "S10Mid10", "S10Top10", "S10Main10"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint10(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice10", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 9 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 10 findings can remain.
        # The native-hs AST gate is excluded: its pre-existing
        # catch-all branches predate Slice 10 and are covered by that
        # package's own gates; the strict typecheck below covers the
        # Slice 10 rows instead.
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))

    def test_ast_gate_compiles_strict(self) -> None:
        """The Slice 10 AST-gate rows stay warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST gate compile deferred")
        self.assertTrue(AST_GATE.is_file(), "AST gate module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice10-gate-") as tmp:
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-fno-code", "--make",
                    "PureThImpurityGate.hs", "-outputdir", tmp,
                ],
                cwd=str(ROOT / "native-hs/pure-th"),
                capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict AST gate typecheck failed:\n" + proc.stderr[-4000:])

    def test_ast_gate_keeps_quote_vocabulary_pure(self) -> None:
        """The AST gate bans effects, never the Slice 10 quote vocabulary."""
        gate = AST_GATE.read_text(encoding="utf-8")
        for name in ("AppTypeE", "ConE", "RecUpdE", "NormalC", "RecC",
                     "InfixC", "FieldExp", "Lift", "DeriveLift", "lift"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure " + name)
        for name in ("Quote", "Code", "liftCode", "unTypeQ", "reifyModule", "TExp"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure " + name)


if __name__ == "__main__":
    unittest.main()

