# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 8: name hygiene and versioned CPP.

Advances the Slice 7 gate (typed chains, fixity queries, finalizer
refusal, unit cache keys) toward real Stackage 9.14 packages in the
two directions those packages actually use:

* Name hygiene: ``mkName`` / ``newName`` / ``qNewName`` /
  ``lookupTypeName`` / ``lookupValueName`` / ``reifyType`` /
  ``reifyRoles`` are pure name and interface lookups, so splices
  naming them pass on both sides; ``pureNameQueries`` names the exact
  set (older vocabulary lists are untouched). Deterministic freshening
  itself rests on ``PureThReify.newName`` (seeded per splice
  occurrence); the hooks only classify.
* Versioned CPP: the gate pass joins backslash continuations into
  logical lines exactly as the oracle parses them, decides
  ``#if MIN_VERSION_<pkg>(a,b,c)`` over the threaded
  ``VERSION_<pkg>`` triple whenever the predicate is defined, and
  decides a bare ``#if NAME`` over an object-like ``1``/``0`` body
  (so bare ``-DUSE_FOO`` flags guard faithfully). Anything else keeps
  the unknown-as-0 reading the oracle gives undefined names (the
  ``#if`` group stays inactive while ``#else`` and undecidable
  ``#elif`` stay live). Token pasting (``##``) needs no rule:
  traditional mode substitutes no paste, so the gate's verbatim macro
  bodies already agree with the oracle.

The Hermetic split is stated up front:

* ``pureNameQueries`` is vocabulary only: the verdict still comes from
  ``findImpurity`` alone, which fails closed on the banned table. The
  Slice 8 fixtures execute the real shapes natively
  (``S8_ORACLE_EXPECTED`` below, byte-exact), including
  cross-module ``mkName`` constructor splices, a ``newName`` fresh
  binder applied at runtime, ``reifyType`` / ``reifyRoles`` /
  ``lookupTypeName`` / ``lookupValueName`` across the module boundary,
  a ``DeriveLift`` record/ADT ``lift`` evaluated inside a splice, a
  multi-line object macro feeding a typed splice, and
  ``MIN_VERSION_acme`` / ``HEADER_FLAG8`` guarded branches.
* Multi-line ``runIO`` and version/flag-active ``runIO`` refuse at all
  three layers (text hook, driver hook, ``PureThImpurityGate``): the
  oracle compiles the same shapes natively (the negative-oracle legs
  below prove it), and only the gate refuses. The refusal is
  intentionally conservative: the gate classifies purity, never
  parseability -- a ``##`` paste that the oracle would reject at parse
  time still passes the gate when it names no effect.
* Every version fixture uses a fictional ``acme`` package, never
  ``base``: the pinned toolchain predefines its own ``VERSION_base`` /
  ``MIN_VERSION_base`` (base-4.22 here), so real-package names would
  tie ``#define`` fixtures to host-toolchain redefinition errors and
  expectations to the host version. ``acme`` keeps the matrix checks
  host-independent on both sides.

Regression: Slice 7 passed every Slice 8 refusal shape at the unit
level, one per new decision rule. The old hook never joined
continuations, so the multi-line-fed ``runIO`` passed; and it treated
every defined-but-unexpanded predicate as unknown-as-0, so the
``#if`` group of a true ``MIN_VERSION`` / bare-flag conditional
stayed inactive and hid the impure branch the oracle compiles. The
exact reproducers below (``REG8_BAD``, ``VER8_ACTIVE_BAD``,
``MACRO8_BAD``, ``BARE8_BAD``) now refuse at the unit, threaded, and
driver levels alike; the ``MIN_VERSION``-false and escaped-backslash
shapes still pass exactly as the oracle compiles them.

Positive (+): ``mkName`` / ``newName`` / ``qNewName`` / lookup /
``reifyType`` / ``reifyRoles`` splices, multi-line pure macros,
``MIN_VERSION``-true/false pure branches, header-fed flag branches,
verbatim ``##`` bodies, and escaped backslashes pass on both sides
with no subprocess, no socket, and no ``iserv``; cache keys stay
deterministic and join-insensitive; the same shapes execute for real
under the pinned 9.14 oracle (``S8_ORACLE_EXPECTED``, byte-exact);
the real frontend exports every fixture module to JSTG; and a
header-fed multi-line macro program additionally runs on the JVM when
installed pipeline resources are present.

Negative (-): multi-line-fed ``runIO``, ``MIN_VERSION``-active
``runIO`` (direct and macro-fed), bare-flag-active ``runIO``, and the
carry-over finalizer / empty-splice / unknown-quasiquoter shapes fail
closed deterministically (Haskell ``Left PhaseHookRefusal``; Java
``HookRefusal``; end-to-end pipeline ``REFUSED`` with exit 3 and no
published artifact), every refusal attributed with ``(no iserv)``.
Multi-line-fed and ``MIN_VERSION``-active ``runIO`` shapes compile and
run natively (exit 0, print ``7`` twice), proving the gate refusal is
conservatism, not oracle breakage.

Zero-``iserv`` (``INV-COMP-006``): static hermetic legs assert the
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

# (label, module name, source): pure Slice 8 shapes, all must pass the
# header-blind unit verdict on both sides. The header-fed and
# version-skewed rows pass here because unknown predicates keep the
# unknown-as-0 reading and every branch that stays live is pure; the
# threaded legs below pin that the threaded verdict agrees with the
# oracle once the header defines arrive.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper",
     "module Helper where\nmkTwo :: Int\nmkTwo = 1 + 2\n"),
    ("name-mkname", "MkName8",
     "module MkName8 where\nimport Language.Haskell.TH\n"
     "sevenVal8 :: Int\nsevenVal8 = 8\n"
     "val8 = $(return (VarE (mkName \"sevenVal8\")))\n"),
    ("name-newname", "NewName8",
     "module NewName8 where\nimport Language.Haskell.TH\n"
     "nine8 = $(do { x <- newName \"v8\";\n"
     "            ; return (AppE (LamE [VarP x] (VarE x))\n"
     "                       (LitE (IntegerL 9))) })\n"),
    ("name-qnewname", "QNewName8",
     "module QNewName8 where\nimport Language.Haskell.TH\n"
     "w8 = $(do { y <- qNewName \"w8\";\n"
     "         ; return (AppE (LamE [VarP y] (VarE y))\n"
     "                    (LitE (IntegerL 1))) })\n"),
    ("name-lookup", "LookupNames8",
     "module LookupNames8 where\nimport Language.Haskell.TH\n"
     "found8 = $(do { mn <- lookupTypeName \"Point8\";\n"
     "             ; case mn of { Just _ -> litE (integerL 1)\n"
     "                        ; Nothing -> litE (integerL 0) } })\n"
     "val8b = $(do { mn <- lookupValueName \"mkPoint8\";\n"
     "            ; case mn of { Just n -> return (VarE n)\n"
     "                       ; Nothing -> fail \"missing\" } })\n"),
    ("name-reify", "ReifyNames8",
     "module ReifyNames8 where\nimport Language.Haskell.TH\n"
     "roles8 = $(do { rs <- reifyRoles (mkName \"Box8\");\n"
     "             ; litE (integerL (fromIntegral (length rs))) })\n"
     "type8 = $(do { t <- reifyType (mkName \"mkBox8\");\n"
     "            ; case t of { _ -> litE (integerL 2) } })\n"),
    ("cpp-multiline-pure", "MultiPure8",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module MultiPure8 where\nimport Language.Haskell.TH\n"
     "#define ANSWER8 21 \\\n  + 21\nval8 :: Int\n"
     "val8 = $$( [|| ANSWER8 ||] )\n"),
    ("cpp-version-active-pure", "VerActivePure8",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module VerActivePure8 where\nimport Language.Haskell.TH\n"
     "#define VERSION_acme \"4.18.0.0\"\n"
     "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
     "#if MIN_VERSION_acme(4,18,0)\n"
     "good8 = $(litE (integerL 50))\n"
     "#else\nbad8 = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"),
    ("cpp-version-inactive-pure", "VerInactivePure8",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module VerInactivePure8 where\nimport Language.Haskell.TH\n"
     "#define VERSION_acme \"4.18.0.0\"\n"
     "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
     "#if MIN_VERSION_acme(9,0,0)\n"
     "bad8 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood8 = $(litE (integerL 41))\n#endif\n"),
    ("cpp-header-both-pure", "HeaderBothPure8",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module HeaderBothPure8 where\nimport Language.Haskell.TH\n"
     "#include \"vers8.h\"\n"
     "#if HEADER_FLAG8\nval8 = $(litE (integerL 52))\n"
     "#else\nval8 = $(litE (integerL 53))\n#endif\n"),
    ("cpp-paste-unused", "PasteUnused8",
     "module PasteUnused8 where\nimport Language.Haskell.TH\n"
     "#define GLUE8(a, b) a ## b\nval8 = $(litE (integerL 1))\n"),
    ("cpp-escaped-backslash", "Escaped8",
     "module Escaped8 where\nimport Language.Haskell.TH\n"
     "#define FOO8 run\\\\\nIO\nval8 = $(litE (integerL 1))\n"),
    ("boundary-qnewname-prefix", "BoundaryQNew8",
     "module BoundaryQNew8 where\nx = $(myqNewName 1)\n"),
]

# (label, module name, source, banned token, category): Slice 8
# impure shapes, all refused at the header-blind unit level. The
# first four rows are the Slice 8 regression: Slice 7 passed every
# one of them; the multi-line row slipped through the unjoined gate
# pass, and the version/flag rows hid their impure branch behind a
# defined-but-unexpanded predicate the old unknown-as-0 reading kept
# inactive.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-multiline-runio", "BadMultiRun8",
     "module BadMultiRun8 where\nimport Language.Haskell.TH\n"
     "#define FEDRUN8 run\\\nIO\nval8 = $(FEDRUN8 (return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-version-active-runio", "BadVerActive8",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module BadVerActive8 where\nimport Language.Haskell.TH\n"
     "#define VERSION_acme \"4.18.0.0\"\n"
     "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
     "#if MIN_VERSION_acme(4,18,0)\nbad8 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood8 = $(litE (integerL 2))\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-version-macro-runio", "BadVerMacro8",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module BadVerMacro8 where\nimport Language.Haskell.TH\n"
     "#define VERSION_acme \"4.18.0.0\"\n"
     "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
     "#if MIN_VERSION_acme(4,18,0)\n#define FEDBAD8 runIO\n"
     "#else\n#define FEDBAD8 litE\n#endif\n"
     "val8 = $(FEDBAD8 (return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-bare-flag-runio", "BadBareFlag8",
     "module BadBareFlag8 where\nimport Language.Haskell.TH\n"
     "#define USE_FOO8 1\n#if USE_FOO8\nbad8 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\ngood8 = $(litE (integerL 2))\n#endif\n",
     "runIO", "CatRunIO"),
    ("bad-finalizer-carry", "BadFinCarry8",
     "module BadFinCarry8 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Quasi(..))\n"
     "setup = $(do { qAddModFinalizer (return ());\n"
     "             litE (integerL 1) })\n",
     "qAddModFinalizer", "CatRunIO"),
    ("bad-empty-splice", "BadEmpty8",
     "module BadEmpty8 where\nx = $( )\n",
     "empty splice", "CatRunIO"),
    ("bad-unknown-qq", "BadUnknownQq8",
     "module BadUnknownQq8 where\nq = [evil8|select 1|]\n",
     "quasiquoter evil8", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The four Slice 8 regression reproducers: Slice 7 passed every one
# of them at the unit level (the multi-line row slipped through the
# unjoined pass; the version/flag rows hid behind unknown-as-0).
# Slice 8 refuses all four at the unit, threaded, and driver levels.
REG8_BAD = (
    "module BadMultiRun8 where\nimport Language.Haskell.TH\n"
    "#define FEDRUN8 run\\\nIO\nval8 = $(FEDRUN8 (return (LitE (IntegerL 7))))\n"
)
VER8_ACTIVE_BAD = (
    "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
    "module BadVerActive8 where\nimport Language.Haskell.TH\n"
    "#define VERSION_acme \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
    "#if MIN_VERSION_acme(4,18,0)\nbad8 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\ngood8 = $(litE (integerL 2))\n#endif\n"
)
MACRO8_BAD = (
    "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
    "module BadVerMacro8 where\nimport Language.Haskell.TH\n"
    "#define VERSION_acme \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
    "#if MIN_VERSION_acme(4,18,0)\n#define FEDBAD8 runIO\n"
    "#else\n#define FEDBAD8 litE\n#endif\n"
    "val8 = $(FEDBAD8 (return (LitE (IntegerL 7))))\n"
)
BARE8_BAD = (
    "module BadBareFlag8 where\nimport Language.Haskell.TH\n"
    "#define USE_FOO8 1\n#if USE_FOO8\nbad8 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\ngood8 = $(litE (integerL 2))\n#endif\n"
)

# The -D-only bare-flag shape: the flag arrives exclusively through
# the command-line environment (nothing is defined in-file), so the
# empty environment keeps the ``#if`` group inactive.
BARE_NODEF_SHAPE = (
    "module BareNodef8 where\nimport Language.Haskell.TH\n"
    "#if USE_BAR8\nbad8 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\ngood8 = $(litE (integerL 2))\n#endif\n"
)

# The threaded header: Cabal-shaped version macros plus a bare
# feature flag, folded into the includer environment by
# ``threadHeaderDefines`` on both sides.
HDR8_TEXT = (
    "#define HEADER_FLAG8 1\n"
    "#define VERSION_acme \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme(major1,major2,minor) "
    "((major1) < 4 || ((major1) == 4 && (major2) < 18) || "
    "((major1) == 4 && (major2) == 18 && (minor) <= 0))\n"
)

# Threaded fixtures: the verdict flips once the header defines
# arrive (header-blind in parentheses).
THREAD_TRUE_PURE_IF = (
    "#if MIN_VERSION_acme(4,18,0)\n"
    "good = $(litE (integerL 1))\n"
    "#else\nbad = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)
THREAD_FLAG_PURE_IF = (
    "#if HEADER_FLAG8\ngood = $(litE (integerL 52))\n"
    "#else\nbad = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)

# The paste probe: traditional mode substitutes no paste, so the
# joined ``run ## IO`` names no effect and passes. The gate classifies
# purity, never parseability: the oracle would reject this text at
# parse time, and only the gate passes it.
PASTE8_SHAPE = (
    "#define GLUE8 run ## IO\nmodule Paste8 where\nval = $(GLUE8)\n"
)

# Two key photons both hooks must render byte-identically (NUL shows
# as \0, newline as \n): a directive-free source with the exact
# rendering checked against the independent Python oracle
# (``expected_key`` below), and a multi-line source whose key must
# equal the key of its joined spelling (join-insensitivity of the
# cache path, checked hook-against-hook).
KEY_PLAIN_MOD = "KeyMod8"
KEY_PLAIN_SRC = "module KeyMod8 where\nval = $(litE (integerL 1))"
KEY_MULTI_MOD = "MultiKey8"
KEY_MULTI_SRC = (
    "#define A8 10 \\\n  + 5\nmodule MultiKey8 where\nval = A8\n"
)
KEY_MULTI_JOINED = (
    "#define A8 10   + 5\nmodule MultiKey8 where\nval = 10   + 5\n"
)


def expected_key(mod: str, defines: list[tuple[str, str]], gate: str) -> str:
    """Independent Python oracle for ``unitCacheKey`` rendering."""
    rendered = "".join(name + "=" + body + ";" for name, body in sorted(defines))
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
        "-- Discriminator for Slice 8, generated into scratch; never committed.",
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
    lines.append("reg_bad :: String")
    lines.append("reg_bad = " + '"' + _hs_escape(REG8_BAD) + '"')
    lines.append("ver_active_bad :: String")
    lines.append("ver_active_bad = " + '"' + _hs_escape(VER8_ACTIVE_BAD) + '"')
    lines.append("macro_bad :: String")
    lines.append("macro_bad = " + '"' + _hs_escape(MACRO8_BAD) + '"')
    lines.append("bare_bad :: String")
    lines.append("bare_bad = " + '"' + _hs_escape(BARE8_BAD) + '"')
    lines.append("bare_nodef_shape :: String")
    lines.append("bare_nodef_shape = " + '"' + _hs_escape(BARE_NODEF_SHAPE) + '"')
    lines.append("hdr8 :: String")
    lines.append("hdr8 = " + '"' + _hs_escape(HDR8_TEXT) + '"')
    lines.append("thread_true_pure_if :: String")
    lines.append("thread_true_pure_if = " + '"' + _hs_escape(THREAD_TRUE_PURE_IF) + '"')
    lines.append("thread_flag_pure_if :: String")
    lines.append("thread_flag_pure_if = " + '"' + _hs_escape(THREAD_FLAG_PURE_IF) + '"')
    lines.append("paste_shape :: String")
    lines.append("paste_shape = " + '"' + _hs_escape(PASTE8_SHAPE) + '"')
    lines.append("key_plain_src :: String")
    lines.append("key_plain_src = " + '"' + _hs_escape(KEY_PLAIN_SRC) + '"')
    lines.append("key_multi_src :: String")
    lines.append("key_multi_src = " + '"' + _hs_escape(KEY_MULTI_SRC) + '"')
    lines.append("key_multi_joined :: String")
    lines.append("key_multi_joined = " + '"' + _hs_escape(KEY_MULTI_JOINED) + '"')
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
        "    (fphSplicePureTh pureThSpliceHooks \"Helper\" src_helper_free",
        "      == Right src_helper_free)",
        "  check \"chained noop identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"name queries named\"",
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
        "  check \"regression: multi-line runIO refused\"",
        "    (case findImpurity reg_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"regression: version-active runIO refused\"",
        "    (case findImpurity ver_active_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"regression: version-macro runIO refused\"",
        "    (case findImpurity macro_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"regression: bare-flag runIO refused\"",
        "    (case findImpurity bare_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"bare flag dead without define stays clean\"",
        "    (findImpurityWithDefines [] bare_nodef_shape == Nothing)",
        "  check \"bare flag live with -D define refuses\"",
        "    (case findImpurityWithDefines [(\"USE_BAR8\", \"1\")] bare_nodef_shape of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"bare flag zero define keeps #if dead\"",
        "    (findImpurityWithDefines [(\"USE_BAR8\", \"0\")] bare_nodef_shape == Nothing)",
        "  check \"paste never fuses an effect\"",
        "    (findImpurity paste_shape == Nothing",
        "      && \"run ## IO\" `isIn` expandCppForGate [] paste_shape)",
        "  let threaded = threadHeaderDefines [] [hdr8]",
        "  check \"version-true threaded passes pure branch\"",
        "    (findImpurityWithEnvDefines threaded thread_true_pure_if == Nothing)",
        "  check \"version-true header-blind still refuses\"",
        "    (case findImpurity thread_true_pure_if of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"flag threaded passes pure branch\"",
        "    (findImpurityWithEnvDefines threaded thread_flag_pure_if == Nothing)",
        "  check \"flag header-blind still refuses\"",
        "    (case findImpurity thread_flag_pure_if of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"version without predicate keeps unknown-as-0\"",
        "    (case findImpurityWithEnvDefines",
        "      [(\"VERSION_acme\", Just \"\\\"4.18.0.0\\\"\")] thread_true_pure_if of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"unparseable version keeps unknown-as-0\"",
        "    (case findImpurityWithEnvDefines",
        "      [(\"VERSION_acme\", Just \"unknown\"),",
        "       (\"MIN_VERSION_acme\", Nothing)] thread_true_pure_if of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"key deterministic\"",
        "    (unitCacheKey \"M\" [] key_multi_src == unitCacheKey \"M\" [] key_multi_src)",
        "  check \"key join-insensitive\"",
        "    (unitCacheKey \"" + KEY_MULTI_MOD + "\" [] key_multi_src",
        "      == unitCacheKey \"" + KEY_MULTI_MOD + "\" [] key_multi_joined)",
        "  check \"key normalizes define order\"",
        "    (unitCacheKey \"M\" [(\"B\", \"2\"), (\"A\", \"1\")] key_multi_src",
        "      == unitCacheKey \"M\" [(\"A\", \"1\"), (\"B\", \"2\")] key_multi_src)",
        "  check \"key strips trailing newlines\"",
        "    (unitCacheKey \"M\" [] key_plain_src",
        "      == unitCacheKey \"M\" [] (key_plain_src ++ \"\\n\\n\"))",
        "  check \"key covers gate text\"",
        "    (unitCacheKey \"M\" [] key_plain_src /= unitCacheKey \"M\" [] key_multi_src)",
        "  putStrLn (\"KEY plain \" ++ escapeKey (unitCacheKey \""
        + KEY_PLAIN_MOD + "\" [] key_plain_src))",
        "  putStrLn (\"KEY multi \" ++ escapeKey (unitCacheKey \""
        + KEY_MULTI_MOD + "\" [] key_multi_src))",
        "  putStrLn (\"KEY joined \" ++ escapeKey (unitCacheKey \""
        + KEY_MULTI_MOD + "\" [] key_multi_joined))",
        "  putStrLn \"regression: Slice 7 gap shapes refused at unit level\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 8 name hygiene and versioned CPP pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: multi-line, version-active, and flag-active shapes fail closed\"")
    lines.append("  putStrLn \"Slice8SpliceCheck: all legs green\"")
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


class HaskellSlice8Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 8 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice8-obj-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice8-check-") as tmp:
            check_src = Path(tmp) / "Slice8SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice8-splice-check"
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
            "regression: Slice 7 gap shapes refused at unit level",
            "positive: Slice 8 name hygiene and versioned CPP pass deterministically",
            "negative: multi-line, version-active, and flag-active shapes fail closed",
            "Slice8SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Haskell plain key mismatch vs independent oracle")
        self.assertEqual(keys.get("multi"), keys.get("joined"),
                         "Haskell multi-line key must equal its joined spelling")
        self.assertIsNotNone(keys.get("multi"), "missing multi key photon")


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
    reg_bad = _java_escape(REG8_BAD)
    ver_active_bad = _java_escape(VER8_ACTIVE_BAD)
    macro_bad = _java_escape(MACRO8_BAD)
    bare_bad = _java_escape(BARE8_BAD)
    bare_nodef = _java_escape(BARE_NODEF_SHAPE)
    hdr = _java_escape(HDR8_TEXT)
    thread_true = _java_escape(THREAD_TRUE_PURE_IF)
    thread_flag = _java_escape(THREAD_FLAG_PURE_IF)
    paste = _java_escape(PASTE8_SHAPE)
    key_plain = _java_escape(KEY_PLAIN_SRC)
    key_multi = _java_escape(KEY_MULTI_SRC)
    key_joined = _java_escape(KEY_MULTI_JOINED)
    # defs8.h content, built without backslash-counting hazards: the
    # file must carry one trailing backslash before the newline so the
    # gate and the oracle join the two physical lines.
    bs = chr(92)
    defs8_body = "#define SEVEN8 [|| " + bs + "\\n  7 ||]\\n"
    defs8_java = defs8_body.replace("\\", "\\\\").replace('"', '\\"')
    defs8_write = '        ("' + defs8_java + '").getBytes(StandardCharsets.UTF_8));'
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 8, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Upstream name-hygiene and versioned-CPP check for {@link PureThPhaseHook}, Slice 8 shapes. */
public final class Slice8ThCppCheck {
  private Slice8ThCppCheck() {}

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
    slice8Extras(Path.of(args[0]));
    keyPhotons();
    threadedDriverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice8ThCppCheck: all legs green");
  }

  private static void slice8Extras(Path scratch) throws Exception {
    assertEquals(List.of("mkName", "newName", "qNewName", "lookupTypeName",
        "lookupValueName", "reifyType", "reifyRoles"),
        PureThPhaseHook.pureNameQueriesForCheck(), "name queries named");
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
    String regBad = \"""" + reg_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(regBad).isPresent(),
        "regression: multi-line runIO refused at unit level");
    assertTrue(PureThPhaseHook.findImpurity(regBad).get().category()
        .equals("CatRunIO"), "multi-line category");
    assertTrue(PureThPhaseHook.findImpurity(regBad).get().symbol()
        .equals("runIO"), "multi-line symbol");
    String verActiveBad = \"""" + ver_active_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(verActiveBad).isPresent(),
        "regression: version-active runIO refused at unit level");
    String macroBad = \"""" + macro_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(macroBad).isPresent(),
        "regression: version-macro runIO refused at unit level");
    String bareBad = \"""" + bare_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(bareBad).isPresent(),
        "regression: bare-flag runIO refused at unit level");
    String bareNodef = \"""" + bare_nodef + """\";
    assertTrue(PureThPhaseHook.findImpurityWithDefines(
        new PureThPhaseHook.CppDefineEnv(), bareNodef).isEmpty(),
        "bare flag dead without define stays clean");
    PureThPhaseHook.CppDefineEnv one = new PureThPhaseHook.CppDefineEnv();
    one.defineObject("USE_BAR8", "1");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(one, bareNodef).isPresent(),
        "bare flag live with -D define refuses");
    PureThPhaseHook.CppDefineEnv zero = new PureThPhaseHook.CppDefineEnv();
    zero.defineObject("USE_BAR8", "0");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(zero, bareNodef).isEmpty(),
        "bare flag zero define keeps #if dead");
    String paste = \"""" + paste + """\";
    assertTrue(PureThPhaseHook.findImpurity(paste).isEmpty(),
        "paste never fuses an effect");
    assertTrue(PureThPhaseHook.expandCppForGate(
        new PureThPhaseHook.CppDefineEnv(), paste).contains("run ## IO"),
        "paste stays verbatim in the gate text");
    Path dir = scratch.resolve("threaded-hdr");
    Files.createDirectories(dir);
    Files.write(dir.resolve("vers8.h"), \"""" + hdr + """\"
        .getBytes(StandardCharsets.UTF_8));
    String threadTrue = "#include \\"vers8.h\\"\\n" + \"""" + thread_true + """\";
    PureThPhaseHook.CppDefineEnv threaded =
        PureThPhaseHook.threadHeaderDefines(
            new PureThPhaseHook.CppDefineEnv(), dir, threadTrue, List.of(dir));
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threaded, threadTrue).isEmpty(),
        "version-true threaded passes pure branch");
    assertTrue(PureThPhaseHook.findImpurity(threadTrue).isPresent(),
        "version-true header-blind still refuses");
    String threadFlag = "#include \\"vers8.h\\"\\n" + \"""" + thread_flag + """\";
    PureThPhaseHook.CppDefineEnv threadedFlag =
        PureThPhaseHook.threadHeaderDefines(
            new PureThPhaseHook.CppDefineEnv(), dir, threadFlag, List.of(dir));
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threadedFlag, threadFlag).isEmpty(),
        "flag threaded passes pure branch");
    assertTrue(PureThPhaseHook.findImpurity(threadFlag).isPresent(),
        "flag header-blind still refuses");
    PureThPhaseHook.CppDefineEnv versionOnly = new PureThPhaseHook.CppDefineEnv();
    versionOnly.defineObject("VERSION_acme", "\\"4.18.0.0\\"");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(versionOnly, threadTrue).isPresent(),
        "version without predicate keeps unknown-as-0");
    PureThPhaseHook.CppDefineEnv badVersion = new PureThPhaseHook.CppDefineEnv();
    badVersion.defineObject("VERSION_acme", "unknown");
    badVersion.defineFunction("MIN_VERSION_acme");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(badVersion, threadTrue).isPresent(),
        "unparseable version keeps unknown-as-0");
    System.out.println("slice8 vocabulary, threading, and matrix agree on both sides");
  }

  private static void keyPhotons() {
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    String plainSrc = \"""" + key_plain + """\";
    String multiSrc = \"""" + key_multi + """\";
    String joinedSrc = \"""" + key_joined + """\";
    String plain = PureThPhaseHook.unitCacheKey(\"""" + KEY_PLAIN_MOD + """\", empty, plainSrc);
    String multi = PureThPhaseHook.unitCacheKey(\"""" + KEY_MULTI_MOD + """\", empty, multiSrc);
    String joined = PureThPhaseHook.unitCacheKey(\"""" + KEY_MULTI_MOD + """\", empty, joinedSrc);
    System.out.println("KEY plain " + escapeKey(plain));
    System.out.println("KEY multi " + escapeKey(multi));
    System.out.println("KEY joined " + escapeKey(joined));
    assertEquals(multi, joined, "key join-insensitive across continuation spellings");
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc), "key deterministic");
    assertTrue(!plain.equals(PureThPhaseHook.unitCacheKey(
        "OtherMod8", empty, plainSrc)), "key separates units");
    PureThPhaseHook.CppDefineEnv ab = new PureThPhaseHook.CppDefineEnv();
    ab.defineObject("B", "2");
    ab.defineObject("A", "1");
    PureThPhaseHook.CppDefineEnv ba = new PureThPhaseHook.CppDefineEnv();
    ba.defineObject("A", "1");
    ba.defineObject("B", "2");
    assertEquals(PureThPhaseHook.unitCacheKey("M", ab, multiSrc),
        PureThPhaseHook.unitCacheKey("M", ba, multiSrc), "key normalizes define order");
    PureThPhaseHook.CppDefineEnv other = new PureThPhaseHook.CppDefineEnv();
    other.defineObject("A", "9");
    assertTrue(!PureThPhaseHook.unitCacheKey("M", ab, multiSrc).equals(
        PureThPhaseHook.unitCacheKey("M", other, multiSrc)), "key sees define bodies");
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc + "\\n\\n"), "key strips newlines");
    assertTrue(!plain.equals(multi), "key covers gate text");
    System.out.println("unit cache keys deterministic across modules and flag orders");
  }

  private static String escapeKey(String key) {
    return key.replace("\\0", "\\\\0").replace("\\n", "\\\\n");
  }

  private static void threadedDriverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("threaded");
    Files.createDirectories(dir);
    String regBad = \"""" + reg_bad + """\";
    assertTrue(PureThPhaseHook.evaluateSource("BadMultiRun8", regBad).isPresent(),
        "header-blind unit verdict refuses the multi-line gap");
    Files.write(dir.resolve("BadMultiRun8.hs"), regBad.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request direct = new SourceDriver.Request(
        "BadMultiRun8.hs",
        dir.toAbsolutePath(),
        dir.resolve("multi-out.jar").toAbsolutePath(),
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
        "multi-line runIO REFUSED at the driver gate");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("BadMultiRun8"), "module named");
    assertTrue(refused.message().contains("CatRunIO"), "category named");
    assertTrue(refused.message().contains("runIO"), "symbol named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("multi-out.jar")), "no artifact");
    String bareBad = \"""" + bare_bad + """\";
    Files.write(dir.resolve("BadBareFlag8.hs"), bareBad.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request bare = new SourceDriver.Request(
        "BadBareFlag8.hs",
        dir.toAbsolutePath(),
        dir.resolve("bare-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result bareRefused =
        DriverPipeline.run(bare, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, bareRefused.status(),
        "bare-flag runIO REFUSED at the driver gate");
    assertEquals(3, bareRefused.exitCode(), "refusal exit");
    assertTrue(bareRefused.message().contains("BadBareFlag8"), "module named");
    assertTrue(bareRefused.message().contains("CatRunIO"), "category named");
    assertTrue(bareRefused.message().contains("runIO"), "symbol named");
    assertTrue(bareRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("bare-out.jar")), "no artifact");
    Files.write(dir.resolve("BadMultiHelper8.hs"), regBad.getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("TopMulti8.hs"),
        ("module TopMulti8 where\\nimport BadMultiHelper8\\nvalMulti = 1\\n")
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request via = new SourceDriver.Request(
        "TopMulti8.hs",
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
        "helper multi-line REFUSED through the sibling walk");
    assertTrue(viaRefused.message().contains("via TopMulti8"), "via attribution");
    assertTrue(viaRefused.message().contains("runIO"), "symbol named");
    System.out.println("E2E multi-line and bare-flag REFUSED with direct and via attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-multiline-macro");
    Files.createDirectories(dir);
    Files.write(dir.resolve("defs8.h"),
""" + defs8_write + """

    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "{-# LANGUAGE TemplateHaskell #-}\\n"
        + "module Main where\\n"
        + "import Language.Haskell.TH\\n"
        + "#include \\"defs8.h\\"\\n"
        + "two :: Int\\n"
        + "two = $$(SEVEN8)\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 1)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("multiline-macro-out.jar");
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
    assertTrue(text.strip().equals("8"), "jar prints 8, got: " + text);
    System.out.println("FULL PIPELINE MULTILINE HEADER MACRO ON JVM: 8");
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


class JavaSlice8Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 8 gate never spawns processes or sockets and stays opt-in."""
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
                      "pureQuasiDirections", "pureTopDecls", "unitCacheKey",
                      "stripKeyNewlines", "isSandboxedDepPath", "stripSandboxedDeps",
                      "headerDefinesOf", "threadHeaderDefines",
                      "evaluateFileWithHeaders", "cppDirectiveWordsForCheck",
                      "pureFixityQueriesForCheck", "pureNameQueriesForCheck",
                      "joinLogicalLines", "endsWithJoin", "evalGateIf",
                      "evalMinVersion", "evalBareIf", "parseMinVersionArgs",
                      "parseDecHead", "normNum", "compareNums", "parseDottedTriple",
                      "stripGateQuotes",
                      "MAX_SIBLING_FILES", "MAX_THREADED_HEADERS", "via ",
                      "qRunIO", "qAddModFinalizer", "qAddDependentFile",
                      "qAddTopDecls", "qReifyFixity", "qNewName",
                      "mkName", "newName", "lookupTypeName", "lookupValueName",
                      "reifyType", "reifyRoles", "MIN_VERSION_", "VERSION_",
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
        # Slice 8 cross-reference: the Java mirror points at the Note
        # that defines the name-hygiene and versioned-CPP shapes in
        # the Haskell hook.
        self.assertIn("See Note [PureTH Slice 8 name hygiene and versioned CPP]",
                      hook,
                      "Java mirror must reference the Slice 8 Note")
        self.assertIn("Note [PureTH Slice 8 name hygiene and versioned CPP]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 8 Note")
        self.assertIn("pureNameQueries",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 8 vocabulary")
        # All three layers refuse the multi-line shape under the same category.
        self.assertIn('"qAddModFinalizer"',
                      AST_GATE.read_text(encoding="utf-8"),
                      "AST gate must ban the finalizer too")
        self.assertIn("CatRunIO", AST_GATE.read_text(encoding="utf-8"))

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 8 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice8-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice8ThCppCheck.java"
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
                 "ghcjvm.compiler.driver.Slice8ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Java plain key mismatch vs independent oracle")
        self.assertEqual(keys.get("multi"), keys.get("joined"),
                         "Java multi-line key must equal its joined spelling")
        self.assertIsNotNone(keys.get("multi"), "missing multi key photon")
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice8 vocabulary, threading, and matrix agree on both sides",
            "unit cache keys deterministic across modules and flag orders",
            "E2E multi-line and bare-flag REFUSED with direct and via attribution",
            "Slice8ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


# Real TH+CPP fixtures executed by the pinned 9.14 oracle (native leg)
# and exported by the real frontend. S8Lib8 declares a record, a sum,
# and a parameterised box, all with derived ``Lift``; S8Use8 reifies
# across the module boundary (``mkName`` constructor splices,
# ``reifyType`` / ``reifyRoles`` / ``lookupTypeName`` /
# ``lookupValueName``), builds a fresh-binder application with
# ``newName``, evaluates a derived ``lift`` inside a splice, feeds a
# typed splice from a multi-line object macro, and picks
# ``MIN_VERSION_acme`` / ``HEADER_FLAG8`` branches from the
# Cabal-shaped local header (a fictional ``acme`` package, so the
# pinned toolchain's own ``VERSION_base`` macros never collide).
S8_DEFS_H = (
    "#define HEADER_FLAG8 1\n"
    "#define VERSION_acme \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme(major1,major2,minor) (\\\n"
    "  (major1) <  4 || \\\n"
    "  (major1) == 4 && (major2) <  18 || \\\n"
    "  (major1) == 4 && (major2) == 18 && (minor) <= 0)\n"
)

S8_LIB_HS = (
    "{-# LANGUAGE DeriveLift #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S8Lib8 (Point8(..), Shape8(..), Box8(..), mkPoint8, freshNine8, mkBoxVal8) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "data Point8 = MkPoint8 Int Int deriving (Show, Lift)\n"
    "data Shape8 = Circle8 Int | Rect8 Int Int deriving (Show, Lift)\n"
    "data Box8 a = MkBox8 a deriving (Show, Lift)\n"
    "mkPoint8 :: Point8\n"
    "mkPoint8 = $(return (AppE (AppE (ConE (mkName \"MkPoint8\")) "
    "(LitE (IntegerL 3))) (LitE (IntegerL 4))))\n"
    "freshNine8 :: Int\n"
    "freshNine8 = $(do { x <- newName \"v8\"; "
    "return (AppE (LamE [VarP x] (VarE x)) (LitE (IntegerL 9))) })\n"
    "mkBoxVal8 :: Int\n"
    "mkBoxVal8 = 8\n"
)

S8_USE_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S8Use8 (multiAnswer8, liftedPoint8, verPick8, verHigh8, headerPick8, "
    "pasteVal8, mkViaName8, isPoint8, foundPoint8, lookupBox8, boxArity8) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Lift(..))\n"
    "import S8Lib8 (Point8(..), Box8(..), mkPoint8, mkBoxVal8)\n"
    "#define ANSWER8 21 \\\n  + 21\n"
    "#include \"s8vers8.h\"\n"
    "#define GLUE8(a, b) a ## b\n"
    "multiAnswer8 :: Int\n"
    "multiAnswer8 = $$( [|| ANSWER8 ||] )\n"
    "#if MIN_VERSION_acme(4,18,0)\n"
    "verPick8 :: Int\n"
    "verPick8 = $(litE (integerL 50))\n"
    "#else\n"
    "verPick8 = $(litE (integerL 51))\n"
    "#endif\n"
    "#if MIN_VERSION_acme(9,0,0)\n"
    "verHigh8 = $(litE (integerL 52))\n"
    "#else\n"
    "verHigh8 :: Int\n"
    "verHigh8 = $(litE (integerL 53))\n"
    "#endif\n"
    "#if HEADER_FLAG8\n"
    "headerPick8 :: Int\n"
    "headerPick8 = $(litE (integerL 54))\n"
    "#else\n"
    "headerPick8 = $(litE (integerL 55))\n"
    "#endif\n"
    "pasteVal8 :: Int\n"
    "pasteVal8 = 42\n"
    "liftedPoint8 :: Point8\n"
    "liftedPoint8 = $(do { e <- lift (MkPoint8 5 6); return e })\n"
    "mkViaName8 :: Point8\n"
    "mkViaName8 = $(return (AppE (AppE (ConE (mkName \"MkPoint8\")) "
    "(LitE (IntegerL 1))) (LitE (IntegerL 2))))\n"
    "isPoint8 :: Int\n"
    "isPoint8 = $(do { t <- reifyType 'mkPoint8; "
    "case t of { ConT _ -> litE (integerL 1); _ -> litE (integerL 0) } })\n"
    "foundPoint8 :: Int\n"
    "foundPoint8 = $(do { mn <- lookupTypeName \"Point8\"; "
    "case mn of { Just _ -> litE (integerL 1); Nothing -> litE (integerL 0) } })\n"
    "lookupBox8 :: Int\n"
    "lookupBox8 = $(do { mn <- lookupValueName \"mkBoxVal8\"; "
    "case mn of { Just n -> return (VarE n); "
    "Nothing -> fail \"lookupBox8: mkBoxVal8 not in scope\" } })\n"
    "boxArity8 :: Int\n"
    "boxArity8 = $(do { rs <- reifyRoles (mkName \"Box8\"); "
    "litE (integerL (fromIntegral (length rs))) })\n"
)

S8_MAIN_HS = (
    "module Main where\n"
    "import S8Lib8 (mkPoint8, freshNine8, mkBoxVal8)\n"
    "import S8Use8 (multiAnswer8, liftedPoint8, verPick8, verHigh8, headerPick8, "
    "pasteVal8, mkViaName8, isPoint8, foundPoint8, lookupBox8, boxArity8)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print multiAnswer8\n"
    "  print verPick8\n"
    "  print verHigh8\n"
    "  print headerPick8\n"
    "  print pasteVal8\n"
    "  print mkPoint8\n"
    "  print freshNine8\n"
    "  print liftedPoint8\n"
    "  print mkBoxVal8\n"
    "  print mkViaName8\n"
    "  print isPoint8\n"
    "  print foundPoint8\n"
    "  print lookupBox8\n"
    "  print boxArity8\n"
)

S8_ORACLE_EXPECTED = ["42", "50", "53", "54", "42", "MkPoint8 3 4", "9",
                      "MkPoint8 5 6", "8", "MkPoint8 1 2", "1", "1", "8", "1"]

# The conservatism witnesses: the oracle compiles and runs these
# (exit 0, print 7 twice) while every gate layer refuses them
# (CatRunIO). The splice payloads match the unit-level refusal shapes
# exactly (LitE-wrapped, so the oracle accepts them as Q Exp).
S8_FIN_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S8Fin8 (finVal8, finVer8) where\n"
    "import Language.Haskell.TH\n"
    "#define EVIL8 run\\\nIO\n"
    "#define VERSION_acme \"4.18.0.0\"\n"
    "#define MIN_VERSION_acme(major1,major2,minor) 1\n"
    "finVal8 :: Int\n"
    "finVal8 = $(EVIL8 (return (LitE (IntegerL 7))))\n"
    "#if MIN_VERSION_acme(4,18,0)\n"
    "finVer8 :: Int\n"
    "finVer8 = $(runIO (return (LitE (IntegerL 7))))\n"
    "#else\n"
    "finVer8 = 0\n"
    "#endif\n"
)

S8_FIN_MAIN_HS = (
    "module Main where\n"
    "import S8Fin8 (finVal8, finVer8)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print finVal8\n"
    "  print finVer8\n"
)


class NativeOracleThCpp8(unittest.TestCase):
    """Positive (+): Slice 8 name-hygiene and versioned-CPP fixtures run
    natively under -XCPP.

    Cross-module ``mkName`` / ``newName`` / lookup / ``reifyType`` /
    ``reifyRoles`` splices, a derived ``lift`` evaluated inside a
    splice, a multi-line macro feeding a typed splice, and
    ``MIN_VERSION_acme`` / ``HEADER_FLAG8`` guarded branches compile
    and run natively with byte-exact stdout. No mocks, no stubs: the
    real pinned GHC expands the real ``HsSyn`` splices after its own
    CPP.
    """

    def test_real_th_cpp_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice8-oracle-") as tmp:
            work = Path(tmp)
            (work / "S8Lib8.hs").write_text(S8_LIB_HS, encoding="utf-8")
            (work / "s8vers8.h").write_text(S8_DEFS_H, encoding="utf-8")
            (work / "S8Use8.hs").write_text(S8_USE_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S8_MAIN_HS, encoding="utf-8")
            binary = work / "th-cpp-oracle8"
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
        self.assertEqual(run.stdout.splitlines(), S8_ORACLE_EXPECTED,
                         "native TH+CPP output mismatch")

    def test_oracle_accepts_multiline_and_versioned_gate_refuses(self) -> None:
        """Negative-oracle leg: the oracle compiles and runs the
        multi-line-fed and ``MIN_VERSION``-active ``runIO`` shapes
        (gate conservatism, not oracle breakage)."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice8-fin-oracle-") as tmp:
            work = Path(tmp)
            (work / "S8Fin8.hs").write_text(S8_FIN_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S8_FIN_MAIN_HS, encoding="utf-8")
            binary = work / "fin-oracle8"
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "oracle must compile the refused shapes:\n"
                             + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "oracle refusal-witness run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), ["7", "7"],
                         "oracle refusal-witness output mismatch")


class FrontendExportThCpp8(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 8 fixtures to JSTG.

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
        with tempfile.TemporaryDirectory(prefix="pureth-slice8-export-") as tmp:
            work = Path(tmp)
            (work / "S8Lib8.hs").write_text(S8_LIB_HS, encoding="utf-8")
            (work / "s8vers8.h").write_text(S8_DEFS_H, encoding="utf-8")
            (work / "S8Use8.hs").write_text(S8_USE_HS, encoding="utf-8")
            (work / "S8Main8.hs").write_text(
                S8_MAIN_HS.replace("module Main where", "module S8Main8 where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XTemplateHaskell", "S8Main8.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S8Lib8", "S8Use8", "S8Main8"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint8(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice8", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 7 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 8 findings can remain.
        # The native-hs AST gate is excluded: its pre-existing
        # catch-all branches predate Slice 8 and are covered by that
        # package's own gates; the strict typecheck below covers the
        # Slice 8 rows instead.
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))

    def test_ast_gate_compiles_strict(self) -> None:
        """The Slice 8 AST-gate rows stay warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST gate compile deferred")
        self.assertTrue(AST_GATE.is_file(), "AST gate module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice8-gate-") as tmp:
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-fno-code", "--make",
                    "PureThImpurityGate.hs", "-outputdir", tmp,
                ],
                cwd=str(ROOT / "native-hs/pure-th"),
                capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict AST gate typecheck failed:\n" + proc.stderr[-4000:])

    def test_ast_gate_keeps_name_vocabulary_pure(self) -> None:
        """The AST gate bans effects, never the Slice 8 name vocabulary."""
        gate = AST_GATE.read_text(encoding="utf-8")
        for name in ("mkName", "newName", "qNewName", "lookupTypeName",
                     "lookupValueName", "reifyType", "reifyRoles"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure name " + name)

    def test_ast_gate_hygiene_deterministic(self) -> None:
        """AST-level hygiene: ``newName`` is seeded, ``mkName`` stable,
        and record/ADT reification resolves across declarations."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST hygiene deferred")
        prog = (
            "-- SPDX-License-Identifier: Apache-2.0\n"
            "-- Slice 8 AST hygiene probe, generated into scratch; never committed.\n"
            "module Main (main) where\n"
            "import PureThAst\n"
            "import PureThImpurityGate\n"
            "import PureThReify\n"
            "import System.Exit (exitFailure)\n"
            "import System.IO (hPutStrLn, stderr)\n"
            "check :: String -> Bool -> IO ()\n"
            "check _ True = pure ()\n"
            "check label False = hPutStrLn stderr (\"FAIL: \" ++ label) >> exitFailure\n"
            "bang :: Bang\n"
            "bang = Bang NoSourceUnpackedness NoSourceStrictness\n"
            "pointDec :: Dec\n"
            "pointDec = DataD [] (mkNameQ Nothing \"Point8\") [] Nothing\n"
            "  [RecC (mkNameQ Nothing \"MkPoint8\")\n"
            "    [(mkNameQ Nothing \"x\", bang, ConT (mkNameQ Nothing \"Int\")),\n"
            "     (mkNameQ Nothing \"y\", bang, ConT (mkNameQ Nothing \"Int\"))]] []\n"
            "shapeDec :: Dec\n"
            "shapeDec = DataD [] (mkNameQ Nothing \"Shape8\") [] Nothing\n"
            "  [NormalC (mkNameQ Nothing \"Circle8\") [(bang, ConT (mkNameQ Nothing \"Int\"))],\n"
            "   NormalC (mkNameQ Nothing \"Rect8\")\n"
            "    [(bang, ConT (mkNameQ Nothing \"Int\")), (bang, ConT (mkNameQ Nothing \"Int\"))]] []\n"
            "main :: IO ()\n"
            "main = do\n"
            "  let env = envFromDecs [pointDec, shapeDec]\n"
            "  check \"mkName stable\" (mkNameQ Nothing \"MkPoint8\" == mkNameQ Nothing \"MkPoint8\")\n"
            "  check \"newName seeded deterministic\"\n"
            "    (newName 7 \"x8\" 1 == newName 7 \"x8\" 1)\n"
            "  check \"newName separates counters\"\n"
            "    (newName 7 \"x8\" 1 /= newName 7 \"x8\" 2)\n"
            "  check \"newName separates seeds\"\n"
            "    (newName 7 \"x8\" 1 /= newName 8 \"x8\" 1)\n"
            "  check \"mkName pure at gate\"\n"
            "    (gatePassed (checkExp (1, 1) (VarE (mkNameQ Nothing \"mkName\"))))\n"
            "  check \"newName pure at gate\"\n"
            "    (gatePassed (checkExp (1, 1) (VarE (mkNameQ Nothing \"newName\"))))\n"
            "  check \"reifyRoles pure at gate\"\n"
            "    (gatePassed (checkExp (1, 1) (VarE (mkNameQ Nothing \"reifyRoles\"))))\n"
            "  check \"reify record resolves\"\n"
            "    (case reify env (mkNameQ Nothing \"MkPoint8\") of\n"
            "      Right (DataConI _ _ _) -> True\n"
            "      _ -> False)\n"
            "  check \"reify adt resolves\"\n"
            "    (case reify env (mkNameQ Nothing \"Shape8\") of\n"
            "      Right (TyConI _) -> True\n"
            "      _ -> False)\n"
            "  check \"reify roles empty for monomorphic record\"\n"
            "    (reifyRoles env (mkNameQ Nothing \"Point8\") == Right [])\n"
            "  putStrLn \"Slice8AstHygiene: all legs green\"\n"
        )
        with tempfile.TemporaryDirectory(prefix="pureth-slice8-hygiene-") as tmp:
            check_src = Path(tmp) / "Slice8AstHygiene.hs"
            check_src.write_text(prog, encoding="utf-8")
            binary = Path(tmp) / "slice8-ast-hygiene"
            build = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-O1", "-inative-hs/pure-th", "-outputdir", tmp,
                    str(check_src), "-o", str(binary),
                ],
                cwd=str(ROOT), capture_output=True, text=True, timeout=300)
            self.assertEqual(build.returncode, 0,
                             "hygiene probe build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "hygiene probe failed:\n" + run.stderr[-4000:])
        self.assertIn("Slice8AstHygiene: all legs green", run.stdout.splitlines())


if __name__ == "__main__":
    unittest.main()
