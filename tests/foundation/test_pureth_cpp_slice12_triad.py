# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 12: cached ``#include`` DAGs, VA-ANSI rendering, reify descriptors.

Advances the Slice 11 gate (comment-aware CPP, ``##`` pasting, typed
quotes, expansion budgets) toward real Stackage 9.14 packages and the
upstream ``testsuite/tests/th/`` shapes named in the slice: layered
quote-``#include`` graphs resolved across the relative directory and
``-I`` search dirs, variadic packs stringified and comma-swallowed,
and declarations reified across dependent local modules -- while every
effect stays fail-closed.

* Include DAGs: quote-include names normalize lexically
  (``a/../b.h`` unifies with ``b.h``) and order into a deterministic
  dependency list (``includeDepOrder``). A normalized edge target with
  no entry reports ``missing include`` and a back edge reports
  ``cyclic include``; the driver resolves the same normalized names
  across the relative directory and ``-I`` search dirs and fails
  closed under ``CatCppError`` on a missing or cyclic quote-include
  (angle includes keep deferring to the frontend). The unit cache key
  (``unitCacheKeyIncludes``) folds the transitive ``#include``
  content hashes (FNV-1a) into the key, so a header edit always splits
  the cache while a rename that normalizes equal never does.
* VA-ANSI rendering: a variadic body substitutes the joined trailing
  pack for ``__VA_ARGS__``, stringifies it after ``#``
  (``#__VA_ARGS__``, blanks tolerated), and comma-swallows
  (``, ## __VA_ARGS__``: the comma dies with an empty trailing pack
  and survives as ``, args`` otherwise), exactly as ``clang -E``
  renders each shape. A fixed-arity body mentioning
  ``__VA_ARGS__`` stays verbatim, so it can only refuse, never pass.
* Reify descriptors: ``pureReifyQueries`` names the pure reification
  descriptors (``qReify``, ``reify``, ``qLookupName``,
  ``reifyInstances``) over already-loaded interface metadata, while
  ``runIO``, ``unsafePerformIO``, ``qAddForeignFile*``, and ``qRunIO``
  aliases keep their fail-closed refusals and self-referential macro
  bombs keep the Slice 11 budget refusal.

Oracle scope (INV-TEST-002: verified facts, labelled as such):

* Pinned GHC 9.14 (traditional mode) substitutes plain variadic packs
  byte-for-byte with the gate (``FIRST12(1, 2, 3)`` to ``1``,
  ``REST12(0, 1, 2)`` to `` 1, 2``, ``EMPTYV12(9, 8)`` to ``0``) but
  leaves ``##`` / ``#`` operators verbatim (``LOGV12("x")`` to
  ``printf("x", ## )``, ``STRV12(hello world)`` to ``#hello world``).
  The GHC-compiled native fixtures therefore use only operator-free
  variadic shapes; the swallow/stringify shapes are pinned at the
  gate-unit level and differentially against ``clang -E`` below.
* ``clang -E`` renders every Slice 12 VA shape byte-for-byte with the
  gate: ``LOGV12(x)`` to ``printf(x)``, ``LOGV12(x, 1, 2)`` to
  ``printf(x, 1, 2)``, ``STRV12(hello world)`` to ``"hello world"``,
  ``SHOWV12(9)`` to ``9``, ``SHOWV12(8, 7)`` to ``8, 7`` (probed
  ``clang version`` on PATH during slice development; the exact
  outputs are asserted, with bare-word arguments on both sides since
  the gate's Haskell-aware masking blanks string-literal contents
  before expansion). The one residual divergence is the
  pre-existing Slice 10 verbatim join: ``PLAINV12(0, 1, 2)`` renders
  ``0  1, 2`` through the gate (matching pinned GHC ``f2 =  1, 2``)
  but ``0 1, 2`` through ``clang -E`` (whitespace normalization).
* The vendored ``cpphs`` ANSI oracle never expands ``...`` macros:
  every variadic call site stays verbatim on both ``lang`` settings.
  The gate's ANSI expansion is asserted, and the ``cpphs`` verbatim
  output is asserted as the documented divergence (guarding against
  silent oracle drift, exactly like the Slice 11 paste-fed ``#if``
  leg).

Regression: Slice 11 mishandled every Slice 12 shape below. A blank
``# __VA_ARGS__`` stringify stayed verbatim (``STRSP12_BAD`` now
renders ``"hello"``). A ``, ## __VA_ARGS__`` comma-swallow stayed
verbatim (``SWALLOW12_BAD`` now renders ``printf("x")`` with an empty
pack and ``printf("x", 1, 2)`` with arguments). A missing or cyclic
quote-include passed silently at the driver gate (``MISSING12_BAD``
and ``CYCLIC12_BAD`` now refuse under ``CatCppError`` with direct and
``via`` attribution). Slice 11 verdicts that already agreed
(comment-hidden directives inert, pasted ``runIO`` refused, paste-fed
``#if`` pure branch live, dangling ``##`` refused, macro bombs
budgeted) are re-pinned unchanged.

Positive (+): joined, swallowed, and stringified pure macros,
swallow-fed ``#if`` guards, resolved include chains (relative and
``-I``), layered threading, comment/string decoys, and pure
``qReify`` / ``reify`` / ``qLookupName`` / ``reifyInstances`` splices
pass on both sides with no subprocess, no socket, and no ``iserv``;
cache keys stay deterministic, order-insensitive, content-sensitive,
and rename-unifying, checked against the independent Python oracle
(``expected_key_includes``); the GHC-safe subset executes for real
under the pinned 9.14 oracle (``S12_ORACLE_EXPECTED``, byte-exact),
including operator-free variadic substitution, ``USE_FEAT12``-guarded
branches, cross-module ``reify`` / ``qLookupName`` /
``reifyInstances`` queries, and a header-fed program that
additionally runs on the JVM with ``-I`` search dirs when installed
pipeline resources are present.

Negative (-): missing and cyclic quote-includes, swallow-fed
``runIO`` (empty and non-empty packs), stringified ``runIO``,
``qRunIO`` aliases, ``unsafePerformIO``, ``qAddForeignFile`` /
``qAddForeignFilePath``, reify-adjacent ``runIO``, recursive and
exponential macro bombs, and dangling ``##`` fail closed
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

# (label, module name, source): pure Slice 12 shapes, all must pass the
# header-blind unit verdict on both sides.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper12",
     "module Helper12 where\nmkTwo12 = 1 + 2\n"),
    ("va-join-pure", "VaJoin12",
     "module VaJoin12 where\nimport Language.Haskell.TH\n"
     "#define FIRST12(a, ...) a\n"
     "#define REST12(a, ...) __VA_ARGS__\n"
     "#define EMPTYV12(...) 0\n"
     "f1 = FIRST12(1, 2, 3)\n"
     "f2 = REST12(0, 1, 2)\n"
     "f3 = EMPTYV12(9, 8)\n"
     "val12 = $(litE (integerL 1))\n"),
    ("va-swallow-empty", "VaSwallowEmpty12",
     "module VaSwallowEmpty12 where\nimport Language.Haskell.TH\n"
     "#define LOGV12(fmt, ...) printf(fmt, ## __VA_ARGS__)\n"
     "a12 = LOGV12(x)\n"
     "val12 = $(litE (integerL 1))\n"),
    ("va-swallow-args", "VaSwallowArgs12",
     "module VaSwallowArgs12 where\nimport Language.Haskell.TH\n"
     "#define LOGV12(fmt, ...) printf(fmt, ## __VA_ARGS__)\n"
     "b12 = LOGV12(x, 1, 2)\n"
     "val12 = $(litE (integerL 1))\n"),
    ("va-stringify", "VaStringify12",
     "module VaStringify12 where\nimport Language.Haskell.TH\n"
     "#define STRV12(...) #__VA_ARGS__\n"
     "c12 = STRV12(hello world)\n"
     "val12 = $(litE (integerL 1))\n"),
    ("va-stringify-blank", "VaStringifyBlank12",
     "module VaStringifyBlank12 where\nimport Language.Haskell.TH\n"
     "#define STRB12(...) # __VA_ARGS__\n"
     "c12 = STRB12(hello)\n"
     "val12 = $(litE (integerL 1))\n"),
    ("va-paste-still", "VaPaste12",
     "module VaPaste12 where\nimport Language.Haskell.TH\n"
     "#define CAT12(a, b) a ## b\n"
     "val12 = $(litE (integerL CAT12(4, 2)))\n"),
    ("va-if-flag", "VaIfFlag12",
     "module VaIfFlag12 where\nimport Language.Haskell.TH\n"
     "#define FLAG12(on, ...) on\n"
     "#if FLAG12(1, 9)\n"
     "good12 = $(litE (integerL 1))\n"
     "#else\n"
     "bad12 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#endif\n"),
    ("va-if-zero", "VaIfZero12",
     "module VaIfZero12 where\nimport Language.Haskell.TH\n"
     "#define ZERO12(...) 0\n"
     "#if ZERO12(anything)\n"
     "bad12 = $(runIO (return (LitE (IntegerL 7))))\n"
     "#else\n"
     "good12 = $(litE (integerL 2))\n"
     "#endif\n"),
    ("inc-pure", "IncPure12",
     "module IncPure12 where\nimport Language.Haskell.TH\n"
     "#include \"defs12.h\"\n"
     "val12 = $(litE (integerL 1))\n"),
    ("inc-angle-pure", "IncAngle12",
     "module IncAngle12 where\nimport Language.Haskell.TH\n"
     "#include <sys12.h>\n"
     "val12 = $(litE (integerL 1))\n"),
    ("reify-qreify", "ReifyQ12",
     "module ReifyQ12 where\nimport Language.Haskell.TH\n"
     "val12 = $(do { mn <- qLookupName True \"foo12\"\n"
     "  ; case mn of { Just n -> qReify n >> litE (integerL 1)\n"
     "  ; Nothing -> litE (integerL 0) } })\n"),
    ("reify-instances", "ReifyInst12",
     "module ReifyInst12 where\nimport Language.Haskell.TH\n"
     "val12 = $(do { _ <- reifyInstances (mkName \"Eq\") [ConT (mkName \"Int\")]\n"
     "  ; litE (integerL 1) })\n"),
    ("reify-mixed", "ReifyMixed12",
     "module ReifyMixed12 where\nimport Language.Haskell.TH\n"
     "val12 = $(do { mn <- lookupTypeName \"Bar12\"\n"
     "  ; case mn of { Just n -> do { _ <- reify n; litE (integerL 1) }\n"
     "  ; Nothing -> litE (integerL 0) } })\n"),
    ("va-decoy", "VaDecoy12",
     "module VaDecoy12 where\nimport Language.Haskell.TH\n"
     "-- LOGV12(runIO (return (LitE (IntegerL 7))))\n"
     "s12 = \", ## __VA_ARGS__\"\n"
     "val12 = $(litE (integerL 1))\n"),
]

# (label, module name, source, banned token, category): Slice 12
# impure shapes, all refused at the header-blind unit level.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-swallow-runio-empty", "BadSwallowRunEmpty12",
     "module BadSwallowRunEmpty12 where\nimport Language.Haskell.TH\n"
     "#define APPLY12(f, ...) f, ## __VA_ARGS__\n"
     "val12 = $(APPLY12(runIO) (return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-swallow-runio-args", "BadSwallowRunArgs12",
     "module BadSwallowRunArgs12 where\nimport Language.Haskell.TH\n"
     "#define RUN12(f, ...) f(__VA_ARGS__)\n"
     "val12 = $(RUN12(runIO, return (LitE (IntegerL 7))))\n",
     "runIO", "CatRunIO"),
    ("bad-stringify-runio", "BadStrRun12",
     "module BadStrRun12 where\nimport Language.Haskell.TH\n"
     "#define STR12(x) #x\n"
     "s12 = STR12(runIO (return (LitE (IntegerL 7))))\n"
     "val12 = $(litE (integerL 1))\n",
     "runIO", "CatRunIO"),
    ("bad-qrunio", "BadQRun12",
     "module BadQRun12 where\nimport Language.Haskell.TH\n"
     "val12 = $(qRunIO getLine)\n",
     "qRunIO", "CatRunIO"),
    ("bad-unsafe", "BadUnsafe12",
     "module BadUnsafe12 where\nimport Language.Haskell.TH\n"
     "val12 = $(unsafePerformIO (return (LitE (IntegerL 1))))\n",
     "unsafePerformIO", "CatUnsafePerform"),
    ("bad-foreign-file", "BadForeignFile12",
     "module BadForeignFile12 where\nimport Language.Haskell.TH\n"
     "setup12 = $(do { qAddForeignFile \"c12\" \"o12\"; litE (integerL 1) })\n",
     "qAddForeignFile", "CatFileIO"),
    ("bad-foreign-file-path", "BadForeignFilePath12",
     "module BadForeignFilePath12 where\nimport Language.Haskell.TH\n"
     "setup12 = $(do { qAddForeignFilePath \"c12\" \"o12\"; litE (integerL 1) })\n",
     "qAddForeignFilePath", "CatFileIO"),
    ("bad-reify-io", "BadReifyIo12",
     "module BadReifyIo12 where\nimport Language.Haskell.TH\n"
     "val12 = $(do { _ <- qReify (mkName \"Foo12\"); runIO (return (LitE (IntegerL 1))) })\n",
     "runIO", "CatRunIO"),
    ("bad-bomb", "BadBomb12",
     "module BadBomb12 where\nimport Language.Haskell.TH\n"
     "#define BOMB12 BOMB12 BOMB12\nval12 = $(BOMB12)\n",
     "error", "CatCppError"),
    ("bad-dangle", "BadDangle12",
     "module BadDangle12 where\nimport Language.Haskell.TH\n"
     "#define DANGLE12 ## foo\nval12 = $(litE (integerL 1))\n",
     "error", "CatCppError"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The Slice 12 regression reproducers. Slice 11 left a blank
# ``# __VA_ARGS__`` stringify verbatim (``STRSP12_BAD`` now renders
# ``"hello"``), left ``, ## __VA_ARGS__`` verbatim (``SWALLOW12_BAD``
# now renders ``printf("x")`` with an empty pack and
# ``printf("x", 1, 2)`` with arguments), and passed missing/cyclic
# quote-includes silently at the driver gate (``MISSING12_BAD`` and
# ``CYCLIC12_BAD`` now refuse under ``CatCppError``). Slice 11
# verdicts that already agreed (comment-hidden directives inert,
# pasted ``runIO`` refused, dangling ``##`` refused, macro bombs
# budgeted) are re-pinned unchanged.
STRSP12_BAD = (
    "module StrSp12 where\nimport Language.Haskell.TH\n"
    "#define STRB12(...) # __VA_ARGS__\n"
    "c12 = STRB12(hello)\n"
    "val12 = $(litE (integerL 1))\n"
)
SWALLOW12_BAD = (
    "module Swallow12 where\nimport Language.Haskell.TH\n"
    "#define LOGV12(fmt, ...) printf(fmt, ## __VA_ARGS__)\n"
    "a12 = LOGV12(x)\n"
    "b12 = LOGV12(x, 1, 2)\n"
    "val12 = $(litE (integerL 1))\n"
)
MISSING12_BAD = (
    "module Missing12 where\nimport Language.Haskell.TH\n"
    "#include \"nope12.h\"\n"
    "val12 = $(litE (integerL 1))\n"
)
CYCLIC12_A = '#include "cycB12.h"\n#define A12 1\n'
CYCLIC12_B = '#include "cycA12.h"\n#define B12 2\n'
CYCLIC12_TOP = (
    "module Cyclic12 where\nimport Language.Haskell.TH\n"
    "#include \"cycA12.h\"\n"
    "val12 = $(litE (integerL 1))\n"
)
COMMENT_ERR12_BAD = (
    "{-\n#error boom twelve\n-}\n"
    "module CommentErr12 where\nimport Language.Haskell.TH\n"
    "val12 = $(litE (integerL 1))\n"
)
PASTE_EV12_BAD = (
    "module BadPasteEv12 where\nimport Language.Haskell.TH\n"
    "#define CAT12(a, b) a ## b\n"
    "val12 = $(CAT12(run,IO) (return (LitE (IntegerL 7))))\n"
)

# The threaded header: a swallow macro plus a feature flag, folded
# into the includer environment by ``threadHeaderDefinesFull`` on both
# sides.
HDR12_TEXT = (
    "#define CATV12(fmt, ...) fmt, ## __VA_ARGS__\n"
    "#define USE_FEAT12 1\n"
)

# Threaded fixture: the verdict flips once the header defines arrive
# (header-blind: the ``#else`` runIO refuses).
THREAD_SWALLOW12 = (
    "#if USE_FEAT12\n"
    "v12 = CATV12(40, 2)\n"
    "good = $(litE (integerL 1))\n"
    "#else\nbad = $(runIO (return (LitE (IntegerL 7))))\n#endif\n"
)

# VA photons: the swallow shapes checked hook-against-hook and, for
# the byte-equal subset, against the ``clang -E`` oracle leg.
SWALLOW12_FUNCS: list[tuple[str, tuple[list[str], str]]] = [
    ("LOGV12", (["fmt", "..."], "printf(fmt, ## __VA_ARGS__)")),
    ("STRV12", (["..."], "#__VA_ARGS__")),
    ("SHOWV12", (["fmt", "..."], "fmt, ## __VA_ARGS__")),
    ("PLAINV12", (["fmt", "..."], "fmt __VA_ARGS__")),
]
SWALLOW12_SHAPE = (
    "#define LOGV12(fmt, ...) printf(fmt, ## __VA_ARGS__)\n"
    "#define STRV12(...) #__VA_ARGS__\n"
    "#define SHOWV12(fmt, ...) fmt, ## __VA_ARGS__\n"
    "#define PLAINV12(fmt, ...) fmt __VA_ARGS__\n"
    "a = LOGV12(x)\n"
    "b = LOGV12(x, 1, 2)\n"
    "c = STRV12(hello world)\n"
    "d = SHOWV12(9)\n"
    "e = SHOWV12(8, 7)\n"
    "f = PLAINV12(0, 1, 2)\n"
)
# The gate expansion of the content lines above (``clang -E``
# byte-equal on every row but the last: the gate keeps the Slice 10
# verbatim join there while clang normalizes argument whitespace).
SWALLOW12_EXPECTED = [
    'a = printf(x)',
    'b = printf(x, 1, 2)',
    'c = "hello world"',
    'd = 9',
    'e = 8, 7',
    'f = 0  1, 2',
]
CLANG12_EXPECTED = [
    'a = printf(x)',
    'b = printf(x, 1, 2)',
    'c = "hello world"',
    'd = 9',
    'e = 8, 7',
    'f = 0 1, 2',
]

# Key photons: a directive-free source with the exact rendering
# checked against the independent Python oracle (``expected_key``),
# and an include-bearing source whose key must equal the key of its
# rename-unified spelling, split on content edits, and ignore define
# order, all checked hook-against-hook and against the include-aware
# oracle (``expected_key_includes``).
KEY_PLAIN_MOD = "KeyMod12"
KEY_PLAIN_SRC = "module KeyMod12 where\nval = $(litE (integerL 1))"
KEY_INC_MOD = "KeyInc12"
KEY_INC_SRC = (
    "#include \"defs12.h\"\n"
    "module KeyInc12 where\nval = VAL12H\n"
)
KEY_INC_HEADERS: list[tuple[str, str]] = [
    ("defs12.h", "#define VAL12H 41\n"),
]
# The gate text the key folds: directive lines never reach the gate,
# so the oracle strips the ``#include`` line exactly as the hook does.
KEY_INC_GATE = "module KeyInc12 where\nval = VAL12H\n"


def expected_key(mod: str, defines: list[tuple[str, str]], gate: str) -> str:
    """Independent Python oracle for ``unitCacheKey`` rendering."""
    rendered = "".join(name + "=" + body + ";" for name, body in sorted(defines))
    return mod + "\0" + rendered + "\0" + gate.rstrip("\n")


def _fnv1a_py(text: str) -> str:
    """Independent Python oracle for 64-bit FNV-1a over UTF-8 bytes."""
    digest = 0xCBF29CE484222325
    for byte in text.encode("utf-8"):
        digest ^= byte
        digest = (digest * 0x100000001B3) % (1 << 64)
    return "%016x" % digest


def _normalize_py(path: str) -> str:
    """Independent Python oracle for ``normalizeIncludePath``."""
    absolute = path.startswith("/")
    norm: list[str] = []
    for seg in path.split("/"):
        if seg == "" or seg == ".":
            continue
        elif seg == "..":
            if norm and norm[-1] != "..":
                norm.pop()
            else:
                norm.append("..")
        else:
            norm.append(seg)
    if not norm:
        return "/" if absolute else ""
    joined = "/".join(norm)
    return "/" + joined if absolute else joined


def expected_key_includes(
    mod: str,
    defines: list[tuple[str, str]],
    funcs: list[tuple[str, tuple[list[str], str]]],
    headers: list[tuple[str, str]],
    gate: str,
) -> str:
    """Independent Python oracle for ``unitCacheKeyIncludes`` rendering."""
    pairs = [(name, name + "=" + body + ";") for name, body in defines]
    pairs += [
        (name, name + "(" + ",".join(params) + ")=" + fbody + ";")
        for name, (params, fbody) in funcs
    ]
    rendered = "".join(rendered for _, rendered in sorted(pairs))
    hashed: dict[str, str] = {}
    for name, content in headers:
        normed = _normalize_py(name)
        if normed not in hashed:
            hashed[normed] = normed + "=" + _fnv1a_py(content) + ";"
    inc = "".join(hashed[name] for name in sorted(hashed))
    return mod + "\0" + rendered + "\0" + inc + "\0" + gate.rstrip("\n")


def _hs_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _hs_id(label: str) -> str:
    return label.replace("-", "_")


def _hs_check_program() -> str:
    """Generate the Haskell discriminator from the shared corpus."""
    lines = [
        "-- SPDX-License-Identifier: Apache-2.0",
        "-- Discriminator for Slice 12, generated into scratch; never committed.",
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
    for const in ("STRSP12_BAD", "SWALLOW12_BAD", "COMMENT_ERR12_BAD", "PASTE_EV12_BAD"):
        lines.append(_hs_id(const.lower()) + " :: String")
    lines.append("strsp12_bad = " + '"' + _hs_escape(STRSP12_BAD) + '"')
    lines.append("swallow12_bad = " + '"' + _hs_escape(SWALLOW12_BAD) + '"')
    lines.append("comment_err12_bad = " + '"' + _hs_escape(COMMENT_ERR12_BAD) + '"')
    lines.append("paste_ev12_bad = " + '"' + _hs_escape(PASTE_EV12_BAD) + '"')
    lines.append("hdr12 :: String")
    lines.append("hdr12 = " + '"' + _hs_escape(HDR12_TEXT) + '"')
    lines.append("thread_swallow12 :: String")
    lines.append("thread_swallow12 = " + '"' + _hs_escape(THREAD_SWALLOW12) + '"')
    lines.append("swallow12_shape :: String")
    lines.append("swallow12_shape = " + '"' + _hs_escape(SWALLOW12_SHAPE) + '"')
    lines.append("key_plain_src :: String")
    lines.append("key_plain_src = " + '"' + _hs_escape(KEY_PLAIN_SRC) + '"')
    lines.append("key_inc_src :: String")
    lines.append("key_inc_src = " + '"' + _hs_escape(KEY_INC_SRC) + '"')
    lines.append("logvName :: String")
    lines.append("logvName = \"LOGV12\"")
    lines.append("logvDef :: ([String], String)")
    lines.append("logvDef = ([\"fmt\", \"...\"], \"printf(fmt, ## __VA_ARGS__)\")")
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
        "    (fphSplicePureTh pureThSpliceHooks \"Helper12\" src_helper_free",
        "      == Right src_helper_free)",
        "  check \"chained noop identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper12\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"reify vocabulary named\"",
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
        "  check \"normalize parent\"",
        "    (normalizeIncludePath \"a/../b.h\" == \"b.h\")",
        "  check \"normalize dot\"",
        "    (normalizeIncludePath \"sub/./x.h\" == \"sub/x.h\")",
        "  check \"normalize slashes\"",
        "    (normalizeIncludePath \"a//b.h\" == \"a/b.h\")",
        "  check \"normalize escape stays\"",
        "    (normalizeIncludePath \"../x.h\" == \"../x.h\")",
        "  check \"normalize absolute\"",
        "    (normalizeIncludePath \"/a/../b.h\" == \"/b.h\")",
        "  check \"normalize trailing slash\"",
        "    (normalizeIncludePath \"a/b/\" == \"a/b\")",
        "  check \"normalize idempotent\"",
        "    (normalizeIncludePath (normalizeIncludePath \"a/../b.h\") == \"b.h\")",
        "  check \"dep order diamond\"",
        "    (includeDepOrder [(\"top.h\", [\"a.h\", \"b.h\"]), (\"a.h\", [\"leaf.h\"]),",
        "      (\"b.h\", [\"leaf.h\"]), (\"leaf.h\", [])]",
        "      == Right [\"leaf.h\", \"a.h\", \"b.h\", \"top.h\"])",
        "  check \"dep order unifies spellings\"",
        "    (includeDepOrder [(\"top.h\", [\"sub/../b.h\"]), (\"b.h\", [])]",
        "      == Right [\"b.h\", \"top.h\"])",
        "  check \"dep order missing\"",
        "    (includeDepOrder [(\"a.h\", [\"deep/../missing.h\"]), (\"b.h\", [])]",
        "      == Left \"missing include \\\"missing.h\\\" (included from \\\"a.h\\\")\")",
        "  check \"dep order cycle\"",
        "    (includeDepOrder [(\"a.h\", [\"b.h\"]), (\"b.h\", [\"a.h\"])]",
        "      == Left \"cyclic include \\\"a.h\\\" -> \\\"b.h\\\" -> \\\"a.h\\\"\")",
        "  check \"dep order deterministic\"",
        "    (includeDepOrder [(\"a.h\", [\"b.h\"]), (\"b.h\", [])]",
        "      == includeDepOrder [(\"a.h\", [\"b.h\"]), (\"b.h\", [])])",
        "  check \"fnv empty vector\"",
        "    (fnv1aHash \"\" == \"cbf29ce484222325\")",
        "  check \"fnv foobar vector\"",
        "    (fnv1aHash \"foobar\" == \"85944171f73967e8\")",
        "  check \"fnv deterministic\"",
        "    (fnv1aHash \"defs12.h:#define VAL12H 41\"",
        "      == fnv1aHash \"defs12.h:#define VAL12H 41\")",
        "  check \"swallow empty pack\"",
        "    (applyVaCommaSwallow (Just \"\") \"printf(fmt, ## __VA_ARGS__)\"",
        "      == \"printf(fmt)\")",
        "  check \"swallow arguments\"",
        "    (applyVaCommaSwallow (Just \" 1, 2\") \"printf(fmt, ## __VA_ARGS__)\"",
        "      == \"printf(fmt, 1, 2)\")",
        "  check \"swallow tolerates blanks\"",
        "    (applyVaCommaSwallow (Just \"\") \"printf(fmt , ## __VA_ARGS__)\"",
        "      == \"printf(fmt )\")",
        "  check \"swallow fixed body verbatim\"",
        "    (applyVaCommaSwallow Nothing \"printf(fmt, ## __VA_ARGS__)\"",
        "      == \"printf(fmt, ## __VA_ARGS__)\")",
        "  check \"swallow shields strings\"",
        "    (applyVaCommaSwallow (Just \"\") \"\\\"a, ## __VA_ARGS__\\\"\"",
        "      == \"\\\"a, ## __VA_ARGS__\\\"\")",
        "  check \"stringify va through the gate\"",
        "    (\"c = \\\"hello world\\\"\" `isIn`",
        "      expandCppForGateFull [] [(\"STRV12\", ([\"...\"], \"#__VA_ARGS__\"))]",
        "      swallow12_shape)",
        "  check \"stringify blank hash through the gate\"",
        "    (\"c12 = \\\"hello\\\"\" `isIn`",
        "      expandCppForGateFull [] [(\"STRB12\", ([\"...\"], \"# __VA_ARGS__\"))]",
        "      strsp12_bad)",
        "  check \"swallow empty renders clang shape\"",
        "    (\"a12 = printf(x)\" `isIn`",
        "      expandCppForGateFull [] [(logvName, logvDef)] swallow12_bad)",
        "  check \"swallow args render clang shape\"",
        "    (\"b12 = printf(x, 1, 2)\" `isIn`",
        "      expandCppForGateFull [] [(logvName, logvDef)] swallow12_bad)",
        "  check \"paste still glues through the gate\"",
        "    (\"val12 = $(litE (integerL 42))\" `isIn`",
        "      expandCppForGateFull [] [(\"CAT12\", ([\"a\", \"b\"], \"a ## b\"))]",
        "      src_va_paste_still)",
        "  check \"triple hash stays verbatim\"",
        "    (\"###\" `isIn`",
        "      expandCppForGateFull [] [(\"T12\", ([\"x\"], \"x ### y\"))]",
        "      \"module T12 where\\nv = T12(1)\\n\")",
        "  check \"regression: blank stringify renders\"",
        "    (\"c12 = \\\"hello\\\"\" `isIn`",
        "      expandCppForGateFull [] [(\"STRB12\", ([\"...\"], \"# __VA_ARGS__\"))]",
        "      strsp12_bad)",
        "  check \"regression: comment error passes\"",
        "    (findImpurity comment_err12_bad == Nothing)",
        "  check \"regression: paste evasion refuses\"",
        "    (case findImpurity paste_ev12_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"regression: threaded swallow passes pure branch\"",
        "    (let (threadedEnv, threadedFuncs) = threadHeaderDefinesFull [] [] [hdr12]",
        "      in findImpurityWithFullEnv threadedEnv threadedFuncs thread_swallow12",
        "        == Nothing)",
        "  check \"regression: swallow header-blind still refuses\"",
        "    (case findImpurity thread_swallow12 of",
        "      Just hit -> hitSymbol hit == \"runIO\"",
        "      Nothing -> False)",
        "  check \"regression: threaded gate swallows\"",
        "    (let (threadedEnv, threadedFuncs) = threadHeaderDefinesFull [] [] [hdr12]",
        "      in \"v12 = 40, 2\" `isIn`",
        "        expandCppForGateFull threadedEnv threadedFuncs thread_swallow12)",
        "  check \"regression: bomb refuses under CatCppError\"",
        "    (case findImpurity src_bad_bomb of",
        "      Just hit -> hitCategory hit == \"CatCppError\" && hitSymbol hit == \"error\"",
        "      Nothing -> False)",
        "  check \"regression: bomb deterministic\"",
        "    (findImpurity src_bad_bomb == findImpurity src_bad_bomb)",
        "  check \"quote includes name quotes only\"",
        "    (quoteIncludes \"#include \\\"q12.h\\\"\\n#include <s12.h>\\n\"",
        "      == [\"q12.h\"])",
        "  check \"angle includes stay out of quotes\"",
        "    (includedFiles \"#include \\\"q12.h\\\"\\n#include <s12.h>\\n\"",
        "      == [\"q12.h\", \"s12.h\"])",
        "  check \"key deterministic\"",
        "    (unitCacheKeyIncludes \"M\" [] [] [] key_plain_src",
        "      == unitCacheKeyIncludes \"M\" [] [] [] key_plain_src)",
        "  check \"key normalizes define order\"",
        "    (unitCacheKeyIncludes \"M\" [(\"B\", Just \"2\"), (\"A\", Just \"1\")] [] []",
        "      key_plain_src",
        "      == unitCacheKeyIncludes \"M\" [(\"A\", Just \"1\"), (\"B\", Just \"2\")] [] []",
        "      key_plain_src)",
        "  check \"key strips trailing newlines\"",
        "    (unitCacheKeyIncludes \"M\" [] [] [] key_plain_src",
        "      == unitCacheKeyIncludes \"M\" [] [] [] (key_plain_src ++ \"\\n\\n\"))",
        "  check \"key covers gate text\"",
        "    (unitCacheKeyIncludes \"M\" [] [] [] key_plain_src",
        "      /= unitCacheKeyIncludes \"M\" [] [(logvName, logvDef)] [] key_plain_src)",
        "  check \"key covers header contents\"",
        "    (unitCacheKeyIncludes \"M\" [] [] [(\"defs12.h\", \"#define VAL12H 41\\n\")]",
        "      key_inc_src",
        "      /= unitCacheKeyIncludes \"M\" [] [] [(\"defs12.h\", \"#define VAL12H 42\\n\")]",
        "      key_inc_src)",
        "  check \"key unifies normalized renames\"",
        "    (unitCacheKeyIncludes \"M\" [] [] [(\"sub/../defs12.h\", \"#define VAL12H 41\\n\")]",
        "      key_inc_src",
        "      == unitCacheKeyIncludes \"M\" [] [] [(\"defs12.h\", \"#define VAL12H 41\\n\")]",
        "      key_inc_src)",
        "  check \"key ignores header order\"",
        "    (unitCacheKeyIncludes \"M\" [] []",
        "      [(\"b.h\", \"1\\n\"), (\"a.h\", \"2\\n\")] key_plain_src",
        "      == unitCacheKeyIncludes \"M\" [] []",
        "      [(\"a.h\", \"2\\n\"), (\"b.h\", \"1\\n\")] key_plain_src)",
        "  mapM_ putStrLn",
        "    [\"EXPANDVA \" ++ line | line <- lines",
        "      (expandCppForGateFull []",
        "        [(logvName, logvDef), (\"STRV12\", ([\"...\"], \"#__VA_ARGS__\")),",
        "          (\"SHOWV12\", ([\"fmt\", \"...\"], \"fmt, ## __VA_ARGS__\")),",
        "          (\"PLAINV12\", ([\"fmt\", \"...\"], \"fmt __VA_ARGS__\"))]",
        "        swallow12_shape),",
        "      not (null line), not (startsHash line)]",
        "  putStrLn (\"KEY plain \" ++ escapeKey (unitCacheKey \""
        + KEY_PLAIN_MOD + "\" [] key_plain_src))",
        "  putStrLn (\"KEY includes \" ++ escapeKey (unitCacheKeyIncludes \""
        + KEY_INC_MOD + "\" [] [] " + "[(\"defs12.h\", \"#define VAL12H 41\\n\")]"
        + " key_inc_src))",
        "  putStrLn \"regression: Slice 11 gap shapes refused at unit level\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 12 VA-ANSI, DAGs, and reify pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: missing, cyclic, swallow-fed, and bomb shapes fail closed\"")
    lines.append("  putStrLn \"Slice12SpliceCheck: all legs green\"")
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


def _expands_of(output: str) -> list[str]:
    rows: list[str] = []
    for line in output.splitlines():
        if line.startswith("EXPANDVA "):
            rows.append(line.split(" ", 1)[1])
    return rows


def _render_key_escaped(mod: str, defines: list[tuple[str, str]], gate: str) -> str:
    return expected_key(mod, defines, gate).replace("\0", "\\0").replace("\n", "\\n")


def _render_key_includes_escaped(
    mod: str,
    defines: list[tuple[str, str]],
    funcs: list[tuple[str, tuple[list[str], str]]],
    headers: list[tuple[str, str]],
    gate: str,
) -> str:
    return expected_key_includes(
        mod, defines, funcs, headers, gate).replace("\0", "\\0").replace("\n", "\\n")


class HaskellSlice12Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 12 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing: " + str(HS_HOOK))
        with tempfile.TemporaryDirectory(prefix="pureth-slice12-obj-") as tmp:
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
        """Triad on the Haskell side; records VERDICTs, KEYs, and EXPANDVAs."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook run deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice12-check-") as tmp:
            check_src = Path(tmp) / "Slice12SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice12-splice-check"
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
            "regression: Slice 11 gap shapes refused at unit level",
            "positive: Slice 12 VA-ANSI, DAGs, and reify pass deterministically",
            "negative: missing, cyclic, swallow-fed, and bomb shapes fail closed",
            "Slice12SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Haskell plain key mismatch vs independent oracle")
        self.assertIsNotNone(keys.get("includes"), "missing includes key photon")
        self.assertEqual(keys.get("includes"),
                         _render_key_includes_escaped(
                             KEY_INC_MOD, [], [], KEY_INC_HEADERS,
                             KEY_INC_GATE),
                         "Haskell includes key mismatch vs independent oracle")
        self.assertEqual(_expands_of(run.stdout), SWALLOW12_EXPECTED,
                         "Haskell VA expansion mismatch vs asserted oracle lines")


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
    comment_err = _java_escape(COMMENT_ERR12_BAD)
    paste_ev = _java_escape(PASTE_EV12_BAD)
    swallow_bad = _java_escape(SWALLOW12_BAD)
    strsp_bad = _java_escape(STRSP12_BAD)
    missing_bad = _java_escape(MISSING12_BAD)
    cyclic_top = _java_escape(CYCLIC12_TOP)
    cyclic_a = _java_escape(CYCLIC12_A)
    cyclic_b = _java_escape(CYCLIC12_B)
    hdr = _java_escape(HDR12_TEXT)
    thread_swallow = _java_escape(THREAD_SWALLOW12)
    swallow_shape = _java_escape(SWALLOW12_SHAPE)
    key_plain = _java_escape(KEY_PLAIN_SRC)
    key_inc = _java_escape(KEY_INC_SRC)
    key_inc_headers = ",\n".join(
        '      new String[]{"' + name + '", "' + _java_escape(content) + '"}'
        for name, content in KEY_INC_HEADERS)
    expected_va = ",\n".join('      "' + _java_escape(line) + '"'
                             for line in SWALLOW12_EXPECTED)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 12, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

/** Cached include DAGs, VA-ANSI rendering, and reify descriptors. */
public final class Slice12ThCppCheck {
  private Slice12ThCppCheck() {}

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
    slice12Extras();
    threadedUnitLeg();
    expandVaLeg();
    keyPhotons();
    threadedDriverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice12ThCppCheck: all legs green");
  }

  private static void slice12Extras() {
    assertEquals(List.of("qReify", "reify", "qLookupName", "reifyInstances"),
        PureThPhaseHook.pureReifyQueriesForCheck(), "reify vocabulary named");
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
    assertEquals("b.h", PureThPhaseHook.normalizeIncludePath("a/../b.h"), "normalize parent");
    assertEquals("sub/x.h", PureThPhaseHook.normalizeIncludePath("sub/./x.h"), "normalize dot");
    assertEquals("a/b.h", PureThPhaseHook.normalizeIncludePath("a//b.h"), "normalize slashes");
    assertEquals("../x.h", PureThPhaseHook.normalizeIncludePath("../x.h"), "normalize escape stays");
    assertEquals("/b.h", PureThPhaseHook.normalizeIncludePath("/a/../b.h"), "normalize absolute");
    assertEquals("a/b", PureThPhaseHook.normalizeIncludePath("a/b/"), "normalize trailing slash");
    assertEquals(PureThPhaseHook.normalizeIncludePath("a/../b.h"),
        PureThPhaseHook.normalizeIncludePath(PureThPhaseHook.normalizeIncludePath("a/../b.h")),
        "normalize idempotent");
    Map<String, List<String>> diamond = new LinkedHashMap<>();
    diamond.put("top.h", List.of("a.h", "b.h"));
    diamond.put("a.h", List.of("leaf.h"));
    diamond.put("b.h", List.of("leaf.h"));
    diamond.put("leaf.h", List.of());
    assertEquals(Optional.of(List.of("leaf.h", "a.h", "b.h", "top.h")),
        PureThPhaseHook.includeDepOrder(diamond), "dep order diamond");
    Map<String, List<String>> spelling = new LinkedHashMap<>();
    spelling.put("top.h", List.of("sub/../b.h"));
    spelling.put("b.h", List.of());
    assertEquals(Optional.of(List.of("b.h", "top.h")),
        PureThPhaseHook.includeDepOrder(spelling), "dep order unifies spellings");
    Map<String, List<String>> missing = new LinkedHashMap<>();
    missing.put("a.h", List.of("deep/../missing.h"));
    missing.put("b.h", List.of());
    assertTrue(PureThPhaseHook.includeDepOrder(missing).isEmpty(), "dep order missing empty");
    assertEquals(Optional.of("missing include \\"missing.h\\" (included from \\"a.h\\")"),
        PureThPhaseHook.includeDepError(missing), "dep order missing message");
    Map<String, List<String>> cyclic = new LinkedHashMap<>();
    cyclic.put("a.h", List.of("b.h"));
    cyclic.put("b.h", List.of("a.h"));
    assertTrue(PureThPhaseHook.includeDepOrder(cyclic).isEmpty(), "dep order cycle empty");
    assertEquals(Optional.of("cyclic include \\"a.h\\" -> \\"b.h\\" -> \\"a.h\\""),
        PureThPhaseHook.includeDepError(cyclic), "dep order cycle message");
    assertEquals("cbf29ce484222325", PureThPhaseHook.fnv1aHash(""), "fnv empty vector");
    assertEquals("85944171f73967e8", PureThPhaseHook.fnv1aHash("foobar"), "fnv foobar vector");
    assertEquals(PureThPhaseHook.fnv1aHash("defs12.h:#define VAL12H 41"),
        PureThPhaseHook.fnv1aHash("defs12.h:#define VAL12H 41"), "fnv deterministic");
    assertEquals("printf(fmt)",
        PureThPhaseHook.applyVaCommaSwallow("", "printf(fmt, ## __VA_ARGS__)"),
        "swallow empty pack");
    assertEquals("printf(fmt, 1, 2)",
        PureThPhaseHook.applyVaCommaSwallow(" 1, 2", "printf(fmt, ## __VA_ARGS__)"),
        "swallow arguments");
    assertEquals("printf(fmt )",
        PureThPhaseHook.applyVaCommaSwallow("", "printf(fmt , ## __VA_ARGS__)"),
        "swallow tolerates blanks");
    assertEquals("printf(fmt, ## __VA_ARGS__)",
        PureThPhaseHook.applyVaCommaSwallow(null, "printf(fmt, ## __VA_ARGS__)"),
        "swallow fixed body verbatim");
    assertEquals("\\"a, ## __VA_ARGS__\\"",
        PureThPhaseHook.applyVaCommaSwallow("", "\\"a, ## __VA_ARGS__\\""),
        "swallow shields strings");
    String commentErr = \"""" + comment_err + """\";
    assertTrue(PureThPhaseHook.findImpurity(commentErr).isEmpty(),
        "regression: comment error passes");
    String pasteEv = \"""" + paste_ev + """\";
    assertEquals("CatRunIO",
        PureThPhaseHook.findImpurity(pasteEv).get().category(), "evasion category");
    assertEquals("runIO",
        PureThPhaseHook.findImpurity(pasteEv).get().symbol(), "evasion symbol");
    String strsp = \"""" + strsp_bad + """\";
    PureThPhaseHook.CppDefineEnv strb = new PureThPhaseHook.CppDefineEnv();
    strb.defineFunc("STRB12", List.of("..."), "# __VA_ARGS__");
    assertTrue(PureThPhaseHook.expandCppForGate(strb, strsp).contains("c12 = \\"hello\\""),
        "regression: blank stringify renders");
    String swallow = \"""" + swallow_bad + """\";
    PureThPhaseHook.CppDefineEnv logv = new PureThPhaseHook.CppDefineEnv();
    logv.defineFunc("LOGV12", List.of("fmt", "..."), "printf(fmt, ## __VA_ARGS__)");
    assertTrue(PureThPhaseHook.expandCppForGate(logv, swallow).contains("a12 = printf(x)"),
        "regression: swallow empty renders clang shape");
    assertTrue(PureThPhaseHook.expandCppForGate(logv, swallow).contains("b12 = printf(x, 1, 2)"),
        "regression: swallow args render clang shape");
    assertEquals(List.of("q12.h"),
        PureThPhaseHook.quoteIncludes("#include \\"q12.h\\"\\n#include <s12.h>\\n"),
        "quote includes name quotes only");
    assertEquals(List.of("q12.h", "s12.h"),
        PureThPhaseHook.includedFiles("#include \\"q12.h\\"\\n#include <s12.h>\\n"),
        "angle includes stay in the full list");
    System.out.println("slice12 vocabulary, DAGs, VA-ANSI, and reify agree on both sides");
  }

  private static PureThPhaseHook.CppDefineEnv vaEnv() {
    PureThPhaseHook.CppDefineEnv env = new PureThPhaseHook.CppDefineEnv();
    env.defineFunc("LOGV12", List.of("fmt", "..."), "printf(fmt, ## __VA_ARGS__)");
    env.defineFunc("STRV12", List.of("..."), "#__VA_ARGS__");
    env.defineFunc("SHOWV12", List.of("fmt", "..."), "fmt, ## __VA_ARGS__");
    env.defineFunc("PLAINV12", List.of("fmt", "..."), "fmt __VA_ARGS__");
    return env;
  }

  private static void threadedUnitLeg() {
    String hdrText = \"""" + hdr + """\";
    String threadSwallow = \"""" + thread_swallow + """\";
    PureThPhaseHook.CppDefineEnv threaded = PureThPhaseHook.headerDefinesOf(
        new PureThPhaseHook.CppDefineEnv(), hdrText);
    assertTrue(threaded.funcs.containsKey("CATV12"), "header threads CATV12");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threaded, threadSwallow).isEmpty(),
        "swallow threaded passes pure branch");
    assertTrue(PureThPhaseHook.findImpurity(threadSwallow).isPresent(),
        "swallow header-blind still refuses");
    assertTrue(PureThPhaseHook.expandCppForGate(threaded, threadSwallow).contains("v12 = 40, 2"),
        "threaded gate swallows through the header macro");
    System.out.println("header-threaded swallow passes the pure branch");
  }

  private static void expandVaLeg() {
    String shape = \"""" + swallow_shape + """\";
    String expanded = PureThPhaseHook.expandCppForGate(vaEnv(), shape);
    List<String> lines = new ArrayList<>();
    for (String line : expanded.split("\\n")) {
      if (!line.isEmpty() && !line.startsWith("#")) {
        lines.add(line);
      }
    }
    List<String> expected = List.of(
""" + expected_va + """
    );
    for (String line : lines) {
      System.out.println("EXPANDVA " + line);
    }
    assertEquals(expected, lines, "VA expansion matches the asserted oracle lines");
    System.out.println("VA expansion byte-matches the asserted oracle lines");
  }

  private static void keyPhotons() {
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    String plainSrc = \"""" + key_plain + """\";
    String incSrc = \"""" + key_inc + """\";
    List<String[]> headers = List.<String[]>of(
""" + key_inc_headers + """
    );
    String plain = PureThPhaseHook.unitCacheKey(\"""" + KEY_PLAIN_MOD + """\", empty, plainSrc);
    String inc = PureThPhaseHook.unitCacheKeyIncludes(
        \"""" + KEY_INC_MOD + """\", empty, headers, incSrc);
    System.out.println("KEY plain " + escapeKey(plain));
    System.out.println("KEY includes " + escapeKey(inc));
    assertEquals(inc, PureThPhaseHook.unitCacheKeyIncludes(
        \"""" + KEY_INC_MOD + """\", empty, headers, incSrc), "key deterministic");
    assertTrue(!plain.equals(inc), "key covers header section");
    PureThPhaseHook.CppDefineEnv other = new PureThPhaseHook.CppDefineEnv();
    List<String[]> edited = List.<String[]>of(
        new String[]{"defs12.h", "#define VAL12H 42\\n"});
    assertTrue(!inc.equals(PureThPhaseHook.unitCacheKeyIncludes(
        \"""" + KEY_INC_MOD + """\", empty, edited, incSrc)), "key splits on content edits");
    List<String[]> renamed = List.<String[]>of(
        new String[]{"sub/../defs12.h", "#define VAL12H 41\\n"});
    assertEquals(inc, PureThPhaseHook.unitCacheKeyIncludes(
        \"""" + KEY_INC_MOD + """\", empty, renamed, incSrc), "key unifies renames");
    List<String[]> flipped = List.of(
        new String[]{"b.h", "1\\n"}, new String[]{"a.h", "2\\n"});
    List<String[]> ordered = List.of(
        new String[]{"a.h", "2\\n"}, new String[]{"b.h", "1\\n"});
    assertEquals(
        PureThPhaseHook.unitCacheKeyIncludes("M", empty, flipped, plainSrc),
        PureThPhaseHook.unitCacheKeyIncludes("M", empty, ordered, plainSrc),
        "key ignores header order");
    System.out.println("unit cache keys deterministic across modules, flags, and headers");
  }

  private static String escapeKey(String key) {
    return key.replace("\\0", "\\\\0").replace("\\n", "\\\\n");
  }

  private static void threadedDriverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("threaded12");
    Files.createDirectories(dir);
    String missingSrc = \"""" + missing_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(missingSrc).isEmpty(),
        "header-blind unit verdict passes the missing include");
    Files.write(dir.resolve("Missing12.hs"), missingSrc.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request missingRequest = new SourceDriver.Request(
        "Missing12.hs",
        dir.toAbsolutePath(),
        dir.resolve("missing-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result missingRefused =
        DriverPipeline.run(missingRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, missingRefused.status(),
        "missing quote-include REFUSED at the driver gate");
    assertEquals(3, missingRefused.exitCode(), "refusal exit");
    assertTrue(missingRefused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(missingRefused.message().contains("Missing12"), "module named");
    assertTrue(missingRefused.message().contains("CatCppError"), "category named");
    assertTrue(missingRefused.message().contains("missing include"), "graph error named");
    assertTrue(missingRefused.message().contains("nope12.h"), "header named");
    assertTrue(missingRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("missing-out.jar")), "no artifact");
    Files.write(dir.resolve("cycA12.h"), \"""" + cyclic_a + """\"
        .getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("cycB12.h"), \"""" + cyclic_b + """\"
        .getBytes(StandardCharsets.UTF_8));
    String cyclicTop = \"""" + cyclic_top + """\";
    Files.write(dir.resolve("Cyclic12.hs"), cyclicTop.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request cyclicRequest = new SourceDriver.Request(
        "Cyclic12.hs",
        dir.toAbsolutePath(),
        dir.resolve("cyclic-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result cyclicRefused =
        DriverPipeline.run(cyclicRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, cyclicRefused.status(),
        "cyclic quote-includes REFUSED at the driver gate");
    assertEquals(3, cyclicRefused.exitCode(), "refusal exit");
    assertTrue(cyclicRefused.message().contains("CatCppError"), "category named");
    assertTrue(cyclicRefused.message().contains("cyclic include"), "graph error named");
    assertTrue(cyclicRefused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("cyclic-out.jar")), "no artifact");
    Path inc = dir.resolve("inc");
    Files.createDirectories(inc);
    Files.write(inc.resolve("leaf12.h"),
        "#define LEAF12VAL 40\\n".getBytes(StandardCharsets.UTF_8));
    Files.write(inc.resolve("chain12.h"),
        "#include \\"leaf12.h\\"\\n#define CHAIN12V (LEAF12VAL + 1)\\n"
            .getBytes(StandardCharsets.UTF_8));
    String chainedTop = "{-# LANGUAGE CPP #-}\\n"
        + "module Chained12 where\\n"
        + "import Language.Haskell.TH\\n"
        + "#include \\"chain12.h\\"\\n"
        + "#if LEAF12VAL\\n"
        + "val12 = $(litE (integerL CHAIN12V))\\n"
        + "#else\\n"
        + "val12 = $(runIO (return (LitE (IntegerL 7))))\\n"
        + "#endif\\n";
    Files.write(dir.resolve("Chained12.hs"), chainedTop.getBytes(StandardCharsets.UTF_8));
    List<Path> searchDirs = List.of(dir.toAbsolutePath(), inc.toAbsolutePath());
    Optional<String> graphError = PureThPhaseHook.includeGraphError(
        "Chained12", dir.resolve("Chained12.hs"), chainedTop,
        new PureThPhaseHook.CppDefineEnv(), searchDirs);
    assertTrue(graphError.isEmpty(), "resolvable -I chain has no graph error");
    PureThPhaseHook.CppDefineEnv threaded = PureThPhaseHook.threadHeaderDefines(
        new PureThPhaseHook.CppDefineEnv(), dir.toAbsolutePath(), chainedTop, searchDirs);
    assertTrue(threaded.objects.containsKey("LEAF12VAL"), "-I chain threads leaf defines");
    assertTrue(PureThPhaseHook.findImpurityWithDefines(threaded, chainedTop).isEmpty(),
        "chained -I macros pass the pure branch");
    String angleOnly = "module Angle12 where\\nimport Language.Haskell.TH\\n"
        + "#include <sys12_missing.h>\\nval12 = $(litE (integerL 1))\\n";
    Files.write(dir.resolve("Angle12.hs"), angleOnly.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request angleRequest = new SourceDriver.Request(
        "Angle12.hs",
        dir.toAbsolutePath(),
        dir.resolve("angle-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of("-XTemplateHaskell"));
    SourceDriver.Result angleResult =
        DriverPipeline.run(angleRequest, PureThPhaseHook.hooks());
    assertTrue(angleResult.status() != SourceDriver.Status.REFUSED,
        "unresolvable angle includes keep deferring to the frontend");
    Files.write(dir.resolve("ViaMid12.hs"),
        ("module ViaMid12 where\\nimport Language.Haskell.TH\\n"
            + "#include \\"nope12.h\\"\\nvalMid = $(litE (integerL 1))\\n")
            .getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("ViaTop12.hs"),
        ("module ViaTop12 where\\nimport ViaMid12\\nvalTop = 1\\n")
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request viaRequest = new SourceDriver.Request(
        "ViaTop12.hs",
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
        DriverPipeline.run(viaRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, viaRefused.status(),
        "sibling missing include REFUSED through the sibling walk");
    assertTrue(viaRefused.message().contains("via ViaTop12"), "via attribution");
    assertTrue(viaRefused.message().contains("nope12.h"), "header named");
    System.out.println("E2E missing and cyclic includes REFUSED with direct and via attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-inc-header");
    Files.createDirectories(dir);
    Path inc = dir.resolve("inc");
    Files.createDirectories(inc);
    Files.write(inc.resolve("magic12.h"),
        "#define MAGIC12 40\\n".getBytes(StandardCharsets.UTF_8));
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "module Main where\\n"
        + "#include \\"magic12.h\\"\\n"
        + "two :: Int\\n"
        + "two = MAGIC12\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 2)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("inc-header-out.jar");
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
        List.of("-XCPP", "-Iinc"));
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
    System.out.println("FULL PIPELINE -I HEADER ON JVM: 42");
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


class JavaSlice12Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 12 gate never spawns processes or sockets and stays opt-in."""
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
                      "cyclic include", "missing include",
                      "AppTypeE", "RecC", "DeriveLift",
                      "unsafeCodeCoerce", "examineCode", "Lift_ByteArray",
                      "qReify", "reifyInstances", "qLookupName",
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
        # Slice 12 cross-reference: the Java mirror points at the Note
        # that defines the include DAG, VA-ANSI, and reify shapes in
        # the Haskell hook (asserted in halves: the doc wrapper reflows
        # the long title).
        self.assertIn("See Note [PureTH Slice 12 include DAGs,",
                      hook,
                      "Java mirror must reference the Slice 12 Note")
        self.assertIn("VA-ANSI rendering, and reify descriptors]",
                      hook,
                      "Java mirror must name the Slice 12 Note")
        self.assertIn("Note [PureTH Slice 12 include DAGs, VA-ANSI rendering, and reify descriptors]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 12 Note")
        self.assertIn("pureReifyQueries",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must export the Slice 12 vocabulary")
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
        """Live run of the Slice 12 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice12-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice12ThCppCheck.java"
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
                 "ghcjvm.compiler.driver.Slice12ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Java plain key mismatch vs independent oracle")
        self.assertIsNotNone(keys.get("includes"), "missing includes key photon")
        self.assertEqual(keys.get("includes"),
                         _render_key_includes_escaped(
                             KEY_INC_MOD, [], [], KEY_INC_HEADERS,
                             KEY_INC_GATE),
                         "Java includes key mismatch vs independent oracle")
        self.assertEqual(_expands_of(run.stdout), SWALLOW12_EXPECTED,
                         "Java VA expansion mismatch vs asserted oracle lines")
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice12 vocabulary, DAGs, VA-ANSI, and reify agree on both sides",
            "header-threaded swallow passes the pure branch",
            "VA expansion byte-matches the asserted oracle lines",
            "unit cache keys deterministic across modules, flags, and headers",
            "E2E missing and cyclic includes REFUSED with direct and via attribution",
            "Slice12ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


# Real TH fixtures executed by the pinned 9.14 oracle (native leg) and
# exported by the real frontend. These are the GHC-compilable subset of
# the Slice 12 corpus: operator-free variadic substitution (the pinned
# traditional mode substitutes plain packs byte-for-byte), ``USE_FEAT12``
# guarded branches from a shared header, and cross-module ``reify`` /
# ``qLookupName`` / ``reifyInstances`` queries. Swallow and stringify
# shapes cannot appear here: the pinned toolchain leaves ``##`` / ``#``
# verbatim in live code, which never parses as Haskell; those shapes
# are pinned at the gate-unit level and differentially against
# ``clang -E`` below instead.
S12_DEFS_H = (
    "#define USE_FEAT12 1\n"
    "#define VAL12H 20\n"
)

S12_LIB_HS = (
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S12Lib12 (head12, pair12, const12, Rec12b(..)) where\n"
    "#define HEAD12(a, ...) a\n"
    "#define PAIR12(a, ...) (a, __VA_ARGS__)\n"
    "#define CONST12(...) 0\n"
    "head12 :: Int\n"
    "head12 = HEAD12(7, 8, 9)\n"
    "pair12 :: (Int, Int, Int)\n"
    "pair12 = PAIR12(0, 1, 2)\n"
    "const12 :: Int\n"
    "const12 = CONST12(9, 8)\n"
    "data Rec12b = MkRec12b { fa12 :: Int, fb12 :: String } deriving Show\n"
)

S12_MID_HS = (
    "{-# LANGUAGE CPP #-}\n"
    "{-# LANGUAGE TemplateHaskell #-}\n"
    "module S12Mid12 (midHead12, midPair12, midConst12, midFeat12, midFields12,\n"
    "  midInst12, midPresent12, midAbsent12, midModOk12) where\n"
    "import Language.Haskell.TH\n"
    "import Language.Haskell.TH.Syntax (Module(..), PkgName(..), ModName(..),\n"
    "  qLookupName)\n"
    "import S12Lib12 (head12, pair12, const12, Rec12b(..))\n"
    "#include \"s12feat12.h\"\n"
    "midHead12 :: Int\n"
    "midHead12 = head12 + 1\n"
    "midPair12 :: (Int, Int, Int)\n"
    "midPair12 = pair12\n"
    "midConst12 :: Int\n"
    "midConst12 = const12\n"
    "#if USE_FEAT12\n"
    "midFeat12 :: Int\n"
    "midFeat12 = VAL12H\n"
    "#else\n"
    "midFeat12 = 0\n"
    "#endif\n"
    "midFields12 :: Int\n"
    "midFields12 = $(do { mn <- lookupTypeName \"Rec12b\"\n"
    "  ; case mn of { Just n -> do { info <- reify n\n"
    "  ; case info of { TyConI (DataD _ _ _ _ [RecC _ fs] _) -> "
    "litE (integerL (fromIntegral (length fs)))\n"
    "  ; _ -> litE (integerL 0) } }\n"
    "  ; Nothing -> litE (integerL (-1)) } })\n"
    "midInst12 :: Int\n"
    "midInst12 = $(do { is <- reifyInstances (mkName \"Eq\") [ConT (mkName \"Int\")]\n"
    "  ; litE (integerL (fromIntegral (length is))) })\n"
    "midPresent12 :: Int\n"
    "midPresent12 = $(do { mn <- qLookupName True \"Rec12b\"\n"
    "  ; case mn of { Just _ -> litE (integerL 1); Nothing -> litE (integerL 0) } })\n"
    "midAbsent12 :: Int\n"
    "midAbsent12 = $(do { mn <- qLookupName False \"Nope12Missing\"\n"
    "  ; case mn of { Just _ -> litE (integerL 1); Nothing -> litE (integerL 0) } })\n"
    "midModOk12 :: Int\n"
    "midModOk12 = $(do { _ <- reifyModule "
    "(Module (PkgName \"main\") (ModName \"S12Lib12\")); litE (integerL 1) })\n"
)

S12_MAIN_HS = (
    "module Main where\n"
    "import S12Lib12 (head12, pair12, const12)\n"
    "import S12Mid12 (midHead12, midPair12, midConst12, midFeat12, midFields12,\n"
    "  midInst12, midPresent12, midAbsent12, midModOk12)\n"
    "main :: IO ()\n"
    "main = do\n"
    "  print head12\n"
    "  print pair12\n"
    "  print const12\n"
    "  print midHead12\n"
    "  print midPair12\n"
    "  print midConst12\n"
    "  print midFeat12\n"
    "  print midFields12\n"
    "  print midInst12\n"
    "  print midPresent12\n"
    "  print midAbsent12\n"
    "  print midModOk12\n"
)

S12_ORACLE_EXPECTED = ["7", "(0,1,2)", "0", "8", "(0,1,2)", "0", "20",
                       "2", "1", "1", "0", "1"]

# The ``clang -E`` ANSI-oracle differential fixture: every variadic
# row renders byte-for-byte with the gate expansion on the compared
# lines except the last (the gate keeps the Slice 10 verbatim join
# ``0  1, 2`` -- matching pinned GHC ``f2 =  1, 2`` -- while clang
# normalizes argument whitespace to ``0 1, 2``).
CLANG12_C = (
    "#define LOGV12(fmt, ...) printf(fmt, ## __VA_ARGS__)\n"
    "#define STRV12(...) #__VA_ARGS__\n"
    "#define SHOWV12(fmt, ...) fmt, ## __VA_ARGS__\n"
    "#define PLAINV12(fmt, ...) fmt __VA_ARGS__\n"
    "a = LOGV12(x)\n"
    "b = LOGV12(x, 1, 2)\n"
    "c = STRV12(hello world)\n"
    "d = SHOWV12(9)\n"
    "e = SHOWV12(8, 7)\n"
    "f = PLAINV12(0, 1, 2)\n"
)

# The ``cpphs`` ANSI-oracle fixture: the vendored oracle never expands
# ``...`` macros, so every variadic call site stays verbatim on both
# ``lang`` settings (the documented divergence); the two trailing
# non-variadic rows expand byte-for-byte with the gate.
CPPHS12_HS = (
    "#define LOGV12(fmt, ...) printf(fmt, ## __VA_ARGS__)\n"
    "#define CAT12(a, b) a ## b\n"
    "#define STR12(x) #x\n"
    "a = LOGV12(\"x\")\n"
    "b = LOGV12(\"x\", 1, 2)\n"
    "p = CAT12(4, 2)\n"
    "s = STR12(hello)\n"
)


def _cpphs_probe() -> Path | None:
    """Build the vendored-cpphs oracle probe; None when unavailable (skip-safe)."""
    ghc96_candidates = sorted(
        (candidate for candidate in glob.glob("/nix/store/*-ghc-9.6.7/bin/ghc")
         if Path(candidate).is_file() and "dummy" not in candidate),
        key=lambda c: (0 if "shell-for-packages" in c else 1, c))
    poly_dbs = sorted(
        glob.glob("/nix/store/*polyparse-lib-polyparse-1.13/package.conf.d"),
        key=lambda p: (0 if "/d221dlm0" in p else 1, p))
    cpphs_dbs = sorted(
        glob.glob("/nix/store/*cpphs-lib-cpphs-*/package.conf.d"),
        key=lambda c: (0 if "/29bg68bs" in c else 1, c))
    if not ghc96_candidates or not poly_dbs or not cpphs_dbs:
        return None
    out = Path(tempfile.gettempdir()) / "pureth-slice12-cpphs-probe"
    if out.is_file():
        return out
    probe_src = (
        "module Main (main) where\n"
        "import Language.Preprocessor.Cpphs\n"
        "import System.Environment (getArgs)\n"
        "main :: IO ()\n"
        "main = do\n"
        "  [mode, file] <- getArgs\n"
        "  src <- readFile file\n"
        "  let base = defaultCpphsOptions\n"
        "      opts = if mode == \"c\" then base { boolopts = (boolopts base)"
        " { lang = False, ansi = True } }\n"
        "        else base { boolopts = (boolopts base) { lang = True, ansi = True } }\n"
        "  out <- runCpphs opts file src\n"
        "  putStr out\n"
    )
    with tempfile.TemporaryDirectory(prefix="pureth-slice12-cpphs-") as tmp:
        src = Path(tmp) / "CpphsProbe12.hs"
        src.write_text(probe_src, encoding="utf-8")
        for ghc96 in ghc96_candidates:
            for poly_db in poly_dbs:
                for cpphs_db in cpphs_dbs:
                    if out.is_file():
                        out.unlink()
                    build = subprocess.run(
                        [ghc96, "-O0",
                         "-package-db", poly_db,
                         "-package-db", cpphs_db,
                         "-package", "cpphs",
                         str(src), "-o", str(out),
                         "-outputdir", tmp],
                        capture_output=True, text=True, timeout=600)
                    if build.returncode == 0 and out.is_file():
                        return out
    return None


class NativeOracleThCpp12(unittest.TestCase):
    """Positive (+): Slice 12 operator-free VA shapes run natively.

    A two-module Lib12 -> Mid12 chain substitutes plain variadic packs
    for real under the pinned GHC, guards a ``VAL12H`` branch with
    ``USE_FEAT12`` from a shared header, and reifies across the module
    boundary (``reify`` a two-field record, ``reifyInstances`` the
    ``Eq Int`` instance, ``qLookupName`` present/absent, ``reifyModule``
    the library unit). Everything compiles and runs natively with
    byte-exact stdout. No mocks, no stubs: the real pinned GHC
    expands the real ``HsSyn`` splices after its own CPP.
    """

    def test_real_th_va_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice12-oracle-") as tmp:
            work = Path(tmp)
            (work / "S12Lib12.hs").write_text(S12_LIB_HS, encoding="utf-8")
            (work / "S12Mid12.hs").write_text(S12_MID_HS, encoding="utf-8")
            (work / "s12feat12.h").write_text(S12_DEFS_H, encoding="utf-8")
            (work / "Main.hs").write_text(S12_MAIN_HS, encoding="utf-8")
            binary = work / "th-va-oracle12"
            build = subprocess.run(
                [str(ghc), "--make", "-XCPP", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "native TH+VA build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "native TH+VA run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), S12_ORACLE_EXPECTED,
                         "native TH+VA output mismatch")

    def test_clang_differential_va_swallow_and_stringify(self) -> None:
        """Differential parity with the ``clang -E`` ANSI oracle.

        Every swallow/stringify row renders byte-for-byte with the
        gate expansion except the plain-join row, where the gate keeps
        the Slice 10 verbatim join (matching pinned GHC) while clang
        normalizes argument whitespace. Both sides of the divergence
        are asserted.
        """
        clang = shutil.which("clang")
        if clang is None:
            self.skipTest("no clang on PATH: ANSI differential deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice12-clang-") as tmp:
            work = Path(tmp)
            src = work / "va12.c"
            src.write_text(CLANG12_C, encoding="utf-8")
            run = subprocess.run(
                [clang, "-E", str(src)],
                capture_output=True, text=True, timeout=120)
            self.assertEqual(run.returncode, 0,
                             "clang -E run failed:\n" + run.stderr[-4000:])
            rendered = [line for line in run.stdout.splitlines()
                        if line and not line.startswith("#")]
        self.assertEqual(rendered, CLANG12_EXPECTED,
                         "clang oracle output mismatch:\n" + "\n".join(rendered))
        self.assertEqual(SWALLOW12_EXPECTED[:5], CLANG12_EXPECTED[:5],
                         "gate and clang agree byte-for-byte on swallow/stringify rows")
        self.assertEqual(SWALLOW12_EXPECTED[5], "f = 0  1, 2",
                         "gate keeps the verbatim join (pinned-GHC parity)")
        self.assertEqual(CLANG12_EXPECTED[5], "f = 0 1, 2",
                         "clang normalizes argument whitespace (documented divergence)")

    def test_cpphs_differential_variadic_left_verbatim(self) -> None:
        """Documented divergence: vendored ``cpphs`` never expands ``...``.

        The variadic call sites stay verbatim on both ``lang``
        settings while the non-variadic paste/stringify rows expand
        byte-for-byte with the gate -- guarding against silent oracle
        drift in either direction.
        """
        probe = _cpphs_probe()
        if probe is None:
            self.skipTest("no vendored cpphs available; ANSI differential deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice12-cpphs-") as tmp:
            work = Path(tmp)
            src = work / "va12.hs"
            src.write_text(CPPHS12_HS, encoding="utf-8")
            for mode in ("c", "hs"):
                run = subprocess.run(
                    [str(probe), mode, str(src)],
                    capture_output=True, text=True, timeout=120)
                self.assertEqual(run.returncode, 0,
                                 "cpphs run failed:\n" + run.stderr[-4000:])
                self.assertIn('a = LOGV12("x")', run.stdout,
                              "cpphs leaves variadic calls verbatim (" + mode + ")")
                self.assertIn('b = LOGV12("x", 1, 2)', run.stdout,
                              "cpphs leaves variadic calls verbatim (" + mode + ")")
                self.assertIn("p = 42", run.stdout,
                              "cpphs still pastes non-variadic content (" + mode + ")")
                self.assertIn('s = "hello"', run.stdout,
                              "cpphs still stringifies non-variadic content (" + mode + ")")


class FrontendExportThCpp12(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 12 fixtures to JSTG.

    Runs the built ``ghc-jvm-frontend`` (the pinned-GHC oracle export)
    over the same native-oracle fixtures and asserts every module
    yields a ``.jstg.json`` document. Skips loudly when the frontend
    binary is absent (``make frontend`` provides it).
    """

    def test_frontend_exports_th_va_fixtures_to_jstg(self) -> None:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice12-export-") as tmp:
            work = Path(tmp)
            (work / "S12Lib12.hs").write_text(S12_LIB_HS, encoding="utf-8")
            (work / "S12Mid12.hs").write_text(S12_MID_HS, encoding="utf-8")
            (work / "s12feat12.h").write_text(S12_DEFS_H, encoding="utf-8")
            (work / "S12Main12.hs").write_text(
                S12_MAIN_HS.replace("module Main where", "module S12Main12 where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XTemplateHaskell", "S12Main12.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S12Lib12", "S12Mid12", "S12Main12"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint12(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice12", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 11 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 12 findings can remain.
        # The native-hs AST gate is excluded: its pre-existing
        # catch-all branches predate Slice 12 and are covered by that
        # package's own gates; the strict typecheck below covers the
        # Slice 12 rows instead.
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))

    def test_ast_gate_compiles_strict(self) -> None:
        """The Slice 12 AST-gate rows stay warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST gate compile deferred")
        self.assertTrue(AST_GATE.is_file(), "AST gate module missing: " + str(AST_GATE))
        with tempfile.TemporaryDirectory(prefix="pureth-slice12-gate-") as tmp:
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-fno-code", "--make",
                    "PureThImpurityGate.hs", "-outputdir", tmp,
                ],
                cwd=str(ROOT / "native-hs/pure-th"),
                capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict AST gate typecheck failed:\n" + proc.stderr[-4000:])

    def test_ast_gate_keeps_reify_vocabulary_pure(self) -> None:
        """The AST gate bans effects, never the pure reify descriptors."""
        gate = AST_GATE.read_text(encoding="utf-8")
        for name in ("qReify", "reify", "qLookupName", "reifyInstances"):
            self.assertNotIn('"' + name + '"', gate,
                             "AST gate must not ban the pure " + name)


if __name__ == "__main__":
    unittest.main()
