# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 7: typed TH chains, fixity queries,
finalizer refusal, and deterministic multi-unit cache keys, against the
pinned GHC 9.14 oracle.

Extends the Slice 6 gate (``pureThSpliceHook`` /
``PureThPhaseHook.evaluateSource``) to the remaining upstream
``testsuite/tests/th/`` idioms the in-tree pipeline must carry:
cross-module typed quote/splice chains (the upstream ``TH_typed1-5``
shape: ``[|| ... ||]`` exported as ``Code Q`` and spliced with
``$$(...)``, including payloads fed by object-like ``#define`` macros
or ``#include``-threaded headers under ``-XCPP``), the pure
``qReifyFixity`` lookup (the ``Quasi`` method behind ``reifyFixity``),
and the ``qAddModFinalizer`` effect (the ``Quasi`` spelling upstream
uses since ``addModFinalizer`` was retired; the upstream
``TH_finalizer`` / ``TH_finalizer2`` shape).

The Hermetic split is stated up front:

* Typed chains pass once their payload is pure: no new detector was
  needed (``hasNestedTyped`` already recognises the nested shapes and
  the macro-expanded gate text is judged exactly as the oracle parses
  it). The Slice 7 fixtures execute the real chains natively
  (``S7_ORACLE_EXPECTED`` below, byte-exact).
* ``qReifyFixity`` is a pure interface-environment lookup and passes
  like the Slice 4 queries; ``pureFixityQueries`` names it (the Slice
  4 ``pureEnvQueries`` list is untouched -- older slices pin its exact
  contents).
* ``qAddModFinalizer`` fails closed under ``CatRunIO`` on all three
  layers (text hook, driver hook, ``PureThImpurityGate``): a module
  finalizer schedules arbitrary ``Q`` after typechecking, which the
  oracle runs but the hermetic evaluator cannot replay. The refusal is
  intentionally conservative -- the oracle compiles the shape natively
  (the negative-oracle leg below proves it), and only the gate refuses.
* ``unitCacheKey`` renders the deterministic multi-unit splice cache
  key (owning module, sorted defines, gate text): same inputs always
  render the same key, different modules never share one, ``-D`` order
  never matters, and trailing newlines never split the cache. Both
  sides agree byte-for-byte against the independent Python
  reimplementation (``expected_key`` below, not either hook).

Regression: Slice 6 passed ``qAddModFinalizer`` at every level
(header-blind, threaded, driver) because no banned row named it. The
exact reproducer below (``FIN7_BAD``) now refuses at all three levels;
a pure finalizer-free typed chain through the same positions still
passes, and the inactive-``#ifdef`` finalizer still passes because the
oracle never compiles that branch.

Positive (+): typed cross-module chains (macro-fed, header-fed,
nested), ``qReifyFixity`` / ``qLookupName`` queries, inactive-branch
finalizers, and cache-key determinism pass on both sides with no
subprocess, no socket, and no ``iserv``; the same shapes execute for
real under the pinned 9.14 oracle (``S7_ORACLE_EXPECTED``, byte-exact,
including ``reifyFixity '(+) == 6``); the real frontend exports every
fixture module to JSTG; and a header-fed macro program additionally
runs on the JVM when installed pipeline resources are present.

Negative (-): bare, qualified, and typed-nested ``qAddModFinalizer``,
macro-fed ``runIO``, unknown quasiquoters, and the carry-over
empty-splice refusal fail closed deterministically (Haskell ``Left
PhaseHookRefusal``; Java ``HookRefusal``; end-to-end pipeline
``REFUSED`` with exit 3 and no published artifact), every refusal
attributed with ``(no iserv)`` per ``INV-COMP-006``. A finalizer-only
fixture compiles and runs natively (exit 0, prints ``7``), proving the
gate refusal is conservatism, not oracle breakage.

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

# (label, module name, source): pure Slice 7 shapes, all must pass the
# header-blind unit verdict on both sides. The macro-fed and header-fed
# rows pass here because the macro name is unknown to the unit scan;
# the threaded legs below pin that the threaded verdict agrees.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper",
     "module Helper where\nmkTwo :: Int\nmkTwo = 1 + 2\n"),
    ("typed-lib", "TypedLib7",
     "{-# LANGUAGE TemplateHaskell #-}\n"
     "module TypedLib7 where\nimport Language.Haskell.TH\n"
     "sevenCode :: Code Q Int\nsevenCode = [|| 21 * 2 ||]\n"
     "sevenVal :: Int\nsevenVal = 40\n"),
    ("typed-cross-use", "TypedCross7",
     "module TypedCross7 where\nimport TypedLib7 (sevenCode)\n"
     "x = $$(sevenCode)\n"),
    ("typed-macro-fed", "TypedMacro7",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module TypedMacro7 where\nimport Language.Haskell.TH\n"
     "#define DOUBLE7 [|| 2 ||]\nval :: Int\nval = $$(DOUBLE7)\n"),
    ("typed-nested-lib", "TypedNestLib7",
     "module TypedNestLib7 where\nimport TypedLib7 (sevenCode)\n"
     "y = $$( [|| 1 + $$(sevenCode) ||] )\n"),
    ("typed-nested-splice", "TypedNestSplice7",
     "module TypedNestSplice7 where\nz = $$(f $$(g 1))\n"),
    ("fixity-query", "FixityQ7",
     "module FixityQ7 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Quasi(..))\n"
     "fixPlus = $(do { mf <- qReifyFixity '(+);\n"
     "               case mf of { Just (Fixity p _) -> litE (integerL (fromIntegral p))\n"
     "                         ; Nothing -> litE (integerL (-1)) } })\n"),
    ("lookup-cross", "LookupCross7",
     "module LookupCross7 where\nimport Language.Haskell.TH\n"
     "n = $(do { mn <- qLookupName False \"sevenVal\";\n"
     "         case mn of { Just nm -> return (VarE nm)\n"
     "                   ; Nothing -> fail \"missing\" } })\n"),
    ("cpp-inactive-finalizer", "InactiveFin7",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module InactiveFin7 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Quasi(..))\n"
     "#ifdef NEVER_DEFINED_S7\nbad = $(do { qAddModFinalizer (return ());\n"
     "                litE (integerL 1) })\n#endif\n"
     "good :: Int\ngood = $(litE (integerL 41))\n"),
    ("cpp-header-pure-typed", "HeaderPureTyped7",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module HeaderPureTyped7 where\nimport Language.Haskell.TH\n"
     "#include \"pure7.h\"\nval :: Int\nval = $$(PURE7_CODE)\n"),
    ("boundary-finalizer-prefix", "BoundaryFin7",
     "module BoundaryFin7 where\nx = $(myqAddModFinalizer 1)\n"),
]

# (label, module name, source, banned token, category): Slice 7 impure
# shapes, all refused at the header-blind unit level. The finalizer
# rows are the regression: Slice 6 passed every one of them; the
# macro-fed runIO row pins that macro expansion still reaches the
# banned table for the new typed payload shapes.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-finalizer", "BadFin7",
     "module BadFin7 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Quasi(..))\n"
     "setup = $(do { qAddModFinalizer (return ());\n"
     "             litE (integerL 1) })\n",
     "qAddModFinalizer", "CatRunIO"),
    ("bad-finalizer-qualified", "BadFinQ7",
     "module BadFinQ7 where\nimport Language.Haskell.TH\n"
     "setup = $(do { Q.qAddModFinalizer (return ());\n"
     "             litE (integerL 1) })\n",
     "qAddModFinalizer", "CatRunIO"),
    ("bad-finalizer-typed", "BadFinT7",
     "module BadFinT7 where\nimport Language.Haskell.TH\n"
     "import Language.Haskell.TH.Syntax (Quasi(..))\n"
     "code :: Code Q Int\ncode = [|| 1 ||]\n"
     "y = $$(do { qAddModFinalizer (return ());\n"
     "          return code })\n",
     "qAddModFinalizer", "CatRunIO"),
    ("bad-macro-runio", "BadMacroRun7",
     "{-# LANGUAGE CPP #-}\n{-# LANGUAGE TemplateHaskell #-}\n"
     "module BadMacroRun7 where\nimport Language.Haskell.TH\n"
     "#define FEDBAD7 runIO\nval = $(FEDBAD7 getLine)\n",
     "runIO", "CatRunIO"),
    ("bad-unknown-qq", "BadUnknownQq7",
     "module BadUnknownQq7 where\nq = [evil|select 1|]\n",
     "quasiquoter evil", "CatRunIO"),
    ("bad-empty-splice", "BadEmpty7",
     "module BadEmpty7 where\nx = $( )\n",
     "empty splice", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABELS = ("helper-free",)

# The Slice 7 regression reproducer: Slice 6 passed this at every
# level (no banned row named the finalizer); Slice 7 refuses at the
# unit, threaded, and driver levels alike.
FIN7_BAD = """module FinBad7 where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Quasi(..))
setup = $(do { qAddModFinalizer (return ())
             ; litE (integerL 1) })
"""

# Two key photons both hooks must render byte-identically (NUL shows
# as \0, newline as \n): a directive-free source and a simple
# object-macro source. ``expected_key`` below reimplements the key
# independently in Python; it is the oracle, not either hook.
KEY_PLAIN_MOD = "KeyMod7"
KEY_PLAIN_SRC = "module KeyMod7 where\nval = $(litE (integerL 1))"
KEY_MACRO_MOD = "KeyMacro7"
KEY_MACRO_SRC = ("#define K7 2\nmodule KeyMacro7 where\n"
                 "val :: Int\nval = K7 + K7")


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
        "-- Discriminator for Slice 7, generated into scratch; never committed.",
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
    lines.append("fin_bad :: String")
    lines.append("fin_bad = " + '"' + _hs_escape(FIN7_BAD) + '"')
    lines.append("key_plain_src :: String")
    lines.append("key_plain_src = " + '"' + _hs_escape(KEY_PLAIN_SRC) + '"')
    lines.append("key_macro_src :: String")
    lines.append("key_macro_src = " + '"' + _hs_escape(KEY_MACRO_SRC) + '"')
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
        "  check \"typed chains nest\"",
        "    (hasNestedTyped src_typed_nested_lib && hasNestedTyped src_typed_nested_splice",
        "      && not (hasNestedTyped src_helper_free))",
        "  check \"fixity queries named\"",
        "    (pureFixityQueries == [\"qReifyFixity\"])",
        "  check \"older env queries untouched\"",
        "    (pureEnvQueries == [\"qReifyInstances\", \"qLocation\", \"qLookupName\", \"qReify\"])",
        "  check \"regression: finalizer refused at unit level\"",
        "    (case findImpurity fin_bad of",
        "      Just hit -> hitCategory hit == \"CatRunIO\" && hitSymbol hit == \"qAddModFinalizer\"",
        "      Nothing -> False)",
        "  check \"inactive finalizer branch passes\"",
        "    (pureThSpliceHook \"InactiveFin7\" src_cpp_inactive_finalizer",
        "      == Right src_cpp_inactive_finalizer)",
        "  check \"key deterministic\"",
        "    (unitCacheKey \"M\" [] key_plain_src == unitCacheKey \"M\" [] key_plain_src)",
        "  check \"key separates units\"",
        "    (unitCacheKey \"A\" [] key_plain_src /= unitCacheKey \"B\" [] key_plain_src)",
        "  check \"key normalizes define order\"",
        "    (unitCacheKey \"M\" [(\"B\", \"2\"), (\"A\", \"1\")] key_plain_src",
        "      == unitCacheKey \"M\" [(\"A\", \"1\"), (\"B\", \"2\")] key_plain_src)",
        "  check \"key sees define bodies\"",
        "    (unitCacheKey \"M\" [(\"A\", \"1\")] key_plain_src",
        "      /= unitCacheKey \"M\" [(\"A\", \"2\")] key_plain_src)",
        "  check \"key strips trailing newlines\"",
        "    (unitCacheKey \"M\" [] key_plain_src",
        "      == unitCacheKey \"M\" [] (key_plain_src ++ \"\\n\\n\"))",
        "  check \"key covers gate text\"",
        "    (unitCacheKey \"M\" [] key_plain_src /= unitCacheKey \"M\" [] key_macro_src)",
        "  putStrLn (\"KEY plain \" ++ escapeKey (unitCacheKey \""
        + KEY_PLAIN_MOD + "\" [] key_plain_src))",
        "  putStrLn (\"KEY macro \" ++ escapeKey (unitCacheKey \""
        + KEY_MACRO_MOD + "\" [] key_macro_src))",
        "  putStrLn \"regression: Slice 6 finalizer gap refused at unit level\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label in MARKER_FREE_LABELS:
            lines.append("  expectFree \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
        else:
            lines.append("  expectPure \"" + label + "\" \"" + mod
                         + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 7 typed chains, fixity, and keys pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: finalizer, macro-fed runIO, and ill-scoped shapes fail closed\"")
    lines.append("  putStrLn \"Slice7SpliceCheck: all legs green\"")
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


class HaskellSlice7Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 7 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-obj-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-check-") as tmp:
            check_src = Path(tmp) / "Slice7SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice7-splice-check"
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
            "regression: Slice 6 finalizer gap refused at unit level",
            "positive: Slice 7 typed chains, fixity, and keys pass deterministically",
            "negative: finalizer, macro-fed runIO, and ill-scoped shapes fail closed",
            "Slice7SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Haskell plain key mismatch vs independent oracle")
        self.assertEqual(keys.get("macro"),
                         _render_key_escaped(
                             KEY_MACRO_MOD, [],
                             "#define K7 2\nmodule KeyMacro7 where\n"
                             "val :: Int\nval = 2 + 2"),
                         "Haskell macro key mismatch vs independent oracle")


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
    fin_bad = _java_escape(FIN7_BAD)
    key_plain = _java_escape(KEY_PLAIN_SRC)
    key_macro = _java_escape(KEY_MACRO_SRC)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 7, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Upstream typed-TH corpus check for {@link PureThPhaseHook}, Slice 7 shapes. */
public final class Slice7ThCppCheck {
  private Slice7ThCppCheck() {}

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
    slice7Extras(corpus);
    keyPhotons();
    threadedDriverLegs(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice7ThCppCheck: all legs green");
  }

  private static void slice7Extras(List<String[]> corpus) {
    assertEquals(List.of("qReifyFixity"),
        PureThPhaseHook.pureFixityQueriesForCheck(), "fixity queries named");
    assertEquals(List.of("qReifyInstances", "qLocation", "qLookupName", "qReify"),
        PureThPhaseHook.pureEnvQueriesForCheck(), "older env queries untouched");
    assertEquals(List.of("instanceD", "dataD", "newtypeD", "tySynD"),
        PureThPhaseHook.pureDeclBuildersForCheck(), "decl builders untouched");
    assertTrue(PureThPhaseHook.hasNestedTyped(
        sourceOf(corpus, "typed-nested-lib")), "nested typed quote/splice recognised");
    assertTrue(PureThPhaseHook.hasNestedTyped(
        sourceOf(corpus, "typed-nested-splice")), "nested typed splices recognised");
    assertTrue(!PureThPhaseHook.hasNestedTyped(
        sourceOf(corpus, "helper-free")), "marker-free source is not nested");
    assertTrue(PureThPhaseHook.isSandboxedDepPath("data/vals.txt"),
        "sandbox rule unchanged");
    assertTrue(!PureThPhaseHook.isSandboxedDepPath("/etc/passwd"),
        "absolute dep still escapes");
    String finBad = \"""" + fin_bad + """\";
    assertTrue(PureThPhaseHook.findImpurity(finBad).isPresent(),
        "regression: finalizer refused at unit level");
    assertTrue(PureThPhaseHook.findImpurity(finBad).get().category()
        .equals("CatRunIO"), "finalizer category");
    assertTrue(PureThPhaseHook.findImpurity(finBad).get().symbol()
        .equals("qAddModFinalizer"), "finalizer symbol");
    assertEquals(PureThPhaseHook.evaluateSource("FinBad7", finBad),
        PureThPhaseHook.evaluateSource("FinBad7", finBad), "refusal deterministic");
    System.out.println("slice7 vocabulary and regression agree on both sides");
  }

  private static String sourceOf(List<String[]> corpus, String label) {
    for (String[] row : corpus) {
      if (row[0].equals(label)) {
        return row[2];
      }
    }
    throw new IllegalStateException("missing corpus row: " + label);
  }

  private static void keyPhotons() {
    PureThPhaseHook.CppDefineEnv empty = new PureThPhaseHook.CppDefineEnv();
    String plainSrc = \"""" + key_plain + """\";
    String macroSrc = \"""" + key_macro + """\";
    String plain = PureThPhaseHook.unitCacheKey(\"""" + KEY_PLAIN_MOD + """\", empty, plainSrc);
    String macro = PureThPhaseHook.unitCacheKey(\"""" + KEY_MACRO_MOD + """\", empty, macroSrc);
    System.out.println("KEY plain " + escapeKey(plain));
    System.out.println("KEY macro " + escapeKey(macro));
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc), "key deterministic");
    assertTrue(!plain.equals(PureThPhaseHook.unitCacheKey(
        "OtherMod7", empty, plainSrc)), "key separates units");
    PureThPhaseHook.CppDefineEnv ab = new PureThPhaseHook.CppDefineEnv();
    ab.defineObject("B", "2");
    ab.defineObject("A", "1");
    PureThPhaseHook.CppDefineEnv ba = new PureThPhaseHook.CppDefineEnv();
    ba.defineObject("A", "1");
    ba.defineObject("B", "2");
    assertEquals(PureThPhaseHook.unitCacheKey("M", ab, plainSrc),
        PureThPhaseHook.unitCacheKey("M", ba, plainSrc), "key normalizes define order");
    PureThPhaseHook.CppDefineEnv other = new PureThPhaseHook.CppDefineEnv();
    other.defineObject("A", "9");
    assertTrue(!PureThPhaseHook.unitCacheKey("M", ab, plainSrc).equals(
        PureThPhaseHook.unitCacheKey("M", other, plainSrc)), "key sees define bodies");
    assertEquals(plain, PureThPhaseHook.unitCacheKey(
        \"""" + KEY_PLAIN_MOD + """\", empty, plainSrc + "\\n\\n"), "key strips newlines");
    assertTrue(!plain.equals(macro), "key covers gate text");
    System.out.println("unit cache keys deterministic across modules and flag orders");
  }

  private static String escapeKey(String key) {
    return key.replace("\\0", "\\\\0").replace("\\n", "\\\\n");
  }

  private static void threadedDriverLegs(Path scratch) throws Exception {
    Path dir = scratch.resolve("threaded");
    Files.createDirectories(dir);
    String finBad = \"""" + fin_bad + """\";
    assertTrue(PureThPhaseHook.evaluateSource("FinBad7", finBad).isPresent(),
        "header-blind unit verdict refuses the Slice 6 gap");
    Files.write(dir.resolve("FinBad7.hs"), finBad.getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request direct = new SourceDriver.Request(
        "FinBad7.hs",
        dir.toAbsolutePath(),
        dir.resolve("fin-out.jar").toAbsolutePath(),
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
        "finalizer REFUSED at the driver gate");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("FinBad7"), "module named");
    assertTrue(refused.message().contains("CatRunIO"), "category named");
    assertTrue(refused.message().contains("qAddModFinalizer"), "symbol named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(dir.resolve("fin-out.jar")), "no artifact");
    Files.write(dir.resolve("FinHelper7.hs"), finBad.getBytes(StandardCharsets.UTF_8));
    Files.write(dir.resolve("TopFin7.hs"),
        ("module TopFin7 where\\nimport FinHelper7\\nvalFin = 1\\n")
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request via = new SourceDriver.Request(
        "TopFin7.hs",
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
        "helper finalizer REFUSED through the sibling walk");
    assertTrue(viaRefused.message().contains("via TopFin7"), "via attribution");
    assertTrue(viaRefused.message().contains("qAddModFinalizer"), "symbol named");
    System.out.println("E2E finalizer REFUSED with direct and via attribution");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-typed-macro");
    Files.createDirectories(dir);
    Files.write(dir.resolve("defs7.h"),
        "#define SEVEN7 [|| 7 ||]\\n".getBytes(StandardCharsets.UTF_8));
    String prog = "{-# LANGUAGE CPP #-}\\n"
        + "{-# LANGUAGE TemplateHaskell #-}\\n"
        + "module Main where\\n"
        + "import Language.Haskell.TH\\n"
        + "#include \\"defs7.h\\"\\n"
        + "two :: Int\\n"
        + "two = $$(SEVEN7)\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 1)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("typed-macro-out.jar");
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
    System.out.println("FULL PIPELINE TYPED HEADER MACRO ON JVM: 8");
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


class JavaSlice7Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 7 gate never spawns processes or sockets and stays opt-in."""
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
                      "pureEnvQueries", "pureFixityQueries", "pureQuasiDirections",
                      "pureTopDecls", "unitCacheKey", "stripKeyNewlines",
                      "isSandboxedDepPath", "stripSandboxedDeps",
                      "headerDefinesOf", "threadHeaderDefines",
                      "evaluateFileWithHeaders", "cppDirectiveWordsForCheck",
                      "pureFixityQueriesForCheck",
                      "MAX_SIBLING_FILES", "MAX_THREADED_HEADERS", "via ",
                      "qRunIO", "qAddModFinalizer", "qAddDependentFile",
                      "qAddTopDecls", "qReifyFixity",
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
        # Slice 7 cross-reference: the Java mirror points at the Note
        # that defines the typed/fixity/key shapes in the Haskell hook.
        self.assertIn("See Note [PureTH\n * Slice 7 typed chains, fixity, and unit keys]",
                      hook,
                      "Java mirror must reference the Slice 7 Note")
        self.assertIn("Note [PureTH Slice 7 typed chains, fixity, and unit keys]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 7 Note")
        # All three layers refuse the finalizer under the same category.
        self.assertIn('"qAddModFinalizer"',
                      AST_GATE.read_text(encoding="utf-8"),
                      "AST gate must ban the finalizer too")
        self.assertIn("CatRunIO", AST_GATE.read_text(encoding="utf-8"))

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 7 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice7ThCppCheck.java"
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
                 "ghcjvm.compiler.driver.Slice7ThCppCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        keys = _keys_of(run.stdout)
        self.assertEqual(keys.get("plain"),
                         _render_key_escaped(KEY_PLAIN_MOD, [], KEY_PLAIN_SRC),
                         "Java plain key mismatch vs independent oracle")
        self.assertEqual(keys.get("macro"),
                         _render_key_escaped(
                             KEY_MACRO_MOD, [],
                             "#define K7 2\nmodule KeyMacro7 where\n"
                             "val :: Int\nval = 2 + 2"),
                         "Java macro key mismatch vs independent oracle")
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice7 vocabulary and regression agree on both sides",
            "unit cache keys deterministic across modules and flag orders",
            "E2E finalizer REFUSED with direct and via attribution",
            "Slice7ThCppCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


# Real TH+CPP fixtures executed by the pinned 9.14 oracle (native leg)
# and exported by the real frontend. S7Lib7 exports typed quotations
# as ``Code Q`` across the module boundary (the upstream ``TH_typed``
# chain shape); S7Use7 splices them, including a payload fed by an
# object-like ``#define`` (``DOUBLE7``), a payload fed by an
# ``#include``-threaded header (``SEVEN7`` from ``s7defs7.h``), a
# nested typed splice inside a typed bracket, a ``qReifyFixity`` query
# (``(+)`` is ``infixl 6``), and a cross-module ``qLookupName``; an
# inactive ``#ifdef`` branch carries the impure shape both sides drop.
S7_LIB_HS = """{-# LANGUAGE TemplateHaskell #-}
module S7Lib7 (sevenCode, bump7, sevenVal) where
import Language.Haskell.TH
sevenCode :: Code Q Int
sevenCode = [|| 21 * 2 ||]
bump7 :: Int -> Code Q Int
bump7 n = [|| n + 1 ||]
sevenVal :: Int
sevenVal = 40
"""

S7_DEFS_H = "#define SEVEN7 [|| 7 ||]\n"

S7_USE_HS = """{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskell #-}
module S7Use7 (macroFed7, libFed7, stagedBump7, nestedInQuote7, fixPlus7, lookupSeven7, headerFed7) where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Quasi(..))
import S7Lib7 (sevenCode, bump7, sevenVal)
#define DOUBLE7 [|| 2 ||]
#include "s7defs7.h"
#ifdef NEVER_DEFINED_S7
badInactive = $(runIO getLine)
#endif
macroFed7 :: Int
macroFed7 = $$(DOUBLE7)
libFed7 :: Int
libFed7 = $$(sevenCode)
stagedBump7 :: Int
stagedBump7 = $$(bump7 6)
nestedInQuote7 :: Int
nestedInQuote7 = $$( [|| 1 + $$(sevenCode) ||] )
fixPlus7 :: Int
fixPlus7 = $(do { mf <- qReifyFixity '(+)
               ; case mf of { Just (Fixity p _) -> litE (integerL (fromIntegral p))
                            ; Nothing -> litE (integerL (-1)) } })
lookupSeven7 :: Int
lookupSeven7 = $(do { mn <- qLookupName False "sevenVal"
                   ; case mn of { Just nm -> return (VarE nm)
                                ; Nothing -> fail "lookupSeven7: sevenVal not in scope" } })
headerFed7 :: Int
headerFed7 = $$(SEVEN7)
"""

S7_MAIN_HS = """module Main where
import S7Use7 (macroFed7, libFed7, stagedBump7, nestedInQuote7, fixPlus7, lookupSeven7, headerFed7)
main :: IO ()
main = do
  print macroFed7
  print libFed7
  print stagedBump7
  print nestedInQuote7
  print fixPlus7
  print lookupSeven7
  print headerFed7
"""

S7_ORACLE_EXPECTED = ["2", "42", "7", "43", "6", "40", "7"]

# The conservatism witness: the oracle compiles and runs this (exit 0,
# prints 7) while every gate layer refuses it (CatRunIO).
S7_FIN_HS = """{-# LANGUAGE TemplateHaskell #-}
module S7Fin7 (finVal7) where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Quasi(..))
finVal7 :: Int
finVal7 = $(do { qAddModFinalizer (return ())
               ; litE (integerL 7) })
"""

S7_FIN_MAIN_HS = """module Main where
import S7Fin7 (finVal7)
main :: IO ()
main = print finVal7
"""


class NativeOracleThCpp7(unittest.TestCase):
    """Positive (+): Slice 7 typed chains run natively under -XCPP.

    A ``Code Q`` quotation exported across the module boundary, a
    ``#define``-fed typed splice, an ``#include``-fed typed splice, a
    nested typed splice inside a typed bracket, ``qReifyFixity`` and
    cross-module ``qLookupName`` compile and run natively with
    byte-exact stdout, across an inactive ``#ifdef`` boundary the gate
    classifies. No mocks, no stubs: the real pinned GHC expands the
    real ``HsSyn`` splices after its own CPP.
    """

    def test_real_typed_th_cpp_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-oracle-") as tmp:
            work = Path(tmp)
            (work / "S7Lib7.hs").write_text(S7_LIB_HS, encoding="utf-8")
            (work / "s7defs7.h").write_text(S7_DEFS_H, encoding="utf-8")
            (work / "S7Use7.hs").write_text(S7_USE_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S7_MAIN_HS, encoding="utf-8")
            binary = work / "th-cpp-oracle7"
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
        self.assertEqual(run.stdout.splitlines(), S7_ORACLE_EXPECTED,
                         "native TH+CPP output mismatch")

    def test_oracle_accepts_finalizer_gate_refuses(self) -> None:
        """Negative-oracle leg: the finalizer compiles natively (gate conservatism)."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-fin-oracle-") as tmp:
            work = Path(tmp)
            (work / "S7Fin7.hs").write_text(S7_FIN_HS, encoding="utf-8")
            (work / "Main.hs").write_text(S7_FIN_MAIN_HS, encoding="utf-8")
            binary = work / "fin-oracle7"
            build = subprocess.run(
                [str(ghc), "--make", "-XTemplateHaskell",
                 "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "oracle must compile the finalizer shape:\n"
                             + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "oracle finalizer run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), ["7"],
                         "oracle finalizer output mismatch")


class FrontendExportThCpp7(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 7 fixtures to JSTG.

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
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-export-") as tmp:
            work = Path(tmp)
            (work / "S7Lib7.hs").write_text(S7_LIB_HS, encoding="utf-8")
            (work / "s7defs7.h").write_text(S7_DEFS_H, encoding="utf-8")
            (work / "S7Use7.hs").write_text(S7_USE_HS, encoding="utf-8")
            (work / "S7Main7.hs").write_text(
                S7_MAIN_HS.replace("module Main where", "module S7Main7 where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "-XCPP", "-XTemplateHaskell", "S7Main7.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("S7Lib7", "S7Use7", "S7Main7"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint7(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice7", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        # Seam-inclusive roots, like the Slice 6 lint leg: the
        # cross-file Note references resolve against the files that
        # define them, so only genuine Slice 7 findings can remain.
        # The native-hs AST gate is excluded: its pre-existing
        # catch-all branches predate Slice 7 and are covered by that
        # package's own gates; the strict typecheck below covers the
        # Slice 7 rows instead.
        findings, _ = mod.lint_roots([
            ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java",
            ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java",
            HS_HOOK,
            JAVA_HOOK,
        ])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))

    def test_ast_gate_compiles_strict(self) -> None:
        """The Slice 7 AST-gate rows stay warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; AST gate compile deferred")
        self.assertTrue(AST_GATE.is_file(), "AST gate module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice7-gate-") as tmp:
            proc = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-fno-code", "--make",
                    "PureThImpurityGate.hs", "-outputdir", tmp,
                ],
                cwd=str(ROOT / "native-hs/pure-th"),
                capture_output=True, text=True, timeout=300)
        self.assertEqual(proc.returncode, 0,
                         "strict AST gate typecheck failed:\n" + proc.stderr[-4000:])


if __name__ == "__main__":
    unittest.main()


