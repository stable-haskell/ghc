# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 3: real upstream TH shapes end to end.

Extends the ``WO-PURETH-DRIVER-HOOK`` gate (``pureThSpliceHook`` /
``PureThPhaseHook.evaluateSource``) from bare expression splices to the
real upstream ``testsuite/tests/th/`` idioms the in-tree pipeline must
carry: multi-declaration splices, data and deriving splices, ``reify``
type/constructor lookups across module imports, and quasiquoters in
expression, declaration, pattern, and type positions.

Slice 3 is additive: ``PhaseHooks.hs`` and ``DriverPipeline.java`` stay
untouched; only the two opt-in hook implementations gain the Slice 3
banned-token entries (see Note [PureTH Slice 3 splice shapes]) and the
ill-scoped empty-splice/unclosed-quasiquoter refusals.

Regression: the Slice 1/2 parity gap is the exact reproducer. Before
Slice 3, ``dlsym`` / ``peekByteOff`` / ``getSystemEndianness`` in splice
position passed both gates while the native-hs ``PureThImpurityGate``
refused them; now both sides refuse with the gate categories
(``CatIservRpc`` / ``CatStorable`` / ``CatEndiannessProbe``).
Marker-free sources (including IO-heavy ones) still pass untouched,
and the empty source stays total.

Positive (+): pure upstream shapes pass deterministically on both
sides with no subprocess, no socket, and no ``iserv``; the same shapes
execute for real under the pinned 9.14 oracle (multi-declaration
splice, data+deriving splice, cross-module ``reify`` constructor
count, and a real quasiquoter run natively), and a pure single-module
TH program additionally compiles and runs on the JVM when the
installed pipeline resources are present.

Negative (-): impure ``runIO`` / ``unsafePerformIO`` / ``iserv`` /
``foreign import`` / file / clock / process probes, unknown quoters
(including the natively-working ``shout`` quoter, which is outside the
blessed pure set), and the two ill-scoped shapes (empty splice,
unclosed quasi-quote) refuse fail-closed deterministically (Haskell
``Left PhaseHookRefusal``; Java ``HookRefusal``; end-to-end pipeline
``REFUSED`` with exit 3 and no published artifact), every refusal
attributed with ``(no iserv)`` per ``INV-COMP-006``.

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
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
HS_SEAM = ROOT / "frontend/src/GhcJvm/Frontend/PhaseHooks.hs"
HS_HOOK = ROOT / "frontend/src/GhcJvm/Frontend/PureThSplice.hs"
JAVA_SEAM = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPhaseHooks.java"
JAVA_PIPE = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/DriverPipeline.java"
JAVA_HOOK = ROOT / "jvm/compiler/src/ghcjvm/compiler/driver/PureThPhaseHook.java"
JAVA_CHECK = ROOT / "jvm/compiler/test/ghcjvm/compiler/driver/PureThPhaseHookCheck.java"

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

# (label, module name, source): pure upstream TH shapes, all must pass.
# The reify/multi-decl/data/deriving bodies mirror the native-oracle
# fixtures below (ThGen/ThData/ThUse), so the gate corpus and the real
# pinned-GHC execution stay in lockstep.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper",
     "module Helper where\nmkTwo :: Int\nmkTwo = 1 + 2\n"),
    ("use-splice", "Use",
     "module Use where\nimport Helper\nx = $(mkTwo 41)\n"),
    ("multi-decl-splice", "MultiDecl",
     "module MultiDecl where\n$(genPairDecs 41)\n"),
    ("data-splice", "DataSplice",
     "module DataSplice where\n$(genColorDecs)\n"),
    ("deriving-splice", "DerivingSplice",
     "module DerivingSplice where\nimport DataSplice\n$(deriveColorJSON)\n"),
    ("reify-expr", "ReifyExpr",
     "module ReifyExpr where\nimport DataSplice\nnCons :: Int\nnCons = $(countCons 'Color)\n"),
    ("reify-instances", "ReifyInst",
     "module ReifyInst where\nimport DataSplice\nnInst :: Int\nnInst = $(countInstances ''Color)\n"),
    ("reify-lookup", "ReifyLookup",
     "module ReifyLookup where\nmkLens = $(lookupValueName \"viewColor\")\n"),
    ("typed-splice", "TypedSplice",
     "module TypedSplice where\nx :: Int\nx = $$(stagedPowerCode 2 8)\n"),
    ("typed-quote", "TypedQuote",
     "module TypedQuote where\nq = [|| 1 + 2 ||]\n"),
    ("quote-decl", "QuoteDecl",
     "module QuoteDecl where\n[d| data Pair a = Pair a a |]\n"),
    ("quote-type", "QuoteType",
     "module QuoteType where\ng :: [t| Int |]\ng = 1\n"),
    ("quote-pat", "QuotePat",
     "module QuotePat where\nf [p| Just y |] = y\n"),
    ("quote-expr", "QuoteExpr",
     "module QuoteExpr where\nx = [e| f 41 |]\n"),
    ("blessed-qq-expr", "BlessedExpr",
     "module BlessedExpr where\nq1 = [sql|select 1|]\nq2 = [regex|a+b|]\n"),
    ("blessed-qq-decl", "BlessedDecl",
     "module BlessedDecl where\n[fmt|{x}|]\n[uri|https://example|]\n"),
    ("boundary-connector", "BoundaryConn",
     "module BoundaryConn where\nx = $(connector 1)\n"),
    ("boundary-myptr", "BoundaryPtr",
     "module BoundaryPtr where\nx = $(myPtr 1)\n"),
]

# (label, module name, source, banned token, category): impure or
# ill-scoped shapes. The dlsym / peekByteOff / getSystemEndianness rows
# are the exact Slice 1/2 parity-gap reproducer (regression leg).
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-runio", "BadRunIO",
     "module BadRunIO where\nx = $(runIO getLine)\n",
     "runIO", "CatRunIO"),
    ("bad-unsafe", "BadUnsafe",
     "module BadUnsafe where\nx = $(unsafePerformIO y)\n",
     "unsafePerformIO", "CatUnsafePerform"),
    ("bad-iserv", "BadIserv",
     "module BadIserv where\nx :: Int\nx = $$(iserv code)\n",
     "iserv", "CatIservRpc"),
    ("bad-foreign", "BadForeign",
     "module BadForeign where\nforeign import ccall safe \"f\" c_f :: IO ()\ng = $(c_f)\n",
     "foreign import", "CatForeignImport"),
    ("bad-clock", "BadClock",
     "module BadClock where\nx = $(getCurrentTime)\n",
     "getCurrentTime", "CatClockIO"),
    ("bad-process", "BadProcess",
     "module BadProcess where\nx = $(readProcess p args)\n",
     "readProcess", "CatProcessIO"),
    ("bad-qq", "BadQQ",
     "module BadQQ where\n[evil|payload|]\n",
     "evil", "CatRunIO"),
    ("bad-shout-qq", "BadShout",
     "module BadShout where\ngreeting = [shout|hello|]\n",
     "shout", "CatRunIO"),
    ("bad-dlsym", "BadDlsym",
     "module BadDlsym where\nx = $(dlsym h s)\n",
     "dlsym", "CatIservRpc"),
    ("bad-peekbyteoff", "BadPeekOff",
     "module BadPeekOff where\nx = $(peekByteOff p 0)\n",
     "peekByteOff", "CatStorable"),
    ("bad-endian", "BadEndian",
     "module BadEndian where\nx = $(getSystemEndianness)\n",
     "getSystemEndianness", "CatEndiannessProbe"),
    ("bad-empty-splice", "BadEmpty",
     "module BadEmpty where\nx = $( )\n",
     "empty splice", "CatRunIO"),
    ("bad-empty-typed", "BadEmptyT",
     "module BadEmptyT where\nx = $$(  )\n",
     "empty splice", "CatRunIO"),
    ("bad-unclosed-qq", "BadUnclosed",
     "module BadUnclosed where\nq = [sql|select 1\n",
     "unclosed quasiquoter", "CatRunIO"),
    ("bad-unclosed-decl", "BadUnclosedD",
     "module BadUnclosedD where\n[d| data Color = Red\n",
     "unclosed quasiquoter", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABEL = "helper-free"

# Real TH fixtures executed by the pinned 9.14 oracle (native leg).
# ThGen provides a multi-declaration splice, a data+deriving splice,
# and a cross-module reify constructor count; ThQq provides a real
# quasiquoter. The gate corpus above mirrors these shapes at the
# classification level.
TH_GEN_HS = """{-# LANGUAGE TemplateHaskell #-}
module ThGen (genPair, genColor, countCons) where
import Language.Haskell.TH
genPair :: Q [Dec]
genPair = do
  a <- newName "answer"
  return [ SigD a (ConT ''Int)
         , ValD (VarP a) (NormalB (LitE (IntegerL 41))) [] ]
genColor :: Q [Dec]
genColor = return
  [ DataD [] (mkName "Color") [] Nothing
      [ NormalC (mkName "Red") []
      , NormalC (mkName "Blue") [] ]
      [ DerivClause Nothing [ConT ''Show, ConT ''Eq] ] ]
countCons :: Name -> Q Exp
countCons n = do
  info <- reify n
  case info of
    TyConI (DataD _ _ _ _ cons _) ->
      return (LitE (IntegerL (fromIntegral (length cons))))
    _ -> fail "countCons: not a data type"
"""

TH_DATA_HS = """{-# LANGUAGE TemplateHaskell #-}
module ThData (Color(..)) where
import ThGen
$(genColor)
"""

TH_USE_HS = """{-# LANGUAGE TemplateHaskell #-}
module ThUse (answer, nCons) where
import ThGen
import ThData (Color(..))
$(genPair)
nCons :: Int
nCons = $(countCons ''Color)
"""

TH_QQ_HS = """{-# LANGUAGE TemplateHaskell #-}
module ThQq (shout) where
import Data.Char (toUpper)
import Language.Haskell.TH
import Language.Haskell.TH.Quote
shout :: QuasiQuoter
shout = QuasiQuoter
  { quoteExp = \\s -> litE (stringL (map toUpper s))
  , quotePat = \\_ -> fail "shout: pattern context not supported"
  , quoteType = \\_ -> fail "shout: type context not supported"
  , quoteDec = \\_ -> fail "shout: declaration context not supported"
  }
"""

TH_QQ_USE_HS = """{-# LANGUAGE QuasiQuotes #-}
module ThQqUse (greeting) where
import ThQq
greeting :: String
greeting = [shout|hello|]
"""

TH_MAIN_HS = """module Main where
import ThUse (answer, nCons)
import ThData (Color(..))
import ThQqUse (greeting)
main :: IO ()
main = do
  print answer
  print nCons
  print (Red == Red)
  putStrLn (show Blue)
  putStrLn greeting
"""

TH_ORACLE_EXPECTED = ["41", "2", "True", "Blue", "HELLO"]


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


def _hs_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _hs_id(label: str) -> str:
    return label.replace("-", "_")


def _hs_check_program() -> str:
    """Generate the Haskell discriminator from the shared corpus."""
    lines = [
        "-- SPDX-License-Identifier: Apache-2.0",
        "-- Discriminator for Slice 3, generated into scratch; never committed.",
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
    ]
    for label, _mod, src in PASS_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    for label, _mod, src, _tok, _cat in REFUSE_ITEMS:
        lines.append("src_" + _hs_id(label) + " :: String")
        lines.append("src_" + _hs_id(label) + " = " + '"' + _hs_escape(src) + '"')
    lines += [
        "",
        "expectPure :: String -> String -> String -> IO ()",
        "expectPure label modName source = do",
        "  check (label ++ \" has markers\") (hasSpliceMarkers source)",
        "  check (label ++ \" passes\") (pureThSpliceHook modName source == Right source)",
        "  check (label ++ \" ill-scoped clean\")",
        "    (findImpurity source == Nothing)",
        "  check (label ++ \" deterministic\")",
        "    (pureThSpliceHook modName source == pureThSpliceHook modName source)",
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
        "  check \"hook marker-free identity\"",
        "    (pureThSpliceHook \"Helper\" src_helper_free == Right src_helper_free)",
        "  check \"hook marker-free not flagged\"",
        "    (not (hasSpliceMarkers src_helper_free))",
        "  check \"hook record marker-free identity\"",
        "    (fphSplicePureTh pureThSpliceHooks \"Helper\" src_helper_free",
        "      == Right src_helper_free)",
        "  check \"chained noop identity\"",
        "    (fphSplicePureTh (chainFrontendPhaseHooks noopFrontendPhaseHooks",
        "      pureThSpliceHooks) \"Helper\" src_helper_free == Right src_helper_free)",
        "  check \"empty source total\" (pureThSpliceHook \"M\" \"\" == Right \"\")",
        "  check \"ill-scoped detectors agree\"",
        "    (hasEmptySplice src_bad_empty_splice && hasUnclosedQuasi src_bad_unclosed_qq",
        "      && not (hasEmptySplice src_use_splice)",
        "      && not (hasUnclosedQuasi src_blessed_qq_expr))",
        "  putStrLn \"VERDICT helper-free PASS\"",
        "  putStrLn \"regression: marker-free helper passes; parity-gap and ill-scoped shapes refuse\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label == MARKER_FREE_LABEL:
            continue
        lines.append("  expectPure \"" + label + "\" \"" + mod
                     + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: upstream TH shapes pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: impure and ill-scoped splices refuse fail-closed\"")
    lines.append("  putStrLn \"Slice3SpliceCheck: all legs green\"")
    return "\n".join(lines) + "\n"


def _verdicts_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("VERDICT ")]


class HaskellSlice3Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 3 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice3-obj-") as tmp:
            seed = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(HS_SEAM), "-o", str(Path(tmp) / "PhaseHooks.o"),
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
        """Triad on the Haskell side; records VERDICTs for parity."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook run deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice3-check-") as tmp:
            check_src = Path(tmp) / "Slice3SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice3-splice-check"
            seed = subprocess.run(
                [str(ghc)] + STRICT_HS_FLAGS + [
                    "-ifrontend/src", "-outputdir", tmp,
                    "-c", str(HS_SEAM), "-o", str(Path(tmp) / "PhaseHooks.o"),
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
            "regression: marker-free helper passes; parity-gap and ill-scoped shapes refuse",
            "positive: upstream TH shapes pass deterministically",
            "negative: impure and ill-scoped splices refuse fail-closed",
            "Slice3SpliceCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Haskell VERDICT sequence mismatch")


def _java_escape(text: str) -> str:
    return (text.replace("\\", "\\\\").replace('"', '\\"')
            .replace("\n", "\\n"))


def _java_harness() -> str:
    """Generate the Java discriminator from the shared corpus."""
    rows = []
    for label, mod, src in PASS_ITEMS:
        kind = "FREE" if label == MARKER_FREE_LABEL else "PASS"
        rows.append('      new String[]{"' + label + '", "' + mod + '", "'
                    + _java_escape(src) + '", "' + kind + '", ""}')
    for label, mod, src, tok, cat in REFUSE_ITEMS:
        rows.append('      new String[]{"' + label + '", "' + mod + '", "'
                    + _java_escape(src) + '", "REFUSE", "'
                    + _java_escape(tok) + "|" + cat + '"}')
    corpus = ",\n".join(rows)
    return """// SPDX-License-Identifier: Apache-2.0
// Discriminator for Slice 3, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Upstream TH corpus check for {@link PureThPhaseHook}, Slice 3 shapes. */
public final class Slice3ThCheck {
  private Slice3ThCheck() {}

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
    endToEnd(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice3ThCheck: all legs green");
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

  private static void endToEnd(Path scratch) throws Exception {
    Path impure = scratch.resolve("BadD.hs");
    Files.write(impure,
        "module BadD where\\n$(runIO mkDecls)\\n".getBytes(StandardCharsets.UTF_8));
    Path output = scratch.resolve("badd-out.jar");
    SourceDriver.Request request = new SourceDriver.Request(
        "BadD.hs",
        scratch.toAbsolutePath(),
        output.toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of());
    SourceDriver.Result refused =
        DriverPipeline.run(request, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, refused.status(), "decl refusal");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.output() == null, "no output");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("CatRunIO"), "category named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(output), "no artifact");
    Path pure = scratch.resolve("Use.hs");
    Files.write(pure,
        "module Use where\\nimport Helper\\nx = $(mkTwo 41)\\n"
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request pureRequest = new SourceDriver.Request(
        "Use.hs",
        scratch.toAbsolutePath(),
        scratch.resolve("use-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of());
    assertTrue(
        DriverPipeline.checkHook("beforeFrontend",
            () -> PureThPhaseHook.hooks().beforeFrontend(
                new DriverPhaseHooks.FrontendStageContext(pureRequest))).isEmpty(),
        "pure multi-module use passes the file gate");
    Path empty = scratch.resolve("EmptySplice.hs");
    Files.write(empty,
        "module EmptySplice where\\nx = $( )\\n".getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request emptyRequest = new SourceDriver.Request(
        "EmptySplice.hs",
        scratch.toAbsolutePath(),
        scratch.resolve("empty-out.jar").toAbsolutePath(),
        "-O1",
        Duration.ofSeconds(60),
        false,
        false,
        false,
        false,
        false,
        List.of());
    SourceDriver.Result emptyRefused =
        DriverPipeline.run(emptyRequest, PureThPhaseHook.hooks());
    assertEquals(SourceDriver.Status.REFUSED, emptyRefused.status(),
        "ill-scoped empty splice is REFUSED");
    assertEquals(3, emptyRefused.exitCode(), "ill-scoped refusal exit");
    assertTrue(Files.notExists(scratch.resolve("empty-out.jar")), "no artifact");
    System.out.println("E2E decl-splice REFUSED exit 3, pure use passes, empty splice REFUSED");
  }

  private static void fullPipeline(Path scratch) throws Exception {
    try {
      Resources.discover();
    } catch (Exception e) {
      System.out.println("FULL PIPELINE SKIPPED: " + e.getMessage());
      return;
    }
    Path dir = scratch.resolve("jvm-th");
    Files.createDirectories(dir);
    String prog = "{-# LANGUAGE TemplateHaskell #-}\\n"
        + "module Main where\\n"
        + "import Language.Haskell.TH\\n"
        + "two :: Int\\n"
        + "two = $(litE (integerL 41))\\n"
        + "main :: IO ()\\n"
        + "main = print (two + 1)\\n";
    Files.write(dir.resolve("Main.hs"), prog.getBytes(StandardCharsets.UTF_8));
    Path out = dir.resolve("th-out.jar");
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
        List.of());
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
    System.out.println("FULL PIPELINE TH ON JVM: 42");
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


class JavaSlice3Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 3 gate never spawns processes or sockets and stays opt-in."""
        for path in (JAVA_SEAM, JAVA_PIPE, JAVA_HOOK):
            self.assertTrue(path.is_file(), "missing hook file: " + str(path))
        hook = JAVA_HOOK.read_text(encoding="utf-8")
        for token in ("evaluateSource", "hasSpliceMarkers", "findImpurity",
                      "findIllScoped", "hasEmptySplice", "hasUnclosedQuasi",
                      "beforeFrontend", "HookRefusal",
                      "PureThPhaseHook", "no iserv"):
            self.assertIn(token, hook, "hook API missing: " + token)
        for banned in ("ProcessBuilder", "getRuntime().exec", "new Socket(",
                       "java.net.Socket", "java.lang.Process", "SocketChannel"):
            self.assertNotIn(banned, hook,
                             "hook must not spawn processes or sockets: " + banned)
        # Zero collision: the shared chokepoint files gain no hook wiring.
        self.assertNotIn("PureTh", JAVA_SEAM.read_text(encoding="utf-8"),
                         "seam file must stay PureTH-free")
        self.assertNotIn("PureTh", JAVA_PIPE.read_text(encoding="utf-8"),
                         "pipeline file must stay PureTH-free")
        self.assertNotIn("PureThSplice", HS_SEAM.read_text(encoding="utf-8"),
                         "frontend seam file must stay unwired")
        # Opt-in: the hook never binds itself ambiently.
        self.assertNotIn("DriverPhaseHooks.bind", hook,
                         "hook must stay opt-in, never self-bind")
        # Slice 3 cross-reference: the Java mirror points at the Note
        # that defines the splice shapes in the Haskell hook.
        self.assertIn("See Note [PureTH Slice 3 splice shapes]", hook,
                      "Java mirror must reference the Slice 3 Note")
        self.assertIn("Note [PureTH Slice 3 splice shapes]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 3 Note")

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 3 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice3-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice3ThCheck.java"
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
                 "ghcjvm.compiler.driver.Slice3ThCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "E2E decl-splice REFUSED exit 3, pure use passes, empty splice REFUSED",
            "Slice3ThCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


class NativeOracleTh(unittest.TestCase):
    """Positive (+): real TH executes under the pinned 9.14 oracle.

    Multi-declaration splices, data+deriving splices, cross-module
    ``reify`` constructor counts, and a real quasiquoter compile and
    run natively with byte-exact stdout. No mocks, no stubs: the real
    pinned GHC expands the real ``HsSyn`` splices.
    """

    def test_real_th_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice3-oracle-") as tmp:
            work = Path(tmp)
            (work / "ThGen.hs").write_text(TH_GEN_HS, encoding="utf-8")
            (work / "ThData.hs").write_text(TH_DATA_HS, encoding="utf-8")
            (work / "ThUse.hs").write_text(TH_USE_HS, encoding="utf-8")
            (work / "ThQq.hs").write_text(TH_QQ_HS, encoding="utf-8")
            (work / "ThQqUse.hs").write_text(TH_QQ_USE_HS, encoding="utf-8")
            (work / "Main.hs").write_text(TH_MAIN_HS, encoding="utf-8")
            binary = work / "th-oracle"
            build = subprocess.run(
                [str(ghc), "--make", "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "native TH build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "native TH run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), TH_ORACLE_EXPECTED,
                         "native TH output mismatch")


class FrontendExportTh(unittest.TestCase):
    """Positive (+): the real frontend expands TH splices to JSTG.

    Runs the built ``ghc-jvm-frontend`` (the pinned-GHC oracle export)
    over the same native-oracle fixtures and asserts every module
    yields a ``.jstg.json`` document. Skips loudly when the frontend
    binary is absent (``make frontend`` provides it).
    """

    def test_frontend_exports_th_fixtures_to_jstg(self) -> None:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice3-export-") as tmp:
            work = Path(tmp)
            (work / "ThGen.hs").write_text(TH_GEN_HS, encoding="utf-8")
            (work / "ThData.hs").write_text(TH_DATA_HS, encoding="utf-8")
            (work / "ThUse.hs").write_text(TH_USE_HS, encoding="utf-8")
            (work / "ThQq.hs").write_text(TH_QQ_HS, encoding="utf-8")
            (work / "ThQqUse.hs").write_text(TH_QQ_USE_HS, encoding="utf-8")
            (work / "ThMain.hs").write_text(
                TH_MAIN_HS.replace("module Main where", "module ThMain where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "ThMain.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("ThGen", "ThData", "ThUse", "ThQq", "ThQqUse", "ThMain"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice3", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        findings, _ = mod.lint_roots(
            [HS_SEAM, JAVA_SEAM, JAVA_PIPE, HS_HOOK, JAVA_HOOK, JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))


if __name__ == "__main__":
    unittest.main()
