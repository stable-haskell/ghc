# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for Slice 4: declaration builders, environment
queries, and nested typed splices end to end.

Extends the ``WO-PURETH-DRIVER-HOOK`` gate (``pureThSpliceHook`` /
``PureThPhaseHook.evaluateSource``) from the Slice 3 shapes to the
remaining upstream ``testsuite/tests/th/`` idioms the in-tree pipeline
must carry: declaration builders (``instanceD`` / ``dataD`` /
``newtypeD`` / ``tySynD`` lowering to pure ``[Dec]`` groups),
cross-module environment queries (``qReifyInstances`` / ``qLocation`` /
``qLookupName`` over the already-loaded interface environment), and
nested typed brackets/splices (``[|| [|| ... ||] ||]``,
``$$(f $$(g))``, and the mixed ``$$(code [|| ... ||])``).

Slice 4 is additive: ``PhaseHooks.hs`` and ``DriverPipeline.java`` stay
untouched; only the two opt-in hook implementations gain the Slice 4
vocabulary (see Note [PureTH Slice 4 declaration and environment
shapes]) and the widened ``qRunIO`` banned-table row.

Regression: the Slice 3 ``qRunIO`` gap is the exact reproducer. Before
Slice 4, ``qRunIO`` in splice position passed both gates while
expressing arbitrary compile-time ``IO`` (the capital ``R`` dodges the
``runIO`` token); now both sides refuse with ``CatRunIO``. Pure
vocabulary (builders, queries, nesting) keeps passing, so the fix
closes only the impure shape. Marker-free sources still pass
untouched, and the empty source stays total.

Positive (+): pure Slice 4 shapes pass deterministically on both
sides with no subprocess, no socket, and no ``iserv``; the same shapes
execute for real under the pinned 9.14 oracle (``dataD`` / ``newtypeD``
/ ``tySynD`` / ``instanceD`` generation, cross-module
``qReifyInstances`` counts, ``qLocation`` file names, ``qLookupName``
value resolution, and nested/cross-module typed splices), and a pure
single-module TH program additionally compiles and runs on the JVM
when the installed pipeline resources are present.

Negative (-): every ``qRunIO`` shape (bare, qualified, typed-splice,
quotation-nested, builder-adjacent, environment-adjacent) refuses
fail-closed deterministically alongside the carry-over ``runIO``,
empty-splice, and unclosed-quasiquoter refusals (Haskell ``Left
PhaseHookRefusal``; Java ``HookRefusal``; end-to-end pipeline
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

# (label, module name, source): pure Slice 4 shapes, all must pass.
# The builder/query/nesting bodies mirror the native-oracle fixtures
# below (ThGen4/ThData4/ThUse4), so the gate corpus and the real
# pinned-GHC execution stay in lockstep.
PASS_ITEMS: list[tuple[str, str, str]] = [
    ("helper-free", "Helper",
     "module Helper where\nmkTwo :: Int\nmkTwo = 1 + 2\n"),
    ("instance-splice", "InstanceSplice",
     "module InstanceSplice where\n$(genEmptyInstance ''Color4)\n"),
    ("instanced-builder", "InstanceDBuild",
     "module InstanceDBuild where\nimport Language.Haskell.TH\nmkInst = instanceD (cxt []) (conT ''Empty4) []\nx = $(mkInst)\n"),
    ("datad-builder", "DataDBuild",
     "module DataDBuild where\nimport Language.Haskell.TH\nmkData = dataD (cxt []) (mkName \"Shape\") [] Nothing [] []\nx = $(mkData)\n"),
    ("newtyped-builder", "NewtypeDBuild",
     "module NewtypeDBuild where\nimport Language.Haskell.TH\nmkNew con = newtypeD (cxt []) (mkName \"Age\") [] Nothing con []\nx = $(mkNew c)\n"),
    ("tysynd-builder", "TySynDBuild",
     "module TySynDBuild where\nimport Language.Haskell.TH\nmkSyn = tySynD (mkName \"Answer\") [] (conT ''Int)\nx = $(mkSyn)\n"),
    ("reify-instances-q", "ReifyQInst",
     "module ReifyQInst where\nimport DataSplice4\nnInst :: Int\nnInst = $(do ds <- qReifyInstances ''Show [ConT ''Color4]\n return (LitE (IntegerL 1)))\n"),
    ("location-query", "LocQuery",
     "module LocQuery where\nwhat = $(do l <- qLocation\n return (LitE (StringL (loc_filename l))))\n"),
    ("lookupname-query", "LookupQuery",
     "module LookupQuery where\nm = $(do n <- qLookupName False \"f\"\n return (maybe (LitE (IntegerL 0)) VarE n))\n"),
    ("nested-typed-bracket", "NestBracket",
     "module NestBracket where\nq = [|| [|| 1 ||] ||]\n"),
    ("nested-typed-splice", "NestSplice",
     "module NestSplice where\nx = $$(f $$(g 1))\n"),
    ("nested-mixed", "NestMixed",
     "module NestMixed where\nx = $$(code [|| 1 + 2 ||])\n"),
    ("cross-module-env", "CrossEnv",
     "module CrossEnv where\nimport DataSplice4\nnInst = $(countReify ''Color4)\nloc = $(locStr)\n"),
    ("boundary-qrunio", "BoundaryQRun",
     "module BoundaryQRun where\nx = $(myqRunIO 1)\n"),
    ("boundary-runio-suffix", "BoundaryRunSfx",
     "module BoundaryRunSfx where\nx = $(runIOU 1)\n"),
]

# (label, module name, source, banned token, category): impure or
# ill-scoped shapes. The qRunIO rows are the exact Slice 3 gap
# reproducer (regression leg): Slice 3 passed them, Slice 4 refuses.
REFUSE_ITEMS: list[tuple[str, str, str, str, str]] = [
    ("bad-qrunio", "BadQRunIO",
     "module BadQRunIO where\nx = $(qRunIO getLine)\n",
     "qRunIO", "CatRunIO"),
    ("bad-qrunio-qualified", "BadQRunIOQ",
     "module BadQRunIOQ where\nx = $(Q.qRunIO getLine)\n",
     "qRunIO", "CatRunIO"),
    ("bad-qrunio-typed", "BadQRunT",
     "module BadQRunT where\nx :: Int\nx = $$(qRunIO getLine)\n",
     "qRunIO", "CatRunIO"),
    ("bad-qrunio-nested", "BadQRunNest",
     "module BadQRunNest where\nq = [|| $(qRunIO getLine) ||]\n",
     "qRunIO", "CatRunIO"),
    ("bad-qrunio-builder", "BadQRunInst",
     "module BadQRunInst where\nmkBad = instanceD (cxt []) (conT ''E) []\nx = $(qRunIO mkBad)\n",
     "qRunIO", "CatRunIO"),
    ("bad-qrunio-env", "BadQRunEnv",
     "module BadQRunEnv where\nx = $(do l <- qLocation\n qRunIO (print l))\n",
     "qRunIO", "CatRunIO"),
    ("bad-runio", "BadRunIO4",
     "module BadRunIO4 where\nx = $(runIO getLine)\n",
     "runIO", "CatRunIO"),
    ("bad-runio-typed-nest", "BadRunNest",
     "module BadRunNest where\nx = $$(f $(runIO getLine))\n",
     "runIO", "CatRunIO"),
    ("bad-empty-splice", "BadEmpty4",
     "module BadEmpty4 where\nx = $( )\n",
     "empty splice", "CatRunIO"),
    ("bad-unclosed-qq", "BadUnclosed4",
     "module BadUnclosed4 where\nq = [sql|select 1\n",
     "unclosed quasiquoter", "CatRunIO"),
]

EXPECTED_VERDICTS = (
    [("VERDICT " + label + " PASS") for label, _, _ in PASS_ITEMS]
    + [("VERDICT " + label + " REFUSE") for label, _, _, _, _ in REFUSE_ITEMS]
)

MARKER_FREE_LABEL = "helper-free"

# Real TH fixtures executed by the pinned 9.14 oracle (native leg).
# ThGen4 provides the Slice 4 declaration builders (dataD/newtypeD/
# tySynD/instanceD over a fresh shape family), the cross-module
# environment queries (qReifyInstances/qLocation/qLookupName), and a
# cross-module typed quotation; ThData4/ThUse4 carry them across the
# module boundary the gate corpus classifies at the text level.
TH_GEN4_HS = """{-# LANGUAGE TemplateHaskell #-}
module ThGen4 (Empty4, genDecls4, countEmpty4, locBase4Exp, lookupAnswer4, qqFortyTwo) where
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (Quasi(..))
import System.FilePath (takeFileName)
class Empty4 a
genDecls4 :: Q [Dec]
genDecls4 = sequence
  [ dataD (cxt []) (mkName "Color4") [] Nothing
      [normalC (mkName "Red4") [], normalC (mkName "Blue4") []]
      [derivClause Nothing [conT ''Show, conT ''Eq]]
  , newtypeD (cxt []) (mkName "Age4") [] Nothing
      (normalC (mkName "MkAge4") [bangType (bang noSourceUnpackedness noSourceStrictness) (conT ''Int)])
      [derivClause Nothing [conT ''Show]]
  , tySynD (mkName "Answer4") [] (conT ''Int)
  , instanceD (cxt []) (appT (conT ''Empty4) (conT ''Int)) []
  ]
countEmpty4 :: Name -> Q Exp
countEmpty4 n = do
  ds <- qReifyInstances n [ConT ''Int]
  return (LitE (IntegerL (fromIntegral (length ds))))
locBase4Exp :: Q Exp
locBase4Exp = do
  l <- qLocation
  return (LitE (StringL (takeFileName (loc_filename l))))
lookupAnswer4 :: Q Exp
lookupAnswer4 = do
  mn <- qLookupName False "answer4val"
  case mn of
    Just n -> return (VarE n)
    Nothing -> fail "lookupAnswer4: answer4val not in scope"
qqFortyTwo :: Code Q Int
qqFortyTwo = [|| 21 * 2 ||]
"""

TH_DATA4_HS = """{-# LANGUAGE TemplateHaskell #-}
module ThData4 where
import ThGen4
$(genDecls4)
answer4val :: Int
answer4val = 40
"""

TH_USE4_HS = """{-# LANGUAGE TemplateHaskell #-}
module ThUse4 (nEmpty4, locBase4, answer4, typedNest4, qqVal4) where
import ThGen4
import ThData4 (answer4val)
nEmpty4 :: Int
nEmpty4 = $(countEmpty4 ''Empty4)
locBase4 :: String
locBase4 = $(locBase4Exp)
answer4 :: Int
answer4 = $(lookupAnswer4)
typedNest4 :: Int
typedNest4 = $$( [|| 1 + 2 ||] )
qqVal4 :: Int
qqVal4 = $$(qqFortyTwo)
"""

TH_MAIN4_HS = """module Main where
import ThData4 (Color4(..), Age4(..), Answer4)
import ThUse4 (nEmpty4, locBase4, answer4, typedNest4, qqVal4)
main :: IO ()
main = do
  print nEmpty4
  putStrLn locBase4
  print answer4
  print typedNest4
  print qqVal4
  print (Red4 == Red4)
  print (MkAge4 7)
  print (40 + 2 :: Answer4)
"""

TH_ORACLE4_EXPECTED = ["1", "ThUse4.hs", "40", "3", "42", "True", "MkAge4 7", "42"]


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
        "-- Discriminator for Slice 4, generated into scratch; never committed.",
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
        "      && not (hasEmptySplice src_instance_splice)",
        "      && not (hasUnclosedQuasi src_nested_mixed))",
        "  check \"pure decl builders\"",
        "    (pureDeclBuilders == [\"instanceD\", \"dataD\", \"newtypeD\", \"tySynD\"])",
        "  check \"pure env queries\"",
        "    (pureEnvQueries == [\"qReifyInstances\", \"qLocation\", \"qLookupName\", \"qReify\"])",
        "  check \"nested typed recognised\"",
        "    (hasNestedTyped src_nested_typed_bracket && hasNestedTyped src_nested_typed_splice",
        "      && hasNestedTyped src_nested_mixed",
        "      && not (hasNestedTyped src_helper_free)",
        "      && not (hasNestedTyped src_instance_splice))",
        "  putStrLn \"VERDICT helper-free PASS\"",
        "  putStrLn \"regression: qRunIO gap refused; builders/queries/nesting pass\"",
    ]
    for label, mod, _src in PASS_ITEMS:
        if label == MARKER_FREE_LABEL:
            continue
        lines.append("  expectPure \"" + label + "\" \"" + mod
                     + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"positive: Slice 4 declaration/environment/nesting shapes pass deterministically\"")
    for label, mod, _src, tok, cat in REFUSE_ITEMS:
        lines.append("  expectRefused \"" + label + "\" \"" + mod + "\" \""
                     + _hs_escape(tok) + "\" \"" + cat + "\" src_" + _hs_id(label))
    lines.append("  putStrLn \"negative: qRunIO and carry-over shapes refuse fail-closed\"")
    lines.append("  putStrLn \"Slice4SpliceCheck: all legs green\"")
    return "\n".join(lines) + "\n"


def _verdicts_of(output: str) -> list[str]:
    return [line for line in output.splitlines() if line.startswith("VERDICT ")]


class HaskellSlice4Gate(unittest.TestCase):
    def test_hook_module_compiles_clean_under_strict_flags(self) -> None:
        """Regression: the Slice 4 hook stays warning-clean under the strict set."""
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; hook compile deferred")
        self.assertTrue(HS_HOOK.is_file(), "hook module missing")
        with tempfile.TemporaryDirectory(prefix="pureth-slice4-obj-") as tmp:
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
        with tempfile.TemporaryDirectory(prefix="pureth-slice4-check-") as tmp:
            check_src = Path(tmp) / "Slice4SpliceCheck.hs"
            check_src.write_text(_hs_check_program(), encoding="utf-8")
            binary = Path(tmp) / "slice4-splice-check"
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
            "regression: qRunIO gap refused; builders/queries/nesting pass",
            "positive: Slice 4 declaration/environment/nesting shapes pass deterministically",
            "negative: qRunIO and carry-over shapes refuse fail-closed",
            "Slice4SpliceCheck: all legs green",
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
// Discriminator for Slice 4, generated into scratch; never committed.
package ghcjvm.compiler.driver;

import ghcjvm.compiler.SourceDriver;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;

/** Upstream TH corpus check for {@link PureThPhaseHook}, Slice 4 shapes. */
public final class Slice4ThCheck {
  private Slice4ThCheck() {}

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
    slice4Extras(corpus);
    endToEnd(Path.of(args[0]));
    fullPipeline(Path.of(args[0]));
    System.out.println("Slice4ThCheck: all legs green");
  }

  private static String sourceOf(List<String[]> corpus, String label) {
    for (String[] row : corpus) {
      if (row[0].equals(label)) {
        return row[2];
      }
    }
    throw new IllegalStateException("missing corpus row: " + label);
  }

  private static void slice4Extras(List<String[]> corpus) {
    assertEquals(List.of("instanceD", "dataD", "newtypeD", "tySynD"),
        PureThPhaseHook.pureDeclBuildersForCheck(), "decl builders");
    assertEquals(List.of("qReifyInstances", "qLocation", "qLookupName", "qReify"),
        PureThPhaseHook.pureEnvQueriesForCheck(), "env queries");
    assertTrue(PureThPhaseHook.hasNestedTyped(sourceOf(corpus, "nested-typed-bracket")),
        "nested bracket recognised");
    assertTrue(PureThPhaseHook.hasNestedTyped(sourceOf(corpus, "nested-typed-splice")),
        "nested splice recognised");
    assertTrue(PureThPhaseHook.hasNestedTyped(sourceOf(corpus, "nested-mixed")),
        "mixed nesting recognised");
    assertTrue(!PureThPhaseHook.hasNestedTyped(sourceOf(corpus, "helper-free")),
        "marker-free source is not nested");
    assertTrue(!PureThPhaseHook.hasNestedTyped(sourceOf(corpus, "instance-splice")),
        "single splice is not nested");
    System.out.println("slice4 vocabulary and nesting agree on both sides");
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
    Path impure = scratch.resolve("BadQRunIO.hs");
    Files.write(impure,
        "module BadQRunIO where\\nx = $(qRunIO getLine)\\n".getBytes(StandardCharsets.UTF_8));
    Path output = scratch.resolve("badqrunio-out.jar");
    SourceDriver.Request request = new SourceDriver.Request(
        "BadQRunIO.hs",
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
    assertEquals(SourceDriver.Status.REFUSED, refused.status(), "qRunIO refusal");
    assertEquals(3, refused.exitCode(), "refusal exit");
    assertTrue(refused.output() == null, "no output");
    assertTrue(refused.message().contains("[beforeFrontend]"), "stage named");
    assertTrue(refused.message().contains("CatRunIO"), "category named");
    assertTrue(refused.message().contains("qRunIO"), "symbol named");
    assertTrue(refused.message().contains("no iserv"), "hermetic named");
    assertTrue(Files.notExists(output), "no artifact");
    Path pure = scratch.resolve("InstanceSplice.hs");
    Files.write(pure,
        "module InstanceSplice where\\n$(genEmptyInstance ''Color4)\\n"
            .getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request pureRequest = new SourceDriver.Request(
        "InstanceSplice.hs",
        scratch.toAbsolutePath(),
        scratch.resolve("instance-out.jar").toAbsolutePath(),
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
        "pure builder splice passes the file gate");
    Path empty = scratch.resolve("EmptySplice4.hs");
    Files.write(empty,
        "module EmptySplice4 where\\nx = $( )\\n".getBytes(StandardCharsets.UTF_8));
    SourceDriver.Request emptyRequest = new SourceDriver.Request(
        "EmptySplice4.hs",
        scratch.toAbsolutePath(),
        scratch.resolve("empty4-out.jar").toAbsolutePath(),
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
    assertTrue(Files.notExists(scratch.resolve("empty4-out.jar")), "no artifact");
    System.out.println("E2E qRunIO REFUSED exit 3, pure builder splice passes, empty splice REFUSED");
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


class JavaSlice4Gate(unittest.TestCase):
    def test_hook_source_is_hermetic_and_additive(self) -> None:
        """The Slice 4 gate never spawns processes or sockets and stays opt-in."""
        for path in (JAVA_SEAM, JAVA_PIPE, JAVA_HOOK):
            self.assertTrue(path.is_file(), "missing hook file: " + str(path))
        hook = JAVA_HOOK.read_text(encoding="utf-8")
        for token in ("evaluateSource", "hasSpliceMarkers", "findImpurity",
                      "findIllScoped", "hasEmptySplice", "hasUnclosedQuasi",
                      "hasNestedTyped", "pureDeclBuilders", "pureEnvQueries",
                      "countToken", "beforeFrontend", "HookRefusal",
                      "PureThPhaseHook", "qRunIO", "no iserv"):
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
        # Slice 4 cross-reference: the Java mirror points at the Note
        # that defines the declaration/environment shapes in the
        # Haskell hook.
        self.assertIn("See Note [PureTH Slice 4 declaration and environment shapes]", hook,
                      "Java mirror must reference the Slice 4 Note")
        self.assertIn("Note [PureTH Slice 4 declaration and environment shapes]",
                      HS_HOOK.read_text(encoding="utf-8"),
                      "Haskell hook must define the Slice 4 Note")

    def test_check_runs_green(self) -> None:
        """Live run of the Slice 4 discriminator; skips loudly without JDK 25."""
        jdk = _java_home()
        if jdk is None:
            self.skipTest("no JDK 25 on PATH: Java hook run deferred to a JDK gate")
        javac = str(jdk / "bin" / "javac")
        java = str(jdk / "bin" / "java")
        classpath = ":".join([str(ROOT / ".build" / d) for d in
                              ("jvm/rts", "jvm/compiler", "jvm/validator")])
        with tempfile.TemporaryDirectory(prefix="pureth-slice4-classes-") as tmp:
            main_out = Path(tmp) / "main"
            test_out = Path(tmp) / "test"
            main_out.mkdir()
            test_out.mkdir()
            harness = Path(tmp) / "Slice4ThCheck.java"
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
                 "ghcjvm.compiler.driver.Slice4ThCheck", str(scratch)],
                capture_output=True, text=True, timeout=1200)
        self.assertEqual(run.returncode, 0,
                         "Java check failed:\n" + run.stderr[-4000:])
        self.assertEqual(_verdicts_of(run.stdout), EXPECTED_VERDICTS,
                         "Java VERDICT sequence mismatch:\n" + run.stdout[-4000:])
        lines = run.stdout.splitlines()
        for marker in (
            "corpus: " + str(len(PASS_ITEMS) + len(REFUSE_ITEMS)) + " upstream shapes agree",
            "slice4 vocabulary and nesting agree on both sides",
            "E2E qRunIO REFUSED exit 3, pure builder splice passes, empty splice REFUSED",
            "Slice4ThCheck: all legs green",
        ):
            self.assertIn(marker, lines, "missing leg marker: " + marker)


class NativeOracleTh4(unittest.TestCase):
    """Positive (+): Slice 4 TH executes under the pinned 9.14 oracle.

    Declaration builders, cross-module environment queries, and
    nested/cross-module typed splices compile and run natively with
    byte-exact stdout. No mocks, no stubs: the real pinned GHC
    expands the real ``HsSyn`` splices.
    """

    def test_real_th_fixtures_compile_and_run_natively(self) -> None:
        ghc = _pinned_ghc()
        if ghc is None:
            self.skipTest("no pinned compiler available; native oracle deferred")
        with tempfile.TemporaryDirectory(prefix="pureth-slice4-oracle-") as tmp:
            work = Path(tmp)
            (work / "ThGen4.hs").write_text(TH_GEN4_HS, encoding="utf-8")
            (work / "ThData4.hs").write_text(TH_DATA4_HS, encoding="utf-8")
            (work / "ThUse4.hs").write_text(TH_USE4_HS, encoding="utf-8")
            (work / "Main.hs").write_text(TH_MAIN4_HS, encoding="utf-8")
            binary = work / "th-oracle4"
            build = subprocess.run(
                [str(ghc), "--make", "-O1", "Main.hs", "-o", str(binary)],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(build.returncode, 0,
                             "native TH build failed:\n" + build.stderr[-4000:])
            run = subprocess.run(
                [str(binary)], capture_output=True, text=True, timeout=120)
        self.assertEqual(run.returncode, 0,
                         "native TH run failed:\n" + run.stderr[-4000:])
        self.assertEqual(run.stdout.splitlines(), TH_ORACLE4_EXPECTED,
                         "native TH output mismatch")


class FrontendExportTh4(unittest.TestCase):
    """Positive (+): the real frontend exports Slice 4 TH fixtures to JSTG.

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
        with tempfile.TemporaryDirectory(prefix="pureth-slice4-export-") as tmp:
            work = Path(tmp)
            (work / "ThGen4.hs").write_text(TH_GEN4_HS, encoding="utf-8")
            (work / "ThData4.hs").write_text(TH_DATA4_HS, encoding="utf-8")
            (work / "ThUse4.hs").write_text(TH_USE4_HS, encoding="utf-8")
            (work / "ThMain4.hs").write_text(
                TH_MAIN4_HS.replace("module Main where", "module ThMain4 where"),
                encoding="utf-8")
            out = work / "jstg"
            out.mkdir()
            export = subprocess.run(
                [str(frontend), "--ghc-libdir", libdir.stdout.strip(),
                 "--jstg-out", str(out), "ThMain4.hs"],
                cwd=str(work), capture_output=True, text=True, timeout=600)
            self.assertEqual(export.returncode, 0,
                             "frontend export failed:\n" + export.stderr[-4000:])
            for module in ("ThGen4", "ThData4", "ThUse4", "ThMain4"):
                self.assertTrue((out / (module + ".jstg.json")).is_file(),
                                "missing JSTG document for " + module)


class HookLint4(unittest.TestCase):
    def test_hook_files_are_lint_clean(self) -> None:
        import importlib.util as _ilu

        spec = _ilu.spec_from_file_location(
            "lint_ghc_quality_slice4", str(ROOT / "scripts/lint_ghc_quality.py"))
        assert spec is not None and spec.loader is not None
        mod = _ilu.module_from_spec(spec)
        spec.loader.exec_module(mod)
        findings, _ = mod.lint_roots(
            [HS_SEAM, JAVA_SEAM, JAVA_PIPE, HS_HOOK, JAVA_HOOK, JAVA_CHECK])
        self.assertEqual(findings, [], "lint findings on the hook files: %r" % (findings,))


if __name__ == "__main__":
    unittest.main()


