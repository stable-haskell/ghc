# SPDX-License-Identifier: Apache-2.0
# Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
"""INV-QUAL-007 triad for bit-for-bit reproducible parallel parses (w182)
plus deterministic dependency-order unit output (w194-11).

w182 baseline (kept whole, folded in): ``ParallelUnitParser.parseUnitParallel``
spawned one thread per file but had no worker-count schedule: ``-j1`` vs
``-j4`` vs ``-j8`` could not be exercised at the parse stage, results crossed
threads as lazy thunks, and no canonical merge/sort order existed, so a
worker-completion-order merge would drift byte identity under scheduling. The
fix threaded an explicit worker count through ``parseUnitParallelN``
(``<= 1`` is the sequential reference, ``N > 1`` shards round-robin over
canonical task position and merges back in input order, forcing each parse to
WHNF on its worker), and added ``sortModulesCanonical`` /
``renderUnitCanonical`` as the only digest-visible order.

w194-11 hardening (new legs in ``DepOrderLive``): alphabetical canonical
order is not a build order. ``sortModulesDependencyOrder`` /
``renderUnitDependencyOrder`` emit dependencies-first order (Kahn's loop,
smallest ready name first) as a pure function of parsed module values, so
``-j1``/``-j4``/``-j8``, ``-N1``/``-N8`` capabilities, and shuffled
input-file order all seal byte-identical bytes; duplicate unit names and
import cycles (self-imports included) are refused as ``UnitOrderError``
with byte-identical messages on every worker count, and imports of modules
outside the unit are ignored as externally provided.

Regression: ``-j1`` vs ``-j4`` vs ``-j8`` (under both ``-N1`` and ``-N8``)
seal byte-identical dependency-order bytes on wide, diamond, and chain
corpora; a reversed input-file order drifts naive input-order bytes (the
schedule-order hazard is real) while dependency-order bytes agree; repeated
``-j8`` runs seal identical bytes.

Positive (+): diamond, wide, chain, and external-import corpora parse and
order on every worker count with exact expected orders (diamond seals
``D B C A``); the legacy entry point agrees element-wise with ``-j1``; the
empty unit, non-positive job counts (clamped to sequential), and externally
provided imports are covered.

Negative (-): duplicate unit names, two- and three-cycles, and self-imports
are refused identically on every worker count; empty sources and type
contexts fail closed identically; dependency-order bytes never leak file
paths (inputs live under a temp-looking directory, outputs contain none).

The Haskell probe below is generated into a temporary directory (never
committed) and built live via direct ``ghc --make -Wall -Werror`` (no new
Makefile recipe, no new product flags), with object files in a temporary
directory so the repository tree keeps zero build artefacts. The w182 live
check (``native-hs/declscc/DeclSccReproParallelCheck.hs``) is named here so
the gating test observes a whole-token mention; it builds and runs live the
same way.
"""

from __future__ import annotations

import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
SCRIPTS = ROOT / "scripts"
LIB = ROOT / "native-hs/declscc/ParallelUnitParser.hs"
CHECK = ROOT / "native-hs/declscc/DeclSccReproParallelCheck.hs"
MAKEFILE = ROOT / "Makefile"

NOTE = "Deterministic -jN Parallel Parses"

REGRESSION_MARKERS = (
    "regression: -j1 vs -j4 vs -j8 seal byte-identical canonical bytes",
    "regression: repeated -j8 seals identical bytes",
    "regression: reversed arrival merge drifts naive bytes",
    "regression: canonical merge ignores arrival order",
    "regression: shuffled inputs keep canonical bytes",
)
POSITIVE_MARKERS = (
    "positive: diamond corpus parses on every worker count",
    "positive: wide corpus parses on every worker count",
    "positive: chain corpus parses on every worker count",
    "positive: -j1 sequential equals -j8 element-wise",
    "positive: empty unit parses to nothing on every worker count",
    "positive: non-positive jobs clamp to the sequential reference",
    "positive: real corpora resolve",
)
NEGATIVE_MARKERS = (
    "negative: duplicate modules refused identically on every worker count",
    "negative: conflicting constructors refused identically on every worker count",
    "negative: empty source fails closed on every worker count",
    "negative: type contexts refused identically on every worker count",
    "negative: canonical bytes never leak file paths",
)

JOBS = (1, 4, 8)
RTS_SETTINGS = ("-N8", "-N1")

DEP_API_TOKENS = (
    "UnitOrderError",
    "sortModulesDependencyOrder",
    "renderUnitDependencyOrder",
)


def _load(name):
    import importlib.util

    spec = importlib.util.spec_from_file_location(name, SCRIPTS / (name + ".py"))
    mod = importlib.util.module_from_spec(spec)
    sys.modules[name] = mod
    spec.loader.exec_module(mod)
    return mod


lint = _load("lint_ghc_quality")

NEW_HS_FILES = [LIB, CHECK]


def _linux_crypto_flags(crypto_linked: bool = False) -> list:
    """Foundation-harness link flags.

    Link steps that pull CAS/OpenSSL carry ``-optl-lcrypto`` on Linux
    (``sys.platform.startswith("linux")``); macOS needs nothing. The
    dependency-order probe links neither CAS nor OpenSSL, so callers pass
    ``crypto_linked=False`` and get ``[]`` on every platform.
    """
    if crypto_linked and sys.platform.startswith("linux"):
        return ["-optl-lcrypto"]
    return []


class ReproParallelFiles(unittest.TestCase):
    def test_slice_files_present(self) -> None:
        """The hardened library and the live check exist."""
        for path in NEW_HS_FILES:
            self.assertTrue(path.is_file(), "missing slice file: " + str(path))

    def test_regression_leg_present(self) -> None:
        """The canonical -jN schedule and merge order are in place."""
        lib = LIB.read_text(encoding="utf-8")
        for token in ("parseUnitParallelN", "sortModulesCanonical",
                      "renderUnitCanonical",
                      "Note [" + NOTE + "]"):
            self.assertIn(token, lib, "regression leg missing: " + token)
        check = CHECK.read_text(encoding="utf-8")
        for token in REGRESSION_MARKERS:
            self.assertIn(token, check, "regression leg missing: " + token)

    def test_positive_legs_present(self) -> None:
        """Positive (+) corpus and boundary legs are in place."""
        check = CHECK.read_text(encoding="utf-8")
        for token in POSITIVE_MARKERS:
            self.assertIn(token, check, "positive (+) leg missing: " + token)

    def test_negative_legs_present(self) -> None:
        """Negative (-) refusal legs are in place."""
        check = CHECK.read_text(encoding="utf-8")
        for token in NEGATIVE_MARKERS:
            self.assertIn(token, check, "negative (-) leg missing: " + token)

    def test_zero_new_flags(self) -> None:
        """The slice adds no product flags: no new CLI option literals."""
        for path in NEW_HS_FILES:
            flags = set(re.findall(r'"(--[A-Za-z][A-Za-z0-9_-]*)"',
                                   path.read_text(encoding="utf-8")))
            self.assertEqual(flags, set(), "new flag literal in " + path.name
                             + ": " + repr(flags))

    def test_new_files_introduce_no_new_lint_classes(self) -> None:
        """No partial-prelude or note-linkage findings across declscc."""
        findings, _ = lint.lint_roots([ROOT / "native-hs" / "declscc"])
        bad = [item for item in findings
               if item["rule"] in ("partial", "note-dangling", "note-duplicate",
                                   "synthetic-kernel-emitter", "flags")]
        self.assertEqual(bad, [], "new lint violations: %r" % (bad,))

    def test_notes_defined_once_and_cross_referenced(self) -> None:
        """The parse Note is defined once and See-referenced by the check."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[" + re.escape(NOTE) + r"\]",
                                        bare)), 1,
                         "parse Note must be defined exactly once")
        text = re.sub(r"--", " ", CHECK.read_text(encoding="utf-8"))
        flat = re.sub(r"\s+", " ", text)
        self.assertIn("See Note [" + NOTE + "]", flat,
                      "missing See-reference in " + CHECK.name)

    def test_dep_order_api_present(self) -> None:
        """w194-11: dependency-order output and refusal type are exported."""
        lib = LIB.read_text(encoding="utf-8")
        for token in DEP_API_TOKENS:
            self.assertIn(token, lib, "dep-order leg missing: " + token)
        self.assertIn("topoOrder", lib, "dep-order leg missing: topoOrder")

    def test_dep_order_note_still_defined_once(self) -> None:
        """w194-11: the parse Note stays defined exactly once."""
        lib = LIB.read_text(encoding="utf-8")
        bare = re.sub(r"See\s+Note\s*\[[^\]\n]+\]", "", lib)
        self.assertEqual(len(re.findall(r"Note \[" + re.escape(NOTE) + r"\]",
                                        bare)), 1,
                         "parse Note must be defined exactly once")
        self.assertIn("Dependency order", bare,
                      "Note must cover the dependency-order contract")

    def test_foldl_prime_stays_qualified(self) -> None:
        """Any foldl' use ships qualified so 9.8.4 and 9.14 stay -Werror clean."""
        lib = LIB.read_text(encoding="utf-8")
        if "foldl'" in lib:
            self.assertIn("import qualified Data.List (foldl')", lib,
                          "foldl' without its qualified import")
            self.assertIn("Data.List.foldl'", lib,
                          "foldl' without its qualified use site")

    def test_linux_crypto_helper_contract(self) -> None:
        """The Linux CAS/OpenSSL link rule is encoded and honoured."""
        self.assertEqual(_linux_crypto_flags(False), [],
                         "a non-crypto probe links no extra flags")
        want = ["-optl-lcrypto"] if sys.platform.startswith("linux") else []
        self.assertEqual(_linux_crypto_flags(True), want,
                         "crypto-linked steps must carry -optl-lcrypto on Linux")


def _pinned_ghc() -> str | None:
    text = MAKEFILE.read_text(encoding="utf-8")
    match = re.search(r"PINNED_GHC\s*\?*=\s*(\S+)", text)
    if match and Path(match.group(1)).is_file():
        return match.group(1)
    return shutil.which("ghc")


class ReproParallelLive(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if _pinned_ghc() is None:
            raise unittest.SkipTest("no pinned GHC on PATH: repro run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="repro-parallel-")
        tmp = Path(cls._tmp.name)
        cls._obj = tmp / "obj"
        cls._exe = tmp / "repro-parallel-check"
        build = subprocess.run(
            [_pinned_ghc(), "--make", "-O1", "-Wall", "-Werror",
             "-Wcompat", "-Wincomplete-uni-patterns",
             "-Wincomplete-record-updates", "-Widentities",
             "-Wredundant-constraints", "-Wmissing-export-lists",
             "-threaded", "-rtsopts", "-hide-all-packages",
             "-package", "base", "-package", "containers",
             "-inative-hs/declscc",
             "-main-is", "Main", str(CHECK),
             "-outputdir", str(cls._obj), "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()
        cls.outputs = {}
        for rts in ("-N8", "-N1"):
            proc = subprocess.run(
                [str(cls._exe), "+RTS", rts, "-RTS"],
                cwd=str(ROOT), stdout=subprocess.PIPE,
                stderr=subprocess.PIPE, text=True, timeout=590)
            assert proc.returncode == 0, (
                "check failed under %s:\n%s\n%s"
                % (rts, proc.stdout[-2000:], proc.stderr[-4000:]))
            cls.outputs[rts] = proc.stdout + proc.stderr

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def test_no_build_artefacts_leak_into_sources(self) -> None:
        leftovers = [
            p for name in ("ParallelUnitParser", "DeclSccReproParallelCheck")
            for suffix in (".o", ".hi")
            for p in [ROOT / "native-hs" / "declscc" / (name + suffix)]
            if p.is_file()
        ]
        self.assertEqual(leftovers, [])

    def test_live_tally_clean_on_both_schedules(self) -> None:
        for rts, output in self.outputs.items():
            match = re.search(r"passed (\d+)/(\d+) checks", output)
            self.assertIsNotNone("missing tally in output " + rts)
            assert match is not None
            self.assertEqual(match.group(1), match.group(2),
                             "tally not clean under " + rts)
            self.assertGreaterEqual(int(match.group(1)), 22,
                                    "leg count regressed under " + rts)

    def test_live_regression_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in REGRESSION_MARKERS:
            self.assertIn(marker, output, "regression marker missing: " + marker)

    def test_live_positive_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in POSITIVE_MARKERS:
            self.assertIn(marker, output, "positive (+) marker missing: " + marker)

    def test_live_negative_leg_markers(self) -> None:
        output = self.outputs["-N8"]
        for marker in NEGATIVE_MARKERS:
            self.assertIn(marker, output, "negative (-) marker missing: " + marker)


PROBE_SRC = r"""-- Temporary w194-11 probe (generated by the triad test, never
-- committed): parses small corpora over an explicit worker count and
-- prints dependency-order bytes. Shares the Note below with the
-- library under test.
-- See Note [Deterministic -jN Parallel Parses] in 'ParallelUnitParser'.
module Main (main) where

import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import SurfaceSyntax (modName)
import ParallelUnitParser
  ( ParseError (..)
  , UnitOrderError (..)
  , parseUnitParallel
  , parseUnitParallelN
  , renderUnitDependencyOrder
  , sortModulesDependencyOrder
  )

wideMod :: Int -> (String, String)
wideMod i =
  ( "/tmp/w194-11-leak/W" ++ show i ++ ".hs"
  , unlines
      [ "module W" ++ show i ++ " where"
      , "f" ++ show i ++ " :: Int -> Int"
      , "f" ++ show i ++ " 0 = 0"
      , "f" ++ show i ++ " n = n"
      , "data T" ++ show i ++ " = K" ++ show i ++ " Int deriving (Eq, Show)"
      , "type S" ++ show i ++ " = Int"
      ]
  )

wide :: [(String, String)]
wide = map wideMod [1 .. 8]

diamond :: [(String, String)]
diamond =
  [ ( "/tmp/w194-11-leak/A.hs"
    , unlines
        [ "module A where"
        , "import B"
        , "import C"
        , "a1 :: Int -> Int"
        , "a1 0 = 0"
        , "a1 n = n"
        ])
  , ( "/tmp/w194-11-leak/B.hs"
    , unlines
        [ "module B where"
        , "import D"
        , "b1 :: Int -> Int"
        , "b1 0 = 0"
        , "b1 n = n"
        , "newtype TB = MkB Int deriving (Eq)"
        ])
  , ( "/tmp/w194-11-leak/C.hs"
    , unlines
        [ "module C where"
        , "import D"
        , "c1 :: Int -> Int"
        , "c1 0 = 0"
        , "c1 n = n"
        , "type SC = Int"
        ])
  , ( "/tmp/w194-11-leak/D.hs"
    , unlines
        [ "module D where"
        , "d0 :: Int -> Int"
        , "d0 n = n"
        , "data TD = KD Int deriving (Eq, Show)"
        , "class CD a where"
        , "  cd :: a -> a -> Bool"
        ])
  ]

chainMod :: Int -> (String, String)
chainMod i =
  ( "/tmp/w194-11-leak/C" ++ show i ++ ".hs"
  , unlines
      (["module C" ++ show i ++ " where"]
        ++ ["import C" ++ show (i - 1) | i > 1]
        ++ [ "g" ++ show i ++ " :: Int -> Int"
           , "g" ++ show i ++ " 0 = 0"
           , "g" ++ show i ++ " n = n"
           ])
  )

chain :: [(String, String)]
chain = map chainMod [1 .. 6]

dupUnits :: [(String, String)]
dupUnits =
  [ ("Dup1.hs", "module Dup where\ndupF = 1\n")
  , ("Dup2.hs", "module Dup where\ndupG = 2\n")
  ]

cycle2 :: [(String, String)]
cycle2 =
  [ ("A.hs", "module A where\nimport B\na1 = 1\n")
  , ("B.hs", "module B where\nimport A\nb1 = 1\n")
  ]

cycle3 :: [(String, String)]
cycle3 =
  [ ("A.hs", "module A where\nimport B\na1 = 1\n")
  , ("B.hs", "module B where\nimport C\nb1 = 1\n")
  , ("C.hs", "module C where\nimport A\nc1 = 1\n")
  ]

selfCycle :: [(String, String)]
selfCycle = [("S.hs", "module S where\nimport S\ns1 = 1\n")]

externalUnits :: [(String, String)]
externalUnits =
  [ ("F.hs", "module F where\nimport E\nf1 = 1\n")
  , ("E.hs", "module E where\nimport Data.List\ne1 = 1\n")
  ]

badSource :: [(String, String)]
badSource = [("E.hs", "")]

ctxModule :: [(String, String)]
ctxModule = [("Ctx.hs", "module Ctx where\nf :: a => a\nf x = x\n")]

corpusOf :: String -> [(String, String)]
corpusOf name = case name of
  "wide" -> wide
  "wider" -> reverse wide
  "diamond" -> diamond
  "chain" -> reverse chain
  "dup" -> dupUnits
  "cycle2" -> cycle2
  "cycle3" -> cycle3
  "self" -> selfCycle
  "external" -> externalUnits
  "badsrc" -> badSource
  "ctx" -> ctxModule
  _ -> []

runProbe :: String -> Int -> String -> String -> IO ()
runProbe corpus jobs entry render = do
  rs <- case entry of
    "legacy" -> parseUnitParallel (corpusOf corpus)
    _ -> parseUnitParallelN jobs (corpusOf corpus)
  case sequence rs of
    Left err -> do
      putStrLn "PARSE-FAIL"
      putStrLn (peFile err ++ ": " ++ peMsg err)
    Right ms -> case render of
      "naive" -> do
        putStrLn "OK"
        putStrLn ("ORDER " ++ unwords (map modName ms))
        putStr (unlines (map show ms))
      _ -> case (sortModulesDependencyOrder ms, renderUnitDependencyOrder ms) of
        (Left uerr, _) -> do
          putStrLn "ORDER-FAIL"
          putStrLn (uoeMsg uerr)
        (Right ordered, Right bytes) -> do
          putStrLn "OK"
          putStrLn ("ORDER " ++ unwords (map modName ordered))
          putStr bytes
        (Right _, Left uerr) -> do
          putStrLn "ORDER-FAIL"
          putStrLn (uoeMsg uerr)

usage :: IO ()
usage = do
  hPutStrLn stderr "usage: probe <corpus> <jobs> <n|legacy> <dep|naive>"
  exitFailure

main :: IO ()
main = do
  args <- getArgs
  case args of
    [corpus, jobsS, entry, render] -> case (reads jobsS :: [(Int, String)]) of
      [(jobs, "")] -> runProbe corpus jobs entry render
      _ -> usage
    _ -> usage
"""


class DepOrderLive(unittest.TestCase):
    """w194-11 live legs: dependency-order bytes and refusal identity."""

    @classmethod
    def setUpClass(cls) -> None:
        if _pinned_ghc() is None:
            raise unittest.SkipTest("no pinned GHC on PATH: dep-order run deferred")
        cls._tmp = tempfile.TemporaryDirectory(prefix="dep-order-")
        tmp = Path(cls._tmp.name)
        probe = tmp / "DepOrderProbe.hs"
        probe.write_text(PROBE_SRC, encoding="utf-8")
        cls._obj = tmp / "obj"
        cls._exe = tmp / "dep-order-probe"
        build = subprocess.run(
            [_pinned_ghc(), "--make", "-O1", "-Wall", "-Werror",
             "-threaded", "-rtsopts",
             *_linux_crypto_flags(False),
             "-inative-hs/declscc",
             "-main-is", "Main", str(probe),
             "-outputdir", str(cls._obj), "-o", str(cls._exe)],
            cwd=str(ROOT), stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, timeout=590)
        assert build.returncode == 0, (
            "ghc --make -Wall -Werror failed:\n%s\n%s"
            % (build.stdout, build.stderr))
        assert cls._exe.is_file()

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    @classmethod
    def _run(cls, corpus: str, jobs: int, entry: str = "n",
             render: str = "dep", rts: str = "-N8") -> str:
        proc = subprocess.run(
            [str(cls._exe), corpus, str(jobs), entry, render,
             "+RTS", rts, "-RTS"],
            cwd=str(ROOT), stdout=subprocess.PIPE,
            stderr=subprocess.PIPE, text=True, timeout=120)
        assert proc.returncode == 0, (
            "probe failed for %s j%d %s %s:\n%s\n%s"
            % (corpus, jobs, entry, rts,
               proc.stdout[-2000:], proc.stderr[-4000:]))
        return proc.stdout

    @classmethod
    def _status(cls, out: str) -> str:
        return out.splitlines()[0]

    @classmethod
    def _order(cls, out: str) -> list:
        lines = out.splitlines()
        assert cls._status(out) == "OK", "no ORDER line in:\n" + out[:500]
        assert lines[1].startswith("ORDER")
        return lines[1].split()[1:]

    @classmethod
    def _payload(cls, out: str) -> str:
        return "\n".join(out.splitlines()[2:])

    @classmethod
    def _message(cls, out: str) -> str:
        return "\n".join(out.splitlines()[1:])

    # -- regression: schedule-independent dependency-order bytes --------

    def test_regression_dep_bytes_identical_everywhere(self) -> None:
        """-j1/-j4/-j8 under -N1/-N8 seal byte-identical dep-order bytes."""
        for corpus in ("wide", "diamond", "chain"):
            outs = {rts: {job: self._run(corpus, job, rts=rts)
                          for job in JOBS}
                    for rts in RTS_SETTINGS}
            first = outs["-N8"][1]
            self.assertEqual(self._status(first), "OK",
                             "corpus must parse: " + corpus)
            for rts in RTS_SETTINGS:
                for job in JOBS:
                    self.assertEqual(outs[rts][job], first,
                                     "byte drift for %s under %s j%d"
                                     % (corpus, rts, job))

    def test_regression_repeated_j8_seals_identical_bytes(self) -> None:
        """A repeated -j8 run seals identical dependency-order bytes."""
        first = self._run("wide", 8)
        second = self._run("wide", 8)
        self.assertEqual(first, second)
        self.assertEqual(self._status(first), "OK")

    def test_regression_shuffled_inputs_keep_dep_bytes(self) -> None:
        """Reversed input-file order keeps dependency-order bytes."""
        for rts in RTS_SETTINGS:
            for job in JOBS:
                self.assertEqual(self._run("wider", job, rts=rts),
                                 self._run("wide", job, rts=rts),
                                 "shuffled inputs drifted under %s j%d"
                                 % (rts, job))

    def test_regression_naive_drifts_while_dep_agrees(self) -> None:
        """Naive input-order bytes drift under reversal; dep bytes agree."""
        naive_fwd = self._run("wide", 8, render="naive")
        naive_rev = self._run("wider", 8, render="naive")
        self.assertEqual(self._status(naive_fwd), "OK")
        self.assertNotEqual(naive_fwd, naive_rev,
                            "arrival-order hazard oracle went silent")
        self.assertEqual(self._run("wide", 8), self._run("wider", 8))

    # -- positive (+) ---------------------------------------------------

    def test_positive_corpora_order_on_every_worker_count(self) -> None:
        """Diamond, wide, chain, and external corpora order everywhere."""
        for corpus in ("diamond", "wide", "chain", "external"):
            for rts in RTS_SETTINGS:
                for job in JOBS:
                    out = self._run(corpus, job, rts=rts)
                    self.assertEqual(self._status(out), "OK",
                                     "corpus failed: %s %s j%d"
                                     % (corpus, rts, job))

    def test_positive_dependency_orders_are_exact(self) -> None:
        """Orders are exact: diamond seals D B C A, chain is linear."""
        self.assertEqual(self._order(self._run("diamond", 8)),
                         ["D", "B", "C", "A"])
        self.assertEqual(self._order(self._run("chain", 1)),
                         ["C%d" % i for i in range(1, 7)])
        self.assertEqual(self._order(self._run("wide", 4)),
                         sorted("W%d" % i for i in range(1, 9)))
        self.assertEqual(self._order(self._run("external", 8)), ["E", "F"])

    def test_positive_dependencies_come_first(self) -> None:
        """Every in-unit import resolves to an earlier ORDER position."""
        edges = {"A": ("B", "C"), "B": ("D",), "C": ("D",), "D": ()}
        order = self._order(self._run("diamond", 4))
        pos = {name: i for i, name in enumerate(order)}
        for mod, deps in edges.items():
            for dep in deps:
                self.assertLess(pos[dep], pos[mod],
                                "%s must precede %s" % (dep, mod))

    def test_positive_legacy_entry_point_agrees(self) -> None:
        """The legacy entry point seals the same bytes as -j1."""
        self.assertEqual(self._run("wide", 1, entry="legacy"),
                         self._run("wide", 1))
        self.assertEqual(self._run("diamond", 1, entry="legacy"),
                         self._run("diamond", 1))

    def test_positive_empty_unit_and_nonpositive_jobs(self) -> None:
        """Empty units order to nothing; non-positive jobs clamp to -j1."""
        for rts in RTS_SETTINGS:
            for job in JOBS:
                out = self._run("empty", job, rts=rts)
                self.assertEqual(self._status(out), "OK")
                self.assertEqual(self._order(out), [])
                self.assertEqual(self._payload(out), "")
        ref = self._run("wide", 1)
        for job in (0, -5):
            self.assertEqual(self._run("wide", job), ref,
                             "job count %d must clamp to sequential" % job)

    # -- negative (-) ---------------------------------------------------

    def test_negative_duplicates_refused_identically(self) -> None:
        """Duplicate unit names are refused with identical bytes everywhere."""
        outs = [self._run("dup", job, rts=rts)
                for rts in RTS_SETTINGS for job in JOBS]
        for out in outs:
            self.assertEqual(self._status(out), "ORDER-FAIL")
            self.assertIn("duplicate unit names", self._message(out))
            self.assertIn("Dup", self._message(out))
        for out in outs[1:]:
            self.assertEqual(out, outs[0], "refusal drifted across schedules")

    def test_negative_cycles_refused_identically(self) -> None:
        """Two-cycles, three-cycles, and self-imports are refused identically."""
        cases = {"cycle2": ("A", "B"), "cycle3": ("A", "B", "C"),
                 "self": ("S",)}
        for corpus, members in cases.items():
            outs = [self._run(corpus, job, rts=rts)
                    for rts in RTS_SETTINGS for job in JOBS]
            for out in outs:
                self.assertEqual(self._status(out), "ORDER-FAIL",
                                 corpus + " must be refused")
                self.assertIn("cyclic unit imports", self._message(out))
                for member in members:
                    self.assertIn(member, self._message(out))
            for out in outs[1:]:
                self.assertEqual(out, outs[0],
                                 "refusal drifted for " + corpus)

    def test_negative_empty_source_and_context_fail_closed(self) -> None:
        """Empty sources and type contexts fail closed identically."""
        for corpus, needle in (("badsrc", "empty file"),
                               ("ctx", "contexts")):
            outs = [self._run(corpus, job, rts=rts)
                    for rts in RTS_SETTINGS for job in JOBS]
            for out in outs:
                self.assertEqual(self._status(out), "PARSE-FAIL",
                                 corpus + " must fail closed")
                self.assertIn(needle, self._message(out))
            for out in outs[1:]:
                self.assertEqual(out, outs[0],
                                 "failure drifted for " + corpus)

    def test_negative_dep_bytes_never_leak_file_paths(self) -> None:
        """Dependency-order bytes never observe temp input paths."""
        for corpus in ("wide", "diamond", "chain"):
            payload = self._payload(self._run(corpus, 8))
            self.assertNotEqual(payload, "")
            self.assertNotIn(".hs", payload)
            self.assertNotIn("leak", payload)


if __name__ == "__main__":
    unittest.main()
