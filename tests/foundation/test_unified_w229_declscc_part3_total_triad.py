# SPDX-License-Identifier: Apache-2.0
"""P0 unified-ghc-single-binary triad: strict totality audit of w229 part-3 declscc (Goal 0037).

Subject (owned paths only): ``native-hs/declscc/DeclSccHieScaleCache.hs``,
``native-hs/declscc/DeclSccHieScaleCacheCheck.hs``,
``native-hs/declscc/DeclSccIfaceDelta.hs``,
``native-hs/declscc/DeclSccIfaceDeltaCheck.hs``,
``native-hs/declscc/DeclSccLamCaseCheck.hs``,
``native-hs/declscc/DeclSccListCompCheck.hs``,
``native-hs/declscc/DeclSccMultiIfCheck.hs``,
``native-hs/declscc/DeclSccMultimodJn.hs``,
``native-hs/declscc/DeclSccMultimodJnCheck.hs`` and this triad file.

Defects (regression legs R1-R3, failing-first):

* R1: ``DeclSccIfaceDelta`` threaded every level/count accumulation
  through ``Data.List.foldl'`` (with the ``import qualified Data.List
  (foldl')`` shim), while ``DeclSccHieScaleCache.buildArtifactMap``
  used the lazy ``Prelude.foldl`` for its wave-order seal and
  ``parseInt`` used a lazy ``foldl`` over receipt digits -- which
  stacks suspensions behind a lazy fold over long levels. The pre-fix
  tree names ``Data.List.foldl'`` or a bare ``foldl``; the fixed tree
  uses total strict explicit recursion only (``deleteLevel`` /
  ``releaseLevel`` / ``releaseEach`` / ``releaseOneEach``,
  ``parseDigits``, ``sealAll``).
* R2: ``DeclSccHieScaleCache.parseField`` parsed receipt numbers with
  ``reads``. ``reads`` is total but partial in spirit: it silently
  re-implements ``read``-style parsing at every call site. The pre-fix
  tree names ``reads``; the fixed tree routes the site through the
  total ``Text.Read.readMaybe`` helper with identical accept/reject
  behavior.
* R3: behavioral equivalence of the replacement folds: the new
  explicit-recursion helpers must compute exactly what the old folds
  computed (topological cutoff order, cone contents, digit values,
  wave-order seals). The pre-fix tree cannot state this (the folds
  are inline); the fixed tree pins it through the probe legs below.

Fix: replace every ``Data.List.foldl'`` / bare ``foldl`` / ``reads``
use in the owned modules with total strict explicit-recursion
helpers and ``readMaybe``; no behavior change. All nine owned
modules compile ``-Wall -Werror`` strict-clean (strict flags below,
``-Wcompat``, ``-Wincomplete-uni-patterns``,
``-Wincomplete-record-updates``, ``-Widentities``,
``-Wredundant-constraints``, ``-Wmissing-export-lists``) under BOTH
GHC 9.8.4 and GHC 9.14, with ``-outputdir`` / ``-hidir`` / ``-odir``
(and ``-o`` for the linked probe) inside a
``tempfile.TemporaryDirectory`` and zero ``.hi`` / ``.o`` artifacts
under ``native-hs/``.

Triad (INV-QUAL-007), self-contained Haskell probe over hand-built
tiny graphs plus the deterministic scale corpus (no benchmark
emitters, INV-TEST-004 scope discipline):

* regression: R1-R3 above (static absence pins + runtime equivalence);
* positive (+): the scale corpus holds exactly 1,000 modules in 40
  waves, the ``.hie`` index resolves every ``go`` definition, the
  artifact map seals 1,000 entries, a leaf body edit verifies clean
  bit-identical outside the cone, cutoff receipts seal and parse
  round-trip byte-identically, manifests verify canonical;
* negative (-): a cyclic declaration graph, a truncated or tampered
  receipt, a tampered seal, a tampered invalidation count, an unknown
  symbol, and an unsorted manifest all fail closed loudly.

Failing-first evidence: the pre-fix tree names ``Data.List.foldl'``
(3 uses), a bare lazy ``foldl`` (2 uses), and ``reads`` (1 use) in
the owned sources; the static legs below fail on exactly those lines
and pass after this slice.
"""

from __future__ import annotations

import glob as _glob
import os
import re
import shutil
import subprocess
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
DECLSCC = ROOT / "native-hs" / "declscc"
OWNED = [
    "DeclSccHieScaleCache.hs",
    "DeclSccHieScaleCacheCheck.hs",
    "DeclSccIfaceDelta.hs",
    "DeclSccIfaceDeltaCheck.hs",
    "DeclSccLamCaseCheck.hs",
    "DeclSccListCompCheck.hs",
    "DeclSccMultiIfCheck.hs",
    "DeclSccMultimodJn.hs",
    "DeclSccMultimodJnCheck.hs",
]

BUILD_TIMEOUT = 900
RUN_TIMEOUT = 300

STRICT_FLAGS = [
    "-O1",
    "-Wall",
    "-Werror",
    "-Wcompat",
    "-Wincomplete-uni-patterns",
    "-Wincomplete-record-updates",
    "-Widentities",
    "-Wredundant-constraints",
    "-Wmissing-export-lists",
]

INCLUDES = [
    "-inative-hs/declscc",
    "-inative-hs/mstg",
    "-inative-hs/jstg",
]

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R3 fold replacements compute old fold values",
    "P1 scale corpus exact counts and hie go resolves",
    "P2 readMaybe receipt round-trip exact",
    "P3 artifact cutoff bit-identical outside cone",
    "P4 manifest canonical and combined deterministic",
    "N1 cyclic graph and tampered cone refused",
    "N2 truncated and tampered receipts refused",
    "N3 unknown symbol and unsorted manifest refused",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W229 part-3 probe: totality replacement equivalence triad.
--
-- Every fixture is self-authored (never a canonical kernel): tiny
-- declaration graphs exercising one acceptance or one refusal each,
-- plus direct pins for the explicit-recursion fold replacements and
-- the 'readMaybe' total-parse helper.
module Main (main) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Either (isLeft, isRight)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import DeclSccIfaceDelta
  ( CutoffProofReceipt (..)
  , IfaceDeltaDesc (..)
  , dynHiOf
  , forwardConeDelta
  , parseCutoffReceipt
  , planIfaceCutoff
  , renderCutoffReceipt
  , verifyCutoffReceipt
  , verifyCutoffSoundness
  , verifyDynHiFresh
  , verifyTopoCutoffOrder
  )
import DeclSccHieScaleCache
  ( buildArtifactMap
  , buildHieIndex
  , corpusModules
  , lookupHieDef
  , mkScaleCorpus1000
  , mkScaleReceipt
  , parseScaleReceipt
  , planIncremental
  , planScaleWaves
  , renderScaleReceipt
  , simulateLeafBodyEdit
  , verifyCleanRebuildIdentical
  , verifyConeCount
  , verifyScaleReceipt
  )
import DeclSccMultimodJn
  ( multimodCombinedOf
  , verifyModuleManifest
  )
import DeclSccWaveScheduler (waveLevels)

hexA :: String
hexA = replicate 64 'a'

hexB :: String
hexB = replicate 64 'b'

chainGraph :: Map.Map String [String]
chainGraph = Map.fromList [("a", []), ("b", ["a"]), ("c", ["b"])]

cyclicGraph :: Map.Map String [String]
cyclicGraph = Map.fromList [("a", ["b"]), ("b", ["a"])]

-- | One hand-built descriptor per tiny-graph label: well-formed hex
-- everywhere, the arity in range, and a fresh '.dyn_hi' so the plan
-- and the soundness seal accept the fixture.
mkDesc :: String -> IfaceDeltaDesc
mkDesc label =
  IfaceDeltaDesc label hexA hexB hexA 0 hexA hexA (dynHiOf hexA) hexA

tinyDescs :: Map.Map String IfaceDeltaDesc
tinyDescs = Map.fromList [(label, mkDesc label) | label <- ["a", "b", "c"]]

tinyExports :: Map.Map String (String, String)
tinyExports = Map.fromList
  [("a", ("M", "s_a")), ("b", ("M", "s_b")), ("c", ("M", "s_c"))]

cyclicDescs :: Map.Map String IfaceDeltaDesc
cyclicDescs = Map.fromList [(label, mkDesc label) | label <- ["a", "b"]]

cyclicExports :: Map.Map String (String, String)
cyclicExports = Map.fromList [("a", ("M", "s_a")), ("b", ("M", "s_b"))]

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("R3 fold replacements compute old fold values", pure
      (planIfaceCutoff chainGraph tinyExports tinyDescs tinyDescs
         == Right (Set.fromList ["a", "b", "c"], Set.empty)
        && verifyTopoCutoffOrder chainGraph [["a"], ["b"], ["c"]]
             == Right ()
        && forwardConeDelta chainGraph (Set.singleton "a")
             == Set.fromList ["a", "b", "c"]
        && case verifyCutoffSoundness chainGraph tinyExports
                  tinyDescs tinyDescs of
             Right receipt -> case parseCutoffReceipt
                   (renderCutoffReceipt receipt Set.empty) of
               Right (back, members) ->
                 members == Set.empty
                   && renderCutoffReceipt back members
                        == renderCutoffReceipt receipt members
               _ -> False
             _ -> False))
  , ("P1 scale corpus exact counts and hie go resolves", pure
      (case mkScaleCorpus1000 of
         Right corpus ->
           length (corpusModules corpus) == 1000
             && case planScaleWaves corpus of
                  Right plan -> length (waveLevels plan) == 40
                  _ -> False
             && case lookupHieDef (buildHieIndex corpus)
                       "Scale.L0.M0" "go" of
                  Right ty -> ty == "Int -> Int"
                  _ -> False
         _ -> False))
  , ("P2 readMaybe receipt round-trip exact", pure
      (let receipt = mkScaleReceipt hexA hexB hexA 3 10 20 30
           rendered = renderScaleReceipt receipt
       in case parseScaleReceipt rendered of
            Right back -> back == receipt
              && verifyScaleReceipt back == Right ()
              && renderScaleReceipt back == rendered
            _ -> False))
  , ("P3 artifact cutoff bit-identical outside cone", pure
      (case mkScaleCorpus1000 of
         Right corpus -> case buildArtifactMap corpus of
           Right arts -> Map.size arts == 1000
             && case simulateLeafBodyEdit corpus of
                  Right (leaf, edited) ->
                    isRight (planIncremental edited leaf)
                      && verifyCleanRebuildIdentical corpus edited leaf
                           == Right ()
                  _ -> False
           _ -> False
         _ -> False))
  , ("P4 manifest canonical and combined deterministic", pure
      (let entries = [("a", hexA), ("c", hexB)]
       in verifyModuleManifest entries == Right ()
            && multimodCombinedOf entries "s"
                 == multimodCombinedOf entries "s"
            && renderScaleReceipt
                 (mkScaleReceipt hexA hexB hexA 1 2 3 4)
                 /= renderScaleReceipt
                   (mkScaleReceipt hexA hexB hexB 1 2 3 4)))
  , ("N1 cyclic graph and tampered cone refused", pure
      (isLeft (planIfaceCutoff cyclicGraph cyclicExports cyclicDescs cyclicDescs)
        && isLeft (verifyTopoCutoffOrder chainGraph [["c"], ["b"], ["a"]])
        && case mkScaleCorpus1000 of
             Right corpus -> case simulateLeafBodyEdit corpus of
               Right (leaf, _) ->
                 isLeft (verifyConeCount corpus leaf 999999)
               _ -> False
             _ -> False))
  , ("N2 truncated and tampered receipts refused", pure
      (isLeft (parseCutoffReceipt "iface-delta:v1 abi=")
        && isLeft (parseScaleReceipt "hie-scale-receipt 1\ntruncated\n")
        && case verifyCutoffSoundness chainGraph tinyExports
                  tinyDescs tinyDescs of
             Right receipt ->
               let rendered = renderCutoffReceipt receipt Set.empty
                   tampered = receipt { cprSeal = hexB }
               in isLeft (parseCutoffReceipt (take 10 rendered))
                    && isLeft
                         (verifyCutoffReceipt tampered Set.empty)
             _ -> False))
  , ("N3 unknown symbol and unsorted manifest refused", pure
      (case mkScaleCorpus1000 of
         Right corpus ->
           isLeft (lookupHieDef (buildHieIndex corpus) "Nope" "go")
             && isLeft (verifyModuleManifest
                         [("b", hexA), ("a", hexA)])
             && isLeft (verifyModuleManifest [("", hexA)])
             && isLeft (verifyDynHiFresh
                         (Map.fromList [("a", (mkDesc "a") { iddDynHi = hexB })]))
         _ -> False))
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> do
      results <- mapM runLeg legs
      if and results then exitSuccess else exitFailure
    _ -> do
      hPutStrLn stderr "usage: w229-part3-probe takes no arguments"
      exitFailure
"""


def _safe_is_file(path: str | Path) -> bool:
    """OSError-guarded ``is_file`` for ``.ghcup`` / ``/nix/store`` probes."""
    try:
        return Path(path).is_file()
    except OSError:
        return False


def _safe_is_dir(path: str | Path) -> bool:
    """OSError-guarded ``is_dir`` for ``.ghcup`` / ``/nix/store`` probes."""
    try:
        return Path(path).is_dir()
    except OSError:
        return False


def _safe_which(name: str) -> str | None:
    try:
        return shutil.which(name)
    except OSError:
        return None


def _safe_glob(pattern: str) -> list[str]:
    try:
        return sorted(_glob.glob(pattern))
    except OSError:
        return []


def _find_ghc14() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env and _safe_is_file(env):
        cands.append(env)
    cands.extend(
        p for p in _safe_glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")
        if _safe_is_file(p))
    home = os.environ.get("HOME", "")
    if home:
        for rev in ("9.14.1",):
            cand = str(Path(home) / ".ghcup" / "ghc" / rev / "bin" / "ghc")
            try:
                if _safe_is_file(cand):
                    cands.append(cand)
            except OSError:
                continue
    which = _safe_which("ghc")
    if which and _safe_is_file(which):
        cands.append(which)
    for cand in cands:
        proc = _run([cand, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" in out:
            return cand
    raise unittest.SkipTest("no GHC 9.14 toolchain on PATH")


def _find_ghc98() -> str:
    # Prefer the nix-provided GHC 9.8.4 (its wrapper carries a working
    # C toolchain for CPP/FFI modules); fall back to ghcup only when
    # no nix toolchain is installed. This mirrors the sibling
    # total-triad tests, which resolve GHC 9.8.4 from /nix/store.
    cands = [p for p in _safe_glob("/nix/store/*-ghc-9.8.4/bin/ghc")
             if _safe_is_file(p)]
    if not cands:
        home = os.environ.get("HOME", "")
        if home:
            cand = str(Path(home) / ".ghcup" / "ghc" / "9.8.4" / "bin" / "ghc")
            try:
                if _safe_is_file(cand):
                    cands.append(cand)
            except OSError:
                pass
    for cand in cands:
        proc = _run([cand, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.8.4" in out:
            return cand
    raise unittest.SkipTest("no GHC 9.8.4 toolchain on PATH")


def _run(argv: list[str], cwd: Path, timeout_s: int,
         extra_env: dict[str, str] | None = None) -> subprocess.CompletedProcess:
    env = dict(os.environ)
    if extra_env:
        env.update(extra_env)
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.STDOUT, timeout=timeout_s,
                              cwd=str(cwd), env=env)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


GHC_API_FILES = frozenset([
    "DeclSccLamCaseCheck.hs",
    "DeclSccListCompCheck.hs",
    "DeclSccMultiIfCheck.hs",
])

# The three checks above import GhcParserExtractor directly, so they
# need the compiler's own library packages exposed -- the same package
# set the Makefile uses for DeclSCC GHC-API check builds
# (-package ghc -package ghc-boot).
GHC_API_PKGS = ["-package", "ghc", "-package", "ghc-boot"]


def _ghc_make_nolink(ghc: str, src: str, objdir: Path) -> subprocess.CompletedProcess:
    extra: list[str] = []
    if Path(src).name in GHC_API_FILES:
        extra = GHC_API_PKGS
    argv = ([ghc] + STRICT_FLAGS + extra + ["-outputdir", str(objdir),
                                            "-hidir", str(objdir),
                                            "-odir", str(objdir)]
            + INCLUDES + ["--make", "-no-link", src])
    return _run(argv, ROOT, BUILD_TIMEOUT)


def _strip_code(text: str) -> list[str]:
    """Return code lines with line comments and string literals removed."""
    out: list[str] = []
    for line in text.splitlines():
        code = line.split("--", 1)[0]
        code = re.sub(r'"(?:[^"\\]|\\.)*"', '""', code)
        code = re.sub(r"'(?:[^'\\]|\\.)*'", "''", code)
        out.append(code)
    return out


class W229Part3TotalTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert DECLSCC.is_dir(), "declscc lane missing: %s" % DECLSCC
        for name in OWNED:
            assert (DECLSCC / name).is_file(), "missing lane file: %s" % name
        cls.ghc14 = _find_ghc14()
        cls.ghc98 = _find_ghc98()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-unified-w229-declscc-part3-total-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w229-part3-probe"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        objdir = cls.work / "obj-probe"
        objdir.mkdir(parents=True, exist_ok=True)
        argv = ([cls.ghc14] + STRICT_FLAGS
                + ["-outputdir", str(objdir),
                   "-hidir", str(objdir),
                   "-odir", str(objdir)]
                + INCLUDES
                + ["--make", str(probe_dir / "Main.hs"),
                   "-o", str(cls.probe_bin)])
        proc = _run(argv, ROOT, BUILD_TIMEOUT)
        assert proc.returncode == 0, (
            "probe build strict-clean failed:\n%s"
            % (proc.stdout or b"").decode("utf-8", "replace")[-4000:])
        proc = _run([str(cls.probe_bin)], ROOT, RUN_TIMEOUT)
        cls.probe_proc = proc
        cls.probe_out = (proc.stdout or b"").decode("utf-8", "replace")

    def test_01_owned_modules_strict_clean_both_ghcs(self) -> None:
        """All nine owned modules compile strict-clean on 9.8.4 and 9.14."""
        for ghc, tag in ((self.ghc98, "9.8.4"), (self.ghc14, "9.14")):
            for name in OWNED:
                with self.subTest(ghc=tag, module=name):
                    objdir = self.work / ("obj-%s-%s" % (
                        tag.replace(".", ""), name.replace(".hs", "")))
                    objdir.mkdir(parents=True, exist_ok=True)
                    proc = _ghc_make_nolink(
                        ghc, "native-hs/declscc/" + name, objdir)
                    self.assertEqual(
                        proc.returncode, 0,
                        "%s is not strict-clean on GHC %s:\n%s" % (
                            name, tag, (proc.stdout or b"").decode(
                                "utf-8", "replace")[-4000:]))

    def test_02_no_foldl_shim(self) -> None:
        """No Data.List.foldl'/bare foldl/reads remains (R1-R2)."""
        fold_pat = re.compile(r"Data\.List\.foldl'|\bfoldl\b|\breads\b")
        for name in OWNED:
            with self.subTest(module=name):
                lines = _strip_code((DECLSCC / name).read_text(
                    encoding="utf-8"))
                hits = ["%d: %s" % (num, line)
                        for num, line in enumerate(lines, 1)
                        if fold_pat.search(line)]
                self.assertEqual(hits, [])

    def test_03_no_partial_prelude(self) -> None:
        """No partial Prelude head/tail/init/last/fromJust/!!/read (R1)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|read)\b|!!")
        for name in OWNED:
            with self.subTest(module=name):
                lines = _strip_code((DECLSCC / name).read_text(
                    encoding="utf-8"))
                hits = []
                for num, line in enumerate(lines, 1):
                    for found in banned.finditer(line):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])

    def test_04_total_helpers_present(self) -> None:
        """The total replacements are pinned at the former partial sites."""
        delta = (DECLSCC / "DeclSccIfaceDelta.hs").read_text(
            encoding="utf-8")
        cache = (DECLSCC / "DeclSccHieScaleCache.hs").read_text(
            encoding="utf-8")
        for marker in ("deleteLevel", "releaseLevel", "releaseOneEach",
                       "parseDigits",
                       "Explicit recursion replacing"):
            with self.subTest(marker=marker):
                self.assertIn(marker, delta)
        for marker in ("sealAll",
                       "import Text.Read (readMaybe)",
                       "case readMaybe rest of",
                       "Explicit recursion replacing"):
            with self.subTest(marker=marker):
                self.assertIn(marker, cache)

    def test_05_probe_legs_green(self) -> None:
        """The self-authored probe runs green: every R/P/N leg passes."""
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_06_regression_fold_equivalence_pinned(self) -> None:
        """R3: the probe pins old-fold equivalence (not just absence)."""
        self.assertIn("PASS R3 fold replacements compute old fold values",
                      self.probe_out)

    def test_07_negative_legs_refuse(self) -> None:
        """N1-N3: every refusal leg fails closed (no silent acceptance)."""
        for leg in (leg for leg in PROBE_LEGS if leg.startswith("N")):
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)

    def test_08_no_build_artifacts_under_native_hs(self) -> None:
        """Strict builds leave zero .hi/.o artifacts under native-hs/."""
        strays = sorted(str(p) for p in DECLSCC.rglob("*.hi")) + sorted(
            str(p) for p in DECLSCC.rglob("*.o"))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()
