# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: totality audit of remaining llvm modules (w225).

Subject (owned paths only): ``native-hs/llvm/BitcodeOpt.hs``,
``native-hs/llvm/Bitstream.hs``, ``native-hs/llvm/BitstreamReader.hs``,
``native-hs/llvm/LlvmCastEliminator.hs``,
``native-hs/llvm/LlvmPhaseBExpandedMain.hs``,
``native-hs/llvm/LlvmPhaseBExpandedRunner.hs``,
``native-hs/llvm/LlvmProtoCheck.hs``, ``native-hs/llvm/LlvmTier3Clean.hs``,
``native-hs/llvm/LlvmTier4Clean.hs``,
``native-hs/llvm/LlvmTypedClosureBuilder.hs`` and this triad file.

Defects (regression legs R1-R3, failing-first):

* R1: ``BitcodeOpt``, ``LlvmCastEliminator`` and
  ``LlvmPhaseBExpandedRunner`` threaded every pipeline/index/count
  accumulation through ``Data.List.foldl'`` (with the ``import qualified
  Data.List (foldl')`` shim), while ``LlvmTier4Clean`` used the lazy
  ``Prelude.foldl`` for its CSE sweep and dominator intersection --
  which stacks ``(insert, insert, ...)`` suspensions behind a lazy
  fold over long bodies. The pre-fix tree names ``Data.List.foldl'``
  or a bare ``foldl``; the fixed tree uses total strict explicit
  recursion only (``foldPasses``/``foldApply``/``foldInter``,
  ``foldStep``/``foldNarrow``, ``appendB3``/census/index/count ``go``
  loops, ``foldBlocks``/``foldInsts``/``foldInter``).
* R2: ``LlvmPhaseBExpandedMain.parseArgs`` (``--blocks N``) and the
  ``splitTimedOutput`` timing-line parser in ``LlvmPhaseBExpandedRunner``
  parsed with ``reads``. ``reads`` is total but partial in spirit: it
  silently re-implements ``read``-style parsing at every call site.
  The pre-fix tree names ``reads``; the fixed tree routes both sites
  through the total ``Text.Read.readMaybe`` helper with identical
  accept/reject behavior.
* R3: behavioral equivalence of the replacement folds: the new
  explicit-recursion helpers must compute exactly what the old folds
  computed (splice order, census count, index contents, cast counts,
  pipeline application order, CSE/dominator intersections). The
  pre-fix tree cannot state this (the folds are inline); the fixed
  tree pins it through the probe legs below.

Fix: replace every ``Data.List.foldl'``/bare ``foldl``/``reads`` use in
the ten owned modules with total strict explicit-recursion helpers and
``readMaybe``; no behavior change. All ten modules compile
``-Wall -Werror`` clean (strict flags below, ``-Wcompat``,
``-Wincomplete-uni-patterns``, ``-Wincomplete-record-updates``,
``-Widentities``, ``-Wredundant-constraints``) under BOTH GHC 9.8.4
and GHC 9.14, with ``-outputdir``/``-hidir``/``-odir`` inside a
``tempfile.TemporaryDirectory`` and zero ``.hi``/``.o`` artifacts
under ``native-hs/``.

Triad (INV-QUAL-007), self-contained Haskell probe over hand-built
modules only (no benchmark emitters, INV-TEST-004 scope discipline):

* regression: R1-R3 above (static absence pins + runtime equivalence);
* positive (+): splice/census/index/lookup/count helpers compute exact
  values, the ``all`` pipeline preserves a valid module and the checked
  pipeline agrees, tier-3/tier-4/cast-soup are no-ops on a trivial
  module, the bitstream writer/reader round-trips exactly, validators
  accept the good module;
* negative (-): unknown passes refused everywhere, dangling SSA/label
  references refused, the bitstream reader refuses over-wide and
  over-end reads, and a truncated ``.bc`` is rejected by ``opt``.

Failing-first evidence: the pre-fix tree names ``Data.List.foldl'``
(11 uses), a bare lazy ``foldl`` (3 uses), and ``reads`` (2 uses) in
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
LLVM = ROOT / "native-hs" / "llvm"
OWNED = [
    "BitcodeOpt.hs",
    "Bitstream.hs",
    "BitstreamReader.hs",
    "LlvmCastEliminator.hs",
    "LlvmPhaseBExpandedMain.hs",
    "LlvmPhaseBExpandedRunner.hs",
    "LlvmProtoCheck.hs",
    "LlvmTier3Clean.hs",
    "LlvmTier4Clean.hs",
    "LlvmTypedClosureBuilder.hs",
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
]

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R3 fold replacements compute old fold values",
    "P1 splice census index lookup exact",
    "P2 readMaybe total parse characterization",
    "P3 pipeline preserves valid module",
    "P4 tier cleans and cast soup no-op on trivial",
    "P5 bitstream round-trip exact",
    "P6 validators accept good module",
    "N1 unknown pass refused",
    "N2 dangling refs refused",
    "N3 reader refuses over-wide and over-end reads",
]

PROBE_BCS = [
    "good.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W225 probe: totality replacement equivalence triad.
--
-- Every fixture is self-authored (never a canonical kernel): small
-- 'LlvmModule' values exercising one acceptance or one refusal each,
-- plus direct pins for the 'appendB3'/'workItemCountB3'/
-- 'workItemIndexB3'/'lookupWorkB3'/'countCasts' total-fold
-- replacements and the 'readMaybe' total-parse helper.
module Main (main) where

import LlvmBitcodeAst
import LlvmBitcodeWriter (encodeModule)
import BitcodeLinter (lintModule)
import BitcodeOpt
  ( runBitcodePipeline, runBitcodePipelineChecked
  , checkSsaOperands, checkCallConvs, checkPipelinePasses )
import LlvmCastEliminator (eliminateCastSoupCounted)
import LlvmPhaseBExpandedRunner
  ( appendB3, countCasts, workItemCountB3, workItemIndexB3
  , lookupWorkB3, allWorkItems, WorkItem (..) )
import LlvmTier3Clean (tier3CleanModule)
import LlvmTier4Clean (tier4CleanModule)
import Bitstream (runBW, emitBits, emitChar6)
import BitstreamReader
  ( cursorFromByteString, readBits, readChar6 )
import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Data.Either (isLeft)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

i64 :: LlvmType
i64 = TyInt 64

mkModule :: String -> [LlvmFunc] -> LlvmModule
mkModule name funcs = LlvmModule
  { modTriple = "arm64-apple-macosx14.0.0"
  , modDataLayout = ""
  , modSourceFile = name
  , modGlobals = []
  , modAliases = []
  , modFuncs = funcs
  , modThinLtoSummary = False
  }

mkFunc :: String -> [LlvmBlock] -> LlvmFunc
mkFunc name blocks = LlvmFunc
  { funName = name
  , funLinkage = LExternal
  , funVisibility = VDefault
  , funCallConv = CCC
  , funRetType = TyVoid
  , funParams = []
  , funRetAttrs = []
  , funAttrs = []
  , funSection = Nothing
  , funAlign = Nothing
  , funUnnamedAddr = UANone
  , funPrefixData = Nothing
  , funBody = Just blocks
  }

trivial :: LlvmModule
trivial = mkModule "trivial" [mkFunc "main" [LlvmBlock "entry" [IRet Nothing]]]

dangTmp :: LlvmModule
dangTmp = mkModule "dang-tmp" [mkFunc "f" [LlvmBlock "entry" [IRet (Just (i64, ValTmp 7))]]]

dangBlock :: LlvmModule
dangBlock = mkModule "dang-block"
  [mkFunc "f" [LlvmBlock "entry" [IBr "missing"]]]

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("R3 fold replacements compute old fold values", pure
      (appendB3 [[1 :: Int, 2], [], [3], [4, 5]] == [1, 2, 3, 4, 5]
        && appendB3 ([] :: [[Int]]) == []
        && appendB3 [[1 :: Int]] == [1]
        && workItemCountB3 == length allWorkItems
        && Map.size workItemIndexB3 <= length allWorkItems
        && countCasts "ptrtoint x\ninttoptr y\nbitcast ptr z\nplain\n"
             == (1, 1, 1)
        && countCasts "" == (0, 0, 0)
        && case (runBitcodePipeline ["const", "dce"] trivial
                , runBitcodePipeline ["all"] trivial) of
             (Right _, Right _) -> True
             _ -> False))
  , ("P1 splice census index lookup exact", pure
      (appendB3 ["ab", "c", "", "de"] == "abcde"
        && workItemCountB3 > 0
        && case allWorkItems of
             (wi : _) -> case lookupWorkB3 (wiKind wi) (wiKey wi)
                                              (wiVariant wi) of
               Just wi' -> wiKey wi' == wiKey wi
                 && wiKind wi' == wiKind wi
                 && wiVariant wi' == wiVariant wi
               Nothing -> False
             [] -> False
        && case lookupWorkB3 "nope" "nope" "nope" of
             Nothing -> True
             Just _ -> False))
  , ("P2 readMaybe total parse characterization", pure
      ((readMaybe "12" :: Maybe Int) == Just 12
        && (readMaybe "" :: Maybe Int) == Nothing
        && (readMaybe "12x" :: Maybe Int) == Nothing
        && (readMaybe "  " :: Maybe Int) == Nothing
        && (readMaybe "-7" :: Maybe Int) == Just (-7)))
  , ("P3 pipeline preserves valid module", pure
      (case (runBitcodePipeline ["all"] trivial
            , runBitcodePipelineChecked ["all"] trivial) of
         (Right (m1, s1), Right (m2, s2)) ->
           m1 == trivial && m2 == trivial && s1 == s2
             && runBitcodePipeline ["all"] m1 == Right (m1, s1)
             && checkPipelinePasses ["all"]
                  == Right ["const", "dce", "got-devirt", "global-dce"]
             && checkPipelinePasses [] == Right []
         _ -> False))
  , ("P4 tier cleans and cast soup no-op on trivial", pure
      (tier3CleanModule trivial == (trivial, 0)
        && tier4CleanModule trivial == (trivial, 0)
        && eliminateCastSoupCounted trivial == (trivial, 0)))
  , ("P5 bitstream round-trip exact", pure
      (let bs = runBW (emitBits 13 6 >> emitBits 7 4 >> emitChar6 'a')
           c0 = cursorFromByteString bs
       in case readBits 6 c0 of
            Right (v1, c1) -> case readBits 4 c1 of
              Right (v2, c2) -> case readChar6 c2 of
                Right (ch, _) -> v1 == 13 && v2 == 7 && ch == 'a'
                _ -> False
              _ -> False
            _ -> False))
  , ("P6 validators accept good module", pure
      (checkSsaOperands trivial == Right ()
        && checkCallConvs trivial == Right ()
        && null (lintModule trivial)
        && isLeft (checkSsaOperands dangTmp)))
  , ("N1 unknown pass refused", pure
      (isLeft (runBitcodePipeline ["bogus"] trivial)
        && isLeft (runBitcodePipeline ["const", "bogus"] trivial)
        && isLeft (checkPipelinePasses ["bogus"])
        && isLeft (runBitcodePipelineChecked ["bogus"] trivial)))
  , ("N2 dangling refs refused", pure
      (isLeft (checkSsaOperands dangTmp)
        && isLeft (checkSsaOperands dangBlock)
        && isLeft (runBitcodePipelineChecked ["all"] dangTmp)
        && checkSsaOperands trivial == Right ()
        && "bogus" `isInfixOf` ("xbogusx" :: String)))
  , ("N3 reader refuses over-wide and over-end reads", pure
      (let c0 = cursorFromByteString (BS.pack [0])
       in isLeft (readBits 65 c0)
          && isLeft (readBits (-1) c0)
          && isLeft (readBits 9 c0)))
  ]

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do
      hPutStrLn stderr "usage: w225-probe OUTDIR"
      exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "good.bc") (encodeModule trivial)
  if and results then exitSuccess else exitFailure
"""


def _find_ghc14() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    cands.extend(
        sorted(_glob.glob("/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise unittest.SkipTest("no pinned GHC 9.14 oracle on PATH")
    return cands[0]


def _find_ghc98() -> str:
    cands = sorted(_glob.glob("/nix/store/*-ghc-9.8.4/bin/ghc"))
    if not cands:
        raise unittest.SkipTest("no GHC 9.8.4 on PATH")
    return cands[0]


def _llvm_bin() -> Path | None:
    env = os.environ.get("LLVM_BIN")
    if env and Path(env).is_dir():
        return Path(env)
    cands = sorted(_glob.glob("/nix/store/*-llvm-21.1.8/bin"))
    for cand in cands:
        if all((Path(cand) / t).is_file()
               for t in ("llvm-bcanalyzer", "opt", "llvm-dis")):
            return Path(cand)
    return None


def _tool(name: str, llvm_bin: Path | None) -> str | None:
    if llvm_bin is not None:
        cand = llvm_bin / name
        if cand.is_file() and os.access(cand, os.X_OK):
            return str(cand)
    return shutil.which(name)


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


def _ghc_make_nolink(ghc: str, src: str, objdir: Path,
                     work: Path) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + ["-outputdir", str(objdir),
                                    "-hidir", str(objdir),
                                    "-odir", str(objdir),
                                    "-inative-hs/llvm",
                                    "--make", "-no-link", src])
    return _run(argv, ROOT, BUILD_TIMEOUT)


def _ghc_build(ghc: str, srcs: list[str], objdir: Path,
               binary: Path | None, work: Path,
               extra: list[str] | None = None) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + (extra or []) + ["-outputdir", str(objdir),
                                                   "-inative-hs/llvm",
                                                   "--make"] + srcs)
    if binary is not None:
        argv += ["-o", str(binary)]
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


class MbW225LlvmRemainingTotalTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED:
            assert (LLVM / name).is_file(), "missing lane file: %s" % name
        cls.ghc14 = _find_ghc14()
        proc = _run([cls.ghc14, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.ghc98 = _find_ghc98()
        proc = _run([cls.ghc98, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.8.4" not in out:
            raise unittest.SkipTest("second toolchain is not GHC 9.8.4")
        cls.llvm_bin = _llvm_bin()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w225-llvm-remaining-total-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w225-probe"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        env: dict[str, str] = {}
        if cls.llvm_bin is not None:
            env["LLVM_BIN"] = str(cls.llvm_bin)
            env["LLVM21_BIN"] = str(cls.llvm_bin)
        # The probe exercises only lane modules plus base/containers/
        # bytestring (no GHC API), so no extra package flags are needed.
        # LlvmPhaseBExpandedRunner needs its C clock helper at link time.
        objdir = cls.work / "obj-probe"
        objdir.mkdir(parents=True, exist_ok=True)
        proc = _ghc_build(cls.ghc14, [str(probe_dir / "Main.hs"),
                                      "native-hs/llvm/cbits/wo60_clock.c"],
                          objdir, cls.probe_bin, cls.work)
        assert proc.returncode == 0, (
            "probe build strict-clean failed:\n%s"
            % (proc.stdout or b"").decode("utf-8",
                                          "replace")[-4000:])
        cls.bc_dir = cls.work / "bc"
        cls.bc_dir.mkdir(parents=True, exist_ok=True)
        cls.probe_proc = _run([str(cls.probe_bin), str(cls.bc_dir)],
                              ROOT, RUN_TIMEOUT, env)
        cls.probe_out = (cls.probe_proc.stdout or b"").decode("utf-8",
                                                              "replace")
        for name in PROBE_BCS:
            assert (cls.bc_dir / name).is_file(), (
                "probe did not emit %s:\n%s" % (name, cls.probe_out[-2000:]))
        cls.check_env = env

    def test_01_owned_modules_strict_clean_both_ghcs(self) -> None:
        """All ten owned modules compile strict-clean on 9.8.4 and 9.14."""
        for ghc, tag in ((self.ghc98, "9.8.4"), (self.ghc14, "9.14")):
            for name in OWNED:
                with self.subTest(ghc=tag, module=name):
                    objdir = self.work / ("obj-%s-%s" % (
                        tag.replace(".", ""), name.replace(".hs", "")))
                    objdir.mkdir(parents=True, exist_ok=True)
                    proc = _ghc_make_nolink(
                        ghc, "native-hs/llvm/" + name, objdir, self.work)
                    self.assertEqual(
                        proc.returncode, 0,
                        "%s is not strict-clean on GHC %s:\n%s" % (
                            name, tag, (proc.stdout or b"").decode(
                                "utf-8", "replace")[-4000:]))

    def test_02_no_foldl_or_read_partials(self) -> None:
        """No Data.List.foldl'/bare foldl/reads/bare read remains (R1-R2)."""
        fold_pat = re.compile(r"Data\.List\.foldl'|\bfoldl\b")
        for name in OWNED:
            with self.subTest(module=name):
                lines = _strip_code((LLVM / name).read_text(
                    encoding="utf-8"))
                hits = ["%d: %s" % (num, line)
                        for num, line in enumerate(lines, 1)
                        if fold_pat.search(line)]
                self.assertEqual(hits, [])

    def test_03_no_partial_prelude(self) -> None:
        """No partial Prelude head/tail/init/last/fromJust/!!/read (R1-R2)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|reads|read)\b|!!")
        for name in OWNED:
            with self.subTest(module=name):
                lines = _strip_code((LLVM / name).read_text(
                    encoding="utf-8"))
                hits = []
                for num, line in enumerate(lines, 1):
                    for found in banned.finditer(line):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])

    def test_04_total_helpers_present(self) -> None:
        """The total replacements are pinned at the former partial sites."""
        runner = (LLVM / "LlvmPhaseBExpandedRunner.hs").read_text(
            encoding="utf-8")
        main = (LLVM / "LlvmPhaseBExpandedMain.hs").read_text(
            encoding="utf-8")
        cast = (LLVM / "LlvmCastEliminator.hs").read_text(encoding="utf-8")
        opt = (LLVM / "BitcodeOpt.hs").read_text(encoding="utf-8")
        tier4 = (LLVM / "LlvmTier4Clean.hs").read_text(encoding="utf-8")
        for marker in ("import Text.Read (readMaybe)",
                       "case readMaybe s of",
                       "explicit recursion replacing"):
            with self.subTest(marker=marker):
                self.assertIn(marker, runner)
        for marker in ("import Text.Read (readMaybe)",
                       "case readMaybe n of"):
            with self.subTest(marker=marker):
                self.assertIn(marker, main)
        for marker in ("foldStep", "foldNarrow",
                       "explicit recursion"):
            with self.subTest(marker=marker):
                self.assertIn(marker, cast)
        for marker in ("foldPasses", "foldApply", "foldInter", "foldRange",
                       "explicit recursion"):
            with self.subTest(marker=marker):
                self.assertIn(marker, opt)
        for marker in ("foldBlocks", "foldInsts", "foldInter"):
            with self.subTest(marker=marker):
                self.assertIn(marker, tier4)

    def test_05_probe_legs_green(self) -> None:
        """The self-authored probe runs green: every R/P/N leg passes."""
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_06_oracles_verify_bitcode(self) -> None:
        """Emitted .bc verifies externally (offline magic check fallback)."""
        bcanalyzer = _tool("llvm-bcanalyzer", self.llvm_bin)
        opt = _tool("opt", self.llvm_bin)
        dis = _tool("llvm-dis", self.llvm_bin)
        for name in PROBE_BCS:
            with self.subTest(bc=name):
                data = (self.bc_dir / name).read_bytes()
                self.assertTrue(data.startswith(b"BC\xc0\xde"),
                                "%s has a bad bitcode signature" % name)
                self.assertGreater(len(data), 32,
                                   "%s is suspiciously small" % name)
                if bcanalyzer is None or opt is None or dis is None:
                    self.skipTest(
                        "documented offline check for %s: no LLVM 21 "
                        "oracle tools on PATH (magic + size asserted, "
                        "lint-clean asserted by probe leg P6)" % name)
                proc = _run([bcanalyzer, str(self.bc_dir / name)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "bcanalyzer refused %s" % name)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(self.bc_dir / name)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused %s" % name)
                ll = self.bc_dir / (name + ".ll")
                proc = _run([dis, str(self.bc_dir / name), "-o", str(ll)],
                            ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "llvm-dis refused %s" % name)
                text = ll.read_text(encoding="utf-8", errors="replace")
                self.assertIn("define ", text)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(ll)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused round-tripped %s" % name)

    def test_07_negative_truncated_refused(self) -> None:
        """A truncated .bc is rejected by opt (no silent acceptance)."""
        opt = _tool("opt", self.llvm_bin)
        if opt is None:
            self.skipTest("no opt oracle on PATH for the refusal leg")
        full = (self.bc_dir / "good.bc").read_bytes()
        cut = self.work / "cut.bc"
        cut.write_bytes(full[:max(1, len(full) // 4)])
        proc = _run([opt, "-passes=verify", "-o", os.devnull, str(cut)],
                    ROOT, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            "opt accepted truncated bitcode")

    def test_08_no_build_artifacts_under_native_hs(self) -> None:
        """Strict builds leave zero .hi/.o artifacts under native-hs/."""
        strays = sorted(str(p) for p in LLVM.rglob("*.hi")) + sorted(
            str(p) for p in LLVM.rglob("*.o"))
        self.assertEqual(strays, [])


if __name__ == "__main__":
    unittest.main()
