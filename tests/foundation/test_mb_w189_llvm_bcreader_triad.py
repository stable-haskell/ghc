# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM bitcode-reader nested-block refusal,
cast-eliminator struct-index narrowing, and multi-link verifier pins (w189-08).

Subject (owned files ``native-hs/llvm/`` only): ``LlvmBitcodeReader.hs``
(reader), ``LlvmCastEliminator.hs`` (eliminator) and
``MstgLlvmMultiLink.hs`` (multi-module link-unit sealing).

Defects (regression legs R1-R4): corrupt input decoded to a wrong module
instead of failing closed.

* R1: an unknown nested block id directly inside ``MODULE_BLOCK`` was
  structurally parsed and then silently skipped by the module walker, so
  corrupt input (a bit-flipped constants/function id, a foreign metadata
  block, trailing garbage) decoded on instead of refusing. The pre-fix
  tree skips the block and fails later with an unrelated diagnostic (or
  decodes a wrong module when the remaining records happen to parse);
  the fixed tree refuses naming the id
  (``bitcode module block: unknown nested block 99``).
* R2: the same silent skip applied inside ``FUNCTION_BLOCK`` bodies via
  the old total ``partitionConsts`` filter, so a corrupt nested id
  inside a function body silently dropped a constants block or rewrote
  the body. The pre-fix tree decodes the body without the block; the
  fixed tree refuses naming the id
  (``bitcode function block: unknown nested block 99``). ``BLOCKINFO``
  (0) and identification (13) husks still skip: they carry no module
  content and are structurally parsed already.
* R3/R4: the eliminator left an ascribed ``i64`` null-like struct-step
  index (``ValConstTy (TyInt 64) ConstNull`` / ``ConstZeroInit``) in
  place after an otherwise successful elimination. The writer's GEP
  struct-index rule blesses only constant-``i32`` spellings (plain
  ``ConstInt`` or the ``i32``-ascribed null-like forms), so the
  eliminated module tripped the writer's loud refusal. The pre-fix tree
  leaves the index untouched; the fixed tree narrows it to the
  ``i32``-ascribed spelling and the writer accepts the module.

Positive (+) legs: all three owned modules compile ``-Wall -Werror``
clean under the full strict flag set; a valid module thaws back to
itself and re-encodes byte-identically (reader walk still accepts every
id the writer emits); the ThinLTO summary flag round-trips through
writer, multilink flag setter and reader; plain-``i64`` constant
struct-steps still narrow (no over-fitting to the ascribed shapes);
elimination is a fixpoint; the writer accepts the narrowed module; a
valid two-module unit seals with the entry still owning ``main``;
agreeing unions merge; nursery copies in non-entry members become
``external`` declarations sharing the entry owner's slab.

Negative (-) legs: a truncated ``.bc`` and a bad magic are refused by
the reader; the writer loudly refuses the un-narrowed module (the
oracle behavior that makes R3/R4 load-bearing); conflicting unions,
duplicate ``main`` definitions, arity drift, dangling references,
nursery type drift and empty link units are refused by the sealer.

``MstgLlvmMultiLink.hs`` audit outcome: no defect found. Its bounds and
verifier invariants (member names, entry presence, exactly-one-``main``,
nursery shape agreement, split-table shape agreement, duplicate-export
refusal, alias-cycle/dangling-target refusal, missing-symbol refusal,
arity/calling-convention verification, post-pass prototype conflicts,
``auditModuleQuality``, self-containment) are total and fail closed;
the one previously uncovered corner (duplicate ``main`` definitions,
leg N5) is pinned here rather than changed. The wider link-unit gates
stay covered by the existing ``MbLlvmDriverLinkB3Check`` oracle.

No ``benchmarks/suite`` source is read, no kernel is hand-emitted, and
no test, oracle or gate is weakened (INV-TEST-003, INV-TEST-004).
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
OWNED = ["LlvmBitcodeReader.hs", "LlvmCastEliminator.hs",
         "MstgLlvmMultiLink.hs"]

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

# Extra include roots for the multi-link transitive closure
# (MstgToLlvmBitcode -> Jstg.*).
EXTRA_INCDIRS = ["-inative-hs/jstg", "-inative-hs/mstg"]

# (leg name, must appear as "PASS <name>" in probe stdout)
PROBE_LEGS = [
    "R1 module-level unknown nested block refused",
    "R2 function-level unknown nested block refused",
    "R3 ascribed i64 null struct-step narrows to i32",
    "R4 ascribed i64 zeroinit struct-step narrows to i32",
    "P1 valid module thaw round-trips",
    "P2 re-encode is byte-identical",
    "P3 thinlto summary flag round-trips",
    "P4 plain i64 const struct-step narrows to i32",
    "P5 writer accepts the narrowed module",
    "P6 elimination is a fixpoint",
    "P7 valid two-module unit seals",
    "P8 agreeing unions merge",
    "P9 nursery copies become external declarations",
    "N1 truncated bitcode refused by reader",
    "N2 bad magic refused by reader",
    "N3 writer refuses the un-narrowed module",
    "N4 conflicting unions refuse",
    "N5 duplicate main refuses",
    "N6 arity mismatch refuses",
    "N7 missing symbol refuses",
    "N8 nursery type drift refuses",
    "N9 empty link unit refuses",
]

PROBE_BCS = [
    "good-w189.bc",
]

PROBE_SRC = r"""
-- SPDX-License-Identifier: Apache-2.0
-- | W189-08 probe: reader nested-block refusal, eliminator struct-index
-- narrowing, and multi-link sealing, over hand-built inputs only.
module Main (main) where

import Bitstream
import qualified Data.ByteString as BS
import Data.ByteString (ByteString)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as Map
import LlvmBitcodeAst
import LlvmBitcodeReader (thawBitcode)
import LlvmBitcodeWriter (encodeModule)
import LlvmCastEliminator (eliminateCastSoup)
import MstgLlvmMultiLink
  ( LinkMember (..)
  , enableThinLTO
  , sealLinkUnit
  , unionAgreeing
  )

import Control.Exception (SomeException, evaluate, try)
import System.Environment (getArgs)
import System.Exit (exitFailure, exitSuccess)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- ---------------------------------------------------------------------------
-- * Shared fixtures
-- ---------------------------------------------------------------------------

ti32 :: LlvmType
ti32 = TyInt 32

ti64 :: LlvmType
ti64 = TyInt 64

wMod :: LlvmModule
wMod = LlvmModule "" "" "w189-bcreader" [wCounter] [] [wAdd] False
  where
    wAdd = LlvmFunc "w189_add" LExternal VDefault CCC ti64
      [(ti64, []), (ti64, [])] [] [ANounwind] Nothing Nothing UANone
      Nothing
      (Just [ LlvmBlock "entry"
        [ IBinop BAdd [] ti64 (ValArg 0) (ValArg 1)
        , IRet (Just (ti64, ValTmp 0)) ]])
    wCounter = LlvmGlobal "w189_counter" LInternal VDefault False ti64
      (Just (ConstInt ti64 7)) Nothing Nothing UANone []

-- | True when the reader refuses naming the given fragment.
refusesWith :: Either String a -> String -> Bool
refusesWith (Left msg) frag = frag `isInfixOf` msg
refusesWith (Right _) _ = False

-- | True when the writer emits the module without throwing. The strict
-- byte fold forces the whole buffer, so a writer refusal (an embedded
-- @error@) is observed instead of deferred.
encodesOk :: LlvmModule -> IO Bool
encodesOk m = do
  outcome <- try (evaluate
    (BS.foldl' (\n b -> n + fromIntegral b) (0 :: Int) (encodeModule m)))
    :: IO (Either SomeException Int)
  pure (case outcome of
    Left _ -> False
    Right _ -> True)

-- ---------------------------------------------------------------------------
-- * Reader: hand-built corrupt bitstreams
-- ---------------------------------------------------------------------------

strtabWith :: ByteString -> BW ()
strtabWith content = do
  enterBlock 23 3
  blobAid <- defineAbbrev [OpLit 1, OpBlob]
  emitAbbrev blobAid [AVBlob content]
  exitBlock

-- | R1: an unknown nested block (id 99) directly in @MODULE_BLOCK@.
badNestedMod :: ByteString
badNestedMod = runBW $ do
  emitMagic
  enterBlock 8 2
  enterBlock 99 2
  exitBlock
  exitBlock
  strtabWith BS.empty

-- | R2: an unknown nested block (id 99) inside a @FUNCTION_BLOCK@,
-- behind a valid @VERSION@, @TYPE_BLOCK@ and @FUNCTION@ declaration so
-- the refusal proves the function-body partition fails closed (any
-- earlier failure would name a different diagnostic).
badNestedFunc :: ByteString
badNestedFunc = runBW $ do
  emitMagic
  enterBlock 8 2
  emitUnabbrev 1 [2]
  enterBlock 17 2
  emitUnabbrev 1 [3]
  emitUnabbrev 2 []
  emitUnabbrev 7 [32]
  emitUnabbrev 21 [0, 0, 1]
  exitBlock
  emitUnabbrev 8
    [0, 1, 2, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
  enterBlock 12 4
  emitUnabbrev 1 [0]
  enterBlock 99 2
  exitBlock
  exitBlock
  exitBlock
  strtabWith (BS.pack [102])

-- ---------------------------------------------------------------------------
-- * Eliminator: struct-step index fixtures
-- ---------------------------------------------------------------------------

eStruct :: LlvmType
eStruct = TyStruct False [ti32, ti32]

eGep :: LlvmValue -> LlvmInst
eGep step = IGetElementPtr False eStruct (ValArg 0)
  [ValConst (ConstInt ti32 0), step]

eFunc :: LlvmValue -> LlvmFunc
eFunc step = LlvmFunc "w189_gep" LExternal VDefault CCC TyPtr
  [(TyPtr, [])] [] [] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [eGep step, IRet (Just (TyPtr, ValTmp 0))]])

eMod :: LlvmValue -> LlvmModule
eMod step = LlvmModule "" "" "w189-08-gep" [] [] [eFunc step] False

nullStep64 :: LlvmValue
nullStep64 = ValConstTy ti64 ConstNull

zeroStep64 :: LlvmValue
zeroStep64 = ValConstTy ti64 ConstZeroInit

plainStep64 :: LlvmValue
plainStep64 = ValConst (ConstInt ti64 0)

-- | Every struct-step index list in the module (one GEP per fixture).
gepStepsOf :: LlvmModule -> [[LlvmValue]]
gepStepsOf m =
  [ idxs
  | f <- modFuncs m
  , Just blocks <- [funBody f]
  , blk <- blocks
  , IGetElementPtr _ _ _ idxs <- blockInsts blk
  ]

narrowedNull :: LlvmModule
narrowedNull = eliminateCastSoup (eMod nullStep64)

-- ---------------------------------------------------------------------------
-- * Multi-link: two-module fixtures
-- ---------------------------------------------------------------------------

helperFunc :: LlvmFunc
helperFunc = LlvmFunc "w189_helper" LExternal VDefault CCC ti64
  [(ti64, [])] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry" [IRet (Just (ti64, ValArg 0))]])

helperTy :: LlvmType
helperTy = TyFun ti64 [ti64] False

callHelper :: String -> [LlvmValue] -> LlvmInst
callHelper callee args =
  ICall TailNone CCC helperTy (ValGlobal callee) args []

mainCalls :: [LlvmValue] -> LlvmFunc
mainCalls args = LlvmFunc "main" LExternal VDefault CCC ti32
  [] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ callHelper "w189_helper" args
    , IRet (Just (ti32, ValConst (ConstInt ti32 0))) ]])

mainGhost :: LlvmFunc
mainGhost = LlvmFunc "main" LExternal VDefault CCC ti32
  [] [] [ANounwind] Nothing Nothing UANone Nothing
  (Just [LlvmBlock "entry"
    [ callHelper "w189_ghost" [ValConst (ConstInt ti64 41)]
    , IRet (Just (ti32, ValConst (ConstInt ti32 0))) ]])

arg41 :: LlvmValue
arg41 = ValConst (ConstInt ti64 41)

libMod :: LlvmModule
libMod = LlvmModule "" "" "Lib" [] [] [helperFunc] False

mainMod :: [LlvmValue] -> LlvmModule
mainMod args = LlvmModule "" "" "Main" [] [] [mainCalls args] False

hpDef :: LlvmType -> LlvmGlobal
hpDef ty = LlvmGlobal "mstg.hp" LExternal VDefault False ty
  (Just (ConstInt ty 0)) Nothing Nothing UANone []

withNursery :: LlvmModule -> LlvmType -> LlvmModule
withNursery m ty = m { modGlobals = hpDef ty : modGlobals m }

findGlob :: String -> LlvmModule -> Maybe LlvmGlobal
findGlob want m = case [ g | g <- modGlobals m, globName g == want ] of
  (g : _) -> Just g
  [] -> Nothing

findMember :: String -> [LinkMember] -> Maybe LlvmModule
findMember want members =
  case [ lmModule x | x <- members, lmName x == want ] of
    (m : _) -> Just m
    [] -> Nothing

definedMains :: LlvmModule -> [String]
definedMains m =
  [ funName f | f <- modFuncs m, Just _ <- [funBody f]
  , funName f == "main" ]

-- ---------------------------------------------------------------------------
-- * Legs
-- ---------------------------------------------------------------------------

runLeg :: (String, IO Bool) -> IO Bool
runLeg (name, act) = do
  ok <- act
  putStrLn ((if ok then "PASS " else "FAIL ") ++ name)
  pure ok

legs :: [(String, IO Bool)]
legs =
  [ ("R1 module-level unknown nested block refused",
      pure (refusesWith (thawBitcode badNestedMod)
              "unknown nested block"))
  , ("R2 function-level unknown nested block refused",
      pure (refusesWith (thawBitcode badNestedFunc)
              "unknown nested block"))
  , ("R3 ascribed i64 null struct-step narrows to i32",
      pure (gepStepsOf narrowedNull
              == [[ValConst (ConstInt ti32 0)
                  , ValConstTy ti32 ConstNull]]))
  , ("R4 ascribed i64 zeroinit struct-step narrows to i32",
      pure (gepStepsOf (eliminateCastSoup (eMod zeroStep64))
              == [[ValConst (ConstInt ti32 0)
                  , ValConstTy ti32 ConstZeroInit]]))
  , ("P1 valid module thaw round-trips",
      pure (thawBitcode (encodeModule wMod) == Right wMod))
  , ("P2 re-encode is byte-identical",
      pure (case thawBitcode (encodeModule wMod) of
        Right m -> encodeModule m == encodeModule wMod
        Left _ -> False))
  , ("P3 thinlto summary flag round-trips",
      pure (thawBitcode (encodeModule (enableThinLTO wMod))
              == Right (enableThinLTO wMod)))
  , ("P4 plain i64 const struct-step narrows to i32",
      pure (gepStepsOf (eliminateCastSoup (eMod plainStep64))
              == [[ValConst (ConstInt ti32 0)
                  , ValConst (ConstInt ti32 0)]]))
  , ("P5 writer accepts the narrowed module", encodesOk narrowedNull)
  , ("P6 elimination is a fixpoint",
      pure (eliminateCastSoup narrowedNull == narrowedNull))
  , ("P7 valid two-module unit seals",
      pure (case sealLinkUnit "Main"
                  [ LinkMember "Main" (mainMod [arg41])
                  , LinkMember "Lib" libMod ] of
        Right sealed -> length sealed == 2
          && any ((== ["main"]) . definedMains . lmModule) sealed
        Left _ -> False))
  , ("P8 agreeing unions merge",
      pure (case unionAgreeing "test"
                  [ Map.fromList [("a", 1 :: Int)]
                  , Map.fromList [("b", 2)] ] of
        Right u -> Map.size u == 2 && Map.lookup "a" u == Just 1
        Left _ -> False))
  , ("P9 nursery copies become external declarations",
      pure (case sealLinkUnit "Main"
                  [ LinkMember "Main" (withNursery (mainMod [arg41]) ti64)
                  , LinkMember "Lib" (withNursery libMod ti64) ] of
        Right sealed -> case (findMember "Main" sealed
                             , findMember "Lib" sealed) of
          (Just eMod', Just lMod') ->
            case (findGlob "mstg.hp" eMod', findGlob "mstg.hp" lMod') of
              (Just eg, Just lg) ->
                globInit eg == Just (ConstInt ti64 0)
                && globInit lg == Nothing
                && globLinkage lg == LExternal
              _ -> False
          _ -> False
        Left _ -> False))
  , ("N1 truncated bitcode refused by reader",
      pure (case thawBitcode
                  (BS.take (BS.length full `div` 2) full) of
        Left _ -> True
        Right _ -> False))
  , ("N2 bad magic refused by reader",
      pure (case thawBitcode (BS.pack [0, 1, 2, 3]) of
        Left _ -> True
        Right _ -> False))
  , ("N3 writer refuses the un-narrowed module",
      fmap not (encodesOk (eMod nullStep64)))
  , ("N4 conflicting unions refuse",
      pure (refusesWith
              (unionAgreeing "test"
                [ Map.fromList [("s", 1 :: Int)]
                , Map.fromList [("s", 2)] ])
              "conflicting"))
  , ("N5 duplicate main refuses",
      pure (refusesWith
              (sealLinkUnit "Main"
                [ LinkMember "Main" (mainMod [arg41])
                , LinkMember "Lib"
                    ((mainMod [arg41]) { modSourceFile = "Lib" }) ])
              "duplicate entry symbol"))
  , ("N6 arity mismatch refuses",
      pure (refusesWith
              (sealLinkUnit "Main"
                [ LinkMember "Main" (mainMod [arg41, arg41])
                , LinkMember "Lib" libMod ])
              "arity mismatch"))
  , ("N7 missing symbol refuses",
      pure (refusesWith
              (sealLinkUnit "Main"
                [ LinkMember "Main"
                    (LlvmModule "" "" "Main" [] [] [mainGhost] False)
                , LinkMember "Lib" libMod ])
              "missing symbol"))
  , ("N8 nursery type drift refuses",
      pure (refusesWith
              (sealLinkUnit "Main"
                [ LinkMember "Main"
                    (withNursery (mainMod [arg41]) ti64)
                , LinkMember "Lib" (withNursery libMod ti32) ])
              "nursery type drift"))
  , ("N9 empty link unit refuses",
      pure (refusesWith (sealLinkUnit "Main" []) "empty link unit"))
  ]
  where
    full :: ByteString
    full = encodeModule wMod

main :: IO ()
main = do
  args <- getArgs
  outdir <- case args of
    [d] -> pure d
    _ -> do
      hPutStrLn stderr "usage: w189-08-probe OUTDIR"
      exitFailure
  results <- mapM runLeg legs
  BS.writeFile (outdir </> "good-w189.bc") (encodeModule narrowedNull)
  if and results then exitSuccess else exitFailure
"""


def _find_ghc() -> str:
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
    found = shutil.which(name)
    return found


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


def _ghc_build(ghc: str, srcs: list[str], objdir: Path,
               binary: Path | None) -> subprocess.CompletedProcess:
    argv = ([ghc] + STRICT_FLAGS + EXTRA_INCDIRS
            + ["-outputdir", str(objdir), "-inative-hs/llvm", "--make"]
            + srcs)
    if binary is not None:
        argv += ["-o", str(binary)]
    return _run(argv, ROOT, BUILD_TIMEOUT)


class MbW189LlvmBcreaderTriadTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        assert LLVM.is_dir(), "llvm lane missing: %s" % LLVM
        for name in OWNED:
            assert (LLVM / name).is_file(), "missing owned file: %s" % name
        cls.ghc = _find_ghc()
        proc = _run([cls.ghc, "--version"], ROOT, 60)
        out = (proc.stdout or b"").decode("utf-8", "replace")
        if "9.14" not in out:
            raise unittest.SkipTest("oracle is not the pinned GHC 9.14")
        cls.llvm_bin = _llvm_bin()
        cls._tmp = tempfile.TemporaryDirectory(
            prefix="test-mb-w189-llvm-bcreader-")
        cls.work = Path(cls._tmp.name)
        cls.addClassCleanup(cls._tmp.cleanup)
        probe_dir = cls.work / "probe"
        probe_dir.mkdir(parents=True, exist_ok=True)
        (probe_dir / "Main.hs").write_text(PROBE_SRC, encoding="utf-8")
        cls.probe_bin = cls.work / "bin" / "w189-08-probe"
        (cls.work / "bin").mkdir(parents=True, exist_ok=True)
        env: dict[str, str] = {}
        if cls.llvm_bin is not None:
            env["LLVM_BIN"] = str(cls.llvm_bin)
        # Compile the self-authored probe strict-clean. A failure here
        # errors the suite loudly instead of masking the legs.
        objdir = cls.work / "obj-probe"
        objdir.mkdir(parents=True, exist_ok=True)
        proc = _ghc_build(cls.ghc, [str(cls.work / "probe/Main.hs")],
                          objdir, cls.probe_bin)
        assert proc.returncode == 0, (
            "probe build failed strict-clean:\n%s"
            % (proc.stdout or b"").decode("utf-8", "replace")[-4000:])
        cls.bc_dir = cls.work / "bc"
        cls.bc_dir.mkdir(parents=True, exist_ok=True)
        cls.probe_proc = _run([str(cls.probe_bin), str(cls.bc_dir)],
                              ROOT, RUN_TIMEOUT, env)
        cls.probe_out = (cls.probe_proc.stdout or b"").decode("utf-8",
                                                              "replace")
        for name in PROBE_BCS:
            assert (cls.bc_dir / name).is_file(), (
                "probe did not emit %s:\n%s" % (name, cls.probe_out[-2000:]))

    def test_01_owned_modules_strict_clean(self) -> None:
        """All three owned modules compile -Wall -Werror clean standalone."""
        objdir = self.work / "obj-owned"
        objdir.mkdir(parents=True, exist_ok=True)
        for name in OWNED:
            proc = _ghc_build(self.ghc, ["native-hs/llvm/" + name],
                              objdir, None)
            self.assertEqual(
                proc.returncode, 0,
                "%s is not strict-clean:\n%s" % (
                    name, (proc.stdout or b"").decode("utf-8",
                                                    "replace")[-4000:]))

    def test_02_probe_legs_green(self) -> None:
        """The self-authored probe runs green: every R/P/N leg passes."""
        self.assertEqual(
            self.probe_proc.returncode, 0,
            "probe failed:\n%s" % self.probe_out[-4000:])
        for leg in PROBE_LEGS:
            with self.subTest(leg=leg):
                self.assertIn("PASS " + leg, self.probe_out)
        self.assertNotIn("FAIL ", self.probe_out)

    def test_03_oracles_verify_bitcode(self) -> None:
        """Emitted (narrowed) .bc verifies externally (offline fallback)."""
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
                        "writer acceptance asserted by probe leg P5)" % name)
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
                self.assertIn("getelementptr", text)
                proc = _run([opt, "-passes=verify", "-o", os.devnull,
                             str(ll)], ROOT, RUN_TIMEOUT)
                self.assertEqual(proc.returncode, 0,
                                 "opt verify refused round-tripped %s" % name)

    def test_04_negative_truncated_refused(self) -> None:
        """A truncated narrowed .bc is rejected by opt (no silent accept)."""
        opt = _tool("opt", self.llvm_bin)
        if opt is None:
            self.skipTest("no opt oracle on PATH for the refusal leg")
        full = (self.bc_dir / "good-w189.bc").read_bytes()
        cut = self.work / "cut.bc"
        cut.write_bytes(full[:max(1, len(full) // 4)])
        proc = _run([opt, "-passes=verify", "-o", os.devnull, str(cut)],
                    ROOT, RUN_TIMEOUT)
        self.assertNotEqual(proc.returncode, 0,
                            "opt accepted truncated bitcode")

    def test_05_regression_markers_present(self) -> None:
        """The w189-08 hardening markers are present in the owned sources."""
        markers = {
            "LlvmBitcodeReader.hs": (
                "unknown nested block",
                "Note [W187 nested block ids]",
                "fail closed on corrupt ids",
            ),
            "LlvmCastEliminator.hs": (
                "ascribed null-like",
                "ValConstTy (TyInt 32) ConstNull",
                "ValConstTy (TyInt 32) ConstZeroInit",
            ),
            "MstgLlvmMultiLink.hs": (
                "conflicting ",
                "duplicate entry symbol",
                "arity mismatch",
                "nursery type drift",
                "empty link unit",
            ),
        }
        for name, frags in markers.items():
            src = (LLVM / name).read_text(encoding="utf-8")
            for frag in frags:
                with self.subTest(marker="%s:%s" % (name, frag)):
                    self.assertIn(frag, src)

    def test_06_no_partial_prelude(self) -> None:
        """No partial Prelude remains in the owned files (INV-QUAL-004)."""
        banned = re.compile(
            r"\b(head|tail|init|last|fromJust|!!|read)\b")
        for name in OWNED:
            with self.subTest(module=name):
                hits = []
                for num, line in enumerate(
                        (LLVM / name).read_text(
                            encoding="utf-8").splitlines(), 1):
                    code = line.split("--", 1)[0]
                    for found in banned.finditer(code):
                        hits.append("%d: %s" % (num, found.group(0)))
                self.assertEqual(hits, [])


if __name__ == "__main__":
    unittest.main()


