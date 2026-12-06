# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM atomic IntArray fetch family (w166).

Defect (fixed in this slice, owned files ``native-hs/llvm/`` only):
every ``fetch{Sub,Or,And,Xor,Nand}IntArray#`` and
``atomicWriteIntArray#`` site refused outright at the ``lowerPrimop``
catch-all, so no real ``.hs -> MSTG -> LLVM`` document threading the
remaining atomic ``IntArray#`` read-modify-write lanes could lower --
only ``casIntArray#``, ``fetchAddIntArray#`` and ``atomicReadIntArray#``
were admitted. The pinned GHC 9.14 ships all six spellings (verified
against the native oracle: a probe module applying each one
typechecks), and the pinned frontend emits them verbatim in genuine
JSTG documents (``result_reps ["int"]`` for the fetch lanes over
``[arr, idx, val, void#]``, ``result_reps []`` for the atomic write).

Fix (same owned files): each fetch lane maps to the matching LLVM
``atomicrmw`` opcode (``RMWSub``, ``RMWOr``, ``RMWAnd``, ``RMWXor``,
``RMWNand``) through one shared ``fetchRMWOp`` core -- sequentially
consistent, system scope, predecessor word returned, exactly like the
pre-existing ``fetchAddIntArray#`` lane it now also serves -- and
``atomicWriteIntArray#`` emits one sequentially consistent
system-scope ``IStoreAtomic`` (the writer already encodes both
instruction kinds, so no new encoding is introduced). All six join the
capability-carrying ``effectfulPrimops`` set next to the existing
atomic lanes. Anchored by the extended Note [Atomic Array Words].

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: the six fetch/write probes refuse on the pre-fix tree
  with ``unsupported primop: fetchSubIntArray#`` (and siblings) and
  lower post-fix; a live prefix probe built from the ``HEAD`` lowerer
  observes the genuine pre-fix refusals, and the parent-commit check
  pins that the pre-fix source lacked every new dispatch case;
* positive (+): seven valid programs (five fetch lanes, the atomic
  write, and the pre-existing fetch-add lane guarding the
  ``fetchRMWOp`` refactor) lower deterministically (byte-identical
  re-emission), pass ``llvm-bcanalyzer`` and ``opt -passes=verify``
  plus the ``llvm-as`` roundtrip, carry the exact ``atomicrmw``
  opcode / ``store atomic`` in ``llvm-dis`` output, and run
  differentially against pinned native GHC oracles (identical exit
  codes); one real ``.hs`` leg (genuine ``.hs -> MSTG -> LLVM``
  document through the real pinned frontend threading all six new
  spellings) lowers deterministically and verifies;
* negative (-): fetch arity/result-count/width failures, atomic-write
  arity/result failures, a genuinely unsupported spelling
  (``fetchMaxIntArray#`` -- verified absent from the pinned GHC, so
  it must keep refusing), and an unknown probe scenario all fail
  closed deterministically.

Pre-fix observations (this session, live prefix probes built from
``HEAD`` source: the ``HEAD`` source has no ``fetchSubIntArray#``
dispatch case, no ``fetchOrIntArray#`` dispatch case, no
``fetchAndIntArray#``/``fetchXorIntArray#``/``fetchNandIntArray#``
dispatch cases and no ``atomicWriteIntArray`` core, so the probes
take the catch-all refusal)::

    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchSubIntArray#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchOrIntArray#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchAndIntArray#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchXorIntArray#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchNandIntArray#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: atomicWriteIntArray#

No ``benchmarks/suite`` sources are read or modified, no benchmark
kernels are hand-emitted, and no test, oracle, threshold or gate is
weakened (INV-TEST-003, INV-TEST-004, INV-QUAL-006).
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
LLVM = ROOT / "native-hs" / "llvm"
JSTG = ROOT / "native-hs" / "jstg"
LOWERER = LLVM / "MstgToLlvmBitcode.hs"

MARKER = '"fetchSubIntArray#" -> fetchSubIntArray'
OLD_REFUSAL_UNSUPPORTED = "MstgToLlvmBitcode: unsupported primop: "

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmrv4sjb42f-llvm-21.1.8/bin"
DEFAULT_FE_BIN = (
    "/nix/store/l26qm2ls6ckmcpgzmxq9k4ddswa041qa"
    "-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"
)


def run_capture(argv: list[str], timeout_s: int,
                cwd: Path | None = None) -> subprocess.CompletedProcess:
    try:
        return subprocess.run(argv, stdout=subprocess.PIPE,
                              stderr=subprocess.PIPE, timeout=timeout_s,
                              cwd=str(cwd) if cwd else None)
    except subprocess.TimeoutExpired as exc:
        raise AssertionError(
            "command timed out after %ds: %s" % (timeout_s, argv[0])) from exc


def find_ghc() -> str:
    cands: list[str] = []
    env = os.environ.get("PINNED_GHC")
    if env:
        cands.append(env)
    import glob as _glob
    cands.extend(
        sorted(_glob.glob(
            "/nix/store/*-ghc-jvm-native-oracle-9.14/bin/ghc")))
    which = shutil.which("ghc")
    if which:
        cands.append(which)
    if not cands:
        raise AssertionError("no GHC 9.14 on PATH for the probe build")
    return cands[0]


def assert_pinned_ghc(test: unittest.TestCase, ghc: str) -> None:
    proc = run_capture([ghc, "--version"], 60)
    test.assertIn("9.14", (proc.stdout or b"").decode("utf-8", "replace"),
                  msg="oracle is not the pinned GHC 9.14")


def llvm_tool(name: str) -> str | None:
    bindir = Path(os.environ.get("LLVM_BIN", DEFAULT_LLVM_BIN))
    cand = bindir / name
    if cand.is_file() and os.access(cand, os.X_OK):
        return str(cand)
    return shutil.which(name)


def frontend_bin() -> str | None:
    env = os.environ.get("GHC_JVM_FRONTEND")
    if env and Path(env).is_file():
        return env
    import glob as _glob
    for cand in sorted(_glob.glob(
            "/nix/store/*-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend")):
        if os.access(cand, os.X_OK):
            return cand
    if os.path.isfile(DEFAULT_FE_BIN) and os.access(DEFAULT_FE_BIN, os.X_OK):
        return DEFAULT_FE_BIN
    return shutil.which("ghc-jvm-frontend")


# The Haskell probe lowers hand-built JSTG documents with the real
# ``MstgToLlvmBitcode.lowerDocWith``. ``argv`` is ``SCENARIO OUTDIR``
# (or ``lowerfile IN OUTDIR`` for a real frontend document); ``.bc``
# emission uses the real ``LlvmBitcodeWriter.encodeModule``.
PROBE_SRC = r"""
module Main (main) where

import Jstg.Ast
import Jstg.Json (parseJson)
import LlvmBitcodeAst (funName, modFuncs)
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode (lowerDocWith, normalizeDocVersion,
  stripDeadMetadataBinds)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

intRep, word8Rep, unliftedRep :: AstRep
intRep = AstRep "int"
word8Rep = AstRep "word8"
unliftedRep = AstRep "unlifted"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

-- The compiler-known erased state token (see 'isVoidPrim').
voidIdent :: AstIdent
voidIdent =
  AstIdent BindingEntity (Just "ghc-internal")
    (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

voidArg :: AstArg
voidArg = AstVar voidIdent

-- Unboxed-tuple constructor spellings (see the pinned frontend's
-- erased state-pair shape: @MkSolo# [x]@, @MultiAlt 0@ as @(##)@).
mkSoloIdent, unitZZIdent :: AstIdent
mkSoloIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
unitZZIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

-- Case on a single-payload unboxed result (@MultiAlt 1@ + @MkSolo#@),
-- binding the payload (mirrors the pinned frontend's erased
-- state-pair shape: the state token is already dropped upstream).
caseUnboxed :: AstRep -> AstExpr -> Integer
            -> (AstArg -> AstExpr) -> AstExpr
caseUnboxed rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (MultiAlt 1) [AstAlt (DataAlt mkSoloIdent)
      [AstBinder d' [rep] Nothing] (k (AstVar d'))]
  where
    d = localIdent ord "ds"
    d' = localIdent (ord + 100) "val"

-- Case on a state-only primop result (@MultiAlt 0@ as @(##)@).
caseState0 :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseState0 scrut ord k =
  AstCase scrut (AstBinder d [] Nothing)
    (MultiAlt 0) [AstAlt (DataAlt unitZZIdent) [] (k voidArg)]
  where
    d = localIdent ord "s"

mkDoc :: String -> [AstBind] -> AstDoc
mkDoc modul binds = AstDoc
  { astVersion = "2.2-draft"
  , astUnit = "Test"
  , astModule = modul
  , astHeader = []
  , astItems = [AstBindGroup False [bind] | bind <- binds]
  , astConstructors = []
  , astTycons = []
  , astExternals = []
  }

mkMainDoc :: [AstRep] -> AstExpr -> AstDoc
mkMainDoc reps body = mkDoc "Main"
  [ AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just reps) Nothing)
  ]

newArr :: Integer -> AstExpr
newArr n = AstOp (PrimOp "newByteArray#")
  [litInt n, voidArg] [unliftedRep] Nothing

writeInt :: AstArg -> Integer -> AstExpr
writeInt mba v = AstOp (PrimOp "writeIntArray#")
  [mba, litInt 0, litInt v, voidArg] [] Nothing

readInt :: AstArg -> AstExpr
readInt mba = AstOp (PrimOp "readIntArray#")
  [mba, litInt 0, voidArg] [intRep] Nothing

fetch :: String -> AstArg -> Integer -> AstExpr
fetch prim mba v = AstOp (PrimOp prim)
  [mba, litInt 0, litInt v, voidArg] [intRep] Nothing

-- fetchTrip prim seed operand: write seed, fetch operand, answer
-- old + current; single-threaded, so the sum is exact.
fetchTrip :: String -> Integer -> Integer -> AstExpr
fetchTrip prim seed operand =
  caseUnboxed unliftedRep (newArr 8) 60 $ \mba ->
  caseState0 (writeInt mba seed) 61 $ \_ ->
  caseUnboxed intRep (fetch prim mba operand) 62 $ \old ->
  caseUnboxed intRep (readInt mba) 63 $ \cur ->
  AstOp (PrimOp "+#") [old, cur] [intRep] Nothing

-- 20 - 7 = 13, so old + current = 20 + 13 = 33.
fetchsubBody :: AstExpr
fetchsubBody = fetchTrip "fetchSubIntArray#" 20 7

-- 12 .|. 10 = 14, so old + current = 12 + 14 = 26.
fetchorBody :: AstExpr
fetchorBody = fetchTrip "fetchOrIntArray#" 12 10

-- 12 .&. 10 = 8, so old + current = 12 + 8 = 20.
fetchandBody :: AstExpr
fetchandBody = fetchTrip "fetchAndIntArray#" 12 10

-- 12 `xor` 10 = 6, so old + current = 12 + 6 = 18.
fetchxorBody :: AstExpr
fetchxorBody = fetchTrip "fetchXorIntArray#" 12 10

-- ~(12 .&. 10) = ~8 = -9 on the 64-bit lane, so
-- old + current = 12 + (-9) = 3.
fetchnandBody :: AstExpr
fetchnandBody = fetchTrip "fetchNandIntArray#" 12 10

-- The pre-existing fetch-add lane through the shared fetchRMWOp
-- core (guards the refactor): 7 + 8 = 15, so 7 + 15 = 22.
fetchaddBody :: AstExpr
fetchaddBody = fetchTrip "fetchAddIntArray#" 7 8

-- write 5, atomicWrite 41, read back 41; exit 41.
atomicwriteBody :: AstExpr
atomicwriteBody =
  caseUnboxed unliftedRep (newArr 8) 60 $ \mba ->
  caseState0 (writeInt mba 5) 61 $ \_ ->
  caseState0 (AstOp (PrimOp "atomicWriteIntArray#")
    [mba, litInt 0, litInt 41, voidArg] [] Nothing) 62 $ \_ ->
  caseUnboxed intRep (readInt mba) 63 $ \cur ->
  AstOp (PrimOp "+#") [cur, litInt 0] [intRep] Nothing

-- fetchSubIntArray# of three args (arity refusal).
badfetchArityBody :: AstExpr
badfetchArityBody = AstOp (PrimOp "fetchSubIntArray#")
  [litInt 0, litInt 1, voidArg] [intRep] Nothing

-- fetchOrIntArray# with two result reps (rep-count refusal).
badfetchResultsBody :: AstExpr
badfetchResultsBody = AstOp (PrimOp "fetchOrIntArray#")
  [litInt 0, litInt 0, litInt 1, voidArg] [intRep, intRep] Nothing

-- fetchXorIntArray# into an 8-bit lane (width refusal: the slot is
-- one 'i64').
badfetchWidthBody :: AstExpr
badfetchWidthBody = AstOp (PrimOp "fetchXorIntArray#")
  [litInt 0, litInt 0, litInt 1, voidArg] [word8Rep] Nothing

-- atomicWriteIntArray# of three args (arity refusal).
badwriteArityBody :: AstExpr
badwriteArityBody = AstOp (PrimOp "atomicWriteIntArray#")
  [litInt 0, litInt 1, voidArg] [] Nothing

-- atomicWriteIntArray# with one result rep (result refusal: the
-- atomic write answers no value).
badwriteResultsBody :: AstExpr
badwriteResultsBody = AstOp (PrimOp "atomicWriteIntArray#")
  [litInt 0, litInt 0, litInt 1, voidArg] [intRep] Nothing

-- fetchMaxIntArray#: verified absent from the pinned GHC (a failing
-- GHC.Prim import proves it) -- must keep refusing loudly, never
-- approximated.
unknownfetchBody :: AstExpr
unknownfetchBody = AstOp (PrimOp "fetchMaxIntArray#")
  [litInt 0, litInt 0, litInt 1, voidArg] [intRep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "fetchsub" -> Just (mkMainDoc [intRep] fetchsubBody)
  "fetchor" -> Just (mkMainDoc [intRep] fetchorBody)
  "fetchand" -> Just (mkMainDoc [intRep] fetchandBody)
  "fetchxor" -> Just (mkMainDoc [intRep] fetchxorBody)
  "fetchnand" -> Just (mkMainDoc [intRep] fetchnandBody)
  "fetchadd" -> Just (mkMainDoc [intRep] fetchaddBody)
  "atomicwrite" -> Just (mkMainDoc [intRep] atomicwriteBody)
  "badfetch_arity" -> Just (mkMainDoc [intRep] badfetchArityBody)
  "badfetch_results" -> Just (mkMainDoc [intRep] badfetchResultsBody)
  "badfetch_width" -> Just (mkMainDoc [word8Rep] badfetchWidthBody)
  "badwrite_arity" -> Just (mkMainDoc [] badwriteArityBody)
  "badwrite_results" -> Just (mkMainDoc [intRep] badwriteResultsBody)
  "unknownfetch" -> Just (mkMainDoc [intRep] unknownfetchBody)
  _ -> Nothing

lowerAndWrite :: AstDoc -> FilePath -> IO ()
lowerAndWrite doc out = case lowerDocWith Nothing doc of
  Left err -> do
    hPutStrLn stderr ("LOWER-LEFT: " ++ err)
    exitWith (ExitFailure 1)
  Right modul -> do
    putStrLn "LOWER-RIGHT"
    putStrLn ("funcs: " ++ show [funName f | f <- modFuncs modul])
    BS.writeFile (out </> "main.bc") (encodeModule modul)
    putStrLn "BC-WROTE"

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["lowerfile", inp, out] -> do
      txt <- readFile inp
      case parseJson txt of
        Left e -> do
          hPutStrLn stderr ("JSON-LEFT: " ++ e)
          exitWith (ExitFailure 2)
        Right v -> case normalizeDocVersion v of
          Left e -> do
            hPutStrLn stderr ("VERSION-LEFT: " ++ e)
            exitWith (ExitFailure 2)
          Right nv -> case readAstDoc nv of
            Left e -> do
              hPutStrLn stderr ("AST-LEFT: " ++ e)
              exitWith (ExitFailure 2)
            Right doc -> case stripDeadMetadataBinds [doc] of
              [doc'] -> lowerAndWrite doc' out
              _ -> do
                hPutStrLn stderr "STRIP-LEFT: metadata strip changed count"
                exitWith (ExitFailure 2)
    [want, out] -> case scenarioDoc want of
      Nothing -> do
        hPutStrLn stderr ("unknown scenario: " ++ want)
        exitWith (ExitFailure 2)
      Just doc -> lowerAndWrite doc out
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR | probe lowerfile IN OUTDIR"
      exitWith (ExitFailure 2)
"""


# Real Haskell source: genuine frontend input threading all six new
# primops (the pinned frontend emits the exact ``fetchSubIntArray#``
# ... ``atomicWriteIntArray#`` spellings in its JSTG documents, with
# ``result_reps ["int"]`` for the fetch lanes and ``result_reps []``
# for the atomic write). Lowering only -- never executed.
REAL_FETCH_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibFetch (runFetch) where
import GHC.Exts
{-# NOINLINE runFetch #-}
runFetch :: MutableByteArray# RealWorld -> State# RealWorld -> (# State# RealWorld, Int# #)
runFetch arr# s0 = case fetchSubIntArray# arr# 0# 3# s0 of
  (# s1, a# #) -> case fetchOrIntArray# arr# 0# 6# s1 of
    (# s2, b# #) -> case fetchAndIntArray# arr# 0# 7# s2 of
      (# s3, c# #) -> case fetchXorIntArray# arr# 0# 1# s3 of
        (# s4, d# #) -> case fetchNandIntArray# arr# 0# 2# s4 of
          (# s5, e# #) -> case atomicWriteIntArray# arr# 0# 9# s5 of
            s6 -> (# s6, a# +# b# +# c# +# d# +# e# #)
"""


# Native oracles: the same single-threaded fetch programs as plain
# Haskell, exiting with the computed value so any bit difference
# fails the differential leg.
ORACLE_TMPL = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Internal.IO (IO (..))
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  v <- IO $ \s0 -> case newByteArray# 8# s0 of
    (# s1, arr# #) -> case writeIntArray# arr# 0# @SEED@# s1 of
      s2 -> case @PRIM@ arr# 0# @OPERAND@# s2 of
        (# s3, old# #) -> case atomicReadIntArray# arr# 0# s3 of
          (# s4, cur# #) -> (# s4, I# (old# +# cur#) #)
  exitWith (ExitFailure v)
"""

ORACLE_ATOMICWRITE_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Internal.IO (IO (..))
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  v <- IO $ \s0 -> case newByteArray# 8# s0 of
    (# s1, arr# #) -> case writeIntArray# arr# 0# 5# s1 of
      s2 -> case atomicWriteIntArray# arr# 0# 41# s2 of
        s3 -> case readIntArray# arr# 0# s3 of
          (# s4, cur# #) -> (# s4, I# cur# #)
  exitWith (ExitFailure v)
"""


def _oracle_src(prim: str, seed: int, operand: int) -> str:
    return (ORACLE_TMPL
            .replace("@PRIM@", prim)
            .replace("@SEED@", str(seed))
            .replace("@OPERAND@", str(operand)))


ORACLES = {"fetchsub": (_oracle_src("fetchSubIntArray#", 20, 7), 33),
           "fetchor": (_oracle_src("fetchOrIntArray#", 12, 10), 26),
           "fetchand": (_oracle_src("fetchAndIntArray#", 12, 10), 20),
           "fetchxor": (_oracle_src("fetchXorIntArray#", 12, 10), 18),
           "fetchnand": (_oracle_src("fetchNandIntArray#", 12, 10), 3),
           "fetchadd": (_oracle_src("fetchAddIntArray#", 7, 8), 22),
           "atomicwrite": (ORACLE_ATOMICWRITE_SRC, 41)}

EXEC_SCENARIOS = ("fetchsub", "fetchor", "fetchand", "fetchxor",
                  "fetchnand", "fetchadd", "atomicwrite")
LOWER_SCENARIOS = EXEC_SCENARIOS

# Exact-instruction pins per scenario, checked as regular
# expressions against the scenario function body in ``llvm-dis``
# output (scoping to ``@mstg.Test.Main.main`` keeps runtime-helper
# instructions from satisfying a scenario pin, and the C ``@main``
# wrapper only calls through). Each fetch lane must carry its exact
# ``atomicrmw`` opcode; the atomic write must carry a
# sequentially consistent ``store atomic`` and no ``atomicrmw``.
DIS_PINS = {"fetchsub": (r"atomicrmw sub ",),
            "fetchor": (r"atomicrmw or ",),
            "fetchand": (r"atomicrmw and ",),
            "fetchxor": (r"atomicrmw xor ",),
            "fetchnand": (r"atomicrmw nand ",),
            "fetchadd": (r"atomicrmw add ",),
            "atomicwrite": (r"store atomic i64 41,",)}

_PROBE_BIN: str | None = None
_PROBE_DIR: str | None = None
_Prefix_BIN: str | None = None
_Prefix_DIR: str | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build the probe once (``ghc -Wall -Werror`` is itself a gate)."""
    global _PROBE_BIN, _PROBE_DIR
    if _PROBE_BIN is not None:
        return _PROBE_BIN, _PROBE_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    test.assertTrue(LLVM.is_dir(), "missing native-hs/llvm")
    test.assertTrue(JSTG.is_dir(), "missing native-hs/jstg (sparse)")
    work = tempfile.mkdtemp(prefix="mb-w166-fetch-")
    src = Path(work) / "Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    outdir = Path(work) / "build"
    outdir.mkdir()
    binary = Path(work) / "probe"
    proc = run_capture(
        [ghc, "-Wall", "-Werror", "-j2",
         "-inative-hs/llvm", "-inative-hs/jstg",
         "--make", str(src),
         "-outputdir", str(outdir), "-o", str(binary)],
        BUILD_TIMEOUT, cwd=ROOT)
    test.assertEqual(
        proc.returncode, 0,
        "probe must be -Wall -Werror clean:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
    _PROBE_BIN, _PROBE_DIR = str(binary), work
    return str(binary), work


def ensure_prefix_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build a probe against the pre-fix (parent) lowerer source."""
    global _Prefix_BIN, _Prefix_DIR
    if _Prefix_BIN is not None:
        return _Prefix_BIN, _Prefix_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    work = tempfile.mkdtemp(prefix="mb-w166-fetch-prefix-")
    for sub in ("llvm", "jstg"):
        shutil.copytree(ROOT / "native-hs" / sub, Path(work) / sub,
                        symlinks=True)
    finder = run_capture(
        ["git", "log", "-S", MARKER,
         "--reverse", "--format=%P", "-n", "1",
         "--", "native-hs/llvm/MstgToLlvmBitcode.hs"],
        60, cwd=ROOT)
    parents = (finder.stdout or b"").decode("utf-8", "replace").strip().split()
    pre_ref = parents[0] if parents else "HEAD"
    proc = run_capture(
        ["git", "show", f"{pre_ref}:native-hs/llvm/MstgToLlvmBitcode.hs"],
        120, cwd=ROOT)
    test.assertEqual(proc.returncode, 0, "cannot show HEAD lowerer")
    (Path(work) / "llvm" / "MstgToLlvmBitcode.hs").write_bytes(
        proc.stdout or b"")
    src = Path(work) / "Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    outdir = Path(work) / "build"
    outdir.mkdir()
    binary = Path(work) / "probe-prefix"
    proc = run_capture(
        [ghc, "-Wall", "-Werror", "-j2",
         "-i" + str(Path(work) / "llvm"),
         "-i" + str(Path(work) / "jstg"),
         "--make", str(src),
         "-outputdir", str(outdir), "-o", str(binary)],
        BUILD_TIMEOUT, cwd=ROOT)
    test.assertEqual(
        proc.returncode, 0,
        "prefix probe must build:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-3000:])
    _Prefix_BIN, _Prefix_DIR = str(binary), work
    return str(binary), work


def run_probe(test: unittest.TestCase, scenario: str
              ) -> tuple[subprocess.CompletedProcess, Path]:
    binary, work = ensure_probe(test)
    out = Path(work) / scenario
    out.mkdir(exist_ok=True)
    proc = run_capture([binary, scenario, str(out)], RUN_TIMEOUT)
    return proc, out


def run_prefix_probe(scenario: str, work: Path, binary: str
                     ) -> subprocess.CompletedProcess:
    out = work / ("prefix-" + scenario)
    out.mkdir(exist_ok=True)
    return run_capture([binary, scenario, str(out)], RUN_TIMEOUT)


def run_lowerfile(test: unittest.TestCase, doc: Path, tag: str
                  ) -> tuple[subprocess.CompletedProcess, Path]:
    binary, work = ensure_probe(test)
    out = Path(work) / tag
    out.mkdir(exist_ok=True)
    proc = run_capture([binary, "lowerfile", str(doc), str(out)],
                       RUN_TIMEOUT)
    return proc, out


def git_available() -> bool:
    return shutil.which("git") is not None


def marker_parent(test: unittest.TestCase) -> str | None:
    """Parent commit before the fetch-family marker landed."""
    text = LOWERER.read_text(encoding="utf-8")
    if MARKER not in text:
        return None
    proc = run_capture(
        ["git", "log", "--reverse", "--format=%P", "-S", MARKER,
         "--", "native-hs/llvm/MstgToLlvmBitcode.hs"],
        120, cwd=ROOT)
    test.assertEqual(proc.returncode, 0, "git log -S failed")
    lines = [ln for ln in
             (proc.stdout or b"").decode("utf-8", "replace").splitlines()
             if ln.strip()]
    if not lines:
        proc = run_capture(["git", "rev-parse", "HEAD"], 60, cwd=ROOT)
        return (proc.stdout or b"").decode("utf-8",
                                           "replace").strip() or None
    return lines[0].split()[0]


def run_native_oracle_exit(test: unittest.TestCase, scenario: str,
                           work: Path) -> int:
    """Compile the scenario oracle with pinned GHC and return exit code."""
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    src_text, _ = ORACLES[scenario]
    src = Path(work) / ("Oracle_%s.hs" % scenario)
    src.write_text(src_text, encoding="utf-8")
    binary = Path(work) / ("oracle_%s" % scenario)
    objdir = Path(work) / ("oracle_%s_obj" % scenario)
    objdir.mkdir(exist_ok=True)
    proc = run_capture(
        [ghc, "-O2", "-Wall", "-Werror", "--make", str(src),
         "-outputdir", str(objdir), "-o", str(binary)],
        BUILD_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "native oracle must build:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(binary)], RUN_TIMEOUT)
    return proc.returncode


def link_and_run_exit(test: unittest.TestCase, bc: Path, work: Path,
                      tag: str
                      ) -> tuple[int, subprocess.CompletedProcess]:
    """Lower-level leg: llc + clang link + run the emitted bitcode."""
    llc = llvm_tool("llc")
    clang = llvm_tool("clang")
    test.assertIsNotNone(llc, "llc missing for the link/run leg")
    test.assertIsNotNone(clang, "clang missing for the link/run leg")
    obj = work / ("%s.o" % tag)
    exe = work / ("%s.exe" % tag)
    proc = run_capture(
        [llc, "-filetype=obj", str(bc), "-o", str(obj)],
        RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llc refused the module:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    link: list[str] = [clang, str(obj), "-o", str(exe)]
    if sys.platform != "darwin":
        link.insert(-2, "-lm")
    proc = run_capture(link, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "clang link failed:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(exe)], RUN_TIMEOUT)
    return proc.returncode, proc


def disassemble(test: unittest.TestCase, bc: Path) -> str:
    dis = llvm_tool("llvm-dis")
    test.assertIsNotNone(dis, "llvm-dis missing for the disassembly leg")
    proc = run_capture([dis, str(bc), "-o", "-"],
                       RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llvm-dis refused the module:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    return (proc.stdout or b"").decode("utf-8", "replace")


def frontend_jstg(test: unittest.TestCase, src_text: str, work: Path,
                  tag: str) -> Path:
    """Produce a real MSTG document via the pinned frontend."""
    fe = frontend_bin()
    test.assertIsNotNone(fe, "ghc-jvm-frontend missing for the real leg")
    srcdir = Path(work) / ("%s.hs-src" % tag)
    srcdir.mkdir(exist_ok=True)
    modname = "Main"
    for line in src_text.splitlines():
        stripped = line.strip()
        if stripped.startswith("module ") and " where" in stripped:
            modname = stripped[len("module "):].split()[0]
            break
    src = srcdir / ("%s.hs" % modname)
    src.write_text(src_text, encoding="utf-8")
    outdir = Path(work) / ("%s.jstg" % tag)
    outdir.mkdir(exist_ok=True)
    proc = run_capture(
        [fe, "--jstg-out", str(outdir), str(src)],
        BUILD_TIMEOUT, cwd=srcdir)
    test.assertEqual(
        proc.returncode, 0,
        "frontend refused the real source:\n%s"
        % ((proc.stdout or b"").decode("utf-8", "replace")
           + (proc.stderr or b"").decode("utf-8", "replace"))[-3000:])
    docs = sorted(outdir.glob("*.jstg.json"))
    test.assertTrue(docs, "frontend emitted no .jstg.json for %s" % tag)
    return docs[0]


class FetchRegressionTest(unittest.TestCase):
    """The exact failing-first reproducers: fail before, lower after."""

    def test_exec_probes_lower_post_fix(self) -> None:
        for scenario in LOWER_SCENARIOS:
            proc, out = run_probe(self, scenario)
            err = (proc.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc.returncode, 0,
                             "%s must lower post-fix, got:\n%s"
                             % (scenario, err[-2000:]))
            text = (proc.stdout or b"").decode("utf-8", "replace")
            self.assertIn("LOWER-RIGHT", text)
            self.assertIn("BC-WROTE", text)
            self.assertTrue((out / "main.bc").is_file())

    def test_prefix_probes_refuse_pre_fix(self) -> None:
        # Live pre-fix probe: the parent lowerer refuses every new
        # scenario at the catch-all, proving the regression is real
        # and the fix is what admits them.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        binary, work = ensure_prefix_probe(self)
        workpath = Path(work)
        needles = {
            "fetchsub": "unsupported primop: fetchSubIntArray#",
            "fetchor": "unsupported primop: fetchOrIntArray#",
            "fetchand": "unsupported primop: fetchAndIntArray#",
            "fetchxor": "unsupported primop: fetchXorIntArray#",
            "fetchnand": "unsupported primop: fetchNandIntArray#",
            "atomicwrite": "unsupported primop: atomicWriteIntArray#",
        }
        for scenario, needle in needles.items():
            with self.subTest(scenario=scenario):
                proc = run_prefix_probe(scenario, workpath, binary)
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(proc.returncode, 1,
                                 "%s must refuse pre-fix, got rc=%d:\n%s"
                                 % (scenario, proc.returncode,
                                    err[-2000:]))
                self.assertIn(needle, err,
                              "%s pre-fix refusal must name the cause:\n%s"
                              % (scenario, err))

    def test_pre_fix_tree_lacked_fetch_lowering(self) -> None:
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        inside = run_capture(
            ["git", "rev-parse", "--is-inside-work-tree"], 60, cwd=ROOT)
        if (inside.returncode != 0 or (inside.stdout or b"").decode(
                "utf-8", "replace").strip() != "true"):
            raise unittest.SkipTest("not inside a git work tree")
        parent = marker_parent(self)
        if parent is None:
            # Uncommitted marker: the live probe above is the
            # regression evidence on this tree.
            proc, _ = run_probe(self, "fetchsub")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no fetch-family lowering: no new
        # dispatch cases and no atomic-write core, so the probes take
        # the catch-all ``unsupported primop`` refusal -- the
        # recorded pre-fix outcomes quoted in this file's docstring.
        for dispatch in ('"fetchSubIntArray#" -> fetchSubIntArray',
                         '"fetchOrIntArray#" -> fetchOrIntArray',
                         '"fetchAndIntArray#" -> fetchAndIntArray',
                         '"fetchXorIntArray#" -> fetchXorIntArray',
                         '"fetchNandIntArray#" -> fetchNandIntArray',
                         '"atomicWriteIntArray#" -> atomicWriteIntArray'):
            self.assertNotIn(dispatch, old,
                             "parent already dispatches " + dispatch)
        self.assertNotIn("fetchRMWOp", old,
                         "parent already has the shared fetch core")
        self.assertNotIn("atomicWriteIntArray", old,
                         "parent already lowers the atomic write")
        self.assertIn(OLD_REFUSAL_UNSUPPORTED,
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        for dispatch in ('"fetchSubIntArray#" -> fetchSubIntArray',
                         '"atomicWriteIntArray#" -> atomicWriteIntArray'):
            self.assertIn(dispatch, new)
        self.assertIn("fetchRMWOp", new)
        self.assertIn("IStoreAtomic", new)
        # The recorded pre-fix refusals stay quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        for needle in ("unsupported primop: fetchSubIntArray#",
                       "unsupported primop: fetchOrIntArray#",
                       "unsupported primop: fetchAndIntArray#",
                       "unsupported primop: fetchXorIntArray#",
                       "unsupported primop: fetchNandIntArray#",
                       "unsupported primop: atomicWriteIntArray#"):
            self.assertIn(needle, own)


class FetchPositiveTest(unittest.TestCase):
    """Valid atomic fetch programs lower, verify, and run natively."""

    def check_lowers_and_deterministic(self, scenario: str) -> Path:
        proc, out = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "%s must lower, got:\n%s" % (scenario, err[-2000:]))
        first = (out / "main.bc").read_bytes()
        self.assertTrue(first.startswith(BC_MAGIC),
                        "%s lacks LLVM wrapper magic" % scenario)
        proc2, out2 = run_probe(self, scenario)
        self.assertEqual(proc2.returncode, 0)
        self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                         "%s emission not deterministic" % scenario)
        return out

    def test_all_scenarios_lower_deterministically(self) -> None:
        for scenario in LOWER_SCENARIOS:
            self.check_lowers_and_deterministic(scenario)

    def test_emission_verifies(self) -> None:
        bcanalyzer = llvm_tool("llvm-bcanalyzer")
        opt = llvm_tool("opt")
        if bcanalyzer is None or opt is None:
            raise unittest.SkipTest("llvm-bcanalyzer/opt missing")
        for scenario in LOWER_SCENARIOS:
            _, out = run_probe(self, scenario)
            bc = out / "main.bc"
            ana = run_capture([bcanalyzer, str(bc)], RUN_TIMEOUT)
            self.assertEqual(ana.returncode, 0,
                             "%s rejected by llvm-bcanalyzer:\n%s"
                             % (scenario, (ana.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))
            ver = run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0,
                             "%s rejected by opt verify:\n%s"
                             % (scenario, (ver.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:]))

    def test_emission_survives_llvm_as_roundtrip(self) -> None:
        llvmas = llvm_tool("llvm-as")
        if llvmas is None:
            raise unittest.SkipTest("llvm-as missing")
        for scenario in LOWER_SCENARIOS:
            _, out = run_probe(self, scenario)
            text = disassemble(self, out / "main.bc")
            ll = out / "roundtrip.ll"
            ll.write_text(text, encoding="utf-8")
            rebc = out / "roundtrip.bc"
            proc = run_capture([llvmas, str(ll), "-o", str(rebc)],
                               RUN_TIMEOUT)
            self.assertEqual(
                proc.returncode, 0,
                "%s rejected by llvm-as:\n%s"
                % (scenario, (proc.stderr or b"").decode(
                    "utf-8", "replace")[-2000:]))
            self.assertTrue(rebc.is_file())

    def test_disassembly_carries_exact_atomics(self) -> None:
        dis = llvm_tool("llvm-dis")
        if dis is None:
            raise unittest.SkipTest("llvm-dis missing")
        for scenario, pins in DIS_PINS.items():
            _, out = run_probe(self, scenario)
            text = disassemble(self, out / "main.bc")
            # Capability-carrying scenario functions take the cap
            # pointer plus the int lane; match the header by name
            # only so attribute spellings cannot desync the pin.
            tag_re = re.compile(
                r"define internal fastcc i64 "
                r"@mstg\.Test\.Main\.main\(")
            head = tag_re.search(text)
            self.assertIsNotNone(head,
                                 "%s lacks scenario function" % scenario)
            main_text = text[head.end():].split(  # type: ignore[union-attr]
                "define i32 @main()", 1)[0]
            for pin in pins:
                self.assertIsNotNone(
                    re.search(pin, main_text),
                    "%s @main lacks exact lane %r; @main body:\n%s"
                    % (scenario, pin, main_text[-3000:]))
            if scenario != "atomicwrite":
                self.assertNotIn(
                    "store atomic", main_text,
                    "%s must not emit an atomic store" % scenario)
            else:
                self.assertNotIn(
                    "atomicrmw", main_text,
                    "atomicwrite must not emit a read-modify-write")

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            raise unittest.SkipTest("llc/clang missing for the link/run leg")
        for scenario in EXEC_SCENARIOS:
            _, out = run_probe(self, scenario)
            target_rc, _ = link_and_run_exit(
                self, out / "main.bc", out, scenario)
            oracle_rc = run_native_oracle_exit(self, scenario, out)
            _, want = ORACLES[scenario]
            self.assertEqual(oracle_rc, want,
                             "%s oracle exited %d, want %d"
                             % (scenario, oracle_rc, want))
            self.assertEqual(target_rc, oracle_rc,
                             "%s exit %d differs from native %d"
                             % (scenario, target_rc, oracle_rc))

    def test_real_sources_lower_and_verify(self) -> None:
        # Genuine ``.hs -> MSTG -> LLVM`` leg: the real pinned
        # frontend produces the document (proving the six new primop
        # spellings occur in real output), the real lowerer lowers
        # it, and the external tools verify it where installed.
        if frontend_bin() is None:
            raise unittest.SkipTest(
                "ghc-jvm-frontend missing for the real leg")
        _, work = ensure_probe(self)
        workpath = Path(work)
        doc = frontend_jstg(self, REAL_FETCH_SRC, workpath, "realfetch")
        text = doc.read_text(encoding="utf-8")
        for prim in ("fetchSubIntArray#", "fetchOrIntArray#",
                     "fetchAndIntArray#", "fetchXorIntArray#",
                     "fetchNandIntArray#", "atomicWriteIntArray#"):
            self.assertIn(prim, text, "real doc lacks %s" % prim)
        proc, out = run_lowerfile(self, doc, "realfetch")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "real doc must lower, got:\n%s" % err[-2000:])
        bc = out / "main.bc"
        self.assertTrue(bc.is_file())
        first = bc.read_bytes()
        self.assertTrue(first.startswith(BC_MAGIC),
                        "realfetch lacks LLVM wrapper magic")
        proc2, out2 = run_lowerfile(self, doc, "realfetch")
        self.assertEqual(proc2.returncode, 0)
        self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                         "realfetch emission not deterministic")
        bcanalyzer = llvm_tool("llvm-bcanalyzer")
        opt = llvm_tool("opt")
        if bcanalyzer is not None and opt is not None:
            ana = run_capture([bcanalyzer, str(bc)], RUN_TIMEOUT)
            self.assertEqual(ana.returncode, 0,
                             "realfetch rejected by llvm-bcanalyzer:\n%s"
                             % (ana.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:])
            ver = run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT)
            self.assertEqual(ver.returncode, 0,
                             "realfetch rejected by opt verify:\n%s"
                             % (ver.stderr or b"").decode(
                                 "utf-8", "replace")[-2000:])

    def test_fetch_additions_have_no_special_casing(self) -> None:
        # INV-QUAL-006: the fetch lowering must be 100%
        # general-purpose -- no benchmark, program, symbol, or
        # constant special-casing may ride along with it. Check every
        # added line of the fix commit (or the uncommitted diff) for
        # whole-word benchmark/program names.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        text = LOWERER.read_text(encoding="utf-8")
        if MARKER not in text:
            raise unittest.SkipTest("fetch marker not in tree")
        proc = run_capture(
            ["git", "log", "--format=%H", "-S", MARKER, "--",
             "native-hs/llvm/MstgToLlvmBitcode.hs"],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "git log -S failed")
        lines = [ln for ln in
                 (proc.stdout or b"").decode("utf-8", "replace").splitlines()
                 if ln.strip()]
        if lines:
            fixc = lines[-1].split()[0]
            proc = run_capture(
                ["git", "show", "--format=", "--unified=0", fixc, "--",
                 "native-hs/llvm/MstgToLlvmBitcode.hs"],
                120, cwd=ROOT)
            self.assertEqual(proc.returncode, 0, "git show failed")
        else:
            proc = run_capture(
                ["git", "diff", "--unified=0", "--",
                 "native-hs/llvm/MstgToLlvmBitcode.hs"],
                120, cwd=ROOT)
            self.assertEqual(proc.returncode, 0, "git diff failed")
        added = [ln[1:] for ln in
                 (proc.stdout or b"").decode("utf-8", "replace").splitlines()
                 if ln.startswith("+") and not ln.startswith("+++")]
        self.assertTrue(added, "no added lines found for the fetch fix")
        banned = re.compile(
            r"\b(fib|tak|queens|collatz|sieve|mandel|spectral|nofib|"
            r"bernoulli|cryptarithm|fannkuch|whetstone|nqueens|"
            r"atomic-primops-cas|json-parse-render|stm-contended-bank|"
            r"thread-enumerate)\b")
        hits = [ln for ln in added if banned.search(ln)]
        self.assertEqual(hits, [],
                         "fetch additions must not name benchmarks:\n%s"
                         % "\n".join(hits[:10]))


class FetchNegativeTest(unittest.TestCase):
    """Malformed atomic fetch programs fail closed, deterministically."""

    def check_refusal(self, scenario: str, needle: str,
                      repeat: bool = False) -> None:
        proc, _ = run_probe(self, scenario)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 1,
                         "%s must refuse, got rc=%d:\n%s"
                         % (scenario, proc.returncode, err[-2000:]))
        self.assertIn(needle, err,
                      "%s refusal must name the cause:\n%s" % (scenario, err))
        if repeat:
            proc2, _ = run_probe(self, scenario)
            err2 = (proc2.stderr or b"").decode("utf-8", "replace")
            self.assertEqual(proc2.returncode, 1)
            self.assertEqual(err, err2, "%s refusal not deterministic"
                             % scenario)

    def test_fetch_arity_refuses(self) -> None:
        self.check_refusal("badfetch_arity",
                           "fetchSubIntArray# needs 4 args", repeat=True)

    def test_fetch_results_refuse(self) -> None:
        self.check_refusal("badfetch_results",
                           "fetchOrIntArray# needs one result rep",
                           repeat=True)

    def test_fetch_width_refuses(self) -> None:
        self.check_refusal("badfetch_width",
                           "fetchXorIntArray# needs a word result rep",
                           repeat=True)

    def test_write_arity_refuses(self) -> None:
        self.check_refusal("badwrite_arity",
                           "atomicWriteIntArray# needs 4 args", repeat=True)

    def test_write_results_refuse(self) -> None:
        self.check_refusal("badwrite_results",
                           "atomicWriteIntArray# needs no result rep",
                           repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        # fetchMaxIntArray# has no such primop in the pinned GHC: it
        # must keep refusing loudly, never silently approximated.
        self.check_refusal("unknownfetch",
                           "unsupported primop: fetchMaxIntArray#",
                           repeat=True)

    def test_unknown_scenario_refuses(self) -> None:
        binary, work = ensure_probe(self)
        out = Path(work) / "unknown-scenario"
        out.mkdir(exist_ok=True)
        proc = run_capture([binary, "nope", str(out)], RUN_TIMEOUT)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 2,
                         "unknown scenario must refuse:\n%s" % err[-2000:])
        self.assertIn("unknown scenario", err)


if __name__ == "__main__":
    unittest.main()


