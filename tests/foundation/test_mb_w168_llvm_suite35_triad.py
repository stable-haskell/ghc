# SPDX-License-Identifier: Apache-2.0
"""P0 mstg-multibackend triad: LLVM full-word Addr# atomics (w168).

Defect (fixed in this slice, owned files ``native-hs/llvm/`` only):
every full-word address atomic (``atomicReadWordAddr#``,
``atomicWriteWordAddr#``, ``atomicCasWordAddr#``,
``atomicExchangeWordAddr#`` and
``fetch{Add,Sub,And,Nand,Or,Xor}WordAddr#``) refused outright at the
``lowerPrimop`` catch-all, so no real ``.hs -> MSTG -> LLVM`` document
threading the GHC 9.14 ``*WordAddr#`` family could lower. The pinned
GHC 9.14 ships all ten spellings (a probe module applying each one
typechecks) and the pinned frontend emits them verbatim
(``result_reps ["word"]`` for the value lanes over ``[addr, void#]``
or ``[addr, word, void#]``, ``result_reps []`` for the atomic write,
four arguments for ``atomicCasWordAddr#``). The sub-word
``atomicCasWord8Addr#`` is a real primop and stays refused: it is a
different family.

Fix (same owned files): the address is the slot (no byte-array header,
no index). The read emits one sequentially consistent ``load atomic``,
the write one ``store atomic``, compare-exchange one strong
``cmpxchg`` returning the predecessor word, and exchange plus each
fetch lane one ``atomicrmw`` of the matching opcode through
``fetchAddrRMW``. All four instruction kinds are already verified by
the bitcode writer. A non-pointer address or a non-word result refuses
loudly. Anchored by Note [Atomic Address Words].

Triad layout (INV-QUAL-007), all on self-authored in-memory JSTG
fixtures (never the canonical kernels, INV-TEST-004):

* regression: the ten probes refuse on the pre-fix tree with
  ``unsupported primop:`` and lower post-fix; a live prefix probe
  built from the parent lowerer observes the genuine pre-fix
  refusals, and the parent-commit check pins that the pre-fix source
  lacked every new dispatch case. The same prefix probe lowers a
  default-only ``Addr#`` case (no new primop) and its disassembly
  contains ``switch ptr``; the post-fix body does not;
* positive (+): twelve valid programs (six fetch lanes, exchange,
  the atomic read, the atomic write, a successful CAS, a missed
  CAS, and a default-only ``Addr#`` ``PrimAlt`` that only reads the
  word back) lower deterministically, pass ``llvm-bcanalyzer`` and
  ``opt -passes=verify`` plus the ``llvm-as`` roundtrip, carry the
  exact atomic instruction in ``llvm-dis`` output, and run
  differentially against pinned native GHC oracles; one real ``.hs``
  leg (genuine ``.hs -> MSTG -> LLVM`` through the pinned frontend
  threading all ten spellings) lowers deterministically and verifies;
  the address case lowers to ``br``, never ``switch ptr``;
* negative (-): fetch arity/result-count/width failures, a
  non-pointer address, atomic-write arity/result failures, CAS arity,
  a literal arm on an ``Addr#`` ``PrimAlt``, the real-but-unlowered
  ``atomicCasWord8Addr#``, a genuinely absent spelling
  (``fetchMaxWordAddr#``), and an unknown probe scenario all fail
  closed deterministically.

Pre-fix observations (the parent lowerer has no ``*WordAddr#``
dispatch, so every probe takes the catch-all)::

    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: atomicReadWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: atomicWriteWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: atomicCasWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: atomicExchangeWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchAddWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchSubWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchAndWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchNandWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchOrWordAddr#
    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: fetchXorWordAddr#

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

MARKER = '"atomicReadWordAddr#" -> atomicReadWordAddr'
OLD_REFUSAL_UNSUPPORTED = "MstgToLlvmBitcode: unsupported primop: "

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
DEFAULT_FE_BIN = (
    "/nix/store/l26qm2ls6ckmcpgzmxq9k4ddswa041qa"
    "-ghc-jvm-frontend-0.1/bin/ghc-jvm-frontend"
)

NEW_DISPATCH = (
    '"atomicReadWordAddr#" -> atomicReadWordAddr',
    '"atomicWriteWordAddr#" -> atomicWriteWordAddr',
    '"atomicCasWordAddr#" -> atomicCasWordAddr',
    '"atomicExchangeWordAddr#" -> atomicExchangeWordAddr',
    '"fetchAddWordAddr#" -> fetchAddWordAddr',
    '"fetchSubWordAddr#" -> fetchSubWordAddr',
    '"fetchAndWordAddr#" -> fetchAndWordAddr',
    '"fetchNandWordAddr#" -> fetchNandWordAddr',
    '"fetchOrWordAddr#" -> fetchOrWordAddr',
    '"fetchXorWordAddr#" -> fetchXorWordAddr',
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

wordRep, word8Rep, addrRep, unliftedRep :: AstRep
wordRep = AstRep "word"
word8Rep = AstRep "word8"
addrRep = AstRep "addr"
unliftedRep = AstRep "unlifted"

localIdent :: Integer -> String -> AstIdent
localIdent ord name =
  AstIdent BindingEntity Nothing Nothing "" name Nothing (Just ord)

topBinder :: String -> String -> AstBinder
topBinder modul name =
  AstBinder (AstIdent BindingEntity (Just "Test") (Just modul) "" name
    Nothing Nothing) [] Nothing

voidIdent :: AstIdent
voidIdent =
  AstIdent BindingEntity (Just "ghc-internal")
    (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

voidArg :: AstArg
voidArg = AstVar voidIdent

mkSoloIdent, unitZZIdent :: AstIdent
mkSoloIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
unitZZIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

litWord :: Integer -> AstArg
litWord n = AstLitArg (NumberLiteral "word" (show n))

caseUnboxed :: AstRep -> AstExpr -> Integer
            -> (AstArg -> AstExpr) -> AstExpr
caseUnboxed rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (MultiAlt 1) [AstAlt (DataAlt mkSoloIdent)
      [AstBinder d' [rep] Nothing] (k (AstVar d'))]
  where
    d = localIdent ord "ds"
    d' = localIdent (ord + 100) "val"

caseState0 :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseState0 scrut ord k =
  AstCase scrut (AstBinder d [] Nothing)
    (MultiAlt 0) [AstAlt (DataAlt unitZZIdent) [] (k voidArg)]
  where
    d = localIdent ord "s"

-- PrimAlt over a raw 'Addr#' (the pinned frontend's shape for
-- 'mutableByteArrayContents#'). The case binder is the address.
caseAddr :: AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseAddr scrut ord k =
  AstCase scrut (AstBinder d [addrRep] Nothing)
    (PrimAlt addrRep) [AstAlt DefaultAlt [] (k (AstVar d))]
  where
    d = localIdent ord "addr"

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

readWord :: AstArg -> AstExpr
readWord mba = AstOp (PrimOp "readWordArray#")
  [mba, litInt 0, voidArg] [wordRep] Nothing

contents :: AstArg -> AstExpr
contents mba = AstOp (PrimOp "mutableByteArrayContents#")
  [mba] [addrRep] Nothing

fetch :: String -> AstArg -> Integer -> AstExpr
fetch prim addr v = AstOp (PrimOp prim)
  [addr, litWord v, voidArg] [wordRep] Nothing

-- write seed, take the payload address, fetch operand, answer
-- old + current. The read-back is the plain word lane, so the only
-- atomic instruction in the function is the fetch itself.
fetchTrip :: String -> Integer -> Integer -> AstExpr
fetchTrip prim seed operand =
  caseUnboxed unliftedRep (newArr 8) 60 $ \mba ->
  caseState0 (writeInt mba seed) 61 $ \_ ->
  caseAddr (contents mba) 62 $ \addr ->
  caseUnboxed wordRep (fetch prim addr operand) 64 $ \old ->
  caseUnboxed wordRep (readWord mba) 66 $ \cur ->
  AstOp (PrimOp "plusWord#") [old, cur] [wordRep] Nothing

fetchaddBody :: AstExpr
fetchaddBody = fetchTrip "fetchAddWordAddr#" 7 8

fetchsubBody :: AstExpr
fetchsubBody = fetchTrip "fetchSubWordAddr#" 20 7

fetchandBody :: AstExpr
fetchandBody = fetchTrip "fetchAndWordAddr#" 12 10

fetchnandBody :: AstExpr
fetchnandBody = fetchTrip "fetchNandWordAddr#" 12 10

fetchorBody :: AstExpr
fetchorBody = fetchTrip "fetchOrWordAddr#" 12 10

fetchxorBody :: AstExpr
fetchxorBody = fetchTrip "fetchXorWordAddr#" 12 10

exchangeBody :: AstExpr
exchangeBody = fetchTrip "atomicExchangeWordAddr#" 20 7

atomicreadBody :: AstExpr
atomicreadBody =
  caseUnboxed unliftedRep (newArr 8) 60 $ \mba ->
  caseState0 (writeInt mba 17) 61 $ \_ ->
  caseAddr (contents mba) 62 $ \addr ->
  caseUnboxed wordRep (AstOp (PrimOp "atomicReadWordAddr#")
    [addr, voidArg] [wordRep] Nothing) 64 $ \cur ->
  AstOp (PrimOp "plusWord#") [cur, litWord 0] [wordRep] Nothing

atomicwriteBody :: AstExpr
atomicwriteBody =
  caseUnboxed unliftedRep (newArr 8) 60 $ \mba ->
  caseState0 (writeInt mba 5) 61 $ \_ ->
  caseAddr (contents mba) 62 $ \addr ->
  caseState0 (AstOp (PrimOp "atomicWriteWordAddr#")
    [addr, litWord 41, voidArg] [] Nothing) 64 $ \_ ->
  caseUnboxed wordRep (readWord mba) 66 $ \cur ->
  AstOp (PrimOp "plusWord#") [cur, litWord 0] [wordRep] Nothing

casTrip :: Integer -> Integer -> Integer -> AstExpr
casTrip seed expect new =
  caseUnboxed unliftedRep (newArr 8) 60 $ \mba ->
  caseState0 (writeInt mba seed) 61 $ \_ ->
  caseAddr (contents mba) 62 $ \addr ->
  caseUnboxed wordRep (AstOp (PrimOp "atomicCasWordAddr#")
    [addr, litWord expect, litWord new, voidArg] [wordRep] Nothing) 64 $ \old ->
  caseUnboxed wordRep (readWord mba) 66 $ \cur ->
  AstOp (PrimOp "plusWord#") [old, cur] [wordRep] Nothing

casBody :: AstExpr
casBody = casTrip 20 20 41

casmissBody :: AstExpr
casmissBody = casTrip 20 0 41

-- Default-only 'PrimAlt' over 'Addr#' (frontend shape) around primops
-- the parent lowerer already had. Post-fix this is one 'br'; pre-fix
-- it was an illegal 'switch ptr'.
addrbindBody :: AstExpr
addrbindBody =
  caseUnboxed unliftedRep (newArr 8) 60 $ \mba ->
  caseState0 (writeInt mba 17) 61 $ \_ ->
  caseAddr (contents mba) 62 $ \_ ->
  caseUnboxed wordRep (readWord mba) 66 $ \cur ->
  AstOp (PrimOp "plusWord#") [cur, litWord 0] [wordRep] Nothing

badAddrLitBody :: AstExpr
badAddrLitBody =
  caseUnboxed unliftedRep (newArr 8) 60 $ \mba ->
  AstCase (contents mba)
    (AstBinder (localIdent 70 "addr") [addrRep] Nothing)
    (PrimAlt addrRep)
    [ AstAlt (LitAlt (NumberLiteral "word" "0")) [] wordSum
    , AstAlt DefaultAlt [] wordSum
    ]
  where
    wordSum = AstOp (PrimOp "plusWord#")
      [litWord 1, litWord 2] [wordRep] Nothing

badfetchArityBody :: AstExpr
badfetchArityBody = AstOp (PrimOp "fetchAddWordAddr#")
  [litInt 0, voidArg] [wordRep] Nothing

badfetchResultsBody :: AstExpr
badfetchResultsBody = AstOp (PrimOp "fetchOrWordAddr#")
  [litInt 0, litWord 1, voidArg] [wordRep, wordRep] Nothing

badfetchWidthBody :: AstExpr
badfetchWidthBody = AstOp (PrimOp "fetchXorWordAddr#")
  [litInt 0, litWord 1, voidArg] [word8Rep] Nothing

badreadAddrBody :: AstExpr
badreadAddrBody = AstOp (PrimOp "atomicReadWordAddr#")
  [litInt 0, voidArg] [wordRep] Nothing

badwriteArityBody :: AstExpr
badwriteArityBody = AstOp (PrimOp "atomicWriteWordAddr#")
  [litInt 0, voidArg] [] Nothing

badwriteResultsBody :: AstExpr
badwriteResultsBody = AstOp (PrimOp "atomicWriteWordAddr#")
  [litInt 0, litWord 1, voidArg] [wordRep] Nothing

badcasArityBody :: AstExpr
badcasArityBody = AstOp (PrimOp "atomicCasWordAddr#")
  [litInt 0, litWord 1, voidArg] [wordRep] Nothing

-- Real GHC 9.14 primop, different family: must keep refusing.
subwordBody :: AstExpr
subwordBody = AstOp (PrimOp "atomicCasWord8Addr#")
  [litInt 0, litWord 1, litWord 2, voidArg] [word8Rep] Nothing

-- Verified absent from the pinned GHC.
unknownBody :: AstExpr
unknownBody = AstOp (PrimOp "fetchMaxWordAddr#")
  [litInt 0, litWord 1, voidArg] [wordRep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "fetchadd" -> Just (mkMainDoc [wordRep] fetchaddBody)
  "fetchsub" -> Just (mkMainDoc [wordRep] fetchsubBody)
  "fetchand" -> Just (mkMainDoc [wordRep] fetchandBody)
  "fetchnand" -> Just (mkMainDoc [wordRep] fetchnandBody)
  "fetchor" -> Just (mkMainDoc [wordRep] fetchorBody)
  "fetchxor" -> Just (mkMainDoc [wordRep] fetchxorBody)
  "exchange" -> Just (mkMainDoc [wordRep] exchangeBody)
  "atomicread" -> Just (mkMainDoc [wordRep] atomicreadBody)
  "atomicwrite" -> Just (mkMainDoc [wordRep] atomicwriteBody)
  "cas" -> Just (mkMainDoc [wordRep] casBody)
  "casmiss" -> Just (mkMainDoc [wordRep] casmissBody)
  "addrbind" -> Just (mkMainDoc [wordRep] addrbindBody)
  "badaddr_lit" -> Just (mkMainDoc [wordRep] badAddrLitBody)
  "badfetch_arity" -> Just (mkMainDoc [wordRep] badfetchArityBody)
  "badfetch_results" -> Just (mkMainDoc [wordRep] badfetchResultsBody)
  "badfetch_width" -> Just (mkMainDoc [word8Rep] badfetchWidthBody)
  "badread_addr" -> Just (mkMainDoc [wordRep] badreadAddrBody)
  "badwrite_arity" -> Just (mkMainDoc [] badwriteArityBody)
  "badwrite_results" -> Just (mkMainDoc [wordRep] badwriteResultsBody)
  "badcas_arity" -> Just (mkMainDoc [wordRep] badcasArityBody)
  "subword" -> Just (mkMainDoc [word8Rep] subwordBody)
  "unknownfetch" -> Just (mkMainDoc [wordRep] unknownBody)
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


REAL_ADDR_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibAddr (runAddr) where
import GHC.Exts
{-# NOINLINE runAddr #-}
runAddr :: MutableByteArray# RealWorld -> State# RealWorld
        -> (# State# RealWorld, Word# #)
runAddr arr# s0 =
  case mutableByteArrayContents# arr# of
    addr# -> case atomicWriteWordAddr# addr# 41## s0 of
      s1 -> case fetchAddWordAddr# addr# 7## s1 of
        (# s2, a# #) -> case fetchSubWordAddr# addr# 3## s2 of
          (# s3, b# #) -> case fetchAndWordAddr# addr# 15## s3 of
            (# s4, c# #) -> case fetchNandWordAddr# addr# 3## s4 of
              (# s5, d# #) -> case fetchOrWordAddr# addr# 9## s5 of
                (# s6, e# #) -> case fetchXorWordAddr# addr# 13## s6 of
                  (# s7, f# #) -> case atomicExchangeWordAddr# addr# 1## s7 of
                    (# s8, g# #) -> case atomicReadWordAddr# addr# s8 of
                      (# s9, h# #) -> case atomicCasWordAddr# addr# h# 2## s9 of
                        (# s10, i# #) ->
                          (# s10
                          , a# `plusWord#` b# `plusWord#` c# `plusWord#` d#
                              `plusWord#` e# `plusWord#` f# `plusWord#` g#
                              `plusWord#` h# `plusWord#` i# #)
"""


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
      s2 -> case mutableByteArrayContents# arr# of
        addr# -> case @PRIM@ addr# @OPERAND@## s2 of
          (# s3, old# #) -> case readWordArray# arr# 0# s3 of
            (# s4, cur# #) -> (# s4, I# (word2Int# (plusWord# old# cur#)) #)
  exitWith (ExitFailure v)
"""

ORACLE_READ_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Internal.IO (IO (..))
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  v <- IO $ \s0 -> case newByteArray# 8# s0 of
    (# s1, arr# #) -> case writeIntArray# arr# 0# 17# s1 of
      s2 -> case mutableByteArrayContents# arr# of
        addr# -> case atomicReadWordAddr# addr# s2 of
          (# s3, cur# #) -> (# s3, I# (word2Int# (plusWord# cur# 0##)) #)
  exitWith (ExitFailure v)
"""

ORACLE_WRITE_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Internal.IO (IO (..))
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  v <- IO $ \s0 -> case newByteArray# 8# s0 of
    (# s1, arr# #) -> case writeIntArray# arr# 0# 5# s1 of
      s2 -> case mutableByteArrayContents# arr# of
        addr# -> case atomicWriteWordAddr# addr# 41## s2 of
          s3 -> case readWordArray# arr# 0# s3 of
            (# s4, cur# #) -> (# s4, I# (word2Int# (plusWord# cur# 0##)) #)
  exitWith (ExitFailure v)
"""

ORACLE_ADDRBIND_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Internal.IO (IO (..))
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  v <- IO $ \s0 -> case newByteArray# 8# s0 of
    (# s1, arr# #) -> case writeIntArray# arr# 0# 17# s1 of
      s2 -> case mutableByteArrayContents# arr# of
        _ -> case readWordArray# arr# 0# s2 of
          (# s3, cur# #) -> (# s3, I# (word2Int# (plusWord# cur# 0##)) #)
  exitWith (ExitFailure v)
"""

ORACLE_CAS_TMPL = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Exts
import GHC.Internal.IO (IO (..))
import System.Exit (ExitCode (..), exitWith)
main :: IO ()
main = do
  v <- IO $ \s0 -> case newByteArray# 8# s0 of
    (# s1, arr# #) -> case writeIntArray# arr# 0# @SEED@# s1 of
      s2 -> case mutableByteArrayContents# arr# of
        addr# -> case atomicCasWordAddr# addr# @EXPECT@## @NEW@## s2 of
          (# s3, old# #) -> case readWordArray# arr# 0# s3 of
            (# s4, cur# #) -> (# s4, I# (word2Int# (plusWord# old# cur#)) #)
  exitWith (ExitFailure v)
"""


def _oracle_src(prim: str, seed: int, operand: int) -> str:
    return (ORACLE_TMPL
            .replace("@PRIM@", prim)
            .replace("@SEED@", str(seed))
            .replace("@OPERAND@", str(operand)))


def _cas_src(seed: int, expect: int, new: int) -> str:
    return (ORACLE_CAS_TMPL
            .replace("@SEED@", str(seed))
            .replace("@EXPECT@", str(expect))
            .replace("@NEW@", str(new)))


ORACLES = {
    "fetchadd": (_oracle_src("fetchAddWordAddr#", 7, 8), 22),
    "fetchsub": (_oracle_src("fetchSubWordAddr#", 20, 7), 33),
    "fetchand": (_oracle_src("fetchAndWordAddr#", 12, 10), 20),
    "fetchnand": (_oracle_src("fetchNandWordAddr#", 12, 10), 3),
    "fetchor": (_oracle_src("fetchOrWordAddr#", 12, 10), 26),
    "fetchxor": (_oracle_src("fetchXorWordAddr#", 12, 10), 18),
    "exchange": (_oracle_src("atomicExchangeWordAddr#", 20, 7), 27),
    "atomicread": (ORACLE_READ_SRC, 17),
    "atomicwrite": (ORACLE_WRITE_SRC, 41),
    "cas": (_cas_src(20, 20, 41), 61),
    "casmiss": (_cas_src(20, 0, 41), 40),
    "addrbind": (ORACLE_ADDRBIND_SRC, 17),
}

EXEC_SCENARIOS = (
    "fetchadd", "fetchsub", "fetchand", "fetchnand", "fetchor", "fetchxor",
    "exchange", "atomicread", "atomicwrite", "cas", "casmiss", "addrbind",
)
LOWER_SCENARIOS = EXEC_SCENARIOS

# Exact-instruction pins, scoped to ``@mstg.Test.Main.main`` so runtime
# helpers cannot satisfy them. Fetch and exchange carry one
# ``atomicrmw`` opcode and no other atomic kind. The read is a pure
# ``load atomic``. The write is one ``store atomic``. Both CAS
# programs carry one ``cmpxchg``.
DIS_PINS = {
    "fetchadd": (r"atomicrmw add ",),
    "fetchsub": (r"atomicrmw sub ",),
    "fetchand": (r"atomicrmw and ",),
    "fetchnand": (r"atomicrmw nand ",),
    "fetchor": (r"atomicrmw or ",),
    "fetchxor": (r"atomicrmw xor ",),
    "exchange": (r"atomicrmw xchg ",),
    "atomicread": (r"load atomic i64",),
    "atomicwrite": (r"store atomic i64 41,",),
    "cas": (r"cmpxchg ",),
    "casmiss": (r"cmpxchg ",),
}

_RMW = ("fetchadd", "fetchsub", "fetchand", "fetchnand", "fetchor",
        "fetchxor", "exchange")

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
    work = tempfile.mkdtemp(prefix="mb-w168-addr-")
    src = Path(work) / "Probe.hs"
    src.write_text(PROBE_SRC, encoding="utf-8")
    outdir = Path(work) / "build"
    outdir.mkdir()
    binary = Path(work) / "probe"
    proc = run_capture(
        [ghc, "-Wall", "-Werror", "-Wcompat",
         "-Wincomplete-uni-patterns", "-Wincomplete-record-updates",
         "-Widentities", "-Wredundant-constraints", "-j2",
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
    work = tempfile.mkdtemp(prefix="mb-w168-addr-prefix-")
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
    test.assertEqual(proc.returncode, 0, "cannot show pre-fix lowerer")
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
    """Parent commit before the address-atomic marker landed."""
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
    proc = run_capture([dis, str(bc), "-o", "-"], RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llvm-dis refused the module:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    return (proc.stdout or b"").decode("utf-8", "replace")


def main_body(text: str) -> str | None:
    tag_re = re.compile(
        r"define internal fastcc i64 @mstg\.Test\.Main\.main\(")
    head = tag_re.search(text)
    if head is None:
        return None
    return text[head.end():].split("define i32 @main()", 1)[0]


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


class AddrAtomicRegressionTest(unittest.TestCase):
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
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        binary, work = ensure_prefix_probe(self)
        workpath = Path(work)
        needles = {
            "atomicread": "unsupported primop: atomicReadWordAddr#",
            "atomicwrite": "unsupported primop: atomicWriteWordAddr#",
            "cas": "unsupported primop: atomicCasWordAddr#",
            "exchange": "unsupported primop: atomicExchangeWordAddr#",
            "fetchadd": "unsupported primop: fetchAddWordAddr#",
            "fetchsub": "unsupported primop: fetchSubWordAddr#",
            "fetchand": "unsupported primop: fetchAndWordAddr#",
            "fetchnand": "unsupported primop: fetchNandWordAddr#",
            "fetchor": "unsupported primop: fetchOrWordAddr#",
            "fetchxor": "unsupported primop: fetchXorWordAddr#",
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

    def test_prefix_addr_case_was_switch_ptr(self) -> None:
        """Pre-fix default-only Addr# PrimAlt emitted an illegal switch."""
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        if llvm_tool("llvm-dis") is None:
            raise unittest.SkipTest("llvm-dis missing")
        binary, work = ensure_prefix_probe(self)
        proc = run_prefix_probe("addrbind", Path(work), binary)
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "parent must lower a default-only Addr# case:\n%s"
                         % err[-2000:])
        bc = Path(work) / "prefix-addrbind" / "main.bc"
        self.assertTrue(bc.is_file(), "prefix addrbind emitted no bitcode")
        text = disassemble(self, bc)
        body = main_body(text)
        self.assertIsNotNone(body, "prefix addrbind lacks scenario function")
        assert body is not None
        self.assertIn("switch ptr", body,
                      "pre-fix Addr# case must be the illegal switch:\n%s"
                      % body[-3000:])

    def test_pre_fix_tree_lacked_addr_atomic_lowering(self) -> None:
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        inside = run_capture(
            ["git", "rev-parse", "--is-inside-work-tree"], 60, cwd=ROOT)
        if (inside.returncode != 0 or (inside.stdout or b"").decode(
                "utf-8", "replace").strip() != "true"):
            raise unittest.SkipTest("not inside a git work tree")
        parent = marker_parent(self)
        if parent is None:
            proc, _ = run_probe(self, "fetchadd")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        for dispatch in NEW_DISPATCH:
            self.assertNotIn(dispatch, old,
                             "parent already dispatches " + dispatch)
        self.assertNotIn("fetchAddrRMW", old,
                         "parent already has the address fetch core")
        self.assertIn(OLD_REFUSAL_UNSUPPORTED, old,
                      "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        for dispatch in NEW_DISPATCH:
            self.assertIn(dispatch, new)
        self.assertIn("fetchAddrRMW", new)
        self.assertIn("ILoadAtomic", new)
        own = Path(__file__).read_text(encoding="utf-8")
        for needle in (
            "unsupported primop: atomicReadWordAddr#",
            "unsupported primop: atomicWriteWordAddr#",
            "unsupported primop: atomicCasWordAddr#",
            "unsupported primop: atomicExchangeWordAddr#",
            "unsupported primop: fetchAddWordAddr#",
            "unsupported primop: fetchSubWordAddr#",
            "unsupported primop: fetchAndWordAddr#",
            "unsupported primop: fetchNandWordAddr#",
            "unsupported primop: fetchOrWordAddr#",
            "unsupported primop: fetchXorWordAddr#",
        ):
            self.assertIn(needle, own)


class AddrAtomicPositiveTest(unittest.TestCase):
    """Valid address-atomic programs lower, verify, and run natively."""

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
            body = main_body(text)
            self.assertIsNotNone(body, "%s lacks scenario function" % scenario)
            assert body is not None
            for pin in pins:
                self.assertIsNotNone(
                    re.search(pin, body),
                    "%s @main lacks exact lane %r; @main body:\n%s"
                    % (scenario, pin, body[-3000:]))
            if scenario in _RMW:
                self.assertNotIn("store atomic", body,
                                 "%s must not emit an atomic store" % scenario)
                self.assertNotIn("load atomic", body,
                                 "%s must not emit an atomic load" % scenario)
                self.assertNotIn("cmpxchg", body,
                                 "%s must not emit a compare-exchange"
                                 % scenario)
            elif scenario == "atomicread":
                self.assertNotIn("atomicrmw", body,
                                 "atomicread must not emit a read-modify-write")
                self.assertNotIn("store atomic", body,
                                 "atomicread must not emit an atomic store")
                self.assertNotIn("cmpxchg", body,
                                 "atomicread must not emit a compare-exchange")
            elif scenario == "atomicwrite":
                self.assertNotIn("atomicrmw", body,
                                 "atomicwrite must not emit a read-modify-write")
                self.assertNotIn("load atomic", body,
                                 "atomicwrite must not emit an atomic load")
                self.assertNotIn("cmpxchg", body,
                                 "atomicwrite must not emit a compare-exchange")
            else:
                self.assertNotIn("atomicrmw", body,
                                 "%s must not emit a read-modify-write"
                                 % scenario)
                self.assertNotIn("store atomic", body,
                                 "%s must not emit an atomic store" % scenario)
                self.assertNotIn("load atomic", body,
                                 "%s must not emit an atomic load" % scenario)

    def test_addr_case_is_a_branch(self) -> None:
        """Default-only Addr# PrimAlt is one branch, not switch ptr."""
        dis = llvm_tool("llvm-dis")
        if dis is None:
            raise unittest.SkipTest("llvm-dis missing")
        _, out = run_probe(self, "addrbind")
        text = disassemble(self, out / "main.bc")
        body = main_body(text)
        self.assertIsNotNone(body, "addrbind lacks scenario function")
        assert body is not None
        self.assertNotIn("switch ptr", body,
                         "addrbind must not switch on a pointer:\n%s"
                         % body[-3000:])
        self.assertIn("br label", body,
                      "addrbind must branch to the default:\n%s"
                      % body[-3000:])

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
        if frontend_bin() is None:
            raise unittest.SkipTest(
                "ghc-jvm-frontend missing for the real leg")
        _, work = ensure_probe(self)
        workpath = Path(work)
        doc = frontend_jstg(self, REAL_ADDR_SRC, workpath, "realaddr")
        text = doc.read_text(encoding="utf-8")
        for prim in (
            "atomicReadWordAddr#", "atomicWriteWordAddr#",
            "atomicCasWordAddr#", "atomicExchangeWordAddr#",
            "fetchAddWordAddr#", "fetchSubWordAddr#",
            "fetchAndWordAddr#", "fetchNandWordAddr#",
            "fetchOrWordAddr#", "fetchXorWordAddr#",
        ):
            self.assertIn(prim, text, "real doc lacks %s" % prim)
        proc, out = run_lowerfile(self, doc, "realaddr")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "real doc must lower, got:\n%s" % err[-2000:])
        bc = out / "main.bc"
        self.assertTrue(bc.is_file())
        first = bc.read_bytes()
        self.assertTrue(first.startswith(BC_MAGIC),
                        "realaddr lacks LLVM wrapper magic")
        proc2, out2 = run_lowerfile(self, doc, "realaddr")
        self.assertEqual(proc2.returncode, 0)
        self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                         "realaddr emission not deterministic")
        bcanalyzer = llvm_tool("llvm-bcanalyzer")
        opt = llvm_tool("opt")
        if bcanalyzer is not None and opt is not None:
            ana = run_capture([bcanalyzer, str(bc)], RUN_TIMEOUT)
            self.assertEqual(
                ana.returncode, 0,
                "realaddr rejected by llvm-bcanalyzer:\n%s"
                % ((ana.stderr or b"").decode("utf-8", "replace")[-2000:]))
            ver = run_capture(
                [opt, "-passes=verify", "-disable-output", str(bc)],
                RUN_TIMEOUT)
            self.assertEqual(
                ver.returncode, 0,
                "realaddr rejected by opt verify:\n%s"
                % ((ver.stderr or b"").decode("utf-8", "replace")[-2000:]))

    def test_addr_additions_have_no_special_casing(self) -> None:
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        text = LOWERER.read_text(encoding="utf-8")
        if MARKER not in text:
            raise unittest.SkipTest("address-atomic marker not in tree")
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
        self.assertTrue(added, "no added lines found for the address-atomic fix")
        banned = re.compile(
            r"\b(fib|tak|queens|collatz|sieve|mandel|spectral|nofib|"
            r"bernoulli|cryptarithm|fannkuch|whetstone|nqueens|"
            r"atomic-primops-cas|json-parse-render|stm-contended-bank|"
            r"thread-enumerate)\b")
        hits = [ln for ln in added if banned.search(ln)]
        self.assertEqual(hits, [],
                         "address-atomic additions must not name benchmarks:\n%s"
                         % "\n".join(hits[:10]))


class AddrAtomicNegativeTest(unittest.TestCase):
    """Malformed address-atomic programs fail closed, deterministically."""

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
                           "fetchAddWordAddr# needs 3 args", repeat=True)

    def test_fetch_results_refuse(self) -> None:
        self.check_refusal("badfetch_results",
                           "fetchOrWordAddr# needs one result rep",
                           repeat=True)

    def test_fetch_width_refuses(self) -> None:
        self.check_refusal("badfetch_width",
                           "fetchXorWordAddr# needs a word result rep",
                           repeat=True)

    def test_read_non_pointer_refuses(self) -> None:
        self.check_refusal("badread_addr",
                           "atomicReadWordAddr# needs an address",
                           repeat=True)

    def test_write_arity_refuses(self) -> None:
        self.check_refusal("badwrite_arity",
                           "atomicWriteWordAddr# needs 3 args", repeat=True)

    def test_write_results_refuse(self) -> None:
        self.check_refusal("badwrite_results",
                           "atomicWriteWordAddr# needs no result rep",
                           repeat=True)

    def test_cas_arity_refuses(self) -> None:
        self.check_refusal("badcas_arity",
                           "atomicCasWordAddr# needs 4 args", repeat=True)

    def test_addr_literal_arm_refuses(self) -> None:
        self.check_refusal(
            "badaddr_lit",
            "non-integer PrimAlt cannot switch: TyPtr",
            repeat=True)

    def test_subword_address_cas_still_refuses(self) -> None:
        self.check_refusal("subword",
                           "unsupported primop: atomicCasWord8Addr#",
                           repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        self.check_refusal("unknownfetch",
                           "unsupported primop: fetchMaxWordAddr#",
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
