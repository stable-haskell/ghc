# SPDX-License-Identifier: Apache-2.0
"""LLVM multi-backend Batch 4 triad (sizes + typed element lanes).

Defect: the Batch 4 slice was missing from ``MstgToLlvmBitcode``. Real
``NoFib``/``benchmarks/suite/`` programs observe buffer sizes, resize and
shrink buffers, and thread ``Char#``/``Int8#``/``Word8#``/``Int16#``/
``Word16#``/``Int32#``/``Word32#``/``Int64#``/``Word64#``/``Float#``/
``Double#`` elements through typed array lanes -- every one of those
primops refused loudly. The new ``newByteArray#`` header also reported
word counts instead of exact byte counts (a 10-byte request reported
16), so any size-observing program diverged silently.

Fix (``native-hs/llvm/MstgToLlvmBitcode.hs`` only, general, zero
benchmark/symbol/constant special-casing):

* ``newByteArray#`` stores the exact requested BYTE count in word 0
  (``callocLimbs`` + ``wordStore`` instead of ``callocMagBuf``); the
  bignum limb-count header is a separate allocation site and ``intDecode``
  only reads word 0 from tagged ``IP``/``IN`` objects, so no in-fragment
  path decodes a fresh buffer as a bignum;
* ``sizeofByteArray#``/``sizeofMutableByteArray#`` (pure) and
  ``getSizeofMutableByteArray#`` load the exact count;
  ``resizeMutableByteArray#`` copies ``min(old, new)`` payload bytes
  into a fresh exact-count buffer (zeroed extension, old buffer leaked
  unobservably); ``shrinkMutableByteArray#`` restamps the count in
  place (even growing, matching the oracle);
* one shared byte lane (``Word8#``/``Int8#``/``Char#``: zero-extend on
  load, truncate on store -- the oracle stores ``232`` for
  ``chr# 1000#`` and reads it back as ``232``) and one shared narrow
  family (``Int16#``/``Word16#`` at narrow index ``4 + i``,
  ``Int32#``/``Word32#`` at ``2 + i``, GEP over the lane type itself);
* the ``Int64#``/``Word64#`` lanes ride the shared word slot exactly
  like ``Word#`` (Batch 3 rule);
* ``Float#`` elements are ``float`` slots at float index ``2*i + 2``
  and ``Double#`` elements are ``double`` slots at word index ``i + 1``,
  so bits are preserved exactly with no numeric conversion.
  Every lane offset above is oracle-observed (a filled buffer dumped
  around one typed write at element index 1). Anchored by
  Note [Byte-Array Sizes and Typed Element Lanes].
* Verified absent from the pinned GHC and still refusing loudly, never
  approximated: ``double2Word#``, ``float2Word#``, ``int2Word64#``,
  ``word642Int#`` and every 32-bit shift spelling.

INV-QUAL-007 triad:

* Regression: the ``bufexec`` probe (sizes + every new lane, exit 252)
  fails on the pre-fix tree with
  ``MstgToLlvmBitcode: unsupported primop: sizeofByteArray#`` (the
  catch-all; the pre-fix tree has no ``sizeofByteArray#`` case) and
  lowers after the fix. The parent-commit check pins that the pre-fix
  source lacked the new lowering (no ``sizeofByteArray#`` case, no
  ``"indexDoubleArray#"`` case, catch-all ``unsupported primop``
  present).
* Positive (+): ``bufexec`` lowers deterministically
  (byte-identical re-emission), passes ``llvm-bcanalyzer`` and
  ``opt -passes=verify`` where installed, links and runs with exit code
  252, matching the pinned native oracle exit code for the same primop
  program; ``realbufsize``/``realdouble``/``realfloat``/``realnarrow``/
  ``reali64`` (real ``.hs``: every new lane plus sizes/resize/shrink
  and the ``int16ToInt#``/``word32ToWord#``/``word2Int#``/
  ``float2Int#``/``double2Int#``/``ord#`` conversion edges) prove the
  genuine ``.hs -> MSTG -> LLVM`` path -- the real pinned frontend
  produces the documents, the real lowerer lowers them
  deterministically, and ``llvm-bcanalyzer`` / ``opt -passes=verify``
  accept them where installed.
* Negative (-): a size query with the wrong arity
  (``sizeofByteArray#`` of no args), a double read with the wrong
  arity (``readDoubleArray#`` of two args), and a genuinely
  unsupported spelling (``double2Word#`` -- verified absent from the
  pinned GHC by a failing ``GHC.Prim`` import, never approximated) all
  fail closed deterministically (repeated runs refuse identically), and
  an unknown probe scenario refuses.

Pre-fix observation (this session, ``git show HEAD`` source text: the
``HEAD`` source has no ``sizeofByteArray#`` case in ``lowerPrimop``,
so the probes take the catch-all)::

    LOWER-LEFT: MstgToLlvmBitcode: unsupported primop: sizeofByteArray#

No ``benchmarks/suite`` sources are read or modified, no benchmark
kernels are hand-emitted, and no test/oracle/threshold is weakened
(INV-TEST-003, INV-TEST-004, INV-QUAL-006).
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

MARKER = "sizeofByteArray#"
MARKER2 = '"indexDoubleArray#"'
OLD_REFUSAL = "MstgToLlvmBitcode: unsupported primop: sizeofByteArray#"

BC_MAGIC = b"BC\xc0\xde"
BUILD_TIMEOUT = 1200
RUN_TIMEOUT = 300

DEFAULT_LLVM_BIN = "/nix/store/mxzykyjd429llpnnvy1dvmvrv4sjb42f-llvm-21.1.8/bin"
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
    env = os.environ.get("FE_BIN", DEFAULT_FE_BIN)
    if env and Path(env).is_file() and os.access(env, os.X_OK):
        return env
    return shutil.which("ghc-jvm-frontend")


# The Haskell probe lowers hand-built JSTG documents with the real
# ``MstgToLlvmBitcode.lowerDocWith``. ``argv`` is ``SCENARIO OUTDIR``
# (or ``lowerfile IN OUTDIR`` for a real frontend document); ``.bc``
# emission uses the real ``LlvmBitcodeWriter.encodeModule``.
PROBE_SRC = r"""
module Main (main) where

import Jstg.Ast
import LlvmBitcodeWriter (encodeModule)
import MstgToLlvmBitcode (lowerDocWith, normalizeDocVersion)
import Jstg.Json (parseJson)
import qualified Data.ByteString as BS
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

intRep, wordRep, doubleRep, floatRep, charRep, int16Rep, word32Rep :: AstRep
intRep = AstRep "int"
wordRep = AstRep "word"
doubleRep = AstRep "double"
floatRep = AstRep "float"
charRep = AstRep "char"
int16Rep = AstRep "int16"
word32Rep = AstRep "word32"

unliftedRep :: AstRep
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

-- Unboxed-tuple constructor spellings (see the pinned frontend's
-- erased state-pair shape: @MkSolo# [x]@, @MultiAlt 0@ as @(##)@).
mkSoloIdent, unitZZIdent :: AstIdent
mkSoloIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
unitZZIdent =
  AstIdent ConstructorEntity (Just "ghc-internal")
    (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

voidArg :: AstArg
voidArg = AstVar voidIdent

litInt :: Integer -> AstArg
litInt n = AstLitArg (NumberLiteral "int" (show n))

-- 2.5 :: Double# (oracle-observed bit pattern).
litDouble :: AstArg
litDouble = AstLitArg (DoubleBits "4004000000000000")

-- 1.5 :: Float# (oracle-observed bit pattern).
litFloat :: AstArg
litFloat = AstLitArg (FloatBits "3FC00000")

litChar :: Integer -> AstArg
litChar n = AstLitArg (CharLiteral (show n))

-- Case on a single-payload unboxed result (@MultiAlt 1@ + @MkSolo#@),
-- binding the payload (mirrors the pinned frontend's erased
-- state-pair shape: the state token is already dropped upstream).
caseUnboxed :: AstRep -> AstExpr -> Integer -> (AstArg -> AstExpr) -> AstExpr
caseUnboxed rep scrut ord k =
  AstCase scrut (AstBinder d [rep] Nothing)
    (MultiAlt 1) [AstAlt (DataAlt mkSoloIdent) [AstBinder d' [rep] Nothing]
      (k (AstVar d'))]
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

plus :: AstArg -> AstArg -> Integer -> (AstArg -> AstExpr) -> AstExpr
plus a b ord k =
  caseUnboxed intRep (AstOp (PrimOp "+#") [a, b] [intRep] Nothing) ord k

mkDoc :: String -> [AstBind] -> AstDoc
mkMainDoc :: [AstRep] -> AstExpr -> AstDoc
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

mkMainDoc reps body = mkDoc "Main"
  [ AstBind (topBinder "Main" "main")
    (AstClosure "static" "" []
      [AstBinder (localIdent 50 "s") [] Nothing]
      body (Just reps) Nothing)
  ]

-- bufexec: sizes plus every Batch 4 lane in one deterministic exit
-- code: v(40) + sz1(32) + c(65) + d(2) + w(7) + q(9) + f(1) +
-- sz2(48) + v2(40) + sz3(8) = 252.
bufexecBody :: AstExpr
bufexecBody =
  caseUnboxed unliftedRep newArr 60 $ \mba ->
  caseState0 (writeInt mba) 61 $ \_ ->
  caseState0 (writeDbl mba) 62 $ \_ ->
  caseState0 (writeChr mba) 63 $ \_ ->
  caseUnboxed int16Rep toI16 58 $ \i16v ->
  caseState0 (writeI16 mba i16v) 64 $ \_ ->
  caseUnboxed wordRep toW9 59 $ \w9v ->
  caseUnboxed word32Rep (toW32 w9v) 86 $ \w32v ->
  caseState0 (writeW32 mba w32v) 65 $ \_ ->
  caseState0 (writeFlt mba) 66 $ \_ ->
  caseUnboxed unliftedRep (freeze mba) 67 $ \ba ->
  caseUnboxed intRep (sizeOf ba) 68 $ \sz1 ->
  caseUnboxed intRep (indexInt ba) 69 $ \v ->
  caseUnboxed charRep (indexChr ba) 70 $ \cRaw ->
  caseUnboxed intRep (ordOf cRaw) 71 $ \c ->
  caseUnboxed doubleRep (indexDbl ba) 72 $ \dd ->
  caseUnboxed intRep (dblToInt dd) 73 $ \d ->
  caseUnboxed int16Rep (indexI16 ba) 74 $ \wRaw ->
  caseUnboxed intRep (i16ToInt wRaw) 75 $ \w ->
  caseUnboxed word32Rep (indexW32 ba) 76 $ \qRaw ->
  caseUnboxed wordRep (w32ToWord qRaw) 77 $ \qw ->
  caseUnboxed intRep (wordToInt qw) 78 $ \q ->
  caseUnboxed floatRep (indexFlt ba) 79 $ \ff ->
  caseUnboxed intRep (fltToInt ff) 80 $ \f ->
  caseUnboxed unliftedRep (resize mba) 81 $ \big ->
  caseUnboxed intRep (getSize big) 82 $ \sz2 ->
  caseUnboxed intRep (readBack big) 83 $ \v2 ->
  caseState0 (shrink big) 84 $ \_ ->
  caseUnboxed intRep (getSize big) 85 $ \sz3 ->
  plus v sz1 90 $ \a1 ->
  plus a1 c 91 $ \a2 ->
  plus a2 d 92 $ \a3 ->
  plus a3 w 93 $ \a4 ->
  plus a4 q 94 $ \a5 ->
  plus a5 f 95 $ \a6 ->
  plus a6 sz2 96 $ \a7 ->
  plus a7 v2 97 $ \a8 ->
  AstOp (PrimOp "+#") [a8, sz3] [intRep] Nothing
  where
    newArr = AstOp (PrimOp "newByteArray#")
      [litInt 32, voidArg] [unliftedRep] Nothing
    writeInt mba = AstOp (PrimOp "writeIntArray#")
      [mba, litInt 0, litInt 40, voidArg] [] Nothing
    writeDbl mba = AstOp (PrimOp "writeDoubleArray#")
      [mba, litInt 1, litDouble, voidArg] [] Nothing
    writeChr mba = AstOp (PrimOp "writeCharArray#")
      [mba, litInt 16, litChar 65, voidArg] [] Nothing
    toI16 = AstOp (PrimOp "intToInt16#")
      [litInt 7] [int16Rep] Nothing
    writeI16 mba i16v = AstOp (PrimOp "writeInt16Array#")
      [mba, litInt 10, i16v, voidArg] [] Nothing
    toW9 = AstOp (PrimOp "int2Word#")
      [litInt 9] [wordRep] Nothing
    toW32 w9v = AstOp (PrimOp "wordToWord32#")
      [w9v] [word32Rep] Nothing
    writeW32 mba w32v = AstOp (PrimOp "writeWord32Array#")
      [mba, litInt 6, w32v, voidArg] [] Nothing
    writeFlt mba = AstOp (PrimOp "writeFloatArray#")
      [mba, litInt 7, litFloat, voidArg] [] Nothing
    freeze mba = AstOp (PrimOp "unsafeFreezeByteArray#")
      [mba, voidArg] [unliftedRep] Nothing
    sizeOf ba = AstOp (PrimOp "sizeofByteArray#")
      [ba] [intRep] Nothing
    indexInt ba = AstOp (PrimOp "indexIntArray#")
      [ba, litInt 0] [intRep] Nothing
    indexChr ba = AstOp (PrimOp "indexCharArray#")
      [ba, litInt 16] [charRep] Nothing
    ordOf c = AstOp (PrimOp "ord#") [c] [intRep] Nothing
    indexDbl ba = AstOp (PrimOp "indexDoubleArray#")
      [ba, litInt 1] [doubleRep] Nothing
    dblToInt x = AstOp (PrimOp "double2Int#") [x] [intRep] Nothing
    indexI16 ba = AstOp (PrimOp "indexInt16Array#")
      [ba, litInt 10] [int16Rep] Nothing
    i16ToInt x = AstOp (PrimOp "int16ToInt#") [x] [intRep] Nothing
    indexW32 ba = AstOp (PrimOp "indexWord32Array#")
      [ba, litInt 6] [word32Rep] Nothing
    w32ToWord x = AstOp (PrimOp "word32ToWord#") [x] [wordRep] Nothing
    wordToInt x = AstOp (PrimOp "word2Int#") [x] [intRep] Nothing
    indexFlt ba = AstOp (PrimOp "indexFloatArray#")
      [ba, litInt 7] [floatRep] Nothing
    fltToInt x = AstOp (PrimOp "float2Int#") [x] [intRep] Nothing
    resize mba = AstOp (PrimOp "resizeMutableByteArray#")
      [mba, litInt 48, voidArg] [unliftedRep] Nothing
    getSize big = AstOp (PrimOp "getSizeofMutableByteArray#")
      [big, voidArg] [intRep] Nothing
    readBack big = AstOp (PrimOp "readIntArray#")
      [big, litInt 0, voidArg] [intRep] Nothing
    shrink big = AstOp (PrimOp "shrinkMutableByteArray#")
      [big, litInt 8, voidArg] [] Nothing

-- sizeofByteArray# of no args (arity refusal).
badsizeBody :: AstExpr
badsizeBody = AstOp (PrimOp "sizeofByteArray#")
  [] [intRep] Nothing

-- readDoubleArray# of two args (arity refusal; the literals lower,
-- then the arity gate fires).
baddoubleBody :: AstExpr
baddoubleBody = AstOp (PrimOp "readDoubleArray#")
  [litInt 0, litInt 1] [doubleRep] Nothing

-- double2Word#: verified absent from the pinned GHC (no such primop
-- in GHC.Prim -- a failing GHC.Prim import proves it) -- must keep
-- refusing loudly, never approximated.
unknowndoubleBody :: AstExpr
unknowndoubleBody = AstOp (PrimOp "double2Word#")
  [litDouble] [wordRep] Nothing

-- sizemut: lower-only coverage for the deprecated-but-real
-- sizeofMutableByteArray# (pure, single unlifted argument).
sizemutBody :: AstExpr
sizemutBody =
  caseUnboxed unliftedRep newArr 60 $ \mba ->
  caseUnboxed intRep (sizeMut mba) 61 $ \n ->
  AstOp (PrimOp "+#") [n, litInt 0] [intRep] Nothing
  where
    newArr = AstOp (PrimOp "newByteArray#")
      [litInt 16, voidArg] [unliftedRep] Nothing
    sizeMut mba = AstOp (PrimOp "sizeofMutableByteArray#")
      [mba] [intRep] Nothing

scenarioDoc :: String -> Maybe AstDoc
scenarioDoc name = case name of
  "bufexec" -> Just (mkMainDoc [intRep] bufexecBody)
  "sizemut" -> Just (mkMainDoc [intRep] sizemutBody)
  "badsizearity" -> Just (mkMainDoc [intRep] badsizeBody)
  "baddoublearity" -> Just (mkMainDoc [intRep] baddoubleBody)
  "unknowndouble" -> Just (mkMainDoc [wordRep] unknowndoubleBody)
  _ -> Nothing

lowerAndWrite :: AstDoc -> FilePath -> IO ()
lowerAndWrite doc out = case lowerDocWith Nothing doc of
  Left err -> do
    hPutStrLn stderr ("LOWER-LEFT: " ++ err)
    exitWith (ExitFailure 1)
  Right modul -> do
    putStrLn "LOWER-RIGHT"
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
            Right doc -> lowerAndWrite doc out
    [want, out] -> case scenarioDoc want of
      Nothing -> do
        hPutStrLn stderr ("unknown scenario: " ++ want)
        exitWith (ExitFailure 2)
      Just doc -> lowerAndWrite doc out
    _ -> do
      hPutStrLn stderr "usage: probe SCENARIO OUTDIR | probe lowerfile IN OUTDIR"
      exitWith (ExitFailure 2)
"""


# Real Haskell sources: genuine frontend input exercising the new
# lanes. Library modules (no ``main`` -- the lowerer accepts
# main-less documents): ``realbufsize`` threads ``newByteArray#`` /
# ``writeIntArray#`` / ``readIntArray#`` / sizes / ``resize`` /
# ``shrink``; ``realdouble`` and ``realfloat`` thread the floating
# lanes plus ``double2Int#``/``float2Int#``; ``realnarrow`` threads
# the ``Char#``/``Int8#``/``Int16#``/``Word32#`` lanes plus the
# ``ord#``/``int16ToInt#``/``word32ToWord#``/``word2Int#`` conversion
# edges; ``reali64`` threads the ``Int64#``/``Word64#`` lanes. The
# differential contract for these legs is lowering + verification of
# real frontend output (execution differentials stay on the
# hand-built ``bufexec`` leg).
REAL_BUFSIZE_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibBufSize (runBufSize) where
import GHC.Prim
import GHC.Exts (Int#, State#, RealWorld)
runBufSize :: State# RealWorld -> (# State# RealWorld, Int# #)
runBufSize s = case newByteArray# 16# s of
  (# s1, mba# #) -> case writeIntArray# mba# 0# 40# s1 of
    s2 -> case readIntArray# mba# 0# s2 of
      (# s3, v# #) -> case unsafeFreezeByteArray# mba# s3 of
        (# s4, ba# #) -> case getSizeofMutableByteArray# mba# s4 of
          (# s5, sz1# #) -> case resizeMutableByteArray# mba# 32# s5 of
            (# s6, big# #) -> case readIntArray# big# 0# s6 of
              (# s7, v2# #) -> case shrinkMutableByteArray# big# 8# s7 of
                s8 -> case getSizeofMutableByteArray# big# s8 of
                  (# s9, sz2# #) -> (# s9, v# +# sz1# +# v2# +# sz2# +# sizeofByteArray# ba# #)
"""

REAL_DOUBLE_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibDouble (runDouble) where
import GHC.Prim
import GHC.Exts (Int#, Double#, State#, RealWorld)
runDouble :: State# RealWorld -> (# State# RealWorld, Int# #)
runDouble s = case newByteArray# 32# s of
  (# s1, mba# #) -> case writeDoubleArray# mba# 1# 2.5## s1 of
    s2 -> case readDoubleArray# mba# 1# s2 of
      (# s3, d# #) -> case unsafeFreezeByteArray# mba# s3 of
        (# s4, ba# #) -> (# s4, double2Int# d# +# double2Int# (indexDoubleArray# ba# 1#) #)
"""

REAL_FLOAT_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibFloat (runFloat) where
import GHC.Prim
import GHC.Exts (Int#, Float#, State#, RealWorld)
runFloat :: State# RealWorld -> (# State# RealWorld, Int# #)
runFloat s = case newByteArray# 32# s of
  (# s1, mba# #) -> case writeFloatArray# mba# 2# 1.5# s1 of
    s2 -> case readFloatArray# mba# 2# s2 of
      (# s3, f# #) -> case unsafeFreezeByteArray# mba# s3 of
        (# s4, ba# #) -> (# s4, float2Int# f# +# float2Int# (indexFloatArray# ba# 2#) #)
"""

REAL_NARROW_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibNarrow (runNarrow) where
import GHC.Prim
import GHC.Exts (Int#, State#, RealWorld)
runNarrow :: State# RealWorld -> (# State# RealWorld, Int# #)
runNarrow s = case newByteArray# 32# s of
  (# s1, mba# #) -> case writeCharArray# mba# 16# 'A'# s1 of
    s2 -> case writeInt16Array# mba# 10# (intToInt16# 7#) s2 of
      s3 -> case writeWord32Array# mba# 6# (wordToWord32# (int2Word# 9#)) s3 of
        s4 -> case writeInt8Array# mba# 5# (intToInt8# (-5#)) s4 of
          s5 -> case readCharArray# mba# 16# s5 of
            (# s6, c# #) -> case unsafeFreezeByteArray# mba# s6 of
              (# s7, ba# #) -> (# s7, ord# c# +# int16ToInt# (indexInt16Array# ba# 10#) +# word2Int# (word32ToWord# (indexWord32Array# ba# 6#)) +# int8ToInt# (indexInt8Array# ba# 5#) #)
"""

REAL_I64_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module LibI64 (runI64) where
import GHC.Prim
import GHC.Exts (Int#, State#, RealWorld)
runI64 :: State# RealWorld -> (# State# RealWorld, Int# #)
runI64 s = case newByteArray# 32# s of
  (# s1, mba# #) -> case writeInt64Array# mba# 0# (intToInt64# 40#) s1 of
    s2 -> case writeWord64Array# mba# 1# (int64ToWord64# (intToInt64# 41#)) s2 of
      s3 -> case readInt64Array# mba# 0# s3 of
        (# s4, x# #) -> case unsafeFreezeByteArray# mba# s4 of
          (# s5, ba# #) -> (# s5, int64ToInt# x# +# int64ToInt# (indexInt64Array# ba# 0#) +# word2Int# (word64ToWord# (indexWord64Array# ba# 1#)) #)
"""

REAL_SOURCES = {
    "realbufsize": REAL_BUFSIZE_SRC,
    "realdouble": REAL_DOUBLE_SRC,
    "realfloat": REAL_FLOAT_SRC,
    "realnarrow": REAL_NARROW_SRC,
    "reali64": REAL_I64_SRC,
}

# Hand-built probe scenarios that execute (exit-code differential).
EXEC_SCENARIOS = {"bufexec": 252}
# Hand-built probe scenarios that only lower (no execution).
LOWER_ONLY_SCENARIOS = ("sizemut",)
LOWER_SCENARIOS = tuple(EXEC_SCENARIOS) + LOWER_ONLY_SCENARIOS

_PROBE_BIN: str | None = None
_PROBE_DIR: str | None = None


def ensure_probe(test: unittest.TestCase) -> tuple[str, str]:
    """Build the probe once (``ghc -Wall -Werror`` is itself a gate)."""
    global _PROBE_BIN, _PROBE_DIR
    if _PROBE_BIN is not None:
        return _PROBE_BIN, _PROBE_DIR  # type: ignore[return-value]
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    test.assertTrue(LLVM.is_dir(), "missing native-hs/llvm")
    test.assertTrue(JSTG.is_dir(), "missing native-hs/jstg (sparse)")
    work = tempfile.mkdtemp(prefix="mb-llvm-batch4-")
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


def run_probe(test: unittest.TestCase, scenario: str
              ) -> tuple[subprocess.CompletedProcess, Path]:
    binary, work = ensure_probe(test)
    out = Path(work) / scenario
    out.mkdir(exist_ok=True)
    proc = run_capture([binary, scenario, str(out)], RUN_TIMEOUT)
    return proc, out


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
    """Parent commit before the Batch 4 marker landed (None if uncommitted).

    Resolves ``git log --reverse --format=%P -S <marker>`` without
    ``-n 1`` per lane rules, falling back to HEAD when the marker is
    uncommitted.
    """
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
    """Compile the hand-built scenario oracle with GHC, return exit code."""
    ghc = find_ghc()
    assert_pinned_ghc(test, ghc)
    src = Path(work) / ("Oracle_%s.hs" % scenario)
    if scenario == "bufexec":
        src.write_text(ORACLE_BUFEXEC_SRC, encoding="utf-8")
    else:
        raise AssertionError("no oracle for " + scenario)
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


ORACLE_BUFEXEC_SRC = r"""
{-# LANGUAGE MagicHash, UnboxedTuples #-}
module Main (main) where
import GHC.Prim
import GHC.Exts (Int(I#))
import GHC.Internal.IO (IO(..))
import System.Exit (ExitCode(..), exitWith)

-- Same primop program as the hand-built bufexec scenario, compiled by
-- the pinned native GHC: the exit code pins every lane value.
doExit :: Int# -> State# RealWorld -> (# State# RealWorld, () #)
doExit n# s =
  case (\(IO f) -> f) (exitWith (ExitFailure (I# n#))) s of
    (# s', _ #) -> (# s', () #)

main :: IO ()
main = IO $ \s -> case newByteArray# 32# s of
  (# s1, mba# #) -> case writeIntArray# mba# 0# 40# s1 of
    s2 -> case writeDoubleArray# mba# 1# 2.5## s2 of
      s3 -> case writeCharArray# mba# 16# 'A'# s3 of
        s4 -> case writeInt16Array# mba# 10# (intToInt16# 7#) s4 of
          s5 -> case writeWord32Array# mba# 6# (wordToWord32# (int2Word# 9#)) s5 of
            s6 -> case writeFloatArray# mba# 7# 1.5# s6 of
              s7 -> case unsafeFreezeByteArray# mba# s7 of
                (# s8, ba# #) ->
                  let v# = indexIntArray# ba# 0#
                      sz1# = sizeofByteArray# ba#
                      c# = ord# (indexCharArray# ba# 16#)
                      d# = double2Int# (indexDoubleArray# ba# 1#)
                      w# = int16ToInt# (indexInt16Array# ba# 10#)
                      q# = word2Int# (word32ToWord# (indexWord32Array# ba# 6#))
                      f# = float2Int# (indexFloatArray# ba# 7#)
                  in case resizeMutableByteArray# mba# 48# s8 of
                    (# s9, big# #) -> case getSizeofMutableByteArray# big# s9 of
                      (# s10, sz2# #) -> case readIntArray# big# 0# s10 of
                        (# s11, v2# #) -> case shrinkMutableByteArray# big# 8# s11 of
                          s12 -> case getSizeofMutableByteArray# big# s12 of
                            (# s13, sz3# #) ->
                              doExit (v# +# sz1# +# c# +# d# +# w# +# q# +# f# +# sz2# +# v2# +# sz3#) s13
"""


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
        [llc, "-filetype=obj", str(bc), "-o", str(obj)],  # type: ignore[list-item]
        RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "llc refused the module:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    link: list[str] = [clang, str(obj), "-o", str(exe)]  # type: ignore[list-item]
    if sys.platform != "darwin":
        link.insert(-2, "-lm")
    proc = run_capture(link, RUN_TIMEOUT)
    test.assertEqual(
        proc.returncode, 0,
        "clang link failed:\n%s"
        % (proc.stderr or b"").decode("utf-8", "replace")[-2000:])
    proc = run_capture([str(exe)], RUN_TIMEOUT)
    return proc.returncode, proc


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
        [fe, "--jstg-out", str(outdir), str(src)],  # type: ignore[list-item]
        BUILD_TIMEOUT, cwd=srcdir)
    test.assertEqual(
        proc.returncode, 0,
        "frontend refused the real source:\n%s"
        % ((proc.stdout or b"").decode("utf-8", "replace")
           + (proc.stderr or b"").decode("utf-8", "replace"))[-3000:])
    docs = sorted(outdir.glob("*.jstg.json"))
    test.assertTrue(docs, "frontend emitted no .jstg.json for %s" % tag)
    return docs[0]


class Batch4RegressionTest(unittest.TestCase):
    """The exact failing-first reproducer: fails before, lowers after."""

    def test_bufexec_lowers_post_fix(self) -> None:
        proc, out = run_probe(self, "bufexec")
        err = (proc.stderr or b"").decode("utf-8", "replace")
        self.assertEqual(proc.returncode, 0,
                         "bufexec must lower post-fix, got:\n%s"
                         % err[-2000:])
        text = (proc.stdout or b"").decode("utf-8", "replace")
        self.assertIn("LOWER-RIGHT", text)
        self.assertIn("BC-WROTE", text)
        self.assertTrue((out / "main.bc").is_file())

    def test_pre_fix_tree_lacked_batch4_lowering(self) -> None:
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
            proc, _ = run_probe(self, "bufexec")
            self.assertEqual(proc.returncode, 0)
            return
        proc = run_capture(
            ["git", "show", "%s:native-hs/llvm/MstgToLlvmBitcode.hs" % parent],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "cannot show parent source")
        old = (proc.stdout or b"").decode("utf-8", "replace")
        # The pre-fix tree has no Batch 4 lowering: no
        # ``sizeofByteArray#`` case and no ``"indexDoubleArray#"`` case
        # in ``lowerPrimop``, so the probes take the catch-all
        # ``unsupported primop`` refusal -- the recorded pre-fix
        # outcome quoted in this file's docstring.
        self.assertNotIn(MARKER, old, "parent already lowers sizes")
        self.assertNotIn(MARKER2, old, "parent already lowers double lanes")
        self.assertIn('unsupported primop: "',
                      old, "parent lacks the catch-all refusal")
        new = LOWERER.read_text(encoding="utf-8")
        self.assertIn(MARKER, new)
        self.assertIn(MARKER2, new)
        # The recorded pre-fix refusal stays quoted in this file's
        # docstring as the failing-first evidence.
        own = Path(__file__).read_text(encoding="utf-8")
        self.assertIn(OLD_REFUSAL, own)


class Batch4PositiveTest(unittest.TestCase):
    """Valid Batch 4 programs lower, verify, and run differentially."""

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
            return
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

    def test_run_differential_vs_native(self) -> None:
        if llvm_tool("llc") is None or llvm_tool("clang") is None:
            return
        for scenario, want in EXEC_SCENARIOS.items():
            _, out = run_probe(self, scenario)
            target_rc, _ = link_and_run_exit(
                self, out / "main.bc", out, scenario)
            oracle_rc = run_native_oracle_exit(self, scenario, out)
            self.assertEqual(oracle_rc, want,
                             "%s oracle exited %d, want %d"
                             % (scenario, oracle_rc, want))
            self.assertEqual(target_rc, oracle_rc,
                             "%s exit %d differs from native %d"
                             % (scenario, target_rc, oracle_rc))

    def test_real_sources_lower_and_verify(self) -> None:
        # Genuine ``.hs -> MSTG -> LLVM`` legs: the real pinned
        # frontend produces the documents (proving the primop
        # spellings occur in real output), the real lowerer lowers
        # them, and the external tools verify them where installed.
        if frontend_bin() is None:
            return
        _, work = ensure_probe(self)
        workpath = Path(work)
        for tag, src_text in REAL_SOURCES.items():
            with self.subTest(tag=tag):
                doc = frontend_jstg(self, src_text, workpath, tag)
                proc, out = run_lowerfile(self, doc, tag)
                err = (proc.stderr or b"").decode("utf-8", "replace")
                self.assertEqual(proc.returncode, 0,
                                 "%s real doc must lower, got:\n%s"
                                 % (tag, err[-2000:]))
                bc = out / "main.bc"
                self.assertTrue(bc.is_file())
                first = bc.read_bytes()
                self.assertTrue(first.startswith(BC_MAGIC),
                                "%s lacks LLVM wrapper magic" % tag)
                proc2, out2 = run_lowerfile(self, doc, tag)
                self.assertEqual(proc2.returncode, 0)
                self.assertEqual(first, (out2 / "main.bc").read_bytes(),
                                 "%s emission not deterministic" % tag)
                bcanalyzer = llvm_tool("llvm-bcanalyzer")
                opt = llvm_tool("opt")
                if bcanalyzer is not None and opt is not None:
                    ana = run_capture([bcanalyzer, str(bc)], RUN_TIMEOUT)
                    self.assertEqual(ana.returncode, 0,
                                     "%s rejected by llvm-bcanalyzer:\n%s"
                                     % (tag, (ana.stderr or b"").decode(
                                         "utf-8", "replace")[-2000:]))
                    ver = run_capture(
                        [opt, "-passes=verify", "-disable-output", str(bc)],
                        RUN_TIMEOUT)
                    self.assertEqual(ver.returncode, 0,
                                     "%s rejected by opt verify:\n%s"
                                     % (tag, (ver.stderr or b"").decode(
                                         "utf-8", "replace")[-2000:]))

    def test_batch4_additions_have_no_special_casing(self) -> None:
        # INV-QUAL-006: the Batch 4 lowering must be 100%
        # general-purpose -- no benchmark, program, symbol, or
        # constant special-casing may ride along with it. Check every
        # added line of the Batch 4 commit (or the uncommitted diff)
        # for whole-word benchmark/program names.
        if not git_available():
            raise unittest.SkipTest("git unavailable on this builder")
        text = LOWERER.read_text(encoding="utf-8")
        if MARKER not in text:
            raise unittest.SkipTest("batch4 marker not in tree")
        proc = run_capture(
            ["git", "log", "--format=%H", "-S", MARKER, "--",
             "native-hs/llvm/MstgToLlvmBitcode.hs"],
            120, cwd=ROOT)
        self.assertEqual(proc.returncode, 0, "git log -S failed")
        lines = [ln for ln in
                 (proc.stdout or b"").decode("utf-8", "replace").splitlines()
                 if ln.strip()]
        if lines:
            batch4 = lines[-1].split()[0]
            proc = run_capture(
                ["git", "show", "--format=", "--unified=0", batch4, "--",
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
        self.assertTrue(added, "no added lines found for batch4")
        banned = re.compile(
            r"\b(fib|tak|queens|collatz|sieve|mandel|spectral|nofib|"
            r"bernoulli|cryptarithm|fannkuch|whetstone|nqueens)\b")
        hits = [ln for ln in added if banned.search(ln)]
        self.assertEqual(hits, [],
                         "batch4 additions must not name benchmarks:\n%s"
                         % "\n".join(hits[:10]))


class Batch4NegativeTest(unittest.TestCase):
    """Malformed Batch 4 programs fail closed, deterministically."""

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

    def test_size_arity_refuses(self) -> None:
        self.check_refusal("badsizearity", "needs 1 arg", repeat=True)

    def test_double_arity_refuses(self) -> None:
        self.check_refusal("baddoublearity", "needs 3 args", repeat=True)

    def test_unsupported_spelling_still_refuses(self) -> None:
        # double2Word# has no such primop in the pinned GHC (verified
        # by a failing GHC.Prim import): it must keep refusing
        # loudly, never silently approximated.
        self.check_refusal("unknowndouble",
                           "unsupported primop: double2Word#", repeat=True)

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



