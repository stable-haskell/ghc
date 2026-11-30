#!/usr/bin/env python3
# SPDX-License-Identifier: Apache-2.0
"""Wave-6 Wave-2 triad: expanded live corpus (POSIX/Containers/ByteString/JSON).

Runs ``scripts/run_stackage_w6_diff.py`` across the next Wave-6 slice:
real cached upstream Stackage 9.14 suites (``time``-1.14
``ShowDefaultTZAbbreviations``, a ``base``+``time``-only
``exitcode-stdio-1.0`` suite that builds with plain ``ghc``; the
``Diff``-1.0.2 tarball shape gate) plus six new live FFI/IO probes
(Diff-model, HUnit-model, transformers, containers-IO, bytestring-IO,
JSON-model) over boot-library imports only, and differentially gates
the ``listDirectory`` code-point-order fix in
``StackageFfiShims`` against an independent ``os.listdir`` oracle.

- regression: the astral-plane readdir pair (U+E000 sorts before
  U+10000 by code point; the old UTF-16-unit sort inverted them) now
  lists in guest ``Data.List.sort`` order -- the Java self-check exits
  0 with ``SHIMSCHECK PASS`` and ``--posix-ls-hex`` agrees
  byte-identically with Python ``sorted(os.listdir(...))``; the
  ``time``-1.14 upstream suite passes on both real legs; the HUnit
  ``Cases: 5 Tried: 5 Errors: 0 Failures: 1`` line parses to
  ``(4, 1)``, never ``(5, 0)``;
- positive (+): valid boundary and real-corpus inputs across the
  repaired path -- all six Wave-2 probes pass byte-identical on both
  real ``ghc`` legs (17/17 with the pinned 11-probe corpus, clean
  ``check`` gate), cached upstream tarballs carry the expected
  ``exitcode-stdio-1.0`` shapes, transformer nesting/JSON canonical
  roundtrips hold, and the HUnit-model ``Counts`` line parses to an
  exact ``(4, 0)`` pair;
- negative (-): corrupt, missing, or adversarial inputs fail closed
  deterministically -- absent sources are harness errors with no
  report, a missing sibling module still buckets ``compile-frontend``,
  missing C symbols bucket ``c-ffi-symbol``, timeouts bucket
  ``async-rts`` with ``timed_out``, divergences bucket
  ``output-diff`` with a non-empty reproducer, corrupt reports are
  refused by ``check``, and malformed ``readdir`` paths (missing,
  on-file, NUL, over-cap) are refused fail-closed (nonzero exit, one
  ``REFUSED`` line, zero crashes/hangs).

Real-``ghc`` legs run only when ``ghc`` is on ``PATH`` (skipped
otherwise, never faked); cached-tarball legs skip when the Hackage
cache is absent; JVM legs skip when ``javac``/``java`` are absent.
No network, no remote hosts.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

import run_stackage_w6_diff as driver

SRC = ROOT / "jvm/rts/src/ghcjvm/rts/StackageFfiShims.java"
CHECK = ROOT / "jvm/rts/test/ghcjvm/rts/StackageFfiShimsCheck.java"

GHC = shutil.which("ghc")
JAVAC = shutil.which("javac")
JAVA = shutil.which("java")
HAS_JVM = JAVAC is not None and JAVA is not None

HACKAGE_CACHE = (
    Path(os.path.expanduser("~"))
    / ".cache" / "cabal" / "packages" / "hackage.haskell.org"
)

# Real cached Wave-2 upstream tarballs (Stackage 9.14 shape; the time
# suite also runs live, the rest gate the tarball shape offline).
CACHED_WAVE2 = (
    ("Diff", "1.0.2"),
    ("time", "1.14"),
    ("directory", "1.3.9.0"),
    ("unix", "2.8.8.0"),
    ("zlib", "0.7.1.1"),
    ("cborg", "0.2.10.0"),
)

# HUnit ships no cached tarball in this offline cache; its reporting
# contract (the exact `Counts` summary line) is covered live by the
# HUnit-model probe plus stub-driven failure-shape parsing below.
HUNIT_FAIL_LINE = "Cases: 5  Tried: 5  Errors: 0  Failures: 1"


def _cache_tarball(package: str, version: str) -> Path | None:
    """Cached ``.tar.gz`` path, or ``None`` when the offline cache lacks it."""
    cand = HACKAGE_CACHE / package / version / ("%s-%s.tar.gz" % (package, version))
    return cand if cand.is_file() else None


def _write_stub(path: Path, script: str) -> str:
    """Write an executable stub compiler; return its path string."""
    path.write_text(script, encoding="utf-8")
    path.chmod(0o755)
    return str(path)


def _pass_runner(body: str) -> str:
    return ("#!/bin/sh\ncat > \"$OUT\" <<'RUNNER_EOF'\n#!/bin/sh\n%s\n"
            "RUNNER_EOF\nchmod +x \"$OUT\"\n" % body)


def _compiler_stub(runner_body: str) -> str:
    """Stub ``ghc``: honors ``-o OUT`` (ignores ``-i``), emits a runner."""
    return ("#!/bin/sh\nOUT=\"\"\n"
            "while [ $# -gt 0 ]; do\n"
            "  if [ \"$1\" = \"-o\" ]; then OUT=\"$2\"; shift 2; else shift; fi\n"
            "done\n"
            "[ -n \"$OUT\" ] || exit 2\n"
            + _pass_runner(runner_body))


def _failing_stub(message: str) -> str:
    """Stub compiler that fails closed with *message* on stderr."""
    return ("#!/bin/sh\necho %s >&2\nexit 1\n"
            % json.dumps(message))


PASS_BODY = ("echo 'wave2-stub-output line1'\n"
             "echo 'wave2-stub-output line2'\n")

HUNIT_PASS_BODY = ("echo 'w6-hunitmodel: ok=4'\n"
                   "echo 'Cases: 4  Tried: 4  Errors: 0  Failures: 0'\n"
                   "echo 'w6-hunitmodel: OK'\n")

HUNIT_FAIL_BODY = ("echo 'w6-hunitmodel: ok=4'\n"
                   "echo 'Cases: 5  Tried: 5  Errors: 0  Failures: 1'\n"
                   "echo 'w6-hunitmodel: FAILED'\n"
                   "exit 1\n")

DIFF_NATIVE_BODY = "echo 'expected-bytes'\n"
DIFF_TARGET_BODY = "echo 'other-bytes'\n"

SLEEP_BODY = "exec sleep 30\n"

# Wave-2 live probe sources (boot-library imports only; each module is
# `module Main (main)`, deterministic, hermetic). Embedded byte-exact
# from the ghc-validated staging copies.
W6_DIFF_MODEL = r"""module Main (main) where

import Data.Array (Array, array, (!))
import Data.List (intercalate)

-- Minimal LCS-table diff modelling Data.Algorithm.Diff output shapes
-- (Both/First/Second) over pinned line inputs, base only.
data Op = Both String | First String | Second String deriving (Eq, Show)

diffOps :: [String] -> [String] -> [Op]
diffOps xs ys = go n m
  where
    n = length xs
    m = length ys
    xa = array (1, max 1 n) ([(i, x) | (i, x) <- zip [1 ..] xs] ++ [(1, "") | null xs])
    ya = array (1, max 1 m) ([(j, y) | (j, y) <- zip [1 ..] ys] ++ [(1, "") | null ys])
    tbl :: Array (Int, Int) Int
    tbl = array ((0, 0), (n, m))
      [((i, j), cell i j) | i <- [0 .. n], j <- [0 .. m]]
    cell 0 _ = 0
    cell _ 0 = 0
    cell i j
      | xa ! i == ya ! j = tbl ! (i - 1, j - 1) + 1
      | otherwise = max (tbl ! (i - 1, j)) (tbl ! (i, j - 1))
    go 0 0 = []
    go i 0 = [First (xa ! k) | k <- [1 .. i]]
    go 0 j = [Second (ya ! k) | k <- [1 .. j]]
    go i j
      | xa ! i == ya ! j = go (i - 1) (j - 1) ++ [Both (xa ! i)]
      | tbl ! (i - 1, j) >= tbl ! (i, j - 1) = go (i - 1) j ++ [First (xa ! i)]
      | otherwise = go i (j - 1) ++ [Second (ya ! j)]

renderOp :: Op -> String
renderOp (Both s) = " " ++ s
renderOp (First s) = "-" ++ s
renderOp (Second s) = "+" ++ s

main :: IO ()
main = do
  let left = ["a", "b", "c", "d", "e", "f"]
      right = ["a", "x", "c", "d", "y", "f", "g"]
      ops = diffOps left right
  putStrLn ("w6-diffmodel: ops=" ++ intercalate "," (map renderOp ops))
  putStrLn ("w6-diffmodel: both=" ++ show (length [() | Both _ <- ops]))
  putStrLn ("w6-diffmodel: first=" ++ show (length [() | First _ <- ops]))
  putStrLn ("w6-diffmodel: second=" ++ show (length [() | Second _ <- ops]))
  putStrLn ("w6-diffmodel: empty=" ++ show (diffOps ([] :: [String]) ([] :: [String]) == []))
  putStrLn ("w6-diffmodel: self=" ++ show (all isBoth (diffOps left left)))
  where
    isBoth (Both _) = True
    isBoth _ = False
"""
W6_HUNIT_MODEL = r"""module Main (main) where

import System.Exit (ExitCode (..), exitWith)

-- Minimal HUnit-shaped assertion counter: prints the exact
-- Test.HUnit `Counts` summary line so the Wave-6 driver exercises its
-- HUnit `Cases:` parse path on real legs. All assertions pass here;
-- the failure shape (Failures: 1) is covered via stub legs in triad.
data Counts = Counts { cases :: Int, tried :: Int, errors :: Int, failures :: Int }

instance Show Counts where
  show c = "Cases: " ++ show (cases c) ++ "  Tried: " ++ show (tried c)
    ++ "  Errors: " ++ show (errors c) ++ "  Failures: " ++ show (failures c)

assertEqual :: (Eq a, Show a) => String -> a -> a -> (Int, Int) -> (Int, Int)
assertEqual _label want got (ok, bad)
  | want == got = (ok + 1, bad)
  | otherwise = (ok, bad + 1)

main :: IO ()
main = do
  let (ok, bad) = foldr ($) (0, 0)
        [ assertEqual "sort" [1, 2, 3] [1, 2, 3]
        , assertEqual "len" (3 :: Int) (length "abc")
        , assertEqual "rev" "cba" (reverse "abc")
        , assertEqual "arith" 42 (6 * 7)
        ]
      counts = Counts { cases = 4, tried = 4, errors = 0, failures = bad }
  putStrLn ("w6-hunitmodel: ok=" ++ show ok)
  putStrLn (show counts)
  if bad == 0 then putStrLn "w6-hunitmodel: OK" else exitWith (ExitFailure 1)
"""
W6_TRANSFORMERS = r"""module Main (main) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE, catchE)
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import Control.Monad.Trans.State (StateT, runStateT, get, put)
import Control.Monad.IO.Class (liftIO)
import System.Environment (lookupEnv)

-- transformers stack over IO (ExceptT outside so catchE/throwE work
-- with transformers alone): ReaderT config, StateT counter, IO base.
-- Models transformer-suite shapes with real file IO.
data Env = Env { envTag :: String, envFactor :: Int }

type App = ExceptT String (ReaderT Env (StateT Int IO))

step :: String -> App Int
step name = do
  env <- lift ask
  n <- lift (lift get)
  lift (lift (put (n + 1)))
  if name == "boom"
    then throwE ("w6-transformers: boom at " ++ show n)
    else return (n * envFactor env)

runApp :: Env -> App a -> IO (Either String a, Int)
runApp env app = runStateT (runReaderT (runExceptT app) env) 0

main :: IO ()
main = do
  seed <- lookupEnv "W6_SEED_VALUE"
  let env = Env { envTag = "w6", envFactor = 6 }
  (res, st0) <- runApp env $ do
    a <- catchE (step "boom") (\e -> step "caught" >> throwE e)
    b <- step "ok"
    return (a, b)
  putStrLn ("w6-transformers: seed=" ++ show seed)
  putStrLn ("w6-transformers: nested-left=" ++ show (either (const True) (const False) res))
  putStrLn ("w6-transformers: nested-state=" ++ show st0)
  (out, st) <- runApp env $ do
    x <- step "one"
    y <- step "two"
    liftIO (writeFile "w6trans-fixture.txt" (show (x + y)))
    z <- step "three"
    return (x, y, z)
  case out of
    Left err -> putStrLn ("w6-transformers: unexpected=" ++ err)
    Right (x, y, z) -> do
      back <- readFile "w6trans-fixture.txt"
      putStrLn ("w6-transformers: steps=" ++ show [x, y, z])
      putStrLn ("w6-transformers: roundtrip=" ++ show (back == show (x + y)))
      putStrLn ("w6-transformers: tag=" ++ envTag env)
      putStrLn ("w6-transformers: final-state=" ++ show st)
"""
W6_CONTAINERS_IO = r"""module Main (main) where

import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import qualified Data.Set as Set

-- containers boundary shapes + file roundtrip (Map/Set/Seq/IntMap).
main :: IO ()
main = do
  let m0 = Map.fromList [(0, "zero"), (9223372036854775807, "hibit"), (5, "five")]
      m1 = Map.insert 7 "seven" (Map.delete 5 m0)
  putStrLn ("w6-containers: map-size=" ++ show (Map.size m1))
  putStrLn ("w6-containers: map-keys=" ++ show (Map.keys m1))
  putStrLn ("w6-containers: map-lookup-hibit=" ++ show (Map.lookup 9223372036854775807 m1))
  putStrLn ("w6-containers: map-missing=" ++ show (Map.lookup 6 m1 == (Nothing :: Maybe String)))
  let s0 = Set.fromList [3, 1, 2, 2, 3 :: Int]
      s1 = Set.delete 2 s0 `Set.union` Set.singleton 9
  putStrLn ("w6-containers: set-size=" ++ show (Set.size s1))
  putStrLn ("w6-containers: set-elems=" ++ show (Set.toAscList s1))
  putStrLn ("w6-containers: set-member=" ++ show (Set.member 9 s1 && not (Set.member 2 s1)))
  let q0 = Seq.fromList [1 .. 100 :: Int]
      q1 = (Seq.<|) 0 (q0 Seq.|> 101)
  putStrLn ("w6-containers: seq-len=" ++ show (Seq.length q1))
  putStrLn ("w6-containers: seq-ends=" ++ show (Seq.index q1 0, Seq.index q1 (Seq.length q1 - 1)))
  putStrLn ("w6-containers: seq-split=" ++ show (Seq.length (Seq.take 50 q1) + Seq.length (Seq.drop 50 q1)))
  let im0 = IM.fromList [(i, i * i) | i <- [0 .. 64 :: Int]]
      im1 = IM.delete 0 (IM.union im0 (IM.singleton 1000 7))
  putStrLn ("w6-containers: intmap-size=" ++ show (IM.size im1))
  putStrLn ("w6-containers: intmap-lookup=" ++ show (IM.lookup 64 im1, IM.lookup 0 im1))
  let rendered = unlines (map show (Map.toAscList m1))
  writeFile "w6containers-fixture.txt" rendered
  back <- readFile "w6containers-fixture.txt"
  putStrLn ("w6-containers: file-rt=" ++ show (back == rendered))
  putStrLn ("w6-containers: empty=" ++ show (Map.null (Map.empty :: Map.Map Int Int)
    && Set.null (Set.empty :: Set.Set Int) && Seq.null Seq.empty && IM.null IM.empty))
"""
W6_BYTESTRING_IO = r"""module Main (main) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BL
import System.IO (IOMode (..), hClose, hFileSize, hGetBuf, openBinaryFile)
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr (castPtr)

-- bytestring FFI/IO shapes: strict/lazy file roundtrip, handle size,
-- and hGetBuf raw-buffer reads (libc-adjacent IO surface).
main :: IO ()
main = do
  let strict = BSC.pack (concat (replicate 200 "w6-bytes-0123456789;"))
  BS.writeFile "w6bs-strict.bin" strict
  strictBack <- BS.readFile "w6bs-strict.bin"
  putStrLn ("w6-bsio: strict-len=" ++ show (BS.length strictBack))
  putStrLn ("w6-bsio: strict-rt=" ++ show (strictBack == strict))
  let lazy = BL.fromChunks [strict, BS.reverse strict, BS.take 7 strict]
  BL.writeFile "w6bs-lazy.bin" lazy
  lazyBack <- BL.readFile "w6bs-lazy.bin"
  putStrLn ("w6-bsio: lazy-len=" ++ show (BL.length lazyBack))
  putStrLn ("w6-bsio: lazy-rt=" ++ show (lazyBack == lazy))
  h <- openBinaryFile "w6bs-strict.bin" ReadMode
  size <- hFileSize h
  buf <- allocaBytes 16 $ \ptr -> do
    n <- hGetBuf h ptr 16
    bytes <- BS.packCStringLen (castPtr ptr, n)
    return (n, bytes)
  hClose h
  putStrLn ("w6-bsio: hfilesize=" ++ show (size == fromIntegral (BS.length strict)))
  putStrLn ("w6-bsio: hgetbuf=" ++ show buf)
  putStrLn ("w6-bsio: prefix=" ++ show (BS.take 16 strict == snd buf))
  putStrLn ("w6-bsio: split-rt=" ++ show (let (a, b) = BS.splitAt 100 strict in BS.concat [a, b] == strict))
  putStrLn ("w6-bsio: lazy-chunks=" ++ show (length (BL.toChunks lazyBack) >= 1))
"""
W6_JSON_MODEL = r"""module Main (main) where

import Data.Char (chr, ord)
import Data.List (intercalate, sortBy)
import Data.Ord (comparing)
import Numeric (showHex)

-- Pure-base JSON value model (aeson shapes): canonical printer with
-- sorted keys, strict parser, roundtrip over pinned documents with
-- escapes, astral surrogate pairs, nesting, and integer edges.
data JVal
  = JNull | JBool Bool | JNum Integer | JStr String
  | JArr [JVal] | JObj [(String, JVal)]
  deriving (Eq, Show)

escapeChar :: Char -> String
escapeChar '"' = "\\\""
escapeChar '\\' = "\\\\"
escapeChar '\n' = "\\n"
escapeChar '\r' = "\\r"
escapeChar '\t' = "\\t"
escapeChar c
  | c < '\x20' = "\\u" ++ replicate (4 - length h) '0' ++ h
  | otherwise = [c]
  where h = showHex (ord c) ""

printJson :: JVal -> String
printJson JNull = "null"
printJson (JBool True) = "true"
printJson (JBool False) = "false"
printJson (JNum n) = show n
printJson (JStr s) = '"' : concatMap escapeChar s ++ "\""
printJson (JArr xs) = "[" ++ intercalate "," (map printJson xs) ++ "]"
printJson (JObj kvs) =
  "{" ++ intercalate "," [printJson (JStr k) ++ ":" ++ printJson v
    | (k, v) <- sortBy (comparing fst) kvs] ++ "}"

newtype P a = P { runP :: String -> Maybe (a, String) }

instance Functor P where
  fmap f (P g) = P (\s -> case g s of Just (a, r) -> Just (f a, r); Nothing -> Nothing)

instance Applicative P where
  pure a = P (\s -> Just (a, s))
  P f <*> P g = P (\s -> case f s of { Nothing -> Nothing; Just (h, r) -> case g r of { Nothing -> Nothing; Just (a, r2) -> Just (h a, r2) } })

instance Monad P where
  P g >>= f = P (\s -> case g s of Just (a, r) -> runP (f a) r; Nothing -> Nothing)

instance MonadFail P where
  fail _ = P (const Nothing)

pChar :: Char -> P Char
pChar c = P (\s -> case s of (x : xs) | x == c -> Just (x, xs); _ -> Nothing)

pLit :: String -> P String
pLit w = P (\s -> if take (length w) s == w then Just (w, drop (length w) s) else Nothing)

pSpaces :: P ()
pSpaces = P (\s -> Just ((), dropWhile (`elem` " \t\n\r") s))

pNum :: P JVal
pNum = P $ \s ->
  let (neg, r0) = case s of ('-' : r) -> (True, r); _ -> (False, s)
      (ds, r1) = span (`elem` ['0' .. '9']) r0
  in if null ds then Nothing
     else Just (JNum ((if neg then negate else id) (read ds)), r1)

pStr :: P JVal
pStr = P ((go "") . drop 1)
  where
    go acc ('"' : r) = Just (JStr (reverse acc), r)
    go acc ('\\' : e : r) = case e of
      '"' -> go ('"' : acc) r
      '\\' -> go ('\\' : acc) r
      'n' -> go ('\n' : acc) r
      'r' -> go ('\r' : acc) r
      't' -> go ('\t' : acc) r
      'u' -> case r of
        a : b : c : d : r2 | all (`elem` "0123456789abcdefABCDEF") [a, b, c, d] ->
          let w = read ("0x" ++ [a, b, c, d]) :: Int
          in if w >= 0xD800 && w <= 0xDBFF
             then case r2 of
               '\\' : 'u' : a2 : b2 : c2 : d2 : r3
                 | all (`elem` "0123456789abcdefABCDEF") [a2, b2, c2, d2] ->
                   let lo = read ("0x" ++ [a2, b2, c2, d2]) :: Int
                   in if lo >= 0xDC00 && lo <= 0xDFFF
                      then go (chr (((w - 0xD800) * 0x400) + (lo - 0xDC00) + 0x10000) : acc) r3
                      else Nothing
               _ -> Nothing
             else go (chr w : acc) r2
        _ -> Nothing
      _ -> Nothing
    go acc (c : r) = go (c : acc) r
    go _ [] = Nothing

pVal :: P JVal
pVal = do
  pSpaces
  v <- P $ \s -> case s of
    'n' : _ -> runP (JNull <$ pLit "null") s
    't' : _ -> runP (JBool True <$ pLit "true") s
    'f' : _ -> runP (JBool False <$ pLit "false") s
    '"' : _ -> runP pStr s
    '[' : _ -> runP pArr s
    '{' : _ -> runP pObj s
    _ -> runP pNum s
  pSpaces
  return v

pArr :: P JVal
pArr = do
  _ <- pChar '['
  pSpaces
  P $ \s -> case s of
    ']' : r -> Just (JArr [], r)
    _ -> runP (do
      first <- pVal
      rest <- pArrTail
      _ <- pChar ']'
      return (JArr (first : rest))) s
  where
    pArrTail :: P [JVal]
    pArrTail = P $ \s2 -> case s2 of
      ',' : r -> runP ((:) <$> (pSpaces >> pVal) <*> pArrTail) r
      _ -> Just ([], s2)

pObj :: P JVal
pObj = do
  _ <- pChar '{'
  pSpaces
  P $ \s -> case s of
    '}' : r -> Just (JObj [], r)
    _ -> runP (do
      JStr k <- pStr
      pSpaces
      _ <- pChar ':'
      v <- pVal
      rest <- pObjTail
      _ <- pChar '}'
      return (JObj ((k, v) : rest))) s
  where
    pPair :: P (String, JVal)
    pPair = do
      pSpaces
      JStr k <- pStr
      pSpaces
      _ <- pChar ':'
      v <- pVal
      return (k, v)
    pObjTail :: P [(String, JVal)]
    pObjTail = P $ \s2 -> case s2 of
      ',' : r -> runP ((:) <$> pPair <*> pObjTail) r
      _ -> Just ([], s2)

parseJson :: String -> Maybe JVal
parseJson s = case runP (pSpaces >> pVal) s of
  Just (v, r) | all (`elem` " \t\n\r") r -> Just v
  _ -> Nothing

doc1 :: JVal
doc1 = JObj
  [ ("name", JStr "w6-json-\233llo")
  , ("count", JNum 18446744073709551615)
  , ("neg", JNum (-9223372036854775808))
  , ("tags", JArr [JStr "a", JStr "b\nc", JBool True, JNull])
  , ("nested", JObj [("x", JNum 1), ("y", JArr [])])
  , ("uni", JStr "✓ \128512")
  ]

canon :: JVal -> JVal
canon (JObj kvs) = JObj (sortBy (comparing fst) [(k, canon v) | (k, v) <- kvs])
canon (JArr xs) = JArr (map canon xs)
canon v = v

main :: IO ()
main = do
  let printed = printJson doc1
      reparsed = parseJson printed
  putStrLn ("w6-jsonmodel: printed=" ++ printed)
  putStrLn ("w6-jsonmodel: roundtrip=" ++ show (reparsed == Just (canon doc1)))
  putStrLn ("w6-jsonmodel: idempotent=" ++ show (fmap printJson reparsed == Just printed))
  putStrLn ("w6-jsonmodel: keys-sorted=" ++ show (printed == printJson (JObj (reverse (case doc1 of JObj kvs -> kvs; _ -> [])))))
  putStrLn ("w6-jsonmodel: surrogate=" ++ show (parseJson "\"\\uD83D\\uDE00\"" == Just (JStr "\128512")))
  putStrLn ("w6-jsonmodel: reject-trailing=" ++ show (parseJson "1 2" == Nothing))
  putStrLn ("w6-jsonmodel: reject-bad=" ++ show (parseJson "{\"a\":}" == Nothing))
  putStrLn ("w6-jsonmodel: reject-lone-surrogate=" ++ show (parseJson "\"\\uD83D\"" == Nothing))
  putStrLn ("w6-jsonmodel: empty=" ++ show (parseJson "{}" == Just (JObj []) && parseJson "[]" == Just (JArr [])))
"""

WAVE2_SUITES: tuple[tuple[str, str, str, str, str], ...] = (
    ("W6DiffModel.hs", "w6-diff", "diffmodel", "pure",
     "Diff-model probe: LCS Both/First/Second shapes over pinned lines"),
    ("W6HUnitModel.hs", "w6-hunit", "counts", "pure",
     "HUnit-model probe: exact Counts summary line for the driver parse path"),
    ("W6Transformers.hs", "w6-transformers", "stack", "pure",
     "transformers probe: ExceptT/ReaderT/StateT stack over IO + file"),
    ("W6ContainersIO.hs", "w6-containers", "shapes", "pure",
     "containers probe: Map/Set/Seq/IntMap boundary shapes + file roundtrip"),
    ("W6ByteStringIO.hs", "w6-bytes", "handle-io", "c-ffi",
     "bytestring probe: strict/lazy file roundtrip + hGetBuf handle reads"),
    ("W6JsonModel.hs", "w6-json", "canonical", "pure",
     "JSON-model probe: canonical printer + strict parser roundtrip"),
)


def _probe_sources() -> dict[str, str]:
    return {
        "W6DiffModel.hs": W6_DIFF_MODEL,
        "W6HUnitModel.hs": W6_HUNIT_MODEL,
        "W6Transformers.hs": W6_TRANSFORMERS,
        "W6ContainersIO.hs": W6_CONTAINERS_IO,
        "W6ByteStringIO.hs": W6_BYTESTRING_IO,
        "W6JsonModel.hs": W6_JSON_MODEL,
    }


def _run(lib, package="p", suite="s", source=None, native=None,
         target=None, seed="42", timeout=60, ctimeout=60,
         profile="pure", origin="probe"):
    work = Path(tempfile.mkdtemp(prefix="w6w2-run-"))
    rep = Path(tempfile.mkdtemp(prefix="w6w2-rep-"))
    lib.addCleanup(shutil.rmtree, str(work), True)
    lib.addCleanup(shutil.rmtree, str(rep), True)
    doc, code = driver.run_suite(
        package, suite, source, native, target, work, rep, seed,
        timeout, ctimeout, profile=profile, origin=origin)
    return doc, code, work, rep


def _stage_wave2(stage: Path) -> dict[str, str]:
    """Write the six Wave-2 probe sources; return file -> sha256."""
    digests: dict[str, str] = {}
    for filename, _package, _suite, _profile, _desc in WAVE2_SUITES:
        text = _probe_sources()[filename]
        (stage / filename).write_text(text, encoding="utf-8")
        digests[filename] = driver.sha256_text(text)
    return digests


class Wave2CorpusShape(unittest.TestCase):
    """The Wave-2 slice stages six suites with schema-clean metadata."""

    def test_six_suites_with_known_profiles(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            digests = _stage_wave2(Path(tmp))
            self.assertEqual(len(digests), 6)
            profiles = {entry[3] for entry in WAVE2_SUITES}
            self.assertEqual(profiles, {"pure", "c-ffi"})
            self.assertEqual(driver.SUITE_TYPE, "exitcode-stdio-1.0")
            for _filename, package, suite, profile, desc in WAVE2_SUITES:
                self.assertTrue(package.startswith("w6-"))
                self.assertTrue(desc)
                self.assertIn(profile, {"pure", "c-ffi"})

    def test_staged_bytes_match_requested_source(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp)
            digests = _stage_wave2(stage)
            for filename, digest in digests.items():
                raw = (stage / filename).read_text(encoding="utf-8")
                self.assertEqual(driver.sha256_text(raw), digest)


@unittest.skipUnless(GHC is not None, "needs ghc on PATH")
class Regression(unittest.TestCase):
    """Regression: the Wave-2 slice passes live; the astral fix holds."""

    def test_wave2_seventeen_of_seventeen_pass_on_real_ghc(self) -> None:
        """Real-corpus regression: the pinned 11-probe corpus plus the
        six Wave-2 probes pass byte-identical on both real legs with a
        clean ``check`` gate (17/17 ``pass``)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            probe_dir = Path(tmp) / "probes"
            manifest = driver.emit_probes(probe_dir)
            self.assertEqual(len(manifest["suites"]), 11)
            stage = Path(tmp) / "wave2"
            stage.mkdir()
            digests = _stage_wave2(stage)
            extras = [(package, suite, str(stage / filename), profile)
                      for filename, package, suite, profile, _desc
                      in WAVE2_SUITES]
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            wave, code = driver.run_wave(
                probe_dir, work, rep, GHC, GHC, "42", 120, 300,
                extra_sources=extras)
            self.assertEqual(code, 0, wave)
            self.assertEqual(wave["counts"], {"pass": 17}, wave)
            self.assertEqual(driver.check_report_dir(rep), [])
            self.assertEqual(
                driver.main(["--native-ghc", GHC, "--target-ghc", GHC,
                             "check", "--report-dir", str(rep)]), 0)
            for filename, package, suite, _profile, _desc in WAVE2_SUITES:
                key = "%s:%s" % (package, suite)
                self.assertIn(key, wave["suites"], wave["suites"])
                doc = driver.parse_suite_report(
                    driver.suite_report_path(rep, package, suite))
                self.assertEqual(doc["classification"], "pass", key)
                self.assertEqual(doc["source_sha256"], digests[filename],
                                 key)

    def test_hunit_model_counts_parse_to_exact_pair(self) -> None:
        """HUnit ``Counts`` failure lines count errors plus failures:
        ``Cases: 5 Tried: 5 Errors: 0 Failures: 1`` is ``(4, 1)``."""
        passed, failed = driver.parse_framework_summary(
            1, "w6-hunitmodel: ok=4\n" + HUNIT_FAIL_LINE + "\n")
        self.assertEqual((passed, failed), (4, 1))

    def test_real_time_upstream_suite_passes_both_legs(self) -> None:
        """Real upstream regression: ``time``-1.14
        ``ShowDefaultTZAbbreviations`` (``base``+``time`` only) builds
        with plain ``ghc`` and agrees byte-identically on both legs."""
        assert GHC is not None
        tarball = _cache_tarball("time", "1.14")
        if tarball is None:
            self.skipTest("needs time-1.14 in the offline Hackage cache")
            return
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp) / "src"
            root.mkdir()
            with tarfile.open(tarball, "r:gz") as tf:
                tf.extractall(root)
            source = (root / "time-1.14" / "test"
                      / "ShowDefaultTZAbbreviations.hs")
            self.assertTrue(source.is_file())
            doc, code, _work, _rep = _run(
                self, package="time", suite="ShowDefaultTZAbbreviations",
                source=source, native=GHC, target=GHC,
                profile="posix-unix", origin="upstream")
            self.assertEqual(code, 0, doc)
            self.assertEqual(doc["classification"], "pass", doc)
            self.assertEqual(doc["origin"], "upstream")
            self.assertEqual(doc["native_rc"], 0)
            self.assertEqual(doc["target_rc"], 0)

class CachedUpstreamShape(unittest.TestCase):
    """Offline shape gates over the real cached Stackage 9.14 tarballs."""

    def test_wave2_tarballs_are_cached(self) -> None:
        missing = ["%s-%s" % (package, version)
                   for package, version in CACHED_WAVE2
                   if _cache_tarball(package, version) is None]
        if missing:
            self.skipTest("needs offline Hackage cache for %s"
                          % ", ".join(missing))
        self.assertEqual(missing, [])

    def test_cached_diff_tarball_carries_stdio_suite_shape(self) -> None:
        """Real-corpus shape regression: the cached ``Diff``-1.0.2
        tarball carries an ``exitcode-stdio-1.0`` suite under
        ``hs-source-dirs`` (its compiled run needs test-framework, so
        the live leg stays with the Diff-model probe)."""
        tarball = _cache_tarball("Diff", "1.0.2")
        if tarball is None:
            self.skipTest("needs Diff-1.0.2 in the offline Hackage cache")
            return
        with tarfile.open(tarball, "r:gz") as tf:
            names = tf.getnames()
        self.assertIn("Diff-1.0.2/Diff.cabal", names)
        self.assertIn("Diff-1.0.2/test/Test.hs", names)
        with tarfile.open(tarball, "r:gz") as tf:
            cabal = tf.extractfile("Diff-1.0.2/Diff.cabal")
            assert cabal is not None
            text = cabal.read().decode("utf-8")
        self.assertIn("type: exitcode-stdio-1.0", text)
        self.assertIn("hs-source-dirs", text)

    def test_cached_time_tarball_carries_ghc_only_suites(self) -> None:
        """The cached ``time``-1.14 tarball carries the ``base``+``time``
        -only suites the live leg runs (``ShowDefaultTZAbbreviations``,
        ``ShowTime``); the tasty suites stay out of the offline legs."""
        tarball = _cache_tarball("time", "1.14")
        if tarball is None:
            self.skipTest("needs time-1.14 in the offline Hackage cache")
            return
        with tarfile.open(tarball, "r:gz") as tf:
            names = tf.getnames()
        self.assertIn("time-1.14/test/ShowDefaultTZAbbreviations.hs", names)
        self.assertIn("time-1.14/test/ShowTime.hs", names)
        with tarfile.open(tarball, "r:gz") as tf:
            cabal = tf.extractfile("time-1.14/time.cabal")
            assert cabal is not None
            text = cabal.read().decode("utf-8")
        self.assertIn("test-suite ShowDefaultTZAbbreviations", text)
        self.assertIn("type: exitcode-stdio-1.0", text)


@unittest.skipUnless(HAS_JVM, "needs javac and java on PATH")
class _JvmBridge(unittest.TestCase):
    """Builds ``StackageFfiShims`` + ``StackageFfiShimsCheck`` once."""

    cp: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        assert JAVAC is not None and JAVA is not None
        cls._tmp = tempfile.TemporaryDirectory(prefix="w6w2-jvm-")
        out = Path(cls._tmp.name) / "classes"
        out.mkdir()
        proc = subprocess.run(
            [JAVAC, "--release", "25", "-Xlint:all", "-Werror",
             "-d", str(out), str(SRC), str(CHECK)],
            capture_output=True, text=True, timeout=300)
        if proc.returncode != 0:
            raise AssertionError("javac failed: " + proc.stderr[-2000:])
        cls.cp = str(out)

    @classmethod
    def tearDownClass(cls) -> None:
        cls._tmp.cleanup()

    def run_java(self, *args: str,
                 extra_env: dict[str, str] | None = None
                 ) -> subprocess.CompletedProcess[str]:
        assert JAVA is not None
        env = dict(os.environ)
        if extra_env:
            env.update(extra_env)
        return subprocess.run(
            [JAVA, "--enable-native-access=ALL-UNNAMED",
             "-cp", self.cp, "ghcjvm.rts.StackageFfiShimsCheck", *args],
            capture_output=True, text=True, timeout=120, env=env)


class AstralReaddirRegression(_JvmBridge):
    """Regression: ``listDirectory`` sorts astral-plane names by code
    point (guest ``Data.List.sort`` order), not UTF-16 code units."""

    # U+E000 (one UTF-16 unit) sorts before U+10000 (surrogate pair)
    # by code point; UTF-16-unit order inverts the pair.
    BMP_NAME = "n-\ue000.txt"
    ASTRAL_NAME = "n-\U00010000.txt"

    def test_selfcheck_passes_with_fix(self) -> None:
        proc = self.run_java()
        self.assertEqual(proc.returncode, 0, proc.stdout[-2000:])
        self.assertIn("SHIMSCHECK PASS", proc.stdout)

    def test_ls_hex_matches_python_sorted_oracle(self) -> None:
        """Differential positive: ``--posix-ls-hex`` on an astral
        fixture agrees byte-identically with the independent
        ``sorted(os.listdir(...))`` oracle (code-point order)."""
        with tempfile.TemporaryDirectory() as tmp:
            sub = Path(tmp) / "w6astral"
            sub.mkdir()
            for name in ("b.txt", "a.txt", self.ASTRAL_NAME,
                         self.BMP_NAME, "w6stat.txt"):
                (sub / name).write_bytes(b"x")
            oracle = sorted(os.listdir(sub))
            self.assertEqual(oracle, ["a.txt", "b.txt", self.BMP_NAME,
                                     self.ASTRAL_NAME, "w6stat.txt"])
            proc = self.run_java(
                "--posix-ls-hex", str(sub).encode("utf-8").hex())
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.strip().split(","), oracle)

    def test_exact_codepoint_order_over_ascii_fixture(self) -> None:
        """ASCII-only fixtures agree under either order; the astral
        pair pins the code-point contract exactly."""
        with tempfile.TemporaryDirectory() as tmp:
            sub = Path(tmp) / "w6ascii"
            sub.mkdir()
            for name in ("c.txt", "a.txt", "b.txt"):
                (sub / name).write_bytes(b"x")
            proc = self.run_java(
                "--posix-ls-hex", str(sub).encode("utf-8").hex())
            self.assertEqual(proc.returncode, 0, proc.stderr)
            self.assertEqual(proc.stdout.strip().split(","),
                             ["a.txt", "b.txt", "c.txt"])


@unittest.skipUnless(GHC is not None, "needs ghc on PATH")
class Positive(unittest.TestCase):
    """Positive (+): valid boundary and real-corpus inputs agree."""

    def test_wave2_goldens_pinned_on_real_legs(self) -> None:
        """The JSON-model and Diff-model probe binaries print their
        pinned golden lines on both real legs (representative golden
        gate; the full six-probe pass is the Regression wave test)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "wave2"
            stage.mkdir()
            _stage_wave2(stage)
            env = dict(os.environ)
            env[driver.W6_SEED_VAR] = "42"
            cases = (
                ("W6JsonModel.hs", "w6-json", "canonical", "pure", (
                    'w6-jsonmodel: printed={"count":18446744073709551615',
                    "w6-jsonmodel: roundtrip=True",
                    "w6-jsonmodel: idempotent=True",
                    "w6-jsonmodel: surrogate=True",
                    "w6-jsonmodel: reject-trailing=True")),
                ("W6DiffModel.hs", "w6-diff", "diffmodel", "pure", (
                    "w6-diffmodel: both=4",
                    "w6-diffmodel: first=2",
                    "w6-diffmodel: second=3",
                    "w6-diffmodel: self=True")),
            )
            for filename, package, suite, profile, goldens in cases:
                doc, code, work, _rep = _run(
                    self, package=package, suite=suite,
                    source=stage / filename, native=GHC, target=GHC,
                    profile=profile, origin="probe")
                self.assertEqual(code, 0, filename)
                self.assertEqual(doc["classification"], "pass", filename)
                native_bin = work / "native" / suite
                proc = subprocess.run(
                    [str(native_bin)], capture_output=True, text=True,
                    timeout=60, env=env, cwd=str(work))
                self.assertEqual(proc.returncode, 0, filename)
                for golden in goldens:
                    self.assertIn(golden, proc.stdout, filename)

    def test_transformers_seed_is_deterministic(self) -> None:
        """The transformers probe observes the seeded ``W6_SEED_VALUE``
        identically on both legs (seeded hermetic legs, pinned shape)."""
        assert GHC is not None
        with tempfile.TemporaryDirectory() as tmp:
            stage = Path(tmp) / "wave2"
            stage.mkdir()
            _stage_wave2(stage)
            doc, code, work, _rep = _run(
                self, package="w6-transformers", suite="stack",
                source=stage / "W6Transformers.hs", native=GHC,
                target=GHC, origin="probe")
            self.assertEqual(code, 0, doc)
            self.assertEqual(doc["classification"], "pass", doc)
            env = dict(os.environ)
            env[driver.W6_SEED_VAR] = "42"
            native_bin = work / "native" / "stack"
            proc = subprocess.run(
                [str(native_bin)], capture_output=True, text=True,
                timeout=60, env=env, cwd=str(work))
            self.assertIn("w6-transformers: seed=Just \"42\"", proc.stdout)
            self.assertIn("w6-transformers: roundtrip=True", proc.stdout)

    def test_hunit_counts_pass_line_parses_to_four_zero(self) -> None:
        passed, failed = driver.parse_framework_summary(
            0, "w6-hunitmodel: ok=4\n"
            "Cases: 4  Tried: 4  Errors: 0  Failures: 0\n"
            "w6-hunitmodel: OK\n")
        self.assertEqual((passed, failed), (4, 0))

    def test_stub_failure_counts_shape_parses(self) -> None:
        """Stub-driven positive: a failing HUnit leg still parses to an
        exact ``(4, 1)`` pair, but the wave buckets identically-failing
        legs ``output-diff`` (never ``pass``): pass integrity requires
        both legs at exit code 0 and ``fail_count == 0`` (see the
        pass-integrity rule in ``run_stackage_w6_diff.run_suite``; the
        divergent case stays ``output-diff`` in Negative)."""
        with tempfile.TemporaryDirectory() as tmp:
            tmpdir = Path(tmp)
            native = _write_stub(tmpdir / "native-ghc",
                                 _compiler_stub(HUNIT_FAIL_BODY))
            target = _write_stub(tmpdir / "target-ghc",
                                 _compiler_stub(HUNIT_FAIL_BODY))
            source = tmpdir / "W6HUnitModel.hs"
            source.write_text(W6_HUNIT_MODEL, encoding="utf-8")
            doc, code, _work, _rep = _run(
                self, package="w6-hunit", suite="counts", source=source,
                native=native, target=target)
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "output-diff", doc)
            self.assertEqual((doc["pass_count"], doc["fail_count"]), (4, 1))


class Negative(unittest.TestCase):
    """Negative (-): corrupt, missing, or adversarial inputs fail closed
    deterministically -- refusals, never crashes or passes."""

    def test_missing_source_is_harness_error(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            work = Path(tmp) / "work"
            rep = Path(tmp) / "rep"
            with self.assertRaises(FileNotFoundError):
                driver.run_suite(
                    "p", "s", Path(tmp) / "NoSuch.hs", "ghc",
                    "jvm-unknown-java25-ghc", work, rep, "42", 60, 60)
            self.assertEqual(list(rep.glob("*.suite.json")), [])

    def test_missing_module_buckets_compile_frontend(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "DriverMain.hs"
            src.write_text(
                "module Main where\nimport Data.Algorithm.Diff\n"
                "main = print (1 :: Int)\n", encoding="utf-8")
            doc, code, _work, rep = _run(
                self, source=src,
                native=_write_stub(
                    Path(tmp) / "native-ghc",
                    _failing_stub("Could not find module "
                                  "'Data.Algorithm.Diff'.")),
                target=_write_stub(
                    Path(tmp) / "target-ghc",
                    _failing_stub("Could not find module "
                                  "'Data.Algorithm.Diff'.")))
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "compile-frontend")
            self.assertIsNone(doc["native_rc"])
            self.assertIsNone(doc["target_rc"])

    def test_missing_c_symbol_buckets_c_ffi_symbol(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "W6Ffi.hs"
            src.write_text("module Main where\nmain = print (1 :: Int)\n",
                           encoding="utf-8")
            doc, code, _work, _rep = _run(
                self, package="w6-ffi", suite="strlen", source=src,
                native=_write_stub(
                    Path(tmp) / "native-ghc",
                    _failing_stub("undefined symbol: c_strlen")),
                target=_write_stub(
                    Path(tmp) / "target-ghc",
                    _failing_stub("undefined symbol: c_strlen")))
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "c-ffi-symbol")

    def test_timeout_buckets_async_rts(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "W6Sleep.hs"
            src.write_text("module Main where\nmain = print (1 :: Int)\n",
                           encoding="utf-8")
            doc, code, _work, _rep = _run(
                self, source=src,
                native=_write_stub(Path(tmp) / "native-ghc",
                                   _compiler_stub(SLEEP_BODY)),
                target=_write_stub(Path(tmp) / "target-ghc",
                                   _compiler_stub(SLEEP_BODY)),
                timeout=2, ctimeout=60)
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "async-rts")
            self.assertTrue(doc["timed_out"])

    def test_divergence_buckets_output_diff_with_reproducer(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            src = Path(tmp) / "W6Div.hs"
            src.write_text("module Main where\nmain = print (1 :: Int)\n",
                           encoding="utf-8")
            doc, code, _work, rep = _run(
                self, source=src,
                native=_write_stub(Path(tmp) / "native-ghc",
                                   _compiler_stub(DIFF_NATIVE_BODY)),
                target=_write_stub(Path(tmp) / "target-ghc",
                                   _compiler_stub(DIFF_TARGET_BODY)))
            self.assertEqual(code, 1, doc)
            self.assertEqual(doc["classification"], "output-diff")
            self.assertTrue(doc["reproducer"])
            self.assertEqual(driver.check_report_dir(rep), [])

    def test_corrupt_reports_are_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            rep = Path(tmp)
            (rep / "bad.suite.json").write_text("{not json",
                                                encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("bad-suite") for p in problems),
                            problems)
            (rep / "bad.suite.json").write_text(
                json.dumps({"package": "p"}), encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("bad-suite") for p in problems),
                            problems)
            (rep / "bad.suite.json").write_text(
                json.dumps({"package": "p", "suite": "s", "native_rc": 0,
                            "target_rc": 0, "pass_count": 1, "fail_count": 0,
                            "stdout_hash": "x", "classification": "bogus",
                            "timed_out": False, "reproducer": "",
                            "source_sha256": "y"}),
                encoding="utf-8")
            problems = driver.check_report_dir(rep)
            self.assertTrue(any(p.startswith("bad-suite") for p in problems),
                            problems)


@unittest.skipUnless(HAS_JVM, "needs javac and java on PATH")
class NegativeJvm(_JvmBridge):
    """Negative (-) JVM: malformed ``readdir`` paths are refused."""

    def _refused(self, *args: str) -> str:
        proc = self.run_java(*args)
        self.assertNotEqual(proc.returncode, 0, proc.stdout)
        self.assertIn("REFUSED", proc.stdout)
        return proc.stdout

    def test_ls_missing_dir_is_refused(self) -> None:
        self._refused("--posix-ls-hex",
                      "/definitely/missing/w6w2-no-such-dir".encode(
                          "utf-8").hex())

    def test_ls_on_file_is_refused(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            victim = Path(tmp) / "w6victim.txt"
            victim.write_bytes(b"x")
            self._refused("--posix-ls-hex",
                          str(victim).encode("utf-8").hex())

    def test_ls_nul_path_is_refused(self) -> None:
        self._refused("--posix-ls-hex", "a\0b".encode("utf-8").hex())

    def test_ls_overlong_path_is_refused(self) -> None:
        overlong = "x" * 5000
        self._refused("--posix-ls-hex", overlong.encode("utf-8").hex())
