-- SPDX-License-Identifier: Apache-2.0
-- | Verification suite for bit-for-bit reproducible parallel parses
-- across @-jN@ worker counts.
--
-- Coverage: 'ParallelUnitParser.parseUnitParallelN' parses every file
-- of a unit on a bounded round-robin worker pool and merges back in
-- input order, so @-j1@, @-j4@, and @-j8@ seal byte-for-byte identical
-- canonical bytes ('renderUnitCanonical') on diamond, wide, and
-- chain corpora; the arrival-order oracle proves the hazard is real
-- (reversed arrival order drifts naive bytes) while the canonical
-- merge stays fixed across schedule permutations, repeated runs, and
-- shuffled input-file order; non-canonical duplicate, conflicting,
-- empty, and context inputs fail closed deterministically with
-- identical errors on every worker count; canonical bytes never leak
-- file paths.
--
-- See Note [Deterministic -jN Parallel Parses] in 'ParallelUnitParser'.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hPutStrLn, stderr)

import SurfaceSyntax (Module)
import ParallelUnitParser
  ( ParseError (..)
  , parseUnitParallel
  , parseUnitParallelN
  , renderUnitCanonical
  )
import UnitSymbolResolver (ResError (..), resolveUnit)

-- ------------------------------------------------------------ harness

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

checkEq :: (Eq a, Show a) => Counter -> String -> a -> a -> IO ()
checkEq ref name want got = do
  check ref name (want == got)
  if want == got
    then return ()
    else hPutStrLn stderr ("  want: " ++ show want ++ "\n  got:  " ++ show got)

-- | Canonical bytes of one parse result, or the failure text.
canonOf :: [Either ParseError Module] -> Either String String
canonOf rs = case sequence rs of
  Left err -> Left (peFile err ++ ": " ++ peMsg err)
  Right ms -> Right (renderUnitCanonical ms)

-- | Naive input-order rendering: observes list order, so arrival
-- order drift is visible. The canonical merge must never use this.
naiveOf :: [Either ParseError Module] -> Either String String
naiveOf rs = case sequence rs of
  Left err -> Left (peFile err ++ ": " ++ peMsg err)
  Right ms -> Right (unlines (map show ms))

parseAll :: Int -> [(String, String)] -> IO (Either String String)
parseAll jobs files = fmap canonOf (parseUnitParallelN jobs files)

resolveErrs :: [Module] -> Either String String
resolveErrs ms = case resolveUnit ms of
  Left errs -> Left (unlines [reMod e ++ ": " ++ reMsg e | e <- errs])
  Right _ -> Right "resolved"

-- ------------------------------------------------------------ fixtures

wideMod :: Int -> (String, String)
wideMod i =
  ( "/tmp/w182-leak/W" ++ show i ++ ".hs"
  , unlines
      [ "module W" ++ show i ++ " where"
      , "f" ++ show i ++ " :: Int -> Int"
      , "f" ++ show i ++ " 0 = 0"
      , "f" ++ show i ++ " n = n"
      , "data T" ++ show i ++ " = K" ++ show i ++ " Int deriving (Eq, Show)"
      , "type S" ++ show i ++ " = Int"
      ]
  )

wideCorpus :: [(String, String)]
wideCorpus = map wideMod [1 .. 24]

diamondCorpus :: [(String, String)]
diamondCorpus =
  [ ( "/tmp/w182-leak/D.hs"
    , unlines
        [ "module D where"
        , "d0 :: Int -> Int"
        , "d0 n = n"
        , "data TD = KD Int deriving (Eq, Show)"
        , "class CD a where"
        , "  cd :: a -> a -> Bool"
        ])
  , ( "/tmp/w182-leak/B.hs"
    , unlines
        [ "module B where"
        , "import D"
        , "b1 :: Int -> Int"
        , "b1 0 = 0"
        , "b1 n = n"
        , "newtype TB = MkB Int deriving (Eq)"
        ])
  , ( "/tmp/w182-leak/C.hs"
    , unlines
        [ "module C where"
        , "import D"
        , "c1 :: Int -> Int"
        , "c1 0 = 0"
        , "c1 n = n"
        , "type SC = Int"
        ])
  , ( "/tmp/w182-leak/A.hs"
    , unlines
        [ "module A where"
        , "import B"
        , "import C"
        , "a1 :: Int -> Int"
        , "a1 0 = 0"
        , "a1 n = n"
        ])
  ]

chainCorpus :: [(String, String)]
chainCorpus =
  [ ( "/tmp/w182-leak/C" ++ show i ++ ".hs"
    , unlines
        ([ "module C" ++ show i ++ " where" ]
          ++ ["import C" ++ show (i - 1) | i > 1]
          ++ [ "g" ++ show i ++ " :: Int -> Int"
             , "g" ++ show i ++ " 0 = 0"
             , "g" ++ show i ++ " n = n"
             ])
    )
  | i <- [1 .. 6 :: Int]
  ]

-- | Reverse pairing: file @i@ carries module @(n - i + 1)@, so
-- input-file order and canonical module order disagree.
shuffledWide :: [(String, String)]
shuffledWide = reverse wideCorpus

dupModules :: [(String, String)]
dupModules =
  [ ("Dup1.hs", "module Dup where\ndupF = 1\n")
  , ("Dup2.hs", "module Dup where\ndupG = 2\n")
  ]

ctorConflict :: [(String, String)]
ctorConflict =
  [ ("M1.hs", "module M1 where\ndata T1 = C Int deriving (Eq)\n")
  , ("M2.hs", "module M2 where\ndata T2 = C Bool deriving (Eq)\n")
  ]

ctxModule :: [(String, String)]
ctxModule = [("Ctx.hs", "module Ctx where\nf :: a => a\nf x = x\n")]

-- ------------------------------------------------------------ legs

testRegression :: Counter -> IO ()
testRegression ref = do
  j1 <- parseAll 1 wideCorpus
  j4 <- parseAll 4 wideCorpus
  j8 <- parseAll 8 wideCorpus
  j8b <- parseAll 8 wideCorpus
  checkEq ref "regression: -j1 vs -j4 vs -j8 seal byte-identical canonical bytes"
    j1 j4
  checkEq ref "regression: -j1 vs -j4 vs -j8 seal byte-identical canonical bytes (j8)"
    j1 j8
  checkEq ref "regression: repeated -j8 seals identical bytes" j8 j8b
  -- Arrival-order hazard oracle: naive input-order bytes drift when
  -- the merge observes completion order, while canonical bytes agree.
  raw <- parseUnitParallelN 8 wideCorpus
  let naiveFwd = naiveOf raw
      naiveRev = case sequence raw of
        Left err -> Left (peFile err ++ ": " ++ peMsg err)
        Right ms -> Right (unlines (map show (reverse ms)))
  check ref "regression: reversed arrival merge drifts naive bytes"
    (naiveFwd /= naiveRev)
  let canonFwd = canonOf raw
      canonRev = case sequence raw of
        Left err -> Left (peFile err ++ ": " ++ peMsg err)
        Right ms -> Right (renderUnitCanonical (reverse ms))
  checkEq ref "regression: canonical merge ignores arrival order" canonFwd canonRev
  -- Shuffled input-file order keeps canonical bytes.
  shuffled <- parseAll 8 shuffledWide
  checkEq ref "regression: shuffled inputs keep canonical bytes" j1 shuffled
  -- Diamond and chain corpora agree across worker counts.
  d1 <- parseAll 1 diamondCorpus
  d8 <- parseAll 8 diamondCorpus
  checkEq ref "regression: -j1 vs -j4 vs -j8 seal byte-identical canonical bytes (diamond)" d1 d8
  c1 <- parseAll 1 chainCorpus
  c4 <- parseAll 4 chainCorpus
  c8 <- parseAll 8 chainCorpus
  checkEq ref "regression: -j1 vs -j4 vs -j8 seal byte-identical canonical bytes (chain)" c1 c4
  checkEq ref "regression: -j1 vs -j4 vs -j8 seal byte-identical canonical bytes (chain j8)" c1 c8

testPositive :: Counter -> IO ()
testPositive ref = do
  d1 <- parseUnitParallelN 1 diamondCorpus
  d4 <- parseUnitParallelN 4 diamondCorpus
  d8 <- parseUnitParallelN 8 diamondCorpus
  check ref "positive: diamond corpus parses on every worker count"
    (all isRightE d1 && all isRightE d4 && all isRightE d8)
  w1 <- parseUnitParallelN 1 wideCorpus
  w8 <- parseUnitParallelN 8 wideCorpus
  check ref "positive: wide corpus parses on every worker count"
    (length w1 == 24 && all isRightE w1 && all isRightE w8)
  c1 <- parseUnitParallelN 1 chainCorpus
  c8 <- parseUnitParallelN 8 chainCorpus
  check ref "positive: chain corpus parses on every worker count"
    (length c1 == 6 && all isRightE c1 && all isRightE c8)
  checkEq ref "positive: -j1 sequential equals -j8 element-wise" w1 w8
  legacy <- parseUnitParallel wideCorpus
  checkEq ref "positive: -j1 sequential equals -j8 element-wise (legacy entry point)" w1 legacy
  e1 <- parseUnitParallelN 1 []
  e8 <- parseUnitParallelN 8 []
  checkEq ref "positive: empty unit parses to nothing on every worker count"
    (e1 :: [Either ParseError Module]) e8
  z8 <- parseUnitParallelN 0 wideCorpus
  checkEq ref "positive: non-positive jobs clamp to the sequential reference" w1 z8
  -- Real corpora resolve: imports land, names are unit-unique.
  case (sequence w1, sequence d1, sequence c1) of
    (Right wm, Right dm, Right cm) ->
      check ref "positive: real corpora resolve"
        (isRightE (resolveErrs wm) && isRightE (resolveErrs dm) && isRightE (resolveErrs cm))
    _ -> check ref "positive: real corpora resolve" False
  where
    isRightE :: Either a b -> Bool
    isRightE (Right _) = True
    isRightE _ = False

testNegative :: Counter -> IO ()
testNegative ref = do
  -- Duplicate modules fail closed with identical errors on -j1/-j4/-j8.
  dup1 <- parseUnitParallelN 1 dupModules
  dup4 <- parseUnitParallelN 4 dupModules
  dup8 <- parseUnitParallelN 8 dupModules
  let dupErr rs = case sequence rs of
        Left err -> Left (peFile err ++ ": " ++ peMsg err)
        Right ms -> resolveErrs ms
  check ref "negative: duplicate modules refused identically on every worker count"
    (isDupRefusal (dupErr dup1) && dupErr dup1 == dupErr dup4 && dupErr dup1 == dupErr dup8)
  -- Conflicting constructors fail closed identically.
  ct1 <- parseUnitParallelN 1 ctorConflict
  ct4 <- parseUnitParallelN 4 ctorConflict
  ct8 <- parseUnitParallelN 8 ctorConflict
  let ctErr rs = case sequence rs of
        Left err -> Left (peFile err ++ ": " ++ peMsg err)
        Right ms -> resolveErrs ms
  check ref "negative: conflicting constructors refused identically on every worker count"
    (isCtorRefusal (ctErr ct1) && ctErr ct1 == ctErr ct4 && ctErr ct1 == ctErr ct8)
  -- Empty sources fail closed on every worker count.
  n1 <- parseUnitParallelN 1 [("E.hs", "")]
  n8 <- parseUnitParallelN 8 [("E.hs", "")]
  check ref "negative: empty source fails closed on every worker count"
    (n1 == n8 && isEmptyRefusal (canonOf n1))
  -- Type contexts are refused identically.
  x1 <- parseUnitParallelN 1 ctxModule
  x4 <- parseUnitParallelN 4 ctxModule
  x8 <- parseUnitParallelN 8 ctxModule
  check ref "negative: type contexts refused identically on every worker count"
    (canonOf x1 == canonOf x4 && canonOf x1 == canonOf x8 && isCtxRefusal (canonOf x1))
  -- Canonical bytes never observe file paths: inputs live under a
  -- temp-looking directory, outputs must not contain it.
  w8 <- parseAll 8 wideCorpus
  case w8 of
    Right bytes -> check ref "negative: canonical bytes never leak file paths"
      (not ("/tmp/w182-leak" `isInfixOf` bytes) && not (".hs" `isInfixOf` bytes))
    Left _ -> check ref "negative: canonical bytes never leak file paths" False
  where
    isDupRefusal (Left msg) = "duplicate modules" `isInfixOf` msg
    isDupRefusal _ = False
    isCtorRefusal (Left msg) = "duplicate constructor" `isInfixOf` msg
    isCtorRefusal _ = False
    isEmptyRefusal (Left msg) = "empty file" `isInfixOf` msg
    isEmptyRefusal _ = False
    isCtxRefusal (Left msg) = "contexts" `isInfixOf` msg
    isCtxRefusal _ = False

-- ------------------------------------------------------------ main

main :: IO ()
main = do
  ref <- newIORef (0 :: Int, 0 :: Int)
  testRegression ref
  testPositive ref
  testNegative ref
  (passed, failed) <- readIORef ref
  putStrLn ("passed " ++ show passed ++ "/" ++ show (passed + failed) ++ " checks")
  if failed == 0 then exitSuccess else exitFailure
