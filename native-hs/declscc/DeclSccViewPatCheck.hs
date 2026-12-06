-- SPDX-License-Identifier: Apache-2.0
-- | Live witness for view patterns (@(f -> p)@) in the DeclSCC frontend:
-- the toy 'ParallelUnitParser' and the real GHC 9.14 parser (via
-- 'GhcParserExtractor') must extract the same surface AST, and the
-- lowered program must evaluate.
--
-- See Note [View Pattern Desugaring] in 'SurfaceSyntax'.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DeclSccToMstg
import GhcParserExtractor (GhcParseError (..), parseHsUnitGhc)
import ParallelUnitParser (ParseError (..), parseModuleText)
import SurfaceSyntax (Module)
import qualified MstgEval as Ev

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

evalSrc :: String -> IO (Either String Integer)
evalSrc src = do
  r <- compileDeclUnit 1 [("M.hs", src)]
  return $ case r of
    Left err -> Left ("compile: " ++ err)
    Right du -> case Ev.evalModule (duModule du) (globalIdentFor "main") [] of
      Left err -> Left (show err)
      Right (Ev.VInt n) -> Right n
      Right other -> Left ("non-integer " ++ show other)

mustEval :: Counter -> String -> String -> Integer -> IO ()
mustEval ref name src want = do
  r <- evalSrc src
  case r of
    Right n | n == want -> check ref name True
    other -> do
      check ref name False
      hPutStrLn stderr ("  want " ++ show want ++ ", got " ++ show other)

-- | Both front ends extract the identical surface module.
mustAgree :: Maybe FilePath -> Counter -> String -> String -> IO ()
mustAgree lib ref name src = do
  r <- parseHsUnitGhc lib [("M.hs", src)]
  case (parseModuleText "M.hs" src, r) of
    (Right a, Right [b]) -> check ref name (sameMod a b)
    (Left e, _) -> check ref name False >> hPutStrLn stderr (peMsg e)
    (_, Left e) -> check ref name False >> hPutStrLn stderr (gpeMsg e)
    _ -> check ref name False
  where
    sameMod :: Module -> Module -> Bool
    sameMod a b = a == b

withMain :: [String] -> String -> String
withMain decls e = unlines (decls ++ ["main :: Int", "main = " ++ e])

hdr :: [String]
hdr =
  [ "module M where"
  , "data B = A Int | C"
  , "data P = P Int Int"
  , "mk :: Int -> B"
  , "mk n = if n > 0 then A n else C"
  , "plus :: Int -> Int -> Int"
  , "plus x y = x + y"
  ]

viewFn :: [String]
viewFn = hdr ++
  [ "f :: Int -> Int"
  , "f (mk -> A y) = y"
  , "f _ = 0"
  ]

-- | View patterns used to be refused by the extractor and a parse
-- error in the toy parser.
testRegression :: Maybe FilePath -> Counter -> IO ()
testRegression lib ref = do
  mustEval ref "regression: view pattern evaluates" (withMain viewFn "f 5") 5
  mustAgree lib ref "regression: toy parser and GHC extractor agree on view patterns"
    (withMain viewFn "f 5")

testPositive :: Maybe FilePath -> Counter -> IO ()
testPositive lib ref = do
  mustEval ref "positive: failed view falls through to next clause"
    (withMain viewFn "f 0") 0
  mustEval ref "positive: view pattern in case alternative" caseAlt 4
  mustEval ref "positive: case alternative falls through" caseMiss 9
  mustEval ref "positive: view sees binder to its left" leftBinder 7
  mustEval ref "positive: later clause after several view clauses" chained 1
  r <- parseHsUnitGhc lib [("M.hs", lam)]
  check ref "positive: GHC extractor lowers a view pattern in a lambda"
    (either (const False) (const True) r)
  mustAgree lib ref "positive: case-alternative views agree across front ends" caseAlt
  mustAgree lib ref "positive: nested views agree across front ends" leftBinder
  where
    caseAlt = withMain (hdr ++
        [ "g :: Int -> Int"
        , "g n = case n of"
        , "  (mk -> A y) -> y"
        , "  _ -> 9"
        ]) "g 4"
    caseMiss = withMain (hdr ++
        [ "g :: Int -> Int"
        , "g n = case n of"
        , "  (mk -> A y) -> y"
        , "  _ -> 9"
        ]) "g 0"
    leftBinder = withMain (hdr ++
      [ "h :: P -> Int"
      , "h (P a (plus a -> r)) = r"
      ]) "h (P 3 4)"
    chained = withMain (hdr ++
      [ "k :: Int -> Int"
      , "k (mk -> C) = 1"
      , "k (mk -> A y) = y"
      ]) "k 0"
    lam = withMain (hdr ++
      [ "l :: Int -> Int"
      , "l = \\(mk -> A y) -> y + 1"
      ]) "l 5"

testNegative :: Maybe FilePath -> Counter -> IO ()
testNegative _lib ref = do
  r1 <- evalSrc (withMain (hdr ++
    [ "bad :: P -> Int"
    , "bad (P (plus a -> r) a) = r"
    ]) "bad (P 1 2)")
  check ref "negative: view using a binder to its right is refused"
    (either ("rebinds" `isInfixOf`) (const False) r1)
  r2 <- evalSrc (withMain (hdr ++
    [ "bad :: Int -> Int"
    , "bad (mk -> 5) = 1"
    , "bad _ = 0"
    ]) "bad 1")
  check ref "negative: view result of the wrong type is refused"
    (either ("typecheck" `isInfixOf`) (const False) r2)
  r3 <- evalSrc (withMain (hdr ++
    [ "bad :: Int -> Int"
    , "bad (3 -> y) = y"
    ]) "bad 1")
  check ref "negative: non-function view expression is refused"
    (either ("typecheck" `isInfixOf`) (const False) r3)

main :: IO ()
main = do
  args <- getArgs
  let lib = case args of
        ("--ghc-libdir" : d : _) -> Just d
        _ -> Nothing
  ref <- newIORef (0, 0)
  testRegression lib ref
  testPositive lib ref
  testNegative lib ref
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  if f == 0 then return () else exitFailure
