-- SPDX-License-Identifier: Apache-2.0
-- | Live witness for as-pattern (@x\@p@) lowering in the DeclSCC
-- frontend: parse, resolve, typecheck, lower to MSTG, evaluate.
--
-- See Note [As-Pattern Desugaring] in 'DeclSccToMstg'.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DeclSccToMstg
import qualified MstgEval as Ev

type Counter = IORef (Int, Int)

check :: Counter -> String -> Bool -> IO ()
check ref name ok = do
  modifyIORef' ref (\(p, f) -> if ok then (p + 1, f) else (p, f + 1))
  if ok
    then putStrLn ("ok - " ++ name)
    else hPutStrLn stderr ("FAIL - " ++ name)

-- | Evaluate @main@ to an integer, or the loud refusal.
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

mustRefuse :: Counter -> String -> String -> (String -> Bool) -> IO ()
mustRefuse ref name src ok = do
  r <- evalSrc src
  case r of
    Left err -> check ref name (ok err)
    Right n -> do
      check ref name False
      hPutStrLn stderr ("  invented value " ++ show n)

rose :: [String]
rose =
  [ "module M where"
  , "data Rose = Node Int Forest"
  , "data Forest = NilF | ConsF Rose Forest"
  ]

-- | A clause that nests a constructor under an as-pattern used to be
-- a parse error (@\@@ is not a pattern token), so no program could
-- name a sub-structure it also destructures.
testRegression :: Counter -> IO ()
testRegression ref =
  mustEval ref "regression: as-pattern names a nested constructor field" src 12
  where
    src = unlines $ rose ++
      [ "firstOr :: Forest -> Int"
      , "firstOr f@(ConsF (Node n _) _) = n + size f"
      , "firstOr _ = 0"
      , "size :: Forest -> Int"
      , "size NilF = 0"
      , "size (ConsF (Node n _) rest) = n + size rest"
      , "main :: Int"
      , "main = firstOr (ConsF (Node 4 NilF) (ConsF (Node 4 NilF) NilF))"
      ]

testPositive :: Counter -> IO ()
testPositive ref = do
  mustEval ref "positive: as-pattern on a variable-field constructor" flatSrc 8
  mustEval ref "positive: as-pattern failure falls to the later clause" missSrc 0
  mustEval ref "positive: as-pattern over a literal" litSrc 11
  mustEval ref "positive: as-pattern inside a nested field" innerSrc 7
  mustEval ref "positive: as-pattern in a case alternative" caseSrc 14
  mustEval ref "positive: as-pattern over a wildcard binds the scrutinee" wildSrc 5
  where
    flatSrc = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val r@(Node n _) = n + n + roseN r"
      , "roseN :: Rose -> Int"
      , "roseN (Node k _) = k - 1"
      , "main :: Int"
      , "main = val (Node 3 NilF)"
      ]
    missSrc = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val r@(Node 5 _) = 100"
      , "val _ = 0"
      , "main :: Int"
      , "main = val (Node 3 NilF)"
      ]
    litSrc = unlines
      [ "module M where"
      , "pick :: Int -> Int"
      , "pick n@1 = n + 10"
      , "pick n = n"
      , "main :: Int"
      , "main = pick 1"
      ]
    innerSrc = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val (Node n f@(ConsF _ NilF)) = n + size f"
      , "val (Node n _) = 0"
      , "size :: Forest -> Int"
      , "size NilF = 0"
      , "size (ConsF (Node k _) rest) = k + size rest"
      , "main :: Int"
      , "main = val (Node 3 (ConsF (Node 4 NilF) NilF))"
      ]
    caseSrc = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val t = case t of"
      , "  whole@(Node n (ConsF _ _)) -> n + count whole"
      , "  Node n _ -> 0"
      , "count :: Rose -> Int"
      , "count (Node _ f) = size f"
      , "size :: Forest -> Int"
      , "size NilF = 0"
      , "size (ConsF (Node k _) rest) = k + size rest"
      , "main :: Int"
      , "main = val (Node 3 (ConsF (Node 11 NilF) NilF))"
      ]
    wildSrc = unlines
      [ "module M where"
      , "keep :: Int -> Int"
      , "keep w@_ = w"
      , "main :: Int"
      , "main = keep 5"
      ]

testNegative :: Counter -> IO ()
testNegative ref = do
  mustRefuse ref "negative: as-pattern over an unknown constructor refused"
    unknown ("unknown constructor" `isInfixOf`)
  mustRefuse ref "negative: ill-typed as-binder use refused"
    ill ("typecheck" `isInfixOf`)
  mustRefuse ref "negative: qualified as-binder refused"
    qual ("pattern" `isInfixOf`)
  mustRefuse ref "negative: inexhaustive as-pattern is refused at runtime"
    inexhaustive ("no matching" `isInfixOf`)
  where
    unknown = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val r@(NoSuch n) = n"
      , "main :: Int"
      , "main = 0"
      ]
    ill = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val r@(Node n _) = r"
      , "main :: Int"
      , "main = 0"
      ]
    qual = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val M.r@(Node n _) = n"
      , "main :: Int"
      , "main = 0"
      ]
    inexhaustive = unlines $ rose ++
      [ "val :: Rose -> Int"
      , "val r@(Node n (ConsF _ _)) = n"
      , "main :: Int"
      , "main = val (Node 1 NilF)"
      ]

main :: IO ()
main = do
  ref <- newIORef (0, 0)
  testRegression ref
  testPositive ref
  testNegative ref
  (p, f) <- readIORef ref
  putStrLn ("passed " ++ show p ++ "/" ++ show (p + f) ++ " checks")
  if f == 0 then return () else exitFailure
