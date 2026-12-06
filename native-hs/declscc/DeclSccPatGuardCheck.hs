-- SPDX-License-Identifier: Apache-2.0
-- | Live witness for pattern guards (@| Just x <- e = r@) in the
-- DeclSCC frontend: the toy 'ParallelUnitParser' and the real GHC 9.14
-- parser (via 'GhcParserExtractor') must extract the same surface AST,
-- and the lowered program must evaluate.
--
-- See Note [Pattern Guard Desugaring] in 'SurfaceSyntax'.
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

-- | The toy parser refuses the source with a message matching the test.
mustRefuseToy :: Counter -> String -> String -> String -> IO ()
mustRefuseToy ref name src needle =
  case parseModuleText "M.hs" src of
    Left e -> check ref name (needle `isInfixOf` peMsg e)
    Right _ -> check ref name False

-- | The real GHC front end refuses the source with a matching message.
mustRefuseGhc :: Maybe FilePath -> Counter -> String -> String -> String -> IO ()
mustRefuseGhc lib ref name src needle = do
  r <- parseHsUnitGhc lib [("M.hs", src)]
  case r of
    Left e -> check ref name (needle `isInfixOf` gpeMsg e)
    Right _ -> check ref name False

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

base :: [String]
base =
  [ "module M where"
  , "data B = A Int | C"
  , "val :: B -> Int"
  , "val b"
  , "  | A n <- b = n"
  , "  | otherwise = 0 - 1"
  ]

withMain :: [String] -> String -> String
withMain decls e = unlines (decls ++ ["main :: Int", "main = " ++ e])

-- | Pattern guards used to be refused by the extractor and a parse
-- error in the toy parser.
testRegression :: Maybe FilePath -> Counter -> IO ()
testRegression lib ref = do
  mustEval ref "regression: pattern guard evaluates"
    (withMain base "val (A 5)") 5
  mustAgree lib ref "regression: toy parser and GHC extractor agree on pattern guards"
    (withMain base "val (A 5)")

testPositive :: Maybe FilePath -> Counter -> IO ()
testPositive lib ref = do
  mustEval ref "positive: failed pattern guard falls to otherwise"
    (withMain base "val C") (-1)
  mustEval ref "positive: pattern guard mixes with boolean guards" mixed 12
  mustEval ref "positive: pattern variables scope over the taken rhs" nested 9
  mustAgree lib ref "positive: mixed guards agree across front ends" mixed
  where
    mixed = withMain
      [ "module M where"
      , "data B = A Int | C"
      , "h :: Int -> B -> Int"
      , "h k b"
      , "  | k > 100 = 0"
      , "  | A n <- b = n + k"
      , "  | otherwise = k"
      ] "h 5 (A 7)"
    nested = withMain
      [ "module M where"
      , "data B = A Int | C"
      , "data W = W B"
      , "u :: W -> Int"
      , "u w"
      , "  | W (A n) <- w = n"
      , "  | otherwise = 0"
      ] "u (W (A 9))"

testNegative :: Maybe FilePath -> Counter -> IO ()
testNegative lib ref = do
  mustRefuseToy ref "negative: toy parser refuses a pattern guard without otherwise"
    (withMain (take 5 base) "0") "otherwise"
  mustRefuseGhc lib ref "negative: GHC extractor refuses a pattern guard without otherwise"
    (withMain (take 5 base) "0") "otherwise"
  mustRefuseGhc lib ref "negative: multi-qualifier pattern guard still refused"
    (withMain
      [ "module M where"
      , "data B = A Int | C"
      , "f :: B -> Int"
      , "f b | A n <- b, n > 0 = n"
      , "    | otherwise = 0"
      ] "0") "multi-qualifier"
  r <- evalSrc (withMain
    [ "module M where"
    , "data B = A Int | C"
    , "f :: Int -> Int"
    , "f x | A n <- x = n"
    , "    | otherwise = 0"
    ] "f 1")
  check ref "negative: ill-typed pattern guard scrutinee refused"
    (either ("typecheck" `isInfixOf`) (const False) r)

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
