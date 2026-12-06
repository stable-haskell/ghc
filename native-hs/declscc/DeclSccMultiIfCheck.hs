-- SPDX-License-Identifier: Apache-2.0
-- | Live witness for multi-way if (@if | g -> e | otherwise -> r@) in the
-- DeclSCC frontend: the toy 'ParallelUnitParser' and the real GHC 9.14
-- parser (via 'GhcParserExtractor') must extract the same surface AST,
-- and the lowered program must evaluate.
--
-- See Note [MultiWayIf Desugaring] in 'SurfaceSyntax'.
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

withMain :: [String] -> String -> String
withMain decls e = unlines (decls ++ ["main :: Int", "main = " ++ e])

hdr :: [String]
hdr = ["module M where", "data B = A Int | C"]

classify :: [String]
classify = hdr ++
  [ "sign :: Int -> Int"
  , "sign n = if | n > 0 -> 1"
  , "            | n < 0 -> 0 - 1"
  , "            | otherwise -> 0"
  ]

-- | Multi-way if used to be refused by the extractor and a parse error
-- in the toy parser.
testRegression :: Maybe FilePath -> Counter -> IO ()
testRegression lib ref = do
  mustEval ref "regression: multi-way if evaluates"
    (withMain classify "sign 5") 1
  mustAgree lib ref "regression: toy parser and GHC extractor agree on multi-way if"
    (withMain classify "sign 5")

testPositive :: Maybe FilePath -> Counter -> IO ()
testPositive lib ref = do
  mustEval ref "positive: later alternative taken" (withMain classify "sign (0 - 4)") (-1)
  mustEval ref "positive: otherwise alternative taken" (withMain classify "sign 0") 0
  mustEval ref "positive: pattern alternative binds over its rhs" pat 7
  mustAgree lib ref "positive: pattern alternatives agree across front ends" pat
  mustEval ref "positive: nested in an application argument" nested 3
  where
    pat = withMain (hdr ++
      [ "g :: B -> Int"
      , "g b = if | A n <- b -> n"
      , "         | otherwise -> 0"
      ]) "g (A 7)"
    nested = withMain (hdr ++
      [ "h :: Int -> Int"
      , "h k = k + (if | k > 1 -> 1 | otherwise -> 2)"
      ]) "h 2"

testNegative :: Maybe FilePath -> Counter -> IO ()
testNegative lib ref = do
  let open = withMain (hdr ++
        [ "f :: Int -> Int"
        , "f n = if | n > 0 -> 1"
        ]) "0"
  mustRefuseToy ref "negative: toy parser refuses multi-way if without otherwise"
    open "otherwise"
  mustRefuseGhc lib ref "negative: GHC extractor refuses multi-way if without otherwise"
    open "otherwise"
  mustRefuseGhc lib ref "negative: multi-qualifier multi-way if refused"
    (withMain (hdr ++
      [ "f :: Int -> Int"
      , "f n = if | n > 0, n < 5 -> 1 | otherwise -> 0"
      ]) "0") "multi-qualifier"
  r <- evalSrc (withMain (hdr ++
    [ "f :: Int -> Int"
    , "f n = if | n -> 1 | otherwise -> 0"
    ]) "f 1")
  check ref "negative: non-Bool multi-way if condition refused"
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
