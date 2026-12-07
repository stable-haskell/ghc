-- SPDX-License-Identifier: Apache-2.0
-- | Live witness for LambdaCase (@\case@ and @\cases@) in the DeclSCC
-- frontend: the toy 'ParallelUnitParser' and the real GHC 9.14 parser
-- (via 'GhcParserExtractor') must extract the same surface AST, and the
-- lowered program must evaluate.
--
-- See Note [LambdaCase Desugaring] in 'SurfaceSyntax'.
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

caseFn :: [String]
caseFn = hdr ++
  [ "f :: B -> Int"
  , "f = \\case"
  , "  A n -> n + 1"
  , "  C -> 0"
  ]

casesFn :: [String]
casesFn = hdr ++
  [ "g :: B -> Int -> Int"
  , "g = \\cases"
  , "  (A n) m -> n + m"
  , "  C m -> m"
  ]

-- | @\case@ was a parse error in the toy parser and @\cases@ was
-- refused by the extractor.
testRegression :: Maybe FilePath -> Counter -> IO ()
testRegression lib ref = do
  mustEval ref "regression: \\case evaluates" (withMain caseFn "f (A 4)") 5
  mustAgree lib ref "regression: toy parser and GHC extractor agree on \\case"
    (withMain caseFn "f (A 4)")
  mustEval ref "regression: \\cases evaluates" (withMain casesFn "g (A 4) 3") 7
  mustAgree lib ref "regression: toy parser and GHC extractor agree on \\cases"
    (withMain casesFn "g (A 4) 3")

testPositive :: Maybe FilePath -> Counter -> IO ()
testPositive lib ref = do
  mustEval ref "positive: \\case second alternative" (withMain caseFn "f C") 0
  mustEval ref "positive: \\cases second alternative" (withMain casesFn "g C 9") 9
  mustEval ref "positive: \\case with semicolon-separated alternatives" semi 10
  mustAgree lib ref "positive: semicolon-separated alternatives agree across front ends" semi
  mustEval ref "positive: \\case with a wildcard alternative" wild 3
  mustEval ref "positive: free lamArg1 in a later alternative is not captured"
    capture 41
  mustAgree lib ref "positive: capture-avoiding binder agrees across front ends" capture
  where
    semi = withMain (hdr ++
      [ "k :: Int -> Int"
      , "k = \\case 1 -> 10; _ -> 20"
      ]) "k 1"
    wild = withMain (hdr ++
      [ "w :: B -> Int"
      , "w = \\case A _ -> 2; _ -> 3"
      ]) "w C"
    capture = withMain (hdr ++
      [ "lamArg1 :: Int"
      , "lamArg1 = 41"
      , "h :: B -> Int"
      , "h = \\case"
      , "  C -> 0"
      , "  A _ -> lamArg1"
      ]) "h (A 0)"

testNegative :: Maybe FilePath -> Counter -> IO ()
testNegative lib ref = do
  let mixed = withMain (hdr ++
        [ "g :: B -> Int -> Int"
        , "g = \\cases"
        , "  (A n) m -> n + m"
        , "  C -> 0"
        ]) "0"
  mustRefuseGhc lib ref "negative: GHC extractor refuses mixed-arity \\cases"
    mixed "same number"
  mustRefuseToy ref "negative: toy parser refuses mixed-arity \\cases"
    mixed "same number"
  mustRefuseToy ref "negative: toy parser refuses \\cases with no patterns"
    (withMain (hdr ++ ["g :: Int", "g = \\cases", "  -> 1"]) "0") "expected pattern"
  r <- evalSrc (withMain (hdr ++
    [ "f :: B -> Int"
    , "f = \\case"
    , "  A n -> n"
    , "  C -> C"
    ]) "f C")
  check ref "negative: ill-typed \\case alternative refused"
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
