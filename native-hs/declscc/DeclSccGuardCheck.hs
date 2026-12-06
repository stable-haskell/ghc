-- SPDX-License-Identifier: Apache-2.0
-- | Live witness for boolean guards (@| g = e@) in the DeclSCC
-- frontend: both front ends (the toy 'ParallelUnitParser' and the real
-- GHC 9.14 parser via 'GhcParserExtractor') must produce the same
-- surface AST, and the lowered program must evaluate.
--
-- See Note [Boolean Guard Desugaring] in 'SurfaceSyntax'.
module Main (main) where

import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import DeclSccToMstg
import GhcParserExtractor (GhcParseError (..), parseHsUnitGhc)
import ParallelUnitParser (ParseError (..), parseModuleText)
import SurfaceSyntax (Decl (..), Expr (..), Module (..))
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

-- | The toy parser has no @where@; the GHC extractor must nest it as
-- one 'ELet' around the entire 'EIf' guard chain.
mustWhereNest :: Maybe FilePath -> Counter -> String -> String -> IO ()
mustWhereNest lib ref name src = do
  r <- parseHsUnitGhc lib [("M.hs", src)]
  case r of
    Right [m] -> check ref name (any nested (modDecls m))
    _ -> check ref name False
  where
    nested d = case d of
      DVal "g" [(_, ELet [("lim", _)] (EIf _ _ _))] -> True
      _ -> False

sign :: [String]
sign =
  [ "module M where"
  , "sign :: Int -> Int"
  , "sign n"
  , "  | n < 0 = 0 - 1"
  , "  | n == 0 = 0"
  , "  | otherwise = 1"
  ]

signMain :: String -> String
signMain arg = unlines (sign ++ ["main :: Int", "main = sign (" ++ arg ++ ")"])

-- | A guarded clause used to be refused by the real front end and a
-- parse error in the toy one (@|@ is not a pattern), so no program
-- could branch on a condition without @if@.
testRegression :: Maybe FilePath -> Counter -> IO ()
testRegression lib ref = do
  mustEval ref "regression: guarded clause evaluates" (signMain "5") 1
  mustAgree lib ref "regression: toy parser and GHC extractor agree on guards"
    (signMain "5")

testPositive :: Maybe FilePath -> Counter -> IO ()
testPositive lib ref = do
  mustEval ref "positive: first guard taken" (signMain "0 - 4") (-1)
  mustEval ref "positive: middle guard taken" (signMain "0") 0
  mustEval ref "positive: guards after constructor patterns" conSrc 7
  mustEval ref "positive: guarded case-free multi-clause fallthrough" clauseSrc 3
  mustWhereNest lib ref "positive: where scopes over the whole guard chain" whereSrc
  where
    conSrc = unlines
      [ "module M where"
      , "data P = P Int Int"
      , "pick :: P -> Int"
      , "pick (P a b)"
      , "  | a > b = a"
      , "  | otherwise = b"
      , "main :: Int"
      , "main = pick (P 3 7)"
      ]
    -- A clause whose guards all end in otherwise never falls through;
    -- the later clause is reached via its pattern, not guard failure.
    clauseSrc = unlines
      [ "module M where"
      , "f :: Int -> Int"
      , "f 0 = 3"
      , "f n | n > 0 = 1"
      , "    | otherwise = 2"
      , "main :: Int"
      , "main = f 0"
      ]
    whereSrc = unlines
      [ "module M where"
      , "g :: Int -> Int"
      , "g n"
      , "  | n > lim = lim"
      , "  | otherwise = n"
      , "  where lim = 9"
      , "main :: Int"
      , "main = g 20"
      ]

testNegative :: Maybe FilePath -> Counter -> IO ()
testNegative lib ref = do
  mustRefuseToy ref "negative: toy parser refuses guards without otherwise"
    open "otherwise"
  mustRefuseGhc lib ref "negative: GHC extractor refuses guards without otherwise"
    open "otherwise"
  mustRefuseGhc lib ref "negative: pattern guard refused by GHC extractor"
    patGuard "pattern guards"
  mustRefuseGhc lib ref "negative: multi-qualifier guard refused by GHC extractor"
    multi "multi-qualifier"
  mustRefuseToy ref "negative: guard without = refused"
    noEq "expected"
  r <- evalSrc ill
  check ref "negative: ill-typed guard condition refused"
    (either ("typecheck" `isInfixOf`) (const False) r)
  where
    open = unlines
      [ "module M where"
      , "f :: Int -> Int"
      , "f n | n > 0 = 1"
      , "main :: Int"
      , "main = f 1"
      ]
    patGuard = unlines
      [ "module M where"
      , "data B = A Int | C"
      , "f :: B -> Int"
      , "f b | A n <- b = n"
      , "    | otherwise = 0"
      , "main :: Int"
      , "main = 0"
      ]
    multi = unlines
      [ "module M where"
      , "f :: Int -> Int"
      , "f n | n > 0, n < 5 = 1"
      , "    | otherwise = 0"
      , "main :: Int"
      , "main = 0"
      ]
    noEq = unlines
      [ "module M where"
      , "f :: Int -> Int"
      , "f n | n > 0"
      , "main :: Int"
      , "main = 0"
      ]
    ill = unlines
      [ "module M where"
      , "f :: Int -> Int"
      , "f n | n = 1"
      , "     | otherwise = 0"
      , "main :: Int"
      , "main = 0"
      ]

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
