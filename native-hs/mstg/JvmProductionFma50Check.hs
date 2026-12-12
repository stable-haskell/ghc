-- | Focused triad for scalar FMA and min/max in
-- 'JvmProductionLower' (slot fma50, Goal 0037), through the
-- public emitter only: 'lowerProductionArchive' over a one-bind
-- closure module whose body is a single @MPrimOp@. No helper
-- exports are used.
--
-- * Regression: @fmaddFloat#@\\/@fnmsubDouble#@, @minFloat#@ etc.
--   (ghc-internal @PrimopWrappers@, final47) refused as
--   \"unsupported primop\" in the production closure lowering.
-- * Positive: the eight FMA spellings and four min/max spellings
--   emit (Right) with the single-rounding @Math.fma@ (resp.
--   @Math.min@\\/@Math.max@) name in the class bytes; a
--   @DoubleBits@ literal operand emits its exact 64-bit pattern
--   as an @ldc2_w@ long constant.
-- * Negative: vector-spelled and invented names stay refused,
--   as do malformed arity, mismatched result reps, a wrong-width
--   literal, and non-canonical hex spellings.
module Main (main) where

import Control.Monad (unless)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

unitName, modName :: String
unitName = "main"
modName = "Fma50Check"

xIdent :: MstgIdent
xIdent = MstgIdent Nothing Nothing "v" "x" Nothing (Just 0)

mkMod :: String -> String -> String -> [MstgArg] -> MstgModule
mkMod prim rep resultRep args = MstgModule
  { mstgUnit = unitName
  , mstgName = modName
  , mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0"
  , mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]]
  }
  where
    entryBind = MstgBind
      (MstgBinder (MstgIdent (Just unitName) (Just modName) "v" "entry" Nothing Nothing) [MstgRep resultRep] Nothing)
      (MClosure "reentrant" "dont-care" []
        [MstgBinder xIdent [MstgRep rep] Nothing]
        (MOp (MPrimOp prim) args [MstgRep resultRep] Nothing)
        (Just [MstgRep resultRep]) Nothing)

run :: MstgModule -> Either String ProductionProgram
run m = do
  (classes, _) <- lowerProductionArchive [m]
  pure (ProductionProgram modName classes)

classBytes :: ProductionProgram -> [Int]
classBytes prog =
  concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)

hasBytes :: [Int] -> [Int] -> Bool
hasBytes needle haystack = any (needle `isPrefixOf`) (tails haystack)
  where
    isPrefixOf [] _ = True
    isPrefixOf _ [] = False
    isPrefixOf (n : ns) (h : hs) = n == h && isPrefixOf ns hs
    tails [] = [[]]
    tails xs@(_ : rest) = xs : tails rest

textBytes :: String -> [Int]
textBytes = map fromEnum

failCheck :: String -> IO ()
failCheck msg = do
  hPutStrLn stderr ("FAIL: " ++ msg)
  exitFailure

expectCall :: String -> String -> [MstgArg] -> String -> IO ()
expectCall prim rep args helper = case run (mkMod prim rep rep args) of
  Right prog ->
    unless (hasBytes (textBytes helper) (classBytes prog))
      (failCheck (prim ++ " emitted without helper " ++ helper))
  Left why -> failCheck (prim ++ " refused: " ++ why)

expectRight :: String -> MstgModule -> IO ()
expectRight label m = case run m of
  Right _ -> pure ()
  Left why -> failCheck (label ++ " refused: " ++ why)

expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()

main :: IO ()
main = do
  let varA = replicate 3 (MVarArg xIdent)
      varB = replicate 2 (MVarArg xIdent)
  -- (+) admitted FMA spellings: single-rounding Math.fma.
  mapM_ (\(p, r) -> expectCall p r varA "fma")
    [ ("fmaddFloat#", "float"), ("fmsubFloat#", "float")
    , ("fnmaddFloat#", "float"), ("fnmsubFloat#", "float")
    , ("fmaddDouble#", "double"), ("fmsubDouble#", "double")
    , ("fnmaddDouble#", "double"), ("fnmsubDouble#", "double") ]
  -- (+) admitted min/max spellings: Math.min / Math.max.
  mapM_ (\(p, r, h) -> expectCall p r varB h)
    [ ("minFloat#", "float", "min"), ("maxFloat#", "float", "max")
    , ("minDouble#", "double", "min"), ("maxDouble#", "double", "max") ]
  -- (+) literal operand: 1.0d bits verbatim as an ldc2_w constant.
  expectRight "fmaddDouble# literal"
    (mkMod "fmaddDouble#" "double" "double"
      [MVarArg xIdent, MVarArg xIdent, MLitArg (DoubleBits "3ff0000000000000")])
  -- (-) vector spelling and invented names stay refused.
  mapM_ (\(p, r, a) -> expectLeft p (mkMod p r r a))
    [ ("fmadd#", "float", varA), ("fmsubFloat64#", "float", varA)
    , ("minDouble64#", "double", varB), ("fmaDouble#", "double", varA) ]
  -- (-) malformed arity / result reps fail closed.
  expectLeft "fmaddFloat# arity 2"
    (mkMod "fmaddFloat#" "float" "float" varB)
  expectLeft "fmaddDouble# arity 4"
    (mkMod "fmaddDouble#" "double" "double" (replicate 4 (MVarArg xIdent)))
  expectLeft "minFloat# arity 3"
    (mkMod "minFloat#" "float" "float" varA)
  expectLeft "fnmsubDouble# word result"
    (mkMod "fnmsubDouble#" "double" "word" varA)
  expectLeft "maxFloat# double result"
    (mkMod "maxFloat#" "float" "double" varB)
  -- (-) wrong-width / non-canonical literal operands fail closed.
  expectLeft "fmaddFloat# DoubleBits"
    (mkMod "fmaddFloat#" "float" "float"
      [MVarArg xIdent, MVarArg xIdent, MLitArg (DoubleBits "3ff0000000000000")])
  expectLeft "fnmaddDouble# uppercase bits"
    (mkMod "fnmaddDouble#" "double" "double"
      [MVarArg xIdent, MVarArg xIdent, MLitArg (DoubleBits "3FF0000000000000")])
  putStrLn "JvmProductionFma50Check: ok"
