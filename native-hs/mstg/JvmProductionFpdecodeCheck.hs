-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for FP decode primops (slot fpdecode,
-- Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * R (regression): @decodeFloat_Int#@ and @decodeDouble_Int64#@
--   as an @MMultiAlt@ scrutinee were refused as a staged multi
--   primop; they now emit both exact production RTS decodes with
--   mantissa in @Fiber.w[0]@ and exponent in @w[1]@.
-- * + (positive): each primop over a variable and a literal
--   operand (the pinned corpus shapes: @decodeFloat_Int# ww@
--   with @result_reps [int,int]@, @decodeDouble_Int64# x#@ with
--   @[int64,int]@) emits and carries the exact
--   @RealFastOps.decode*@ helper names in the class bytes.
-- * - (negative): wrong result reps, wrong arity, a
--   reference-lane operand, a wrong-width or non-canonical
--   literal, and spellings outside the family refuse
--   fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionFpdecodeCheck
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "FpdecodeCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
conD :: String -> MstgIdent
conD n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" n Nothing Nothing
tyId, pairCon :: MstgIdent
tyId = conD "Solo#"; pairCon = conD "(#,#)"
xId, mId, eId :: MstgIdent
xId = loc "x" 1; mId = loc "m" 2; eId = loc "e" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
tupleCons :: [MstgDataCon]
tupleCons = [MstgDataCon pairCon tyId 1 2 (UnboxedLayout "tuple")]
-- | @entry a -> case prim a of (# m, e #) -> m + e@.
mkMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [String]
      -> MstgModule
mkMod prim args reps entryArgs binderReps = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = tupleCons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
    body = MOp (MPrimOp "+#") [MVarArg mId, MVarArg eId] [MstgRep "int"] Nothing
    caseE = MCase scrut (b "ds" ["int"] 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) [b "m" (take 1 binderReps) 2, b "e" (drop 1 binderReps) 3] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseE
        (Just [MstgRep "int"]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
isR :: Either String ProductionProgram -> Bool
isR (Right _) = True; isR (Left _) = False
has :: String -> Either String ProductionProgram -> Bool
has needle (Right prog) = hasUtf8 needle prog
has _ (Left _) = False
floatArgs, doubleArgs :: [MstgBinder]
floatArgs = [b "x" ["float"] 1]
doubleArgs = [b "x" ["double"] 1]
xArg :: [MstgArg]
xArg = [MVarArg xId]
checks :: [(String, Bool)]
checks =
  [ ("R-decodeFloat_Int", has "decodeFloatMantissa"
      (run (mkMod "decodeFloat_Int#" xArg ["int", "int"] floatArgs ["int", "int"])))
  , ("R-decodeDouble_Int64", has "decodeDoubleMantissa"
      (run (mkMod "decodeDouble_Int64#" xArg ["int64", "int"] doubleArgs ["int64", "int"])))
  , ("+-decodeFloat-exponent-helper", has "decodeFloatExponent"
      (run (mkMod "decodeFloat_Int#" xArg ["int", "int"] floatArgs ["int", "int"])))
  , ("+-decodeDouble-exponent-helper", has "decodeDoubleExponent"
      (run (mkMod "decodeDouble_Int64#" xArg ["int64", "int"] doubleArgs ["int64", "int"])))
  , ("+-decodeFloat-lit", has "decodeFloatMantissa"
      (run (mkMod "decodeFloat_Int#" [MLitArg (FloatBits "3f800000")] ["int", "int"] floatArgs ["int", "int"])))
  , ("+-decodeDouble-lit", has "decodeDoubleMantissa"
      (run (mkMod "decodeDouble_Int64#" [MLitArg (DoubleBits "3ff0000000000000")] ["int64", "int"] doubleArgs ["int64", "int"])))
  , ("--decodeFloat-reps1", not (isR (run (mkMod "decodeFloat_Int#" xArg ["int"] floatArgs ["int", "int"]))))
  , ("--decodeFloat-repsSwap", not (isR (run (mkMod "decodeFloat_Int#" xArg ["int64", "int"] floatArgs ["int", "int"]))))
  , ("--decodeDouble-repsInt", not (isR (run (mkMod "decodeDouble_Int64#" xArg ["int", "int"] doubleArgs ["int64", "int"]))))
  , ("--decodeDouble-reps1", not (isR (run (mkMod "decodeDouble_Int64#" xArg ["int64"] doubleArgs ["int64", "int"]))))
  , ("--decodeFloat-arity0", not (isR (run (mkMod "decodeFloat_Int#" [] ["int", "int"] floatArgs ["int", "int"]))))
  , ("--decodeDouble-arity2", not (isR (run (mkMod "decodeDouble_Int64#" (xArg ++ xArg) ["int64", "int"] doubleArgs ["int64", "int"]))))
  , ("--ref-operand", not (isR (run (mkMod "decodeFloat_Int#" xArg ["int", "int"] [b "x" ["lifted"] 1] ["int", "int"]))))
  , ("--outside-family", not (isR (run (mkMod "decodeDouble_2Int#" xArg ["int64", "int"] doubleArgs ["int64", "int"]))))
  , ("--invented-spelling", not (isR (run (mkMod "decodeFloat_Int64#" xArg ["int", "int"] floatArgs ["int", "int"]))))
  , ("--float-doublebits", not (isR (run (mkMod "decodeFloat_Int#" [MLitArg (DoubleBits "3ff0000000000000")] ["int", "int"] floatArgs ["int", "int"]))))
  , ("--double-floatbits", not (isR (run (mkMod "decodeDouble_Int64#" [MLitArg (FloatBits "3f800000")] ["int64", "int"] doubleArgs ["int64", "int"]))))
  , ("--double-uppercase-bits", not (isR (run (mkMod "decodeDouble_Int64#" [MLitArg (DoubleBits "3FF0000000000000")] ["int64", "int"] doubleArgs ["int64", "int"]))))
  , ("--float-short-bits", not (isR (run (mkMod "decodeFloat_Int#" [MLitArg (FloatBits "3f80000")] ["int", "int"] floatArgs ["int", "int"]))))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionFpdecodeCheck: " ++ show (length checks) ++ " checks passed")
