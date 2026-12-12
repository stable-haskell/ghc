-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for wide and narrow quotRem primops (slot quotwide,
-- Goal 0037), through the public emitter only ('lowerProductionArchive'):
--
-- * R (regression): @quotRemWord2#@ and the narrow pairs
--   @quotRemInt8\/16\/32#@ \/ @quotRemWord8\/16\/32#@ as an
--   @MMultiAlt@ scrutinee were refused as a staged multi primop;
--   they now emit with both results in @Fiber.w[0]@ \/ @w[1]@.
-- * + (positive): each primop over variable and literal operands
--   (the pinned corpus shapes) emits; @quotRemWord2#@ carries
--   @Long.divideUnsigned@, the exact @"/ by zero"@ fault and the
--   @"quotRemWord2#: high word >= divisor"@ fault in the class bytes.
-- * - (negative): wrong result reps, wrong arity, a reference-lane
--   operand, and a spelling outside the family refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionQuotwideCheck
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
unitName = "main"; moduleName = "QuotwideCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
conD :: String -> MstgIdent
conD n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" n Nothing Nothing
tyId, pairCon :: MstgIdent
tyId = conD "Solo#"; pairCon = conD "(#,#)"
xId, yId, dId, qId, rId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 2; dId = loc "d" 3; qId = loc "q" 4; rId = loc "r" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
tupleCons :: [MstgDataCon]
tupleCons = [MstgDataCon pairCon tyId 1 2 (UnboxedLayout "tuple")]
-- | @entry a b -> case prim a b of (# q, r #) -> body@ (2-wide primop).
mkMod2 :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [String]
       -> MstgExpr -> MstgModule
mkMod2 prim args reps entryArgs binderReps body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = tupleCons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
    caseE = MCase scrut (b "ds" ["int"] 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) [b "q" binderReps 4, b "r" binderReps 5] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseE
        (Just [MstgRep "int"]) Nothing)
-- | @entry hi lo d -> case quotRemWord2# hi lo d of (# q, r #) -> body@.
mkMod3 :: [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod3 args reps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = tupleCons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp "quotRemWord2#") args (map MstgRep reps) Nothing
    caseE = MCase scrut (b "ds" ["word"] 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) [b "q" ["word"] 4, b "r" ["word"] 5] w2iQ]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseE
        (Just [MstgRep "int"]) Nothing)
addQR :: MstgExpr
addQR = MOp (MPrimOp "+#") [MVarArg qId, MVarArg rId] [MstgRep "int"] Nothing
w2iQ :: MstgExpr
w2iQ = MOp (MPrimOp "word2Int#") [MVarArg qId] [MstgRep "int"] Nothing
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
wordArgs :: [MstgBinder]
wordArgs = [b "x" ["word"] 1, b "y" ["word"] 2, b "d" ["word"] 3]
hld :: [MstgArg]
hld = [MVarArg xId, MVarArg yId, MVarArg dId]
xy :: [MstgArg]
xy = [MVarArg xId, MVarArg yId]
narrowArgs :: String -> [MstgBinder]
narrowArgs r = [b "x" [r] 1, b "y" [r] 2]
narrowRun :: String -> String -> Either String ProductionProgram
narrowRun prim r = run (mkMod2 prim xy [r, r] (narrowArgs r) [r] addQR)
checks :: [(String, Bool)]
checks =
  [ ("R-quotRemWord2", has "divideUnsigned" (run (mkMod3 hld ["word", "word"] wordArgs)))
  , ("R-quotRemWord2-divzero", has "/ by zero" (run (mkMod3 hld ["word", "word"] wordArgs)))
  , ("R-quotRemWord2-high", has "quotRemWord2#: high word >= divisor"
      (run (mkMod3 hld ["word", "word"] wordArgs)))
  , ("+-quotRemWord2-lits", has "divideUnsigned"
      (run (mkMod3 [intL "0", intL "100", intL "7"] ["word", "word"] wordArgs)))
  , ("+-quotRemInt8", isR (narrowRun "quotRemInt8#" "int8"))
  , ("+-quotRemInt16", isR (narrowRun "quotRemInt16#" "int16"))
  , ("+-quotRemInt32", isR (narrowRun "quotRemInt32#" "int32"))
  , ("+-quotRemWord8", isR (narrowRun "quotRemWord8#" "word8"))
  , ("+-quotRemWord16", isR (narrowRun "quotRemWord16#" "word16"))
  , ("+-quotRemWord32", isR (narrowRun "quotRemWord32#" "word32"))
  , ("+-quotRemInt8-lit", isR
      (run (mkMod2 "quotRemInt8#" [intL "-100", intL "7"] ["int8", "int8"]
              (narrowArgs "int8") ["int8"] addQR)))
  , ("--quotRemWord2-reps1", not (isR (run (mkMod3 hld ["word"] wordArgs))))
  , ("--quotRemWord2-repsInt", not (isR (run (mkMod3 hld ["int", "int"] wordArgs))))
  , ("--quotRemWord2-arity2", not (isR (run (mkMod3 xy ["word", "word"] wordArgs))))
  , ("--quotRemInt8-repsWord", not (isR (narrowRun "quotRemInt8#" "word8")))
  , ("--quotRemWord32-repsInt", not (isR (narrowRun "quotRemWord32#" "int32")))
  , ("--quotRemInt16-arity1", not (isR
      (run (mkMod2 "quotRemInt16#" [MVarArg xId] ["int16", "int16"]
              (narrowArgs "int16") ["int16"] addQR))))
  , ("--quotRemWord8-arity3", not (isR
      (run (mkMod2 "quotRemWord8#" (xy ++ [intL "1"]) ["word8", "word8"]
              (narrowArgs "word8") ["word8"] addQR))))
  , ("--ref-operand", not (isR
      (run (mkMod2 "quotRemInt8#" xy ["int8", "int8"]
              [b "x" ["int8"] 1, b "y" ["lifted"] 2] ["int8"] addQR))))
  , ("--outside-family", not (isR
      (run (mkMod2 "quotRemInt64#" xy ["int", "int"] (narrowArgs "int") ["int"] addQR))))
  ]
main :: IO ()
main = do
  case narrowRun "quotRemInt8#" "int8" of
    Left why -> hPutStrLn stderr why
    Right _ -> pure ()
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionQuotwideCheck: " ++ show (length checks) ++ " checks passed")
