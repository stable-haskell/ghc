-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for two-result arithmetic primops (slot quotrem,
-- Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * R (regression): @quotRemInt#@ \/ @quotRemWord#@ \/ @addIntC#@
--   \/ @subIntC#@ as an @MMultiAlt@ scrutinee were refused as a
--   staged multi primop; they now emit one division (or carry
--   pair) with both 64-bit results in @Fiber.w[0]@ \/ @w[1]@.
-- * + (positive): each primop over variable and literal operands
--   (the pinned corpus shapes: @quotRemInt# x -1@, @x 16@) emits;
--   @quotRemWord#@ carries @Long.divideUnsigned@ and
--   @quotRemInt#@ the exact MIN\/-1 overflow fault message in the
--   class bytes.
-- * - (negative): wrong result reps, wrong arity, a reference-lane
--   operand, and a spelling outside the family refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionQuotremCheck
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
unitName = "main"; moduleName = "QuotremCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
conD :: String -> MstgIdent
conD n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" n Nothing Nothing
tyId, pairCon :: MstgIdent
tyId = conD "Solo#"; pairCon = conD "(#,#)"
xId, yId, qId, rId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 2; qId = loc "q" 3; rId = loc "r" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
tupleCons :: [MstgDataCon]
tupleCons = [MstgDataCon pairCon tyId 1 2 (UnboxedLayout "tuple")]
-- | @entry a b -> case prim a b of (# q, r #) -> body@.
mkMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [String]
      -> MstgExpr -> MstgModule
mkMod prim args reps entryArgs binderReps body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = tupleCons, mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
    caseE = MCase scrut (b "ds" ["int"] 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) [b "q" binderReps 3, b "r" binderReps 4] body]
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
intArgs :: [MstgBinder]
intArgs = [b "x" ["int"] 1, b "y" ["int"] 2]
wordArgs :: [MstgBinder]
wordArgs = [b "x" ["word"] 1, b "y" ["word"] 2]
xy :: [MstgArg]
xy = [MVarArg xId, MVarArg yId]
checks :: [(String, Bool)]
checks =
  [ ("R-quotRemInt", isR (run (mkMod "quotRemInt#" xy ["int", "int"] intArgs ["int"] addQR)))
  , ("R-quotRemWord", has "divideUnsigned"
      (run (mkMod "quotRemWord#" xy ["word", "word"] wordArgs ["word"] w2iQ)))
  , ("R-addIntC", isR (run (mkMod "addIntC#" xy ["int", "int"] intArgs ["int"] addQR)))
  , ("R-subIntC", isR (run (mkMod "subIntC#" xy ["int", "int"] intArgs ["int"] addQR)))
  , ("+-quotRemInt-lit-neg1", has "quotRemInt#: signed quotient overflow"
      (run (mkMod "quotRemInt#" [MVarArg xId, intL "-1"] ["int", "int"] [b "x" ["int"] 1] ["int"] addQR)))
  , ("+-quotRemInt-lit16", isR
      (run (mkMod "quotRemInt#" [MVarArg xId, intL "16"] ["int", "int"] [b "x" ["int"] 1] ["int"] addQR)))
  , ("+-quotRemWord-lits", has "divideUnsigned"
      (run (mkMod "quotRemWord#" [intL "100", intL "7"] ["word", "word"] wordArgs ["word"] w2iQ)))
  , ("--quotRemInt-reps1", not (isR (run (mkMod "quotRemInt#" xy ["int"] intArgs ["int"] addQR))))
  , ("--quotRemInt-repsWord", not (isR (run (mkMod "quotRemInt#" xy ["word", "word"] intArgs ["int"] addQR))))
  , ("--quotRemWord-repsInt", not (isR (run (mkMod "quotRemWord#" xy ["int", "int"] wordArgs ["word"] w2iQ))))
  , ("--addIntC-reps1", not (isR (run (mkMod "addIntC#" xy ["int"] intArgs ["int"] addQR))))
  , ("--quotRemInt-arity1", not (isR (run (mkMod "quotRemInt#" [MVarArg xId] ["int", "int"] intArgs ["int"] addQR))))
  , ("--subIntC-arity3", not (isR (run (mkMod "subIntC#" (xy ++ [intL "1"]) ["int", "int"] intArgs ["int"] addQR))))
  , ("--ref-operand", not (isR (run (mkMod "quotRemInt#" xy ["int", "int"] [b "x" ["int"] 1, b "y" ["lifted"] 2] ["int"] addQR))))
  , ("--outside-family", not (isR (run (mkMod "quotRemFoo#" xy ["int", "int"] intArgs ["int"] addQR))))
  ]
main :: IO ()
main = do
  let failures = [n | (n, ok) <- checks, not ok]
  unless (null failures) $ do
    mapM_ (\n -> hPutStrLn stderr ("FAIL " ++ n)) failures
    exitFailure
  putStrLn ("JvmProductionQuotremCheck: " ++ show (length checks) ++ " checks passed")
