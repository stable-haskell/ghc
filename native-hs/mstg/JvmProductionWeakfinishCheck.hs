-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for @finalizeWeak#@ as a real @[int,lifted]@ tuple
-- return through the public emitter only ('lowerProductionArchive'),
-- Goal 0037:
-- * Regression: probe22 @Weak.finalize1@ \/ @ForeignPtr@ scrutinees
--   refused ("multi-return [int,lifted] reader").
-- * Positive: multi scrutinee and tail emit the production RTS leg
--   @Weak.finalizeExplicit@ and deliver w[0]\/r[0] via RETURN.
-- * Negative: reps, arity, state token, weak lane\/shape refuse.
-- Integration note: positives require the integrator wiring of
-- 'lowerFinalizeWeak' at the MOp callsites (tail and multi) and
-- removal of the prior rejection in 'lowerWeakOps'.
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
unitName = "main"; moduleName = "WeakfinishCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
pairCon :: MstgIdent
pairCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing
voidG :: MstgIdent
voidG = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
va :: String -> Integer -> MstgArg
va n o = MVarArg (loc n o)
voidArg :: MstgArg
voidArg = MVarArg voidG
weakBinders :: [MstgBinder]
weakBinders = [b "w" ["unlifted"] 1]
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    body = MCase scrut (b "ds" ["lifted"] 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt pairCon) [b "flag" ["int"] 7, b "x" ["lifted"] 8]
        (MVar (loc "x" 8))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "lifted"]) Nothing)
mkModTail :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkModTail prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    body = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep resReps)) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: exact RTS leg, multi and tail.
  expectCall "finalizeWeak-multi" (mkMod "finalizeWeak#" ["int", "lifted"]
    [va "w" 1, voidArg] weakBinders)
    ["ghcjvm/rts/Weak", "finalizeExplicit", "pushContinuation"]
  expectCall "finalizeWeak-tail" (mkModTail "finalizeWeak#" ["int", "lifted"]
    [va "w" 1, voidArg] weakBinders)
    ["ghcjvm/rts/Weak", "finalizeExplicit"]
  expectCall "finalizeWeak-voidrep" (mkMod "finalizeWeak#"
    ["void", "int", "lifted"] [va "w" 1, voidArg] weakBinders)
    ["finalizeExplicit"]
  -- (-) malformed in-family shapes refuse with the family named.
  expectLeft "finalizeWeak-reps" (runMod (mkMod "finalizeWeak#" ["lifted"]
    [va "w" 1, voidArg] weakBinders)) "primop result reps"
  expectLeft "finalizeWeak-reps2" (runMod (mkMod "finalizeWeak#"
    ["int", "unlifted"] [va "w" 1, voidArg] weakBinders)) "result reps"
  expectLeft "finalizeWeak-arity" (runMod (mkMod "finalizeWeak#" ["int", "lifted"]
    [va "w" 1] weakBinders)) "weak finalizeWeak# arity"
  expectLeft "finalizeWeak-extra" (runMod (mkMod "finalizeWeak#" ["int", "lifted"]
    [va "w" 1, va "w" 1, voidArg] weakBinders)) "weak finalizeWeak# arity"
  expectLeft "finalizeWeak-state" (runMod (mkMod "finalizeWeak#" ["int", "lifted"]
    [va "w" 1, va "w" 1] weakBinders)) "State# token"
  expectLeft "finalizeWeak-literal" (runMod (mkMod "finalizeWeak#" ["int", "lifted"]
    [MLitArg (NumberLit "int" "1"), voidArg] [b "s" ["void"] 5]))
    "weak argument must be a variable"
  expectLeft "finalizeWeak-word" (runMod (mkMod "finalizeWeak#" ["int", "lifted"]
    [va "w" 1, voidArg] [b "w" ["int"] 1])) "reference argument is a word"
  putStrLn "JvmProductionWeakfinishCheck: ok"
