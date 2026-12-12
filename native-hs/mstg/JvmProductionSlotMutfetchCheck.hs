-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for atomic MutVar primops (@atomicSwapMutVar#@,
-- @atomicModifyMutVar2#@, @atomicModifyMutVar_#@) through the public
-- emitter ('lowerProductionArchive'), Goal 0037 slot mutfetch:
--
-- * Regression: the pinned-corpus scrutinees were refused as
--   unsupported multi primops (probe16: all three names).
-- * Positive: each emits its exact @ghcjvm.rts.MutVar@ call
--   (@getAndSet@ / @modify2@ / @modify@) in the produced classes,
--   at multi-scrutinee and tail positions.
-- * Negative: wrong arity, mismatched or word result reps, a
--   non-token state argument, literal or word-lane cell\/value,
--   and @casMutVar#@ (absent from the corpus, outside the family)
--   refuse fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'lowerAtomicMutVar' into @primTransfer@ at the @MOp@ callsites
-- (tail, multi, single word), with the strict result check there
-- (not run this wave).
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
unitName = "main"; moduleName = "MutfetchCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
vId, mvId, sId, fId, xId :: MstgIdent
vId = loc "v" 1; mvId = loc "mv" 2; sId = loc "s" 3; fId = loc "f" 6; xId = loc "x" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> [MstgBinder]
      -> MstgExpr -> String -> MstgModule
mkMod prim resReps args entryArgs altBs body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt (toInteger (length altBs)))
      [MstgAlt (MDataAlt soloCon) altBs body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
mkTailMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> String -> MstgModule
mkTailMod prim resReps args entryArgs entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs
        (MOp (MPrimOp prim) args (map MstgRep resReps) Nothing)
        (Just [MstgRep entryRes]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> IO ()
expectCall label m meth = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/MutVar" prog && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no MutVar." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
valB, stB, cellB, funB :: MstgBinder
valB = b "v" ["lifted"] 1; stB = b "s" ["void"] 3
cellB = b "mv" ["unlifted"] 2; funB = b "f" ["lifted"] 6
swapArgs, modArgs :: [MstgArg]
swapArgs = [MVarArg mvId, MVarArg vId, MVarArg sId]
modArgs = [MVarArg mvId, MVarArg fId, MVarArg sId]
swapMod, mod2Mod, modMod, tailSwapMod :: MstgModule
swapMod = mkMod "atomicSwapMutVar#" ["lifted"] swapArgs
  [cellB, valB, stB] [b "x" ["lifted"] 4] (MVar xId) "lifted"
mod2Mod = mkMod "atomicModifyMutVar2#" ["lifted", "lifted"] modArgs
  [cellB, funB, stB] [b "o" ["lifted"] 4, b "z" ["lifted"] 5] (MVar (loc "o" 4)) "lifted"
modMod = mkMod "atomicModifyMutVar_#" ["lifted", "lifted"] modArgs
  [cellB, funB, stB] [b "o" ["lifted"] 4, b "z" ["lifted"] 5] (MVar (loc "o" 4)) "lifted"
tailSwapMod = mkTailMod "atomicSwapMutVar#" ["lifted"] swapArgs
  [cellB, valB, stB] "lifted"
main :: IO ()
main = do
  -- (+) regression/positive: the three atomic ops, multi and tail.
  expectCall "atomicSwapMutVar#" swapMod "getAndSet"
  expectCall "atomicModifyMutVar2#" mod2Mod "modify2"
  expectCall "atomicModifyMutVar_#" modMod "modify"
  expectCall "atomicSwapMutVar#-tail" tailSwapMod "getAndSet"
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "swap-arity-2" (runMod (mkMod "atomicSwapMutVar#" ["lifted"]
    [MVarArg mvId, MVarArg vId] [cellB, valB, stB]
    [b "x" ["lifted"] 4] (MVar xId) "lifted")) "atomic-mutvar atomicSwapMutVar# arity"
  expectLeft "swap-word-result" (runMod (mkMod "atomicSwapMutVar#" ["int"]
    swapArgs [cellB, valB, stB] [b "x" ["int"] 4] (MVar xId) "int")) "result reps"
  expectLeft "modify-one-result" (runMod (mkMod "atomicModifyMutVar2#" ["lifted"]
    modArgs [cellB, funB, stB] [b "o" ["lifted"] 4] (MVar (loc "o" 4)) "lifted")) "result reps"
  expectLeft "modify-word-result" (runMod (mkMod "atomicModifyMutVar_#" ["lifted", "int"]
    modArgs [cellB, funB, stB] [b "o" ["lifted"] 4, b "z" ["int"] 5]
    (MVar (loc "o" 4)) "lifted")) "result reps"
  expectLeft "state-not-token" (runMod (mkMod "atomicSwapMutVar#" ["lifted"]
    [MVarArg mvId, MVarArg vId, MVarArg vId] [cellB, valB, stB]
    [b "x" ["lifted"] 4] (MVar xId) "lifted")) "State# token"
  expectLeft "literal-cell" (runMod (mkMod "atomicModifyMutVar2#" ["lifted", "lifted"]
    [intL "1", MVarArg fId, MVarArg sId] [cellB, funB, stB]
    [b "o" ["lifted"] 4, b "z" ["lifted"] 5] (MVar (loc "o" 4)) "lifted"))
    "cell argument must be a variable"
  expectLeft "literal-function" (runMod (mkMod "atomicModifyMutVar_#" ["lifted", "lifted"]
    [MVarArg mvId, intL "1", MVarArg sId] [cellB, funB, stB]
    [b "o" ["lifted"] 4, b "z" ["lifted"] 5] (MVar (loc "o" 4)) "lifted"))
    "function argument must be a variable"
  expectLeft "word-cell" (runMod (mkMod "atomicSwapMutVar#" ["lifted"]
    swapArgs [b "mv" ["word"] 2, valB, stB]
    [b "x" ["lifted"] 4] (MVar xId) "lifted")) "reference argument is a word"
  -- (-) CAS is absent from the pinned corpus: outside the family.
  expectLeft "cas-outside-family" (runMod (mkMod "casMutVar#" ["int", "lifted"]
    [MVarArg mvId, MVarArg vId, MVarArg fId, MVarArg sId] [cellB, valB, funB, stB]
    [b "w" ["int"] 4, b "x" ["lifted"] 5] (MVar xId) "lifted")) "unsupported"
  putStrLn "JvmProductionSlotMutfetchCheck: ok"
