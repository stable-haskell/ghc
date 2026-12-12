-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for reference CAS primops (@casArray#@,
-- @casSmallArray#@, @casMutVar#@) via 'lowerProductionArchive',
-- Goal 0037 (slot cas50): regression (@PrimopWrappers@ cas closures
-- refused "primop in reference position ... [\"int\",\"lifted\"]"),
-- positive (exact RTS @compareAndExchange@ legs, @derefLinkHolder@
-- verdict, multi and tail), negative (arity\/reps\/state\/literal).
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
unitName = "main"; moduleName = "Cas50Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
duoCon :: MstgIdent
duoCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing
cellId, arrId, ixId, oldId, newId, stId :: MstgIdent
cellId = loc "cell" 1; arrId = loc "arr" 2; ixId = loc "ix" 3
oldId = loc "old" 4; newId = loc "new" 5; stId = loc "s" 6
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> [MstgBinder]
      -> MstgBinder -> MstgExpr -> String -> MstgModule
mkMod prim resReps args entryArgs altBinders _altB body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt 2)
      [MstgAlt (MDataAlt duoCon) altBinders body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
mkTailMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkTailMod prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs
        (MOp (MPrimOp prim) args (map MstgRep resReps) Nothing)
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
expectCalls :: String -> MstgModule -> [String] -> IO ()
expectCalls label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
stBind, cellBind, arrBind, ixBind, oldBind, newBind :: MstgBinder
stBind = b "s" ["void"] 6; cellBind = b "cell" ["unlifted"] 1
arrBind = b "arr" ["unlifted"] 2; ixBind = b "ix" ["int"] 3
oldBind = b "old" ["lifted"] 4; newBind = b "new" ["lifted"] 5
mvArgs, arrArgs :: [MstgArg]
mvArgs = [MVarArg cellId, MVarArg oldId, MVarArg newId, MVarArg stId]
arrArgs = [MVarArg arrId, MVarArg ixId, MVarArg oldId, MVarArg newId, MVarArg stId]
flagBind, witBind, witWordBind, dummyBind :: MstgBinder
flagBind = b "flag" ["int"] 7; witBind = b "wit" ["lifted"] 8
witWordBind = b "wit" ["word"] 8; dummyBind = b "wit" ["lifted"] 7
mvEntry, arrEntry :: [MstgBinder]
mvEntry = [cellBind, oldBind, newBind, stBind]
arrEntry = [arrBind, ixBind, oldBind, newBind, stBind]
mvMod, arrMod, smallMod, tailMod :: MstgModule
mvModFor :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgBinder -> String -> MstgModule
mvModFor prim res args entry altB entryRes = mkMod prim res args entry
  [flagBind, altB] dummyBind (MVar (loc "wit" 8)) entryRes
mvMod = mvModFor "casMutVar#" ["int", "lifted"] mvArgs mvEntry witBind "lifted"
arrMod = mvModFor "casArray#" ["int", "lifted"] arrArgs arrEntry witBind "lifted"
smallMod = mvModFor "casSmallArray#" ["int", "lifted"] arrArgs arrEntry witBind "lifted"
tailMod = mkTailMod "casMutVar#" ["int", "lifted"] mvArgs mvEntry
derefCall, mvCall, arrCall :: [String]
derefCall = ["ghcjvm/rts/Thunk", "derefLinkHolder"
  , "(Ljava/lang/Object;)Ljava/lang/Object;"]
mvCall = ["ghcjvm/rts/MutVar", "compareAndExchange"
  , "(Ljava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;"]
arrCall = ["ghcjvm/rts/HsArray", "compareAndExchange"
  , "(ILjava/lang/Object;Ljava/lang/Object;)Ljava/lang/Object;"]
main :: IO ()
main = do
  -- (+) regression/positive: exact RTS legs, multi and tail.
  expectCalls "casMutVar#-multi" mvMod (derefCall ++ mvCall)
  expectCalls "casMutVar#-tail" tailMod (derefCall ++ mvCall)
  expectCalls "casArray#-multi" arrMod (derefCall ++ arrCall)
  expectCalls "casSmallArray#-multi" smallMod (derefCall ++ arrCall)
  -- (-) malformed casMutVar# calls refuse fail-closed.
  expectLeft "mv-arity-3" (runMod (mvModFor "casMutVar#" ["int", "lifted"]
    [MVarArg cellId, MVarArg oldId, MVarArg stId] mvEntry witBind "lifted"))
    "cas casMutVar# arity"
  expectLeft "mv-arity-5" (runMod (mvModFor "casMutVar#" ["int", "lifted"]
    (mvArgs ++ [MVarArg oldId]) mvEntry witBind "lifted")) "cas casMutVar# arity"
  expectLeft "mv-result-single" (runMod (mkMod "casMutVar#" ["lifted"] mvArgs
    mvEntry [dummyBind, witBind] dummyBind (MVar (loc "wit" 8)) "lifted"))
    "do not disambiguate"
  expectLeft "mv-single-result-tail"
    (runMod (mkTailMod "casMutVar#" ["lifted"] mvArgs mvEntry))
    "cas casMutVar# result reps"
  expectLeft "mv-result-word" (runMod (mvModFor "casMutVar#"
    ["int", "word"] mvArgs mvEntry witWordBind "word")) "cas casMutVar# result reps"
  expectLeft "mv-state-not-token" (runMod (mvModFor "casMutVar#"
    ["int", "lifted"] [MVarArg cellId, MVarArg oldId, MVarArg newId
    , MVarArg oldId] mvEntry witBind "lifted")) "State# token"
  expectLeft "mv-literal-cell" (runMod (mvModFor "casMutVar#"
    ["int", "lifted"] [intL "1", MVarArg oldId, MVarArg newId
    , MVarArg stId] mvEntry witBind "lifted")) "cell argument must be a variable"
  expectLeft "mv-literal-old" (runMod (mvModFor "casMutVar#"
    ["int", "lifted"] [MVarArg cellId, intL "1", MVarArg newId
    , MVarArg stId] mvEntry witBind "lifted")) "old argument must be a variable"
  -- (-) malformed casArray# calls refuse fail-closed.
  expectLeft "arr-arity-4" (runMod (mvModFor "casArray#" ["int", "lifted"]
    [MVarArg arrId, MVarArg ixId, MVarArg oldId, MVarArg stId]
    arrEntry witBind "lifted")) "cas casArray# arity"
  expectLeft "arr-literal-carrier" (runMod (mvModFor "casArray#"
    ["int", "lifted"] [intL "1", MVarArg ixId, MVarArg oldId, MVarArg newId
    , MVarArg stId] arrEntry witBind "lifted")) "array argument must be a variable"
  expectLeft "small-result-word" (runMod (mvModFor "casSmallArray#"
    ["int", "word"] arrArgs arrEntry witWordBind "word"))
    "cas casSmallArray# result reps"
  -- (-) unknown cas* spelling stays outside every family.
  expectLeft "cas-outside-family" (runMod (mvModFor "casPeek#"
    ["int", "lifted"] mvArgs mvEntry witBind "lifted")) "unsupported"
  putStrLn "JvmProductionCas50Check: ok"
