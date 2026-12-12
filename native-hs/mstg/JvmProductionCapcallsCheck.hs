-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for capability\\/main-thread terminal transfers
-- (@getSpark#@, @getNumberOfProcessors@,
-- @rts_setMainThread@; slot capcalls, Goal 0037) through the public
-- emitter only ('lowerProductionArchive'):
-- * Regression: probe22 rows refused (unsupported multi scrutinee
--   @getSpark#@; unsupported foreign signatures for the @ccall@ labels).
-- * Positive: exact shapes emit the typed RTS legs (multi and tail).
-- * Negative: wrong safety/reps/arity/lane/literal/token refuse.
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
unitName = "main"; moduleName = "CapcallsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon, duoCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
duoCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing
sId, uId, wId, xId :: MstgIdent
sId = loc "s" 3; uId = loc "u" 2; wId = loc "w" 5; xId = loc "x" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB, uB, wB :: MstgBinder
stB = b "s" ["void"] 3; uB = b "u" ["unlifted"] 2; wB = b "w" ["word32"] 5
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> [MstgBinder]
      -> MstgExpr -> [String] -> MstgModule
mkMod op args resReps entryArgs altBs altBody entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    con = if length altBs > 1 then duoCon else soloCon
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt (toInteger (length altBs)))
      [MstgAlt (MDataAlt con) altBs altBody]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just (map MstgRep entryRes)) Nothing)
tailMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> [String] -> MstgModule
tailMod op args resReps entryArgs entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs
        (MOp op args (map MstgRep resReps) Nothing)
        (Just (map MstgRep entryRes)) Nothing)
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
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
fs :: String -> String -> MstgOp
fs safety label = MForeignStatic "ccall" safety label True
lit41 :: MstgExpr
lit41 = MLit (NumberLit "int" "41")
main :: IO ()
main = do
  -- (+) regression/positive: exact legs, multi and tail.
  expectCalls "getSpark#-multi"
    (mkMod (MPrimOp "getSpark#") [MVarArg sId] ["int", "lifted"] [stB]
      [b "x" ["int"] 4, b "y" ["lifted"] 6] (MVar xId) ["int"])
    ["ghcjvm/rts/SparkPrimopOps", "getSpark"
    , "(Lghcjvm/rts/SparkPool;I)Lghcjvm/rts/SparkPool$Spark;", "GHC.Types.False"]
  expectCalls "getSpark#-tail"
    (tailMod (MPrimOp "getSpark#") [MVarArg sId] ["void", "int", "lifted"] [stB] ["int", "lifted"])
    ["ghcjvm/rts/SparkPrimopOps", "getSpark"]
  expectCalls "getNumberOfProcessors"
    (mkMod (fs "unsafe" "getNumberOfProcessors") [MVarArg sId] ["word32"] [stB]
      [b "x" ["word32"] 4] (MVar xId) ["word32"])
    ["ghcjvm/rts/ThreadObserveOps", "availableProcessors", "()J"]
  expectCalls "getNumberOfProcessors-tail"
    (tailMod (fs "unsafe" "getNumberOfProcessors") [MVarArg sId] ["word32"] [stB] ["word32"])
    ["ghcjvm/rts/ThreadObserveOps", "availableProcessors"]
  expectCalls "rts_setMainThread"
    (mkMod (fs "unsafe" "rts_setMainThread") [MVarArg uId, MVarArg sId] []
      [uB, stB] [] lit41 ["int"])
    ["ghcjvm/rts/TopHandlerOps", "installMainThread", "(Ljava/lang/Object;)Ljava/lang/Object;"]
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "spark-reps"
    (mkMod (MPrimOp "getSpark#") [MVarArg sId] ["int", "unlifted"] [stB]
      [b "x" ["int"] 4, b "y" ["unlifted"] 6] (MVar xId) ["int"])
  expectLeft "spark-arity"
    (tailMod (MPrimOp "getSpark#") [] ["void", "int", "lifted"] [stB] ["int", "lifted"])
  expectLeft "spark-nontoken"
    (tailMod (MPrimOp "getSpark#") [MVarArg uId] ["void", "int", "lifted"] [uB] ["int", "lifted"])
  expectLeft "nproc-safe-twin"
    (mkMod (fs "safe" "getNumberOfProcessors") [MVarArg sId] ["word32"] [stB]
      [b "x" ["word32"] 4] (MVar xId) ["word32"])
  expectLeft "nproc-wrong-result"
    (mkMod (fs "unsafe" "getNumberOfProcessors") [MVarArg sId] ["int"] [stB]
      [b "x" ["int"] 4] (MVar xId) ["int"])
  expectLeft "nproc-missing-token"
    (mkMod (fs "unsafe" "getNumberOfProcessors") [] ["word32"] [stB]
      [b "x" ["word32"] 4] (MVar xId) ["word32"])
  expectLeft "setnum-unsafe-twin"
    (mkMod (fs "unsafe" "setNumCapabilities") [MVarArg wId, MVarArg sId] []
      [wB, stB] [] (MVar wId) ["word32"])
  expectLeft "setnum-missing-arg"
    (mkMod (fs "safe" "setNumCapabilities") [MVarArg sId] [] [wB, stB] [] (MVar wId) ["word32"])
  expectLeft "setnum-int-literal"
    (mkMod (fs "safe" "setNumCapabilities") [MLitArg (NumberLit "int32" "2"), MVarArg sId] [] [wB, stB] [] (MVar wId) ["word32"])
  expectLeft "setnum-wrong-result"
    (mkMod (fs "safe" "setNumCapabilities") [MVarArg wId, MVarArg sId] ["word32"] [wB, stB] [b "x" ["word32"] 4] (MVar xId) ["word32"])
  expectLeft "mainthread-safe-twin"
    (mkMod (fs "safe" "rts_setMainThread") [MVarArg uId, MVarArg sId] [] [uB, stB] [] lit41 ["int"])
  expectLeft "mainthread-missing-weak"
    (mkMod (fs "unsafe" "rts_setMainThread") [MVarArg sId] [] [uB, stB] [] lit41 ["int"])
  expectLeft "mainthread-word-lane"
    (mkMod (fs "unsafe" "rts_setMainThread") [MVarArg wId, MVarArg sId] [] [wB, stB] [] lit41 ["int"])
  expectLeft "numSparks-wrong-lane"
    (tailMod (MPrimOp "numSparks#") [MVarArg sId] ["void", "word"] [stB] ["word"])
  putStrLn "JvmProductionCapcallsCheck: ok"
