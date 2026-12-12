-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for non-blocking try-MVar primops (@tryPutMVar#@,
-- @tryTakeMVar#@, @tryReadMVar#@) via 'lowerProductionArchive', Goal 0037:
-- regression (@tryPutMVar1@ unsupported, @tryTake\/ReadMVar1@ unsupported
-- multi scrutinees in probe16), positive (exact @MVar.try*@ RTS legs,
-- multi and tail), negative (arity\/reps\/state\/literal refusals).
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
unitName = "main"; moduleName = "MvartryCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
duoCon :: MstgIdent
duoCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing
vId, mvId, sId :: MstgIdent
vId = loc "v" 1; mvId = loc "mv" 2; sId = loc "s" 3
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
    con = if length altBinders > 1 then duoCon else soloCon
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length altBinders)))
      [MstgAlt (MDataAlt con) altBinders body]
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
stBind, cellBind, valBind :: MstgBinder
stBind = b "s" ["void"] 3; cellBind = b "mv" ["unlifted"] 2
valBind = b "v" ["lifted"] 1
putArgs, takeArgs :: [MstgArg]
putArgs = [MVarArg mvId, MVarArg vId, MVarArg sId]
takeArgs = [MVarArg mvId, MVarArg sId]
flagBind, xBind, dummyBind :: MstgBinder
flagBind = b "flag" ["int"] 4; xBind = b "x" ["lifted"] 5
dummyBind = b "x" ["lifted"] 4
putMod, takeMod, readMod, tailPutMod :: MstgModule
putMod = mkMod "tryPutMVar#" ["int"] putArgs
  [cellBind, valBind, stBind] [flagBind] dummyBind (MVar (loc "flag" 4)) "int"
takeMod = mkMod "tryTakeMVar#" ["int", "lifted"] takeArgs
  [cellBind, stBind] [flagBind, xBind] dummyBind (MVar (loc "x" 5)) "lifted"
readMod = mkMod "tryReadMVar#" ["int", "lifted"] takeArgs
  [cellBind, stBind] [flagBind, xBind] dummyBind (MVar (loc "x" 5)) "lifted"
tailPutMod = mkTailMod "tryPutMVar#" ["int"] putArgs
  [cellBind, valBind, stBind] "int"
main :: IO ()
main = do
  -- (+) regression/positive: exact RTS legs, multi and tail.
  expectCalls "tryPutMVar#" putMod
    ["tryPutDirect", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)J", "ghcjvm/rts/MVar"]
  expectCalls "tryPutMVar#-tail" tailPutMod ["tryPutDirect"]
  expectCalls "tryTakeMVar#" takeMod
    ["tryTake", "(Lghcjvm/rts/Fiber;)I", "ghcjvm/rts/MVar"]
  expectCalls "tryReadMVar#" readMod ["tryRead", "(Lghcjvm/rts/Fiber;)I"]
  -- (-) malformed tryPutMVar# calls refuse with the family named.
  expectLeft "put-arity-2" (runMod (mkMod "tryPutMVar#" ["int"]
    [MVarArg mvId, MVarArg sId] [cellBind, valBind, stBind] [flagBind]
    dummyBind (MVar (loc "flag" 4)) "int")) "mvar tryPutMVar# arity/state"
  expectLeft "put-result-rep" (runMod (mkMod "tryPutMVar#" ["lifted"]
    putArgs [cellBind, valBind, stBind] [dummyBind]
    dummyBind (MVar (loc "x" 4)) "lifted")) "result reps"
  expectLeft "put-state-not-token" (runMod (mkMod "tryPutMVar#" ["int"]
    [MVarArg mvId, MVarArg vId, MVarArg vId] [cellBind, valBind, stBind]
    [flagBind] dummyBind (MVar (loc "flag" 4)) "int")) "arity/state"
  expectLeft "put-literal-cell" (runMod (mkMod "tryPutMVar#" ["int"]
    [intL "1", MVarArg vId, MVarArg sId] [cellBind, valBind, stBind]
    [flagBind] dummyBind (MVar (loc "flag" 4)) "int"))
    "cell argument must be a variable"
  expectLeft "put-literal-value" (runMod (mkMod "tryPutMVar#" ["int"]
    [MVarArg mvId, intL "1", MVarArg sId] [cellBind, valBind, stBind]
    [flagBind] dummyBind (MVar (loc "flag" 4)) "int"))
    "value argument must be a variable"
  -- (-) malformed tryTake/tryReadMVar# calls refuse fail-closed.
  expectLeft "take-arity-1" (runMod (mkMod "tryTakeMVar#" ["int", "lifted"]
    [MVarArg mvId] [cellBind, stBind] [flagBind, xBind]
    dummyBind (MVar (loc "x" 5)) "lifted")) "mvar tryTakeMVar# arity"
  expectLeft "take-arity-3" (runMod (mkMod "tryTakeMVar#" ["int", "lifted"]
    [MVarArg mvId, MVarArg vId, MVarArg sId] [cellBind, valBind, stBind]
    [flagBind, xBind] dummyBind (MVar (loc "x" 5)) "lifted"))
    "mvar tryTakeMVar# arity"
  expectLeft "take-result-word" (runMod (mkMod "tryTakeMVar#" ["int", "word"]
    takeArgs [cellBind, stBind] [flagBind, b "x" ["word"] 5]
    dummyBind (MVar (loc "x" 5)) "word")) "result reps"
  expectLeft "read-result-single" (runMod (mkMod "tryReadMVar#" ["lifted"]
    takeArgs [cellBind, stBind] [dummyBind]
    dummyBind (MVar (loc "x" 4)) "lifted")) "result reps"
  expectLeft "take-state-not-token" (runMod (mkMod "tryTakeMVar#"
    ["int", "lifted"] [MVarArg mvId, MVarArg vId] [cellBind, valBind]
    [flagBind, xBind] dummyBind (MVar (loc "x" 5)) "lifted")) "State# token"
  expectLeft "take-literal-cell" (runMod (mkMod "tryTakeMVar#" ["int", "lifted"]
    [intL "1", MVarArg sId] [cellBind, stBind] [flagBind, xBind]
    dummyBind (MVar (loc "x" 5)) "lifted")) "cell argument must be a variable"
  -- (-) unknown try* spelling stays outside every family.
  expectLeft "try-outside-family" (runMod (mkMod "tryPeekMVar#" ["int"]
    takeArgs [cellBind, stBind] [flagBind]
    dummyBind (MVar (loc "flag" 4)) "int")) "unsupported"
  putStrLn "JvmProductionMvartryCheck: ok"
