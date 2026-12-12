-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for empty-cell MVar primops (@newMVar#@,
-- @isEmptyMVar#@) through the public emitter only
-- ('lowerProductionArchive'), Goal 0037:
--
-- * Regression: both were refused as unsupported multi
--   scrutinees (no non-blocking MVar allocation/query family
--   in the kernel).
-- * Positive: each emits its exact Java-emitter leg in the
--   class bytes (@new@/@dup@/@<init>()V@ for @newMVar#@;
--   @checkcast@ + @isEmpty()Z@ for @isEmptyMVar#@), at
--   multi-scrutinee and tail positions.
-- * Negative: wrong arity, mismatched result reps, a
--   non-token state argument, a literal or word-lane cell,
--   and a @try*@ op (outside this family) refuse fail-closed.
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
unitName = "main"; moduleName = "NewcellMvarCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
mvId, sId, vId :: MstgIdent
mvId = loc "mv" 2; sId = loc "s" 3; vId = loc "v" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> String -> MstgModule
mkMod prim resReps args entryArgs entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "x" resReps 4] (MVar (loc "x" 4))]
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
newArgs, emptyArgs :: [MstgArg]
newArgs = [MVarArg sId]
emptyArgs = [MVarArg mvId, MVarArg sId]
newMod, emptyMod, tailNewMod, tailEmptyMod :: MstgModule
newMod = mkMod "newMVar#" ["unlifted"] newArgs [stBind] "unlifted"
emptyMod = mkMod "isEmptyMVar#" ["int"] emptyArgs [cellBind, stBind] "int"
tailNewMod = mkTailMod "newMVar#" ["unlifted"] newArgs [stBind] "unlifted"
tailEmptyMod = mkTailMod "isEmptyMVar#" ["int"] emptyArgs [cellBind, stBind] "int"
main :: IO ()
main = do
  -- (+) regression/positive: exact Java-emitter legs, multi and tail.
  expectCalls "newMVar#" newMod ["ghcjvm/rts/MVar", "<init>"]
  expectCalls "newMVar#-tail" tailNewMod ["ghcjvm/rts/MVar", "<init>"]
  expectCalls "isEmptyMVar#" emptyMod ["ghcjvm/rts/MVar", "isEmpty"]
  expectCalls "isEmptyMVar#-tail" tailEmptyMod ["ghcjvm/rts/MVar", "isEmpty"]
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "new-arity-0" (runMod (mkMod "newMVar#" ["unlifted"]
    [] [stBind] "unlifted")) "mvar newMVar# arity"
  expectLeft "new-arity-2" (runMod (mkMod "newMVar#" ["unlifted"]
    [MVarArg vId, MVarArg sId] [valBind, stBind] "unlifted")) "arity"
  expectLeft "new-result-rep" (runMod (mkMod "newMVar#" ["lifted"]
    newArgs [stBind] "lifted")) "result reps"
  expectLeft "empty-arity-1" (runMod (mkMod "isEmptyMVar#" ["int"]
    [MVarArg mvId] [cellBind, stBind] "int")) "mvar isEmptyMVar# arity"
  expectLeft "empty-result-rep" (runMod (mkMod "isEmptyMVar#" ["lifted"]
    emptyArgs [cellBind, stBind] "lifted")) "result reps"
  expectLeft "empty-result-word" (runMod (mkMod "isEmptyMVar#" ["word"]
    emptyArgs [cellBind, stBind] "word")) "result reps"
  expectLeft "new-state-not-token" (runMod (mkMod "newMVar#" ["unlifted"]
    [MVarArg vId] [valBind] "unlifted")) "arity/state"
  expectLeft "empty-state-not-token" (runMod (mkMod "isEmptyMVar#" ["int"]
    [MVarArg mvId, MVarArg vId] [cellBind, valBind] "int")) "arity/state"
  expectLeft "empty-literal-cell" (runMod (mkMod "isEmptyMVar#" ["int"]
    [intL "1", MVarArg sId] [cellBind, stBind] "int"))
    "cell argument must be a variable"
  expectLeft "empty-word-cell" (runMod (mkMod "isEmptyMVar#" ["int"]
    emptyArgs [b "mv" ["word"] 2, stBind] "int")) "reference argument is a word"
  let tryPut args = mkMod "tryPutMVar#" ["int"] args [cellBind, valBind, stBind] "int"
  expectCalls "try-put" (tryPut [MVarArg mvId, MVarArg vId, MVarArg sId]) ["tryPutDirect"]
  expectLeft "try-put-arity" (runMod (tryPut [MVarArg mvId, MVarArg sId])) "arity"
  putStrLn "JvmProductionNewcellMvarCheck: ok"
