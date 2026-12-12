-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for blocking MVar primops (@putMVar#@,
-- @takeMVar#@, @readMVar#@) as terminal transfers through the
-- public emitter only ('lowerProductionArchive'), Goal 0037:
--
-- * Regression: these MOp scrutinees were refused as unsupported
--   primops (no blocking-transfer family in the kernel).
-- * Positive: each emits its exact production RTS transfer
--   (@MVar.take@/@read@ under @ContinueResume@, @MVar.put@ under
--   @MVarPutResume@ after @clearResultBank@) in the class bytes,
--   at multi-scrutinee and tail positions.
-- * Negative: wrong arity, word or mismatched result reps, a
--   non-token state argument, a literal cell\/value, a word-lane
--   cell, and @newMVar#@ (outside this family) refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionMvarioCheck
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
unitName = "main"; moduleName = "MvarioCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
vId, mvId, sId :: MstgIdent
vId = loc "v" 1; mvId = loc "mv" 2; sId = loc "s" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgBinder
      -> MstgExpr -> String -> MstgModule
mkMod prim resReps args entryArgs altB body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [altB] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
-- | Tail-position module: the entry body is the primop itself.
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
valArg, stArg, cellArg :: MstgBinder
valArg = b "v" ["lifted"] 1; stArg = b "s" ["void"] 3
cellArg = b "mv" ["unlifted"] 2
takeArgs, putArgs :: [MstgArg]
takeArgs = [MVarArg mvId, MVarArg sId]
putArgs = [MVarArg mvId, MVarArg vId, MVarArg sId]
takeMod, readMod, putMod, tailTakeMod :: MstgModule
takeMod = mkMod "takeMVar#" ["lifted"] takeArgs
  [cellArg, stArg] (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted"
readMod = mkMod "readMVar#" ["lifted"] takeArgs
  [cellArg, stArg] (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted"
putMod = mkMod "putMVar#" [] putArgs
  [cellArg, valArg, stArg] (b "st" ["void"] 4) (MVar vId) "lifted"
tailTakeMod = mkTailMod "takeMVar#" ["lifted"] takeArgs
  [cellArg, stArg] "lifted"
main :: IO ()
main = do
  -- (+) regression/positive: blocking transfers, multi and tail.
  expectCalls "takeMVar#" takeMod
    ["ghcjvm/rts/MVar", "take", "ghcjvm/rts/ContinueResume"]
  expectCalls "readMVar#" readMod
    ["ghcjvm/rts/MVar", "read", "ghcjvm/rts/ContinueResume"]
  expectCalls "putMVar#" putMod
    ["ghcjvm/rts/MVar", "put", "ghcjvm/rts/MVarPutResume", "clearResultBank"]
  expectCalls "takeMVar#-tail" tailTakeMod
    ["ghcjvm/rts/MVar", "take", "ghcjvm/rts/ContinueResume"]
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "take-arity-1" (runMod (mkMod "takeMVar#" ["lifted"]
    [MVarArg mvId] [cellArg, stArg] (b "x" ["lifted"] 4)
    (MVar (loc "x" 4)) "lifted")) "mvar takeMVar# arity"
  expectLeft "take-word-result" (runMod (mkMod "takeMVar#" ["int"]
    takeArgs [cellArg, stArg] (b "x" ["int"] 4)
    (MVar (loc "x" 4)) "int")) "result reps"
  expectLeft "put-result-rep" (runMod (mkMod "putMVar#" ["lifted"]
    putArgs [cellArg, valArg, stArg] (b "x" ["lifted"] 4)
    (MVar (loc "x" 4)) "lifted")) "result reps"
  expectLeft "state-not-token" (runMod (mkMod "readMVar#" ["lifted"]
    [MVarArg mvId, MVarArg vId] [cellArg, valArg]
    (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted")) "State# token"
  expectLeft "literal-cell" (runMod (mkMod "takeMVar#" ["lifted"]
    [intL "1", MVarArg sId] [cellArg, stArg] (b "x" ["lifted"] 4)
    (MVar (loc "x" 4)) "lifted")) "cell argument must be a variable"
  expectLeft "literal-value" (runMod (mkMod "putMVar#" []
    [MVarArg mvId, intL "1", MVarArg sId] [cellArg, valArg, stArg]
    (b "st" ["void"] 4) (MVar vId) "lifted")) "value argument must be a variable"
  expectLeft "word-cell" (runMod (mkMod "takeMVar#" ["lifted"]
    takeArgs [b "mv" ["word"] 2, stArg] (b "x" ["lifted"] 4)
    (MVar (loc "x" 4)) "lifted")) "reference argument is a word"
  -- (-) allocation is outside this family: no transfer, fail closed.
  expectLeft "new-outside-family" (runMod (mkMod "newMVar#" ["unlifted"]
    [MVarArg sId] [stArg] (b "x" ["unlifted"] 4)
    (MVar (loc "x" 4)) "unlifted")) "unsupported multi scrutinee"
  putStrLn "JvmProductionMvarioCheck: ok"
