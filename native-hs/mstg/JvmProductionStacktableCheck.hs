-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the remaining stack-decode primcalls (slot
-- stacktable, Goal 0037) through 'lowerProductionArchive':
-- @getStackInfoTableAddrzh@, @getWordzh@,
-- @getUnderflowFrameNextChunkzh@, @getSmallBitmapzh@ plus the
-- never-emit @getRetFunSmallBitmapzh@ \/ @isArgGenBigRetFunTypezh@.
-- Regression: result25 refused @getStackInfoTableAddrzh@ in
-- @GHC.Internal.Stack.Decode@ (primop in reference position).
-- Positive: live facade entries emit and stage into @f.r[0]@\/
-- @f.w[0]@ (tail and multi), the small-bitmap tuple fills its banks,
-- never-emit labels emit the pinned fault. Negative:
-- unit\/arity\/reps\/lane\/literal shapes and neighbouring spellings
-- refuse. Integration note: positives need the integrator hookup of
-- 'lowerStackMeta' at the @MOp@ callsites (not run this wave).
module Main (main) where
import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName, ghcInternal :: String
unitName = "main"; moduleName = "StacktableCheck"; ghcInternal = "ghc-internal"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
snapId, offId :: MstgIdent
snapId = loc "snap" 1; offId = loc "off" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pc :: String -> String -> MstgOp
pc label unit = MPrimCall label unit
snapB, offB :: MstgBinder
snapB = b "snap" ["unlifted"] 1; offB = b "off" ["word"] 2
binArgs :: [MstgBinder]
binArgs = [snapB, offB]
binCall :: [MstgArg]
binCall = [MVarArg snapId, MVarArg offId]
mkMod :: [MstgBinder] -> MstgExpr -> [String] -> MstgModule
mkMod entryArgs body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
          (MClosure "reentrant" "dont-care" [] entryArgs body
            (Just (map MstgRep entryRes)) Nothing)
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps entryArgs =
  mkMod entryArgs (MOp op args (map MstgRep resReps) Nothing) resReps
mkMulti :: String -> [String] -> [MstgBinder] -> MstgIdent -> [String] -> MstgModule
mkMulti label resReps binders retId entryRes =
  mkMod binArgs (MCase scrut (b "ds" resReps 9)
    (MMultiAlt (toInteger (length binders)))
    [MstgAlt (MDataAlt soloCon) binders (MVar retId)]) entryRes
  where scrut = MOp (pc label ghcInternal) binCall (map MstgRep resReps) Nothing
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectBytes :: String -> Either String ProductionProgram -> [String] -> IO ()
expectBytes label res needles = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
facade :: String -> [String]
facade method = ["ghcjvm/rts/StackDecodeFacade", method]
main :: IO ()
main = do
  -- (+) regression/positive: tail singles, multi singles/tuples.
  expectBytes "itbladdr-tail" (run (mkTail (pc "getStackInfoTableAddrzh" ghcInternal)
    [MVarArg snapId] ["addr"] [snapB])) (facade "getStackInfoTableAddr")
  expectBytes "word-tail" (run (mkTail (pc "getWordzh" ghcInternal)
    binCall ["word"] binArgs)) (facade "getWord")
  expectBytes "word-multi" (run (mkMulti "getWordzh" ["word"]
    [b "w" ["word"] 11] (loc "w" 11) ["word"])) (facade "getWord")
  expectBytes "underflow-tail" (run (mkTail (pc "getUnderflowFrameNextChunkzh" ghcInternal)
    binCall ["unlifted"] binArgs)) (facade "getUnderflowFrameNextChunk")
  expectBytes "underflow-multi" (run (mkMulti "getUnderflowFrameNextChunkzh" ["unlifted"]
    [b "nxt" ["unlifted"] 11] (loc "nxt" 11) ["unlifted"]))
    (facade "getUnderflowFrameNextChunk")
  expectBytes "small-multi" (run (mkMulti "getSmallBitmapzh" ["word", "word"]
    [b "bits" ["word"] 11, b "sz" ["word"] 12] (loc "sz" 12) ["word"]))
    (facade "getSmallBitmap")
  expectBytes "retfunsmall-never" (run (mkMulti "getRetFunSmallBitmapzh" ["word", "word"]
    [b "bits" ["word"] 11, b "sz" ["word"] 12] (loc "sz" 12) ["word"]))
    ["stack-decode never-emit: getRetFunSmallBitmapzh"]
  expectBytes "isarggen-never" (run (mkMulti "isArgGenBigRetFunTypezh" ["int"]
    [b "fl" ["int"] 11] (loc "fl" 11) ["int"]))
    ["stack-decode never-emit: isArgGenBigRetFunTypezh"]
  -- (-) malformed in-family shapes refuse before any call.
  expectLeft "wrong-unit" (run (mkTail (pc "getStackInfoTableAddrzh" "other-unit")
    [MVarArg snapId] ["addr"] [snapB])) "unit"
  expectLeft "itbladdr-arity-2" (run (mkTail (pc "getStackInfoTableAddrzh" ghcInternal)
    binCall ["addr"] binArgs)) "arity"
  expectLeft "word-arity-1" (run (mkTail (pc "getWordzh" ghcInternal)
    [MVarArg snapId] ["word"] [snapB])) "arity"
  expectLeft "itbladdr-word-reps" (run (mkTail (pc "getStackInfoTableAddrzh" ghcInternal)
    [MVarArg snapId] ["word"] [snapB])) "result reps"
  expectLeft "underflow-lifted-reps" (run (mkTail (pc "getUnderflowFrameNextChunkzh" ghcInternal)
    binCall ["lifted"] binArgs)) "result reps"
  expectLeft "small-int-reps" (run (mkTail (pc "getSmallBitmapzh" ghcInternal)
    binCall ["word", "int"] binArgs)) "result reps"
  expectLeft "retfunsmall-addr-reps" (run (mkTail (pc "getRetFunSmallBitmapzh" ghcInternal)
    binCall ["addr", "word"] binArgs)) "result reps"
  expectLeft "isarggen-word-reps" (run (mkTail (pc "isArgGenBigRetFunTypezh" ghcInternal)
    binCall ["word"] binArgs)) "result reps"
  expectLeft "lifted-snapshot" (run (mkTail (pc "getWordzh" ghcInternal)
    binCall ["word"] [b "snap" ["lifted"] 1, offB])) "want unlifted"
  expectLeft "ref-offset" (run (mkTail (pc "getUnderflowFrameNextChunkzh" ghcInternal)
    binCall ["unlifted"] [snapB, b "off" ["lifted"] 2])) "word argument is a reference"
  expectLeft "itbladdr-literal" (run (mkTail (pc "getStackInfoTableAddrzh" ghcInternal)
    [MLitArg (NumberLit "int" "1")] ["addr"] [snapB])) "not an unlifted"
  -- (-) neighbouring spellings stay outside the family.
  expectLeft "itbl-size" (run (mkTail (pc "getStackInfoTableSizezh" ghcInternal)
    [MVarArg snapId] ["word"] [snapB])) ""
  expectLeft "primop-form" (run (mkTail (MPrimOp "getWordzh")
    binCall ["word"] binArgs)) ""
  putStrLn "JvmProductionStacktableCheck: ok"
