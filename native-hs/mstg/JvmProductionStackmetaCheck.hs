-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for stack-decode metadata primcalls (slot stackmeta,
-- Goal 0037) through 'lowerProductionArchive': the pinned
-- @GHC.Internal.Stack.Decode@ getters plus @aToWordzh@.
-- Regression: probe22 refused all these shapes. Positive: live getters
-- emit @StackDecodeFacade@ entries, BCO\/RET_FUN getters emit the pinned
-- never-emit fault, @aToWordzh@ emits @ClosurePtrOps.aToWordzh@ (tail and
-- multi). Negative: unit\/arity\/reps\/lane\/literal shapes and
-- neighbouring spellings (clone, small-bitmap, primop forms) refuse.
-- Integration note: positives need the integrator hookup of
-- 'lowerStackMeta' at the @MOp@ callsites (not run this wave).
-- Raw-closure regression: a @case getStackClosurezh ...@ with a
-- single default arm must bind the raw stack-frame pointer without
-- @enterForCaseReturn@ (forcing an update frame would force its
-- blackhole); ordinary variable cases still force-enter, and
-- malformed primcall shapes / data arms over the primcall refuse.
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
unitName = "main"; moduleName = "StackmetaCheck"; ghcInternal = "ghc-internal"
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
cId :: MstgIdent
cId = loc "c" 9
closureScrut :: String -> [MstgArg] -> [String] -> MstgExpr
closureScrut unit args reps =
  MOp (pc "getStackClosurezh" unit) args (map MstgRep reps) Nothing
mkClosureCase :: MstgAltType -> MstgExpr -> [MstgBinder] -> MstgModule
mkClosureCase ty scrut entryArgs =
  mkMod entryArgs (MCase scrut (b "c" ["lifted"] 9) ty
    [MstgAlt MDefaultAlt [] (MVar cId)]) ["lifted"]
mkClosureDataCase :: MstgModule
mkClosureDataCase =
  mkMod binArgs (MCase (closureScrut ghcInternal binCall ["lifted"])
    (b "c" ["lifted"] 9) MPolyAlt
    [MstgAlt (MDataAlt soloCon) [] (MVar cId)]) ["lifted"]
mkOrdinaryCase :: MstgModule
mkOrdinaryCase =
  mkMod [b "x" ["lifted"] 1] (MCase (MVar (loc "x" 1))
    (b "c" ["lifted"] 9) MPolyAlt
    [MstgAlt MDefaultAlt [] (MVar cId)]) ["lifted"]
run :: MstgModule -> Either String ProductionProgram
run moduled = case lowerProductionArchive [moduled] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectBytes :: String -> Either String ProductionProgram -> [String] -> IO ()
expectBytes label res needles = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectRawClosure :: String -> Either String ProductionProgram -> IO ()
expectRawClosure label res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> do
    unless (all (`hasUtf8` prog) (facade "getStackClosure"))
      (failCheck (label ++ " emitted no getStackClosure call"))
    unless (not (hasUtf8 "enterForCaseReturn" prog))
      (failCheck (label ++ " force-entered raw stack closure"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
facade :: String -> [String]
facade method = ["ghcjvm/rts/StackDecodeFacade", method]
main :: IO ()
main = do
  -- (+) regression/positive: tail singles and multi tuples.
  expectBytes "fields-tail" (run (mkTail (pc "getStackFieldszh" ghcInternal)
    [MVarArg snapId] ["word32"] [snapB])) (facade "getStackFields")
  expectBytes "closure-tail" (run (mkTail (pc "getStackClosurezh" ghcInternal)
    binCall ["lifted"] binArgs)) (facade "getStackClosure")
  expectBytes "atoword-tail" (run (mkTail (pc "aToWordzh" ghcInternal)
    [MVarArg snapId] ["word"] [b "snap" ["lifted"] 1]))
    ["ghcjvm/rts/ClosurePtrOps", "aToWordzh"]
  expectBytes "advance-multi" (run (mkMulti "advanceStackFrameLocationzh"
    ["unlifted", "word", "int"]
    [b "nxt" ["unlifted"] 11, b "off2" ["word"] 12, b "has" ["int"] 13]
    (loc "has" 13) ["int"])) (facade "advanceStackFrameLocation")
  expectBytes "itbl-multi" (run (mkMulti "getInfoTableAddrszh" ["addr", "addr"]
    [b "s1" ["addr"] 11, b "s2" ["addr"] 12] (loc "s1" 11) ["addr"]))
    (facade "getInfoTableAddrs")
  expectBytes "large-multi" (run (mkMulti "getLargeBitmapzh" ["addr", "word"]
    [b "bm" ["addr"] 11, b "sz" ["word"] 12] (loc "sz" 12) ["word"]))
    (facade "getLargeBitmap")
  expectBytes "bco-never" (run (mkMulti "getBCOLargeBitmapzh" ["addr", "word"]
    [b "bm" ["addr"] 11, b "sz" ["word"] 12] (loc "sz" 12) ["word"]))
    ["stack-decode never-emit: getBCOLargeBitmapzh"]
  expectBytes "retfun-never" (run (mkMulti "getRetFunLargeBitmapzh" ["addr", "word"]
    [b "bm" ["addr"] 11, b "sz" ["word"] 12] (loc "sz" 12) ["word"]))
    ["stack-decode never-emit: getRetFunLargeBitmapzh"]
  -- Regression (+): exact raw stack-closure case binds without
  -- force-enter (poly and alg alt kinds reaching the ref case);
  -- ordinary variable demand still force-enters.
  expectRawClosure "closure-case-poly" (run (mkClosureCase MPolyAlt
    (closureScrut ghcInternal binCall ["lifted"]) binArgs))
  expectRawClosure "closure-case-alg" (run (mkClosureCase (MAlgAlt soloCon)
    (closureScrut ghcInternal binCall ["lifted"]) binArgs))
  expectBytes "ordinary-var-demand" (run mkOrdinaryCase)
    ["enterForCaseReturn"]
  -- (-) raw case refuses malformed primcall shapes and data arms.
  expectLeft "closure-case-wrong-unit" (run (mkClosureCase MPolyAlt
    (closureScrut "other-unit" binCall ["lifted"]) binArgs)) "unit"
  expectLeft "closure-case-wrong-reps" (run (mkClosureCase MPolyAlt
    (closureScrut ghcInternal binCall ["unlifted"]) binArgs)) "result reps"
  expectLeft "closure-case-arity" (run (mkClosureCase MPolyAlt
    (closureScrut ghcInternal [MVarArg snapId] ["lifted"]) binArgs)) "arity"
  expectLeft "closure-case-lifted-snapshot" (run (mkClosureCase MPolyAlt
    (closureScrut ghcInternal binCall ["lifted"])
    [b "snap" ["lifted"] 1, offB])) "want unlifted"
  expectLeft "closure-case-ref-offset" (run (mkClosureCase MPolyAlt
    (closureScrut ghcInternal binCall ["lifted"])
    [snapB, b "off" ["lifted"] 2])) "word argument is a reference"
  expectLeft "closure-case-data-arm" (run mkClosureDataCase)
    "unknown constructor"
  -- (-) malformed in-family shapes refuse before any call.
  expectLeft "wrong-unit" (run (mkTail (pc "getStackFieldszh" "other-unit")
    [MVarArg snapId] ["word32"] [snapB])) "unit"
  expectLeft "fields-arity-2" (run (mkTail (pc "getStackFieldszh" ghcInternal)
    binCall ["word32"] binArgs)) "arity"
  expectLeft "advance-arity-1" (run (mkTail (pc "advanceStackFrameLocationzh" ghcInternal)
    [MVarArg snapId] ["unlifted", "word", "int"] [snapB])) "arity"
  expectLeft "fields-word-reps" (run (mkTail (pc "getStackFieldszh" ghcInternal)
    [MVarArg snapId] ["word"] [snapB])) "result reps"
  expectLeft "advance-short-reps" (run (mkTail (pc "advanceStackFrameLocationzh" ghcInternal)
    binCall ["unlifted", "word"] binArgs)) "result reps"
  expectLeft "large-swapped-reps" (run (mkTail (pc "getLargeBitmapzh" ghcInternal)
    binCall ["word", "addr"] binArgs)) "result reps"
  expectLeft "atoword-int-reps" (run (mkTail (pc "aToWordzh" ghcInternal)
    [MVarArg snapId] ["int"] [b "snap" ["lifted"] 1])) "result reps"
  expectLeft "lifted-snapshot" (run (mkTail (pc "getStackFieldszh" ghcInternal)
    [MVarArg snapId] ["word32"] [b "snap" ["lifted"] 1])) "want unlifted"
  expectLeft "addr-snapshot" (run (mkTail (pc "getStackClosurezh" ghcInternal)
    binCall ["lifted"] [b "snap" ["addr"] 1, offB])) "want unlifted"
  expectLeft "ref-offset" (run (mkTail (pc "getStackClosurezh" ghcInternal)
    binCall ["lifted"] [snapB, b "off" ["lifted"] 2])) "word argument is a reference"
  expectLeft "atoword-addr-operand" (run (mkTail (pc "aToWordzh" ghcInternal)
    [MVarArg snapId] ["word"] [b "snap" ["addr"] 1])) "want lifted/unlifted"
  expectLeft "atoword-literal" (run (mkTail (pc "aToWordzh" ghcInternal)
    [MLitArg (NumberLit "int" "1")] ["word"] [snapB])) "not a boxed"
  -- (-) neighbouring spellings stay outside the family.
  expectLeft "clone-stack" (run (mkTail (pc "stg_cloneMyStackzh" ghcInternal)
    [MVarArg snapId] ["unlifted"] [snapB])) ""
  expectBytes "small-bitmap" (run (mkTail (pc "getSmallBitmapzh" ghcInternal)
    binCall ["word", "word"] binArgs)) (facade "getSmallBitmap")
  expectLeft "small-bitmap-wrong-result" (run (mkTail (pc "getSmallBitmapzh" ghcInternal)
    binCall ["word"] binArgs)) ""
  expectLeft "primop-form" (run (mkTail (MPrimOp "getStackFieldszh")
    [MVarArg snapId] ["word32"] [snapB])) ""
  putStrLn "JvmProductionStackmetaCheck: ok"
