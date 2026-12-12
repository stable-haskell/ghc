-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for thread-query primops through the public
-- emitter ('lowerProductionArchive'), Goal 0037 slot primwho:
-- single-lane @myThreadId#@, @isCurrentThreadBound#@,
-- @listThreads#@, @labelThread#@, @getCurrentCCS#@, @getCCSOf#@
-- and multi @threadStatus#@.
--
-- * Regression: the pinned-corpus scrutinees were refused as
--   unsupported multi primops (probe16: labelThread#, threadStatus#
--   via threadCapability, getCurrentCCS#, getCCSOf#, listThreads#).
-- * Positive: each emits its exact RTS leg in the class bytes.
-- * Negative: wrong arity, mismatched result reps, non-token
--   state, word\/literal CCS dummy, and out-of-family primop
--   refuse fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'lowerThreadQueries' (before 'lowerMaskQuery', tail and multi)
-- and 'lowerThreadMulti' at the MOp callsites (not run this wave).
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
unitName = "main"; moduleName = "PrimwhoCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
sId, xId, tidId, bytesId, dummyId :: MstgIdent
sId = loc "s" 2; xId = loc "x" 4
tidId = loc "tid" 1; bytesId = loc "bytes" 3; dummyId = loc "dummy" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> [MstgBinder]
      -> MstgExpr -> String -> MstgModule
mkMod prim resReps args entryArgs altBs body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt (toInteger (length altBs)))
      [MstgAlt (MDataAlt soloCon) altBs body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
one :: String -> [String] -> [MstgArg] -> [MstgBinder] -> String -> MstgModule
one prim reps args entry entryRes =
  mkMod prim reps args entry [b "x" reps 4] (MVar xId) entryRes
stateOnly :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
stateOnly prim args entry = mkMod prim [] args entry [b "st" ["void"] 4]
  (MLit (NumberLit "int" "41")) "int"
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> IO ()
expectCall label m owner meth = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 owner prog && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
stBind, tidB, bytesB, dummyB :: MstgBinder
stBind = b "s" ["void"] 2; tidB = b "tid" ["unlifted"] 1
bytesB = b "bytes" ["unlifted"] 3; dummyB = b "dummy" ["lifted"] 1
lit41 :: MstgExpr
lit41 = MLit (NumberLit "int" "41")
statusMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> [MstgBinder] -> MstgModule
statusMod prim reps args entry altBs =
  mkMod prim reps args entry altBs (MVar xId) "int"
main :: IO ()
main = do
  expectCall "myThreadId#" (one "myThreadId#" ["unlifted"] [MVarArg sId] [stBind] "unlifted")
    "ghcjvm/rts/ThreadId" "forFiber"
  expectCall "isCurrentThreadBound#"
    (one "isCurrentThreadBound#" ["int"] [MVarArg sId] [stBind] "int")
    "ghcjvm/rts/ThreadLabelOps" "isCurrentThreadBound"
  expectCall "listThreads#" (one "listThreads#" ["unlifted"] [MVarArg sId] [stBind] "unlifted")
    "ghcjvm/rts/ThreadObserveOps" "listThreads"
  expectCall "labelThread#" (stateOnly "labelThread#"
    [MVarArg tidId, MVarArg bytesId, MVarArg sId] [tidB, bytesB, stBind])
    "ghcjvm/rts/ThreadLabelOps" "setLabel"
  expectCall "getCurrentCCS#" (one "getCurrentCCS#" ["addr"]
    [MVarArg dummyId, MVarArg sId] [dummyB, stBind] "addr")
    "ghcjvm/rts/Addr" "nullAddr"
  expectCall "getCCSOf#" (one "getCCSOf#" ["addr"]
    [MVarArg dummyId, MVarArg sId] [dummyB, stBind] "addr")
    "ghcjvm/rts/Addr" "nullAddr"
  expectCall "threadStatus#" (statusMod "threadStatus#" ["int", "int", "int"]
    [MVarArg tidId, MVarArg sId] [tidB, stBind]
    [b "x" ["int"] 4, b "y" ["int"] 5, b "z" ["int"] 6])
    "ghcjvm/rts/ThreadOps" "status"
  expectLeft "unknown-thread-query" (runMod (statusMod "threadCapability#" ["int"]
    [MVarArg tidId, MVarArg sId] [tidB, stBind] [b "x" ["int"] 4])) "unsupported"
  expectLeft "bound-arity" (runMod (one "isCurrentThreadBound#" ["int"] [] [stBind] "int"))
    "thread-query isCurrentThreadBound# arity"
  expectLeft "bound-reps" (runMod (one "isCurrentThreadBound#" ["lifted"] [MVarArg sId] [stBind] "lifted"))
    "result reps"
  expectLeft "label-reps" (runMod (one "labelThread#" ["int"]
    [MVarArg tidId, MVarArg bytesId, MVarArg sId] [tidB, bytesB, stBind] "int"))
    "result reps"
  expectLeft "label-state" (runMod (stateOnly "labelThread#"
    [MVarArg tidId, MVarArg bytesId, MVarArg tidId] [tidB, bytesB, stBind]))
    "State# token"
  expectLeft "ccs-word-dummy" (runMod (mkMod "getCurrentCCS#" ["addr"]
    [MVarArg dummyId, MVarArg sId] [b "dummy" ["word"] 1, stBind]
    [b "x" ["addr"] 4] lit41 "int")) "reference argument is a word"
  expectLeft "ccs-lit-dummy" (runMod (one "getCCSOf#" ["addr"]
    [MLitArg (NumberLit "int" "1"), MVarArg sId] [stBind] "addr"))
    "dummy argument is not a reference variable"
  expectLeft "status-reps" (runMod (statusMod "threadStatus#" ["int", "int"]
    [MVarArg tidId, MVarArg sId] [tidB, stBind] [b "x" ["int"] 4, b "y" ["int"] 5]))
    "declares result reps"
  expectLeft "status-arity" (runMod (statusMod "threadStatus#" ["int", "int", "int"]
    [MVarArg tidId] [tidB] [b "x" ["int"] 4, b "y" ["int"] 5, b "z" ["int"] 6]))
    "arity"
  expectLeft "status-state" (runMod (statusMod "threadStatus#" ["int", "int", "int"]
    [MVarArg tidId, MVarArg tidId] [tidB, stBind]
    [b "x" ["int"] 4, b "y" ["int"] 5, b "z" ["int"] 6])) "State# token"
  expectLeft "outside-family" (runMod (one "noSuchPrimwhoPrimop#" ["int"]
    [MVarArg sId] [stBind] "int")) "unsupported"
  putStrLn "JvmProductionPrimwhoCheck: ok"
