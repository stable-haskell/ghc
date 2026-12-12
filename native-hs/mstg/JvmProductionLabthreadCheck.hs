-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for thread label\\/census terminal transfers
-- (@labelThread#@, @threadLabel#@, @listThreads#@; slot labthread,
-- Goal 0037) through the public emitter ('lowerProductionArchive').
--
-- * Regression: the pinned-corpus shapes were refused as unsupported
--   multi primops (probe16: @labelThread# []@ in
--   @GHC.Internal.Conc.Sync.labelThread1@ \\/ @labelThreadByteArray#1@,
--   @listThreads# ["unlifted"]@ in @listThreads1@, @threadLabel#
--   ["int","unlifted"]@ in @threadLabel1@).
-- * Positive: each emits its exact RTS leg in the class bytes
--   (@ThreadLabelOps.setLabel@, @ThreadLabelOps.label@,
--   @ThreadObserveOps.listThreads@), in tail and multi shapes.
-- * Negative: wrong arity, reps, state token, lane or literal
--   shapes refuse fail-closed; out-of-family primops refuse.
--
-- Integration note: positives require the integrator hookup of
-- 'lowerThreadMeta' at the MOp callsites (not run this wave).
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
unitName = "main"; moduleName = "LabthreadCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon, duoCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
duoCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(#,#)" Nothing Nothing
tidId, bytesId, sId, xId :: MstgIdent
tidId = loc "tid" 1; bytesId = loc "bytes" 2; sId = loc "s" 3
xId = loc "x" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
stB, tidB, bytesB :: MstgBinder
stB = b "s" ["void"] 3; tidB = b "tid" ["unlifted"] 1
bytesB = b "bytes" ["unlifted"] 2
labelArgs, getArgs, listArgs :: [MstgArg]
labelArgs = [MVarArg tidId, MVarArg bytesId, MVarArg sId]
getArgs = [MVarArg tidId, MVarArg sId]
listArgs = [MVarArg sId]
opE :: String -> [MstgArg] -> [String] -> MstgExpr
opE prim args rs = MOp (MPrimOp prim) args (map MstgRep rs) Nothing
mkMod :: [MstgBinder] -> MstgExpr -> [String] -> MstgModule
mkMod entryArgs body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
          (MClosure "reentrant" "dont-care" [] entryArgs body
            (Just (map MstgRep entryRes)) Nothing)
tailMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [String] -> MstgModule
tailMod prim args rs entryArgs entryRes =
  mkMod entryArgs (opE prim args rs) entryRes
multiMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> [MstgBinder]
         -> MstgExpr -> [String] -> MstgModule
multiMod prim args rs entryArgs altBs body entryRes =
  mkMod entryArgs caseBody entryRes
  where
    dsRep = if null rs then ["void"] else rs
    con = if length altBs > 1 then duoCon else soloCon
    caseBody = MCase (opE prim args rs) (b "ds" dsRep 9)
      (MMultiAlt (toInteger (length altBs)))
      [MstgAlt (MDataAlt con) altBs body]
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
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label m needle = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
lit41 :: MstgExpr
lit41 = MLit (NumberLit "int" "41")
main :: IO ()
main = do
  -- (+) regression/positive: all three primops, tail and multi.
  expectCalls "labelThread#-multi"
    (multiMod "labelThread#" labelArgs [] [tidB, bytesB, stB] [b "st" ["void"] 4] lit41 ["int"])
    ["ghcjvm/rts/ThreadLabelOps", "setLabel", "(Lghcjvm/rts/ThreadId;Lghcjvm/rts/ByteArray;)V"]
  expectCalls "labelThread#-tail"
    (tailMod "labelThread#" labelArgs ["void"] [tidB, bytesB, stB] [])
    ["ghcjvm/rts/ThreadLabelOps", "setLabel"]
  expectCalls "listThreads#-multi"
    (multiMod "listThreads#" listArgs ["unlifted"] [stB] [b "x" ["unlifted"] 4] (MVar xId) ["unlifted"])
    ["ghcjvm/rts/ThreadObserveOps", "listThreads", "(Lghcjvm/rts/Fiber;)Lghcjvm/rts/HsArray;"]
  expectCalls "listThreads#-tail"
    (tailMod "listThreads#" listArgs ["void", "unlifted"] [stB] ["unlifted"])
    ["ghcjvm/rts/ThreadObserveOps", "listThreads"]
  expectCalls "threadLabel#-multi"
    (multiMod "threadLabel#" getArgs ["int", "unlifted"] [tidB, stB] [b "x" ["int"] 4, b "y" ["unlifted"] 5] (MVar xId) ["int"])
    ["ghcjvm/rts/ThreadLabelOps", "label", "(Lghcjvm/rts/ThreadId;)Lghcjvm/rts/ByteArray;"]
  expectCalls "threadLabel#-tail"
    (tailMod "threadLabel#" getArgs ["void", "int", "unlifted"]
      [tidB, stB] ["int", "unlifted"])
    ["ghcjvm/rts/ThreadLabelOps", "label"]
  -- (-) malformed in-family shapes refuse with the family named.
  expectLeft "label-arity-2" (tailMod "labelThread#" [MVarArg tidId, MVarArg sId] ["void"] [tidB, bytesB, stB] []) "labelThread# arity"
  expectLeft "label-reps"
    (tailMod "labelThread#" labelArgs ["int"] [tidB, bytesB, stB] ["int"])
    "result reps"
  expectLeft "label-literal-bytes" (tailMod "labelThread#" [MVarArg tidId, MLitArg (NumberLit "int" "1"), MVarArg sId] ["void"] [tidB, bytesB, stB] []) "ByteArray# argument must be a variable"
  expectLeft "label-word-tid"
    (tailMod "labelThread#" labelArgs ["void"]
      [b "tid" ["word"] 1, bytesB, stB] []) "reference argument is a word"
  expectLeft "list-arity-0"
    (tailMod "listThreads#" [] ["void", "unlifted"] [stB] ["unlifted"])
    "listThreads# arity"
  expectLeft "list-reps"
    (tailMod "listThreads#" listArgs ["lifted"] [stB] ["lifted"])
    "result reps"
  expectLeft "list-nontoken-state"
    (tailMod "listThreads#" [MVarArg tidId] ["void", "unlifted"]
      [tidB, stB] ["unlifted"]) "State# token"
  expectLeft "get-arity-1"
    (tailMod "threadLabel#" [MVarArg tidId] ["void", "int", "unlifted"]
      [tidB, stB] ["int", "unlifted"]) "threadLabel# arity"
  expectLeft "get-reps"
    (multiMod "threadLabel#" getArgs ["int", "lifted"] [tidB, stB]
      [b "x" ["int"] 4, b "y" ["lifted"] 5] (MVar xId) ["int"])
    "result reps"
  expectLeft "get-literal-tid" (tailMod "threadLabel#" [MLitArg (NumberLit "int" "1"), MVarArg sId] ["void", "int", "unlifted"] [tidB, stB] ["int", "unlifted"]) "ThreadId# argument must be a variable"
  expectLeft "get-nontoken-state" (tailMod "threadLabel#" [MVarArg tidId, MVarArg tidId] ["void", "int", "unlifted"] [tidB, stB] ["int", "unlifted"]) "State# token"
  expectLeft "outside-family"
    (tailMod "threadCapability#" getArgs ["void", "int"] [tidB, stB] ["int"])
    "unsupported"
  putStrLn "JvmProductionLabthreadCheck: ok"
