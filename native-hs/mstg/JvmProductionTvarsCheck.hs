-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for stateful TVar primops (@newTVar#@,
-- @readTVarIO#@, @readTVar#@, @writeTVar#@) as @MMultiAlt@
-- scrutinees through the public emitter only
-- ('lowerProductionArchive'), Goal 0037:
--
-- * Regression: these MOp scrutinees were refused as
--   unsupported primops in the pinned 207 corpus
--   (@GHC.Internal.Conc.Sync@, @GHC.Internal.Event.Thread@).
-- * Positive: each emits its exact @ghcjvm.rts.Stm@ call
--   (@newTVar@ \/ @readTVarIO@ \/ @readTVar@ \/ @writeTVar@)
--   in the produced class bytes.
-- * Negative: wrong arity, mismatched physical result reps,
--   an @addr@ read result, a non-token state argument, a
--   word-lane cell, an @addr@-lane value, a literal value,
--   and malformed @atomically#@ refuse
--   fail-closed with no Stm call emitted.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionTvarsCheck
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
unitName = "main"; moduleName = "TvarsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
vId, tvId, sId :: MstgIdent
vId = loc "v" 1; tvId = loc "tv" 2; sId = loc "s" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry args -> case prim args of MkSolo# x -> body@.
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
  Right prog -> unless (hasUtf8 "ghcjvm/rts/Stm" prog
                        && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no Stm." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
valArg, stArg :: MstgBinder
valArg = b "v" ["lifted"] 1; stArg = b "s" ["void"] 3
cellArg :: MstgBinder
cellArg = b "tv" ["unlifted"] 2
addrValArg :: MstgBinder
addrValArg = b "v" ["addr"] 1
newMod, readIoMod, readMod, readUnliftedMod, writeMod :: MstgModule
newMod = mkMod "newTVar#" ["unlifted"] [MVarArg vId, MVarArg sId]
  [valArg, stArg] (b "cell" ["unlifted"] 4) (MVar (loc "cell" 4)) "unlifted"
readIoMod = mkMod "readTVarIO#" ["lifted"] [MVarArg tvId, MVarArg sId]
  [cellArg, stArg] (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted"
readMod = mkMod "readTVar#" ["lifted"] [MVarArg tvId, MVarArg sId]
  [cellArg, stArg] (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted"
readUnliftedMod = mkMod "readTVar#" ["unlifted"] [MVarArg tvId, MVarArg sId]
  [cellArg, stArg] (b "x" ["unlifted"] 4) (MVar (loc "x" 4)) "unlifted"
writeMod = mkMod "writeTVar#" [] [MVarArg tvId, MVarArg vId, MVarArg sId]
  [cellArg, valArg, stArg] (b "st" ["void"] 4) (MVar vId) "lifted"
main :: IO ()
main = do
  -- (+) regression/positive: the four production TVar ops.
  expectCall "newTVar#" newMod "newTVar"
  expectCall "readTVarIO#" readIoMod "readTVarIO"
  expectCall "readTVar#" readMod "readTVar"
  expectCall "readTVar#-unlifted" readUnliftedMod "readTVar"
  expectCall "writeTVar#" writeMod "writeTVar"
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "new-arity-1" (runMod (mkMod "newTVar#" ["unlifted"]
    [MVarArg vId] [valArg, stArg] (b "cell" ["unlifted"] 4)
    (MVar (loc "cell" 4)) "unlifted")) "tvar newTVar# arity"
  expectLeft "new-result-rep" (runMod (mkMod "newTVar#" ["lifted"]
    [MVarArg vId] [valArg, stArg] (b "x" ["lifted"] 4)
    (MVar (loc "x" 4)) "lifted")) "result reps"
  expectLeft "read-addr-result" (runMod (mkMod "readTVar#" ["addr"]
    [MVarArg tvId, MVarArg sId] [cellArg, stArg] (b "x" ["addr"] 4)
    (MVar (loc "x" 4)) "addr")) "boxed"
  expectLeft "readio-int-result" (runMod (mkMod "readTVarIO#" ["int"]
    [MVarArg tvId, MVarArg sId] [cellArg, stArg] (b "x" ["int"] 4)
    (MVar (loc "x" 4)) "int")) "boxed"
  expectLeft "write-result-rep" (runMod (mkMod "writeTVar#" ["lifted"]
    [MVarArg tvId, MVarArg vId, MVarArg sId] [cellArg, valArg, stArg]
    (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted")) "result reps"
  expectLeft "state-not-token" (runMod (mkMod "newTVar#" ["unlifted"]
    [MVarArg vId, MVarArg vId] [valArg, stArg] (b "cell" ["unlifted"] 4)
    (MVar (loc "cell" 4)) "unlifted")) "State# token"
  expectLeft "word-cell" (runMod (mkMod "readTVarIO#" ["lifted"]
    [MVarArg tvId, MVarArg sId] [b "tv" ["word"] 2, stArg]
    (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted"))
    "reference argument is a word"
  expectLeft "addr-value" (runMod (mkMod "writeTVar#" []
    [MVarArg tvId, MVarArg vId, MVarArg sId] [cellArg, addrValArg, stArg]
    (b "st" ["void"] 4) (MVar vId) "lifted")) "boxed"
  expectLeft "literal-value" (runMod (mkMod "newTVar#" ["unlifted"]
    [intL "1", MVarArg sId] [valArg, stArg] (b "cell" ["unlifted"] 4)
    (MVar (loc "cell" 4)) "unlifted")) "value argument must be a variable"
  -- (-) A missing state token on the surrounding transaction must fail closed.
  expectLeft "atomically-no-state" (runMod (mkMod "atomically#" ["lifted"]
    [MVarArg vId] [valArg, stArg] (b "x" ["lifted"] 4)
    (MVar (loc "x" 4)) "lifted")) "arity"
  putStrLn "JvmProductionTvarsCheck: ok"
