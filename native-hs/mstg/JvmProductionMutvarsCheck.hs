-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for stateful MutVar primops (@newMutVar#@,
-- @readMutVar#@, @writeMutVar#@) as @MMultiAlt@ scrutinees through
-- the public emitter only ('lowerProductionArchive'), Goal 0037:
--
-- * Regression: these MOp scrutinees were refused as unsupported
--   primops (the closure primop path has no stateful family).
-- * Positive: each emits its exact @ghcjvm.rts.MutVar@ call
--   (@<init>@ / @read@ / @write@) in the produced class bytes.
-- * Negative: wrong arity, mismatched physical result reps, a
--   word result, a non-token state argument, a word-lane cell, a
--   literal value, and @casMutVar#@ (outside the family) refuse
--   fail-closed with no MutVar call emitted.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionMutvarsCheck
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
unitName = "main"; moduleName = "MutvarsCheck"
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
  Right prog -> unless (hasUtf8 "ghcjvm/rts/MutVar" prog
                        && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no MutVar." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
valArg, stArg :: MstgBinder
valArg = b "v" ["lifted"] 1; stArg = b "s" ["void"] 3
cellArg :: MstgBinder
cellArg = b "mv" ["unlifted"] 2
newMod :: MstgModule
newMod = mkMod "newMutVar#" ["unlifted"] [MVarArg vId, MVarArg sId]
  [valArg, stArg] (b "cell" ["unlifted"] 4) (MVar (loc "cell" 4)) "unlifted"
readMod :: MstgModule
readMod = mkMod "readMutVar#" ["lifted"] [MVarArg mvId, MVarArg sId]
  [cellArg, stArg] (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted"
writeMod :: MstgModule
writeMod = mkMod "writeMutVar#" [] [MVarArg mvId, MVarArg vId, MVarArg sId]
  [cellArg, valArg, stArg] (b "st" ["void"] 4) (MVar vId) "lifted"
main :: IO ()
main = do
  -- (+) regression/positive: the three production MutVar ops.
  expectCall "newMutVar#" newMod "<init>"
  expectCall "readMutVar#" readMod "read"
  expectCall "writeMutVar#" writeMod "write"
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "new-arity-1" (runMod (mkMod "newMutVar#" ["unlifted"]
    [MVarArg vId] [valArg, stArg] (b "cell" ["unlifted"] 4)
    (MVar (loc "cell" 4)) "unlifted")) "mutvar newMutVar# arity"
  expectLeft "new-result-rep" (runMod (mkMod "newMutVar#" ["lifted"]
    [MVarArg vId, MVarArg sId] [valArg, stArg] (b "x" ["lifted"] 4)
    (MVar (loc "x" 4)) "lifted")) "result reps"
  expectLeft "read-word-result" (runMod (mkMod "readMutVar#" ["int"]
    [MVarArg mvId, MVarArg sId] [cellArg, stArg] (b "x" ["int"] 4)
    (MVar (loc "x" 4)) "int")) "word-valued"
  expectLeft "write-result-rep" (runMod (mkMod "writeMutVar#" ["lifted"]
    [MVarArg mvId, MVarArg vId, MVarArg sId] [cellArg, valArg, stArg]
    (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted")) "result reps"
  expectLeft "state-not-token" (runMod (mkMod "newMutVar#" ["unlifted"]
    [MVarArg vId, MVarArg vId] [valArg, stArg] (b "cell" ["unlifted"] 4)
    (MVar (loc "cell" 4)) "unlifted")) "State# token"
  expectLeft "word-cell" (runMod (mkMod "readMutVar#" ["lifted"]
    [MVarArg mvId, MVarArg sId] [b "mv" ["word"] 2, stArg]
    (b "x" ["lifted"] 4) (MVar (loc "x" 4)) "lifted"))
    "reference argument is a word"
  expectLeft "literal-value" (runMod (mkMod "newMutVar#" ["unlifted"]
    [intL "1", MVarArg sId] [valArg, stArg] (b "cell" ["unlifted"] 4)
    (MVar (loc "cell" 4)) "unlifted")) "value argument must be a variable"
  -- (-) CAS is outside this family: no fallback, fail closed.
  expectLeft "cas-outside-family" (runMod (mkMod "casMutVar#" ["int", "lifted"]
    [MVarArg mvId, MVarArg vId, MVarArg vId, MVarArg sId]
    [cellArg, valArg, stArg] (b "x" ["lifted"] 4) (MVar (loc "x" 4))
    "lifted")) "unsupported"
  putStrLn "JvmProductionMutvarsCheck: ok"
