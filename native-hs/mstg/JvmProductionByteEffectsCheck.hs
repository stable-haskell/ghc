-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for stateful byte-array primops as @MOp@ nodes (slot
-- byteeffects, Goal 0037), through the public emitter only:
-- * Regression: @readWordArray#@ etc. refused as unsupported primops.
-- * Positive: assigned primops emit the exact typed @ByteArrayOps@ call;
--   now-supported @readIntArray#@ and @...NonOverlapping#@ copy likewise.
-- * Negative: arity, reps, carrier and state token refuse fail-closed.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionByteEffectsCheck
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
unitName = "main"; moduleName = "ByteEffectsCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
glob :: String -> String -> String -> String -> MstgIdent
glob u m ns n = MstgIdent (Just u) (Just m) ns n Nothing Nothing
voidGlobal :: MstgIdent
voidGlobal = glob "ghc-internal" "GHC.Internal.Prim" "v" "void#"
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
baId, dstId, iId, vId, fId :: MstgIdent
baId = loc "ba" 1; dstId = loc "dst" 2; iId = loc "i" 3; vId = loc "v" 4; fId = loc "f" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL, wordL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
wordL r = MLitArg (NumberLit "word" r)
mkMod :: MstgExpr -> [String] -> [MstgBinder] -> MstgModule
mkMod body res entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep res)) Nothing)
-- | @entry ba i -> case read ba i s of MkSolo# f -> f@ (multi scrutinee).
readMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
readMod prim rep args entryArgs = mkMod body [rep] entryArgs
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
-- | @entry ... -> case prim ... of s2 -> 7@ (state-only sequencing).
seqMod :: String -> [MstgArg] -> [MstgBinder] -> MstgModule
seqMod prim args entryArgs = mkMod body ["int"] entryArgs
  where
    scrut = MOp (MPrimOp prim) args [] Nothing
    unit = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
    body = MCase scrut (b "s2" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt unit) [] (MLit (NumberLit "int" "7"))]
-- | @entry ba i -> readWordArray# ba i s@ (tail position).
tailMod :: MstgModule
tailMod = mkMod (MOp (MPrimOp "readWordArray#")
    [MVarArg baId, MVarArg iId, MVarArg voidGlobal] [MstgRep "word"] Nothing)
  ["word"] stdBaArgs
stdBaArgs :: [MstgBinder]
stdBaArgs = [b "ba" ["unlifted"] 1, b "i" ["int"] 3]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> String -> Either String ProductionProgram -> String -> IO ()
expectCall label desc res meth = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/ByteArrayOps" prog
                      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no ByteArrayOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
readArgs :: [MstgArg]
readArgs = [MVarArg baId, MVarArg iId, MVarArg voidGlobal]
main :: IO ()
main = do
  -- (+) reads: multi scrutinee and tail, incl. narrow-8 signedness split.
  expectCall "readWordArray#-multi" "(Lghcjvm/rts/ByteArray;J)J"
    (runMod (readMod "readWordArray#" "word" readArgs stdBaArgs)) "indexWord"
  expectCall "readWordArray#-tail" "(Lghcjvm/rts/ByteArray;J)J"
    (runMod tailMod) "indexWord"
  expectCall "readWord8Array#" "(Lghcjvm/rts/ByteArray;J)J"
    (runMod (readMod "readWord8Array#" "word8" readArgs stdBaArgs)) "indexWord8"
  expectCall "readInt8Array#" "(Lghcjvm/rts/ByteArray;J)J"
    (runMod (readMod "readInt8Array#" "int8" readArgs stdBaArgs)) "indexInt8"
  -- (+) writes / copy / set: state-only sequencing, literal + var operands.
  let wArgs = [MVarArg baId, MVarArg iId, MVarArg vId, MVarArg voidGlobal]
      wBinders = [b "ba" ["unlifted"] 1, b "i" ["int"] 3, b "v" ["word"] 4]
  expectCall "writeWordArray#" "(Lghcjvm/rts/ByteArray;JJ)V"
    (runMod (seqMod "writeWordArray#" wArgs wBinders)) "writeWord"
  expectCall "writeWord8Array#" "(Lghcjvm/rts/ByteArray;JJ)V"
    (runMod (seqMod "writeWord8Array#"
      [MVarArg baId, intL "0", wordL "65", MVarArg voidGlobal] stdBaArgs)) "writeWord8"
  expectCall "writeInt8Array#" "(Lghcjvm/rts/ByteArray;JJ)V"
    (runMod (seqMod "writeInt8Array#"
      [MVarArg baId, intL "0", intL "65", MVarArg voidGlobal] stdBaArgs)) "writeInt8"
  let copyArgs = [MVarArg baId, intL "0", MVarArg dstId, intL "0", intL "8", MVarArg voidGlobal]
      copyBinders = [b "ba" ["unlifted"] 1, b "dst" ["unlifted"] 2]
      copyDesc = "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)V"
  mapM_ (\p -> expectCall p copyDesc (runMod (seqMod p copyArgs copyBinders)) "copy")
    ["copyByteArray#", "copyMutableByteArray#"]
  expectCall "setByteArray#" "(Lghcjvm/rts/ByteArray;JJJ)V"
    (runMod (seqMod "setByteArray#"
      [MVarArg baId, intL "0", intL "8", intL "65", MVarArg voidGlobal] stdBaArgs)) "set"
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "write-arity-3" (runMod (seqMod "writeWordArray#"
    [MVarArg baId, MVarArg iId, MVarArg vId] wBinders)) "state byte-array arity"
  expectLeft "read-arity-2" (runMod (readMod "readWordArray#" "word"
    [MVarArg baId, MVarArg iId] stdBaArgs)) "state byte-array arity"
  expectLeft "read-word8-as-word" (runMod (readMod "readWord8Array#" "word"
    readArgs stdBaArgs)) "result reps"
  expectLeft "read-int8-as-int" (runMod (readMod "readInt8Array#" "int"
    readArgs stdBaArgs)) "result reps"
  expectLeft "read-wrong-reps" (runMod (readMod "readWordArray#" "int"
    readArgs stdBaArgs)) "state byte-array result reps"
  expectLeft "literal-carrier" (runMod (seqMod "writeWordArray#"
    [intL "1", MVarArg iId, MVarArg vId, MVarArg voidGlobal] wBinders)) "carrier"
  expectLeft "word-carrier" (runMod (seqMod "writeWordArray#"
    [MVarArg baId, MVarArg iId, MVarArg vId, MVarArg voidGlobal]
    [b "ba" ["word"] 1, b "i" ["int"] 3, b "v" ["word"] 4])) "reference argument is a word"
  expectLeft "bad-state-token" (runMod (seqMod "writeWordArray#"
    [MVarArg baId, MVarArg iId, MVarArg vId, MVarArg iId] wBinders)) "state token"
  -- (+) now-supported twins: readIntArray# (indexInt) and the
  -- NonOverlapping copy (ByteArrayOps.copy, same memmove entry).
  expectCall "readIntArray#" "(Lghcjvm/rts/ByteArray;J)J" (runMod (readMod "readIntArray#" "int" readArgs stdBaArgs)) "indexInt"
  expectCall "copyNonOverlapping" copyDesc (runMod (seqMod "copyMutableByteArrayNonOverlapping#" copyArgs copyBinders)) "copy"
  -- (-) malformed twins for the same two primops refuse.
  expectLeft "readIntArray#-reps" (runMod (readMod "readIntArray#" "word" readArgs stdBaArgs)) "result reps"
  expectLeft "copyNonOverlapping-arity" (runMod (seqMod "copyMutableByteArrayNonOverlapping#" [MVarArg baId, intL "0", MVarArg dstId, intL "0", intL "8"] copyBinders)) "arity"
  putStrLn "JvmProductionByteEffectsCheck: ok"
