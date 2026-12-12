-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the remaining scalar byte-array element primops
-- (slot byteext42, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @readInt16Array#@ \\/ @indexFloatArray#@ etc. refused
--   as unsupported before this slice; stateful @readInt8Array#@ keeps
--   its existing 'lowerStateByteWrites' entry (no duplicate here).
-- * Positive: @Int8@ (pure only) \\/ @Int16@ \\/ @Int64@ \\/ @Word64@
--   \\/ @WideChar@ \\/ @Float@ \\/ @Double@ @read*\\/index*\\/write*@
--   forms emit the exact typed @ByteArrayOps@ call.
-- * Negative: reps, arity, carrier, state-token and out-of-family
--   @Word8ArrayAs*@ names refuse fail-closed.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionByteext42Check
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
unitName = "main"; moduleName = "Byteext42Check"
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
baId, iId, fId :: MstgIdent
baId = loc "ba" 1; iId = loc "i" 3; fId = loc "f" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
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
scrutMod :: String -> String -> [MstgArg] -> MstgModule
scrutMod prim rep args = mkMod body [rep] stdBaArgs
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
seqMod :: String -> [MstgArg] -> MstgModule
seqMod prim args = mkMod body ["int"] stdBaArgs
  where
    scrut = MOp (MPrimOp prim) args [] Nothing
    unit = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
    body = MCase scrut (b "s2" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt unit) [] (MLit (NumberLit "int" "7"))]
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
expectCall :: String -> Either String ProductionProgram -> String -> String -> IO ()
expectCall label res meth desc = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/ByteArrayOps" prog
                      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no ByteArrayOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
readArgs, pureArgs, writeArgs :: [MstgArg]
readArgs = [MVarArg baId, MVarArg iId, MVarArg voidGlobal]
pureArgs = [MVarArg baId, MVarArg iId]
writeArgs = [MVarArg baId, intL "0", intL "65", MVarArg voidGlobal]
readDesc, writeDesc :: String
readDesc = "(Lghcjvm/rts/ByteArray;J)J"; writeDesc = "(Lghcjvm/rts/ByteArray;JJ)V"
main :: IO ()
main = do
  -- (+) stateful reads (multi scrutinee) and pure index twins.
  mapM_ (\(p, r, m) -> expectCall p (runMod (scrutMod p r readArgs)) m readDesc)
    [ ("readInt16Array#", "int16", "indexInt16")
    , ("readInt64Array#", "int64", "indexInt64")
    , ("readWord64Array#", "word64", "indexWord64")
    , ("readWideCharArray#", "word", "indexWideChar")
    , ("readFloatArray#", "float", "indexFloatBits")
    , ("readDoubleArray#", "double", "indexDoubleBits") ]
  mapM_ (\(p, r, m) -> expectCall p (runMod (scrutMod p r pureArgs)) m readDesc)
    [ ("indexInt8Array#", "int8", "indexInt8")
    , ("indexInt16Array#", "int16", "indexInt16")
    , ("indexInt64Array#", "int64", "indexInt64")
    , ("indexWord64Array#", "word64", "indexWord64")
    , ("indexWideCharArray#", "word", "indexWideChar")
    , ("indexFloatArray#", "float", "indexFloatBits")
    , ("indexDoubleArray#", "double", "indexDoubleBits") ]
  expectCall "readInt16Array#-tail"
    (runMod (mkMod (MOp (MPrimOp "readInt16Array#") readArgs
      [MstgRep "int16"] Nothing) ["int16"] stdBaArgs)) "indexInt16" readDesc
  -- (+) stateful writes (state-only sequencing, literal operands).
  mapM_ (\(p, m) -> expectCall p (runMod (seqMod p writeArgs)) m writeDesc)
    [ ("writeInt16Array#", "writeInt16")
    , ("writeInt64Array#", "writeInt64")
    , ("writeWord64Array#", "writeWord64")
    , ("writeWideCharArray#", "writeWideChar")
    , ("writeFloatArray#", "writeFloatBits")
    , ("writeDoubleArray#", "writeDoubleBits") ]
  -- Regression: stateful Int8 read keeps its existing entry.
  expectCall "readInt8Array#-regression"
    (runMod (scrutMod "readInt8Array#" "int8" readArgs)) "indexInt8" readDesc
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "readFloat-as-double" (runMod (scrutMod "readFloatArray#" "double" readArgs)) "result reps"
  expectLeft "indexWideChar-as-word64" (runMod (scrutMod "indexWideCharArray#" "word64" pureArgs)) "result reps"
  expectLeft "write-arity-3" (runMod (seqMod "writeDoubleArray#" (take 3 writeArgs))) "byte-extra primop arity"
  expectLeft "read-arity-2" (runMod (scrutMod "readInt64Array#" "int64" pureArgs)) "byte-extra primop arity"
  expectLeft "pure-arity-3" (runMod (scrutMod "indexInt8Array#" "int8" readArgs)) "byte-extra primop arity"
  expectLeft "literal-carrier" (runMod (seqMod "writeFloatArray#"
    [intL "1", intL "0", intL "65", MVarArg voidGlobal])) "carrier"
  expectLeft "bad-state-token" (runMod (scrutMod "readWord64Array#" "word64"
    [MVarArg baId, MVarArg iId, MVarArg iId])) "byte-extra primop"
  -- Adjacent byte-offset operations resolve through the shared dispatcher.
  expectCall "indexAsWord64" (runMod (scrutMod "indexWord8ArrayAsWord64#" "word64" pureArgs)) "asWord64" readDesc
  expectCall "readAsFloat" (runMod (scrutMod "readWord8ArrayAsFloat#" "float" readArgs)) "asFloatBits" readDesc
  expectLeft "indexAsWord128-outside" (runMod (scrutMod "indexWord8ArrayAsWord128#" "word64" pureArgs)) "unsupported"
  putStrLn "JvmProductionByteext42Check: ok"
