-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for extra byte-array element primops as @MOp@ nodes
-- (slot arraymore, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @readIntArray#@ \/ @writeIntArray#@ \/
--   @writeCharArray#@ \/ @writeWord8ArrayAsWord#@ \/ @indexIntArray#@
--   (the pinned-corpus forms) refused as unsupported primops, and
--   @indexWord8ArrayAsWord#@ must keep its existing byte-load entry.
-- * Positive: the @Int@\/@Char@\/@Word16@\/@Int32@\/@Word32@ element
--   forms, their byte-offset @As*@ twins, and the pure @index*@
--   twins emit the exact typed @ByteArrayOps@ call (multi scrutinee,
--   state-only sequencing, and one tail read).
-- * Negative: arity, reps, carrier, state-token, and out-of-family
--   names (@readInt16Array#@, @indexWord8ArrayAsInt#@) refuse
--   fail-closed.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionByteExtraArraymoreCheck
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
unitName = "main"; moduleName = "ByteExtraArraymoreCheck"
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
-- | @entry ba i -> case prim ba i ... of MkSolo# f -> f@ (multi scrutinee).
scrutMod :: String -> String -> [MstgArg] -> MstgModule
scrutMod prim rep args = mkMod body [rep] stdBaArgs
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
-- | @entry ba i -> case prim ... of s2 -> 7@ (state-only sequencing).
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
expectCall :: String -> Either String ProductionProgram -> String -> IO ()
expectCall label res meth = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/ByteArrayOps" prog
                      && hasUtf8 meth prog
                      && hasUtf8 "(Lghcjvm/rts/ByteArray;J" prog)
    (failCheck (label ++ " emitted no ByteArrayOps." ++ meth))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
readArgs, pureArgs, writeArgs :: [MstgArg]
readArgs = [MVarArg baId, MVarArg iId, MVarArg voidGlobal]
pureArgs = [MVarArg baId, MVarArg iId]
writeArgs = [MVarArg baId, intL "0", intL "65", MVarArg voidGlobal]
main :: IO ()
main = do
  -- (+) stateful reads (multi scrutinee) and one tail read.
  mapM_ (\(p, r, m) -> expectCall p (runMod (scrutMod p r readArgs)) m)
    [ ("readIntArray#", "int", "indexInt")
    , ("readCharArray#", "word", "indexChar")
    , ("readWord8ArrayAsWord#", "word", "asWord")
    , ("readWord16Array#", "word16", "indexWord16")
    , ("readInt32Array#", "int32", "indexInt32")
    , ("readWord32Array#", "word32", "indexWord32")
    , ("readWord8ArrayAsWord16#", "word16", "asWord16")
    , ("readWord8ArrayAsInt32#", "int32", "asInt32")
    , ("readWord8ArrayAsWord32#", "word32", "asWord32") ]
  expectCall "readIntArray#-tail"
    (runMod (mkMod (MOp (MPrimOp "readIntArray#") readArgs
      [MstgRep "int"] Nothing) ["int"] stdBaArgs)) "indexInt"
  -- (+) stateful writes (state-only sequencing, literal operands).
  mapM_ (\(p, m) -> expectCall p (runMod (seqMod p writeArgs)) m)
    [ ("writeIntArray#", "writeInt")
    , ("writeCharArray#", "writeChar")
    , ("writeWord8ArrayAsWord#", "writeAsWord")
    , ("writeWord16Array#", "writeWord16")
    , ("writeInt32Array#", "writeInt32")
    , ("writeWord32Array#", "writeWord32")
    , ("writeWord8ArrayAsWord16#", "writeAsWord16")
    , ("writeWord8ArrayAsInt32#", "writeAsInt32")
    , ("writeWord8ArrayAsWord32#", "writeAsWord32") ]
  -- (+) pure immutable index twins; existing AsWord load unchanged.
  mapM_ (\(p, r, m) -> expectCall p (runMod (scrutMod p r pureArgs)) m)
    [ ("indexIntArray#", "int", "indexInt")
    , ("indexCharArray#", "word", "indexChar")
    , ("indexWord16Array#", "word16", "indexWord16")
    , ("indexInt32Array#", "int32", "indexInt32")
    , ("indexWord32Array#", "word32", "indexWord32")
    , ("indexWord8ArrayAsWord16#", "word16", "asWord16")
    , ("indexWord8ArrayAsInt32#", "int32", "asInt32")
    , ("indexWord8ArrayAsWord32#", "word32", "asWord32")
    , ("indexWord8ArrayAsWord#", "word", "asWord") ]
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "readInt-as-word" (runMod (scrutMod "readIntArray#" "word" readArgs)) "result reps"
  expectLeft "readWord16-as-word32" (runMod (scrutMod "readWord16Array#" "word32" readArgs)) "result reps"
  expectLeft "write-arity-3" (runMod (seqMod "writeIntArray#" (take 3 writeArgs))) "byte-extra primop arity"
  expectLeft "read-arity-2" (runMod (scrutMod "readIntArray#" "int" pureArgs)) "byte-extra primop arity"
  expectLeft "pure-arity-3" (runMod (scrutMod "indexIntArray#" "int" readArgs)) "byte-extra primop arity"
  expectLeft "literal-carrier" (runMod (seqMod "writeCharArray#"
    [intL "1", intL "0", intL "65", MVarArg voidGlobal])) "carrier"
  expectLeft "bad-state-token" (runMod (scrutMod "readIntArray#" "int"
    [MVarArg baId, MVarArg iId, MVarArg iId])) "byte-extra primop"
  -- (-) names outside the assigned family refuse fail-closed.
  expectLeft "readInt16-outside" (runMod (scrutMod "readInt16Array#" "int16" readArgs)) ""
  expectLeft "indexAsInt-outside" (runMod (scrutMod "indexWord8ArrayAsInt#" "int" pureArgs)) ""
  putStrLn "JvmProductionByteExtraArraymoreCheck: ok"
