-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for remaining scalar Word8ArrayAs* primops as @MOp@
-- nodes (slot byteas42, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: the @Char@\/@WideChar@\/@Int@\/@Int16@\/@Int64@\/
--   @Word64@\/@Float@\/@Double@ @index*@\/@read*@\/@write*@
--   Word8ArrayAs forms refused as unsupported primops.
-- * Positive: all twenty-four emit the exact typed
--   @ByteArrayOps@ call (multi scrutinee, state-only sequencing,
--   one tail read).
-- * Negative: arity, reps, carrier, state-token, and out-of-family
--   names (@Addr@ rows) refuse fail-closed.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionByteAsExtraByteas42Check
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
unitName = "main"; moduleName = "ByteAsExtraByteas42Check"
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
scalarRows :: [(String, String, String, String)]
scalarRows =
  [ ("Char", "word", "asChar", "writeAsChar")
  , ("WideChar", "word", "asWideChar", "writeAsWideChar")
  , ("Int", "int", "asInt", "writeAsInt")
  , ("Int16", "int16", "asInt16", "writeAsInt16")
  , ("Int64", "int64", "asInt64", "writeAsInt64")
  , ("Word64", "word64", "asWord64", "writeAsWord64")
  , ("Float", "float", "asFloatBits", "writeAsFloatBits")
  , ("Double", "double", "asDoubleBits", "writeAsDoubleBits") ]
main :: IO ()
main = do
  -- (+) stateful reads (multi scrutinee) and pure index twins.
  mapM_ (\(t, r, m, _) -> do
           expectCall ("read" ++ t) (runMod (scrutMod
             ("readWord8ArrayAs" ++ t ++ "#") r readArgs)) m
           expectCall ("index" ++ t) (runMod (scrutMod
             ("indexWord8ArrayAs" ++ t ++ "#") r pureArgs)) m)
    scalarRows
  expectCall "readInt-tail"
    (runMod (mkMod (MOp (MPrimOp "readWord8ArrayAsInt#") readArgs
      [MstgRep "int"] Nothing) ["int"] stdBaArgs)) "asInt"
  -- (+) stateful writes (state-only sequencing, literal operands).
  mapM_ (\(t, _, _, m) -> expectCall ("write" ++ t)
    (runMod (seqMod ("writeWord8ArrayAs" ++ t ++ "#") writeArgs)) m)
    scalarRows
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "readInt-as-word" (runMod (scrutMod "readWord8ArrayAsInt#" "word" readArgs)) "result reps"
  expectLeft "readFloat-as-double" (runMod (scrutMod "readWord8ArrayAsFloat#" "double" readArgs)) "result reps"
  expectLeft "write-arity-3" (runMod (seqMod "writeWord8ArrayAsInt#" (take 3 writeArgs))) "byte-as-extra primop arity"
  expectLeft "read-arity-2" (runMod (scrutMod "readWord8ArrayAsInt#" "int" pureArgs)) "byte-as-extra primop arity"
  expectLeft "pure-arity-3" (runMod (scrutMod "indexWord8ArrayAsChar#" "word" readArgs)) "byte-as-extra primop arity"
  expectLeft "literal-carrier" (runMod (seqMod "writeWord8ArrayAsChar#"
    [intL "1", intL "0", intL "65", MVarArg voidGlobal])) "carrier"
  expectLeft "bad-state-token" (runMod (scrutMod "readWord8ArrayAsDouble#" "double"
    [MVarArg baId, MVarArg iId, MVarArg iId])) "byte-as-extra primop"
  -- Address loads are supported, but a byte array cannot serve as an Addr#.
  expectLeft "indexAsAddr-wrong-rep" (runMod (scrutMod "indexWord8ArrayAsAddr#" "word" pureArgs)) "result reps"
  expectLeft "writeAsAddr-bytearray" (runMod (seqMod "writeWord8ArrayAsAddr#"
    [MVarArg baId, intL "0", MVarArg baId, MVarArg voidGlobal])) "operand must be an address"
  putStrLn "JvmProductionByteAsExtraByteas42Check: ok"
