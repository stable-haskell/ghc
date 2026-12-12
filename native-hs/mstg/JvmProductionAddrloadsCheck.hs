-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for Addr load primops as @MOp@ nodes (slot addrloads,
-- Goal 0037), through the public emitter only ('lowerProductionArchive'):
-- * Regression: @readWideCharOffAddr#@ etc. refused as unsupported.
-- * Positive: assigned loads emit the exact @ghcjvm\/rts\/Addr@ call;
--   now-supported @indexWord16OffAddr#@, @writeInt8OffAddr#@ store and
--   @indexStablePtrOffAddr#@ (@[addr]@) likewise.
-- * Negative: arity, reps, carrier, state token refuse fail-closed.
-- Integration note: positives require integrator-owned @MOp@ wiring.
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
unitName = "main"; moduleName = "AddrloadsCheck"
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
aId, iId, fId :: MstgIdent
aId = loc "a" 1; iId = loc "i" 3; fId = loc "f" 5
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
-- | @entry a i -> case prim a i ... of MkSolo# f -> f@ (multi scrutinee).
readMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
readMod prim rep args entryArgs = mkMod body [rep] entryArgs
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
-- | @entry a i -> prim a i s@ (tail position, stateful reads).
tailMod :: String -> String -> MstgModule
tailMod prim rep = mkMod
  (MOp (MPrimOp prim) [MVarArg aId, MVarArg iId, MVarArg voidGlobal]
    [MstgRep rep] Nothing)
  [rep] stdArgs
-- | @entry a i -> case prim a i ... of s2 -> 7@ (state-only sequencing).
seqMod :: String -> [MstgArg] -> MstgModule
seqMod prim args = mkMod body ["int"] stdArgs where
  scrut = MOp (MPrimOp prim) args [] Nothing
  unit = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
  body = MCase scrut (b "s2" [] 9) (MMultiAlt 0) [MstgAlt (MDataAlt unit) [] (MLit (NumberLit "int" "7"))]
stdArgs :: [MstgBinder]
stdArgs = [b "a" ["addr"] 1, b "i" ["int"] 3]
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
  Right prog -> unless (hasUtf8 "ghcjvm/rts/Addr" prog
                      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no Addr." ++ meth ++ " " ++ desc))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
stateArgs :: [MstgArg]
stateArgs = [MVarArg aId, MVarArg iId, MVarArg voidGlobal]
pureArgs :: [MstgArg]
pureArgs = [MVarArg aId, MVarArg iId]
main :: IO ()
main = do
  -- (+) stateful reads: multi scrutinee and tail.
  expectCall "readWideCharOffAddr#-multi" "(J)J"
    (runMod (readMod "readWideCharOffAddr#" "word" stateArgs stdArgs)) "readWideCharOff"
  expectCall "readWideCharOffAddr#-tail" "(J)J"
    (runMod (tailMod "readWideCharOffAddr#" "word")) "readWideCharOff"
  expectCall "readInt32OffAddr#" "(J)J"
    (runMod (readMod "readInt32OffAddr#" "int32" stateArgs stdArgs)) "readWideCharOff"
  expectCall "readInt8OffAddr#" "(J)B"
    (runMod (readMod "readInt8OffAddr#" "int8" stateArgs stdArgs)) "readInt8Off"
  expectCall "readWord8OffAddr#" "(J)B"
    (runMod (readMod "readWord8OffAddr#" "word8" stateArgs stdArgs)) "readInt8Off"
  expectCall "readInt16OffAddr#" "(J)J"
    (runMod (readMod "readInt16OffAddr#" "int16" stateArgs stdArgs)) "readInt16Off"
  expectCall "readIntOffAddr#" "(J)J"
    (runMod (readMod "readIntOffAddr#" "int" stateArgs stdArgs)) "readInt64Off"
  expectCall "readAddrOffAddr#" "(J)Lghcjvm/rts/Addr;"
    (runMod (readMod "readAddrOffAddr#" "addr" stateArgs stdArgs)) "readAddrOff"
  -- (+) pure index loads (same load, no state token).
  expectCall "indexCharOffAddr#" "(J)C"
    (runMod (readMod "indexCharOffAddr#" "word" pureArgs stdArgs)) "readCharOff"
  expectCall "indexWord8OffAddr#" "(J)B"
    (runMod (readMod "indexWord8OffAddr#" "word8" pureArgs stdArgs)) "readInt8Off"
  expectCall "indexInt32OffAddr#" "(J)J"
    (runMod (readMod "indexInt32OffAddr#" "int32" pureArgs stdArgs)) "readWideCharOff"
  expectCall "indexWordOffAddr#" "(J)J"
    (runMod (tailModLit "indexWordOffAddr#" "word")) "readInt64Off"
  let invalidCase = MCase (MOp (MPrimOp "plusAddr#") pureArgs [MstgRep "addr"] Nothing) (b "ds" ["addr"] 9) (MPrimAlt (MstgRep "addr")) [MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar aId)]
  expectLeft "address-literal-alt" (runMod (mkMod invalidCase ["addr"] stdArgs)) "address case requires one default alternative"
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "read-arity-2" (runMod (readMod "readWideCharOffAddr#" "word"
    pureArgs stdArgs)) "addr load arity"
  expectLeft "read-wrong-reps" (runMod (readMod "readWideCharOffAddr#" "int32"
    stateArgs stdArgs)) "addr load result reps"
  expectLeft "literal-carrier" (runMod (readMod "indexWord8OffAddr#" "word8"
    [intL "1", MVarArg iId] stdArgs)) "addr load carrier"
  expectLeft "word-carrier" (runMod (readMod "indexWord8OffAddr#" "word8"
    pureArgs [b "a" ["word"] 1, b "i" ["int"] 3])) "reference argument is a word"
  expectLeft "bad-state-token" (runMod (readMod "readInt8OffAddr#" "int8"
    [MVarArg aId, MVarArg iId, MVarArg iId] stdArgs)) "addr load state token"
  -- (+) Word16 addr load: readInt16Off entry, word16 result rep.
  expectCall "indexWord16OffAddr#" "(J)J" (runMod (readMod "indexWord16OffAddr#" "word16" pureArgs stdArgs)) "readInt16Off"
  expectLeft "word16load-reps" (runMod (readMod "indexWord16OffAddr#" "int16" pureArgs stdArgs)) "addr load result reps"
  -- (+) store (lowerAddrStores) and stable load (lowerAddressExtra).
  expectCall "writeInt8OffAddr#" "(JB)V" (runMod (seqMod "writeInt8OffAddr#" [MVarArg aId, MVarArg iId, intL "65", MVarArg voidGlobal])) "writeInt8Off"
  expectLeft "writeInt8-arity" (runMod (seqMod "writeInt8OffAddr#" pureArgs)) "arity"
  expectCall "indexStablePtrOffAddr#" "(Lghcjvm/rts/Addr;J)Ljava/lang/Object;" (runMod (readMod "indexStablePtrOffAddr#" "addr" pureArgs stdArgs)) "indexStablePtrOffAddr"
  expectLeft "stablePtr-reps" (runMod (readMod "indexStablePtrOffAddr#" "word" pureArgs stdArgs)) "result reps"
  putStrLn "JvmProductionAddrloadsCheck: ok"
-- | Pure index load at tail position with a literal index operand.
tailModLit :: String -> String -> MstgModule
tailModLit prim rep = mkMod
  (MOp (MPrimOp prim) [MVarArg aId, intL "0"] [MstgRep rep] Nothing)
  [rep] stdArgs
