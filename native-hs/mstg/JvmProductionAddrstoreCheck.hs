-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for stateful Addr store primops (@writeWord8OffAddr#@,
-- @writeWideCharOffAddr#@, @writeInt64OffAddr#@, @writeInt16OffAddr#@
-- and kin) as @MMultiAlt@ scrutinees through the public emitter only
-- ('lowerProductionArchive'), Goal 0037:
--
-- * Regression: these MOp scrutinees were refused as unsupported
--   primops (no stateful Addr-store family).
-- * Positive: each emits its exact @ghcjvm.rts.Addr@ instance call
--   (@writeInt8Off@ \/ @writeWideCharOff@ \/ @writeInt64Off@ \/
--   @writeInt16Off@ \/ @writeInt32OffAt@) in the produced class bytes.
-- * Negative: wrong arity, mismatched physical result reps, a
--   non-token state argument, a word-lane or literal carrier, and a
--   name outside the family refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionAddrstoreCheck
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
unitName = "main"; moduleName = "AddrstoreCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
aId, iId, vId, sId :: MstgIdent
aId = loc "a" 10; iId = loc "i" 11; vId = loc "v" 12; sId = loc "s" 13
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
  Right prog -> unless (hasUtf8 "ghcjvm/rts/Addr" prog
                        && hasUtf8 meth prog)
    (failCheck (label ++ " emitted no Addr." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
addrArg, idxArg, valArg, stArg :: MstgBinder
addrArg = b "a" ["addr"] 10; idxArg = b "i" ["int"] 11
valArg = b "v" ["int"] 12; stArg = b "s" ["void"] 13
storeArgs :: [MstgArg]
storeArgs = [MVarArg aId, MVarArg iId, MVarArg vId, MVarArg sId]
entryArgs :: [MstgBinder]
entryArgs = [addrArg, idxArg, valArg, stArg]
storeMod :: String -> MstgModule
storeMod prim = mkMod prim [] storeArgs entryArgs (b "st" ["void"] 4)
  (MVar vId) "int"
main :: IO ()
main = do
  -- (+) regression/positive: one row per Addr entry shape.
  expectCall "writeWord8OffAddr#" (storeMod "writeWord8OffAddr#") "writeInt8Off"
  expectCall "writeWideCharOffAddr#" (storeMod "writeWideCharOffAddr#") "writeWideCharOff"
  expectCall "writeInt64OffAddr#" (storeMod "writeInt64OffAddr#") "writeInt64Off"
  expectCall "writeInt16OffAddr#" (storeMod "writeInt16OffAddr#") "writeInt16Off"
  expectCall "writeWord8OffAddrAsInt32#" (storeMod "writeWord8OffAddrAsInt32#") "writeInt32OffAt"
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "arity-3" (runMod (mkMod "writeInt64OffAddr#" []
    [MVarArg aId, MVarArg iId, MVarArg vId] entryArgs (b "st" ["void"] 4)
    (MVar vId) "int")) "addr-store writeInt64OffAddr# arity"
  expectLeft "result-rep" (runMod (mkMod "writeInt64OffAddr#" ["int"]
    storeArgs entryArgs (b "x" ["int"] 4) (MVar vId) "int")) "result reps"
  expectLeft "state-not-token" (runMod (mkMod "writeWord8OffAddr#" []
    [MVarArg aId, MVarArg iId, MVarArg vId, MVarArg vId] entryArgs
    (b "st" ["void"] 4) (MVar vId) "int")) "State# token"
  expectLeft "word-carrier" (runMod (mkMod "writeInt16OffAddr#" []
    storeArgs [b "a" ["word"] 10, idxArg, valArg, stArg]
    (b "st" ["void"] 4) (MVar vId) "int")) "reference argument is a word"
  expectLeft "literal-carrier" (runMod (mkMod "writeWideCharOffAddr#" []
    [intL "0", MVarArg iId, MVarArg vId, MVarArg sId] entryArgs
    (b "st" ["void"] 4) (MVar vId) "int")) "carrier must be a variable"
  -- (-) a store shape outside the family: no fallback, fail closed.
  expectLeft "outside-family" (runMod (storeMod "writeWord16OffAddrAsInt#"))
    "unsupported"
  putStrLn "JvmProductionAddrstoreCheck: ok"
