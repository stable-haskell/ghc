-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for table-label carriers of the stateless addr
-- loads (slot addrload48, Goal 0037), through the public emitter
-- only ('lowerProductionArchive'):
--
-- * Regression: @indexWord16OffAddr#@ over
--   @hs_bytestring_digit_pairs_table@ and @indexWord64OffAddr#@
--   over the RealFloat pow5 split tables (the exact interim47b
--   shapes) refused with "addr load carrier ... must be a
--   variable or a pinned literal address".
-- * Positive: those carrier/load pairs emit the @Addr@ load
--   (@readInt16Off@ \/ @readInt64Off@) over the planned @$lit@
--   table slot, in multi-scrutinee and tail position; the old
--   @readWord16OffAddr#@ hex-table row is unchanged.
-- * Negative: cross pairings, a stateful twin over a table
--   label, a wrong label kind, an unknown label, a numeric
--   carrier and wrong result reps refuse fail-closed.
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
unitName = "main"; moduleName = "Addrload48Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
aId, iId, fId :: MstgIdent
aId = loc "a" 1; iId = loc "i" 3; fId = loc "f" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
table :: String -> MstgArg
table n = MLitArg (LabelLit n "data")
digitPairs, pow5D, pow5DInv, pow5F, pow5FInv :: MstgArg
digitPairs = table "hs_bytestring_digit_pairs_table"
pow5D = table "hs_bytestring_double_pow5_split"
pow5DInv = table "hs_bytestring_double_pow5_inv_split"
pow5F = table "hs_bytestring_float_pow5_split"
pow5FInv = table "hs_bytestring_float_pow5_inv_split"
stdArgs :: [MstgBinder]
stdArgs = [b "a" ["addr"] 1, b "i" ["int"] 3]
mkMod :: MstgExpr -> [String] -> MstgModule
mkMod body res = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] stdArgs body
        (Just (map MstgRep res)) Nothing)
readMod :: String -> String -> [MstgArg] -> MstgModule
readMod prim rep args = mkMod body [rep]
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 5] (MVar fId)]
tailMod :: String -> String -> [MstgArg] -> MstgModule
tailMod prim rep args = mkMod (MOp (MPrimOp prim) args [MstgRep rep] Nothing)
  [rep]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> [String] -> Either String ProductionProgram -> IO ()
expectCall label needles res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
load16, load64 :: [String]
load16 = ["ghcjvm/rts/Addr", "readInt16Off", "(J)J"]
load64 = ["ghcjvm/rts/Addr", "readInt64Off", "(J)J"]
main :: IO ()
main = do
  -- Regression (+): exact interim47b shapes, multi and tail.
  expectCall "digit-multi" load16
    (runMod (readMod "indexWord16OffAddr#" "word16" [digitPairs, intL "0"]))
  expectCall "digit-tail" load16
    (runMod (tailMod "indexWord16OffAddr#" "word16" [digitPairs, intL "4"]))
  expectCall "pow5d-multi" load64
    (runMod (readMod "indexWord64OffAddr#" "word64" [pow5D, intL "0"]))
  expectCall "pow5dinv-tail" load64
    (runMod (tailMod "indexWord64OffAddr#" "word64" [pow5DInv, intL "8"]))
  -- Positive: remaining pow5 tables and variable carriers.
  expectCall "pow5f" load64
    (runMod (readMod "indexWord64OffAddr#" "word64" [pow5F, intL "0"]))
  expectCall "pow5finv" load64
    (runMod (tailMod "indexWord64OffAddr#" "word64" [pow5FInv, intL "0"]))
  expectCall "variable-16" load16
    (runMod (readMod "indexWord16OffAddr#" "word16" [MVarArg aId, MVarArg iId]))
  expectCall "variable-64" load64
    (runMod (readMod "indexWord64OffAddr#" "word64" [MVarArg aId, intL "0"]))
  -- Negative: cross pairings keep the carrier refusal.
  expectLeft "pow5-under-16"
    (runMod (readMod "indexWord16OffAddr#" "word16" [pow5D, intL "0"]))
    "addr load carrier"
  expectLeft "digit-under-64"
    (runMod (readMod "indexWord64OffAddr#" "word64" [digitPairs, intL "0"]))
    "addr load carrier"
  expectLeft "digit-under-read16"
    (runMod (readMod "readWord16OffAddr#" "word16"
      [digitPairs, intL "0", MVarArg voidGlobal]))
    "addr load carrier"
  expectLeft "digit-as-function"
    (runMod (readMod "indexWord16OffAddr#" "word16"
      [MLitArg (LabelLit "hs_bytestring_digit_pairs_table" "function"), intL "0"]))
    "addr load carrier"
  expectLeft "unknown-label"
    (runMod (readMod "indexWord64OffAddr#" "word64"
      [table "hs_bytestring_pow5_split", intL "0"]))
    "addr load carrier"
  expectLeft "numeric-carrier"
    (runMod (readMod "indexWord16OffAddr#" "word16" [intL "1", intL "0"]))
    "addr load carrier"
  expectLeft "digit-wrong-reps"
    (runMod (readMod "indexWord16OffAddr#" "word64" [digitPairs, intL "0"]))
    "addr load result reps"
  putStrLn "JvmProductionAddrload48Check: ok"
