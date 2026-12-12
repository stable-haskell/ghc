-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for stateful/size byte-array primops as @MMultiAlt@
-- scrutinees (slot bytearrays, Goal 0037), through the public emitter
-- only ('lowerProductionArchive'):
--
-- * Regression: @GHC.Internal.ArrayArray.newArrayArray#@ lowers
--   @newByteArray# [0#, void#] -> [unlifted]@ as an @MOp@ scrutinee;
--   before this family it refused as an unsupported primop.
-- * Positive: @newByteArray#@, @newPinnedByteArray#@,
--   @unsafeFreezeByteArray#@, @sizeofByteArray#@,
--   @sizeofMutableByteArray#@ and @getSizeofMutableByteArray#@ emit
--   the typed @ghcjvm.rts.ByteArrayOps@ call in the produced class
--   bytes (reference result for new/freeze, @long@ for sizes).
-- * Negative: wrong arity, a non-state-token state argument, wrong
--   physical result reps, a non-variable or word-lane carrier, and a
--   reference-lane size refuse fail-closed; out-of-family
--   @newAlignedPinnedByteArray#@ requires an explicit alignment.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSlotBytearraysCheck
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
unitName = "main"; moduleName = "SlotBytearraysCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
voidTok :: MstgArg
voidTok = MVarArg (MstgIdent (Just "ghc-internal")
  (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing)
baId, iId, fId :: MstgIdent
baId = loc "ba" 1; iId = loc "i" 2; fId = loc "f" 3
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry args -> case prim args of MkSolo# f -> f@, at result rep @rep@.
mkMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim rep args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 3] (MVar fId)]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep rep]) Nothing)
iArgs :: [MstgBinder]
iArgs = [b "i" ["int"] 2]
baArgs :: [MstgBinder]
baArgs = [b "ba" ["unlifted"] 1]
run :: String -> String -> [MstgArg] -> [MstgBinder]
    -> Either String ProductionProgram
run prim rep args entryArgs = case
    lowerProductionArchive [mkMod prim rep args entryArgs] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> String -> String -> [MstgArg] -> [MstgBinder] -> IO ()
expectCall prim rep meth args entryArgs =
  case run prim rep args entryArgs of
    Left why -> failCheck (prim ++ " refused: " ++ why)
    Right prog -> do
      let owner = if take 3 prim == "new" then "AllocationCharge" else "ByteArrayOps"
      unless (hasUtf8 ("ghcjvm/rts/" ++ owner) prog && hasUtf8 meth prog)
        (failCheck (prim ++ " emitted no " ++ owner ++ "." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression: the exact pinned corpus shape.
  expectCall "newByteArray#" "unlifted" "newByteArrayCharged"
    [intL "0", voidTok] iArgs
  -- GHC.Internal.Bignum.BigNat supplies the global real-world token.
  let world u = MVarArg (MstgIdent (Just u) (Just "GHC.Internal.Prim")
                  "v" "realWorld#" Nothing Nothing)
  expectCall "newByteArray#" "unlifted" "newByteArrayCharged"
    [MVarArg iId, world "ghc-internal"] iArgs
  expectLeft "foreign-world" (run "newByteArray#" "unlifted"
    [MVarArg iId, world "foreign"] iArgs) "arity/state"
  -- (+) the remaining family members, variable operands.
  expectCall "newByteArray#" "unlifted" "newByteArrayCharged"
    [MVarArg iId, voidTok] iArgs
  expectCall "newPinnedByteArray#" "unlifted" "newPinnedByteArrayCharged"
    [MVarArg iId, voidTok] iArgs
  expectCall "unsafeFreezeByteArray#" "unlifted" "freeze"
    [MVarArg baId, voidTok] baArgs
  expectCall "sizeofByteArray#" "int" "sizeof" [MVarArg baId] baArgs
  expectCall "sizeofMutableByteArray#" "int" "sizeof" [MVarArg baId] baArgs
  expectCall "getSizeofMutableByteArray#" "int" "sizeof"
    [MVarArg baId, voidTok] baArgs
  -- (-) malformed in-family shapes refuse before any call.
  expectLeft "new-arity-1" (run "newByteArray#" "unlifted"
    [MVarArg iId] iArgs) "arity/state"
  expectLeft "new-nonstate" (run "newByteArray#" "unlifted"
    [MVarArg iId, MVarArg iId] iArgs) "arity/state"
  expectLeft "new-result-reps" (run "newByteArray#" "lifted"
    [MVarArg iId, voidTok] iArgs) "result reps"
  expectLeft "new-ref-size" (run "newByteArray#" "unlifted"
    [MVarArg baId, voidTok] [b "ba" ["unlifted"] 1, b "i" ["int"] 2])
    "word argument is a reference"
  expectLeft "freeze-literal-carrier" (run "unsafeFreezeByteArray#"
    "unlifted" [intL "1", voidTok] baArgs) "carrier"
  expectLeft "freeze-nonstate" (run "unsafeFreezeByteArray#" "unlifted"
    [MVarArg baId, MVarArg baId] baArgs) "arity/state"
  expectLeft "sizeof-arity-2" (run "sizeofByteArray#" "int"
    [MVarArg baId, voidTok] baArgs) "arity/state"
  expectLeft "sizeof-word-carrier" (run "sizeofMutableByteArray#" "int"
    [MVarArg baId] [b "ba" ["word"] 1]) "reference argument is a word"
  expectLeft "getsizeof-no-state" (run "getSizeofMutableByteArray#" "int"
    [MVarArg baId] baArgs) "arity/state"
  expectCall "newAlignedPinnedByteArray#" "unlifted" "newAlignedPinnedByteArrayCharged"
    [MVarArg iId, MVarArg iId, voidTok] iArgs
  expectLeft "aligned-missing-alignment" (run "newAlignedPinnedByteArray#"
    "unlifted" [MVarArg iId, voidTok] iArgs) "arity/state"
  expectLeft "aligned-non-token" (run "newAlignedPinnedByteArray#"
    "unlifted" [MVarArg iId, intL "8", MVarArg iId] iArgs) "arity/state"
  putStrLn "JvmProductionSlotBytearraysCheck: ok"
