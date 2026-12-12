-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for byte-array pointer primops (@indexAddrArray#@,
-- @readAddrArray#@, @writeAddrArray#@ and @@Word8ArrayAsAddr#@ twins)
-- as @MOp@ nodes through the public emitter only
-- ('lowerProductionArchive'), Goal 0037 slot byteaddr42:
--
-- * Regression: these MOp scrutinees\\/tails were refused as
--   unsupported primops (no ByteArrayPointerOps family).
-- * Positive: each emits its exact @ghcjvm\\/rts\\/ByteArrayPointerOps@
--   static call (@(Object;J)LAddr;@ loads, @(Object;J,LAddr;)V@
--   stores) in the produced class bytes.
-- * Negative: arity, reps, state token, carrier and value lanes, and
--   a name outside the family refuse fail-closed.
--
-- Integration note: positives require integrator-owned @MOp@ wiring
-- of 'lowerByteAddrExtra' with the strict result check.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionByteaddr42Check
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
unitName = "main"; moduleName = "Byteaddr42Check"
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
baId, iId, aId, fId :: MstgIdent
baId = loc "ba" 1; iId = loc "i" 3; aId = loc "a" 5; fId = loc "f" 6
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
-- | @entry ba i a -> case prim args reps of MkSolo# f -> f@ (multi).
caseMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
caseMod prim reps args entryArgs = mkMod body (if null reps then ["int"] else reps) entryArgs where
  scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
  dsRep = if null reps then ["void"] else reps
  body = MCase scrut (b "ds" dsRep 9) (MMultiAlt 1)
    [MstgAlt (MDataAlt soloCon) [b "f" dsRep 6] altBody]
  altBody = if null reps then MLit (NumberLit "int" "7") else MVar fId
-- | @entry ba i a -> prim ba i a s@ (tail, stateful loads\\/stores).
tailMod :: String -> [String] -> [MstgArg] -> [String] -> MstgModule
tailMod prim reps args res =
  mkMod (MOp (MPrimOp prim) args (map MstgRep reps) Nothing) res stdArgs
baArg, iArg, aArg :: MstgBinder
baArg = b "ba" ["unlifted"] 1; iArg = b "i" ["int"] 3; aArg = b "a" ["addr"] 5
stdArgs :: [MstgBinder]
stdArgs = [baArg, iArg, aArg]
pureArgs, readArgs, writeArgs :: [MstgArg]
pureArgs = [MVarArg baId, MVarArg iId]
readArgs = pureArgs ++ [MVarArg voidGlobal]
writeArgs = pureArgs ++ [MVarArg aId, MVarArg voidGlobal]
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> IO ()
expectCall label m desc meth = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/ByteArrayPointerOps" prog
                      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no ByteArrayPointerOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
loadDesc, storeDesc :: String
loadDesc = "(Ljava/lang/Object;J)Lghcjvm/rts/Addr;"
storeDesc = "(Ljava/lang/Object;JLghcjvm/rts/Addr;)V"
main :: IO ()
main = do
  -- (+) regression/positive: every row, multi scrutinee.
  expectCall "indexAddrArray#-multi" (caseMod "indexAddrArray#" ["addr"] pureArgs stdArgs) loadDesc "indexAddrArray"
  expectCall "indexWord8ArrayAsAddr#-multi" (caseMod "indexWord8ArrayAsAddr#" ["addr"] pureArgs stdArgs) loadDesc "indexWord8ArrayAsAddr"
  expectCall "readAddrArray#-multi" (caseMod "readAddrArray#" ["addr"] readArgs stdArgs) loadDesc "readAddrArray"
  expectCall "readWord8ArrayAsAddr#-multi" (caseMod "readWord8ArrayAsAddr#" ["addr"] readArgs stdArgs) loadDesc "readWord8ArrayAsAddr"
  expectCall "writeAddrArray#-multi" (caseMod "writeAddrArray#" [] writeArgs stdArgs) storeDesc "writeAddrArray"
  expectCall "writeWord8ArrayAsAddr#-multi" (caseMod "writeWord8ArrayAsAddr#" [] writeArgs stdArgs) storeDesc "writeWord8ArrayAsAddr"
  -- (+) tail position for a stateful load and store.
  expectCall "readAddrArray#-tail" (tailMod "readAddrArray#" ["addr"] readArgs ["addr"]) loadDesc "readAddrArray"
  expectCall "writeWord8ArrayAsAddr#-tail" (tailMod "writeWord8ArrayAsAddr#" [] writeArgs []) storeDesc "writeWord8ArrayAsAddr"
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "arity" (runMod (caseMod "readAddrArray#" ["addr"] pureArgs stdArgs)) "byteaddr-extra primop readAddrArray# arity"
  expectLeft "result-rep" (runMod (caseMod "indexAddrArray#" ["int"] pureArgs stdArgs)) "result reps"
  expectLeft "state-not-token" (runMod (caseMod "readWord8ArrayAsAddr#" ["addr"] [MVarArg baId, MVarArg iId, MVarArg aId] stdArgs)) "State# token"
  expectLeft "word-carrier" (runMod (caseMod "indexAddrArray#" ["addr"] pureArgs [b "ba" ["word"] 1, iArg, aArg])) "reference argument is a word"
  expectLeft "literal-carrier" (runMod (caseMod "indexAddrArray#" ["addr"] [intL "0", MVarArg iId] stdArgs)) "carrier must be a variable"
  expectLeft "literal-value" (runMod (caseMod "writeAddrArray#" [] [MVarArg baId, MVarArg iId, intL "0", MVarArg voidGlobal] stdArgs)) "operand must be a variable"
  -- (-) a shape outside the family: no fallback, fail closed.
  expectLeft "outside-family" (runMod (caseMod "indexAddrArrayAsWord#" ["addr"] pureArgs stdArgs)) "unsupported"
  putStrLn "JvmProductionByteaddr42Check: ok"
