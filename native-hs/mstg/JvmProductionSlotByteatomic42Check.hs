-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the narrow byte-array CAS rows added to
-- @lowerByteAtomic@ (slot byteatomic42, Goal 0037), through the
-- public emitter only ('lowerProductionArchive'):
--
-- * Regression: @casInt8Array#@ \/ @casInt16Array#@ (pinned corpus
--   @GHC.Internal.PrimopWrappers@, reps @int8@ \/ @int16@) refused
--   as out-of-family.
-- * Positive: both rows emit the exact
--   @NarrowByteArrayCasOps.casInt8@ \/ @casInt16@
--   @(Ljava/lang/Object;JJJ)J@ call (multi scrutinee and tail);
--   the existing typed @casInt64Array#@ row still emits its
--   @ByteArrayOps@ call.
-- * Negative: wrong reps, arity, literal carrier, bad state token
--   refuse fail-closed; @fetchNandIntArray#@ (handler-owned
--   resumable in production, no exact eager target) still refuses.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSlotByteatomic42Check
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
unitName = "main"; moduleName = "Byteatomic42Check"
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
expectCall :: String -> Either String ProductionProgram
           -> String -> String -> String -> IO ()
expectCall label res owner meth desc = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 owner prog && hasUtf8 meth prog
                      && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ desc))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
st :: MstgArg
st = MVarArg voidGlobal
casArgs, fetchArgs :: [MstgArg]
casArgs = [MVarArg baId, intL "0", intL "0", intL "1", st]
fetchArgs = [MVarArg baId, intL "0", intL "1", st]
main :: IO ()
main = do
  -- (+) narrow CAS rows emit the exact Object-overload calls (multi).
  expectCall "casInt8Array#" (runMod (scrutMod "casInt8Array#" "int8" casArgs))
    "ghcjvm/rts/NarrowByteArrayCasOps" "casInt8" "(Ljava/lang/Object;JJJ)J"
  expectCall "casInt16Array#" (runMod (scrutMod "casInt16Array#" "int16" casArgs))
    "ghcjvm/rts/NarrowByteArrayCasOps" "casInt16" "(Ljava/lang/Object;JJJ)J"
  -- (+) tail narrow CAS (single-result case shape).
  expectCall "casInt16Array#-tail"
    (runMod (mkMod (MOp (MPrimOp "casInt16Array#") casArgs
      [MstgRep "int16"] Nothing) ["int16"] stdBaArgs))
    "ghcjvm/rts/NarrowByteArrayCasOps" "casInt16" "(Ljava/lang/Object;JJJ)J"
  -- (+) existing typed row unchanged (owner/descriptor not swapped).
  expectCall "casInt64Array#" (runMod (scrutMod "casInt64Array#" "int64" casArgs))
    "ghcjvm/rts/ByteArrayOps" "casInt64" "(Lghcjvm/rts/ByteArray;JJJ)J"
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "cas8-as-int16" (runMod (scrutMod "casInt8Array#" "int16" casArgs)) "result reps"
  expectLeft "cas16-as-int8" (runMod (scrutMod "casInt16Array#" "int8" casArgs)) "result reps"
  expectLeft "cas8-as-int" (runMod (scrutMod "casInt8Array#" "int" casArgs)) "result reps"
  expectLeft "cas8-arity-4" (runMod (scrutMod "casInt8Array#" "int8" (take 4 casArgs))) "byte-atomic primop arity"
  expectLeft "cas16-literal-carrier" (runMod (scrutMod "casInt16Array#" "int16"
    [intL "1", intL "0", intL "0", intL "1", st])) "carrier"
  expectLeft "cas8-bad-state" (runMod (scrutMod "casInt8Array#" "int8"
    [MVarArg baId, intL "0", intL "0", intL "1", MVarArg iId])) "byte-atomic primop"
  -- (-) fetchNand has no exact eager target: still refused, never
  -- approximated through the spinning ByteArrayOps.fetchNandWord.
  expectLeft "fetchNand-outside" (runMod (scrutMod "fetchNandIntArray#" "int" fetchArgs)) ""
  putStrLn "JvmProductionSlotByteatomic42Check: ok"
