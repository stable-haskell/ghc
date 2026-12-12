-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pure @compareByteArrays#@ primop as an
-- @MOp@ node (slot bytecmp42, Goal 0037), through the public emitter
-- only ('lowerProductionArchive'):
--
-- * Regression: @compareByteArrays#@ (@Data.Array.Byte@,
--   @Data.ByteString.Short.Internal@, @Data.Text@ family, declared
--   @result_reps ["int"]@ in closure41) refused as an unsupported
--   primop scrutinee.
-- * Positive: variable and literal offsets\\/size (zero size
--   included) emit the exact typed
--   @ghcjvm\\/rts\\/ByteArrayOps.compare(ByteArray,long,ByteArray,long,long)long@
--   call behind both carrier checkcasts, in multi-scrutinee and
--   tail positions, leaving the single @long@ @int@ lane.
-- * Negative: wrong arity, wrong physical result reps, a literal or
--   word-lane array operand, a reference-lane offset, and an
--   out-of-family spelling refuse fail-closed.
--
-- Integration note: positives require the one-line hookup of
-- 'lowerByteCompare' at the @MOp@ site in 'JvmProductionLower'
-- (integrator-owned, with the strict result-rep check there for
-- tail and multi scrutinees).
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSlotBytecmp42Check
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
unitName = "main"; moduleName = "SlotBytecmp42Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
baId, bbId, iId, jId, nId, fId :: MstgIdent
baId = loc "ba" 1; bbId = loc "bb" 2; iId = loc "i" 3; jId = loc "j" 4
nId = loc "n" 5; fId = loc "f" 6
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
-- | @entry -> case prim args of MkSolo# f -> f@ (multi scrutinee).
refMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
refMod prim args reps entryArgs = mkMod body ["int"] entryArgs
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep reps) Nothing
    body = MCase scrut (b "ds" ["int"] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" ["int"] 6] (MVar fId)]
-- | @entry -> prim args@ (tail position).
tailMod :: String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
tailMod prim args reps entryArgs =
  mkMod (MOp (MPrimOp prim) args (map MstgRep reps) Nothing) reps entryArgs
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> Either String ProductionProgram -> IO ()
expectCall label res = case res of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/ByteArrayOps" prog
                      && hasUtf8 "compare" prog && hasUtf8 cmpDesc prog
                      && hasUtf8 "ghcjvm/rts/ByteArray" prog)
    (failCheck (label ++ " emitted no ByteArrayOps.compare " ++ cmpDesc))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
cmpDesc :: String
cmpDesc = "(Lghcjvm/rts/ByteArray;JLghcjvm/rts/ByteArray;JJ)J"
stdArgs :: [MstgBinder]
stdArgs = [b "ba" ["unlifted"] 1, b "bb" ["unlifted"] 2, b "i" ["int"] 3
          , b "j" ["int"] 4, b "n" ["int"] 5]
varCall :: [MstgArg]
varCall = [MVarArg baId, MVarArg iId, MVarArg bbId, MVarArg jId, MVarArg nId]
litCall :: [MstgArg]
litCall = [MVarArg baId, intL "0", MVarArg bbId, intL "2", intL "0"]
main :: IO ()
main = do
  -- (+) variable operands (multi and tail) and literal offsets/size,
  -- zero size included: the direct typed call, no empty-range bypass.
  expectCall "multi-var" (runMod (refMod "compareByteArrays#" varCall ["int"] stdArgs))
  expectCall "tail-var" (runMod (tailMod "compareByteArrays#" varCall ["int"] stdArgs))
  expectCall "multi-lit0" (runMod (refMod "compareByteArrays#" litCall ["int"] stdArgs))
  expectCall "tail-lit0" (runMod (tailMod "compareByteArrays#" litCall ["int"] stdArgs))
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "arity-4" (runMod (refMod "compareByteArrays#"
    [MVarArg baId, MVarArg iId, MVarArg bbId, MVarArg jId] ["int"] stdArgs)) "byte-compare"
  expectLeft "arity-6" (runMod (refMod "compareByteArrays#"
    (varCall ++ [MVarArg nId]) ["int"] stdArgs)) "byte-compare"
  expectLeft "reps-empty" (runMod (refMod "compareByteArrays#" varCall [] stdArgs)) "result reps"
  expectLeft "reps-word" (runMod (tailMod "compareByteArrays#" varCall ["word"] stdArgs)) "result reps"
  expectLeft "reps-two" (runMod (tailMod "compareByteArrays#" varCall ["int", "int"] stdArgs)) "result reps"
  expectLeft "literal-first" (runMod (refMod "compareByteArrays#"
    [intL "1", MVarArg iId, MVarArg bbId, MVarArg jId, MVarArg nId] ["int"] stdArgs)) "must be a variable"
  expectLeft "literal-second" (runMod (tailMod "compareByteArrays#"
    [MVarArg baId, MVarArg iId, intL "1", MVarArg jId, MVarArg nId] ["int"] stdArgs)) "must be a variable"
  expectLeft "word-first" (runMod (refMod "compareByteArrays#" varCall ["int"]
    [b "ba" ["word"] 1, b "bb" ["unlifted"] 2, b "i" ["int"] 3, b "j" ["int"] 4, b "n" ["int"] 5])) "reference argument is a word"
  expectLeft "ref-offset" (runMod (refMod "compareByteArrays#"
    [MVarArg baId, MVarArg baId, MVarArg bbId, MVarArg jId, MVarArg nId] ["int"] stdArgs)) "word argument is a reference"
  expectLeft "outside-family" (runMod (refMod "compareByteArraysX#" varCall ["int"] stdArgs)) ""
  putStrLn "JvmProductionSlotBytecmp42Check: ok"
