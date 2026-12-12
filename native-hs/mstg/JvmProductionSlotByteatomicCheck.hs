-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for byte-array atomic primops as @MOp@ nodes
-- (slot byteatomic, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @fetchAddIntArray#@ (the pinned-corpus form in
--   @Event.Manager@ \/ @Event.Thread@ \/ @Event.TimerManager@ \/
--   @Event.Unique@) refused as an unsupported primop.
-- * Positive: @atomicReadIntArray#@, @atomicWriteIntArray#@, the
--   @casInt*Array#@ rows and every @fetch*IntArray#@ row emit the
--   exact typed @ByteArrayOps@ call (multi scrutinee, state-only
--   sequencing, and one tail fetchAdd).
-- * Negative: arity, reps, carrier, state-token, and out-of-family
--   names (@casInt8Array#@, @fetchNandIntArray#@) refuse
--   fail-closed.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSlotByteatomicCheck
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
unitName = "main"; moduleName = "ByteatomicCheck"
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
st :: MstgArg
st = MVarArg voidGlobal
readArgs, fetchArgs, writeArgs, casArgs :: [MstgArg]
readArgs = [MVarArg baId, MVarArg iId, st]
fetchArgs = [MVarArg baId, intL "0", intL "1", st]
writeArgs = [MVarArg baId, intL "0", intL "7", st]
casArgs = [MVarArg baId, intL "0", intL "0", intL "1", st]
main :: IO ()
main = do
  -- (+) atomic read, every fetch row, and every cas row (multi).
  expectCall "atomicReadIntArray#"
    (runMod (scrutMod "atomicReadIntArray#" "int" readArgs)) "atomicReadWord"
  mapM_ (\(p, m) -> expectCall p (runMod (scrutMod p "int" fetchArgs)) m)
    [ ("fetchAddIntArray#", "fetchAddWord")
    , ("fetchSubIntArray#", "fetchSubWord")
    , ("fetchAndIntArray#", "fetchAndWord")
    , ("fetchOrIntArray#", "fetchOrWord")
    , ("fetchXorIntArray#", "fetchXorWord") ]
  mapM_ (\(p, r, m) -> expectCall p (runMod (scrutMod p r casArgs)) m)
    [ ("casIntArray#", "int", "casWord")
    , ("casInt32Array#", "int32", "casInt32")
    , ("casInt64Array#", "int64", "casInt64") ]
  -- (+) tail fetchAdd (exact pinned-corpus shape) and state-only write.
  expectCall "fetchAddIntArray#-tail"
    (runMod (mkMod (MOp (MPrimOp "fetchAddIntArray#") fetchArgs
      [MstgRep "int"] Nothing) ["int"] stdBaArgs)) "fetchAddWord"
  expectCall "atomicWriteIntArray#"
    (runMod (seqMod "atomicWriteIntArray#" writeArgs)) "atomicWriteWord"
  -- (-) malformed in-family calls refuse fail-closed.
  expectLeft "fetchAdd-as-word32" (runMod (scrutMod "fetchAddIntArray#" "word32" fetchArgs)) "result reps"
  expectLeft "cas32-as-int" (runMod (scrutMod "casInt32Array#" "int" casArgs)) "result reps"
  expectLeft "cas-arity-4" (runMod (scrutMod "casIntArray#" "int" (take 4 casArgs))) "byte-atomic primop arity"
  expectLeft "fetch-arity-3" (runMod (scrutMod "fetchAddIntArray#" "int" (take 3 fetchArgs))) "byte-atomic primop arity"
  expectLeft "read-arity-4" (runMod (scrutMod "atomicReadIntArray#" "int" (readArgs ++ [st]))) "byte-atomic primop arity"
  expectLeft "literal-carrier" (runMod (scrutMod "casInt64Array#" "int64"
    [intL "1", intL "0", intL "0", intL "1", st])) "carrier"
  expectLeft "bad-state-token" (runMod (scrutMod "atomicReadIntArray#" "int"
    [MVarArg baId, MVarArg iId, MVarArg iId])) "byte-atomic primop"
  -- (-) names outside the assigned family refuse fail-closed.
  expectLeft "casInt8-outside" (runMod (scrutMod "casInt8Array#" "int8" casArgs)) ""
  expectLeft "fetchNand-outside" (runMod (scrutMod "fetchNandIntArray#" "int" fetchArgs)) ""
  putStrLn "JvmProductionSlotByteatomicCheck: ok"
