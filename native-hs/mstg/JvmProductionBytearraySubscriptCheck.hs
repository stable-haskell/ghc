-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for pure byte-array word loads as @MMultiAlt@
-- scrutinees (slot subscript, Goal 0037), through the public emitter
-- only ('lowerProductionProgram'):
--
-- * Regression: an @MOp@ scrutinee @indexWord8Array# ba i@ under a
--   single-physical @MkSolo#@ multi case was refused as an
--   unsupported primop (the closure primop path lowers every
--   argument on the word lane, misreading the @ByteArray@ carrier).
-- * Positive: @indexWord8Array#@, @indexWordArray#@ and
--   @indexWord8ArrayAsWord#@ (the word-lane loads encountered in
--   pinned @GHC.Internal.*@) emit a typed
--   @ghcjvm.rts.ByteArrayOps@ call in the produced class bytes.
-- * Positive (now supported): @indexWord16Array#@ via
--   @lowerByteExtra@ (@indexWord16@, @[word16]@).
-- * Negative: wrong arity, a non-variable carrier, a word-lane
--   carrier and malformed state tokens refuse
--   fail-closed; no fallback emits a word-lane misread.
--
-- Integration note: positives require the one-line hookup in
-- 'lowerMultiSingleTail' documented at @lowerMultiScrutineePrimop@
-- in JvmProductionLower (integrator-owned). Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionBytearraySubscriptCheck.hs (not run this wave).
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
unitName = "main"; moduleName = "BytearraySubscriptCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
baId, iId, fId, sId :: MstgIdent
baId = loc "ba" 1; iId = loc "i" 2; fId = loc "f" 3; sId = loc "s" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
-- | @entry ba i -> case prim ba i of MkSolo# f -> f@, at result rep @rep@.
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
stdArgs :: [MstgBinder]
stdArgs = [b "ba" ["unlifted"] 1, b "i" ["int"] 2]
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
expectCall :: String -> String -> String -> IO ()
expectCall prim rep meth =
  case run prim rep [MVarArg baId, MVarArg iId] stdArgs of
    Left why -> failCheck (prim ++ " refused: " ++ why)
    Right prog -> unless (hasUtf8 "ghcjvm/rts/ByteArrayOps" prog
                        && hasUtf8 meth prog)
      (failCheck (prim ++ " emitted no ByteArrayOps." ++ meth ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: the three pinned word-lane loads.
  expectCall "indexWord8Array#" "word8" "indexWord8"
  expectCall "indexWordArray#" "word" "indexWord"
  expectCall "indexWord8ArrayAsWord#" "word" "asWord"
  -- (+) literal index takes the same RTS call.
  case run "indexWord8Array#" "word8" [MVarArg baId, intL "3"] stdArgs of
    Right _ -> pure ()
    Left why -> failCheck ("literal index refused: " ++ why)
  -- (-) malformed loads inside the family refuse before any call.
  expectLeft "arity-1" (run "indexWord8Array#" "word8"
    [MVarArg baId] stdArgs) "byte-array load arity"
  expectLeft "arity-3" (run "indexWord8Array#" "word8"
    [MVarArg baId, MVarArg iId, MVarArg iId] stdArgs) "byte-array load arity"
  expectLeft "literal-carrier" (run "indexWord8Array#" "word8"
    [intL "1", MVarArg iId] stdArgs) "carrier"
  expectLeft "word-carrier" (run "indexWord8Array#" "word8"
    [MVarArg baId, MVarArg iId] [b "ba" ["word"] 1, b "i" ["int"] 2])
    "reference argument is a word"
  -- (+) Word16 load now supported via lowerByteExtra (indexWord16).
  expectCall "indexWord16Array#" "word16" "indexWord16"
  -- (-) malformed twin: same load, wrong physical result rep.
  expectLeft "word16-wrong-reps" (run "indexWord16Array#" "word"
    [MVarArg baId, MVarArg iId] stdArgs) "result reps"
  -- Stateful reads are now supported, only with a genuine erased token.
  case run "readWord8Array#" "word8" [MVarArg baId, MVarArg iId, MVarArg sId]
      [b "ba" ["unlifted"] 1, b "i" ["int"] 2, b "s" ["void"] 4] of
    Right prog | hasUtf8 "ghcjvm/rts/ByteArrayOps" prog && hasUtf8 "indexWord8" prog -> pure ()
    Right _ -> failCheck "stateful read missing typed ByteArrayOps.indexWord8"
    Left why -> failCheck ("stateful read refused: " ++ why)
  expectLeft "stateful-read-value-token" (run "readWord8Array#" "word8"
    [MVarArg baId, MVarArg iId, MVarArg iId] stdArgs) "state token"
  putStrLn "JvmProductionBytearraySubscriptCheck: ok"
