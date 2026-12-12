-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the other-thread allocation-counter getter
-- primcall (slot primbind53, Goal 0037), through the public emitter
-- only ('lowerProductionArchive'):
-- @stg_getOtherThreadAllocationCounterzh@ (@MPrimCall@, pinned
-- @GHC.Internal.AllocationLimitHandler@ shape
-- @[unlifted, void#] -> [int64]@) against the real RTS entry
-- (@AllocationCounterOps.readOther(Fiber;Object)J@, raw read; the
-- single long is left for the @MOp@ wiring).
--
-- * Regression: the primcall shape was refused as an unsupported
--   primcall shape (the setter family deliberately excluded it).
-- * Positive: the exact pinned shape emits the @readOther@ call.
-- * Negative: wrong unit\\/reps\\/arity, a non-token state, a literal
--   ThreadId carrier, a word-lane carrier, and out-of-family
--   spellings (including the @MPrimOp@ spelling) refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionCounterprim53Check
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
unitName = "main"; moduleName = "Counterprim53Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
tidId, sId, iId :: MstgIdent
tidId = loc "tid" 0; sId = loc "s" 3; iId = loc "i" 1
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
rwArg, sArg :: MstgArg
rwArg = MVarArg rwId; sArg = MVarArg sId
mkMod :: MstgOp -> [MstgArg] -> [String] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps binderReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    altBs = [b "value" [rep] ix | (ix, rep) <- zip [10..] binderReps]
    body = MCase scrut (b "ds" binderReps 9)
      (MMultiAlt (fromIntegral (length binderReps)))
      [MstgAlt (MDataAlt voidCon) altBs (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just [MstgRep "int"]) Nothing)
getOp :: MstgOp
getOp = MPrimCall "stg_getOtherThreadAllocationCounterzh" "ghc-internal"
tidEntry, iEntry :: [MstgBinder]
tidEntry = [b "tid" ["unlifted"] 0]; iEntry = [b "i" ["int64"] 1]
goodArgs :: [MstgArg]
goodArgs = [MVarArg tidId, rwArg]
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label moduled needles = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no expected RTS call"))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label moduled needle = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: the exact pinned primcall shape.
  expectCall "get-other" (mkMod getOp goodArgs ["int64"] ["int64"] tidEntry)
    ["ghcjvm/rts/AllocationCounterOps", "readOther"]
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "unit" (mkMod
      (MPrimCall "stg_getOtherThreadAllocationCounterzh" "other")
      goodArgs ["int64"] ["int64"] tidEntry) "unit"
  expectLeft "reps-empty" (mkMod getOp goodArgs [] ["int64"] tidEntry)
    "result reps"
  expectLeft "reps-int" (mkMod getOp goodArgs ["int"] ["int"] tidEntry)
    "result reps"
  expectLeft "arity1" (mkMod getOp [MVarArg tidId] ["int64"] ["int64"]
      tidEntry) "arity"
  expectLeft "arity3" (mkMod getOp (goodArgs ++ [sArg]) ["int64"] ["int64"]
      tidEntry) "arity"
  expectLeft "state" (mkMod getOp [MVarArg tidId, MVarArg tidId] ["int64"]
      ["int64"] tidEntry) "state argument is not the erased"
  expectLeft "litcarrier" (mkMod getOp [MLitArg NullAddrLit, rwArg]
      ["int64"] ["int64"] tidEntry) "must be a variable"
  expectLeft "wordcarrier" (mkMod getOp [MVarArg iId, rwArg] ["int64"]
      ["int64"] iEntry) ""
  -- (-) outside the family fails closed, no fallback emission.
  expectLeft "primop-spelling" (mkMod
      (MPrimOp "stg_getOtherThreadAllocationCounterzh")
      goodArgs ["int64"] ["int64"] tidEntry) ""
  expectLeft "bogus" (mkMod
      (MPrimCall "stg_getOtherThreadAllocationCounterBogus" "ghc-internal")
      goodArgs ["int64"] ["int64"] tidEntry) ""
  putStrLn "JvmProductionCounterprim53Check: ok"
