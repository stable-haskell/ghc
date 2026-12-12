-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the other-thread allocation-counter setter
-- (slot otherthread52, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'): @setOtherThreadAllocationCounter#@
-- against the real RTS entry
-- (@AllocationCounterOps.setOther(Fiber;JObject)I@, raw store; the
-- FAULT status of an unresolvable @ThreadId#@ carrier dispatches
-- immediately, success leaves the empty @[]@ stack).
--
-- * Regression: the pinned @GHC.Internal.PrimopWrappers@ shape
--   (@[int64, unlifted, void#] -> []@, final47 unsupported-primop
--   failure) was refused as an unsupported primop.
-- * Positive: the exact pinned shape emits the @setOther@ call.
-- * Negative: wrong reps\/arity, a non-token state, a literal
--   ThreadId carrier, a reference-lane value, and out-of-family
--   spellings refuse. The getter is a primcall in ghc-internal,
--   with its own result convention.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionOtherthread52Check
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
unitName = "main"; moduleName = "Otherthread52Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
iId, tidId, sId :: MstgIdent
iId = loc "i" 0; tidId = loc "tid" 1; sId = loc "s" 3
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
setOtherOp :: MstgOp
setOtherOp = MPrimOp "setOtherThreadAllocationCounter#"
iEntry, tidEntry :: [MstgBinder]
iEntry = [b "i" ["int64"] 0]; tidEntry = [b "tid" ["unlifted"] 1]
bothEntry :: [MstgBinder]
bothEntry = iEntry ++ tidEntry
goodArgs :: [MstgArg]
goodArgs = [MVarArg iId, MVarArg tidId, rwArg]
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
  -- (+) regression/positive: the exact pinned PrimopWrappers shape.
  expectCall "set-other" (mkMod setOtherOp goodArgs [] [] bothEntry)
    ["ghcjvm/rts/AllocationCounterOps", "setOther"]
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "reps" (mkMod setOtherOp goodArgs ["int64"] [] bothEntry)
    "result reps"
  expectLeft "arity2" (mkMod setOtherOp [MVarArg iId, MVarArg tidId] [] []
      bothEntry) "arity"
  expectLeft "arity4" (mkMod setOtherOp (goodArgs ++ [sArg]) [] [] bothEntry)
    "arity"
  expectLeft "state" (mkMod setOtherOp [MVarArg iId, MVarArg tidId, MVarArg iId]
      [] [] bothEntry) "state argument is not the erased"
  expectLeft "litcarrier" (mkMod setOtherOp
      [MVarArg iId, MLitArg NullAddrLit, rwArg] [] [] bothEntry)
    "must be a variable"
  expectLeft "refvalue" (mkMod setOtherOp goodArgs [] []
      [b "i" ["lifted"] 0, b "tid" ["unlifted"] 1]) ""
  expectLeft "wordvalue-ref" (mkMod setOtherOp
      [MVarArg tidId, MVarArg tidId, rwArg] [] [] tidEntry) ""
  -- (-) outside the family fails closed, no fallback emission.
  expectLeft "bogus" (mkMod (MPrimOp "setOtherThreadAllocationCounterBogus#")
      goodArgs [] [] bothEntry) ""
  expectLeft "getter-primop" (mkMod (MPrimOp "stg_getOtherThreadAllocationCounterzh")
      [MVarArg tidId, rwArg] ["int64"] ["int64"] tidEntry) ""
  expectCall "getter-primcall" (mkMod
      (MPrimCall "stg_getOtherThreadAllocationCounterzh" "ghc-internal")
      [MVarArg tidId, rwArg] ["int64"] ["int64"] tidEntry)
    ["ghcjvm/rts/AllocationCounterOps", "readOther",
     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)J"]
  expectLeft "getter-other-unit" (mkMod
      (MPrimCall "stg_getOtherThreadAllocationCounterzh" "main")
      [MVarArg tidId, rwArg] ["int64"] ["int64"] tidEntry) ""
  putStrLn "JvmProductionOtherthread52Check: ok"
