-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for thread allocation counters\/limits (slot
-- allocationctr, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'): @setThreadAllocationCounter#@,
-- @stg_getThreadAllocationCounterzh@, and the
-- @rts_enableThreadAllocationLimit@ \/
-- @rts_disableThreadAllocationLimit@ foreigns against the real RTS
-- (@AllocationCounterOps.setCurrent@\/@readCurrent@ on the running
-- fiber, signed Int64 bytes; the @MallocOps.invokeForeign@ intercept
-- for the limit toggles).
--
-- * Regression: the pinned @GHC.Internal.Conc.Sync@ centres
--   (@setAllocationCounter1@\/@getAllocationCounter1@\/
--   @disableAllocationLimit1@\/@enableAllocationLimit1@) were refused
--   as unsupported multi\/primcall\/foreign shapes.
-- * Positive: all four spellings emit their exact RTS calls.
-- * Negative: wrong reps\/arity\/unit\/conv, a non-token state, a
--   reference-lane setter value, a literal ThreadId carrier, and
--   out-of-family spellings refuse fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionAllocationctrCheck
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
unitName = "main"; moduleName = "AllocationctrCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
iId, tidId, sId :: MstgIdent
iId = loc "i" 0; tidId = loc "tid" 0; sId = loc "s" 3
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
rwArg :: MstgArg
rwArg = MVarArg rwId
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
setOp, getOp :: MstgOp
setOp = MPrimOp "setThreadAllocationCounter#"
getOp = MPrimCall "stg_getThreadAllocationCounterzh" "ghc-internal"
limOp :: String -> MstgOp
limOp label = MForeignStatic "ccall" "unsafe" label True
iEntry, tidEntry :: [MstgBinder]
iEntry = [b "i" ["int64"] 0]; tidEntry = [b "tid" ["unlifted"] 0]
stEntry :: [MstgBinder]
stEntry = [b "s" ["void"] 3]
sArg :: MstgArg
sArg = MVarArg sId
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
  -- (+) regression/positive: the four pinned shapes emit RTS calls.
  expectCall "set" (mkMod setOp [MVarArg iId, rwArg] [] [] iEntry)
    ["ghcjvm/rts/AllocationCounterOps", "setCurrent"]
  expectCall "get" (mkMod getOp [sArg] ["int64"] ["int64"] stEntry)
    ["ghcjvm/rts/AllocationCounterOps", "readCurrent"]
  expectCall "enable" (mkMod (limOp "rts_enableThreadAllocationLimit")
      [MVarArg tidId, rwArg] [] [] tidEntry)
    ["ghcjvm/rts/MallocOps", "invokeForeign", "rts_enableThreadAllocationLimit"]
  expectCall "disable" (mkMod (limOp "rts_disableThreadAllocationLimit")
      [MVarArg tidId, rwArg] [] [] tidEntry)
    ["ghcjvm/rts/MallocOps", "invokeForeign", "rts_disableThreadAllocationLimit"]
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "set-reps" (mkMod setOp [MVarArg iId, rwArg] ["int"] [] iEntry)
    "result reps"
  expectLeft "set-arity" (mkMod setOp [MVarArg iId] [] [] iEntry) "arity"
  expectLeft "set-state" (mkMod setOp [MVarArg iId, MVarArg iId] [] [] iEntry)
    "state argument is not the erased"
  expectLeft "set-refvalue" (mkMod setOp [MVarArg iId, rwArg] [] []
      [b "i" ["lifted"] 0]) ""
  expectLeft "get-unit" (mkMod (MPrimCall "stg_getThreadAllocationCounterzh" "other")
      [sArg] ["int64"] ["int64"] stEntry) "unit"
  expectLeft "get-reps" (mkMod getOp [sArg] [] ["int64"] stEntry) "result reps"
  expectLeft "get-arity" (mkMod getOp [sArg, sArg] ["int64"] ["int64"] stEntry)
    "arity"
  expectLeft "lim-conv" (mkMod (MForeignStatic "ccall" "safe"
      "rts_enableThreadAllocationLimit" True) [MVarArg tidId, rwArg] [] []
      tidEntry) "ccall unsafe static"
  expectLeft "lim-notfn" (mkMod (MForeignStatic "ccall" "unsafe"
      "rts_disableThreadAllocationLimit" False) [MVarArg tidId, rwArg] [] []
      tidEntry) "ccall unsafe static"
  expectLeft "lim-reps" (mkMod (limOp "rts_enableThreadAllocationLimit")
      [MVarArg tidId, rwArg] ["int"] [] tidEntry) "result reps"
  expectLeft "lim-litcarrier" (mkMod (limOp "rts_enableThreadAllocationLimit")
      [MLitArg NullAddrLit, rwArg] [] [] tidEntry) "must be a variable"
  -- (-) outside the family fails closed, no fallback.
  expectLeft "primop-getter" (mkMod (MPrimOp "stg_getThreadAllocationCounterzh")
      [sArg] ["int64"] ["int64"] stEntry) ""
  expectLeft "set-other" (mkMod (MPrimOp "setOtherThreadAllocationCounter#")
      [MVarArg iId, MVarArg tidId, rwArg] [] []
      [b "i" ["int64"] 0, b "tid" ["unlifted"] 1]) ""
  putStrLn "JvmProductionAllocationctrCheck: ok"
