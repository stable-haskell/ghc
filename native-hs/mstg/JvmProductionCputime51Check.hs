-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the CPU-time \/ static-pointer platform calls
--   (@foreignPlatformCalls@: @clk_tck@, capi @getrusage@ wrapper,
--   @hs_spt_key_count@\/@keys@\/@lookup@) and bytestring dec\/hex
--   helpers (@foreignMemory@) through 'lowerProductionArchive' only
--   (slot cputimedoc51, Goal 0037). Regression: these exact pinned
--   shapes were refused as unsupported foreign statics in final47
--   (@RUsage.getCpuTimePrecision2@\/@getCPUTime1@, @StaticPtr@,
--   bytestring dec\/hex binds). Positive: exact owner\/method\/
--   descriptor in class bytes. Negative: wrong convention, safety,
--   arity, reps or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionCputime51Check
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
unitName = "main"; moduleName = "Cputime51Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, nId :: MstgIdent
pId = loc "p" 0; nId = loc "n" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, nArg, rwArg :: MstgArg
pArg = MVarArg pId; nArg = MVarArg nId; rwArg = MVarArg rwId
pBind :: MstgBinder
pBind = b "p" ["addr"] 0
rusageLabel :: String
rusageLabel = "ghczuwrapperZC0ZCbasezm4zi22zi0zi0ZCSystemziCPUTimeziPosixziRUsageZCgetrusage"
-- Registered-unit forms (9.14.1 exact source IDs carry a 4-lowercase-hex
-- suffix, e.g. base-4.22.0.0-1a0f -> basezm4zi22zi0zi0zm1a0f in the
-- wrapper label). Synthetic suffixes below prove no hash is hardcoded.
regBaseUnit :: String
regBaseUnit = "base-4.22.0.0-1a0f"
rusageRegLabel :: String
rusageRegLabel = "ghczuwrapperZC0ZCbasezm4zi22zi0zi0zm1a0fZCSystemziCPUTimeziPosixziRUsageZCgetrusage"
rusageSuffixLabel :: String -> String
rusageSuffixLabel sfx = "ghczuwrapperZC0ZCbasezm4zi22zi0zi0zm" ++ sfx
  ++ "ZCSystemziCPUTimeziPosixziRUsageZCgetrusage"
gtodRegLabel :: String
gtodRegLabel = "ghczuwrapperZC0ZCtimezm1zi15zmcd34ZCDataziTimeziClockziInternalziCTimevalZCgettimeofday"
nanoRegLabel :: String
nanoRegLabel = "ghczuwrapperZC1ZCunixzm2zi8zi8zi0zmef56ZCSystemziPosixziUnistdZCnanosleep"
rusageArgs :: [MstgArg]
rusageArgs = [nArg, pArg, rwArg]
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod = baseModU unitName
baseModU :: String -> MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseModU moduledUnit body resReps entryArgs = MstgModule
  { mstgUnit = moduledUnit, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind
      (MstgBinder (MstgIdent (Just moduledUnit) (Just moduleName) "v" "entry" Nothing Nothing) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs) body (Just resReps) Nothing)
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail = mkTailU unitName
mkTailU :: String -> MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTailU moduledUnit op args resReps entry =
  baseModU moduledUnit (MOp op args (map MstgRep resReps) Nothing) (map MstgRep resReps) entry
mkRusageU :: String -> String -> String -> String -> Bool -> [MstgArg] -> [String] -> MstgModule
mkRusageU moduledUnit conv safety lab isFn args res =
  mkTailU moduledUnit (fs conv safety lab isFn) args res [pBind, b "n" ["int32"] 2]
mkVoid :: MstgOp -> [MstgArg] -> [MstgBinder] -> MstgModule
mkVoid op args entry = baseMod body [MstgRep "int"] entry
  where
    body = MCase (MOp op args [] Nothing) (b "ds" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt voidCon) [] (MLit (NumberLit "int" "41"))]
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFun = MForeignStatic conv safety label isFun
unsafe :: String -> MstgOp
unsafe label = fs "ccall" "unsafe" label True
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> String -> IO ()
expectCall label moduled owner meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 ("ghcjvm/rts/" ++ owner) prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no " ++ owner ++ "." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: platform calls (foreignPlatformCalls).
  expectCall "clk_tck" (mkTail (unsafe "clk_tck") [rwArg] ["int64"] [])
    "CpuTimeOps" "clockTicks" "()J"
  expectCall "getrusage" (mkTail (fs "capi" "unsafe" rusageLabel True)
      [nArg, pArg, rwArg] ["int32"] [pBind, b "n" ["int32"] 2])
    "CpuTimeOps" "getRUsage" "(ILghcjvm/rts/Addr;)I"
  -- Regression/positive: registered-unit capi wrappers (real 9.14.1
  -- getrusage shape from the closure docs) canonicalize via mcUnit in
  -- both statePrimop (getrusage/gettimeofday rows) and primTransfer
  -- (nanosleep wait family) paths; bare labels keep working.
  expectCall "getrusage-registered" (mkRusageU regBaseUnit "capi" "unsafe"
      rusageRegLabel True rusageArgs ["int32"])
    "CpuTimeOps" "getRUsage" "(ILghcjvm/rts/Addr;)I"
  expectCall "getrusage-registered-other-suffix" (mkRusageU "base-4.22.0.0-ab12"
      "capi" "unsafe" (rusageSuffixLabel "ab12") True rusageArgs ["int32"])
    "CpuTimeOps" "getRUsage" "(ILghcjvm/rts/Addr;)I"
  expectCall "getrusage-bare-registered-unit" (mkRusageU regBaseUnit "capi" "unsafe"
      rusageLabel True rusageArgs ["int32"])
    "CpuTimeOps" "getRUsage" "(ILghcjvm/rts/Addr;)I"
  expectCall "gettimeofday-registered" (mkTailU "time-1.15-cd34"
      (fs "capi" "unsafe" gtodRegLabel True) [pArg, pArg, rwArg] ["int32"] [pBind])
    "TimeClockOps" "gettimeofday" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  expectCall "nanosleep-registered" (mkTailU "unix-2.8.8.0-ef56"
      (fs "capi" "safe" nanoRegLabel True) [pArg, pArg, rwArg] ["int32"] [pBind])
    "PosixDelayOps" "nanosleepSafe" "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  expectCall "hs_spt_key_count" (mkTail (unsafe "hs_spt_key_count") [rwArg] ["int32"] [])
    "StaticPtrOps" "hsSptKeyCount" "()I"
  expectCall "hs_spt_keys" (mkTail (unsafe "hs_spt_keys")
      [pArg, nArg, rwArg] ["int32"] [pBind, b "n" ["int32"] 2])
    "StaticPtrOps" "hsSptKeys" "(Lghcjvm/rts/Addr;I)I"
  expectCall "hs_spt_lookup" (mkTail (unsafe "hs_spt_lookup") [pArg, rwArg] ["addr"] [pBind])
    "StaticPtrOps" "hsSptLookup" "(Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;"
  -- (+) positive: bytestring helpers (foreignMemory), addr result.
  mapM_ (\(lab, rep, meth) -> expectCall lab
    (mkTail (unsafe lab) [nArg, pArg, rwArg] ["addr"] [pBind, b "n" [rep] 2])
    "Addr" meth "(JLghcjvm/rts/Addr;)Lghcjvm/rts/Addr;")
    [ ("_hs_bytestring_int_dec", "int32", "intDec")
    , ("_hs_bytestring_long_long_int_dec", "int64", "longLongIntDec")
    , ("_hs_bytestring_uint_dec", "word32", "uintDec")
    , ("_hs_bytestring_uint_hex", "word32", "uintHex")
    , ("_hs_bytestring_long_long_uint_dec", "word64", "longLongUintDec")
    , ("_hs_bytestring_long_long_uint_hex", "word64", "longLongUintHex") ]
  -- (+) positive: padded helpers are void-result (pinned [] reps).
  expectCall "int_dec_padded9" (mkVoid (unsafe "_hs_bytestring_int_dec_padded9")
      [nArg, pArg, rwArg] [pBind, b "n" ["int32"] 2])
    "Addr" "intDecPadded9" "(JLghcjvm/rts/Addr;)V"
  expectCall "long_long_int_dec_padded18"
    (mkVoid (unsafe "_hs_bytestring_long_long_int_dec_padded18")
      [nArg, pArg, rwArg] [pBind, b "n" ["int64"] 2])
    "Addr" "longLongIntDecPadded18" "(JLghcjvm/rts/Addr;)V"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "getrusage-ccall" (mkTail (unsafe rusageLabel)
    [nArg, pArg, rwArg] ["int32"] [pBind, b "n" ["int32"] 2])
  expectLeft "clk_tck-safe" (mkTail (fs "ccall" "safe" "clk_tck" True)
    [rwArg] ["int64"] [])
  expectLeft "uint_hex-safe" (mkTail (fs "ccall" "safe" "_hs_bytestring_uint_hex" True)
    [nArg, pArg, rwArg] ["addr"] [pBind, b "n" ["word32"] 2])
  expectLeft "spt_lookup-nonfunction" (mkTail (fs "ccall" "unsafe" "hs_spt_lookup" False)
    [pArg, rwArg] ["addr"] [pBind])
  -- (-) malformed result reps refuse.
  expectLeft "clk_tck-word64-result" (mkTail (unsafe "clk_tck") [rwArg] ["word64"] [])
  expectLeft "key_count-word64-result" (mkTail (unsafe "hs_spt_key_count")
    [rwArg] ["word64"] [])
  expectLeft "getrusage-int64-result" (mkTail (fs "capi" "unsafe" rusageLabel True)
    [nArg, pArg, rwArg] ["int64"] [pBind, b "n" ["int32"] 2])
  expectLeft "spt_lookup-int32-result" (mkTail (unsafe "hs_spt_lookup")
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "padded9-addr-result" (mkTail (unsafe "_hs_bytestring_int_dec_padded9")
    [nArg, pArg, rwArg] ["addr"] [pBind, b "n" ["int32"] 2])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "uint_hex-int32-arg" (mkTail (unsafe "_hs_bytestring_uint_hex")
    [nArg, pArg, rwArg] ["addr"] [pBind, b "n" ["int32"] 2])
  expectLeft "long_long_int_dec-int32-arg"
    (mkTail (unsafe "_hs_bytestring_long_long_int_dec")
      [nArg, pArg, rwArg] ["addr"] [pBind, b "n" ["int32"] 2])
  expectLeft "spt_keys-swapped" (mkTail (unsafe "hs_spt_keys")
    [nArg, pArg, rwArg] ["int32"] [pBind, b "n" ["int32"] 2])
  expectLeft "clk_tck-missing-token" (mkTail (unsafe "clk_tck") [] ["int64"] [])
  expectLeft "spt_lookup-state-addr" (mkTail (unsafe "hs_spt_lookup") [pArg, pArg] ["addr"] [pBind])
  expectLeft "int_dec-missing-addr" (mkTail (unsafe "_hs_bytestring_int_dec")
    [nArg, rwArg] ["addr"] [b "n" ["int32"] 2])
  -- (-) registered-unit mismatches refuse fail-closed: wrong owner
  -- unit, wrong/uppercase/short/long hash, wrong index or module,
  -- wrong convention/safety/function flag, result reps, state token.
  expectLeft "getrusage-reg-wrong-owner" (mkRusageU "unix-2.8.8.0-f80f"
    "capi" "unsafe" rusageRegLabel True rusageArgs ["int32"])
  -- (-) ambiguous literal units whose permissive Z-encoding collides
  -- with base-4.22.0.0 must not canonicalize: only the four exact
  -- supported bare packages (base/unix/time/directory pinned versions)
  -- rewrite, so z/Z/zi/zm literals in mcUnit fail closed.
  expectLeft "getrusage-reg-ambiguous-zm-unit" (mkRusageU "basezm4zi22zi0zi0-1a0f"
    "capi" "unsafe" rusageRegLabel True rusageArgs ["int32"])
  expectLeft "getrusage-reg-ambiguous-zi-unit" (mkRusageU "base-4zi22zi0zi0-1a0f"
    "capi" "unsafe" rusageRegLabel True rusageArgs ["int32"])
  expectLeft "getrusage-reg-wrong-hash" (mkRusageU regBaseUnit
    "capi" "unsafe" (rusageSuffixLabel "9999") True rusageArgs ["int32"])
  expectLeft "getrusage-reg-uppercase-hash" (mkRusageU regBaseUnit
    "capi" "unsafe" (rusageSuffixLabel "1A0F") True rusageArgs ["int32"])
  expectLeft "getrusage-reg-short-hash" (mkRusageU regBaseUnit
    "capi" "unsafe" (rusageSuffixLabel "1a0") True rusageArgs ["int32"])
  expectLeft "getrusage-reg-long-hash" (mkRusageU regBaseUnit
    "capi" "unsafe" (rusageSuffixLabel "1a0ff") True rusageArgs ["int32"])
  expectLeft "getrusage-reg-wrong-index" (mkRusageU regBaseUnit
    "capi" "unsafe"
    "ghczuwrapperZC9ZCbasezm4zi22zi0zi0zm1a0fZCSystemziCPUTimeziPosixziRUsageZCgetrusage"
    True rusageArgs ["int32"])
  expectLeft "getrusage-reg-wrong-module" (mkRusageU regBaseUnit
    "capi" "unsafe"
    "ghczuwrapperZC0ZCbasezm4zi22zi0zi0zm1a0fZCSystemziCPUTimeziPosixziRUsagXZCgetrusage"
    True rusageArgs ["int32"])
  expectLeft "getrusage-reg-malformed-index" (mkRusageU regBaseUnit
    "capi" "unsafe"
    "ghczuwrapperZCZCbasezm4zi22zi0zi0zm1a0fZCSystemziCPUTimeziPosixziRUsageZCgetrusage"
    True rusageArgs ["int32"])
  expectLeft "getrusage-reg-ccall" (mkRusageU regBaseUnit
    "ccall" "unsafe" rusageRegLabel True rusageArgs ["int32"])
  expectLeft "getrusage-reg-safe" (mkRusageU regBaseUnit
    "capi" "safe" rusageRegLabel True rusageArgs ["int32"])
  expectLeft "getrusage-reg-nonfunction" (mkRusageU regBaseUnit
    "capi" "unsafe" rusageRegLabel False rusageArgs ["int32"])
  expectLeft "getrusage-reg-int64-result" (mkRusageU regBaseUnit
    "capi" "unsafe" rusageRegLabel True rusageArgs ["int64"])
  expectLeft "getrusage-reg-missing-token" (mkRusageU regBaseUnit
    "capi" "unsafe" rusageRegLabel True [nArg, pArg] ["int32"])
  expectLeft "nanosleep-reg-unsafe" (mkTailU "unix-2.8.8.0-ef56"
    (fs "capi" "unsafe" nanoRegLabel True) [pArg, pArg, rwArg] ["int32"] [pBind])
  expectLeft "nanosleep-reg-missing-token" (mkTailU "unix-2.8.8.0-ef56"
    (fs "capi" "safe" nanoRegLabel True) [pArg, pArg] ["int32"] [pBind])
  putStrLn "JvmProductionCputime51Check: ok"
