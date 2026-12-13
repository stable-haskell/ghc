-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the pinned unix-2.8.8.0 delay calls (slot delayhs61):
-- @ccall safe sleep(word32, void#) -> word32@ lowered to
-- @PosixDelayOps.sleepSafe(Fiber,J)I@ and @capi safe@ nanosleep
-- wrapper @ghczuwrapperZC1ZC...ZCnanosleep(addr, addr, void#) ->
-- int32@ lowered to @PosixDelayOps.nanosleepSafe(Fiber,Addr,Addr)I@,
-- through 'lowerProductionArchive' only.
--
-- Regression: both exact shapes were refused as unsupported foreign
-- calls (final54 sleep1 / $llLift rows). Positive: variable and
-- literal word32 seconds, variable req/rem, and a nullAddr#
-- remainder emit their exact RTS legs. Negative: unsafe/ccall/
-- non-function twins, wrong result reps, short arity, non-token
-- state, wrong lanes, and a nullAddr# req all refuse.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionDelayhs61Check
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
unitName = "main"; moduleName = "Delayhs61Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
reqId, secsId, remId :: MstgIdent
reqId = loc "req" 0; secsId = loc "secs" 2; remId = loc "rem" 4
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
reqArg, secsArg, remArg, rwArg :: MstgArg
reqArg = MVarArg reqId; secsArg = MVarArg secsId
remArg = MVarArg remId; rwArg = MVarArg rwId
reqBind, secsBind, remBind :: MstgBinder
reqBind = b "req" ["addr"] 0
secsBind = b "secs" ["word32"] 2
remBind = b "rem" ["addr"] 4
nanoLabel :: String
nanoLabel = "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziUnistdZCnanosleep"
baseMod :: MstgExpr -> [MstgRep] -> [MstgBinder] -> MstgModule
baseMod body resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon (MstgIdent (Just "ghc-internal")
      (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing) 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = [], mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind
      (MstgBinder (MstgIdent (Just unitName) (Just moduleName) "v" "entry" Nothing Nothing) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (b "input" ["int"] 101 : entryArgs) body (Just resReps) Nothing)
mkTail :: String -> String -> String -> Bool -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail conv safety label isFun args resReps entry =
  baseMod (MOp (MForeignStatic conv safety label isFun) args (map MstgRep resReps) Nothing)
    (map MstgRep resReps) entry
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> String -> String -> IO ()
expectCall label moduled meth desc = case run moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasUtf8 "ghcjvm/rts/PosixDelayOps" prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no PosixDelayOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
sleepDesc, nanoDesc :: String
sleepDesc = "(Lghcjvm/rts/Fiber;J)I"
nanoDesc = "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
main :: IO ()
main = do
  -- (+) regression/positive: pinned sleep and nanosleep shapes.
  expectCall "sleep-var" (mkTail "ccall" "safe" "sleep" True
      [secsArg, rwArg] ["word32"] [secsBind]) "sleepSafe" sleepDesc
  expectCall "sleep-literal" (mkTail "ccall" "safe" "sleep" True
      [lit "word32" "5", rwArg] ["word32"] []) "sleepSafe" sleepDesc
  expectCall "nanosleep-var" (mkTail "capi" "safe" nanoLabel True
      [reqArg, remArg, rwArg] ["int32"] [reqBind, remBind])
    "nanosleepSafe" nanoDesc
  expectCall "nanosleep-null-rem" (mkTail "capi" "safe" nanoLabel True
      [reqArg, MLitArg NullAddrLit, rwArg] ["int32"] [reqBind])
    "nanosleepSafe" nanoDesc
  -- (-) wrong conv/safety/function twins refuse for both labels.
  expectLeft "sleep-unsafe" (mkTail "ccall" "unsafe" "sleep" True
    [secsArg, rwArg] ["word32"] [secsBind])
  expectLeft "sleep-capi" (mkTail "capi" "safe" "sleep" True
    [secsArg, rwArg] ["word32"] [secsBind])
  expectLeft "sleep-nonfunction" (mkTail "ccall" "safe" "sleep" False
    [secsArg, rwArg] ["word32"] [secsBind])
  expectLeft "nano-ccall" (mkTail "ccall" "safe" nanoLabel True
    [reqArg, remArg, rwArg] ["int32"] [reqBind, remBind])
  expectLeft "nano-unsafe" (mkTail "capi" "unsafe" nanoLabel True
    [reqArg, remArg, rwArg] ["int32"] [reqBind, remBind])
  expectLeft "nano-nonfunction" (mkTail "capi" "safe" nanoLabel False
    [reqArg, remArg, rwArg] ["int32"] [reqBind, remBind])
  -- (-) wrong result reps refuse.
  expectLeft "sleep-int32-result" (mkTail "ccall" "safe" "sleep" True
    [secsArg, rwArg] ["int32"] [secsBind])
  expectLeft "nano-word32-result" (mkTail "capi" "safe" nanoLabel True
    [reqArg, remArg, rwArg] ["word32"] [reqBind, remBind])
  -- (-) arity and state token refuse.
  expectLeft "sleep-missing-token" (mkTail "ccall" "safe" "sleep" True
    [secsArg] ["word32"] [secsBind])
  expectLeft "sleep-nontoken-state" (mkTail "ccall" "safe" "sleep" True
    [secsArg, secsArg] ["word32"] [secsBind])
  expectLeft "nano-missing-rem" (mkTail "capi" "safe" nanoLabel True
    [reqArg, rwArg] ["int32"] [reqBind, remBind])
  expectLeft "nano-nontoken-state" (mkTail "capi" "safe" nanoLabel True
    [reqArg, remArg, reqArg] ["int32"] [reqBind, remBind])
  -- (-) wrong lanes and a nullAddr# req refuse.
  expectLeft "sleep-word64-seconds" (mkTail "ccall" "safe" "sleep" True
    [secsArg, rwArg] ["word32"] [b "secs" ["word64"] 2])
  expectLeft "sleep-int32-literal" (mkTail "ccall" "safe" "sleep" True
    [lit "int32" "5", rwArg] ["word32"] [])
  expectLeft "nano-null-req" (mkTail "capi" "safe" nanoLabel True
    [MLitArg NullAddrLit, remArg, rwArg] ["int32"] [remBind])
  expectLeft "nano-word-rem" (mkTail "capi" "safe" nanoLabel True
    [reqArg, remArg, rwArg] ["int32"] [reqBind, b "rem" ["word32"] 4])
  putStrLn "JvmProductionDelayhs61Check: ok"
