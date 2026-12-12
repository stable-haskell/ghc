-- SPDX-License-Identifier: Apache-2.0
-- | Check the emitted production descriptors for admitted foreign calls,
-- and reject wrong conventions, state tokens, arities and carrier types.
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
unitName = "main"; moduleName = "FfiMiscCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, aId, uId, wId :: MstgIdent
sId = loc "s" 3; aId = loc "a" 1; uId = loc "u" 2; wId = loc "w" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> String
      -> String -> MstgModule
mkMod op args resReps entryArgs entryRes altRet = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    altBody = if altRet == "x" then MVar (loc "x" 4) else MLit (NumberLit "int" "17")
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt soloCon) (map (\r -> b "x" [r] 4) resReps) altBody]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case runMod m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
stBind, aBind, uBind, wBind :: MstgBinder
stBind = b "s" ["void"] 3
aBind = b "a" ["addr"] 1
uBind = b "u" ["unlifted"] 2
wBind = b "w" ["word32"] 5
mod1 :: String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mod1 safety label args resReps binds =
  mkMod (fs "ccall" safety label) args resReps binds "int" "a"
main :: IO ()
main = do
  -- (+) regression/positive: owner, method and descriptor of each leg.
  expectCall "hs_free_stable_ptr"
    (mod1 "unsafe" "hs_free_stable_ptr" [MVarArg aId, MVarArg sId] [] [aBind, stBind])
    ["ghcjvm/rts/StablePtrOps", "free", "(Ljava/lang/Object;)V"]
  expectCall "reportHeapOverflow"
    (mod1 "unsafe" "reportHeapOverflow" [MVarArg sId] [] [stBind])
    ["ghcjvm/rts/HeapOverflowReportOps", "reportOverflow", "(Lghcjvm/rts/Fiber;)V"]
  expectCall "reportStackOverflow"
    (mod1 "unsafe" "reportStackOverflow" [MVarArg uId, MVarArg sId] [] [uBind, stBind])
    ["ghcjvm/rts/StackOverflowReportOps", "reportOverflow",
     "(Lghcjvm/rts/Fiber;Ljava/lang/Object;)V"]
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "free-safe-twin" (mod1 "safe" "hs_free_stable_ptr"
    [MVarArg aId, MVarArg sId] [] [aBind, stBind])
  expectLeft "free-wrong-result" (mkMod (fs "ccall" "unsafe" "hs_free_stable_ptr")
    [MVarArg aId, MVarArg sId] ["addr"] [aBind, stBind] "addr" "x")
  expectLeft "heap-missing-token" (mod1 "unsafe" "reportHeapOverflow"
    [] [] [stBind])
  expectLeft "heap-word-token" (mod1 "unsafe" "reportHeapOverflow"
    [MLitArg (NumberLit "word64" "0")] [] [stBind])
  expectLeft "stack-missing-thread" (mod1 "unsafe" "reportStackOverflow"
    [MVarArg sId] [] [uBind, stBind])
  expectLeft "stack-safe-twin" (mod1 "safe" "reportStackOverflow"
    [MVarArg uId, MVarArg sId] [] [uBind, stBind])
  -- Newly supported signatures and their rejected safety twins.
  expectCall "debugErrLn" (mod1 "unsafe" "debugErrLn"
    [MVarArg uId, MVarArg sId] [] [uBind, stBind])
    ["ghcjvm/rts/RtsErrorAndMonadOps", "debugErrLn", "([B)V"]
  expectLeft "debugErrLn-wrong-safety" (mod1 "safe" "debugErrLn"
    [MVarArg uId, MVarArg sId] [] [uBind, stBind])
  expectCall "debugLn" (mod1 "unsafe" "debugLn"
    [MVarArg uId, MVarArg sId] [] [uBind, stBind])
    ["ghcjvm/rts/RtsErrorAndMonadOps", "debugLn", "([B)V"]
  expectLeft "debugLn-wrong-safety" (mod1 "safe" "debugLn"
    [MVarArg uId, MVarArg sId] [] [uBind, stBind])
  expectCall "flushEventLog" (mod1 "safe" "flushEventLog"
    [MVarArg aId, MVarArg sId] [] [aBind, stBind])
    ["ghcjvm/rts/TraceSink", "flushEventLog", "(Lghcjvm/rts/Addr;)V"]
  expectLeft "flushEventLog-wrong-safety" (mod1 "unsafe" "flushEventLog"
    [MVarArg aId, MVarArg sId] [] [aBind, stBind])
  expectLeft "processors-wrong-safety" (mkMod (fs "ccall" "safe" "getNumberOfProcessors")
    [MVarArg sId] ["word32"] [stBind] "lifted" "a")
  expectCall "getProgArgv" (mod1 "unsafe" "getProgArgv"
    [MVarArg aId, MVarArg aId, MVarArg sId] [] [aBind, stBind])
    ["ghcjvm/rts/ProgramArgv", "fillArgvForFiber", "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"]
  expectLeft "getProgArgv-wrong-safety" (mod1 "safe" "getProgArgv"
    [MVarArg aId, MVarArg aId, MVarArg sId] [] [aBind, stBind])
  expectCall "lookupIPE" (mkMod (fs "ccall" "safe" "lookupIPE")
    [MVarArg aId, MVarArg aId, MVarArg sId] ["word8"] [aBind, stBind] "int" "a")
    ["ghcjvm/rts/IpeOps", "lookupWord8", "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
  expectLeft "lookupIPE-wrong-safety" (mkMod (fs "ccall" "unsafe" "lookupIPE")
    [MVarArg aId, MVarArg aId, MVarArg sId] ["word8"] [aBind, stBind] "int" "a")
  expectLeft "setMainThread-wrong-safety" (mod1 "safe" "rts_setMainThread"
    [MVarArg uId, MVarArg sId] [] [uBind, stBind])
  expectLeft "enableAllocLimit-wrong-safety" (mod1 "safe" "rts_enableThreadAllocationLimit"
    [MVarArg uId, MVarArg sId] [] [uBind, stBind])
  expectLeft "disableAllocLimit-wrong-safety" (mod1 "safe" "rts_disableThreadAllocationLimit"
    [MVarArg uId, MVarArg sId] [] [uBind, stBind])
  expectCall "setNumCapabilities-fixed-profile" (mod1 "safe" "setNumCapabilities"
    [MVarArg wId, MVarArg sId] [] [wBind, stBind])
    ["ghcjvm/rts/ThreadObserveOps", "setNumCapabilities", "(Lghcjvm/rts/Fiber;J)V"]
  putStrLn "JvmProductionFfiMiscCheck: ok"
