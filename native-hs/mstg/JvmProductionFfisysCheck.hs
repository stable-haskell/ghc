-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the 'foreignSystem' static foreign calls
-- (slot ffisys, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @__hscore_get_errno@ and its family were refused
--   as unsupported foreign ops in the production kernel.
-- * Positive: exact @MForeignStatic "ccall" "unsafe" label True@
--   shapes emit the approved RTS legs (owner and descriptor in
--   the produced class bytes).
-- * Negative: malformed state token, wrong result signature,
--   missing trailing token, safe twin, and the unsupported
--   @getNumberOfProcessors@ label refuse fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'foreignSystem' dispatch in 'JvmProductionLower' (not run
-- this wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionFfisysCheck.hs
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
unitName = "main"; moduleName = "FfisysCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
voidGlobal :: MstgIdent
voidGlobal = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
sId, tId, uId, aId :: MstgIdent
sId = loc "s" 3; tId = loc "t" 1; uId = loc "u" 2; aId = loc "a" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> MstgOp
fs safety label = MForeignStatic "ccall" safety label True
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> String
      -> String -> MstgModule
mkMod op args resReps entryArgs entryRes altRet = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    altBody = MVar (if altRet == "x" then loc "x" 4 else aId)
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt (if null resReps then soloCon { miName = "(##)" } else soloCon)) (map (\r -> b "x" [r] 4) resReps) altBody]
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
stBind :: MstgBinder
stBind = b "s" ["void"] 3
tBind :: MstgBinder
tBind = b "t" ["unlifted"] 1
uBind :: MstgBinder
uBind = b "u" ["unlifted"] 2
aBind :: MstgBinder
aBind = b "a" ["lifted"] 1
zero32 :: MstgArg
zero32 = MLitArg (NumberLit "int32" "0")
getErrno, mono, getTid, eqTid, setErrno :: MstgModule
getErrno = mkMod (fs "unsafe" "__hscore_get_errno") [MVarArg sId]
  ["int32"] [stBind] "int32" "x"
mono = mkMod (fs "unsafe" "getMonotonicNSec") [MVarArg voidGlobal]
  ["word64"] [stBind] "word64" "x"
getTid = mkMod (fs "unsafe" "rts_getThreadId") [MVarArg tId, MVarArg sId]
  ["word64"] [tBind, stBind] "word64" "x"
eqTid = mkMod (fs "unsafe" "eq_thread") [MVarArg tId, MVarArg uId, MVarArg sId]
  ["word8"] [tBind, uBind, stBind] "word8" "x"
setErrno = mkMod (fs "unsafe" "__hscore_set_errno") [zero32, MVarArg sId]
  [] [aBind, stBind] "lifted" "a"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of each leg.
  expectCall "get-errno" getErrno ["ghcjvm/rts/DeviceErrno", "get", "()I"]
  expectCall "monotonic" mono
    ["ghcjvm/rts/MonotonicClock", "nowNanos", "()J"]
  expectCall "get-thread-id" getTid
    ["ghcjvm/rts/MallocOps", "rtsGetThreadIdFast", "(Ljava/lang/Object;)J"]
  expectCall "eq-thread" eqTid
    ["ghcjvm/rts/MallocOps", "eqThreadFast", "(Ljava/lang/Object;Ljava/lang/Object;)J"]
  expectCall "set-errno" setErrno
    ["ghcjvm/rts/PosixFdOps", "setErrno", "(J)V"]
  -- (-) malformed state: a word formal where the void token belongs.
  expectLeft "state-not-token" (mkMod (fs "unsafe" "__hscore_get_errno")
    [MLitArg (NumberLit "int32" "0")] ["int32"] [stBind] "int32" "x")
  -- (-) wrong signature: word64 result where int32 is declared.
  expectLeft "wrong-result" (mkMod (fs "unsafe" "__hscore_get_errno")
    [MVarArg sId] ["word64"] [stBind] "word64" "x")
  -- (-) missing trailing state token on a void setter.
  expectLeft "missing-token" (mkMod (fs "unsafe" "__hscore_set_errno")
    [zero32] [] [aBind, stBind] "lifted" "a")
  -- (-) non-void result on a void setter.
  expectLeft "setter-result" (mkMod (fs "unsafe" "__hscore_set_errno")
    [zero32, MVarArg sId] ["int32"] [aBind, stBind] "int32" "x")
  -- (-) safe twin and unsupported label stay refused.
  expectLeft "safe-twin" (mkMod (fs "safe" "__hscore_get_errno")
    [MVarArg sId] ["int32"] [stBind] "int32" "x")
  expectLeft "processors-wrong-safety" (mkMod (fs "safe" "getNumberOfProcessors")
    [MVarArg sId] ["word32"] [stBind] "word32" "x")
  putStrLn "JvmProductionFfisysCheck: ok"
