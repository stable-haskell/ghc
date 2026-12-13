-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 shared-memory calls
--   (@foreignUnixShm@: ccall unsafe @shm_open@, @shm_unlink@ through
--   'lowerProductionArchive' only) (slot shm60, Goal 0037).
--   Regression: both exact shapes were refused as unsupported
--   foreign statics (System.Posix.SharedMem). Positive: exact
--   owner\/method\/descriptor in class bytes. Negative: wrong
--   convention, safety, arity, reps, function flag or state token
--   refuses fail-closed. The table is wired by the integrator.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionShm60Check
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
unitName = "main"; moduleName = "Shm60Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
nId, fId, mId :: MstgIdent
nId = loc "n" 0; fId = loc "f" 1; mId = loc "m" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
nArg, fArg, mArg, rwArg :: MstgArg
nArg = MVarArg nId; fArg = MVarArg fId; mArg = MVarArg mId; rwArg = MVarArg rwId
nBind, fBind, mBind :: MstgBinder
nBind = b "n" ["addr"] 0
fBind = b "f" ["int32"] 1
mBind = b "m" ["word16"] 2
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
mkTail :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkTail op args resReps entry =
  baseMod (MOp op args (map MstgRep resReps) Nothing) (map MstgRep resReps) entry
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFun = MForeignStatic conv safety label isFun
ccall :: String -> MstgOp
ccall label = fs "ccall" "unsafe" label True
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
  Right prog -> unless (hasUtf8 "ghcjvm/rts/PosixShmOps" prog
      && hasUtf8 meth prog && hasUtf8 desc prog)
    (failCheck (label ++ " emitted no PosixShmOps." ++ meth ++ " " ++ desc))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label moduled = case run moduled of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
main :: IO ()
main = do
  -- (+) regression/positive: the two pinned shm calls.
  expectCall "shm_open" (mkTail (ccall "shm_open")
      [nArg, fArg, mArg, rwArg] ["int32"] [nBind, fBind, mBind])
    "shm_open" "(Lghcjvm/rts/Addr;IJ)I"
  expectCall "shm_unlink" (mkTail (ccall "shm_unlink")
      [nArg, rwArg] ["int32"] [nBind])
    "shm_unlink" "(Lghcjvm/rts/Addr;)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "shm_open-capi" (mkTail (fs "capi" "unsafe" "shm_open" True)
    [nArg, fArg, mArg, rwArg] ["int32"] [nBind, fBind, mBind])
  expectLeft "shm_unlink-safe" (mkTail (fs "ccall" "safe" "shm_unlink" True)
    [nArg, rwArg] ["int32"] [nBind])
  expectLeft "shm_open-nonfunction" (mkTail (fs "ccall" "unsafe" "shm_open" False)
    [nArg, fArg, mArg, rwArg] ["int32"] [nBind, fBind, mBind])
  -- (-) malformed result reps refuse.
  expectLeft "shm_open-word32-result" (mkTail (ccall "shm_open")
    [nArg, fArg, mArg, rwArg] ["word32"] [nBind, fBind, mBind])
  expectLeft "shm_unlink-void-result" (mkTail (ccall "shm_unlink")
    [nArg, rwArg] [] [nBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "shm_open-int32-mode" (mkTail (ccall "shm_open")
    [nArg, fArg, mArg, rwArg] ["int32"] [nBind, fBind, b "m" ["int32"] 2])
  expectLeft "shm_open-word32-flags" (mkTail (ccall "shm_open")
    [nArg, fArg, mArg, rwArg] ["int32"] [nBind, b "f" ["word32"] 1, mBind])
  expectLeft "shm_open-lifted-name" (mkTail (ccall "shm_open")
    [nArg, fArg, mArg, rwArg] ["int32"] [b "n" ["lifted"] 0, fBind, mBind])
  expectLeft "shm_open-swapped" (mkTail (ccall "shm_open")
    [fArg, nArg, mArg, rwArg] ["int32"] [nBind, fBind, mBind])
  expectLeft "shm_open-missing-token" (mkTail (ccall "shm_open")
    [nArg, fArg, mArg] ["int32"] [nBind, fBind, mBind])
  expectLeft "shm_unlink-extra-arg" (mkTail (ccall "shm_unlink")
    [nArg, fArg, rwArg] ["int32"] [nBind, fBind])
  expectLeft "shm_unlink-no-token" (mkTail (ccall "shm_unlink")
    [nArg] ["int32"] [nBind])
  putStrLn "JvmProductionShm60Check: ok"
