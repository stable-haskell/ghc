-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for synchronous fdReady/fcntl terminal transfers
-- (slot ffiready, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: unsafe @fdReady@ and the capi @fcntl@ wrappers
--   (ZC17 read, ZC16 write, ZC0 interruptible OFD-lock) were refused
--   as unsupported foreign statics in the pinned probe
--   (IO.FD\/Posix.Internals\/LinuxOFD rows) before this family.
-- * Positive: each row emits its exact RTS leg in the class bytes;
--   safe @fdReady@ still emits @fdReadySafe@ (owned elsewhere).
-- * Negative: a wrong result rep, a non-token state argument, a
--   short arity, a wrong word lane, a non-addr flock, and the
--   unsafe OFD twin refuse fail-closed (@Left@).
--
-- The helper is wired into @primTransfer@ by the integrator;
-- this check exercises the integrated public path.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionFfireadyCheck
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
unitName = "main"; moduleName = "FfireadyCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
fdId, writeId, msecsId, sockId, cmdId, argId, flockId :: MstgIdent
fdId = loc "fd" 0; writeId = loc "wr" 1; msecsId = loc "ms" 2
sockId = loc "sk" 3; cmdId = loc "cmd" 4; argId = loc "a" 5; flockId = loc "fl" 6
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fdB, writeB, msecsB, sockB, cmdB, argB, flockB :: MstgBinder
fdB = b "fd" ["int32"] 0; writeB = b "wr" ["word8"] 1
msecsB = b "ms" ["int64"] 2; sockB = b "sk" ["word8"] 3
cmdB = b "cmd" ["int32"] 4; argB = b "a" ["int64"] 5; flockB = b "fl" ["addr"] 6
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
-- | Entryless module whose sole bind body is the foreign op itself.
mkMod :: String -> String -> String -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod conv safety label args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    op = MOp (MForeignStatic conv safety label True) args
           (map MstgRep resReps) Nothing
    entryRes = case resReps of
      [] -> "lifted"
      (r:_) -> r
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals op
        (Just [MstgRep entryRes]) Nothing)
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
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> IO ()
expectLeft label m = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left _ -> pure ()
readLabel, writeLabel, ofdLabel :: String
readLabel = "ghczuwrapperZC17ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
writeLabel = "ghczuwrapperZC16ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCfcntl"
ofdLabel = "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl"
fdArgs :: [MstgArg]
fdArgs = [v fdId, v writeId, v msecsId, v sockId, rwA]
fdFormals :: [MstgBinder]
fdFormals = [fdB, writeB, msecsB, sockB]
main :: IO ()
main = do
  -- (+) regression/positive: unsafe fdReady, pinned literal lanes.
  expectCall "fdReadyUnsafe"
    (mkMod "ccall" "unsafe" "fdReady"
      [v fdId, lit "word8" "0", lit "int64" "0", lit "word8" "0", rwA]
      ["int32"] fdFormals)
    [ "ghcjvm/rts/FdWaitOps", "pollReady", "(JJJ)I" ]
  -- (+) safe fdReady remains the suspending leg, never stolen.
  expectCall "fdReadySafeKept"
    (mkMod "ccall" "safe" "fdReady" fdArgs ["int32"] fdFormals)
    [ "fdReadySafe", "(Lghcjvm/rts/Fiber;JJJ)I" ]
  -- (+) unsafe capi fcntl read (ZC17) and write (ZC16).
  expectCall "fcntlRead"
    (mkMod "capi" "unsafe" readLabel [v fdId, v cmdId, rwA]
      ["int32"] [fdB, cmdB])
    [ "ghcjvm/rts/PosixFdOps", "fcntlRead", "(JJ)I" ]
  expectCall "fcntlWrite"
    (mkMod "capi" "unsafe" writeLabel [v fdId, v cmdId, v argId, rwA]
      ["int32"] [fdB, cmdB, argB])
    [ "ghcjvm/rts/PosixFdOps", "fcntlWrite", "(JJJ)I" ]
  -- No synchronous substitute for an interruptible OFD lock.
  expectLeft "fcntlOfdLock-no-interruptible-adapter"
    (mkMod "capi" "interruptible" ofdLabel [v fdId, v cmdId, v flockId, rwA]
      ["int32"] [fdB, cmdB, flockB])
  -- (-) wrong result rep on unsafe fdReady.
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "unsafe" "fdReady" fdArgs ["int64"] fdFormals)
  -- (-) non-token state argument (addr lane in token position).
  expectLeft "nontoken-state"
    (mkMod "ccall" "unsafe" "fdReady"
      [v fdId, v writeId, v msecsId, v sockId, v flockId]
      ["int32"] (fdFormals ++ [flockB]))
  -- (-) short arity on the fcntl read wrapper.
  expectLeft "short-arity"
    (mkMod "capi" "unsafe" readLabel [v fdId, rwA] ["int32"] [fdB, cmdB])
  -- (-) wrong word lane for msecs (word64 in the int64 slot).
  expectLeft "wrong-lane"
    (mkMod "ccall" "unsafe" "fdReady"
      [v fdId, v writeId, lit "word64" "0", v sockId, rwA]
      ["int32"] fdFormals)
  -- (-) word lane where the OFD flock addr belongs.
  expectLeft "word-flock"
    (mkMod "capi" "interruptible" ofdLabel [v fdId, v cmdId, v fdId, rwA]
      ["int32"] [fdB, cmdB, flockB])
  -- (-) unsafe twin of the interruptible OFD wrapper.
  expectLeft "ofd-unsafe-twin"
    (mkMod "capi" "unsafe" ofdLabel [v fdId, v cmdId, v flockId, rwA]
      ["int32"] [fdB, cmdB, flockB])
  -- (-) unknown label stays outside the family.
  expectLeft "unknown-label"
    (mkMod "ccall" "unsafe" "noSuchFdReadyClone" fdArgs ["int32"] fdFormals)
  putStrLn "JvmProductionFfireadyCheck: ok"
