-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for suspending foreign waits (slot ffiwait,
-- Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: safe @fdReady@ and the safe capi @read@\\/ @write@
--   wrappers (wrapper22\\/20) were refused as unsupported foreign
--   statics in the pinned probe (Event.Poll\\/IO.FD\\/Posix.Internals
--   rows) before this family.
-- * Positive: safe @fdReady@ emits @FdWaitOps.fdReadySafe@, safe
--   wrapper22\\/20 emit @SafeIoOps.readSafe@\\/ @writeSafe@, each
--   behind a @ContinueResume@ install and @clearResultBank@, in
--   the class bytes.
-- * Negative: a wrong result rep, a non-token state argument, a
--   short arity and a word-lane buffer refuse fail-closed
--   (@Left@), as do the synchronous siblings @poll@ and unsafe
--   @fdReady@, which are outside the terminal family.
--
-- The helper is wired into @primTransfer@ by the integrator;
-- this check exercises the integrated public path.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionFfiwaitCheck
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
unitName = "main"; moduleName = "FfiwaitCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
fdId, writeId, msecsId, sockId, bufId, countId, nfdsId :: MstgIdent
fdId = loc "fd" 0; writeId = loc "wr" 1; msecsId = loc "ms" 2
sockId = loc "sk" 3; bufId = loc "p" 4; countId = loc "ct" 5
nfdsId = loc "nf" 6
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fdB, writeB, msecsB, sockB, bufB, countB, nfdsB :: MstgBinder
fdB = b "fd" ["int32"] 0; writeB = b "wr" ["word8"] 1
msecsB = b "ms" ["int64"] 2; sockB = b "sk" ["word8"] 3
bufB = b "p" ["addr"] 4; countB = b "ct" ["word64"] 5
nfdsB = b "nf" ["word32"] 6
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
readSafeLabel, writeSafeLabel :: String
readSafeLabel = "ghczuwrapperZC22ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCread"
writeSafeLabel = "ghczuwrapperZC20ZCghczminternalZCGHCziInternalziSystemziPosixziInternalsZCwrite"
fdReadyArgs :: [MstgArg]
fdReadyArgs = [v fdId, v writeId, v msecsId, v sockId, rwA]
fdReadyFormals :: [MstgBinder]
fdReadyFormals = [fdB, writeB, msecsB, sockB]
ioArgs :: [MstgArg]
ioArgs = [v fdId, v bufId, v countId, rwA]
ioFormals :: [MstgBinder]
ioFormals = [fdB, bufB, countB]
main :: IO ()
main = do
  -- (+) regression/positive: safe fdReady, variable lanes.
  expectCall "fdReadySafe"
    (mkMod "ccall" "safe" "fdReady" fdReadyArgs ["int32"] fdReadyFormals)
    [ "ghcjvm/rts/FdWaitOps", "fdReadySafe", "(Lghcjvm/rts/Fiber;JJJ)I"
    , "ghcjvm/rts/ContinueResume", "clearResultBank" ]
  -- (+) safe fdReady, pinned literal lanes for msecs/isSock.
  expectCall "fdReadySafe-lits"
    (mkMod "ccall" "safe" "fdReady"
      [v fdId, lit "word8" "1", lit "int64" "0", lit "word8" "0", rwA]
      ["int32"] [fdB, writeB, msecsB, sockB])
    ["fdReadySafe"]
  -- (+) safe capi wrapper22 read into SafeIoOps.readSafe.
  expectCall "readSafe"
    (mkMod "capi" "safe" readSafeLabel ioArgs ["int64"] ioFormals)
    [ "ghcjvm/rts/SafeIoOps", "readSafe"
    , "(Lghcjvm/rts/Fiber;JLghcjvm/rts/Addr;J)I"
    , "ghcjvm/rts/ContinueResume", "clearResultBank" ]
  -- (+) safe capi wrapper20 write into SafeIoOps.writeSafe.
  expectCall "writeSafe"
    (mkMod "capi" "safe" writeSafeLabel ioArgs ["int64"] ioFormals)
    ["ghcjvm/rts/SafeIoOps", "writeSafe", "ghcjvm/rts/ContinueResume"]
  -- (-) wrong result rep for the pinned fdReady shape.
  expectLeft "wrong-result-rep"
    (mkMod "ccall" "safe" "fdReady" fdReadyArgs ["int64"] fdReadyFormals)
  -- (-) non-token state argument (addr lane in token position).
  expectLeft "nontoken-state"
    (mkMod "ccall" "safe" "fdReady"
      [v fdId, v writeId, v msecsId, v sockId, v bufId]
      ["int32"] (fdReadyFormals ++ [bufB]))
  -- (-) short arity on the safe read wrapper.
  expectLeft "short-arity"
    (mkMod "capi" "safe" readSafeLabel [v fdId, v bufId, rwA]
      ["int64"] ioFormals)
  -- (-) word-lane buffer on the safe write wrapper.
  expectLeft "word-buffer"
    (mkMod "capi" "safe" writeSafeLabel [v fdId, v fdId, v countId, rwA]
      ["int64"] ioFormals)
  -- (-) poll is a synchronous sibling, outside the terminal family.
  expectLeft "poll-outside"
    (mkMod "ccall" "safe" "poll" [v bufId, v nfdsId, lit "int32" "-1", rwA]
      ["int32"] [bufB, nfdsB, fdB])
  -- (-) unsafe fdReady is a synchronous sibling, never the safe leg.
  expectLeft "fdReady-unsafe-outside"
    (mkMod "ccall" "unsafe" "fdReady" fdReadyArgs ["int32"] fdReadyFormals)
  putStrLn "JvmProductionFfiwaitCheck: ok"
