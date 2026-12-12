-- SPDX-License-Identifier: Apache-2.0
-- Exercise interruptible OFD-lock lowering and reject malformed variants.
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
unitName = "main"; moduleName = "OfdparkofdCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
fdId, cmdId, flockId :: MstgIdent
fdId = loc "fd" 0; cmdId = loc "cmd" 1; flockId = loc "fl" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fdB, cmdB, flockB :: MstgBinder
fdB = b "fd" ["int32"] 0; cmdB = b "cmd" ["int32"] 1; flockB = b "fl" ["addr"] 2
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
lit :: String -> String -> MstgArg
lit t r = MLitArg (NumberLit t r)
ofdLabel :: String
ofdLabel = "ghczuwrapperZC0ZCghczminternalZCGHCziInternalziIOziHandleziLockziLinuxOFDZCfcntl"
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
ofdArgs :: [MstgArg]
ofdArgs = [v fdId, v cmdId, v flockId, rwA]
ofdFormals :: [MstgBinder]
ofdFormals = [fdB, cmdB, flockB]
main :: IO ()
main = do
  -- (+) regression/positive: exact pinned interruptible capi row,
  -- variable lanes, into the suspending OfdWaitOps terminal transfer.
  expectCall "ofd-interruptible"
    (mkMod "capi" "interruptible" ofdLabel ofdArgs ["int32"] ofdFormals)
    [ "ghcjvm/rts/OfdWaitOps", "request"
    , "(Lghcjvm/rts/Fiber;JJLghcjvm/rts/Addr;)I"
    , "ghcjvm/rts/ContinueResume", "clearResultBank" ]
  -- (+) pinned literal F_OFD_SETLKW (38) on the int32 lane.
  expectCall "ofd-setlkw-lit"
    (mkMod "capi" "interruptible" ofdLabel
      [v fdId, lit "int32" "38", v flockId, rwA] ["int32"] [fdB, flockB])
    ["ghcjvm/rts/OfdWaitOps", "request", "(Lghcjvm/rts/Fiber;JJLghcjvm/rts/Addr;)I"]
  -- (-) unsafe twin of the pinned label stays refused.
  expectLeft "ofd-unsafe"
    (mkMod "capi" "unsafe" ofdLabel ofdArgs ["int32"] ofdFormals)
  -- (-) safe twin and ccall conv stay refused.
  expectLeft "ofd-safe"
    (mkMod "capi" "safe" ofdLabel ofdArgs ["int32"] ofdFormals)
  expectLeft "ofd-ccall"
    (mkMod "ccall" "interruptible" ofdLabel ofdArgs ["int32"] ofdFormals)
  -- (-) wrong result rep.
  expectLeft "ofd-wrong-result"
    (mkMod "capi" "interruptible" ofdLabel ofdArgs ["int64"] ofdFormals)
  -- (-) non-token state argument.
  expectLeft "ofd-nontoken-state"
    (mkMod "capi" "interruptible" ofdLabel
      [v fdId, v cmdId, v flockId, v flockId] ["int32"] ofdFormals)
  -- (-) short arity.
  expectLeft "ofd-short-arity"
    (mkMod "capi" "interruptible" ofdLabel [v fdId, v cmdId, rwA]
      ["int32"] [fdB, cmdB])
  -- (-) word-lane flock argument.
  expectLeft "ofd-word-flock"
    (mkMod "capi" "interruptible" ofdLabel
      [v fdId, v cmdId, v fdId, rwA] ["int32"] [fdB, cmdB])
  putStrLn "JvmProductionOfdparkofdCheck: ok"
