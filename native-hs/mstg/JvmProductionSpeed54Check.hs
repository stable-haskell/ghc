-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 termios speed calls
--   (@foreignTermiosSpeed@: capi @cfgetispeed@, @cfgetospeed@,
--   @cfsetispeed@, @cfsetospeed@) through 'lowerProductionArchive'
--   only (slot speed54, Goal 0037). Regression: these exact shapes
--   were refused as unsupported foreign statics. Positive: exact
--   owner\/method\/descriptor in class bytes. Negative: wrong
--   convention, safety, arity, reps, value-vs-function flag or state
--   token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSpeed54Check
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
unitName = "main"; moduleName = "Speed54Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, wId :: MstgIdent
pId = loc "p" 0; wId = loc "w" 2
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, wArg, rwArg :: MstgArg
pArg = MVarArg pId; wArg = MVarArg wId; rwArg = MVarArg rwId
pBind, wBind :: MstgBinder
pBind = b "p" ["addr"] 0
wBind = b "w" ["word64"] 2
giLabel, goLabel, siLabel, soLabel :: String
giLabel = "ghczuwrapperZC9ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCcfgetispeed"
goLabel = "ghczuwrapperZC7ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCcfgetospeed"
siLabel = "ghczuwrapperZC8ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCcfsetispeed"
soLabel = "ghczuwrapperZC6ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCcfsetospeed"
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
capi :: String -> MstgOp
capi label = fs "capi" "unsafe" label True
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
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
  -- (+) regression/positive: the four pinned termios speed calls.
  expectCall "cfgetispeed" (mkTail (capi giLabel)
      [pArg, rwArg] ["word64"] [pBind])
    "TermiosSpeedOps" "cfgetispeed" "(Lghcjvm/rts/Addr;)J"
  expectCall "cfgetospeed" (mkTail (capi goLabel)
      [pArg, rwArg] ["word64"] [pBind])
    "TermiosSpeedOps" "cfgetospeed" "(Lghcjvm/rts/Addr;)J"
  expectCall "cfsetispeed" (mkTail (capi siLabel)
      [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
    "TermiosSpeedOps" "cfsetispeed" "(Lghcjvm/rts/Addr;J)I"
  expectCall "cfsetospeed" (mkTail (capi soLabel)
      [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
    "TermiosSpeedOps" "cfsetospeed" "(Lghcjvm/rts/Addr;J)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "cfgetispeed-ccall" (mkTail (fs "ccall" "unsafe" giLabel True)
    [pArg, rwArg] ["word64"] [pBind])
  expectLeft "cfsetospeed-safe" (mkTail (fs "capi" "safe" soLabel True)
    [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "cfgetospeed-ccall" (mkTail (fs "ccall" "unsafe" goLabel True)
    [pArg, rwArg] ["word64"] [pBind])
  expectLeft "cfsetispeed-nonfunction" (mkTail (fs "capi" "unsafe" siLabel False)
    [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  -- (-) malformed result reps refuse.
  expectLeft "cfgetispeed-int32-result" (mkTail (capi giLabel)
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "cfgetospeed-int64-result" (mkTail (capi goLabel)
    [pArg, rwArg] ["int64"] [pBind])
  expectLeft "cfsetispeed-word64-result" (mkTail (capi siLabel)
    [pArg, wArg, rwArg] ["word64"] [pBind, wBind])
  expectLeft "cfsetospeed-word32-result" (mkTail (capi soLabel)
    [pArg, wArg, rwArg] ["word32"] [pBind, wBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "cfsetispeed-int32-speed" (mkTail (capi siLabel)
    [pArg, wArg, rwArg] ["int32"] [pBind, b "w" ["int32"] 2])
  expectLeft "cfsetospeed-speed-first" (mkTail (capi soLabel)
    [wArg, pArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "cfgetispeed-extra-speed" (mkTail (capi giLabel)
    [pArg, wArg, rwArg] ["word64"] [pBind, wBind])
  expectLeft "cfsetispeed-swapped" (mkTail (capi siLabel)
    [wArg, pArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "cfgetospeed-missing-token" (mkTail (capi goLabel)
    [pArg] ["word64"] [pBind])
  expectLeft "cfsetospeed-missing-speed" (mkTail (capi soLabel)
    [pArg, rwArg] ["int32"] [pBind])
  putStrLn "JvmProductionSpeed54Check: ok"
