-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 file-change calls
--   (@foreignUnixChange@: capi @utimes@, @futimes@ and the three
--   @truncate@ spellings over 'PosixFileChangeOps') through
--   'lowerProductionArchive' only (slot times58, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps
--   or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionChange58Check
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
unitName = "main"; moduleName = "Change58Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, qId, wId, rwId :: MstgIdent
pId = loc "p" 0; qId = loc "q" 4; wId = loc "w" 2
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, qArg, wArg, rwArg :: MstgArg
pArg = MVarArg pId; qArg = MVarArg qId; wArg = MVarArg wId; rwArg = MVarArg rwId
pBind, qBind :: MstgBinder
pBind = b "p" ["addr"] 0
qBind = b "q" ["addr"] 4
fdBind, lenBind :: MstgBinder
fdBind = b "w" ["int32"] 2
lenBind = b "w" ["int64"] 2
utLabel, fuLabel, trLabel, trBSLabel, trPSLabel :: String
utLabel = "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziCommonZCutimes"
fuLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziCommonZCfutimes"
trLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesZCtruncate"
trBSLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziByteStringZCtruncate"
trPSLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziPosixStringZCtruncate"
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
  -- (+) regression/positive: the five pinned utimes/futimes/truncate labels.
  expectCall "utimes" (mkTail (capi utLabel)
      [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
    "PosixFileChangeOps" "utimes" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  expectCall "futimes" (mkTail (capi fuLabel)
      [wArg, qArg, rwArg] ["int32"] [fdBind, qBind])
    "PosixFileChangeOps" "futimes" "(JLghcjvm/rts/Addr;)I"
  expectCall "truncate" (mkTail (capi trLabel)
      [pArg, wArg, rwArg] ["int32"] [pBind, lenBind])
    "PosixFileChangeOps" "truncate" "(Lghcjvm/rts/Addr;J)I"
  expectCall "truncate-bytestring" (mkTail (capi trBSLabel)
      [pArg, wArg, rwArg] ["int32"] [pBind, lenBind])
    "PosixFileChangeOps" "truncate" "(Lghcjvm/rts/Addr;J)I"
  expectCall "truncate-posixstring" (mkTail (capi trPSLabel)
      [pArg, wArg, rwArg] ["int32"] [pBind, lenBind])
    "PosixFileChangeOps" "truncate" "(Lghcjvm/rts/Addr;J)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "utimes-ccall" (mkTail (fs "ccall" "unsafe" utLabel True)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  expectLeft "futimes-safe" (mkTail (fs "capi" "safe" fuLabel True)
    [wArg, qArg, rwArg] ["int32"] [fdBind, qBind])
  expectLeft "truncate-ccall" (mkTail (fs "ccall" "unsafe" trLabel True)
    [pArg, wArg, rwArg] ["int32"] [pBind, lenBind])
  expectLeft "utimes-nonfunction" (mkTail (fs "capi" "unsafe" utLabel False)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  -- (-) malformed result reps refuse.
  expectLeft "utimes-int64-result" (mkTail (capi utLabel)
    [pArg, qArg, rwArg] ["int64"] [pBind, qBind])
  expectLeft "futimes-int64-result" (mkTail (capi fuLabel)
    [wArg, qArg, rwArg] ["int64"] [fdBind, qBind])
  expectLeft "truncate-int64-result" (mkTail (capi trLabel)
    [pArg, wArg, rwArg] ["int64"] [pBind, lenBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "utimes-int64-times" (mkTail (capi utLabel)
    [pArg, wArg, rwArg] ["int32"] [pBind, lenBind])
  expectLeft "futimes-addr-fd" (mkTail (capi fuLabel)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  expectLeft "truncate-int32-length" (mkTail (capi trLabel)
    [pArg, wArg, rwArg] ["int32"] [pBind, fdBind])
  expectLeft "utimes-one-addr" (mkTail (capi utLabel)
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "futimes-swapped" (mkTail (capi fuLabel)
    [qArg, wArg, rwArg] ["int32"] [fdBind, qBind])
  expectLeft "truncate-missing-token" (mkTail (capi trLabel)
    [pArg, wArg] ["int32"] [pBind, lenBind])
  expectLeft "utimes-extra-arg" (mkTail (capi utLabel)
    [pArg, qArg, wArg, rwArg] ["int32"] [pBind, qBind, fdBind])
  putStrLn "JvmProductionChange58Check: ok"
