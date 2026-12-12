-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 capi unsafe calls
--   (@foreignUnixFiles@: @openat@, @lutimes@, and the three
--   @lstat@ spellings over @PosixFdOps@) through
--   'lowerProductionArchive' only (slot files57, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes, plus the pinned null-address @lutimes@ operand.
--   Negative: wrong convention, safety, arity, reps,
--   value-vs-function flag or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionFiles57Check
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
unitName = "main"; moduleName = "Files57Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
dId, pId, fId, mId, qId :: MstgIdent
dId = loc "d" 0; pId = loc "p" 2; fId = loc "f" 4; mId = loc "m" 6; qId = loc "q" 8
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
dArg, pArg, fArg, mArg, qArg, rwArg :: MstgArg
dArg = MVarArg dId; pArg = MVarArg pId; fArg = MVarArg fId
mArg = MVarArg mId; qArg = MVarArg qId; rwArg = MVarArg rwId
dBind, pBind, fBind, mBind, qBind :: MstgBinder
dBind = b "d" ["int32"] 0
pBind = b "p" ["addr"] 2
fBind = b "f" ["int32"] 4
mBind = b "m" ["word16"] 6
qBind = b "q" ["addr"] 8
oaLabel, luLabel, lsLabel, lsPsLabel, lsBsLabel :: String
oaLabel = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziIOziCommonZCopenat"
luLabel = "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziCommonZClutimes"
lsLabel = "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesZClstat"
lsPsLabel = "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziPosixStringZClstat"
lsBsLabel = "ghczuwrapperZC2ZCunixzm2zi8zi8zi0ZCSystemziPosixziFilesziByteStringZClstat"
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
  -- (+) regression/positive: the five pinned unix calls.
  expectCall "openat" (mkTail (capi oaLabel)
      [dArg, pArg, fArg, mArg, rwArg] ["int32"] [dBind, pBind, fBind, mBind])
    "PosixFdOps" "openat" "(JLghcjvm/rts/Addr;JJ)I"
  expectCall "lutimes" (mkTail (capi luLabel)
      [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
    "PosixFdOps" "lutimes" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  expectCall "lutimes-null" (mkTail (capi luLabel)
      [pArg, MLitArg NullAddrLit, rwArg] ["int32"] [pBind])
    "PosixFdOps" "lutimes" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  expectCall "lstat" (mkTail (capi lsLabel)
      [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
    "PosixFdOps" "lstat" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  expectCall "lstat-posixstring" (mkTail (capi lsPsLabel)
      [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
    "PosixFdOps" "lstat" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  expectCall "lstat-bytestring" (mkTail (capi lsBsLabel)
      [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
    "PosixFdOps" "lstat" "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "openat-ccall" (mkTail (fs "ccall" "unsafe" oaLabel True)
    [dArg, pArg, fArg, mArg, rwArg] ["int32"] [dBind, pBind, fBind, mBind])
  expectLeft "openat-safe" (mkTail (fs "capi" "safe" oaLabel True)
    [dArg, pArg, fArg, mArg, rwArg] ["int32"] [dBind, pBind, fBind, mBind])
  expectLeft "lutimes-ccall" (mkTail (fs "ccall" "unsafe" luLabel True)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  expectLeft "lstat-safe" (mkTail (fs "capi" "safe" lsLabel True)
    [pArg, qArg, rwArg] ["int32"] [pBind, qBind])
  expectLeft "openat-nonfunction" (mkTail (fs "capi" "unsafe" oaLabel False)
    [dArg, pArg, fArg, mArg, rwArg] ["int32"] [dBind, pBind, fBind, mBind])
  -- (-) malformed result reps refuse.
  expectLeft "openat-word32-result" (mkTail (capi oaLabel)
    [dArg, pArg, fArg, mArg, rwArg] ["word32"] [dBind, pBind, fBind, mBind])
  expectLeft "lutimes-int64-result" (mkTail (capi luLabel)
    [pArg, qArg, rwArg] ["int64"] [pBind, qBind])
  expectLeft "lstat-int64-result" (mkTail (capi lsBsLabel)
    [pArg, qArg, rwArg] ["int64"] [pBind, qBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "openat-int32-mode" (mkTail (capi oaLabel)
    [dArg, pArg, fArg, mArg, rwArg] ["int32"] [dBind, pBind, fBind, b "m" ["int32"] 6])
  expectLeft "openat-word32-dirfd" (mkTail (capi oaLabel)
    [dArg, pArg, fArg, mArg, rwArg] ["int32"] [b "d" ["word32"] 0, pBind, fBind, mBind])
  expectLeft "openat-swapped" (mkTail (capi oaLabel)
    [pArg, dArg, fArg, mArg, rwArg] ["int32"] [dBind, pBind, fBind, mBind])
  expectLeft "openat-missing-mode" (mkTail (capi oaLabel)
    [dArg, pArg, fArg, rwArg] ["int32"] [dBind, pBind, fBind])
  expectLeft "openat-missing-token" (mkTail (capi oaLabel)
    [dArg, pArg, fArg, mArg] ["int32"] [dBind, pBind, fBind, mBind])
  expectLeft "lutimes-one-addr" (mkTail (capi luLabel)
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "lutimes-missing-token" (mkTail (capi luLabel)
    [pArg, qArg] ["int32"] [pBind, qBind])
  expectLeft "lstat-int32-first" (mkTail (capi lsLabel)
    [dArg, qArg, rwArg] ["int32"] [dBind, qBind])
  expectLeft "unknown-label" (mkTail (capi "openat")
    [dArg, pArg, fArg, mArg, rwArg] ["int32"] [dBind, pBind, fBind, mBind])
  putStrLn "JvmProductionFiles57Check: ok"
