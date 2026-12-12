-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix-2.8.8.0 readlink call
--   (@foreignUnixLink@: ccall unsafe @readlink@ over
--   @PosixReadlinkOps.readlink@) through 'lowerProductionArchive'
--   only (slot link57, Goal 0037). Regression: this exact shape was
--   refused as an unsupported foreign static. Positive: exact
--   owner\/method\/descriptor in class bytes. Negative: wrong
--   convention, safety, arity, reps, value-vs-function flag or state
--   token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionLink57Check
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
unitName = "main"; moduleName = "Link57Check"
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
readlinkLabel :: String
readlinkLabel = "readlink"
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
  -- (+) regression/positive: the pinned unix-2.8.8.0 readlink call
  -- (CString, CString, CSize behind the state token; CInt result).
  expectCall "readlink" (mkTail (ccall readlinkLabel)
      [pArg, pArg, wArg, rwArg] ["int32"] [pBind, wBind])
    "PosixReadlinkOps" "readlink"
    "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;J)I"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "readlink-capi" (mkTail (fs "capi" "unsafe" readlinkLabel True)
    [pArg, pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "readlink-safe" (mkTail (fs "ccall" "safe" readlinkLabel True)
    [pArg, pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "readlink-nonfunction" (mkTail (fs "ccall" "unsafe" readlinkLabel False)
    [pArg, pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  -- (-) malformed result reps refuse (pinned result is int32 only).
  expectLeft "readlink-word64-result" (mkTail (ccall readlinkLabel)
    [pArg, pArg, wArg, rwArg] ["word64"] [pBind, wBind])
  expectLeft "readlink-int64-result" (mkTail (ccall readlinkLabel)
    [pArg, pArg, wArg, rwArg] ["int64"] [pBind, wBind])
  expectLeft "readlink-void-result" (mkTail (ccall readlinkLabel)
    [pArg, pArg, wArg, rwArg] [] [pBind, wBind])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "readlink-word64-path" (mkTail (ccall readlinkLabel)
    [wArg, pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "readlink-addr-size" (mkTail (ccall readlinkLabel)
    [pArg, pArg, pArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "readlink-extra-arg" (mkTail (ccall readlinkLabel)
    [pArg, pArg, wArg, pArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "readlink-missing-size" (mkTail (ccall readlinkLabel)
    [pArg, pArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "readlink-missing-token" (mkTail (ccall readlinkLabel)
    [pArg, pArg, wArg] ["int32"] [pBind, wBind])
  putStrLn "JvmProductionLink57Check: ok"
