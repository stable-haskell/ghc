-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the pinned unix pending/login calls
--   (@foreignUnixPending@: ccall @sigpending@, @alarm@,
--   @getlogin@) through 'lowerProductionArchive' only
--   (slot sigpend60, Goal 0037).
--   Regression: these exact shapes were refused as unsupported
--   foreign statics. Positive: exact owner\/method\/descriptor in
--   class bytes. Negative: wrong convention, safety, arity, reps
--   or state token refuses fail-closed.
--
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionSigpend60Check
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
unitName = "main"; moduleName = "Sigpend60Check"
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
pId, wId :: MstgIdent
pId = loc "p" 0; wId = loc "w" 4
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
pArg, wArg, rwArg :: MstgArg
pArg = MVarArg pId; wArg = MVarArg wId; rwArg = MVarArg rwId
pBind, wBind :: MstgBinder
pBind = b "p" ["addr"] 0
wBind = b "w" ["word32"] 4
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
  -- (+) regression/positive: the three pinned unix pending calls.
  expectCall "sigpending" (mkTail (ccall "sigpending")
      [pArg, rwArg] ["int32"] [pBind])
    "PosixPendingOps" "sigpending" "(Lghcjvm/rts/Addr;)I"
  expectCall "alarm" (mkTail (ccall "alarm")
      [wArg, rwArg] ["word32"] [wBind])
    "PosixPendingOps" "alarm" "(J)J"
  expectCall "getlogin" (mkTail (ccall "getlogin")
      [rwArg] ["addr"] [])
    "PosixPendingOps" "getlogin" "()Lghcjvm/rts/Addr;"
  -- (-) wrong convention / safety / function flag refuse.
  expectLeft "sigpending-capi" (mkTail (fs "capi" "unsafe" "sigpending" True)
    [pArg, rwArg] ["int32"] [pBind])
  expectLeft "alarm-safe" (mkTail (fs "ccall" "safe" "alarm" True)
    [wArg, rwArg] ["word32"] [wBind])
  expectLeft "getlogin-nonfunction" (mkTail (fs "ccall" "unsafe" "getlogin" False)
    [rwArg] ["addr"] [])
  -- (-) malformed result reps refuse.
  expectLeft "sigpending-word32-result" (mkTail (ccall "sigpending")
    [pArg, rwArg] ["word32"] [pBind])
  expectLeft "alarm-int32-result" (mkTail (ccall "alarm")
    [wArg, rwArg] ["int32"] [wBind])
  expectLeft "getlogin-lifted-result" (mkTail (ccall "getlogin")
    [rwArg] ["lifted"] [])
  -- (-) malformed argument reps / arity / state token refuse.
  expectLeft "alarm-int64-lane" (mkTail (ccall "alarm")
    [wArg, rwArg] ["word32"] [b "w" ["int64"] 4])
  expectLeft "sigpending-missing-token" (mkTail (ccall "sigpending")
    [pArg] ["int32"] [pBind])
  expectLeft "sigpending-extra-arg" (mkTail (ccall "sigpending")
    [pArg, wArg, rwArg] ["int32"] [pBind, wBind])
  expectLeft "getlogin-extra-arg" (mkTail (ccall "getlogin")
    [pArg, rwArg] ["addr"] [pBind])
  expectLeft "alarm-no-token" (mkTail (ccall "alarm")
    [wArg] ["word32"] [wBind])
  putStrLn "JvmProductionSigpend60Check: ok"
