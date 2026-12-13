-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the terminal-control static foreign calls
-- (slot tty58, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @tcgetpgrp@/@tcsetpgrp@ (@ccall unsafe@) and the
--   @tcflow@/@tcflush@/@tcsendbreak@ (@capi unsafe@ ZC0/ZC1/ZC3
--   wrappers) were refused as unsupported foreign ops.
-- * Positive: exact @MForeignStatic@ shapes emit the approved
--   @PosixTerminalControlOps@ legs (owner and descriptor in the
--   produced class bytes).
-- * Negative: malformed state token, wrong result signature,
--   missing argument, safe twin, and the cross-convention twin
--   (@capi@ tcgetpgrp) refuse fail-closed.
--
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
unitName = "main"; moduleName = "Tty58Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, fId, aId :: MstgIdent
sId = loc "s" 3; fId = loc "fd" 5; aId = loc "a" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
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
      [MstgAlt (MDataAlt soloCon) (map (\r -> b "x" [r] 4) resReps) altBody]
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
stBind, fBind :: MstgBinder
stBind = b "s" ["void"] 3
fBind = b "fd" ["int32"] 5
zero32 :: MstgArg
zero32 = MLitArg (NumberLit "int32" "0")
owner :: String
owner = "ghcjvm/rts/PosixTerminalControlOps"
tcflowL, tcflushL, tcsendbreakL :: String
tcflowL = "ghczuwrapperZC0ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCtcflow"
tcflushL = "ghczuwrapperZC1ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCtcflush"
tcsendbreakL = "ghczuwrapperZC3ZCunixzm2zi8zi8zi0ZCSystemziPosixziTerminalziCommonZCtcsendbreak"
oneArg, twoArg :: String -> String -> MstgModule
oneArg conv label = mkMod (fs conv "unsafe" label) [MVarArg fId, MVarArg sId]
  ["int32"] [fBind, stBind] "int32" "x"
twoArg conv label = mkMod (fs conv "unsafe" label) [MVarArg fId, zero32, MVarArg sId]
  ["int32"] [fBind, stBind] "int32" "x"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of each leg.
  expectCall "tcgetpgrp" (oneArg "ccall" "tcgetpgrp") [owner, "tcgetpgrp", "(I)I"]
  expectCall "tcsetpgrp" (twoArg "ccall" "tcsetpgrp") [owner, "tcsetpgrp", "(II)I"]
  expectCall "tcflow" (twoArg "capi" tcflowL) [owner, "tcflow", "(II)I"]
  expectCall "tcflush" (twoArg "capi" tcflushL) [owner, "tcflush", "(II)I"]
  expectCall "tcsendbreak" (twoArg "capi" tcsendbreakL) [owner, "tcsendbreak", "(II)I"]
  -- (-) malformed state: a word formal where the void token belongs.
  expectLeft "state-not-token" (mkMod (fs "capi" "unsafe" tcflowL)
    [MVarArg fId, zero32, MLitArg (NumberLit "int32" "0")] ["int32"] [fBind, stBind] "int32" "x")
  -- (-) wrong result: word32 where int32 is declared.
  expectLeft "wrong-result" (mkMod (fs "ccall" "unsafe" "tcgetpgrp")
    [MVarArg fId, MVarArg sId] ["word32"] [fBind, stBind] "word32" "x")
  -- (-) missing fd argument on tcgetpgrp (token only).
  expectLeft "missing-fd" (mkMod (fs "ccall" "unsafe" "tcgetpgrp")
    [MVarArg sId] ["int32"] [fBind, stBind] "int32" "x")
  -- (-) missing queue/duration argument on tcflush.
  expectLeft "missing-arg" (mkMod (fs "capi" "unsafe" tcflushL)
    [MVarArg fId, MVarArg sId] ["int32"] [fBind, stBind] "int32" "x")
  -- (-) safe twin and cross-convention twin stay refused.
  expectLeft "safe-twin" (mkMod (fs "ccall" "safe" "tcgetpgrp")
    [MVarArg fId, MVarArg sId] ["int32"] [fBind, stBind] "int32" "x")
  expectLeft "capi-twin" (mkMod (fs "capi" "unsafe" "tcgetpgrp")
    [MVarArg fId, MVarArg sId] ["int32"] [fBind, stBind] "int32" "x")
  expectLeft "plain-capi" (mkMod (fs "capi" "unsafe" "tcflow")
    [MVarArg fId, zero32, MVarArg sId] ["int32"] [fBind, stBind] "int32" "x")
  putStrLn "JvmProductionTty58Check: ok"
