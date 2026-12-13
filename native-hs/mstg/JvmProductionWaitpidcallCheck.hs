-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the 'foreignWaitPid' static foreign call
-- (slot waitpidcall, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @ccall unsafe "waitpid"@ (pinned shape
--   @(int32, addr, int32, void#) -> int32@ from
--   @GHC.Internal.System.Posix.Internals.c_waitpid@) was refused
--   as an unsupported foreign op in the production kernel.
-- * Positive: the exact shape emits the approved
--   @PosixPidOps.waitpid (JLghcjvm/rts/Addr;J)I@ leg (owner and
--   descriptor in the produced class bytes): pid and options on
--   the long lane, the caller's status cell as @Addr@, pid back
--   on the int lane.
-- * Negative: malformed state token, wrong result signature,
--   missing trailing token, missing status-cell argument, the
--   safe/capi twins, and malformed fork calls refuse fail-closed.
--   The exact foreign fork shape reaches only the target's ENOSYS leg.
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
unitName = "main"; moduleName = "WaitpidcallCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, aId, fId, oId :: MstgIdent
sId = loc "s" 3; aId = loc "a" 1; fId = loc "f" 6; oId = loc "o" 7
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
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt 1)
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
stBind, fBind, oBind, aBind :: MstgBinder
stBind = b "s" ["void"] 3
fBind = b "f" ["int32"] 6
oBind = b "o" ["int32"] 7
aBind = b "a" ["addr"] 1
zero32 :: MstgArg
zero32 = MLitArg (NumberLit "int32" "0")
waitArgs :: [MstgArg]
waitArgs = [MVarArg fId, MVarArg aId, MVarArg oId, MVarArg sId]
waitBinds :: [MstgBinder]
waitBinds = [fBind, aBind, oBind, stBind]
waitpidM :: MstgModule
waitpidM = mkMod (fs "ccall" "unsafe" "waitpid") waitArgs
  ["int32"] waitBinds "int32" "x"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of the leg.
  expectCall "waitpid" waitpidM
    ["ghcjvm/rts/PosixPidOps", "waitpid", "(JLghcjvm/rts/Addr;J)I"]
  -- (-) malformed state: an int32 literal where the token belongs.
  expectLeft "state-not-token" (mkMod (fs "ccall" "unsafe" "waitpid")
    [MVarArg fId, MVarArg aId, MVarArg oId, zero32]
    ["int32"] waitBinds "int32" "x")
  -- (-) wrong signature: word64 result where int32 pid is declared.
  expectLeft "wrong-result" (mkMod (fs "ccall" "unsafe" "waitpid") waitArgs
    ["word64"] waitBinds "word64" "x")
  -- (-) missing trailing state token.
  expectLeft "missing-token" (mkMod (fs "ccall" "unsafe" "waitpid")
    [MVarArg fId, MVarArg aId, MVarArg oId]
    ["int32"] waitBinds "int32" "x")
  -- (-) missing status-cell argument (the 2-arg status-only shape
  -- stays refused: it would return the status word, not the pid).
  expectLeft "missing-status" (mkMod (fs "ccall" "unsafe" "waitpid")
    [MVarArg fId, MVarArg oId, MVarArg sId]
    ["int32"] [fBind, oBind, stBind] "int32" "x")
  -- (-) Safe and capi twins stay refused.
  expectLeft "safe-waitpid" (mkMod (fs "ccall" "safe" "waitpid") waitArgs
    ["int32"] waitBinds "int32" "x")
  expectLeft "capi-waitpid" (mkMod (fs "capi" "unsafe" "waitpid") waitArgs
    ["int32"] waitBinds "int32" "x")
  -- The boot contract includes an unavailable-syscall response for fork.
  -- PosixForkStatusCheck verifies -1 and ENOSYS. It must never route to
  -- waitpid or to the Haskell thread primitive.
  let forkM = mkMod (fs "ccall" "unsafe" "fork")
        [MVarArg sId] ["int32"] [stBind] "int32" "x"
  expectCall "fork-unavailable" forkM ["ghcjvm/rts/PosixPidOps", "fork", "()I"]
  case runMod forkM of
    Right prog | not (any (`hasUtf8` prog) ["waitpid", "ghcjvm/rts/ForkOps"]) -> pure ()
    _ -> failCheck "foreign fork misrouted"
  expectLeft "fork-extra-args" (mkMod (fs "ccall" "unsafe" "fork")
    waitArgs ["int32"] waitBinds "int32" "x")
  putStrLn "JvmProductionWaitpidcallCheck: ok"
