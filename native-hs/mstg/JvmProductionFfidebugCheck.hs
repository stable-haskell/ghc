-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the 'foreignDebug' static foreign calls
-- (slot ffidebug, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @errorBelch2@, @debugBelch2@ and @setProgArgv@
--   were refused as unsupported foreign ops in the production
--   kernel.
-- * Positive: exact @MForeignStatic "ccall" "unsafe" label True@
--   shapes emit the approved RTS legs (owner and descriptor in
--   the produced class bytes).
-- * Negative: malformed state token, wrong result signature,
--   missing trailing token, safe twin, and the labels with no
--   expressible direct leg (@debugLn@, @getProgArgv@,
--   @flushEventLog@, @getNumberOfProcessors@) refuse
--   fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'foreignDebug' dispatch in 'JvmProductionLower' (not run
-- this wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionFfidebugCheck.hs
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
unitName = "main"; moduleName = "FfidebugCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, aId, fId :: MstgIdent
sId = loc "s" 3; aId = loc "a" 1; fId = loc "f" 6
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
stBind, fBind, aBind :: MstgBinder
stBind = b "s" ["void"] 3
fBind = b "f" ["int32"] 6
aBind = b "a" ["addr"] 1
zero64 :: MstgArg
zero64 = MLitArg (NumberLit "word64" "0")
belchDesc :: String
belchDesc = "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)V"
errorBelchM, debugBelchM, setArgvM :: MstgModule
errorBelchM = mkMod (fs "ccall" "unsafe" "errorBelch2")
  [MVarArg aId, MVarArg aId, MVarArg sId] [] [aBind, stBind] "lifted" "a"
debugBelchM = mkMod (fs "ccall" "unsafe" "debugBelch2")
  [MVarArg aId, MVarArg aId, MVarArg sId] [] [aBind, stBind] "lifted" "a"
setArgvM = mkMod (fs "ccall" "unsafe" "setProgArgv")
  [MVarArg fId, MVarArg aId, MVarArg sId] []
  [fBind, aBind, stBind] "lifted" "a"
main :: IO ()
main = do
  -- (+) regression/positive: owner and descriptor of each leg.
  expectCall "errorBelch2" errorBelchM
    ["ghcjvm/rts/ErrorBelchOps", "errorBelch2", belchDesc]
  expectCall "debugBelch2" debugBelchM
    ["ghcjvm/rts/ErrorBelchOps", "debugBelch2", belchDesc]
  expectCall "setProgArgv" setArgvM
    ["ghcjvm/rts/ProgramArgv", "setProgArgv", "(JLjava/lang/Object;)V"]
  -- (-) malformed state: a word literal where the void token belongs.
  expectLeft "state-not-token" (mkMod (fs "ccall" "unsafe" "errorBelch2")
    [MVarArg aId, MVarArg aId, zero64] [] [aBind, stBind] "lifted" "a")
  -- (-) wrong signature: a declared addr result where void is required.
  expectLeft "wrong-result" (mkMod (fs "ccall" "unsafe" "errorBelch2")
    [MVarArg aId, MVarArg aId, MVarArg sId] ["addr"]
    [aBind, stBind] "addr" "x")
  -- (-) missing trailing state token.
  expectLeft "missing-token" (mkMod (fs "ccall" "unsafe" "setProgArgv")
    [MVarArg fId, MVarArg aId] [] [fBind, aBind, stBind] "lifted" "a")
  -- (-) safe belch twin and the labels with no direct leg stay refused.
  expectLeft "safe-belch" (mkMod (fs "ccall" "safe" "errorBelch2")
    [MVarArg aId, MVarArg aId, MVarArg sId] [] [aBind, stBind] "lifted" "a")
  expectLeft "debugLn-no-leg" (mkMod (fs "ccall" "unsafe" "debugLn")
    [MVarArg aId, MVarArg sId] [] [aBind, stBind] "lifted" "a")
  expectLeft "getProgArgv-no-leg" (mkMod (fs "ccall" "unsafe" "getProgArgv")
    [MVarArg aId, MVarArg aId, MVarArg sId] [] [aBind, stBind] "lifted" "a")
  expectLeft "flushEventLog-no-leg" (mkMod (fs "ccall" "safe" "flushEventLog")
    [MVarArg aId, MVarArg sId] [] [aBind, stBind] "lifted" "a")
  expectLeft "processors-wrong-safety" (mkMod (fs "ccall" "safe" "getNumberOfProcessors")
    [MVarArg sId] ["word32"] [stBind] "lifted" "a")
  putStrLn "JvmProductionFfidebugCheck: ok"
