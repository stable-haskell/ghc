-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the @foreignIpe@ static foreign call
-- (slot ipeforeign, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @ccall safe static lookupIPE(addr, addr, void#)
--   -> word8@ was refused as an unsupported foreign call or
--   signature in the production kernel (probe22:24,
--   @GHC.Internal.InfoProv.Types.$wlookupIPE@).
-- * Positive: the exact pinned shape emits the narrow
--   @IpeOps.lookupWord8 @(Addr,Addr)I@ leg in the produced class
--   bytes (boolean hit\/miss status on the int lane, widened to
--   the word lane by the lane dispatch).
-- * Negative: unsafe\/interruptible twins, capi and primcall
--   spellings, non-function shape, wrong result reps, missing
--   operand, extra operand, missing or malformed state token,
--   and a word-lane key refuse fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'foreignIpe' in 'lowerRtsCall' dispatch in
-- 'JvmProductionLower' (not run this wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionLowerIpeForeignCheck.hs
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
unitName = "main"; moduleName = "IpeForeignCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
kId, oId, sId, wId :: MstgIdent
kId = loc "ww" 1; oId = loc "p" 2; sId = loc "s" 3; wId = loc "w" 4
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt soloCon) (map (\r -> b "x" [r] 4) resReps) (MVar (loc "x" 4))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep "word8"]) Nothing)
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
stBind, kBind, oBind, wBind :: MstgBinder
stBind = b "s" ["void"] 3
kBind = b "ww" ["addr"] 1
oBind = b "p" ["addr"] 2
wBind = b "w" ["word8"] 4
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFn = MForeignStatic conv safety label isFn
goodOp :: MstgOp
goodOp = fs "ccall" "safe" "lookupIPE" True
goodArgs :: [MstgArg]
goodArgs = [MVarArg kId, MVarArg oId, MVarArg sId]
stdBinds :: [MstgBinder]
stdBinds = [kBind, oBind, stBind]
mod1 :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mod1 = mkMod
main :: IO ()
main = do
  -- (+) regression/positive: exact pinned shape emits the narrow leg.
  expectCall "lookupIPE-pinned" (mod1 goodOp goodArgs ["word8"] stdBinds)
    ["ghcjvm/rts/IpeOps", "lookupWord8", "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
  -- (+) boundary: key and out buffer may be the same addr variable.
  expectCall "lookupIPE-same-addr"
    (mod1 goodOp [MVarArg kId, MVarArg kId, MVarArg sId] ["word8"] [kBind, stBind])
    ["ghcjvm/rts/IpeOps", "lookupWord8", "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)I"]
  -- (-) safety and spelling twins refuse fail-closed.
  expectLeft "unsafe-twin" (mod1 (fs "ccall" "unsafe" "lookupIPE" True)
    goodArgs ["word8"] stdBinds)
  expectLeft "interruptible-twin" (mod1 (fs "ccall" "interruptible" "lookupIPE" True)
    goodArgs ["word8"] stdBinds)
  expectLeft "capi-twin" (mod1 (fs "capi" "safe" "lookupIPE" True)
    goodArgs ["word8"] stdBinds)
  expectLeft "primcall-spelling" (mod1 (fs "primcall" "safe" "lookupIPE" True)
    goodArgs ["word8"] stdBinds)
  expectLeft "non-function" (mod1 (fs "ccall" "safe" "lookupIPE" False)
    goodArgs ["word8"] stdBinds)
  expectLeft "wrong-label" (mod1 (fs "ccall" "safe" "lookupIPE2" True)
    goodArgs ["word8"] stdBinds)
  -- (-) wrong result signature refuses fail-closed.
  expectLeft "result-int32" (mod1 goodOp goodArgs ["int32"] stdBinds)
  expectLeft "result-word" (mod1 goodOp goodArgs ["word"] stdBinds)
  expectLeft "result-void" (mod1 goodOp goodArgs [] stdBinds)
  -- (-) arity and operand lanes refuse fail-closed.
  expectLeft "missing-operand" (mod1 goodOp [MVarArg kId, MVarArg sId]
    ["word8"] stdBinds)
  expectLeft "extra-operand" (mod1 goodOp
    [MVarArg kId, MVarArg oId, MVarArg oId, MVarArg sId] ["word8"] stdBinds)
  expectLeft "word-key" (mod1 goodOp [MVarArg wId, MVarArg oId, MVarArg sId]
    ["word8"] [wBind, oBind, stBind])
  -- (-) missing or malformed trailing state token refuses fail-closed.
  expectLeft "missing-token" (mod1 goodOp [MVarArg kId, MVarArg oId]
    ["word8"] stdBinds)
  expectLeft "word-token" (mod1 goodOp
    [MVarArg kId, MVarArg oId, MLitArg (NumberLit "word64" "0")] ["word8"] stdBinds)
  putStrLn "JvmProductionLowerIpeForeignCheck: ok"
