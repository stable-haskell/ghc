-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the unix priority static foreign calls
-- (slot prio57, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @getpriority@/@setpriority@/@nice@ were refused as
--   unsupported foreign ops in the production kernel.
-- * Positive: exact @MForeignStatic "ccall" "unsafe" label True@
--   shapes emit the approved @PosixPriorityOps@ legs (owner and
--   descriptor in the produced class bytes): @(II)I@, @(III)I@,
--   @(I)I@ with the exact int32 lanes.
-- * Negative: malformed state token, wrong result signature,
--   missing/extra arguments, safe twin, and an unrelated setter
--   label refuse fail-closed.
--
-- Lowering only: this check never executes generated code, so the
-- host priority is never changed.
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
unitName = "main"; moduleName = "Prio57Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, pId, aId :: MstgIdent
sId = loc "s" 3; pId = loc "p" 5; aId = loc "a" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> MstgOp
fs safety label = MForeignStatic "ccall" safety label True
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
      [MstgAlt (MDataAlt (if null resReps then soloCon { miName = "(##)" } else soloCon)) (map (\r -> b "x" [r] 4) resReps) altBody]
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
stBind, pBind, aBind :: MstgBinder
stBind = b "s" ["void"] 3
pBind = b "p" ["int32"] 5
aBind = b "a" ["lifted"] 1
zero32 :: MstgArg
zero32 = MLitArg (NumberLit "int32" "0")
owner :: String
owner = "ghcjvm/rts/PosixPriorityOps"
getprio, setprio, niceCall :: MstgModule
getprio = mkMod (fs "unsafe" "getpriority")
  [MVarArg pId, zero32, MVarArg sId]
  ["int32"] [pBind, stBind] "int32" "x"
setprio = mkMod (fs "unsafe" "setpriority")
  [MVarArg pId, zero32, zero32, MVarArg sId]
  ["int32"] [pBind, stBind] "int32" "x"
niceCall = mkMod (fs "unsafe" "nice") [zero32, MVarArg sId]
  ["int32"] [aBind, stBind] "int32" "x"
main :: IO ()
main = do
  -- (+) regression/positive: owner and exact descriptor of each leg.
  expectCall "getpriority" getprio [owner, "getpriority", "(II)I"]
  expectCall "setpriority" setprio [owner, "setpriority", "(III)I"]
  expectCall "nice" niceCall [owner, "nice", "(I)I"]
  -- (-) malformed state: a word formal where the void token belongs.
  expectLeft "state-not-token" (mkMod (fs "unsafe" "nice")
    [zero32, MLitArg (NumberLit "word32" "0")] ["int32"] [aBind, stBind] "int32" "x")
  -- (-) wrong result: word32 where int32 CInt is declared.
  expectLeft "wrong-result" (mkMod (fs "unsafe" "getpriority")
    [MVarArg pId, zero32, MVarArg sId] ["word32"] [pBind, stBind] "word32" "x")
  -- (-) wrong result lane: int64 where int32 is declared for nice.
  expectLeft "wrong-result-nice" (mkMod (fs "unsafe" "nice")
    [zero32, MVarArg sId] ["int64"] [aBind, stBind] "int64" "x")
  -- (-) missing argument: getpriority with token only.
  expectLeft "missing-args" (mkMod (fs "unsafe" "getpriority")
    [MVarArg sId] ["int32"] [aBind, stBind] "int32" "x")
  -- (-) missing trailing state token on setpriority.
  expectLeft "missing-token" (mkMod (fs "unsafe" "setpriority")
    [zero32, zero32, zero32] ["int32"] [aBind, stBind] "int32" "x")
  -- (-) extra argument beyond the pinned ternary shape.
  expectLeft "extra-arg" (mkMod (fs "unsafe" "setpriority")
    [zero32, zero32, zero32, zero32, MVarArg sId]
    ["int32"] [aBind, stBind] "int32" "x")
  -- (-) safe twin and unrelated setter label stay refused (narrow family).
  expectLeft "safe-twin" (mkMod (fs "safe" "getpriority")
    [MVarArg pId, zero32, MVarArg sId] ["int32"] [pBind, stBind] "int32" "x")
  expectLeft "setter-label" (mkMod (fs "unsafe" "setuid")
    [zero32, MVarArg sId] ["int32"] [aBind, stBind] "int32" "x")
  putStrLn "JvmProductionPrio57Check: ok"
