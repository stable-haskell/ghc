-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for terminal foreign shutdown (slot ffiends,
-- Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @ccall safe shutdownHaskellAndExit@ was refused as
--   an unsupported multi scrutinee in the pinned probe
--   (@GHC.Internal.TopHandler.$wexitHelper@ FAIL 13).
-- * Positive: @shutdownHaskellAndExit@ \/ @shutdownHaskellAndSignal@
--   (@[int32,int32,void#] -> []@, incl. the literal @255@ code lane)
--   emit @RuntimeExitOps.shutdownAndExit@ \/ @shutdownAndSignal@
--   @(Lghcjvm/rts/Fiber;JJ)I@ in the class bytes; the RTS leg
--   publishes the scheduler exit request, no process exit here.
-- * Negative: wrong conv\/safety, non-empty result reps, short
--   arity, non-token state, and wrong int32 lanes refuse
--   fail-closed; labels outside the family stay refused.
--
-- The helper is wired into @primTransfer@ by the integrator,
-- including the terminal-transfer exemption at the @MOp@
-- callsites; this check exercises the integrated public path.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionFfiendsShutdownCheck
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
unitName = "main"; moduleName = "FfiendsShutdownCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
voidCon, unitTy :: MstgIdent
voidCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing
unitTy = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing
codeId, fastId :: MstgIdent
codeId = loc "code" 0; fastId = loc "fast" 1
rwId :: MstgIdent
rwId = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
v :: MstgIdent -> MstgArg
v = MVarArg
rwA :: MstgArg
rwA = v rwId
stdFormals :: [MstgBinder]
stdFormals = [b "code" ["int32"] 0, b "fast" ["int32"] 1]
stdArgs :: [MstgArg]
stdArgs = [v codeId, v fastId, rwA]
-- | @entry code fast -> case shutdown code fast realWorld# of (##) -> 41@,
-- the pinned multi-scrutinee shape of @$wexitHelper@.
mkMod :: String -> String -> String -> Bool -> [MstgArg] -> [MstgRep] -> [MstgBinder] -> MstgModule
mkMod conv safety label isFn args resReps formals = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [MstgDataCon voidCon unitTy 1 0 (UnboxedLayout "tuple")]
  , mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MForeignStatic conv safety label isFn) args resReps Nothing
    body = MCase scrut (b "ds" [] 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt voidCon) [] (MLit (NumberLit "int" "41"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] formals body
        (Just [MstgRep "int"]) Nothing)
run :: MstgModule -> Either String ProductionProgram
run m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCall :: String -> MstgModule -> [String] -> IO ()
expectCall label m needles = case run m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectRefuse :: String -> MstgModule -> String -> IO ()
expectRefuse label m needle = case run m of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
exitLabel, signalLabel :: String
exitLabel = "shutdownHaskellAndExit"; signalLabel = "shutdownHaskellAndSignal"
desc :: String
desc = "(Lghcjvm/rts/Fiber;JJ)I"
good :: String -> MstgModule
good label = mkMod "ccall" "safe" label True stdArgs [] stdFormals
main :: IO ()
main = do
  -- (+) regression/positive: exit, signal, and literal-255 code lane.
  expectCall "shutdown-exit" (good exitLabel)
    ["ghcjvm/rts/RuntimeExitOps", "shutdownAndExit", desc]
  expectCall "shutdown-signal" (good signalLabel)
    ["ghcjvm/rts/RuntimeExitOps", "shutdownAndSignal", desc]
  expectCall "shutdown-exit-lit255"
    (mkMod "ccall" "safe" exitLabel True
      [MLitArg (NumberLit "int32" "255"), v fastId, rwA] [] stdFormals)
    ["shutdownAndExit", desc]
  -- (-) malformed in-family shapes refuse in the shutdown helper.
  expectRefuse "unsafe"
    (mkMod "ccall" "unsafe" exitLabel True stdArgs [] stdFormals)
    "foreign-shutdown"
  expectRefuse "capi"
    (mkMod "capi" "safe" signalLabel True stdArgs [] stdFormals)
    "foreign-shutdown"
  expectRefuse "not-function"
    (mkMod "ccall" "safe" exitLabel False stdArgs [] stdFormals)
    "foreign-shutdown"
  expectRefuse "result-reps"
    (mkMod "ccall" "safe" exitLabel True stdArgs [MstgRep "int32"] stdFormals)
    "primop result reps"
  expectRefuse "arity-2"
    (mkMod "ccall" "safe" exitLabel True [v codeId, rwA] [] stdFormals)
    "foreign-shutdown"
  expectRefuse "nontoken-state"
    (mkMod "ccall" "safe" exitLabel True [v codeId, v fastId, v codeId] [] stdFormals)
    "foreign-shutdown"
  expectRefuse "wide-code-lane"
    (mkMod "ccall" "safe" exitLabel True stdArgs []
      [b "code" ["int64"] 0, b "fast" ["int32"] 1])
    "foreign-shutdown"
  expectRefuse "wide-literal-lane"
    (mkMod "ccall" "safe" exitLabel True
      [MLitArg (NumberLit "int64" "255"), v fastId, rwA] [] stdFormals)
    "foreign-shutdown"
  -- (-) outside the family stays refused, never the shutdown leg.
  expectRefuse "outside-label"
    (mkMod "ccall" "safe" "exit" True stdArgs [] stdFormals) ""
  putStrLn "JvmProductionFfiendsShutdownCheck: ok"
