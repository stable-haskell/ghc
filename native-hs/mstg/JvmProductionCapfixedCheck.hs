-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the fixed-count @setNumCapabilities@ foreign
-- call (slot capfixed, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: probe28 row 114 refused the exact pinned shape as
--   @unsupported foreign call or signature ("ccall","safe",
--   "setNumCapabilities",[])@ in @GHC.Internal.Conc.Sync@.
-- * Positive: the exact @ccall safe static@ shape
--   @[word32, void#] -> []@ emits the validated
--   @ThreadObserveOps.setNumCapabilities(Fiber,long)void@ leg in
--   both multi-scrutinee and tail position, for a word32 variable
--   and a word32 literal operand.
-- * Negative: unsafe\/interruptible twins, non-function target,
--   wrong result reps, missing operand, missing state token and
--   int32 lanes\/literals refuse fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'foreignCaps' in the 'lowerRtsCall' table in
-- 'JvmProductionLower' (not run this wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionCapfixedCheck.hs (from native-hs/mstg's parent paths
-- as configured for the sibling checks).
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
unitName = "main"; moduleName = "CapfixedCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, wId :: MstgIdent
sId = loc "s" 3; wId = loc "w" 5
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> Bool -> String -> MstgOp
fs safety isFn label = MForeignStatic "ccall" safety label isFn
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt soloCon) [] (MLit (NumberLit "int" "17"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"]
        (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep "int"]) Nothing)
tailMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
tailMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"]
        (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs
        (MOp op args (map MstgRep resReps) Nothing)
        (Just (map MstgRep entryResReps)) Nothing)
    entryResReps = resReps
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd)
    (prodClasses prog)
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
stB, wB, iB :: MstgBinder
stB = b "s" ["void"] 3; wB = b "w" ["word32"] 5; iB = b "w" ["int32"] 5
goodArgs :: [MstgArg]
goodArgs = [MVarArg wId, MVarArg sId]
legNeedles :: [String]
legNeedles = [ "ghcjvm/rts/ThreadObserveOps", "setNumCapabilities"
             , "(Lghcjvm/rts/Fiber;J)V" ]
main :: IO ()
main = do
  -- (+) regression/positive: exact leg, multi and tail, var and lit.
  expectCall "multi-var"
    (mkMod (fs "safe" True "setNumCapabilities") goodArgs [] [wB, stB])
    legNeedles
  expectCall "tail-var"
    (tailMod (fs "safe" True "setNumCapabilities") goodArgs [] [wB, stB])
    legNeedles
  expectCall "multi-lit"
    (mkMod (fs "safe" True "setNumCapabilities")
      [MLitArg (NumberLit "word32" "2"), MVarArg sId] [] [stB])
    legNeedles
  -- (-) malformed shapes refuse fail-closed.
  expectLeft "unsafe-twin"
    (mkMod (fs "unsafe" True "setNumCapabilities") goodArgs [] [wB, stB])
  expectLeft "interruptible-twin"
    (tailMod (fs "interruptible" True "setNumCapabilities") goodArgs []
      [wB, stB])
  expectLeft "non-function"
    (mkMod (fs "safe" False "setNumCapabilities") goodArgs [] [wB, stB])
  expectLeft "wrong-result"
    (mkMod (fs "safe" True "setNumCapabilities") goodArgs ["word32"]
      [wB, stB])
  expectLeft "missing-operand"
    (mkMod (fs "safe" True "setNumCapabilities") [MVarArg sId] []
      [wB, stB])
  expectLeft "missing-token"
    (mkMod (fs "safe" True "setNumCapabilities") [MVarArg wId] [] [wB, stB])
  expectLeft "int32-variable-lane"
    (mkMod (fs "safe" True "setNumCapabilities") goodArgs [] [iB, stB])
  expectLeft "int32-literal"
    (mkMod (fs "safe" True "setNumCapabilities")
      [MLitArg (NumberLit "int32" "2"), MVarArg sId] [] [stB])
  putStrLn "JvmProductionCapfixedCheck: ok"
