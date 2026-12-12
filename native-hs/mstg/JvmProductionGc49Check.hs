-- SPDX-License-Identifier: Apache-2.0
-- | Behavioral triad for the @System.Mem@ GC foreign calls (slot
-- gc49, Goal 0037), through the public emitter only
-- ('lowerProductionArchive'):
--
-- * Regression: @ccall safe performGC|performMajorGC|
--   performBlockingMajorGC(void#) -> []@ (the pinned corpus shape
--   in @GHC.Internal.System.Mem@) was refused as an unsupported
--   foreign call; an advisory-only leg would also be wrong here,
--   since it never runs the owed semantic pass.
-- * Positive: each exact label emits the yield-boundary transfer
--   (@clearResultBank@, @ContinueResume.frame@ installed before
--   @Weak.performGc(Fiber)I@), for the corpus @void#@ global and
--   a formal void token.
-- * Negative: unsafe\\\\/interruptible twins, @capi@, non-function,
--   missing\\\\/non-token state, extra operand, non-void result
--   and the @performGC_@ boxed alias all refuse fail-closed.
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
unitName = "main"; moduleName = "Gc49Check"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "(##)" Nothing Nothing
voidG :: MstgIdent
voidG = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
sId, aId :: MstgIdent
sId = loc "s" 3; aId = loc "a" 1
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> String -> Bool -> MstgOp
fs conv safety label isFn = MForeignStatic conv safety label isFn
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9) (MMultiAlt 0)
      [MstgAlt (MDataAlt soloCon) [] (MVar aId)]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep "lifted"]) Nothing)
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
stBind, aBind :: MstgBinder
stBind = b "s" ["void"] 3
aBind = b "a" ["addr"] 1
voidArg :: MstgArg
voidArg = MVarArg voidG
gcOp :: String -> String -> String -> Bool -> MstgOp
gcOp = fs
gcNeedles :: [String]
gcNeedles =
  [ "clearResultBank", "ghcjvm/rts/ContinueResume", "frame"
  , "()Lghcjvm/rts/Info;", "ghcjvm/rts/Weak", "performGc"
  , "(Lghcjvm/rts/Fiber;)I" ]
corpus :: String -> MstgModule
corpus label = mkMod (gcOp "ccall" "safe" label True) [voidArg] [] [aBind]
main :: IO ()
main = do
  -- (+) regression/corpus: the exact pinned shape per label.
  expectCall "performGC" (corpus "performGC") gcNeedles
  expectCall "performMajorGC" (corpus "performMajorGC") gcNeedles
  expectCall "performBlockingMajorGC"
    (corpus "performBlockingMajorGC") gcNeedles
  -- (+) formal void token in the state position.
  expectCall "formal-token"
    (mkMod (gcOp "ccall" "safe" "performGC" True)
      [MVarArg sId] [] [aBind, stBind]) gcNeedles
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "unsafe-twin"
    (mkMod (gcOp "ccall" "unsafe" "performGC" True) [voidArg] [] [aBind])
  expectLeft "interruptible"
    (mkMod (gcOp "ccall" "interruptible" "performMajorGC" True)
      [voidArg] [] [aBind])
  expectLeft "capi-spelling"
    (mkMod (gcOp "capi" "safe" "performBlockingMajorGC" True)
      [voidArg] [] [aBind])
  expectLeft "non-function"
    (mkMod (gcOp "ccall" "safe" "performGC" False) [voidArg] [] [aBind])
  expectLeft "missing-token"
    (mkMod (gcOp "ccall" "safe" "performGC" True) [] [] [aBind])
  expectLeft "non-token-state"
    (mkMod (gcOp "ccall" "safe" "performGC" True) [MVarArg aId] [] [aBind])
  expectLeft "extra-operand"
    (mkMod (gcOp "ccall" "safe" "performGC" True)
      [voidArg, voidArg] [] [aBind])
  expectLeft "wrong-result"
    (mkMod (gcOp "ccall" "safe" "performGC" True)
      [voidArg] ["int32"] [aBind])
  -- (-) the boxed performGC_ alias is outside this family.
  expectLeft "performGC_-alias"
    (mkMod (gcOp "ccall" "safe" "performGC_" True) [voidArg] [] [aBind])
  putStrLn "JvmProductionGc49Check: ok"
