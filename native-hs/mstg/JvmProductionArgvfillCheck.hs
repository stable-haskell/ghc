-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the terminal @getProgArgv@ foreign call
-- (slot argvfill, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: exact @ccall unsafe static getProgArgv@ was refused
--   (\"unsupported foreign call or signature\") in the production
--   kernel (probe22: getProgName2 \/ getArgs2 shapes).
-- * Positive: exact @[addr, addr, State#] -> []@ emits the
--   scheduler-holder RTS leg (owner, method and descriptor in the
--   produced class bytes).
-- * Negative: safe twins, wrong conv, non-function, wrong result
--   reps, missing\/word state token, non-addr\/literal carriers,
--   wrong arity and the @getFullProgArgv@ sibling label all refuse
--   fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'lowerGetProgArgv' dispatch at @MOp@ in 'JvmProductionLower'
-- (not run this wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionArgvfillCheck.hs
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
unitName = "main"; moduleName = "ArgvfillCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
sId, aId, uId :: MstgIdent
sId = loc "s" 3; aId = loc "a" 1; uId = loc "u" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
fs :: String -> String -> String -> MstgOp
fs conv safety label = MForeignStatic conv safety label True
mkMod :: MstgOp -> [MstgArg] -> [String] -> [MstgBinder] -> MstgModule
mkMod op args resReps entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp op args (map MstgRep resReps) Nothing
    caseBody = MCase scrut (b "ds" resReps 9)
      (MMultiAlt (fromIntegral (length resReps)))
      [MstgAlt (MDataAlt soloCon) (map (\r -> b "x" [r] 4) resReps)
         (MLit (NumberLit "int" "17"))]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep "int"]) Nothing)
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
stBind, aBind, uBind :: MstgBinder
stBind = b "s" ["void"] 3
aBind = b "a" ["addr"] 1
uBind = b "u" ["addr"] 2
liftedBind :: MstgBinder
liftedBind = b "a" ["lifted"] 1
goodArgs :: [MstgArg]
goodArgs = [MVarArg aId, MVarArg uId, MVarArg sId]
goodBinds :: [MstgBinder]
goodBinds = [aBind, uBind, stBind]
mod1 :: String -> String -> [MstgArg] -> [String] -> [MstgBinder]
     -> MstgModule
mod1 safety label args resReps binds =
  mkMod (fs "ccall" safety label) args resReps binds
main :: IO ()
main = do
  -- (+) regression/positive: scheduler-holder fill leg, FAULT dispatch.
  expectCall "getProgArgv"
    (mod1 "unsafe" "getProgArgv" goodArgs [] goodBinds)
    [ "ghcjvm/rts/ProgramArgv", "fillArgvForFiber"
    , "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I" ]
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "getProgArgv-safe-twin"
    (mod1 "safe" "getProgArgv" goodArgs [] goodBinds)
  expectLeft "getProgArgv-capi" (mkMod (fs "capi" "unsafe" "getProgArgv")
    goodArgs [] goodBinds)
  expectLeft "getProgArgv-nonfunction"
    (mkMod (MForeignStatic "ccall" "unsafe" "getProgArgv" False)
      goodArgs [] goodBinds)
  expectLeft "getProgArgv-wrong-result"
    (mod1 "unsafe" "getProgArgv" goodArgs ["int"] goodBinds)
  expectLeft "getProgArgv-missing-token"
    (mod1 "unsafe" "getProgArgv" [MVarArg aId, MVarArg uId] [] goodBinds)
  expectLeft "getProgArgv-word-token" (mod1 "unsafe" "getProgArgv"
    [MVarArg aId, MVarArg uId, MLitArg (NumberLit "word64" "0")] [] goodBinds)
  expectLeft "getProgArgv-lifted-carrier"
    (mod1 "unsafe" "getProgArgv" goodArgs [] [liftedBind, uBind, stBind])
  expectLeft "getProgArgv-literal-carrier" (mod1 "unsafe" "getProgArgv"
    [MLitArg (NumberLit "int" "0"), MVarArg uId, MVarArg sId] [] goodBinds)
  expectLeft "getProgArgv-state-not-last" (mod1 "unsafe" "getProgArgv"
    [MVarArg aId, MVarArg sId, MVarArg uId] [] goodBinds)
  expectLeft "getProgArgv-extra-arg"
    (mod1 "unsafe" "getProgArgv" (goodArgs ++ [MVarArg aId]) [] goodBinds)
  expectLeft "getFullProgArgv-not-family"
    (mod1 "unsafe" "getFullProgArgv" goodArgs [] goodBinds)
  putStrLn "JvmProductionArgvfillCheck: ok"
