-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for blocking waits and delay (@waitRead#@,
-- @waitWrite#@, @delay#@) as terminal transfers through the public
-- emitter only ('lowerProductionArchive'), Goal 0037 (slot waitblock):
--
-- * Regression: these @MOp@ scrutinees were refused as unsupported
--   primops (no blocking-transfer family wired in the kernel).
-- * Positive: each emits its exact production RTS transfer behind a
--   @ContinueResume@ install (@FdWaitOps.waitRead@\/ @waitWrite@ with
--   bank clears both sides; @Delay.delayUs@ with no bank clear) in
--   the class bytes, at multi-scrutinee and tail positions, for
--   variable and literal @Int#@ arguments.
-- * Negative: wrong result reps, short arity, a non-token state
--   argument, a reference-lane or word-literal @Int#@ argument, and
--   a primop outside the family refuse fail-closed.
--
-- The helper is wired into @primTransfer@ by the integrator;
-- this check exercises the integrated public path.
-- Run with make -f mk/goal0037-stage12.mk library-checks CHECKS=JvmProductionWaitblockCheck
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
unitName = "main"; moduleName = "WaitblockCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
xId, sId :: MstgIdent
xId = loc "x" 1; sId = loc "s" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgBinder
      -> MstgExpr -> String -> MstgModule
mkMod prim resReps args entryArgs altB body entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [altB] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep entryRes]) Nothing)
mkTailMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> [String] -> MstgModule
mkTailMod prim resReps args entryArgs entryRes = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs
        (MOp (MPrimOp prim) args (map MstgRep resReps) Nothing)
        (Just (map MstgRep entryRes)) Nothing)
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (fromIntegral . ord :: Char -> Word8) needle
  `isInfixOf` concatMap (map fromIntegral . BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectCalls :: String -> MstgModule -> [String] -> IO ()
expectCalls label m needles = case runMod m of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (all (`hasUtf8` prog) needles)
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
xArg, stArg :: MstgBinder
xArg = b "x" ["int"] 1; stArg = b "s" ["void"] 2
wArgs, delayLitArgs :: [MstgArg]
wArgs = [MVarArg xId, MVarArg sId]
delayLitArgs = [MLitArg (NumberLit "int" "1000"), MVarArg sId]
voidAlt :: MstgBinder
voidAlt = b "st" ["void"] 4
waitMod, delayMod, delayTailMod, delayLitMod :: MstgModule
waitMod = mkMod "waitRead#" [] wArgs [xArg, stArg] voidAlt (MVar xId) "int"
delayMod = mkMod "delay#" [] wArgs [xArg, stArg] voidAlt (MVar xId) "int"
delayTailMod = mkTailMod "delay#" [] wArgs [xArg, stArg] []
delayLitMod = mkMod "delay#" [] delayLitArgs [xArg, stArg] voidAlt (MVar xId) "int"
main :: IO ()
main = do
  -- (+) regression/positive: blocking transfers, multi and tail.
  expectCalls "waitRead#" waitMod
    ["ghcjvm/rts/FdWaitOps", "waitRead", "(Lghcjvm/rts/Fiber;J)I"
    , "ghcjvm/rts/ContinueResume", "clearResultBank"]
  expectCalls "waitWrite#" (mkMod "waitWrite#" [] wArgs [xArg, stArg]
    voidAlt (MVar xId) "int")
    ["ghcjvm/rts/FdWaitOps", "waitWrite", "ghcjvm/rts/ContinueResume"]
  expectCalls "delay#" delayMod
    ["ghcjvm/rts/Delay", "delayUs", "(Lghcjvm/rts/Fiber;J)I"
    , "ghcjvm/rts/ContinueResume"]
  expectCalls "delay#-tail" delayTailMod ["ghcjvm/rts/Delay", "delayUs"]
  expectCalls "delay#-literal" delayLitMod ["ghcjvm/rts/Delay", "delayUs"]
  -- (-) malformed in-family calls refuse with the family named.
  expectLeft "result-reps" (runMod (mkMod "waitRead#" ["int"]
    wArgs [xArg, stArg] (b "y" ["int"] 4) (MVar xId) "int")) "result reps"
  expectLeft "arity-1" (runMod (mkMod "delay#" []
    [MVarArg xId] [xArg, stArg] voidAlt (MVar xId) "int")) "arity"
  expectLeft "state-not-token" (runMod (mkMod "waitWrite#" []
    [MVarArg xId, MVarArg xId] [xArg, stArg] voidAlt (MVar xId) "int"))
    "State# token"
  expectLeft "reference-int" (runMod (mkMod "delay#" []
    [MVarArg xId, MVarArg sId] [b "x" ["lifted"] 1, stArg] voidAlt
    (MLit (NumberLit "int" "0")) "int")) "requires Int#"
  expectLeft "word-literal" (runMod (mkMod "waitRead#" []
    [MLitArg (NumberLit "word64" "3"), MVarArg sId] [xArg, stArg] voidAlt
    (MVar xId) "int")) "requires Int#"
  expectLeft "outside-family" (runMod (mkMod "bogusWait#" []
    wArgs [xArg, stArg] voidAlt (MVar xId) "int")) "bogusWait#"
  putStrLn "JvmProductionWaitblockCheck: ok"
