-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the @flushEventLog@ static foreign call
-- (slot eventflush, Goal 0037), through the public emitter only
-- ('lowerProductionArchive', entryless):
--
-- * Regression: @ccall safe "flushEventLog"@ with operands
--   @[nullAddr#, void#]@ and result reps @[]@ (the pinned corpus
--   shape in @GHC.Internal.Debug.Trace.flushEventLog1@) was
--   refused as an unsupported foreign call.
-- * Positive: the exact corpus shape, an @addr@-variable dummy,
--   and a formal void token each emit the @TraceSink.flushEventLog@
--   @(Addr) -> void@ leg (owner and descriptor in the class bytes).
-- * Negative: the unsafe twin, a @capi@ spelling, a word-lane
--   dummy, a missing or non-token state, an extra operand, an
--   operand-less call, and a non-void result all refuse
--   fail-closed.
--
-- Integration note: positives require the integrator hookup of
-- 'foreignLogFlush' in the 'lowerRtsCall' table (not run this
-- wave). Standalone once wired:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionEventflushCheck.hs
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
unitName = "main"; moduleName = "EventflushCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  "d" "MkSolo#" Nothing Nothing
voidG :: MstgIdent
voidG = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim")
  "v" "void#" Nothing Nothing
sId, aId :: MstgIdent
sId = loc "s" 3; aId = loc "a" 1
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
stBind, aBind :: MstgBinder
stBind = b "s" ["void"] 3
aBind = b "a" ["addr"] 1
nullAddr, voidArg :: MstgArg
nullAddr = MLitArg NullAddrLit
voidArg = MVarArg voidG
flushOp :: String -> String -> MstgOp
flushOp conv safety = fs conv safety "flushEventLog"
corpusMod :: MstgModule
corpusMod = mkMod (flushOp "ccall" "safe") [nullAddr, voidArg] []
  [aBind] "lifted" "a"
legNeedles :: [String]
legNeedles = ["ghcjvm/rts/TraceSink", "flushEventLog", "(Lghcjvm/rts/Addr;)V"]
main :: IO ()
main = do
  -- (+) regression/positive: exact corpus shape and variants.
  expectCall "corpus-nulladdr" corpusMod legNeedles
  expectCall "addr-var-dummy" (mkMod (flushOp "ccall" "safe")
    [MVarArg aId, voidArg] [] [aBind] "lifted" "a") legNeedles
  expectCall "formal-void-token" (mkMod (flushOp "ccall" "safe")
    [nullAddr, MVarArg sId] [] [aBind, stBind] "lifted" "a") legNeedles
  -- (-) malformed in-family shapes refuse fail-closed.
  expectLeft "unsafe-twin" (mkMod (flushOp "ccall" "unsafe")
    [nullAddr, voidArg] [] [aBind] "lifted" "a")
  expectLeft "capi-spelling" (mkMod (flushOp "capi" "safe")
    [nullAddr, voidArg] [] [aBind] "lifted" "a")
  expectLeft "word-dummy" (mkMod (flushOp "ccall" "safe")
    [MLitArg (NumberLit "int" "1"), voidArg] [] [aBind] "lifted" "a")
  expectLeft "missing-token" (mkMod (flushOp "ccall" "safe")
    [nullAddr] [] [aBind] "lifted" "a")
  expectLeft "state-not-token" (mkMod (flushOp "ccall" "safe")
    [nullAddr, MLitArg (NumberLit "word64" "0")] []
    [aBind] "lifted" "a")
  expectLeft "extra-operand" (mkMod (flushOp "ccall" "safe")
    [nullAddr, nullAddr, voidArg] [] [aBind] "lifted" "a")
  expectLeft "operand-less" (mkMod (flushOp "ccall" "safe")
    [voidArg] [] [aBind] "lifted" "a")
  expectLeft "wrong-result" (mkMod (flushOp "ccall" "safe")
    [nullAddr, voidArg] ["addr"] [aBind] "addr" "x")
  putStrLn "JvmProductionEventflushCheck: ok"
