-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for @traceEvent#@, @traceMarker#@, and
-- @traceBinaryEvent#@ as @MMultiAlt@ scrutinees through the public
-- emitter only ('lowerProductionArchive'), Goal 0037 slot traceevent:
--
-- * Regression: probe22 staged @traceEvent#@ \/ @traceMarker#@ as
--   unsupported multi primop scrutinees in
--   @GHC.Internal.Debug.Trace.lvl@ \/ @lvl1@.
-- * Positive: each emits its exact @ghcjvm.rts.TraceSink@ void call
--   (fiber, @Addr@ checkcast, binary length on the word lane) with
--   the @void#@ token, and @traceEvent#@ also with @realWorld#@.
-- * Negative: result reps, arity, state token, address lane,
--   binary length lane, and out-of-family names refuse fail-closed.
-- Integration note: positives require the integrator hookup of
-- 'lowerTraceOps' at the MOp callsites in JvmProductionLower.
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
unitName = "main"; moduleName = "TraceeventCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
voidG, rwG :: MstgIdent
voidG = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing
rwG = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "realWorld#" Nothing Nothing
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
va :: String -> Integer -> MstgArg
va n o = MVarArg (loc n o)
-- | @entry args -> case prim args of MkSolo# st -> p@ (the exact
-- state-only corpus shape: @result_reps []@, void alt binder).
mkMod :: String -> [String] -> [MstgArg] -> [MstgBinder] -> MstgModule
mkMod prim resReps args entryArgs = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    scrut = MOp (MPrimOp prim) args (map MstgRep resReps) Nothing
    dsRep = if null resReps then ["void"] else resReps
    altB = if null resReps then b "st" ["void"] 4 else b "x" resReps 4
    body = MVar (loc "p" 1)
    caseBody = MCase scrut (b "ds" dsRep 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [altB] body]
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs caseBody
        (Just [MstgRep "lifted"]) Nothing)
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
    (failCheck (label ++ " emitted no " ++ show needles ++ " call"))
expectLeft :: String -> Either String ProductionProgram -> String -> IO ()
expectLeft label res needle = case res of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
pB, lenB, stForm :: MstgBinder
pB = b "p" ["addr"] 1
lenB = b "len" ["int"] 2
stForm = b "s" ["void"] 3
voidArg, rwArg :: MstgArg
voidArg = MVarArg voidG
rwArg = MVarArg rwG
eventMod :: [MstgArg] -> [MstgBinder] -> MstgModule
eventMod = mkMod "traceEvent#" []
main :: IO ()
main = do
  -- (+) regression/positive: exact TraceSink legs, corpus shapes.
  let evDesc = "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;)V"
  expectCall "traceEvent-void" (eventMod [va "p" 1, voidArg] [pB])
    ["ghcjvm/rts/TraceSink", "traceEvent", evDesc]
  expectCall "traceEvent-realWorld" (eventMod [va "p" 1, rwArg] [pB])
    ["traceEvent", evDesc]
  expectCall "traceEvent-voidformal" (eventMod [va "p" 1, va "s" 3] [pB, stForm])
    ["traceEvent", evDesc]
  expectCall "traceMarker" (mkMod "traceMarker#" [] [va "p" 1, voidArg] [pB])
    ["ghcjvm/rts/TraceSink", "traceMarker", evDesc]
  let binDesc = "(Lghcjvm/rts/Fiber;Lghcjvm/rts/Addr;J)V"
  expectCall "traceBinary-varlen"
    (mkMod "traceBinaryEvent#" [] [va "p" 1, va "len" 2, voidArg] [pB, lenB])
    ["ghcjvm/rts/TraceSink", "traceBinaryEvent", binDesc]
  expectCall "traceBinary-litlen"
    (mkMod "traceBinaryEvent#" []
      [va "p" 1, MLitArg (NumberLit "int" "3"), voidArg] [pB])
    ["traceBinaryEvent", binDesc]
  -- (-) malformed in-family shapes refuse with the family named.
  expectLeft "event-reps" (runMod (mkMod "traceEvent#" ["lifted"]
    [va "p" 1, voidArg] [pB])) "trace traceEvent# result reps"
  expectLeft "marker-reps" (runMod (mkMod "traceMarker#" ["int"]
    [va "p" 1, voidArg] [pB])) "trace traceMarker# result reps"
  expectLeft "event-arity-1" (runMod (eventMod [va "p" 1] [pB]))
    "trace traceEvent# arity/state"
  expectLeft "event-arity-3" (runMod (eventMod [va "p" 1, voidArg, voidArg] [pB]))
    "trace traceEvent# arity/state"
  expectLeft "event-state-not-token" (runMod (eventMod [va "p" 1, va "p" 1] [pB]))
    "state token"
  expectLeft "binary-arity-2" (runMod (mkMod "traceBinaryEvent#" []
    [va "p" 1, voidArg] [pB])) "trace traceBinaryEvent# arity/state"
  expectLeft "binary-state-not-token" (runMod (mkMod "traceBinaryEvent#" []
    [va "p" 1, va "len" 2, va "len" 2] [pB, lenB])) "state token"
  expectLeft "event-addr-literal" (runMod (eventMod
    [MLitArg (NumberLit "int" "1"), voidArg] [pB]))
    "trace traceEvent# address argument must be a variable"
  expectLeft "event-addr-word" (runMod (eventMod [va "p" 1, voidArg]
    [b "p" ["int"] 1])) "reference argument is a word"
  expectLeft "event-addr-void" (runMod (eventMod [va "p" 1, voidArg]
    [b "p" ["void"] 1])) "erased state token"
  expectLeft "binary-len-ref" (runMod (mkMod "traceBinaryEvent#" []
    [va "p" 1, va "p" 1, voidArg] [pB])) "word argument is a reference"
  -- (-) a name outside the family refuses fail-closed (generic gate).
  expectLeft "outside-family" (runMod (mkMod "flushEventLog#" []
    [va "p" 1, voidArg] [pB])) ""
  putStrLn "JvmProductionTraceeventCheck: ok"
