-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for small-array copy and Addr exchange primops as
-- @MOp@ scrutinees (slot immarray, Goal 0037), through the public
-- emitter only ('lowerProductionArchive'):
--
-- * Regression: @copySmallMutableArray#@
--   (@GHC.Internal.Exts.resizeSmallMutableArray#@) and
--   @atomicExchangeAddrAddr#@ (@GHC.Internal.Event.Internal.exchangePtr@)
--   were refused as unsupported multi scrutinees in production
--   lowering.
-- * Positive: both small copies emit @HsArray.copyTo@ behind exact
--   @Math.toIntExact@ lanes (the frozen @copySmallArray#@ source lane
--   included), and the exchange emits the unconditional
--   @AddrPointerAtomicOps.exchangeAddr@ RMW (never a CAS), for
--   variable and @nullAddr#@ literal updates alike.
-- * Negative: wrong arity, a non-token @State#@, a literal or
--   word-lane carrier, wrong result reps, a literal or word-lane
--   @Addr@ operand refuse fail-closed; @atomicCasAddrAddr#@ (the CAS
--   sibling, a separate family) stays outside.
--
-- Integration note: positives require the integrator's @MOp@ wiring
-- of 'lowerMoreCopies' (tail, multi and single-word) in
-- JvmProductionLower. Standalone:
-- ghc --make -inative-hs/mstg JvmProductionSlotImmarraycopyCheck.hs
-- (not run this wave: source-only).
module Main (main) where
import Control.Monad (unless)
import Data.List (isInfixOf)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
unitName, moduleName :: String
unitName = "main"; moduleName = "SlotImmarraycopyCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
soloCon :: MstgIdent
soloCon = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing
srcId, soffId, destId, doffId, nId, sId, valId, dstId, newId :: MstgIdent
srcId = loc "src" 1; soffId = loc "soff" 2; destId = loc "dest" 3
doffId = loc "doff" 4; nId = loc "n" 5; sId = loc "s" 6
valId = loc "val" 7; dstId = loc "dst" 1; newId = loc "val" 2
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
intL :: String -> MstgArg
intL r = MLitArg (NumberLit "int" r)
bindMod :: MstgExpr -> [MstgBinder] -> [String] -> MstgModule
bindMod body entryArgs typeReps = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] entryArgs body
        (Just (map MstgRep typeReps)) Nothing)
-- | @entry args -> case prim args of MkSolo# f -> f@ (one ref result).
refMod :: String -> String -> [MstgArg] -> [MstgBinder] -> MstgModule
refMod prim rep args entryArgs = bindMod body entryArgs [rep]
  where
    scrut = MOp (MPrimOp prim) args [MstgRep rep] Nothing
    body = MCase scrut (b "ds" [rep] 9) (MMultiAlt 1)
      [MstgAlt (MDataAlt soloCon) [b "f" [rep] 3] (MVar (loc "f" 3))]
-- | @entry args -> case prim args of MkSolo# -> src@ (state-only).
voidMod :: String -> [MstgRep] -> [MstgArg] -> [MstgBinder] -> MstgModule
voidMod prim reps args entryArgs = bindMod body entryArgs ["lifted"]
  where
    scrut = MOp (MPrimOp prim) args reps Nothing
    body = MCase scrut (b "ds" (map (\(MstgRep s) -> s) reps) 9)
      (MMultiAlt (fromIntegral (length reps)))
      [MstgAlt (MDataAlt soloCon) [b "ignored" [rep] 10 | MstgRep rep <- reps] (MVar srcId)]
copyArgs :: [MstgArg]
copyEntry :: [MstgBinder]
copyArgs = [MVarArg srcId, MVarArg soffId, MVarArg destId
          , MVarArg doffId, MVarArg nId, MVarArg sId]
copyEntry = [b "src" ["unlifted"] 1, b "soff" ["int"] 2
           , b "dest" ["unlifted"] 3, b "doff" ["int"] 4
           , b "n" ["int"] 5, b "s" ["void"] 6]
exchEntry :: [MstgBinder]
exchEntry = [b "dst" ["addr"] 1, b "val" ["addr"] 2, b "s" ["void"] 6]
runMod :: MstgModule -> Either String String
runMod mm = case lowerProductionArchive [mm] of
  Left why -> Left why
  Right (classes, _) ->
    Right (concatMap (map (toEnum . fromEnum) . BS.unpack . snd) classes)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectAll :: String -> MstgModule -> [String] -> IO ()
expectAll label mm needles = case runMod mm of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right bytes -> unless (all (`isInfixOf` bytes) needles)
    (failCheck (label ++ " emitted no " ++ show needles))
expectLeft :: String -> MstgModule -> String -> IO ()
expectLeft label mm needle = case runMod mm of
  Right _ -> failCheck (label ++ " unexpectedly accepted")
  Left why -> unless (needle `isInfixOf` why)
    (failCheck (label ++ " refusal lacks '" ++ needle ++ "': " ++ why))
main :: IO ()
main = do
  -- (+) regression/positive: copies emit copyTo + exact-int lanes.
  expectAll "copySmallMutableArray#" (voidMod "copySmallMutableArray#" [] copyArgs copyEntry)
    ["ghcjvm/rts/HsArray", "copyTo", "(Lghcjvm/rts/HsArray;III)V", "toIntExact"]
  expectAll "copySmallArray#" (voidMod "copySmallArray#" [] copyArgs copyEntry)
    ["ghcjvm/rts/HsArray", "copyTo", "(Lghcjvm/rts/HsArray;III)V", "toIntExact"]
  expectAll "copySmall-literal-ints" (voidMod "copySmallMutableArray#" []
    [MVarArg srcId, intL "0", MVarArg destId, intL "0", intL "0", MVarArg sId] copyEntry)
    ["copyTo", "toIntExact"]
  -- (+) exchange emits the unconditional exchangeAddr RMW, never cas.
  expectAll "atomicExchangeAddrAddr#" (refMod "atomicExchangeAddrAddr#" "addr"
    [MVarArg dstId, MVarArg newId, MVarArg sId] exchEntry)
    ["ghcjvm/rts/AddrPointerAtomicOps", "exchangeAddr"
    , "(Lghcjvm/rts/Addr;Lghcjvm/rts/Addr;)Lghcjvm/rts/Addr;"]
  expectAll "exchange-null-update" (refMod "atomicExchangeAddrAddr#" "addr"
    [MVarArg dstId, MLitArg NullAddrLit, MVarArg sId] exchEntry) ["exchangeAddr"]
  -- (-) malformed in-family shapes refuse before any RTS call.
  expectLeft "copy-arity" (voidMod "copySmallMutableArray#" [] (init copyArgs) copyEntry) "arity"
  expectLeft "copy-state" (voidMod "copySmallArray#" []
    [MVarArg srcId, MVarArg soffId, MVarArg destId, MVarArg doffId
    , MVarArg nId, MVarArg valId]
    (init copyEntry ++ [b "val" ["lifted"] 7])) "state token"
  expectLeft "copy-literal-carrier" (voidMod "copySmallArray#" []
    [intL "1", MVarArg soffId, MVarArg destId, MVarArg doffId
    , MVarArg nId, MVarArg sId] copyEntry) "carrier"
  expectLeft "copy-word-dest" (voidMod "copySmallMutableArray#" [] copyArgs
    [b "src" ["unlifted"] 1, b "soff" ["int"] 2, b "dest" ["int"] 3
    , b "doff" ["int"] 4, b "n" ["int"] 5, b "s" ["void"] 6]) "word"
  expectLeft "copy-result-reps" (voidMod "copySmallArray#" [MstgRep "unlifted"]
    copyArgs copyEntry) "result reps"
  expectLeft "exchange-arity" (refMod "atomicExchangeAddrAddr#" "addr"
    [MVarArg dstId, MVarArg newId] exchEntry) "arity"
  expectLeft "exchange-result-reps" (refMod "atomicExchangeAddrAddr#" "lifted"
    [MVarArg dstId, MVarArg newId, MVarArg sId] exchEntry) "result reps"
  expectLeft "exchange-literal-operand" (refMod "atomicExchangeAddrAddr#" "addr"
    [intL "1", MVarArg newId, MVarArg sId] exchEntry) "must be a variable"
  expectLeft "exchange-word-operand" (refMod "atomicExchangeAddrAddr#" "addr"
    [MVarArg dstId, MVarArg newId, MVarArg sId]
    [b "dst" ["int"] 1, b "val" ["addr"] 2, b "s" ["void"] 6]) "want addr"
  expectLeft "exchange-state" (refMod "atomicExchangeAddrAddr#" "addr"
    [MVarArg dstId, MVarArg newId, MVarArg valId]
    [b "dst" ["addr"] 1, b "val" ["addr"] 2, b "val" ["lifted"] 7]) "state token"
  -- (-) CAS sibling stays outside this exchange-only family.
  expectLeft "cas-outside-family" (refMod "atomicCasAddrAddr#" "addr"
    [MVarArg dstId, MVarArg newId, MVarArg newId, MVarArg sId] exchEntry) ""
  putStrLn "JvmProductionSlotImmarraycopyCheck: ok"
