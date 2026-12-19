-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for the bounded pure-recursive sibling
-- (@b<N>$pureRec@) through the public emitter
-- ('lowerProductionArchive'), on the three-word tak worker shape
-- 'passWorkerTier' mints from the measured benchmark source:
--
-- * Regression: nested self-calls in case-scrutinee position
--   (three deep, plus the outer tail call) previously lowered
--   only through repeated continuation pushes and dispatcher
--   bounces (a set abort could never rerun either: eager
--   lowering refused 'MPureRecCall' with "expression shape").
--   The admitted worker now emits a @$pureRec@ sibling entered
--   from the real @$direct@ by a guarded trial, alongside the
--   exact eager @$direct@.
-- * Positive: the same shape spelled with plain 'MApp'
--   self-calls is admitted identically.
-- * Negative: a reference formal and a division primop refuse
--   the @$pureRec@ gate with the module still compiling on the
--   exact eager path (no sibling emitted); a depth-0 nested
--   call and an unknown callee refuse the whole module
--   fail-closed, exactly as the eager transfer refuses them.
-- * Regression (materialized captures, genuine local path): a
--   reentrant recursive let-no-escape worker capturing one
--   invariant word (@lim@) -- lifted by 'workerWithCaptures'
--   with the capture as a leading word formal, the self @Pap@
--   knot as the one reference lane, and formal-suffix self-call
--   actuals -- emits the sibling (the prefix reloads invariant
--   on nested calls and survives tail loop-backs).  The earlier
--   invalid open top-level rhs spelling of this shape refuses
--   the whole module at the archive check, as it always has.
-- * Negative (captures): the same local worker additionally
--   capturing a reference refuses the gate on the exact eager
--   @localPap@ path, and an undersaturated nested self-call
--   (fewer actuals than formals) refuses the gate with the
--   module still compiling eagerly.
-- * Accounting (regression): the sibling charges @cell[1]@
--   every activation with no fast-path skip/refill helper
--   emitted, polls gates per 4096-step quantum, and arms the
--   existing @jvmDirectCooldown@ on abort (trial declines
--   while armed) -- pre-fix, @skipPureRecFuel@ elided the cap
--   and every mid-root poll on scheduled fibers and no
--   cooldown bounded re-speculation.
--
-- Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionPureRecCheck.hs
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
unitName = "main"; moduleName = "PureRecCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
mkMod :: String -> [MstgBinder] -> MstgExpr -> Maybe [String] -> MstgModule
mkMod name args body res = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top name) [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] args body
        (fmap (map MstgRep) res) Nothing)
limId, wId, rId :: MstgIdent
limId = loc "lim" 30
wId = loc "w" 40
rId = loc "r" 50
-- | The tak worker body over the local self @w@: self-call
-- actuals are the formal suffix only; any capture rides the
-- lifted worker's invariant leading lanes, never the actuals.
localTakBody :: MstgExpr
localTakBody = takBody (\args -> MApp wId args)
-- | Genuine recursive let-no-escape module: a top-level entry
-- over the given outer formals binds the reentrant worker @w@
-- (declared free: itself plus the captures its body really
-- uses, the exact GHC capture-list shape) and tail-applies it
-- saturated over the three tak formals.
mkLocalMod :: [MstgIdent] -> [MstgBinder] -> MstgExpr -> MstgModule
mkLocalMod free outerArgs workerBody = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder (top "entry") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] outerArgs
        (MLetNoEscape True [workerBind]
          (MApp wId [arg xId, arg yId, arg zId]))
        (Just [MstgRep "int"]) Nothing)
    workerBind = MstgBind (MstgBinder wId [MstgRep "lifted"] Nothing)
      (MClosure "reentrant" "dont-care" free takArgs workerBody
        (Just [MstgRep "int"]) Nothing)
limB :: MstgBinder
limB = b "lim" ["int"] 30
-- (+) worker capturing the invariant word @lim@ (scrutinee use).
capLocalBody :: MstgExpr
capLocalBody =
  primCase (MVar limId) (b "lv" ["int"] 31) [defAlt localTakBody]
-- (-) the same worker additionally capturing the reference @r@.
refCapLocalBody :: MstgExpr
refCapLocalBody =
  primCase (MVar limId) (b "lv" ["int"] 31)
    [defAlt (MCase (MVar rId) (b "rv" ["lifted"] 51) MPolyAlt
      [MstgAlt MDefaultAlt [] localTakBody])]
-- (-) an undersaturated nested self-application (two actuals
-- for three formals) under a polymorphic scrutinee case.
undersatLocalBody :: MstgExpr
undersatLocalBody =
  primCase (MVar limId) (b "lv" ["int"] 31)
    [defAlt (MCase (MApp wId [arg xId, arg yId]) (b "pw" ["lifted"] 52)
      MPolyAlt [MstgAlt MDefaultAlt [] localTakBody])]
-- | Invalid open top-level rhs: a declared free variable that
-- is not a formal (and not a qualified global) of a top bind.
mkOpenMod :: MstgModule
mkOpenMod = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "takW") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [loc "ghost" 99] takArgs
        (takBody appCall) (Just [MstgRep "int"]) Nothing)
arg :: MstgIdent -> MstgArg
arg = MVarArg
xId, yId, zId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 2; zId = loc "z" 3
takArgs :: [MstgBinder]
takArgs = [b "x" ["int"] 1, b "y" ["int"] 2, b "z" ["int"] 3]
primInt :: MstgAltType
primInt = MPrimAlt (MstgRep "int")
primCase :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
primCase scrut binder alts = MCase scrut binder primInt alts
defAlt :: MstgExpr -> MstgAlt
defAlt body = MstgAlt MDefaultAlt [] body
op2 :: String -> MstgArg -> MstgArg -> MstgExpr
op2 name a1 a2 = MOp (MPrimOp name) [a1, a2] [MstgRep "int"] Nothing
-- | The tak body over a caller-supplied spelling of the
-- saturated self-call @takW a b c@.
takBody :: ([MstgArg] -> MstgExpr) -> MstgExpr
takBody call =
  primCase (op2 "<=#" (arg xId) (arg yId)) (b "lwild" ["int"] 10)
    [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar zId)
    , defAlt (primCase (op2 "-#" (arg xId) (MLitArg (NumberLit "int" "1")))
        (b "s1" ["int"] 11)
        [ defAlt (primCase (call [arg (loc "s1" 11), arg yId, arg zId])
            (b "r1" ["int"] 12)
            [ defAlt (primCase
                (op2 "-#" (arg yId) (MLitArg (NumberLit "int" "1")))
                (b "s2" ["int"] 13)
                [ defAlt (primCase
                    (call [arg (loc "s2" 13), arg zId, arg xId])
                    (b "r2" ["int"] 14)
                    [ defAlt (primCase
                        (op2 "-#" (arg zId)
                          (MLitArg (NumberLit "int" "1")))
                        (b "s3" ["int"] 15)
                        [ defAlt (primCase
                            (call [arg (loc "s3" 15), arg xId, arg yId])
                            (b "r3" ["int"] 16)
                            [ defAlt (call [ arg (loc "r1" 12)
                                           , arg (loc "r2" 14)
                                           , arg (loc "r3" 16) ]) ]) ]) ]) ]) ]) ]) ]
pureCall :: Int -> [MstgArg] -> MstgExpr
pureCall depth args = MPureRecCall (top "takW") args depth [MstgRep "int"]
appCall :: [MstgArg] -> MstgExpr
appCall args = MApp (top "takW") args
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (\c -> fromIntegral (ord c) :: Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectPureRec :: String -> MstgModule -> IO ()
expectPureRec label moduled = case runMod moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> do
    unless (hasUtf8 "$pureRec" prog)
      (failCheck (label ++ " lacks the $pureRec sibling"))
    unless (hasUtf8 "tryEnterDirect" prog && hasUtf8 "pureAbortCell" prog)
      (failCheck (label ++ " lacks the guarded $direct trial"))
    unless (hasUtf8 "$direct" prog)
      (failCheck (label ++ " lacks the eager $direct fallback"))
    -- Accounting contract: no skip/refill minting anywhere in
    -- the emitted program, and the existing cooldown field is
    -- armed on abort / consulted by the trial.
    unless (not (hasUtf8 "skipPureRecFuel" prog))
      (failCheck (label ++ " still emits the skipPureRecFuel elision"))
    unless (not (hasUtf8 "refillPureRecFuel" prog))
      (failCheck (label ++ " still emits the refill mint"))
    unless (hasUtf8 "jvmDirectCooldown" prog)
      (failCheck (label ++ " lacks the abort cooldown"))
-- | Gate refusal must leave the otherwise-valid program
-- compiling on the exact eager path: a module refusal here is
-- a failure, never a pass.
expectNoPureRec :: String -> MstgModule -> IO ()
expectNoPureRec label moduled = case runMod moduled of
  Left why -> failCheck
    (label ++ " gate refusal leaked as module refusal: " ++ why)
  Right prog -> do
    unless (not (hasUtf8 "$pureRec" prog))
      (failCheck (label ++ " unexpectedly emitted a $pureRec sibling"))
    unless (hasUtf8 "$direct" prog)
      (failCheck (label ++ " lacks the eager $direct fallback"))
expectRefused :: String -> MstgModule -> IO ()
expectRefused label moduled = case runMod moduled of
  Left _ -> pure ()
  Right _ -> failCheck (label ++ " unexpectedly lowered")
-- | Minimal shape isolating an 'MPureRecCall' solely in case
-- scrutinee position (no tail call): the eager @$direct@ must
-- route it through the return-point transfer exactly as
-- 'MApp', or the @$pureRec@ abort rerun cannot lower at all.
scrutCallMod :: Int -> MstgModule
scrutCallMod depth = mkMod "takW" takArgs
  (primCase (pureCall depth [arg xId, arg yId, arg zId]) (b "sv" ["int"] 22)
     [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar zId)
     , defAlt (MVar xId) ])
  (Just ["int"])
main :: IO ()
main = do
  -- (+) regression/positive: nested MPureRecCall tak worker.
  expectPureRec "tak-nested-pure"
    (mkMod "takW" takArgs (takBody (pureCall 64)) (Just ["int"]))
  -- (+) the same shape spelled with plain MApp self-calls.
  expectPureRec "tak-nested-app"
    (mkMod "takW" takArgs (takBody appCall) (Just ["int"]))
  -- (+) regression: MPureRecCall solely as a case scrutinee
  -- lowers through the eager return-point transfer (pre-fix:
  -- "word scrutinee shape" refused the whole module).
  expectPureRec "scrutinee-pure" (scrutCallMod 64)
  -- (-) depth-0 MPureRecCall as a scrutinee refuses fail-closed.
  expectRefused "scrutinee-depth0" (scrutCallMod 0)
  -- A tail-only worker has no nested calls to accelerate.
  expectNoPureRec "tail-only"
    (mkMod "takW" takArgs
      (primCase (MVar xId) (b "v" ["int"] 22)
        [ MstgAlt (MLitAlt (NumberLit "int" "1")) [] (MVar zId)
        , defAlt (appCall [arg yId, arg xId, arg zId]) ])
      (Just ["int"]))
  -- (-) a reference formal refuses the word-only gate.
  expectNoPureRec "ref-formal"
    (mkMod "takW" (takArgs ++ [b "r" ["lifted"] 20])
      (takBody (\args -> appCall (args ++ [arg (loc "r" 20)]))) (Just ["int"]))
  -- (-) a division primop scrutinee (partial, excluded by
  -- 'prPrimops' but lowered eagerly) refuses the gate with the
  -- module still compiling on the eager path.
  expectNoPureRec "div-primop"
    (mkMod "takW" takArgs
      (primCase (op2 "quotInt#" (arg xId) (arg yId))
        (b "scr" ["int"] 21)
        [defAlt (takBody appCall)])
      (Just ["int"]))
  -- (-) a depth-0 nested call refuses fail-closed (the eager
  -- saturated transfer depth-validates identically).
  expectRefused "depth-0"
    (mkMod "takW" takArgs (takBody (pureCall 0)) (Just ["int"]))
  -- (-) an unknown callee nested call refuses fail-closed.
  expectRefused "unknown-callee"
    (mkMod "takW" takArgs
      (takBody (\args -> MApp (top "noSuchWorker") args)) (Just ["int"]))
  -- (+) regression: genuine recursive let-no-escape worker
  -- capturing one invariant word.  Pre-fix the gate refused on
  -- @null free@ (and then on the arity gap) although
  -- 'workerWithCaptures' already materializes the capture as a
  -- leading word lane the trial loads; formal-suffix self-call
  -- actuals now admit with the prefix reloading invariantly.
  expectPureRec "materialized-capture-local"
    (mkLocalMod [wId, limId] (limB : takArgs) capLocalBody)
  -- (-) the same worker capturing a reference beside the word
  -- refuses the gate; the module still compiles on the exact
  -- eager recursive @localPap@ path.
  expectNoPureRec "ref-capture-local"
    (mkLocalMod [wId, limId, rId]
      (limB : b "r" ["lifted"] 50 : takArgs) refCapLocalBody)
  -- (-) an undersaturated nested self-application is not a
  -- saturated formal-suffix call: the gate refuses and the
  -- module still compiles eagerly.
  expectNoPureRec "undersaturated-local"
    (mkLocalMod [wId, limId] (limB : takArgs) undersatLocalBody)
  -- (-) the invalid open top-level spelling (declared free
  -- variable that is not a formal) refuses fail-closed at the
  -- archive check, never a sibling over a dangling capture.
  expectRefused "open-top-level" mkOpenMod
