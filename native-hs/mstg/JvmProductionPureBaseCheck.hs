-- SPDX-License-Identifier: Apache-2.0
-- | Focused triad for trivial-base inlining at @$pureRec@ nested
-- self-calls through the public emitter ('lowerProductionArchive').
-- A hit still pays exactly one tick (depth decline first, then
-- the child activation's charge/poll/fuel) and a miss keeps the
-- exact nested invoke, so the only emission change is the size
-- of the sibling: each pair below differs solely in the base
-- arm's result spelling (a bare formal vs the same value under
-- a @+0@ primop, which is not a trivial return).  Pre-fix no
-- inlining exists, so the primop twin is the larger class and
-- the positive size assertions fail first; post-fix the inline
-- block (scrutinee test plus one tick per nested site) makes
-- the trivial twin strictly larger.  The self-call-scrutinee
-- pair asserts the converse: a non-shallow scrutinee inlines
-- nothing.  Assembly success or refusal through the public
-- emitter is the behavioral signal for the nonempty-label
-- regression below; class sizes only show that inlining
-- happened, never runtime correctness.  Standalone:
-- ghc --make -inative-hs/mstg -inative-hs/driver -inative-hs/jstg
-- JvmProductionPureBaseCheck.hs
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
unitName = "main"; moduleName = "PureBaseCheck"
top :: String -> MstgIdent
top n = MstgIdent (Just unitName) (Just moduleName) "v" n Nothing Nothing
loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
b :: String -> [String] -> Integer -> MstgBinder
b n rs o = MstgBinder (loc n o) (map MstgRep rs) Nothing
xId, yId, zId :: MstgIdent
xId = loc "x" 1; yId = loc "y" 2; zId = loc "z" 3
takArgs :: [MstgBinder]
takArgs = [b "x" ["int"] 1, b "y" ["int"] 2, b "z" ["int"] 3]
arg :: MstgIdent -> MstgArg
arg = MVarArg
primCase :: MstgExpr -> MstgBinder -> [MstgAlt] -> MstgExpr
primCase scrut binder alts = MCase scrut binder (MPrimAlt (MstgRep "int")) alts
defAlt :: MstgExpr -> MstgAlt
defAlt body = MstgAlt MDefaultAlt [] body
litAlt :: Integer -> [MstgBinder] -> MstgExpr -> MstgAlt
litAlt n bs body = MstgAlt (MLitAlt (NumberLit "int" (show n))) bs body
op2 :: String -> MstgArg -> MstgArg -> MstgExpr
op2 name a1 a2 = MOp (MPrimOp name) [a1, a2] [MstgRep "int"] Nothing
lit0 :: MstgArg
lit0 = MLitArg (NumberLit "int" "0")
plus0 :: MstgIdent -> MstgExpr
plus0 v = op2 "+#" (arg v) lit0
selfCall :: MstgExpr
selfCall = MApp (top "takW") [arg xId, arg yId, arg zId]
nestedWrap :: MstgExpr
nestedWrap = primCase selfCall (b "rv" ["int"] 12) [defAlt (MVar xId)]
mkMod :: MstgExpr -> MstgModule
mkMod body = MstgModule
  { mstgUnit = unitName, mstgName = moduleName, mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = [], mstgTyCons = [], mstgExternals = []
  , mstgItems = [MBindGroup False [bind]] }
  where
    bind = MstgBind (MstgBinder (top "takW") [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] takArgs body
        (Just [MstgRep "int"]) Nothing)
-- Literal base arm over a comparison scrutinee.
litBaseMod :: [MstgBinder] -> MstgExpr -> MstgModule
litBaseMod bs res = mkMod
  (primCase (op2 "<=#" (arg xId) (arg yId)) (b "lw" ["int"] 10)
    [litAlt 1 bs res, defAlt nestedWrap])
-- Default base arm (fires when the scrutinee is no literal).
defBaseMod :: MstgExpr -> MstgModule
defBaseMod res = mkMod
  (primCase (MVar xId) (b "lw" ["int"] 10)
    [litAlt 0 [] nestedWrap, defAlt res])
-- Non-shallow scrutinee: a self-call, never a base candidate.
selfScrutMod :: MstgExpr -> MstgModule
selfScrutMod res = mkMod
  (primCase selfCall (b "lw" ["int"] 10)
    [litAlt 1 [] res, defAlt nestedWrap])
-- Duplicate literal: the first arm for a value wins in the
-- sibling's sequential dispatch, so a trivial second arm with
-- the same value behind a primop first arm inlines nothing.
dupBaseMod :: MstgExpr -> MstgModule
dupBaseMod res = mkMod
  (primCase (op2 "<=#" (arg xId) (arg yId)) (b "lw" ["int"] 10)
    [litAlt 1 [] (plus0 zId), litAlt 1 [] res, defAlt nestedWrap])
failCheck :: String -> IO a
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
runMod :: MstgModule -> Either String ProductionProgram
runMod m = case lowerProductionArchive [m] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram moduleName classes)
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = map (\c -> fromIntegral (ord c) :: Word8) needle
  `isInfixOf` concatMap (BS.unpack . snd) (prodClasses prog)
-- | Emitted size of a module that must carry the @$pureRec@
-- sibling (and mint no fuel: no skip\/refill helper anywhere).
classSize :: String -> MstgModule -> IO Int
classSize label moduled = case runMod moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> do
    unless (hasUtf8 "$pureRec" prog)
      (failCheck (label ++ " lacks the $pureRec sibling"))
    unless (not (hasUtf8 "skipPureRecFuel" prog))
      (failCheck (label ++ " emits the skipPureRecFuel elision"))
    unless (not (hasUtf8 "refillPureRecFuel" prog))
      (failCheck (label ++ " emits the refillPureRecFuel mint"))
    pure (sum (map (BS.length . snd) (prodClasses prog)))
expectRefused :: String -> MstgModule -> IO ()
expectRefused label moduled = case runMod moduled of
  Left _ -> pure ()
  Right _ -> failCheck (label ++ " unexpectedly lowered")
-- | Assembly must succeed through the public emitter and carry
-- the @$pureRec@ sibling (the behavioral regression assertion:
-- pre-fix these modules were refused at assembly time).
expectLowers :: String -> MstgModule -> IO ()
expectLowers label moduled = case runMod moduled of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog ->
    unless (hasUtf8 "$pureRec" prog)
      (failCheck (label ++ " lacks the $pureRec sibling"))
main :: IO ()
main = do
  -- Regression (nonempty stack at label): every base-inlined
  -- nested call below was refused pre-fix with "production-rts:
  -- nonempty stack at label", both rejoin edges carrying one
  -- long across the join label.  Success here is the exact
  -- failing-first assertion; sizes below are secondary.
  -- (+) Eq base: hit goto and miss fallthrough both rejoin.
  expectLowers "rejoin-eq" (litBaseMod [] (MVar zId))
  -- (+) NeAll (default) base: the other base condition shape.
  expectLowers "rejoin-neall" (defBaseMod (MVar yId))
  -- (+) no-base twin: the 'Nothing' path reload after the abort
  -- check still lands exactly one long with no label crossed.
  expectLowers "rejoin-nothing" (selfScrutMod (MVar zId))
  -- (+) regression: literal arm returning a bare formal over a
  -- primop scrutinee inlines at the nested site (pre-fix the
  -- primop twin below is larger, so this fails first).
  szTriv <- classSize "lit-base" (litBaseMod [] (MVar zId))
  szPrim <- classSize "lit-base-prim"
    (litBaseMod [] (plus0 zId))
  unless (szTriv > szPrim)
    (failCheck "lit-base: trivial arm did not inline at nested call")
  -- (+) the same arm shadowed by an alt binder of the formal's
  -- own key (result is the scrutinee value, still trivial).
  szShad <- classSize "lit-base-shadow"
    (litBaseMod [b "z" ["int"] 3] (MVar zId))
  unless (szShad > szPrim)
    (failCheck "lit-base-shadow: shadowed trivial arm did not inline")
  -- (+) default arm returning a bare formal inlines when the
  -- scrutinee matches no literal.
  szDef <- classSize "def-base" (defBaseMod (MVar yId))
  szDefPrim <- classSize "def-base-prim" (defBaseMod (plus0 yId))
  unless (szDef > szDefPrim)
    (failCheck "def-base: trivial default arm did not inline")
  -- (-) a self-call scrutinee is not shallow: nothing inlines,
  -- so the trivial twin stays the smaller class.
  szSelf <- classSize "self-scrut" (selfScrutMod (MVar zId))
  szSelfPrim <- classSize "self-scrut-prim" (selfScrutMod (plus0 zId))
  unless (szSelf < szSelfPrim)
    (failCheck "self-scrut: non-shallow scrutinee unexpectedly inlined")
  -- (-) a duplicate literal behind a non-trivial arm with the
  -- same value never fires in the sibling, so nothing inlines
  -- (regression: the first trivial arm used to win here).
  szDup <- classSize "dup-base" (dupBaseMod (MVar zId))
  szDupPrim <- classSize "dup-base-prim" (dupBaseMod (plus0 zId))
  unless (szDup < szDupPrim)
    (failCheck "dup-base: shadowed duplicate literal unexpectedly inlined")
  -- (-) negative leg for the rejoin repair: a depth-0 nested
  -- call still refuses fail-closed even with a trivial base arm
  -- present (depth decline precedes any hit), so the repair did
  -- not buy assembly by weakening refusal/stack checks.
  expectRefused "depth-0"
    (mkMod (primCase (op2 "<=#" (arg xId) (arg yId)) (b "lw" ["int"] 10)
      [ litAlt 1 [] (MVar zId)
      , defAlt (primCase
          (MPureRecCall (top "takW") [arg xId, arg yId, arg zId] 0
            [MstgRep "int"])
          (b "rv" ["int"] 12) [defAlt (MVar xId)]) ]))
