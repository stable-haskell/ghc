-- SPDX-License-Identifier: Apache-2.0
-- | Triad for a generalized nonescaping @Int@ application inside
-- the strict invariant list fold, in its lambda-lifted top-level
-- form. The worker (leading invariant formal @seed@, list, strict
-- accumulator) runs the opaque higher-order step seen in
-- production:
--
-- * an unboxed temporary @s0 = x +# e@ over the captured
--   invariant field @x@ and the element field @e@, reboxed as
--   @sat2@;
-- * a reentrant local closure @sat3@ capturing exactly those
--   unboxed fields, whose body cases on its applied @x1@
--   argument and returns a reboxed pure-primop chain in @x@,
--   @e@ and the applied field @x2@;
-- * the same-module eta forwarder @applyPAP@: two lifted
--   formals, body exactly @g x@. The step cases on the @I#@
--   result of @applyPAP sat3 sat2@, finishes with one primop over
--   the accumulator field and the result field, reboxes, and
--   recurses with the unchanged invariant.
--
-- Positives link both @Thunk.strictFoldReady@ and
-- @Thunk.strictFoldApplyReady@ via 'lowerProductionArchive'
-- only, for the exact production arithmetic and for distinct
-- arithmetic over the same leaves: exactly one fresh alias
-- @I#@ operand (@sat2@, consumed once), exactly one local
-- reentrant closure, applied exactly once through the
-- saturated same-module eta forwarder, with every primop
-- intermediate (@s0@, @s4@..@s11@, @s12@) consumed exactly
-- once. Top binders and references (@applyPAP@ included)
-- carry qualified global keys.
-- Negatives must leave both markers absent or refuse
-- deterministically: the PAP escapes into the exit instead of
-- being applied once, the PAP is applied twice, the closure is
-- applied directly rather than through the forwarder, the
-- forwarder receives an aliased updatable closure of it, the
-- closure formal shadows the captured field, the forwarder
-- actuals are swapped or its row has the wrong arity, the
-- closure arithmetic is non-total (@quotInt\\#@) or impure
-- (a primcall), an intermediate is duplicated, the application
-- sits under a tick, the forwarder is called twice over two
-- fresh alias operands, a second distinct local closure is
-- bound, or the operand is a literal instead of the fresh
-- alias.
--
-- Regression (base 4e13d8055): 'foldArithmetic' admits only a
-- primop chain ending in the tail rebox, so the @let@-bound
-- closure and forwarder application fall back with no
-- @strictFoldReady@\/@strictFoldApplyReady@ linkage on the
-- exact shape. The @intCase@ signature and the @cfgReuse@\/
-- @cfgEscape@ guards also failed strict compilation at
-- c8d0caa89 (wrong-arity applications). At cbb700733 the
-- aliased-PAP negative bound the alias as an untyped
-- @MThunk (MVar sat3Id)@, refused as uninferrable result
-- reps instead of falling back; the alias is now a typed
-- updatable closure with @sat3@ declared free.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmStrictFoldApplyCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
typesId :: String -> String -> MstgIdent
typesId ns n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") ns n Nothing Nothing
topId :: String -> MstgIdent
topId n = MstgIdent (Just "main") (Just "StrictFoldApplyCheck") "v" n Nothing Nothing

nilCon, consCon, iCon, listTy, intTy :: MstgIdent
nilCon = typesId "d" "[]"; consCon = typesId "d" ":"; iCon = typesId "d" "I#"
listTy = typesId "t" "List"; intTy = typesId "t" "Int"
dataCon :: MstgIdent -> MstgIdent -> Integer -> Integer -> [String] -> MstgDataCon
dataCon c t tag ar rs = MstgDataCon c t tag ar (FieldReps (map MstgRep rs))
foldDataCons :: [MstgDataCon]
foldDataCons = [dataCon nilCon listTy 1 0 [], dataCon consCon listTy 2 2 ["lifted", "lifted"],
                dataCon iCon intTy 1 1 ["int"]]
foldTyCons :: [MstgTyCon]
foldTyCons = [MstgTyCon listTy [(nilCon, 1), (consCon, 2)], MstgTyCon intTy [(iCon, 1)]]
entryId, topGoId, topExitId, applyPAPId :: MstgIdent
entryId = MstgIdent (Just "main") (Just "StrictFoldApplyCheck") "v" "entry" Nothing Nothing
topGoId = topId "go1"; topExitId = topId "exit"; applyPAPId = topId "applyPAP"

list0Id, acc0Id, capId, vxId, exitAccId, exitIpvId :: MstgIdent
dsId, etaId, wildListId, yId, ysId, zId, aId, wildCapId :: MstgIdent
xId, wildHeadId, eId, tId, tailId, s0Id, sat2Id, sat3Id :: MstgIdent
x1Id, wildPapArgId, x2Id, y2Id, interId, papWildId, papWild2Id, y3Id, s13Id :: MstgIdent
s4Id, s5Id, s6Id, s7Id, s8Id, s9Id, s10Id, s11Id, aliasId :: MstgIdent
s0bId, sat2bId, sat3bId, x1bId, wildPapArgBId, x2bId, s4bId :: MstgIdent
fwdGId, fwdXId, fwdExtraId :: MstgIdent
list0Id = loc "list0" 0; acc0Id = loc "acc0" 1; capId = loc "seed" 2
vxId = loc "vx" 6; exitAccId = loc "etaE" 8; exitIpvId = loc "ei" 9
dsId = loc "ds" 11; etaId = loc "eta2" 12; wildListId = loc "wild1" 13
yId = loc "y" 14; ysId = loc "ys" 15; zId = loc "z" 16; aId = loc "ipv" 17
wildCapId = loc "wild2" 18; xId = loc "x" 19; wildHeadId = loc "wild3" 21
eId = loc "y1" 22; tId = loc "t" 29; tailId = loc "ts" 30
s0Id = loc "s0" 40; sat2Id = loc "sat2" 41; sat3Id = loc "sat3" 42
x1Id = loc "x1" 43; wildPapArgId = loc "wild4" 44; x2Id = loc "x2" 45
y2Id = loc "y2" 46; interId = loc "s12" 47; papWildId = loc "wild5" 48
papWild2Id = loc "wild6" 52
y3Id = loc "y3" 49; s13Id = loc "s13" 50; aliasId = loc "papAlias" 51
s4Id = loc "s4" 60; s5Id = loc "s5" 61; s6Id = loc "s6" 62
s7Id = loc "s7" 63; s8Id = loc "s8" 64; s9Id = loc "s9" 65
s10Id = loc "s10" 66; s11Id = loc "s11" 67
s0bId = loc "s0b" 73; sat2bId = loc "sat2b" 74; sat3bId = loc "sat3b" 75
x1bId = loc "x1b" 76; wildPapArgBId = loc "wild4b" 77; x2bId = loc "x2b" 78
s4bId = loc "s4b" 79
fwdGId = loc "g" 70; fwdXId = loc "x" 71; fwdExtraId = loc "extra" 72

binderFor :: MstgIdent -> [String] -> MstgBinder
binderFor ident reps = MstgBinder ident (map MstgRep reps) Nothing
arg :: MstgIdent -> MstgArg
arg = MVarArg
litArg :: String -> MstgArg
litArg n = MLitArg (NumberLit "int" n)
defCase :: MstgExpr -> MstgBinder -> MstgExpr -> MstgExpr
defCase scrut binder body =
  MCase scrut binder (MPrimAlt (MstgRep "int")) [MstgAlt MDefaultAlt [] body]
op2 :: String -> MstgArg -> MstgArg -> MstgExpr
op2 name a1 a2 = MOp (MPrimOp name) [a1, a2] [MstgRep "int"] Nothing
intCase :: MstgExpr -> MstgIdent -> MstgIdent -> MstgExpr -> MstgExpr
intCase scrut wild field body =
  MCase scrut (binderFor wild ["lifted"]) (MAlgAlt intTy)
    [MstgAlt (MDataAlt iCon) [binderFor field ["int"]] body]

data Cfg = Cfg
  { cfgAlt :: Bool, cfgEscape :: Bool, cfgReuse :: Bool, cfgDirect :: Bool
  , cfgAlias :: Bool, cfgShadow :: Bool, cfgQuot :: Bool, cfgImpure :: Bool
  , cfgTick :: Bool, cfgDup :: Bool, cfgSwap :: Bool, cfgFwdArity :: Bool
  , cfgLitOperand :: Bool, cfgTwoCalls :: Bool, cfgTwoClosures :: Bool }
baseCfg :: Cfg
baseCfg = Cfg False False False False False False False False False False False False
              False False False

tailLet :: MstgIdent -> MstgExpr
tailLet finalId =
  MLet False [MstgBind (binderFor tId ["lifted"])
                (MConRhs "current" iCon [arg finalId] Nothing)]
    (MCase (MVar ysId) (binderFor tailId ["lifted"]) (MAlgAlt listTy)
      [MstgAlt MDefaultAlt []
         (MApp topGoId [arg capId, arg tailId, arg tId])])

-- | Exact production closure arithmetic: captured and element
-- leaves repeat, the applied field enters once, every
-- intermediate (@s4@..@s11@) is consumed exactly once.
exactPapBody :: Cfg -> MstgExpr
exactPapBody cfg =
  let op10 = if cfgQuot cfg then "quotInt#" else "*#"
      step5 = if cfgImpure cfg
              then MOp (MPrimCall "raiseDivZero#" "ghc-internal")
                     [arg xId] [MstgRep "int"] Nothing
              else op2 "*#" (arg xId) (litArg "31")
      lastOp = if cfgDup cfg
               then op2 "+#" (arg s6Id) (arg s6Id)
               else op2 "+#" (arg s10Id) (arg s6Id)
  in defCase (op2 "*#" (litArg "104729") (arg eId)) (binderFor s4Id ["int"])
       (defCase step5 (binderFor s5Id ["int"])
         (defCase (op2 "+#" (arg s5Id) (arg s4Id)) (binderFor s6Id ["int"])
           (defCase (op2 "*#" (litArg "7919") (arg eId)) (binderFor s7Id ["int"])
             (defCase (op2 "+#" (arg xId) (arg s7Id)) (binderFor s8Id ["int"])
               (defCase (op2 "+#" (arg x2Id) (arg s8Id)) (binderFor s9Id ["int"])
                 (defCase (op2 op10 (arg s9Id) (litArg "33")) (binderFor s10Id ["int"])
                   (defCase lastOp (binderFor s11Id ["int"])
                     (MCon iCon [arg s11Id]))))))))

-- | Changed closure arithmetic over the same leaves.
altPapBody :: MstgExpr
altPapBody =
  defCase (op2 "xorI#" (arg x2Id) (litArg "7")) (binderFor s4Id ["int"])
    (defCase (op2 "andI#" (arg xId) (arg s4Id)) (binderFor s5Id ["int"])
      (defCase (op2 "orI#" (arg eId) (arg s5Id)) (binderFor s6Id ["int"])
        (defCase (op2 "-#" (arg eId) (arg s6Id)) (binderFor s7Id ["int"])
          (defCase (op2 "+#" (arg xId) (arg s7Id)) (binderFor s8Id ["int"])
            (MCon iCon [arg s8Id])))))

papArgId :: Cfg -> MstgIdent
papArgId cfg = if cfgShadow cfg then xId else x1Id

papBind :: Cfg -> MstgBind
papBind cfg = MstgBind (binderFor sat3Id ["lifted"])
  (MClosure "reentrant" "current" [xId, eId] [binderFor (papArgId cfg) ["lifted"]]
    (intCase (MVar (papArgId cfg)) wildPapArgId x2Id
       (if cfgAlt cfg then altPapBody else exactPapBody cfg))
    (Just [MstgRep "lifted"]) Nothing)

-- | A second, distinct local reentrant closure over the same
-- captured fields; bound but never applied in the two-closures
-- negative.
papBindB :: MstgBind
papBindB = MstgBind (binderFor sat3bId ["lifted"])
  (MClosure "reentrant" "current" [xId, eId] [binderFor x1bId ["lifted"]]
    (intCase (MVar x1bId) wildPapArgBId x2bId
       (defCase (op2 "+#" (arg x2bId) (arg eId)) (binderFor s4bId ["int"])
         (MCon iCon [arg s4bId])))
    (Just [MstgRep "lifted"]) Nothing)

appCallee :: Cfg -> MstgIdent
appCallee cfg = if cfgDirect cfg then sat3Id else applyPAPId

appArgs :: Cfg -> [MstgArg]
appArgs cfg
  | cfgSwap cfg = [arg sat2Id, arg sat3Id]
  | cfgDirect cfg = [arg sat2Id]
  | cfgLitOperand cfg = [arg sat3Id, litArg "7"]
  | cfgAlias cfg = [arg aliasId, arg sat2Id]
  | otherwise = [arg sat3Id, arg sat2Id]

finishExpr :: Cfg -> MstgExpr
finishExpr cfg
  | cfgTwoCalls cfg =
      intCase (MApp (appCallee cfg) [arg sat3Id, arg sat2Id]) papWildId y2Id
        (intCase (MApp (appCallee cfg) [arg sat3Id, arg sat2bId]) papWild2Id y3Id
          (defCase (op2 "+#" (arg aId) (arg y2Id)) (binderFor interId ["int"])
            (defCase (op2 "+#" (arg interId) (arg y3Id)) (binderFor s13Id ["int"])
              (tailLet s13Id))))
  | cfgReuse cfg =
      intCase (MApp (appCallee cfg) (appArgs cfg)) papWildId y2Id
        (intCase (MApp (appCallee cfg) (appArgs cfg)) papWild2Id y3Id
          (defCase (op2 "+#" (arg aId) (arg y2Id)) (binderFor interId ["int"])
            (defCase (op2 "+#" (arg interId) (arg y3Id)) (binderFor s13Id ["int"])
              (tailLet s13Id))))
  | otherwise =
      intCase (MApp (appCallee cfg) (appArgs cfg)) papWildId y2Id
        (defCase (op2 (if cfgAlt cfg then "-#" else "+#") (arg aId) (arg y2Id))
          (binderFor interId ["int"]) (tailLet interId))

-- | Second fresh alias operand (@sat2b@, from its own single-use
-- @s0b@ primop) for the two-calls negative; identity otherwise.
withExtraOperand :: Cfg -> MstgExpr -> MstgExpr
withExtraOperand cfg body
  | cfgTwoCalls cfg =
      defCase (op2 "+#" (arg eId) (arg xId)) (binderFor s0bId ["int"])
        (MLet False
          [MstgBind (binderFor sat2bId ["lifted"])
             (MConRhs "current" iCon [arg s0bId] Nothing)]
          body)
  | otherwise = body

-- | Second distinct local closure for the two-closures negative;
-- identity otherwise.
withSecondClosure :: Cfg -> MstgExpr -> MstgExpr
withSecondClosure cfg body
  | cfgTwoClosures cfg = MLet False [papBindB] body
  | otherwise = body

stepExpr :: Cfg -> MstgExpr
stepExpr cfg
  | cfgEscape cfg =
      MLet False [papBind cfg] (MApp topExitId [arg sat3Id])
  | cfgLitOperand cfg =
      MLet False [papBind cfg] (withSecondClosure cfg applied)
  | otherwise =
      defCase (op2 "+#" (arg xId) (arg eId)) (binderFor s0Id ["int"])
        (MLet False
          [MstgBind (binderFor sat2Id ["lifted"])
             (MConRhs "current" iCon [arg s0Id] Nothing)]
          (withExtraOperand cfg
             (withSecondClosure cfg (MLet False [papBind cfg] applied))))
  where
    applied
      | cfgTick cfg = MTick "StrictFoldApplyCheck" (finishExpr cfg)
      | cfgAlias cfg =
          MLet False [MstgBind (binderFor aliasId ["lifted"])
                        (MClosure "updatable" "current" [sat3Id] []
                           (MVar sat3Id) (Just [MstgRep "lifted"]) Nothing)]
            (finishExpr cfg)
      | otherwise = finishExpr cfg

goBody :: Cfg -> MstgExpr
goBody cfg =
  MCase (MVar dsId) (binderFor wildListId ["lifted"]) (MAlgAlt listTy)
    [MstgAlt (MDataAlt nilCon) [] (MApp topExitId [arg etaId]),
     MstgAlt (MDataAlt consCon) [binderFor yId ["lifted"], binderFor ysId ["lifted"]]
       (intCase (MVar etaId) zId aId
         (intCase (MVar capId) wildCapId xId
           (intCase (MVar yId) wildHeadId eId (stepExpr cfg))))]

exitBody :: MstgExpr
exitBody =
  MCase (MVar exitAccId) (binderFor vxId ["lifted"]) (MAlgAlt intTy)
    [MstgAlt (MDataAlt iCon) [binderFor exitIpvId ["int"]] (MVar vxId)]

topExitBind :: MstgBind
topExitBind = MstgBind (binderFor topExitId ["lifted"])
  (MClosure "jumped-to" "current" [] [binderFor exitAccId ["lifted"]]
    exitBody (Just [MstgRep "lifted"]) Nothing)

fwdBind :: Cfg -> MstgBind
fwdBind cfg = MstgBind (binderFor applyPAPId ["lifted"])
  (MClosure "reentrant" "dont-care" []
    ([binderFor fwdGId ["lifted"], binderFor fwdXId ["lifted"]]
       ++ [binderFor fwdExtraId ["lifted"] | cfgFwdArity cfg])
    (MApp fwdGId [arg fwdXId]) (Just [MstgRep "lifted"]) Nothing)

applyMod :: Cfg -> MstgModule
applyMod cfg = MstgModule
  { mstgUnit = "main", mstgName = "StrictFoldApplyCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = foldDataCons, mstgTyCons = foldTyCons, mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind], MBindGroup False [topExitBind],
                 MBindGroup False [fwdBind cfg], MBindGroup True [goBindFor cfg]] }
  where
    entryBind = MstgBind (MstgBinder entryId [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" []
        [binderFor list0Id ["lifted"], binderFor acc0Id ["lifted"],
         binderFor capId ["lifted"]]
        (MApp topGoId [arg capId, arg list0Id, arg acc0Id])
        (Just [MstgRep "lifted"]) Nothing)

goBindFor :: Cfg -> MstgBind
goBindFor cfg = MstgBind (binderFor topGoId ["lifted"])
  (MClosure "jumped-to" "current" [consCon, iCon, nilCon, topExitId, applyPAPId]
    [binderFor capId ["lifted"], binderFor dsId ["lifted"],
     binderFor etaId ["lifted"]]
    (goBody cfg) (Just [MstgRep "lifted"]) Nothing)

runMod :: Cfg -> Either String ProductionProgram
runMod cfg = case lowerProductionArchive [applyMod cfg] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram "StrictFoldApplyCheck" classes)

hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = any (isInfixOf entry . BS.unpack . snd) (prodClasses prog)
  where
    bytes = map (fromIntegral . ord :: Char -> Word8) needle
    entry = [1, fromIntegral (length bytes `div` 256),
             fromIntegral (length bytes `mod` 256)] ++ bytes
hasMarker :: ProductionProgram -> Bool
hasMarker prog = hasUtf8 "strictFoldReady" prog
  && hasUtf8 "strictFoldApplyReady" prog && hasUtf8 "(Lghcjvm/rts/Fiber;)Z" prog
hasAnyMarker :: ProductionProgram -> Bool
hasAnyMarker prog = hasUtf8 "strictFoldReady" prog
  || hasUtf8 "strictFoldApplyReady" prog
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectFast :: String -> Cfg -> IO ()
expectFast label cfg = case runMod cfg of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasMarker prog)
    (failCheck (label ++ " emitted no strictFoldReady/strictFoldApplyReady linkage"))
expectGuest :: String -> Cfg -> IO ()
expectGuest label cfg = case runMod cfg of
  Left why -> failCheck (label ++ " refused instead of guest fallback: " ++ why)
  Right prog -> unless (not (hasAnyMarker prog))
    (failCheck (label ++ " unexpectedly emitted strict-fold linkage"))
expectNoMarker :: String -> Cfg -> IO ()
expectNoMarker label cfg = case runMod cfg of
  Left _ -> pure ()
  Right prog -> unless (not (hasAnyMarker prog))
    (failCheck (label ++ " unexpectedly emitted strict-fold linkage"))

main :: IO ()
main = do
  expectFast "+regression-exact-pap" baseCfg
  expectFast "+changed-arith-pap" baseCfg { cfgAlt = True }
  expectGuest "-pap-escapes-to-exit" baseCfg { cfgEscape = True }
  expectGuest "-pap-applied-twice" baseCfg { cfgReuse = True }
  expectNoMarker "-forwarder-called-twice-two-operands" baseCfg { cfgTwoCalls = True }
  expectNoMarker "-two-local-closures" baseCfg { cfgTwoClosures = True }
  expectNoMarker "-literal-pap-operand" baseCfg { cfgLitOperand = True }
  expectGuest "-direct-closure-callee" baseCfg { cfgDirect = True }
  expectGuest "-forwarder-aliased-pap" baseCfg { cfgAlias = True }
  expectGuest "-non-total-quot-in-pap" baseCfg { cfgQuot = True }
  expectGuest "-duplicate-intermediate-in-pap" baseCfg { cfgDup = True }
  expectNoMarker "-shadowed-pap-formal" baseCfg { cfgShadow = True }
  expectNoMarker "-impure-primcall-in-pap" baseCfg { cfgImpure = True }
  expectNoMarker "-tick-around-application" baseCfg { cfgTick = True }
  expectNoMarker "-forwarder-actuals-swapped" baseCfg { cfgSwap = True }
  expectNoMarker "-forwarder-wrong-arity" baseCfg { cfgFwdArity = True }
  putStrLn "JvmStrictFoldApplyCheck ok=16"
