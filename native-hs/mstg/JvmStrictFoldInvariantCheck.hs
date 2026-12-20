-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the JVM strict list fold over one lifted captured
-- invariant. Check both production shapes of the same loop.
--
-- * Local join with three free variables
--   (itself, @seed@ and @exit@), @[]@ to @exit acc@, @:@ over @I#@
-- accumulator\/captured\/element fields, pure @int@ primops, lazy
-- @I#@ rebox, evaluated tail-case backedge. Captured and
-- element leaves may repeat; intermediates may not. The @exit@
-- join is capture-free (the @$llLift2@ shape: datacon frees
-- only), so join expansion injects no @done@ binder into the
-- worker prefix; with a capturing exit the prefix is
-- @[done,seed]@ and neither the join proof nor the
-- invariant-or-exit prefix guard can hold.
-- * At module scope, lambda lifting makes the exit and
--   worker separate top-level bindings. The worker takes
--   @[seed,ds,eta2]@ with the invariant first, self-call
--   repeating @seed@ as its first argument, exit free in the
--   worker. Top binders and every top reference carry qualified
--   global keys ('topGoId', 'topExitId'), distinct from the LNE
--   locals of the same names: the archive check admits a top
--   closure only when every free reference is a qualified
--   global. Positives link @Thunk.strictFoldReady@ via
--   'lowerProductionArchive' only. A plain two-formal top worker
--   (@[ds,eta2]@, no invariant case) pins the unchanged
--   no-invariant admission.
-- Regression (base 5ccafaeb9): one-cap gate, "+regression" has no
-- linkage. Negatives: duplicate or unused intermediate, impure
-- primcall, @quotInt#@, shadowed field binder, formal\/field rep
-- deviations, @Char@ captured case, escape into @[]@ arm, second
-- invariant, changed invariant scrutinee, and (top form) changed,
-- swapped or aliased-through-a-thunk invariant self-call operand
-- or shadowed captured field. Plain top negatives repeat the
-- element leaf, leave the accumulator unused, or stretch the
-- plain worker to three formals with no invariant case.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmStrictFoldInvariantCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import MstgOptGeneral (lambdaLift)
import JvmProductionLower (ProductionProgram (..), lowerProductionArchive)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)
typesId :: String -> String -> MstgIdent
typesId ns n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types") ns n Nothing Nothing

nilCon, consCon, iCon, cCon, listTy, intTy, charTy :: MstgIdent
nilCon = typesId "d" "[]"; consCon = typesId "d" ":"; iCon = typesId "d" "I#"
cCon = typesId "d" "C#"; listTy = typesId "t" "List"; intTy = typesId "t" "Int"
charTy = typesId "t" "Char"
dataCon :: MstgIdent -> MstgIdent -> Integer -> Integer -> [String] -> MstgDataCon
dataCon c t tag ar rs = MstgDataCon c t tag ar (FieldReps (map MstgRep rs))
foldDataCons :: [MstgDataCon]
foldDataCons = [dataCon nilCon listTy 1 0 [], dataCon consCon listTy 2 2 ["lifted", "lifted"],
                dataCon iCon intTy 1 1 ["int"], dataCon cCon charTy 1 1 ["word"]]
foldTyCons :: [MstgTyCon]
foldTyCons = [MstgTyCon listTy [(nilCon, 1), (consCon, 2)], MstgTyCon intTy [(iCon, 1)],
              MstgTyCon charTy [(cCon, 1)]]
entryId :: MstgIdent
entryId = MstgIdent (Just "main") (Just "StrictFoldInvariantCheck") "v" "entry" Nothing Nothing
topId :: String -> MstgIdent
topId n = MstgIdent (Just "main") (Just "StrictFoldInvariantCheck") "v" n Nothing Nothing

-- | Qualified global keys for top binders only; the LNE worker
-- and exit keep their local keys ('goId', 'exitId').
topGoId, topExitId :: MstgIdent
topGoId = topId "go1"; topExitId = topId "exit"

list0Id, acc0Id, capId, cap2Id, vxId, exitId, exitAccId :: MstgIdent
exitIpvId, goId, dsId, etaId, wildListId, yId, ysId, zId, aId :: MstgIdent
wildCapId, iId, i2Id, wildHeadId, eId, s1Id, s2Id, s3Id, s4Id, s5Id, s6Id :: MstgIdent
tId, tailId, aliasId :: MstgIdent
list0Id = loc "list0" 0; acc0Id = loc "acc0" 1; capId = loc "seed" 2
cap2Id = loc "seed2" 3; vxId = loc "vx" 6; exitId = loc "exit" 7
exitAccId = loc "etaE" 8
exitIpvId = loc "ei" 9; goId = loc "go1" 10; dsId = loc "ds" 11
etaId = loc "eta2" 12; wildListId = loc "wild1" 13; yId = loc "y" 14
ysId = loc "ys" 15; zId = loc "z" 16; aId = loc "a" 17
wildCapId = loc "wild2" 18; iId = loc "x" 19; i2Id = loc "x2" 20
wildHeadId = loc "wild3" 21; eId = loc "e" 22; s1Id = loc "s1" 23
s2Id = loc "s2" 24; s3Id = loc "s3" 25; s4Id = loc "s4" 26
s5Id = loc "s5" 27; s6Id = loc "s6" 28; tId = loc "t" 29; tailId = loc "ts" 30
aliasId = loc "invAlias" 31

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

data Cfg = Cfg
  { cfgAlt :: Bool, cfgDup :: Bool, cfgImpure :: Bool, cfgQuot :: Bool
  , cfgShadow :: Bool, cfgCapRep :: String, cfgCapFieldRep :: String
  , cfgCapAlt :: Bool, cfgEscape :: Bool, cfgTwoCaps :: Bool
  , cfgInvScrut :: Bool, cfgTop :: Bool, cfgTopInvChanged :: Bool
  , cfgUnused :: Bool, cfgTopSwap :: Bool, cfgTopAlias :: Bool
  , cfgPlain :: Bool, cfgPlainMod3 :: Bool, cfgPlainFault :: Int }
baseCfg :: Cfg
baseCfg = Cfg False False False False False "lifted" "int" False False False
              False False False False False False False False 0

-- | Worker\/exit keys for the shape under test: qualified top
-- globals for top and plain modules, the original locals for
-- the LNE shape.
goRef, exitRef :: Cfg -> MstgIdent
goRef cfg = if cfgTop cfg || cfgPlain cfg then topGoId else goId
exitRef cfg = if cfgTop cfg || cfgPlain cfg then topExitId else exitId

tailLet :: Cfg -> MstgIdent -> MstgExpr
tailLet cfg finalId =
  let core = MLet False [MstgBind (binderFor tId ["lifted"])
                (MConRhs "current" iCon [arg finalId] Nothing)]
               (MCase (MVar ysId) (binderFor tailId ["lifted"]) (MAlgAlt listTy)
                 [MstgAlt MDefaultAlt [] (MApp (goRef cfg) (selfArgs cfg))])
  in if cfgTopAlias cfg
     then MLet False [MstgBind (binderFor aliasId ["lifted"])
                        (MThunk (MVar capId))] core
     else core
  where
    selfArgs c
      | cfgTopSwap c = [arg tailId, arg capId, arg tId]
      | cfgTopAlias c = [arg aliasId, arg tailId, arg tId]
      | cfgTop c =
          [arg (if cfgTopInvChanged c then etaId else capId)
          , arg tailId, arg tId]
      | otherwise = [arg tailId, arg tId]

capFieldId :: Cfg -> MstgIdent
capFieldId cfg = if cfgShadow cfg then aId else iId
useI :: Cfg -> MstgArg
useI cfg = arg (capFieldId cfg)
useI1 :: Cfg -> MstgArg
useI1 cfg = if cfgTwoCaps cfg then arg i2Id else useI cfg

-- | LNE-shaped chain: captured and element leaves repeat;
-- every intermediate (@s1@..@s6@) is consumed exactly once, in
-- the single-use chain @s5 = s2 +# s4@, @s6 = op a s5@, and
-- @acc@ enters once at the end. The duplicate leg differs by
-- that one final operand alone: already-consumed @s4@ in place
-- of @a@. The unused leg keeps the earlier graph verbatim, in
-- which @s2@ is built but never consumed.
baseArith :: Cfg -> MstgExpr
baseArith cfg =
  let op5 = if cfgQuot cfg then "quotInt#" else "+#"
      step2 = if cfgImpure cfg
              then MOp (MPrimCall "raiseDivZero#" "ghc-internal")
                     [arg s1Id] [MstgRep "int"] Nothing
              else op2 "+#" (arg eId) (arg s1Id)
      after4 = defCase (op2 "+#" (arg s2Id) (arg s4Id)) (binderFor s5Id ["int"])
                 (defCase (if cfgDup cfg
                           then op2 "+#" (arg s4Id) (arg s5Id)
                           else op2 op5 (arg aId) (arg s5Id))
                    (binderFor s6Id ["int"]) (tailLet cfg s6Id))
      unusedAfter4 = defCase (op2 op5 (arg aId) (arg s4Id)) (binderFor s5Id ["int"])
                       (tailLet cfg s5Id)
  in defCase (op2 "*#" (useI1 cfg) (litArg "31")) (binderFor s1Id ["int"])
       (defCase step2 (binderFor s2Id ["int"])
         (defCase (op2 "*#" (litArg "7919") (arg eId)) (binderFor s3Id ["int"])
           (defCase (op2 "+#" (useI cfg) (arg s3Id)) (binderFor s4Id ["int"])
             (if cfgUnused cfg then unusedAfter4 else after4))))

-- | Different arithmetic over the same leaves: xor\/and\/or\/minus,
-- captured and element leaves again repeated, intermediates once.
altArith :: Cfg -> MstgExpr
altArith cfg =
  defCase (op2 "xorI#" (arg eId) (litArg "7")) (binderFor s1Id ["int"])
    (defCase (op2 "andI#" (useI cfg) (arg s1Id)) (binderFor s2Id ["int"])
      (defCase (op2 "orI#" (arg eId) (arg s2Id)) (binderFor s3Id ["int"])
        (defCase (op2 "-#" (useI cfg) (arg s3Id)) (binderFor s4Id ["int"])
          (defCase (op2 "+#" (arg aId) (arg s4Id)) (binderFor s5Id ["int"]) (tailLet cfg s5Id)))))

arith :: Cfg -> MstgExpr
arith cfg = if cfgAlt cfg then altArith cfg else baseArith cfg

headCase :: Cfg -> MstgExpr
headCase cfg =
  MCase (MVar yId) (binderFor wildHeadId ["lifted"]) (MAlgAlt intTy)
    [MstgAlt (MDataAlt iCon) [binderFor eId ["int"]] (arith cfg)]

capCase :: Cfg -> MstgExpr
capCase cfg
  | cfgCapAlt cfg =
      MCase (MVar capId) (binderFor wildCapId ["lifted"]) (MAlgAlt charTy)
        [MstgAlt (MDataAlt cCon) [binderFor iId ["word"]] (headCase cfg)]
  | cfgTwoCaps cfg =
      MCase (MVar capId) (binderFor wildCapId ["lifted"]) (MAlgAlt intTy)
        [MstgAlt (MDataAlt iCon) [binderFor (capFieldId cfg) [cfgCapFieldRep cfg]]
           (MCase (MVar cap2Id) (binderFor wildHeadId ["lifted"]) (MAlgAlt intTy)
             [MstgAlt (MDataAlt iCon) [binderFor i2Id ["int"]] (headCase cfg)])]
  | otherwise =
      MCase (MVar (if cfgInvScrut cfg then etaId else capId))
        (binderFor wildCapId ["lifted"]) (MAlgAlt intTy)
        [MstgAlt (MDataAlt iCon) [binderFor (capFieldId cfg) [cfgCapFieldRep cfg]] (headCase cfg)]

goBody :: Cfg -> MstgExpr
goBody cfg =
  MCase (MVar dsId) (binderFor wildListId ["lifted"]) (MAlgAlt listTy)
    [MstgAlt (MDataAlt nilCon) [] nilBody,
     MstgAlt (MDataAlt consCon) [binderFor yId ["lifted"], binderFor ysId ["lifted"]]
       (MCase (MVar etaId) (binderFor zId ["lifted"]) (MAlgAlt intTy)
         [MstgAlt (MDataAlt iCon) [binderFor aId ["int"]] (capCase cfg)])]
  where
    nilBody = MApp (exitRef cfg) [arg (if cfgEscape cfg then capId else etaId)]

goFrees :: Cfg -> [MstgIdent]
goFrees cfg = [goId, capId] ++ [cap2Id | cfgTwoCaps cfg] ++ [exitId]
goBind :: Cfg -> MstgBind
goBind cfg = MstgBind (binderFor goId ["lifted"])
  (MClosure "jumped-to" "current" (goFrees cfg)
    [binderFor dsId ["lifted"], binderFor etaId ["lifted"]]
    (goBody cfg) (Just [MstgRep "lifted"]) Nothing)

-- | Capture-free exit (production @$llLift2@ kind): no local
-- captures, so the worker prefix carries the exit itself, never
-- an expanded capture of the exit.
exitBody :: MstgExpr
exitBody =
  MCase (MVar exitAccId) (binderFor vxId ["lifted"]) (MAlgAlt intTy)
    [MstgAlt (MDataAlt iCon) [binderFor exitIpvId ["int"]] (MVar vxId)]

exitBind :: MstgBind
exitBind = MstgBind (binderFor exitId ["lifted"])
  (MClosure "jumped-to" "current" [] [binderFor exitAccId ["lifted"]]
    exitBody (Just [MstgRep "lifted"]) Nothing)

topExitBind :: MstgBind
topExitBind = MstgBind (binderFor topExitId ["lifted"])
  (MClosure "jumped-to" "current" [] [binderFor exitAccId ["lifted"]]
    exitBody (Just [MstgRep "lifted"]) Nothing)

goTopBind :: Cfg -> MstgBind
goTopBind cfg = MstgBind (binderFor topGoId ["lifted"])
  (MClosure "jumped-to" "current" [nilCon, consCon, iCon, topExitId]
    [binderFor capId ["lifted"], binderFor dsId ["lifted"],
     binderFor etaId ["lifted"]]
    (goBody cfg) (Just [MstgRep "lifted"]) Nothing)

entryArgs :: Cfg -> [MstgBinder]
entryArgs cfg = [binderFor list0Id ["lifted"], binderFor acc0Id ["lifted"],
                 binderFor capId [cfgCapRep cfg]]
  ++ [binderFor cap2Id ["lifted"] | cfgTwoCaps cfg]

foldMod :: Cfg -> MstgModule
foldMod cfg = MstgModule
  { mstgUnit = "main", mstgName = "StrictFoldInvariantCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = foldDataCons, mstgTyCons = foldTyCons, mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder entryId [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (entryArgs cfg)
        (MLetNoEscape False [exitBind] goLet)
        (Just [MstgRep "lifted"]) Nothing)
    goLet = MLetNoEscape True [goBind cfg] (MApp goId [arg list0Id, arg acc0Id])

-- | Three-argument top module form (@$llLift4@ kind): entry,
-- capture-free exit and recursive worker as top binds; the
-- entry call and every self-call repeat the invariant as the
-- first argument.
foldModTop :: Cfg -> MstgModule
foldModTop cfg = MstgModule
  { mstgUnit = "main", mstgName = "StrictFoldInvariantCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = foldDataCons, mstgTyCons = foldTyCons, mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind], MBindGroup False [topExitBind],
                 MBindGroup True [goTopBind cfg]] }
  where
    entryBind = MstgBind (MstgBinder entryId [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (entryArgs cfg)
        (MApp topGoId [arg capId, arg list0Id, arg acc0Id])
        (Just [MstgRep "lifted"]) Nothing)

-- | Plain top module (no invariant): two-formal worker
-- @[ds,eta2]@, or with 'cfgPlainMod3' a leading @seed@ formal
-- the body never scrutinizes. 'cfgPlainFault': 0 consumes each
-- leaf once, 1 repeats the element leaf, 2 leaves the
-- accumulator unused.
plainTail :: Cfg -> MstgIdent -> MstgExpr
plainTail cfg finalId =
  MLet False [MstgBind (binderFor tId ["lifted"])
                (MConRhs "current" iCon [arg finalId] Nothing)]
    (MCase (MVar ysId) (binderFor tailId ["lifted"]) (MAlgAlt listTy)
      [MstgAlt MDefaultAlt []
         (MApp topGoId ([arg capId | cfgPlainMod3 cfg] ++ [arg tailId, arg tId]))])

plainArith :: Cfg -> MstgExpr
plainArith cfg
  | cfgPlainFault cfg == 1 =
      defCase (op2 "*#" (arg eId) (litArg "31")) (binderFor s1Id ["int"])
        (defCase (op2 "+#" (arg aId) (arg s1Id)) (binderFor s2Id ["int"])
          (defCase (op2 "+#" (arg eId) (arg s2Id)) (binderFor s3Id ["int"])
            (plainTail cfg s3Id)))
  | cfgPlainFault cfg == 2 =
      defCase (op2 "*#" (arg eId) (litArg "31")) (binderFor s1Id ["int"])
        (plainTail cfg s1Id)
  | otherwise =
      defCase (op2 "*#" (arg eId) (litArg "31")) (binderFor s1Id ["int"])
        (defCase (op2 "+#" (arg aId) (arg s1Id)) (binderFor s2Id ["int"])
          (plainTail cfg s2Id))

plainGoBody :: Cfg -> MstgExpr
plainGoBody cfg =
  MCase (MVar dsId) (binderFor wildListId ["lifted"]) (MAlgAlt listTy)
    [MstgAlt (MDataAlt nilCon) [] (MApp topExitId [arg etaId]),
     MstgAlt (MDataAlt consCon) [binderFor yId ["lifted"], binderFor ysId ["lifted"]]
       (MCase (MVar etaId) (binderFor zId ["lifted"]) (MAlgAlt intTy)
         [MstgAlt (MDataAlt iCon) [binderFor aId ["int"]]
           (MCase (MVar yId) (binderFor wildHeadId ["lifted"]) (MAlgAlt intTy)
             [MstgAlt (MDataAlt iCon) [binderFor eId ["int"]] (plainArith cfg)])])]

plainWorkerBind :: Cfg -> MstgBind
plainWorkerBind cfg = MstgBind (binderFor topGoId ["lifted"])
  (MClosure "jumped-to" "current" [nilCon, consCon, iCon, topExitId]
    ([binderFor capId ["lifted"] | cfgPlainMod3 cfg]
      ++ [binderFor dsId ["lifted"], binderFor etaId ["lifted"]])
    (plainGoBody cfg) (Just [MstgRep "lifted"]) Nothing)

plainEntryBind :: Cfg -> MstgBind
plainEntryBind cfg = MstgBind (MstgBinder entryId [MstgRep "lifted"] (Just False))
  (MClosure "reentrant" "dont-care" []
    ([binderFor list0Id ["lifted"], binderFor acc0Id ["lifted"]]
      ++ [binderFor capId ["lifted"] | cfgPlainMod3 cfg])
    (MApp topGoId
       ([arg capId | cfgPlainMod3 cfg] ++ [arg list0Id, arg acc0Id]))
    (Just [MstgRep "lifted"]) Nothing)

foldModPlain :: Cfg -> MstgModule
foldModPlain cfg = MstgModule
  { mstgUnit = "main", mstgName = "StrictFoldInvariantCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = foldDataCons, mstgTyCons = foldTyCons, mstgExternals = []
  , mstgItems = [MBindGroup False [plainEntryBind cfg],
                 MBindGroup False [topExitBind],
                 MBindGroup True [plainWorkerBind cfg]] }

runMod :: Cfg -> Either String ProductionProgram
runMod cfg = case lowerProductionArchive [foldMod cfg] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram "StrictFoldInvariantCheck" classes)

runModTop :: Cfg -> Either String ProductionProgram
runModTop cfg = case lowerProductionArchive [foldModTop cfg] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram "StrictFoldInvariantCheck" classes)

runModPlain :: Cfg -> Either String ProductionProgram
runModPlain cfg = case lowerProductionArchive [foldModPlain cfg] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram "StrictFoldInvariantCheck" classes)

hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = any (isInfixOf entry . BS.unpack . snd) (prodClasses prog)
  where
    bytes = map (fromIntegral . ord :: Char -> Word8) needle
    entry = [1, fromIntegral (length bytes `div` 256),
             fromIntegral (length bytes `mod` 256)] ++ bytes
hasMarker :: ProductionProgram -> Bool
hasMarker prog = hasUtf8 "strictFoldReady" prog && hasUtf8 "(Lghcjvm/rts/Fiber;)Z" prog
failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure
expectFast :: String -> Cfg -> IO ()
expectFast label cfg = case runMod cfg of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasMarker prog) (failCheck (label ++ " emitted no strictFoldReady linkage"))
expectGuest :: String -> Cfg -> IO ()
expectGuest label cfg = case runMod cfg of
  Left why -> failCheck (label ++ " refused instead of guest fallback: " ++ why)
  Right prog -> unless (not (hasUtf8 "strictFoldReady" prog))
    (failCheck (label ++ " unexpectedly emitted strictFoldReady linkage"))
expectNoMarker :: String -> Cfg -> IO ()
expectNoMarker label cfg = case runMod cfg of
  Left _ -> pure ()
  Right prog -> unless (not (hasUtf8 "strictFoldReady" prog))
    (failCheck (label ++ " unexpectedly emitted strictFoldReady linkage"))
expectFastTop :: String -> Cfg -> IO ()
expectFastTop label cfg = case runModTop cfg of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasMarker prog) (failCheck (label ++ " emitted no strictFoldReady linkage"))
expectGuestTop :: String -> Cfg -> IO ()
expectGuestTop label cfg = case runModTop cfg of
  Left why -> failCheck (label ++ " refused instead of guest fallback: " ++ why)
  Right prog -> unless (not (hasUtf8 "strictFoldReady" prog))
    (failCheck (label ++ " unexpectedly emitted strictFoldReady linkage"))
expectNoMarkerTop :: String -> Cfg -> IO ()
expectNoMarkerTop label cfg = case runModTop cfg of
  Left _ -> pure ()
  Right prog -> unless (not (hasUtf8 "strictFoldReady" prog))
    (failCheck (label ++ " unexpectedly emitted strictFoldReady linkage"))
expectFastPlain :: String -> Cfg -> IO ()
expectFastPlain label cfg = case runModPlain cfg of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasMarker prog) (failCheck (label ++ " emitted no strictFoldReady linkage"))
expectNoMarkerPlain :: String -> Cfg -> IO ()
expectNoMarkerPlain label cfg = case runModPlain cfg of
  Left _ -> pure ()
  Right prog -> unless (not (hasUtf8 "strictFoldReady" prog))
    (failCheck (label ++ " unexpectedly emitted strictFoldReady linkage"))
checkLifted :: String -> Cfg -> Bool -> IO ()
checkLifted label cfg expected = do
  let lifted = lambdaLift (foldMod cfg)
      helpers = [() | MBindGroup True bs <- mstgItems lifted,
                      MstgBind _ (MClosure "jumped-to" _ _ _ _ _ _) <- bs]
  unless (not (null helpers)) (failCheck (label ++ " did not lift the recursive join"))
  case lowerProductionArchive [lifted] of
    Left why -> failCheck (label ++ " refused: " ++ why)
    Right (classes, _) -> do
      let program = ProductionProgram "StrictFoldInvariantCheck" classes
      if expected
        then unless (hasMarker program) (failCheck (label ++ " lost strictFoldReady after lambdaLift"))
        else unless (not (hasUtf8 "strictFoldReady" program))
               (failCheck (label ++ " optimized ineligible lifted join"))

main :: IO ()
main = do
  expectFast "+regression-lne" baseCfg
  expectFast "+alt-arith" baseCfg { cfgAlt = True }
  expectGuest "-duplicate-intermediate" baseCfg { cfgDup = True }
  expectGuest "-unused-intermediate" baseCfg { cfgUnused = True }
  expectNoMarker "-impure-primcall" baseCfg { cfgImpure = True }
  expectGuest "-non-total-quot" baseCfg { cfgQuot = True }
  expectGuest "-shadowed-cap-field" baseCfg { cfgShadow = True }
  expectNoMarker "-cap-formal-rep-int" baseCfg { cfgCapRep = "int" }
  expectNoMarker "-cap-field-rep-lifted" baseCfg { cfgCapFieldRep = "lifted" }
  expectNoMarker "-cap-char-case" baseCfg { cfgCapAlt = True }
  expectGuest "-cap-escapes-nil-arm" baseCfg { cfgEscape = True }
  expectGuest "-second-captured-invariant" baseCfg { cfgTwoCaps = True }
  expectGuest "-inv-scrutinee-changed" baseCfg { cfgInvScrut = True }
  expectFastTop "+top-regression-3arg" baseCfg { cfgTop = True }
  expectFastTop "+top-alt-arith" baseCfg { cfgTop = True, cfgAlt = True }
  expectGuestTop "-top-inv-operand-changed"
    baseCfg { cfgTop = True, cfgTopInvChanged = True }
  expectGuestTop "-top-inv-scrutinee-changed"
    baseCfg { cfgTop = True, cfgInvScrut = True }
  expectNoMarkerTop "-top-shadowed-cap-field"
    baseCfg { cfgTop = True, cfgShadow = True }
  expectNoMarkerTop "-top-inv-swapped"
    baseCfg { cfgTop = True, cfgTopSwap = True }
  expectNoMarkerTop "-top-inv-aliased"
    baseCfg { cfgTop = True, cfgTopAlias = True }
  expectFastPlain "+plain-top-2formal" baseCfg { cfgPlain = True }
  expectNoMarkerPlain "-plain-repeated-elem"
    baseCfg { cfgPlain = True, cfgPlainFault = 1 }
  expectNoMarkerPlain "-plain-unused-acc"
    baseCfg { cfgPlain = True, cfgPlainFault = 2 }
  expectNoMarkerPlain "-plain-mod3-noninvariant"
    baseCfg { cfgPlain = True, cfgPlainMod3 = True }
  checkLifted "+lifted-regression" baseCfg True
  checkLifted "-lifted-duplicate-intermediate" baseCfg { cfgDup = True } False
  putStrLn "JvmStrictFoldInvariantCheck ok=26"
