-- SPDX-License-Identifier: Apache-2.0
-- | Triad for the production JVM strict list-fold accumulator
-- (Note [Strict list fold] in the production emitter work): a
-- recursively jumped-to @let-no-escape@ worker over a lifted list
-- formal and a lifted @Int@ accumulator formal, capturing only
-- itself and the shared @exit@ join, casing @[]@ to @exit acc@ and
-- @:@ over boxed @I#@ accumulator and boxed @C#@\/@I#@ element
-- fields through pure total @int@ primops to a lazy @I#@ rebox and
-- an evaluated tail-case recursive self-backedge, must link
-- @ghcjvm\/rts\/Thunk.strictFoldReady@ @(Fiber;)Z@ through the
-- public emitter ('lowerProductionArchive') only, leaving the
-- original worker as the exact resume fallback.
--
-- * Regression (pre-fix reproducer on base d571ae1a8): no
--   @strictFoldReady@ linkage exists in the tree, so every "+"
--   leg below fails on the base emitter while the "-" legs
--   already lower on the guest fallback.
-- * Positive: the exact dump shape (@ord#@, @+#@, @-#@, literal
--   48), alternate literals with swapped pure-op order, and the
--   same shape over an @I#@ element all link the marker.
-- * Negative (declines never link the marker): an extra captured
--   formal, a shared element operand, a slack accumulator, an
--   unshared @exit@, a plain recursive let in place of
--   @let-no-escape@, and a non-total @quotInt#@ step lower on the
--   guest fallback with no marker; an effectful primcall step,
--   mismatched accumulator\/element field reps, and a spoofed
--   @:@ constructor identity never link the marker (refusal or
--   guest fallback).
--
-- No production change ships with this check: the emitter half
-- (inline local accumulator, per-iteration @strictFoldReady@
-- gate, resume at the original worker) lands separately against
-- these legs.
--
-- Standalone: ghc --make -inative-hs/mstg -inative-hs/driver
-- -inative-hs/jstg JvmStrictFoldCheck.hs
module Main (main) where

import Control.Monad (unless)
import Data.Char (ord)
import Data.List (isInfixOf)
import Data.Word (Word8)
import qualified Data.ByteString as BS
import MstgAst
import MstgOptGeneral (lambdaLift)
import JvmProductionLower
  ( ProductionProgram (..), lowerProductionArchive )
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

loc :: String -> Integer -> MstgIdent
loc n o = MstgIdent Nothing Nothing "v" n Nothing (Just o)

typesId :: String -> String -> MstgIdent
typesId ns n = MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Types")
  ns n Nothing Nothing

nilCon, consCon, iCon, cCon, listTy, intTy, charTy :: MstgIdent
nilCon = typesId "d" "[]"
consCon = typesId "d" ":"
iCon = typesId "d" "I#"
cCon = typesId "d" "C#"
listTy = typesId "t" "List"
intTy = typesId "t" "Int"
charTy = typesId "t" "Char"

spoofCons :: MstgIdent
spoofCons = MstgIdent (Just "ghc-interna1") (Just "GHC.Internal.Types")
  "d" ":" Nothing Nothing

dataCon :: MstgIdent -> MstgIdent -> Integer -> Integer -> [String] -> MstgDataCon
dataCon c t tag ar rs = MstgDataCon c t tag ar (FieldReps (map MstgRep rs))

foldDataCons :: [MstgDataCon]
foldDataCons =
  [ dataCon nilCon listTy 1 0 []
  , dataCon consCon listTy 2 2 ["lifted", "lifted"]
  , dataCon iCon intTy 1 1 ["int"]
  , dataCon cCon charTy 1 1 ["word"] ]

foldTyCons :: [MstgTyCon]
foldTyCons =
  [ MstgTyCon listTy [(nilCon, 1), (consCon, 2)]
  , MstgTyCon intTy [(iCon, 1)]
  , MstgTyCon charTy [(cCon, 1)] ]

entryId :: MstgIdent
entryId = MstgIdent (Just "main") (Just "StrictFoldCheck") "v" "entry"
  Nothing Nothing

list0Id, acc0Id, extraId, doneId, doneValId, vxId, exitId, exitAccId :: MstgIdent
exitIpvId, go1Id, dsId, etaId, wildListId, yId, ysFieldId, zId :: MstgIdent
ipvId, wildCharId, cId, ordBId, step1Id, step2Id, sharedId, tId :: MstgIdent
tailId, iyId :: MstgIdent
list0Id = loc "list0" 0
acc0Id = loc "acc0" 1
extraId = loc "extra" 2
doneId = loc "done" 3
doneValId = loc "v" 4
vxId = loc "vx" 5
exitId = loc "exit" 6
exitAccId = loc "etaE" 7
exitIpvId = loc "ei" 8
go1Id = loc "go1" 9
dsId = loc "ds" 10
etaId = loc "eta2" 11
wildListId = loc "wild4" 12
yId = loc "y" 13
ysFieldId = loc "ys" 14
zId = loc "z" 15
ipvId = loc "ipv2" 16
wildCharId = loc "wild5" 17
cId = loc "c#" 18
ordBId = loc "w16" 19
step1Id = loc "w17" 20
step2Id = loc "w18" 21
sharedId = loc "w20" 22
tId = loc "w19" 23
tailId = loc "ys" 24
iyId = loc "iy" 25

binderFor :: MstgIdent -> [String] -> MstgBinder
binderFor ident reps = MstgBinder ident (map MstgRep reps) Nothing

arg :: MstgIdent -> MstgArg
arg = MVarArg

litArg :: String -> MstgArg
litArg n = MLitArg (NumberLit "int" n)

primIntAlt :: MstgAltType
primIntAlt = MPrimAlt (MstgRep "int")

defCase :: MstgExpr -> MstgBinder -> MstgExpr -> MstgExpr
defCase scrut binder body =
  MCase scrut binder primIntAlt [MstgAlt MDefaultAlt [] body]

op2 :: String -> MstgArg -> MstgArg -> MstgExpr
op2 name a1 a2 = MOp (MPrimOp name) [a1, a2] [MstgRep "int"] Nothing

-- | One fold-shape switchboard; 'baseCfg' is the exact dump shape.
-- Each field flips exactly the one clause its negative leg names.
data Cfg = Cfg
  { cfgLit :: String
  , cfgSwap :: Bool
  , cfgIntElem :: Bool
  , cfgCapture :: Bool
  , cfgShared :: Bool
  , cfgSlack :: Bool
  , cfgQuot :: Bool
  , cfgEffect :: Bool
  , cfgAccRep :: String
  , cfgCharRep :: String
  , cfgSpoofCons :: Bool
  , cfgPlainLet :: Bool
  , cfgExitShared :: Bool
  }

baseCfg :: Cfg
baseCfg = Cfg
  { cfgLit = "48"
  , cfgSwap = False
  , cfgIntElem = False
  , cfgCapture = False
  , cfgShared = False
  , cfgSlack = False
  , cfgQuot = False
  , cfgEffect = False
  , cfgAccRep = "lifted"
  , cfgCharRep = "word"
  , cfgSpoofCons = False
  , cfgPlainLet = False
  , cfgExitShared = True
  }

-- | Tail sequence shared by every arith chain: lazy @I#@ rebox of
-- the final @int@ binder, evaluated tail case, recursive
-- self-application over the tail binder and the reboxed value.
tailLet :: MstgIdent -> MstgExpr
tailLet finalId =
  MLet False
    [ MstgBind (binderFor tId ["lifted"])
        (MConRhs "current" iCon [arg finalId] Nothing) ]
    (MCase (MVar ysFieldId) (binderFor tailId ["lifted"]) (MAlgAlt listTy)
      [ MstgAlt MDefaultAlt []
          (MApp go1Id [arg tailId, arg tId]) ])

-- | Two-step pure @int@ chain over the accumulator field and the
-- element contribution, in dump order or swapped, ending at the
-- recursive backedge. Switches: captured extra operand, shared
-- element (third step reuses it), slack accumulator (literal
-- zero), non-total quotient step, effectful primcall step.
arithChain :: Cfg -> MstgArg -> MstgExpr
arithChain cfg elemArg =
  let elemUse = if cfgCapture cfg then arg extraId else elemArg
      accUse = if cfgSlack cfg then litArg "0" else arg ipvId
      minusName = if cfgQuot cfg then "quotInt#" else "-#"
      step1 = if cfgSwap cfg
              then op2 "-#" accUse (litArg (cfgLit cfg))
              else op2 "+#" accUse elemUse
      step1B = binderFor step1Id ["int"]
      step2 = if cfgEffect cfg
              then MOp (MPrimCall "raiseDivZero#" "ghc-internal")
                     [arg step1Id] [MstgRep "int"] Nothing
              else if cfgSwap cfg
                   then op2 "+#" (arg step1Id) elemUse
                   else op2 minusName (arg step1Id) (litArg (cfgLit cfg))
      step2B = binderFor step2Id ["int"]
      afterStep2 = if cfgShared cfg
                   then defCase (op2 "+#" (arg step2Id) elemArg)
                          (binderFor sharedId ["int"])
                          (tailLet sharedId)
                   else tailLet step2Id
  in defCase step1 step1B (defCase step2 step2B afterStep2)

-- | Element case: boxed @C#@ through @ord#@ into the arith chain,
-- or boxed @I#@ straight into the same chain.
elemCase :: Cfg -> MstgExpr
elemCase cfg
  | cfgIntElem cfg =
      MCase (MVar yId) (binderFor wildCharId ["lifted"]) (MAlgAlt intTy)
        [ MstgAlt (MDataAlt iCon) [binderFor iyId ["int"]]
            (arithChain cfg (arg iyId)) ]
  | otherwise =
      MCase (MVar yId) (binderFor wildCharId ["lifted"]) (MAlgAlt charTy)
        [ MstgAlt (MDataAlt cCon) [binderFor cId [cfgCharRep cfg]]
            (defCase (MOp (MPrimOp "ord#") [arg cId] [MstgRep "int"] Nothing)
              (binderFor ordBId ["int"])
              (arithChain cfg (arg ordBId))) ]

-- | The full @go1@ body: list case, @[]@ to the shared exit,
-- @:@ over the @I#@ accumulator field into the element case.
goBody :: Cfg -> MstgExpr
goBody cfg =
  MCase (MVar dsId) (binderFor wildListId ["lifted"]) (MAlgAlt listTy)
    [ MstgAlt (MDataAlt nilCon) [] nilBody
    , MstgAlt (MDataAlt consAlt) [binderFor yId ["lifted"],
                                  binderFor ysFieldId ["lifted"]]
        (MCase (MVar etaId) (binderFor zId ["lifted"]) (MAlgAlt intTy)
          [ MstgAlt (MDataAlt iCon) [binderFor ipvId ["int"]]
              (elemCase cfg) ]) ]
  where
    consAlt = if cfgSpoofCons cfg then spoofCons else consCon
    nilBody = if cfgExitShared cfg
              then MApp exitId [arg etaId]
              else MVar etaId

goFrees :: Cfg -> [MstgIdent]
goFrees cfg =
  go1Id : ([exitId | cfgExitShared cfg] ++ [extraId | cfgCapture cfg])

goBind :: Cfg -> MstgBind
goBind cfg = MstgBind (binderFor go1Id ["lifted"])
  (MClosure "jumped-to" "current" (goFrees cfg)
    [binderFor dsId ["lifted"], binderFor etaId [cfgAccRep cfg]]
    (goBody cfg) (Just [MstgRep "lifted"]) Nothing)

doneBind, exitBind :: MstgBind
doneBind = MstgBind (binderFor doneId ["lifted"])
  (MClosure "jumped-to" "current" []
    [binderFor doneValId ["lifted"]] (MVar doneValId)
    (Just [MstgRep "lifted"]) Nothing)
exitBind = MstgBind (binderFor exitId ["lifted"])
  (MClosure "jumped-to" "current" [doneId]
    [binderFor exitAccId ["lifted"]]
    (MCase (MVar exitAccId) (binderFor vxId ["lifted"]) (MAlgAlt intTy)
      [ MstgAlt (MDataAlt iCon) [binderFor exitIpvId ["int"]]
          (MApp doneId [arg vxId]) ])
    (Just [MstgRep "lifted"]) Nothing)

entryArgs :: Cfg -> [MstgBinder]
entryArgs cfg =
  [binderFor list0Id ["lifted"], binderFor acc0Id ["lifted"]]
    ++ [binderFor extraId ["int"] | cfgCapture cfg]

foldMod :: Cfg -> MstgModule
foldMod cfg = MstgModule
  { mstgUnit = "main", mstgName = "StrictFoldCheck", mstgTarget = "jvm25"
  , mstgJstgVersion = "3.0", mstgHeader = [], mstgAdvisory = []
  , mstgDataCons = foldDataCons
  , mstgTyCons = foldTyCons
  , mstgExternals = []
  , mstgItems = [MBindGroup False [entryBind]] }
  where
    entryBind = MstgBind (MstgBinder entryId [MstgRep "lifted"] (Just False))
      (MClosure "reentrant" "dont-care" [] (entryArgs cfg)
        (MLetNoEscape False [doneBind]
          (MLetNoEscape False [exitBind] goLet))
        (Just [MstgRep "lifted"]) Nothing)
    initApp = MApp go1Id [arg list0Id, arg acc0Id]
    goLet = if cfgPlainLet cfg
            then MLet True [goBind cfg] initApp
            else MLetNoEscape True [goBind cfg] initApp

runMod :: Cfg -> Either String ProductionProgram
runMod cfg = case lowerProductionArchive [foldMod cfg] of
  Left why -> Left why
  Right (classes, _) -> Right (ProductionProgram "StrictFoldCheck" classes)

-- | Match a full CONSTANT_Utf8 entry, never a substring of a
-- longer name (the marker must be a genuine linkage reference).
hasUtf8 :: String -> ProductionProgram -> Bool
hasUtf8 needle prog = any (isInfixOf entry . BS.unpack . snd) (prodClasses prog)
  where
    bytes = map (fromIntegral . ord :: Char -> Word8) needle
    entry = [1, fromIntegral (length bytes `div` 256),
             fromIntegral (length bytes `mod` 256)] ++ bytes

hasMarker :: ProductionProgram -> Bool
hasMarker prog = hasUtf8 "strictFoldReady" prog
  && hasUtf8 "(Lghcjvm/rts/Fiber;)Z" prog

failCheck :: String -> IO ()
failCheck msg = hPutStrLn stderr ("FAIL: " ++ msg) >> exitFailure

expectFast :: String -> Cfg -> IO ()
expectFast label cfg = case runMod cfg of
  Left why -> failCheck (label ++ " refused: " ++ why)
  Right prog -> unless (hasMarker prog)
    (failCheck (label ++ " emitted no strictFoldReady linkage"))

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

-- Exercise the production archive transformation as well as the
-- pre-lift join. A no-op lambdaLift must not mask a broken fixture.
checkLifted :: String -> Cfg -> Bool -> IO ()
checkLifted label cfg expected = do
  let before = foldMod cfg
      lifted = lambdaLift before
      helpers = [ () | MBindGroup True bs <- mstgItems lifted
                     , MstgBind _ (MClosure "jumped-to" _ _ _ _ _ _) <- bs ]
  unless (not (null helpers)) (failCheck (label ++ " did not lift the recursive join"))
  case lowerProductionArchive [lifted] of
    Left why -> failCheck (label ++ " refused: " ++ why)
    Right (classes, _) -> do
      let program = ProductionProgram "StrictFoldCheck" classes
      if expected
        then unless (hasMarker program) (failCheck (label ++ " lost strictFoldReady after lambdaLift"))
        else unless (not (hasUtf8 "strictFoldReady" program))
               (failCheck (label ++ " optimized ineligible lifted join"))

main :: IO ()
main = do
  -- (R)/(+): exact dump shape links the marker (absent pre-fix).
  expectFast "+char-exact" baseCfg
  -- (+): alternate literals, swapped pure-op order, same shape.
  expectFast "+char-alt-lit-swap"
    baseCfg { cfgLit = "65", cfgSwap = True }
  -- (+): the same family over a boxed I# element.
  expectFast "+int-elem-alt-lit"
    baseCfg { cfgLit = "17", cfgIntElem = True }
  -- (-): single-clause deviations lower on the guest fallback.
  expectGuest "-capture-extra" baseCfg { cfgCapture = True }
  expectGuest "-shared-elem" baseCfg { cfgShared = True }
  expectGuest "-slack-acc" baseCfg { cfgSlack = True }
  expectGuest "-exit-not-shared" baseCfg { cfgExitShared = False }
  expectGuest "-plain-let" baseCfg { cfgPlainLet = True }
  expectGuest "-non-total-quot" baseCfg { cfgQuot = True }
  -- (-): effectful step, mismatched reps, spoofed constructor.
  expectNoMarker "-effectful-op" baseCfg { cfgEffect = True }
  expectNoMarker "-acc-rep-int" baseCfg { cfgAccRep = "int" }
  expectNoMarker "-char-field-rep-int" baseCfg { cfgCharRep = "int" }
  expectNoMarker "-spoof-cons" baseCfg { cfgSpoofCons = True }
  checkLifted "+lifted-char" baseCfg True
  checkLifted "+lifted-int" baseCfg { cfgLit = "17", cfgIntElem = True } True
  checkLifted "-lifted-shared" baseCfg { cfgShared = True } False
  checkLifted "-lifted-quot" baseCfg { cfgQuot = True } False
  putStrLn "JvmStrictFoldCheck ok=17"
