-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused CAF join-wrapper checks for source-derived local functions:
-- the actual008 shape hides exactly the two private FUNCTION methods
-- from CAF discovery while keeping every physical method emitted, and
-- each counterfeit declaration axis refuses. Synthetic-only; no fixtures,
-- no file IO, no JVM execution.
module Main (main) where

import Control.Monad (unless)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (..)
  , FinishedOp (..)
  , InfoKind (..)
  , LexicalMethodScope (..)
  , MethodInfo (..)
  , validateFinishedMethodWithLexicalInfos
  )
import Jstg.Ast (AstIdent (..), AstRep (..), Entity (..))
import ModuleLexicalThunkPlan
  ( LexicalCapture (..)
  , LocalFunctionCapture (..)
  , LocalFunctionPathStep (..)
  )
import ModuleLexicalCarrierContext (requestLexicalScopes)
import ModuleLexicalInfo (LexicalInfo (..), lexicalMethodInfo)
import ModuleLocalFunctionInfo (LocalFunctionInfo (..), localFunctionMethodInfo)
import ModuleRequest (ModuleBinding (..), ModuleRequest (..), RefBodyAlt (..))
import ModuleScaffold
  ( joinCafRegistrations
  , joinCafRegistrationsWithAlgebraic
  , joinCafRegistrationsWithLocalFunctions
  )

main :: IO ()
main = do
  positiveLocalFunctionsHidden
  negativeControls
  emptyRowsControl
  scopeProjection
  carrierPositives
  carrierRefusals
  shapePositives
  shapeRefusals
  putStrLn "ModuleLocalFunctionCafCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

owner :: LM.Identity
owner = LM.Identity "binding" "main" "Main" "main_sat" "v" (Just 0) Nothing

foreignOwner :: LM.Identity
foreignOwner = LM.Identity "binding" "main" "Main" "other" "v" (Just 1) Nothing

localId :: String -> Integer -> AstIdent
localId name ordinal = AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)

publicMethod :: FinishedMethod
publicMethod = FinishedMethod
  owner "hs/main/Main" "b0" "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4
  [MethodInfo 0 Thunk "b0" 0 0 0 0 0 False]
  [FLabel "e", FReturn]

rowA :: LocalFunctionInfo
rowA = LocalFunctionInfo
  { lfiOwner = owner
  , lfiIdentity = localId "ds" 0
  , lfiPath = [LocalFunctionLetBody]
  , lfiLabel = 1
  , lfiInfoIndex = 1
  , lfiFormalArity = 1
  , lfiFormalReps = ["lifted"]
  , lfiResultReps = ["lifted"]
  , lfiSourceCaptures = [localId "c1" 11]
  , lfiCaptureMap = [LocalFunctionCapture (localId "c1" 11) [localId "c1" 11]]
  , lfiPhysicalCaptures = [LexicalCapture (localId "c1" 11) [AstRep "lifted"]]
  , lfiIncomingW = 0
  , lfiIncomingR = 1
  }

rowB :: LocalFunctionInfo
rowB = LocalFunctionInfo
  { lfiOwner = owner
  , lfiIdentity = localId "ds5" 1
  , lfiPath = [LocalFunctionLetBody]
  , lfiLabel = 2
  , lfiInfoIndex = 2
  , lfiFormalArity = 1
  , lfiFormalReps = ["lifted"]
  , lfiResultReps = ["lifted"]
  , lfiSourceCaptures = [localId "c2" 12, localId "c3" 13, localId "c4" 14]
  , lfiCaptureMap =
      [ LocalFunctionCapture (localId "c2" 12) [localId "c2" 12]
      , LocalFunctionCapture (localId "c3" 13) [localId "c3" 13]
      , LocalFunctionCapture (localId "c4" 14) [localId "c4" 14]
      ]
  , lfiPhysicalCaptures =
      [ LexicalCapture (localId "c2" 12) [AstRep "lifted"]
      , LexicalCapture (localId "c3" 13) [AstRep "lifted"]
      , LexicalCapture (localId "c4" 14) [AstRep "lifted"]
      ]
  , lfiIncomingW = 0
  , lfiIncomingR = 3
  }

methodFor :: LocalFunctionInfo -> FinishedMethod
methodFor row = FinishedMethod
  (lfiOwner row) "hs/main/Main" ("b" ++ show (lfiLabel row))
  "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4
  [localFunctionMethodInfo row]
  [FLabel "e", FReturn]

methods :: [FinishedMethod]
methods = [publicMethod, methodFor rowA, methodFor rowB]

wrapped :: [LocalFunctionInfo] -> [LM.Identity] -> [FinishedMethod]
  -> Either String [(LM.Identity, Int, Int)]
wrapped rows statics ms = joinCafRegistrationsWithLocalFunctions rows [] [] [] statics ms

-- | The actual008 shape: one public THUNK plus two exact local FUNCTION
-- methods joins to exactly the public CAF registration; the legacy
-- unfiltered view refuses on the same-owner resume-group geometry.
positiveLocalFunctionsHidden :: IO ()
positiveLocalFunctionsHidden = do
  let expected = Right [(owner, 0, 0)]
  assert "local FUNCTION rows keep exact owned physical methods"
    (map methodFor [rowA, rowB] == drop 1 methods)
  assert "wrapper joins exactly the public CAF registration"
    (wrapped [rowA, rowB] [owner] methods == expected)
  assert "public CAF count is unchanged by the local-function hiding"
    (wrapped [rowA, rowB] [owner] methods
      == joinCafRegistrations [owner] [publicMethod])
  assert "legacy unfiltered view refuses the same-owner method triple"
    (isLeft (joinCafRegistrations [owner] methods))

negativeControls :: IO ()
negativeControls = do
  assert "counterfeit local arity refuses"
    (isLeft (wrapped [rowA { lfiFormalArity = 2 }, rowB] [owner] methods))
  assert "duplicate local-function labels refuse"
    (isLeft (wrapped [rowA, rowA] [owner] methods))
  assert "foreign local-function owner refuses"
    (isLeft (wrapped [rowA { lfiOwner = foreignOwner }, rowB] [owner] methods))
  assert "THUNK-kind physical method at a local label refuses"
    (isLeft (wrapped [rowA, rowB] [owner]
      [publicMethod, thunkAt 1, methodFor rowB]))
  assert "declared row without its physical method refuses"
    (isLeft (wrapped [rowA, rowB, missingRow] [owner] methods))
  assert "mismatched incoming banks refuse"
    (isLeft (wrapped [rowA { lfiIncomingR = 2 }, rowB] [owner] methods))
  assert "mismatched info index refuses"
    (isLeft (wrapped [rowA { lfiInfoIndex = 9 }, rowB] [owner] methods))
  assert "missing static CAF cell refuses"
    (isLeft (wrapped [rowA, rowB] [] methods))
  where
    thunkAt label = FinishedMethod
      owner "hs/main/Main" ("b" ++ show (label :: Integer))
      "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4
      [MethodInfo (fromInteger label) Thunk ("b" ++ show label) 0 0 0 0 0 False]
      [FLabel "e", FReturn]
    missingRow = rowB { lfiLabel = 3, lfiInfoIndex = 3 }

-- | With no local rows the wrapper behaves exactly like the legacy
-- algebraic join on the same inputs.
emptyRowsControl :: IO ()
emptyRowsControl = do
  assert "empty local rows match the algebraic join on the full triple"
    (wrapped [] [owner] methods
      == joinCafRegistrationsWithAlgebraic [] [] [] [owner] methods)
  assert "empty local rows match the algebraic join on the public method"
    (wrapped [] [owner] [publicMethod]
      == joinCafRegistrationsWithAlgebraic [] [] [] [owner] [publicMethod])
  assert "empty local rows keep the public CAF registration"
    (wrapped [] [owner] [publicMethod] == Right [(owner, 0, 0)])

-- | The actual008 lexical shape: the public THUNK entry, one private
-- local FUNCTION entry and one member-anchored resume whose logical
-- entry is the local function. The request projects the exact
-- source-proven FUNCTION parent row with its own-label entry.
carrierThunk :: LexicalInfo
carrierThunk = LexicalThunkInfo owner 3 (localId "t" 20) [0]
  [LexicalCapture (localId "c" 21) [AstRep "lifted"]] Nothing

carrierMemberResume :: LexicalInfo
carrierMemberResume = LexicalResumeInfo owner 4 2 [0]
  [LexicalCapture (localId "s" 22) [AstRep "lifted"]]
  (Just (localId "member" 23))

carrierRequest :: ModuleRequest
carrierRequest = ModuleRequest
  "main" "Main" docHash srcHash
  [] Nothing [] [] [] [] []
  [ModuleBinding owner LM.KindCaf (Just 0)
    Nothing Nothing Nothing Nothing Nothing [] Nothing Nothing]
  [] [] []
  [RefLexicalBodyAlt owner 0 Thunk 0 0 [] [] [] ["lifted"]
    [carrierThunk, carrierMemberResume] [rowB] []]

scopeProjection :: IO ()
scopeProjection = do
  scope <- either fail pure (requestLexicalScopes carrierRequest)
  assert "lexical carrier projects the validated local FUNCTION parent row"
    (LexicalMethodScope owner (localFunctionMethodInfo rowB) 2 True `elem` scope)
  assert "lexical carrier keeps one dense row per source placement"
    (length scope == 4 && all ((== owner) . lmsOwner) scope)
  assert "lexical carrier keeps exact thunk and resume rows"
    (LexicalMethodScope owner (lexicalMethodInfo carrierThunk) 3 True `elem` scope
      && LexicalMethodScope owner (lexicalMethodInfo carrierMemberResume) 2 False `elem` scope)
  assert "member resume keeps its source-derived FUNCTION entry"
    ([lmsEntry row | row <- scope, miIndex (lmsInfo row) == 4] == [2])

-- | Carrier fixtures mirroring the lowering: the public THUNK entry,
-- the private member FUNCTION entry staging its banks straight into a
-- terminal transfer, and the member two-way resume dispatching on the
-- source tag through its FUNCTION parent.
carrierPrimaryInfo :: MethodInfo
carrierPrimaryInfo = MethodInfo 0 Thunk "b0" 0 0 0 0 0 False

carrierResumeInfo :: MethodInfo
carrierResumeInfo = MethodInfo 4 ReturnPoint "b4" 1 0 1 0 1 False

carrierConstructors :: [LM.Constructor]
carrierConstructors = [LM.Constructor owner 7 ["lifted"]]

carrierPrimaryScope, carrierFunctionScope, carrierResumeScope :: LexicalMethodScope
carrierPrimaryScope = LexicalMethodScope owner carrierPrimaryInfo 0 False
carrierFunctionScope = LexicalMethodScope owner (localFunctionMethodInfo rowB) 2 True
carrierResumeScope = LexicalMethodScope owner carrierResumeInfo 2 False

carrierScopeFull :: [LexicalMethodScope]
carrierScopeFull = [carrierPrimaryScope, carrierFunctionScope, carrierResumeScope]

carrierLabels :: [(LM.Identity, Integer)]
carrierLabels = [(owner, 0), (owner, 2), (owner, 4)]

carrierEntryB0 :: FinishedMethod
carrierEntryB0 = FinishedMethod owner "hs/main/Main" "b0"
  "(Lghcjvm/rts/Fiber;)I" docHash srcHash 2 [carrierPrimaryInfo]
  [ FLabel "b0", FLoadRef 1, FLdcInt 0, FLdcInt 0
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "rok0"
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn, FLabel "rok0"
  , FLoadRef 1, FLdcInt 1, FIReturn
  ]

carrierEntryB2 :: FinishedMethod
carrierEntryB2 = FinishedMethod owner "hs/main/Main" "b2"
  "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4 [localFunctionMethodInfo rowB]
  [ FLabel "b2", FLoadRef 1, FLdcInt 0, FLdcInt 0
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe "rok2"
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn, FLabel "rok2"
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0, FArrayLoad, FStoreRef 2
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 1, FArrayLoad, FStoreRef 3
  , FLoadRef 1, FLdcInt 1, FIReturn
  ]

carrierResumeB4 :: FinishedMethod
carrierResumeB4 = FinishedMethod owner "hs/main/Main" "b4"
  "(Lghcjvm/rts/Fiber;)I" docHash srcHash 6 [carrierResumeInfo]
  [ FLabel "b4", FLoadRef 1, FLdcInt 0, FLdcInt 1
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserveCurrentSegment" "(II)Z", FIfNe "rok4"
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn, FLabel "rok4"
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FPop
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "popR" "()Ljava/lang/Object;", FStoreRef 2
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0, FArrayLoad, FStoreRef 4
  , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "r" "[Ljava/lang/Object;"
  , FLdcInt 0, FArrayLoad
  , FCheckCast "ghcjvm.rts.Con", FGetField "ghcjvm.rts.Con" "info" "Lghcjvm/rts/Info;"
  , FGetField "ghcjvm.rts.Info" "tag" "I", FStoreInt 5, FLoadInt 5
  , FI2L, FLdcLong 7, FLCmp
  , FIfEq "L0", FGoto "L1", FLabel "L0"
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "pushInfo" "(Lghcjvm/rts/Info;)V"
  , FLoadRef 1, FLdcInt 0, FIReturn
  , FLabel "L1"
  , FLoadRef 1, FLdcInt 1, FIReturn
  ]

carrierMethods :: [FinishedMethod]
carrierMethods = [carrierEntryB0, carrierEntryB2, carrierResumeB4]

carrier :: [FinishedMethod] -> FinishedMethod -> Either String ()
carrier ms m = validateFinishedMethodWithLexicalInfos
  carrierScopeFull [] carrierConstructors [owner] carrierLabels ms m

carrierPositives :: IO ()
carrierPositives = do
  assert "public THUNK entry still validates with the extended scope"
    (carrier carrierMethods carrierEntryB0 == Right ())
  assert "member FUNCTION entry validates its straight-line transfer region"
    (carrier carrierMethods carrierEntryB2 == Right ())
  assert "member resume validates through its source-derived FUNCTION parent"
    (carrier carrierMethods carrierResumeB4 == Right ())

carrierRefusals :: IO ()
carrierRefusals = do
  assert "missing FUNCTION parent refuses with the resume-entry defect"
    (validateFinishedMethodWithLexicalInfos
      [carrierPrimaryScope, carrierResumeScope] [] carrierConstructors
      [owner] carrierLabels carrierMethods carrierResumeB4
      == Left "lexical carrier resume logical entry at b4")
  assert "wrong-kind parent cannot validate the member dispatch region"
    (isLeft (validateFinishedMethodWithLexicalInfos
      [carrierPrimaryScope, thunkParent, carrierResumeScope] [] carrierConstructors
      [owner] carrierLabels carrierMethods carrierResumeB4))
  assert "member entry backedge refuses the straight-line region"
    (isLeft (carrier carrierMethods
      (carrierEntryB2 { fmCode = dropLastOp (fmCode carrierEntryB2) ++ [FGoto "b2", FIReturn] })))
  assert "member dispatch whose tag spill misses its compare slot refuses the window shape"
    (carrier carrierMethods wrongSlotResume
      == Left "lexical carrier member dispatch shape at b4")
  assert "member dispatch whose conditional collapses onto the branch label refuses the window shape"
    (carrier carrierMethods wrongArmResume
      == Left "lexical carrier member dispatch shape at b4")
  assert "public FUNCTION cannot use the private-member entry profile"
    (isLeft (validateFinishedMethodWithLexicalInfos
      [carrierPrimaryScope, carrierFunctionScope { lmsPrivate = False }, carrierResumeScope]
      [] carrierConstructors [owner] carrierLabels carrierMethods carrierEntryB2))
  assert "private FUNCTION entry must point to its own source label"
    (isLeft (validateFinishedMethodWithLexicalInfos
      [carrierPrimaryScope, carrierFunctionScope { lmsEntry = 3 }, carrierResumeScope]
      [] carrierConstructors [owner] carrierLabels carrierMethods carrierEntryB2))
  assert "duplicate lexical scope refuses"
    (isLeft (validateFinishedMethodWithLexicalInfos
      (carrierScopeFull ++ [carrierFunctionScope]) [] carrierConstructors
      [owner] carrierLabels carrierMethods carrierResumeB4))
  assert "scope row without a physical method refuses"
    (isLeft (validateFinishedMethodWithLexicalInfos
      (carrierScopeFull ++ [LexicalMethodScope owner orphanInfo 9 True]) [] carrierConstructors
      [owner] carrierLabels carrierMethods carrierResumeB4))
  where
    thunkParent = LexicalMethodScope owner
      (MethodInfo 2 Thunk "b2" 0 0 0 0 0 False) 2 True
    orphanInfo = MethodInfo 9 Thunk "b9" 0 0 0 0 0 False
    -- Single-op mutations of the genuine member dispatch window: the tag
    -- spill slot must round-trip through the dispatch compare and the
    -- conditional must land on its own arm label, distinct from the
    -- branch label. Either lie breaks the exact window, so the resume
    -- keeps failing closed with the window-shape defect. Neighbouring
    -- lies belong to narrower gates and refuse there first: a foreign
    -- carrier cast trips the reference-bank cast windows and an
    -- undefined label trips label resolution, never this gate.
    -- Post-dispatch arm slices need no second window; see
    -- Note [Post-dispatch algebraic arm slices] in FinishedMethod.
    wrongSlotResume = carrierResumeB4
      { fmCode = map mistoreSlot (fmCode carrierResumeB4) }
    mistoreSlot (FStoreInt 5) = FStoreInt 4
    mistoreSlot op = op
    wrongArmResume = carrierResumeB4
      { fmCode = map retargetArm (fmCode carrierResumeB4) }
    retargetArm (FIfEq "L0") = FIfEq "L1"
    retargetArm op = op

-- | Source-derived direct-constructor shapes (mirrors
-- @ModuleLexicalThunkMethods.shape@): the actual008 constructors table
-- carries @[]@/@False@/@True@, so target 0 lowers to the direct
-- @Con$C0@ class and target 1 (one lifted field) to @Con$R1@. The fixed
-- four-class gates refuse both at @b4@ with "lexical carrier unadmitted
-- allocation class"; this separate group pins the cons-table lowering
-- windows the extended carrier admits.
shapeConstructors :: [LM.Constructor]
shapeConstructors = [LM.Constructor owner 1 [], LM.Constructor owner 7 ["lifted"]]

shapeRowB5 :: LocalFunctionInfo
shapeRowB5 = rowB { lfiIdentity = localId "dc" 30, lfiLabel = 5, lfiInfoIndex = 5 }

shapeRowB6 :: LocalFunctionInfo
shapeRowB6 = rowB { lfiIdentity = localId "dr" 31, lfiLabel = 6, lfiInfoIndex = 6 }

shapeScope :: [LexicalMethodScope]
shapeScope =
  [ LexicalMethodScope owner (localFunctionMethodInfo shapeRowB5) 5 True
  , LexicalMethodScope owner (localFunctionMethodInfo shapeRowB6) 6 True
  ]

shapeLabels :: [(LM.Identity, Integer)]
shapeLabels = [(owner, 5), (owner, 6)]

-- | The exact 10-op reservation prefix the member entries pin
-- (mirrors @carrierEntryB2@ ops 1-10).
shapePrefix :: String -> String -> [FinishedOp]
shapePrefix entry ready =
  [ FLabel entry, FLoadRef 1, FLdcInt 0, FLdcInt 0
  , FInvokeVirtual "ghcjvm.rts.Fiber" "reserve" "(II)Z", FIfNe ready
  , FLoadRef 1, FInvokeVirtual "ghcjvm.rts.Fiber" "reserveFailed" "()I"
  , FIReturn, FLabel ready
  ]

shapeWindowC0 :: Integer -> [FinishedOp]
shapeWindowC0 target =
  [ FNew "ghcjvm.rts.Con$C0", FDup
  , FLoadRef 0
  , FGetField "hs/main/Main" "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt (fromInteger target), FArrayLoad
  , FInvokeSpecial "ghcjvm.rts.Con$C0" "<init>" "(Lghcjvm/rts/Info;)V"
  ]

shapeWindowR1 :: Integer -> [FinishedOp]
shapeWindowR1 target =
  [ FNew "ghcjvm.rts.Con$R1", FDup
  , FLoadRef 0
  , FGetField "hs/main/Main" "cons" "[Lghcjvm/rts/Info;"
  , FLdcInt (fromInteger target), FArrayLoad
  , FLoadRef 2
  , FInvokeSpecial "ghcjvm.rts.Con$R1" "<init>" "(Lghcjvm/rts/Info;Ljava/lang/Object;)V"
  ]

shapeEntryB5 :: FinishedMethod
shapeEntryB5 = FinishedMethod owner "hs/main/Main" "b5"
  "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4 [localFunctionMethodInfo shapeRowB5]
  (shapePrefix "b5" "rok5" ++ shapeWindowC0 0 ++ [FLoadRef 1, FLdcInt 1, FIReturn])

shapeEntryB6 :: FinishedMethod
shapeEntryB6 = FinishedMethod owner "hs/main/Main" "b6"
  "(Lghcjvm/rts/Fiber;)I" docHash srcHash 4 [localFunctionMethodInfo shapeRowB6]
  (shapePrefix "b6" "rok6" ++ shapeWindowR1 1 ++ [FLoadRef 1, FLdcInt 1, FIReturn])

shapeMethods :: [FinishedMethod]
shapeMethods = [shapeEntryB5, shapeEntryB6]

shapeCarrier :: [FinishedMethod] -> FinishedMethod -> Either String ()
shapeCarrier ms m = validateFinishedMethodWithLexicalInfos
  shapeScope [] shapeConstructors [owner] shapeLabels ms m

shapeB5With :: [FinishedOp] -> FinishedMethod
shapeB5With window = shapeEntryB5
  { fmCode = shapePrefix "b5" "rok5" ++ window ++ [FLoadRef 1, FLdcInt 1, FIReturn] }

shapePositives :: IO ()
shapePositives = do
  assert "direct Con$C0 entry validates its cons-table lowering window"
    (shapeCarrier shapeMethods shapeEntryB5 == Right ())
  assert "direct Con$R1 entry validates its lifted-field lowering window"
    (shapeCarrier shapeMethods shapeEntryB6 == Right ())

shapeRefusals :: IO ()
shapeRefusals = do
  assert "bare Con$W3 allocation refuses outside the derived shape map"
    (shapeCarrier shapeMethods bareW3
      == Left "lexical carrier unadmitted allocation class at b5")
  assert "direct class with a foreign descriptor refuses"
    (isLeft (shapeCarrier shapeMethods wrongDesc))
  assert "cons target out of range refuses"
    (isLeft (shapeCarrier shapeMethods (shapeB5With (shapeWindowC0 9))))
  assert "cons target with a mismatched layout refuses"
    (isLeft (validateFinishedMethodWithLexicalInfos
      shapeScope [] [LM.Constructor owner 7 ["lifted"]]
      [owner] shapeLabels shapeMethods shapeEntryB5))
  assert "direct allocation without the cons-table load window refuses"
    (isLeft (shapeCarrier shapeMethods windowless))
  where
    bareW3 = shapeEntryB5
      { fmCode = map widen (fmCode shapeEntryB5) }
    widen (FNew "ghcjvm.rts.Con$C0") = FNew "ghcjvm.rts.Con$W3"
    widen op = op
    wrongDesc = shapeB5With
      [ FNew "ghcjvm.rts.Con$C0", FDup
      , FLoadRef 0
      , FGetField "hs/main/Main" "cons" "[Lghcjvm/rts/Info;"
      , FLdcInt 0, FArrayLoad
      , FInvokeSpecial "ghcjvm.rts.Con$C0" "<init>" "(Lghcjvm/rts/Info;J)V"
      ]
    windowless =
      shapeB5With
        [ FNew "ghcjvm.rts.Con$C0", FDup
        , FInvokeSpecial "ghcjvm.rts.Con$C0" "<init>" "(Lghcjvm/rts/Info;)V"
        ]

-- Note [INV-QUAL-004 Strict totality]
-- 'dropLastOp' is the total replacement for the partial 'init' at the
-- member-entry backedge refusal above: identical on non-empty method
-- bodies, fail-closed (@[]@) on empty instead of crashing.
dropLastOp :: [FinishedOp] -> [FinishedOp]
dropLastOp [] = []
dropLastOp [_] = []
dropLastOp (op : rest) = op : dropLastOp rest
