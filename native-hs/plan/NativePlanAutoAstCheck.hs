-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Typed-entry parity controls for plan-auto document admission. Every leg
-- is pure: the untyped 'decideAuto' entry over the raw document 'JVal' is
-- compared against the typed 'decideAutoDoc' entry over the 'Ast.readAstDoc'
-- decoding of the same fixture. Full document validation stays a caller
-- prerequisite; these legs exercise identity selection only.
module Main (main) where

import qualified Jstg.Ast as Ast
import Jstg.Gate (Ident, readIdent)
import Jstg.Json (JVal (..))
import NativePlanAuto
import PlanAdmission (MethodSpec (..))
import PlanRoute (LaneVerdict (..))
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

expected :: ExpectedBindings
expected = ExpectedBindings "Main" (replicate 64 'a') (replicate 64 'b')

vid :: String -> String -> JVal
vid modul name = JObj [("entity", JStr "binding"), ("unit", JStr "main"),
  ("module", JStr modul), ("name", JStr name), ("ns", JStr "v")]

binder :: JVal -> JVal
binder ident = JObj [("id", ident), ("reps", JArr [JStr "lifted"]),
  ("exported", JBool True)]

litBody :: JVal
litBody = JObj [("e", JStr "lit"), ("lit", JObj [("l", JStr "number"),
  ("type", JStr "int"), ("value", JStr "0")])]

closure :: JVal
closure = JObj [("kind", JStr "closure"), ("update", JStr "single-entry"),
  ("ccs", JStr "caf"), ("free", JArr []), ("args", JArr []), ("body", litBody)]

bind :: JVal -> JVal
bind ident = JObj [("binder", binder ident), ("rhs", closure)]

group :: Bool -> [JVal] -> JVal
group rec binds = JObj [("kind", JStr "bind"), ("rec", JBool rec),
  ("binds", JArr binds)]

stringItem :: JVal -> JVal
stringItem ident = JObj [("kind", JStr "string"), ("binder", binder ident),
  ("bytes", JStr "00ff")]

document :: [JVal] -> JVal
document items = JObj [("format", JStr "jstg"), ("version", JStr "2.2-draft"),
  ("module", JObj [("unit", JStr "main"), ("name", JStr "Main")]),
  ("bindings", JArr items), ("constructors", JArr []),
  ("tycons", JArr []), ("externals", JArr []),
  -- The six remaining required top-level keys are opaque to the identity
  -- legs (retained unvalidated in astHeader); presence is what readAstDoc
  -- demands. Values here are placeholders, never admission evidence.
  ("interface", JStr ""), ("opt", JStr ""), ("opt_flags", JArr []),
  ("producer", JStr ""), ("profile", JStr ""), ("requires", JArr [])]

row :: JVal -> Int -> JVal
row value n = JObj [("worker", value), ("owner", JStr "hs/main/Main"),
  ("method", JStr ("b" ++ show n)), ("bank_x", JNum "0"), ("bank_y", JNum "1"),
  ("class", JStr "hs/main/Main.class")]

record :: [JVal] -> JVal
record rows = JObj [("plan_targets_v", JNum "1"), ("entry_doc", JStr "Main"),
  ("doc_sha256", JStr (expDocSha expected)), ("targets", JArr rows)]

record2 :: [JVal] -> JVal
record2 rows = JObj [("plan_targets_v", JNum "2"), ("entry_doc", JStr "Main"),
  ("doc_sha256", JStr (expDocSha expected)), ("targets", JArr rows)]

marker :: JVal
marker = JObj [("plan_targets_v", JNum "1"), ("entry_doc", JStr "Main"),
  ("doc_sha256", JStr (expDocSha expected)),
  ("outside_auto_budget", JBool True)]

fid :: String -> String -> Maybe String -> JVal
fid name parent ordinal = JObj
  ([("entity", JStr "binding"), ("unit", JStr "main"),
    ("module", JStr "Main"), ("name", JStr name), ("ns", JStr "f"),
    ("parent", JStr parent)]
    ++ maybe [] (\o -> [("ord", JNum o)]) ordinal)

tuple :: JVal -> Int -> Maybe (Ident, MethodSpec, LaneVerdict)
tuple value n = case readIdent "ast-check" value of
  Right ident -> Just (ident,
    MethodSpec "hs/main/Main" ("b" ++ show n) 0 1, OutsideNativeIR)
  Left _ -> Nothing

tuples :: [(JVal, Int)] -> Maybe [(Ident, MethodSpec, LaneVerdict)]
tuples = mapM (uncurry tuple)

runBoth :: JVal -> JVal -> [(JVal, Int)] -> Maybe (AutoDecision, AutoDecision)
runBoth doc raw pairs = do
  decoded <- either (const Nothing) Just (decodeTargetRecord expected raw)
  classified <- tuples pairs
  ast <- either (const Nothing) Just (Ast.readAstDoc doc)
  Just (decideAuto expected doc decoded classified,
    decideAutoDoc expected ast decoded classified)

isGhost :: AutoDecision -> Bool
isGhost (RefuseAuto (BadRecord (GhostRow _))) = True
isGhost _ = False

legParity :: Bool
legParity = runBoth
  (document [group False [bind (vid "Main" "w1")]]) (record []) []
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legString :: Bool
legString = runBoth
  (document [group False [bind (vid "Main" "w1")], stringItem (vid "Main" "s1")])
  (record [row (vid "Main" "w1") 7, row (vid "Main" "s1") 8])
  [(vid "Main" "w1", 7), (vid "Main" "s1", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

-- SYNTHETIC envelope probe only: ":Main" is the root-main binder spelling, not
-- validated or admitted evidence. The document module stays "Main" while the
-- binder module is ":Main"; both entries must agree the row is ordinary.
legMainException :: Bool
legMainException = runBoth
  (document [group False [bind (vid ":Main" "wOther")]])
  (record [row (vid ":Main" "wOther") 7]) [(vid ":Main" "wOther", 7)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legGhost :: Bool
legGhost = case runBoth
  (document [group False [bind (vid "Main" "w1")]])
  (record [row (vid "Main" "ghost") 8]) [(vid "Main" "ghost", 8)] of
  Just (untyped, typed) -> untyped == typed
    && isGhost untyped && isGhost typed
  Nothing -> False

-- $hofspec GhostRow wave: the record carries compiler-synthesized
-- 'base$hofspecN' rows for a top-level document worker (see
-- 'isDerivedHofSpecRow'). Both entries must scope the inert clone out
-- exactly like an unrecorded worker, and must agree that malformed or
-- forged '$hofspec' spellings still refuse GhostRow fail-closed.
legHofspecInert :: Bool
legHofspecInert = runBoth
  (document [group False [bind (vid "Main" "go1")]])
  (record [row (vid "Main" "go1") 7, row (vid "Main" "go1$hofspec0") 8])
  [(vid "Main" "go1", 7), (vid "Main" "go1$hofspec0", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legHofspecNested :: Bool
legHofspecNested = runBoth
  (document [group False [bind (vid "Main" "go1")]])
  (record [row (vid "Main" "go1") 7, row (vid "Main" "go1$hofspec0") 8,
    row (vid "Main" "go1$hofspec0$hofspec1") 9])
  [(vid "Main" "go1", 7), (vid "Main" "go1$hofspec0", 8),
    (vid "Main" "go1$hofspec0$hofspec1", 9)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legHofspecForged :: Bool
legHofspecForged = case runBoth
  (document [group False [bind (vid "Main" "go1")]])
  (record [row (vid "Main" "go1") 7, row (vid "Main" "evil$hofspec0") 8])
  [(vid "Main" "go1", 7), (vid "Main" "evil$hofspec0", 8)] of
  Just (untyped, typed) -> untyped == typed
    && isGhost untyped && isGhost typed
  Nothing -> False

legHofspecDigitless :: Bool
legHofspecDigitless = case runBoth
  (document [group False [bind (vid "Main" "go1")]])
  (record [row (vid "Main" "go1") 7, row (vid "Main" "go1$hofspec") 8])
  [(vid "Main" "go1", 7), (vid "Main" "go1$hofspec", 8)] of
  Just (untyped, typed) -> untyped == typed
    && isGhost untyped && isGhost typed
  Nothing -> False

-- Ordinal-carrying digit-suffixed base parity: the document binds
-- 'table1' with 'ord' (internal top-level, as emitted), the record carries
-- the ord-less 'table1$hofspec0' clone row. Both entries must scope the
-- inert clone out exactly like an unrecorded worker; a forged clone of a
-- missing base must refuse GhostRow in both.
vidOrd :: String -> String -> String -> JVal
vidOrd modul name ordinal = JObj [("entity", JStr "binding"),
  ("unit", JStr "main"), ("module", JStr modul), ("name", JStr name),
  ("ns", JStr "v"), ("ord", JNum ordinal)]

legHofspecOrdinalInert :: Bool
legHofspecOrdinalInert = runBoth
  (document [group False [bind (vidOrd "Main" "table1" "0")]])
  (record [row (vidOrd "Main" "table1" "0") 7,
    row (vid "Main" "table1$hofspec0") 8])
  [(vidOrd "Main" "table1" "0", 7), (vid "Main" "table1$hofspec0", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legHofspecOrdinalForged :: Bool
legHofspecOrdinalForged = case runBoth
  (document [group False [bind (vidOrd "Main" "table1" "0")]])
  (record [row (vidOrd "Main" "table1" "0") 7,
    row (vid "Main" "evil$hofspec0") 8])
  [(vidOrd "Main" "table1" "0", 7), (vid "Main" "evil$hofspec0", 8)] of
  Just (untyped, typed) -> untyped == typed
    && isGhost untyped && isGhost typed
  Nothing -> False

-- $lifted GhostRow wave: the record carries compiler-derived
-- 'base$liftedN' rows for a top-level document worker or a nested binder
-- spelling (see Note [Derived $lifted worker provenance] in
-- 'NativePlanAuto'). Both entries must scope inert clones out exactly
-- like an unrecorded worker, and must agree that malformed or forged
-- '$lifted' spellings still refuse GhostRow fail-closed.
legLiftedInert :: Bool
legLiftedInert = runBoth
  (document [group False [bind (vid "Main" "go")]])
  (record [row (vid "Main" "go") 7, row (vid "Main" "go$lifted1") 8])
  [(vid "Main" "go", 7), (vid "Main" "go$lifted1", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legLiftedNested :: Bool
legLiftedNested = runBoth nestedGoDoc
  (record [row (vid "Main" "main") 7, row (vid "Main" "go$lifted1") 8])
  [(vid "Main" "main", 7), (vid "Main" "go$lifted1", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)
  where
    nestedGoDoc = document [group False [topWithNested]]
    topWithNested = JObj [("binder", binder (vid "Main" "main")),
      ("rhs", nestedTopClosure)]
    nestedTopClosure = JObj [("kind", JStr "closure"),
      ("update", JStr "single-entry"), ("ccs", JStr "caf"),
      ("free", JArr []), ("args", JArr []), ("body", letBody)]
    letBody = JObj [("e", JStr "let"), ("rec", JBool False),
      ("binds", JArr [nestedGoBind]), ("body", litBody)]
    nestedGoBind = JObj [("binder", nestedGoBinder), ("rhs", closure)]
    nestedGoBinder = JObj [("id", localGo),
      ("reps", JArr [JStr "lifted"])]
    localGo = JObj [("entity", JStr "binding"), ("name", JStr "go"),
      ("ns", JStr "v"), ("ord", JNum "0")]

legLiftedChained :: Bool
legLiftedChained = runBoth
  (document [group False [bind (vid "Main" "go")]])
  (record [row (vid "Main" "go") 7,
    row (vid "Main" "go$lifted0$hofspec1") 8,
    row (vid "Main" "go$hofspec0$lifted1") 9])
  [(vid "Main" "go", 7), (vid "Main" "go$lifted0$hofspec1", 8),
    (vid "Main" "go$hofspec0$lifted1", 9)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legLiftedForged :: Bool
legLiftedForged = case runBoth
  (document [group False [bind (vid "Main" "go")]])
  (record [row (vid "Main" "go") 7, row (vid "Main" "evil$lifted0") 8])
  [(vid "Main" "go", 7), (vid "Main" "evil$lifted0", 8)] of
  Just (untyped, typed) -> untyped == typed
    && isGhost untyped && isGhost typed
  Nothing -> False

legLiftedDigitless :: Bool
legLiftedDigitless = case runBoth
  (document [group False [bind (vid "Main" "go")]])
  (record [row (vid "Main" "go") 7, row (vid "Main" "go$lifted") 8])
  [(vid "Main" "go", 7), (vid "Main" "go$lifted", 8)] of
  Just (untyped, typed) -> untyped == typed
    && isGhost untyped && isGhost typed
  Nothing -> False

-- GHC worker GhostRow wave: the record carries compiler-synthesized
-- '$w<base>', '<caller>_$s<callee>', and '<dfun>_$c<method>' rows for a
-- verified top-level anchor, or a nested join-point spelling (see
-- Note [Derived GHC worker provenance] in 'NativePlanAuto'). Both
-- entries must scope the inert clones out exactly like an unrecorded
-- worker, and must agree that forged spellings still refuse GhostRow
-- fail-closed.
legWorkerInert :: Bool
legWorkerInert = runBoth
  (document [group False [bind (vid "Main" "loop")]])
  (record [row (vid "Main" "loop") 7, row (vid "Main" "$wloop") 8])
  [(vid "Main" "loop", 7), (vid "Main" "$wloop", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legSpecCallerAnchor :: Bool
legSpecCallerAnchor = runBoth
  (document [group False [bind (vid "Main" "callA")]])
  (record [row (vid "Main" "callA") 7,
    row (vid "Main" "callA_$sspecLoop") 8])
  [(vid "Main" "callA", 7), (vid "Main" "callA_$sspecLoop", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legDfunAnchor :: Bool
legDfunAnchor = runBoth
  (document [group False [bind (vid "Main" "$fEqBox")]])
  (record [row (vid "Main" "$fEqBox") 7,
    row (vid "Main" "$fEqBox_$cmyEq") 8])
  [(vid "Main" "$fEqBox", 7), (vid "Main" "$fEqBox_$cmyEq", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

legWorkerForged :: Bool
legWorkerForged = case runBoth
  (document [group False [bind (vid "Main" "loop")]])
  (record [row (vid "Main" "loop") 7, row (vid "Main" "$wevil") 8])
  [(vid "Main" "loop", 7), (vid "Main" "$wevil", 8)] of
  Just (untyped, typed) -> untyped == typed
    && isGhost untyped && isGhost typed
  Nothing -> False

legJoinNested :: Bool
legJoinNested = runBoth nestedJoinDoc
  (record [row (vid "Main" "main") 7, row (vid "Main" "$j") 8])
  [(vid "Main" "main", 7), (vid "Main" "$j", 8)]
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)
  where
    nestedJoinDoc = document [group False [topWithNested]]
    topWithNested = JObj [("binder", binder (vid "Main" "main")),
      ("rhs", nestedTopClosure)]
    nestedTopClosure = JObj [("kind", JStr "closure"),
      ("update", JStr "single-entry"), ("ccs", JStr "caf"),
      ("free", JArr []), ("args", JArr []), ("body", letBody)]
    letBody = JObj [("e", JStr "let-no-escape"), ("rec", JBool False),
      ("binds", JArr [nestedJoinBind]), ("body", litBody)]
    nestedJoinBind = JObj [("binder", nestedJoinBinder), ("rhs", closure)]
    nestedJoinBinder = JObj [("id", localJoin),
      ("reps", JArr [JStr "lifted"])]
    localJoin = JObj [("entity", JStr "binding"), ("name", JStr "$j"),
      ("ns", JStr "v"), ("ord", JNum "0")]

legPartial :: Bool
legPartial = refused && admitted
  where
    partial = JObj [("module", JObj [("unit", JStr "main"),
      ("name", JStr "Main")]),
      ("bindings", JArr [group False [bind (vid "Main" "w1")]])]
    refused = case Ast.readAstDoc partial of
      Left _ -> True
      Right _ -> False
    admitted = case decodeTargetRecord expected (record []) of
      Right decoded -> decideAuto expected partial decoded []
        == KeepOrdinary NoEligible
      Left _ -> False

legDuplicate :: Bool
legDuplicate = case runBoth dupDoc (record []) [] of
  Just (untyped, typed) ->
    untyped == RefuseAuto (BadRecord DuplicateRows)
      && typed == RefuseAuto (BadRecord DuplicateRows)
  Nothing -> False
  where
    dupDoc = document
      [group True [bind (vid "Main" "w1"), bind (vid "Main" "w1")]]

-- Ord-absent and ord-"0" field identities coexist: same spelling, same
-- parent, different ordinals. The typed side runs through readAstDoc on the
-- same fixture document; neither entry may report DuplicateRows.
legFieldOrdDistinct :: Bool
legFieldOrdDistinct = runBoth
  (document [group True [bind fPlain, bind fOrd]])
  (record2 [row fPlain 7, row fOrd 8]) []
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)
  where
    fPlain = fid "fld" "R" Nothing
    fOrd = fid "fld" "R" (Just "0")

-- An empty-string parent is a present parent: accepted for ns "f" on both
-- entries, with no classified tuples since field rows are never candidates.
legFieldEmptyParent :: Bool
legFieldEmptyParent = runBoth
  (document [group False [bind fe]])
  (record2 [row fe 7]) []
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)
  where
    fe = fid "fld" "" Nothing

-- A missing parent is not an empty parent: ns "f" without a parent refuses
-- on the typed read, on the schema2 row decode, and on the untyped decision.
legFieldMissingParent :: Bool
legFieldMissingParent = readRefused && rowRefused && untypedRefused
  where
    fm = JObj [("entity", JStr "binding"), ("unit", JStr "main"),
      ("module", JStr "Main"), ("name", JStr "fld"), ("ns", JStr "f")]
    readRefused = case Ast.readAstDoc
      (document [group False [bind fm]]) of
      Left _ -> True
      Right _ -> False
    rowRefused = case decodeTargetRecord expected (record2 [row fm 7]) of
      Left UnparseableRecord -> True
      _ -> False
    untypedRefused = case decodeTargetRecord expected (record []) of
      Right decoded -> decideAuto expected
        (document [group False [bind fm]]) decoded []
        == RefuseAuto (BadRecord UnparseableRecord)
      Left _ -> False

-- Two document binders with no record rows: ordinary with no eligible
-- worker on both entries. Rows are not required to cover every binder.
legTwoBindersNoRows :: Bool
legTwoBindersNoRows = runBoth twoBinderDoc (record []) []
  == Just (KeepOrdinary NoEligible, KeepOrdinary NoEligible)

-- The outside_auto_budget marker preserves ordinary compilation on both
-- entries, even with two document binders and no rows.
legBudget :: Bool
legBudget = runBoth twoBinderDoc marker []
  == Just (KeepOrdinary OutOfBudget, KeepOrdinary OutOfBudget)

twoBinderDoc :: JVal
twoBinderDoc = document
  [group False [bind (vid "Main" "w1")], group False [bind (vid "Main" "w2")]]

-- Direct AstDoc values exercising docIdentities conversion bounds that
-- JSON-decodable documents cannot express. Each carries exactly one defect
-- and must refuse with BadRecord UnparseableRecord through the reused
-- fullIdent path in decideAutoDoc.
mkIdent :: Ast.Entity -> Maybe String -> Maybe String -> String -> String
  -> Maybe String -> Maybe Integer -> Ast.AstIdent
mkIdent entity unit modul ns name parent ordinal = Ast.AstIdent
  { Ast.identEntity = entity, Ast.identUnit = unit
  , Ast.identModule = modul, Ast.identNamespace = ns, Ast.identName = name
  , Ast.identParent = parent, Ast.identOrdinal = ordinal }

mkDoc :: Ast.AstIdent -> Ast.AstDoc
mkDoc ident = Ast.AstDoc
  { Ast.astVersion = "2.2-draft", Ast.astUnit = "main", Ast.astModule = "Main"
  , Ast.astHeader = []
  , Ast.astItems = [Ast.AstBindGroup False [Ast.AstBind (mkBinder ident) rhs]]
  , Ast.astConstructors = [], Ast.astTycons = [], Ast.astExternals = [] }
  where
    mkBinder ident_ = Ast.AstBinder
      { Ast.binderIdent = ident_, Ast.binderReps = [Ast.AstRep "lifted"]
      , Ast.binderExported = Just True }
    rhs = Ast.AstClosure "single-entry" "caf" [] []
      (Ast.AstLit (Ast.NumberLiteral "int" "0")) Nothing Nothing

typedRefused :: Ast.AstIdent -> Bool
typedRefused ident = case decodeTargetRecord expected (record []) of
  Right decoded -> decideAutoDoc expected (mkDoc ident) decoded []
    == RefuseAuto (BadRecord UnparseableRecord)
  Left _ -> False

legTypedNonBinding :: Bool
legTypedNonBinding = typedRefused
  (mkIdent Ast.ConstructorEntity (Just "main") (Just "Main") "d" "C"
    Nothing Nothing)

legTypedUnqualified :: Bool
legTypedUnqualified = typedRefused
  (mkIdent Ast.BindingEntity Nothing Nothing "v" "w1" Nothing Nothing)

legTypedParentOnValue :: Bool
legTypedParentOnValue = typedRefused
  (mkIdent Ast.BindingEntity (Just "main") (Just "Main") "v" "w1"
    (Just "R") Nothing)

legTypedOrdHuge :: Bool
legTypedOrdHuge = typedRefused
  (mkIdent Ast.BindingEntity (Just "main") (Just "Main") "v" "w1"
    Nothing (Just 2147483648))

checks :: [(String, Bool)]
checks =
  [ ("parity on a valid document", legParity)
  , ("string-item parity", legString)
  , (":Main exception admits foreign binder module", legMainException)
  , ("ghost-row parity", legGhost)
  , ("hofspec inert parity", legHofspecInert)
  , ("hofspec clone-of-clone parity", legHofspecNested)
  , ("hofspec forged parity", legHofspecForged)
  , ("hofspec digitless parity", legHofspecDigitless)
  , ("hofspec ordinal-base inert parity", legHofspecOrdinalInert)
  , ("hofspec ordinal-base forged parity", legHofspecOrdinalForged)
  , ("lifted inert parity", legLiftedInert)
  , ("lifted nested-base parity", legLiftedNested)
  , ("lifted chained parity", legLiftedChained)
  , ("lifted forged parity", legLiftedForged)
  , ("lifted digitless parity", legLiftedDigitless)
  , ("worker wrapper inert parity", legWorkerInert)
  , ("specconstr caller-anchor parity", legSpecCallerAnchor)
  , ("instance-method dfun-anchor parity", legDfunAnchor)
  , ("worker forged parity", legWorkerForged)
  , ("join nested parity", legJoinNested)
  , ("partial-doc refusal", legPartial)
  , ("duplicate parity", legDuplicate)
  , ("field ord-absent vs ord-0 distinct parity", legFieldOrdDistinct)
  , ("field empty-parent parity", legFieldEmptyParent)
  , ("field missing-parent refusal", legFieldMissingParent)
  , ("two binders no rows parity", legTwoBindersNoRows)
  , ("budget marker parity", legBudget)
  , ("typed non-binding entity refusal", legTypedNonBinding)
  , ("typed unqualified identity refusal", legTypedUnqualified)
  , ("typed parent-on-value refusal", legTypedParentOnValue)
  , ("typed ordinal-2^31 refusal", legTypedOrdHuge)
  ]

report :: [(String, Bool)] -> IO ()
report results = do
  let failures = [name | (name, ok) <- results, not ok]
  mapM_ (hPutStrLn stderr . ("FAIL " ++)) failures
  if null failures
    then putStrLn ("NativePlanAutoAstCheck: "
      ++ show (length results) ++ " checks passed")
    else exitFailure

main :: IO ()
main = report checks
