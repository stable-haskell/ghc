-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Focused checks for the structural producer: a hand-built module
-- mirroring the observed capture shapes (string item, con static,
-- reentrant primop worker, reentrant case worker allocating @I#@,
-- external call) assembles into a validating request plus contracts
-- with exact round-trips; refusal rows pin every explicit producer
-- refusal. No fixture or JVM execution.
module Main (main) where

import Control.Monad (unless)
import System.IO (hPutStrLn, stderr)
import System.Environment (getArgs)
import qualified LinkMetadata as LM
import Data.List (isInfixOf, nub)
import FinishedMethod (InfoKind (Function, ReturnPoint), MethodInfo (miIndex, miKind, miName))
import ModuleCollection (collectEntryMethods)
import ModuleRefCaseLower (sourceLabel, supportedCaseShape)
import Jstg.Ast
  ( AstAlt (AstAlt)
  , AstAltCon (DataAlt, DefaultAlt)
  , AstAltType (AlgAlt, MultiAlt, PrimAlt)
  , AstArg (AstLitArg, AstVar)
  , AstBinder (AstBinder)
  , AstBind (AstBind)
  , AstConstructor (AstConstructor)
  , AstDoc (AstDoc)
  , AstExpr (AstApp, AstCase, AstCon, AstLet, AstLetNoEscape, AstLit, AstOp, AstTick)
  , AstExternal (AstExternal)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstLiteral (CharLiteral, NumberLiteral, StringLiteral)
  , AstOperation (ForeignStatic, PrimOp)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , AstTycon (AstTycon)
  , ConstructorLayout (FieldReps, UnboxedLayout)
  , Entity (BindingEntity, ConstructorEntity, TyconEntity)
  , astItems
  , astExternals
  , binderIdent
  , readAstDoc
  )
import ModuleBody
  ( BodyContract
  , bbConUses
  , bcBinding
  , bcBlocks
  , encodeBodyContract
  , parseBodyContract
  )
import ModuleProduce
  ( BlockPlans
  , ProducedModule (pmContracts, pmRequest)
  , assembleImports
  , produceModule
  , refImportSites
  , refValueStatics
  , skeletonPlacement
  , staticCharLiteral
  , topBindings
  )
import Jstg.Json (parseJson)
import ModuleParkedInputLower (lowerParkedInputMethods)
import ModuleRefTailLower (voidPrimIdentity)
import ModuleStmMainLower
  ( mainMain1Shape
  , mainRunContinuationShape
  , mainRunForwardShape
  , mainWMainShape
  , mainWRunImportShape
  )
import ModuleRequest
  ( ModuleRequest
  , RefBodyAlt (..)
  , bodyAltResumes
  , crLabel
  , mbArgReps
  , mbArity
  , mbId
  , mbLabel
  , mrBindings
  , mrBodyAlts
  , mrConstructors
  , mrBlockEntries
  , mrImports
  , mrStatics
  , mrStaticDefs
  , mrProgramEntry
  , encodeModuleRequest
  , parseModuleRequest
  , rbaIdent
  , rbaInfoIndex
  , rbaLabel
  , validateModuleRequest
  , mbResultReps
  )
import PlanModel
  ( Admission (..)
  , MethodRef (..)
  , Op (..)
  , Plan (..)
  , WorkerIdent (..)
  , exactReserved
  , planGate
  )

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> fullChecks
    ["--parked-routing-only"] -> parkedRoutingAssembly >> parkedCollectionAssembly
    ["--wrun-import-only"] -> wrunImportAssembly
    ["--print-driver-only"] -> printDriverAssembly
    ["--main1-case-only"] -> main1CaseExclusion
    _ -> fail "expected no arguments, --parked-routing-only, --wrun-import-only, --print-driver-only or --main1-case-only"

fullChecks :: IO ()
fullChecks = do
  positiveAssembly
  staticCharAssembly
  voidFormalAssembly
  erasedVoidImportAssembly
  externalRoleRefusals
  emptyResultAssembly
  parkedRoutingAssembly

  wrunImportAssembly
  printDriverAssembly
  main1CaseExclusion
  parkedCollectionAssembly
  refusalRows
  putStrLn "ModuleProduceCheck: focused checks passed"

assert :: String -> Bool -> IO ()
assert label condition = unless condition (ioError (userError label))

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _ = False

unit :: String
unit = "u"

modul :: String
modul = "M"

docHash :: String
docHash = replicate 64 'a'

srcHash :: String
srcHash = replicate 64 'b'

rep :: String -> AstRep
rep = AstRep

bIdent :: String -> AstIdent
bIdent name = AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing

cIdent :: String -> AstIdent
cIdent name = AstIdent ConstructorEntity (Just unit) (Just modul) "d" name Nothing Nothing

tIdent :: String -> AstIdent
tIdent name = AstIdent TyconEntity (Just unit) (Just modul) "d" name Nothing Nothing

-- | Externals live outside the request module: the v2 envelope
-- refuses an import that names the requesting module itself.
eIdent :: String -> AstIdent
eIdent name = AstIdent BindingEntity (Just "b") (Just "Ext") "v" name Nothing Nothing

sBinder :: String -> String -> AstBinder
sBinder name _bytes = AstBinder (bIdent name) [rep "addr"] (Just True)

-- | A function binder denotes a lifted value even when the body
-- returns @Int#@: value reps (binder spells) stay separate from call
-- result reps.
fBinder :: AstBinder
fBinder = AstBinder (bIdent "f") [rep "lifted"] (Just True)

xBinder :: AstBinder
xBinder = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)) [rep "int"] Nothing

yBinder :: AstBinder
yBinder = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "y" Nothing (Just 0)) [rep "int"] Nothing

rBinder :: AstBinder
rBinder = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "r" Nothing (Just 0)) [rep "int"] Nothing

zBinder :: AstBinder
zBinder = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "z" Nothing (Just 0)) [rep "lifted"] Nothing

fBody :: AstExpr
fBody = AstOp (PrimOp "+#") [AstVar (binderIdent xBinder), AstLitArg (NumberLiteral "int" "1")] [rep "int"] Nothing

fRhs :: AstRhs
fRhs = AstClosure "reentrant" "dont-care" [] [xBinder] fBody (Just [rep "int"]) Nothing

gBody :: AstExpr
gBody = AstCase
  (AstApp (bIdent "f") [AstVar (binderIdent yBinder)])
  rBinder
  (PrimAlt (rep "int"))
  [AstAlt DefaultAlt [] (AstCon (cIdent "I#") [AstVar (binderIdent rBinder)] [])]

gRhs :: AstRhs
gRhs = AstClosure "reentrant" "dont-care" [] [yBinder] gBody (Just [rep "int"]) Nothing

hBody :: AstExpr
hBody = AstApp (eIdent "print") [AstVar (binderIdent zBinder)]

hRhs :: AstRhs
hRhs = AstClosure "reentrant" "dont-care" [] [zBinder] hBody (Just [rep "lifted"]) Nothing

kBody :: AstExpr
kBody = AstApp (eIdent "trace") [AstVar (eIdent "val"), AstVar (binderIdent zBinder)]

kRhs :: AstRhs
kRhs = AstClosure "reentrant" "dont-care" [] [zBinder] kBody (Just [rep "lifted"]) Nothing

kBinder :: AstBinder
kBinder = AstBinder (bIdent "k") [rep "lifted"] (Just False)

mkCon :: AstIdent
mkCon = cIdent "Mk"

iCon :: AstIdent
iCon = cIdent "I#"

tCon :: AstIdent
tCon = tIdent "T"

cellRhs :: AstRhs
cellRhs = AstConRhs "dont-care" mkCon [AstVar (bIdent "$s")] Nothing

miniDoc :: AstDoc
miniDoc = AstDoc "2.2" unit modul []
  [ AstString (sBinder "$s" "48656c6c6f") "48656c6c6f"
  , AstBindGroup False [AstBind fBinder fRhs]
  , AstBindGroup False [AstBind (AstBinder (bIdent "g") [rep "int"] (Just True)) gRhs]
  , AstBindGroup False [AstBind (AstBinder (bIdent "h") [rep "lifted"] (Just True)) hRhs]
  , AstBindGroup False [AstBind kBinder kRhs]
  , AstBindGroup False [AstBind (AstBinder (bIdent "cell") [rep "lifted"] (Just True)) cellRhs]
  ]
  [ AstConstructor mkCon tCon 0 1 (FieldReps [rep "addr"])
  , AstConstructor iCon tCon 1 1 (FieldReps [rep "int"])
  ]
  [ AstTycon tCon [(mkCon, 0), (iCon, 1)] ]
  [ AstExternal (eIdent "print") 1 "function" "other" (Just [rep "lifted"]) Nothing
  , AstExternal (eIdent "trace") 2 "function" "other" (Just [rep "lifted"]) Nothing
  , AstExternal (eIdent "val") 0 "thunk" "other" (Just [rep "lifted"]) Nothing
  ]

-- | Method owner is the generated module class in the existing
-- @hs/<unit>/<module>@ gate shape (Linker admits exactly the module
-- class or @$@-suffixed classes within it, never a per-binding
-- @hs/<unit>/<module>/<binding>@ class). Method names are unique per
-- binding across the module, assigned sequentially in document order;
-- block labels (the 'BlockPlans' keys) stay per-binding. The worker
-- identity keeps real module spellings.
miniPlan :: WorkerIdent -> String -> Plan
miniPlan worker method =
  Plan worker (MethodRef ("hs/" ++ wUnit worker ++ "/" ++ wModule worker) method) docHash srcHash
    exactReserved [] [OLabel "b0" [0, 1], OLdcInt 2, OIReturn]
    (Admission worker docHash srcHash planGate)

workerFor :: String -> WorkerIdent
workerFor name = WorkerIdent unit modul name "v"

-- | Wrong source roles cannot be hidden by table partitioning: a called
-- CAF is no function import, and unsupported function values keep refusing.
externalRoleRefusals :: IO ()
externalRoleRefusals = do
  let change name update = miniDoc { astExternals =
        [if ident == eIdent name then update ext else ext
        | ext@(AstExternal ident _ _ _ _ _) <- astExternals miniDoc] }
      role lf (AstExternal ident arity _ details reps deadEnd) =
        AstExternal ident arity lf details reps deadEnd
      withArity n (AstExternal ident _ lf details reps deadEnd) =
        AstExternal ident n lf details reps deadEnd
  assert "a called thunk cannot become a function Info import"
    (isLeft (produceModule (change "print" (role "thunk")) docHash srcHash miniPlans))
  assert "source call arity must agree with its external declaration"
    (isLeft (produceModule (change "print" (withArity 2)) docHash srcHash miniPlans))
  assert "an unsupported imported function value cannot silently disappear"
    (isLeft (produceModule (change "val" (role "function")) docHash srcHash miniPlans))

miniPlans :: BlockPlans
miniPlans =
  [ ((lmIdent "f", "b0"), miniPlan (workerFor "f") "b0")
  , ((lmIdent "g", "b0"), miniPlan (workerFor "g") "b1")
  , ((lmIdent "g", "b1"), miniPlan (workerFor "g") "b2")
  , ((lmIdent "h", "b0"), miniPlan (workerFor "h") "b3")
  , ((lmIdent "k", "b0"), miniPlan (workerFor "k") "b4")
  ]
  where
    lmIdent name = LM.Identity "binding" unit modul name "v" Nothing Nothing

positiveAssembly :: IO ()
positiveAssembly = case produceModule miniDoc docHash srcHash miniPlans of
  Left why -> ioError (userError ("mini module refused: " ++ why))
  Right pm -> do
    let request = pmRequest pm
    assert "six bindings assembled" (length (mrBindings request) == 6)
    assert "only the two callable imports are assembled in declaration order"
      (map LM.importId (mrImports request)
        == [LM.Identity "binding" "b" "Ext" name "v" Nothing Nothing | name <- ["print", "trace"]])
    assert "external value retains its source-proven CAF cell"
      (LM.StaticEntry (LM.Identity "binding" "b" "Ext" "val" "v" Nothing Nothing) "caf"
        `elem` mrStatics request)
    assert "four contracts assembled" (length (pmContracts pm) == 4)
    assert "no program entry for the library module" (mrProgramEntry request == Nothing)
    assert "five block entries" (length (mrBlockEntries request) == 5)
    assert "trace import agrees on two args"
      (any (\imp -> LM.importArity imp == 2) (mrImports request))
    case parseModuleRequest (encodeModuleRequest request) of
      Left why -> ioError (userError ("request re-parse refused: " ++ why))
      Right back -> assert "request round-trips" (back == request)
    mapM_ roundTripContract (pmContracts pm)
    case [c | c <- pmContracts pm, contractName c == "g"] of
      [gContract] -> do
        assert "g contract suspends" (length (bcBlocks gContract) == 2)
        assert "g resume owns the I# use" (contractConUses gContract == 1)
      _ -> ioError (userError "g contract missing")
    where
      contractName = LM.identName . bcBinding
      contractConUses c = sum (map (length . bbConUses) (bcBlocks c))

roundTripContract :: BodyContract -> IO ()
roundTripContract contract = case parseBodyContract (encodeBodyContract contract) of
  Left why -> ioError (userError ("contract re-parse refused: " ++ why))
  Right back -> assert "contract round-trips" (back == contract)

-- | A single-VOID-formal function (the observed Hello @main1@ shape)
-- assembles: arity counts the declared formal, the erased formal
-- contributes the @"void"@ spelling, and the reserved VOID external
-- occupies neither a runtime import nor a value cell.
voidFormalAssembly :: IO ()
voidFormalAssembly = case produceModule voidDoc docHash srcHash voidPlans of
  Left why -> ioError (userError ("void module refused: " ++ why))
  Right pm -> do
    let request = pmRequest pm
    assert "one void binding assembled" (length (mrBindings request) == 1)
    case mrBindings request of
      [binding] -> do
        assert "void formal keeps arity one" (mbArity binding == Just 1)
        assert "void formal erases to void" (mbArgReps binding == Just ["void"])
      _ -> ioError (userError "void binding missing")
    assert "unused ordinary void-valued declaration has no runtime import"
      (length (mrImports request) == 1)
    assert "void call arg stays void"
      (any (\imp -> LM.importArity imp == 1 && LM.importArgReps imp == ["void"])
        (mrImports request))
    assert "void request validates" (validateModuleRequest request == Right ())
    case parseModuleRequest (encodeModuleRequest request) of
      Left why -> ioError (userError ("void request re-parse refused: " ++ why))
      Right back -> assert "void request round-trips" (back == request)
  where
    voidDoc = AstDoc "2.2" unit modul []
      [ AstBindGroup False [AstBind vTopBinder vRhs] ]
      [] []
      [ AstExternal (eIdent "sink") 1 "function" "other" (Just [rep "lifted"]) Nothing
      , AstExternal voidPrimIdentity 0 "absent" "other" (Just []) Nothing
      ]
    vTopBinder = AstBinder (bIdent "v") [] (Just True)
    vLocalVoid = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)
    vBody = AstApp (eIdent "sink") [AstVar voidPrimIdentity]
    vRhs = AstClosure "reentrant" "dont-care" [] [AstBinder vLocalVoid [] Nothing] vBody (Just [rep "lifted"]) Nothing
    voidPlans =
      [ ((LM.Identity "binding" unit modul "v" "v" Nothing Nothing, "b0")
        , miniPlan (workerFor "v") "b0")
      ]

-- | The exact compiler-reserved erased token has no Loader import. Its
-- declaration still has to be truthful; a similarly spelled callable global
-- retains its ordinary import row.
erasedVoidImportAssembly :: IO ()
erasedVoidImportAssembly = do
  case produceModule (doc [sink, erased, namesake]) docHash srcHash plans of
    Left why -> ioError (userError ("erased-void module refused: " ++ why))
    Right pm -> do
      let request = pmRequest pm
          keys = map LM.importId (mrImports request)
      assert "erased void# and unused values are omitted from runtime imports"
        (keys == [sinkKey])
      assert "erased void argument keeps its logical call position"
        (case mrImports request of
          first : _ -> LM.importArity first == 1 && LM.importArgReps first == ["void"]
          _ -> False)
      assert "erased void request validates" (validateModuleRequest request == Right ())
  let namesakeCall = AstDoc "2.2" unit modul []
        [AstBindGroup False [AstBind top
          (AstClosure "reentrant" "dont-care" [] [formal]
            (AstApp (eIdent "void#") [AstVar voidPrimIdentity]) (Just [rep "lifted"]) Nothing)]]
        [] [] [erased, AstExternal (eIdent "void#") 1 "function" "other" (Just [rep "lifted"]) Nothing]
  case produceModule namesakeCall docHash srcHash plans of
    Left why -> ioError (userError ("ordinary void# namesake refused: " ++ why))
    Right pm -> assert "same-name ordinary function is not erased"
      (map LM.importId (mrImports (pmRequest pm)) == [namesakeKey])
  mapM_ (\(label, external) -> assert label
    (isLeft (produceModule (doc [sink, external]) docHash srcHash plans)))
    [ ("nonzero reserved void arity refuses", voidDecl 1 "absent" "other" (Just []) Nothing)
    , ("callable reserved void lifecycle refuses", voidDecl 0 "function" "other" (Just []) Nothing)
    , ("reserved void details contradiction refuses", voidDecl 0 "absent" "con-worker" (Just []) Nothing)
    , ("reserved void runtime representation refuses", voidDecl 0 "absent" "other" (Just [rep "lifted"]) Nothing)
    , ("missing reserved void representations refuse", voidDecl 0 "absent" "other" Nothing Nothing)
    , ("dead-end reserved void declaration refuses", voidDecl 0 "absent" "other" (Just []) (Just True))
    ]
  assert "duplicate reserved void declarations refuse"
    (isLeft (produceModule (doc [sink, erased, erased]) docHash srcHash plans))
  let called = AstDoc "2.2" unit modul []
        [AstBindGroup False [AstBind top
          (AstClosure "reentrant" "dont-care" [] [formal]
            (AstApp voidPrimIdentity []) (Just []) Nothing)]] [] [] [erased]
  assert "reserved void used as a callee refuses"
    (isLeft (produceModule called docHash srcHash plans))
  where
    sinkKey = LM.Identity "binding" "b" "Ext" "sink" "v" Nothing Nothing
    namesakeKey = LM.Identity "binding" "b" "Ext" "void#" "v" Nothing Nothing
    sink = AstExternal (eIdent "sink") 1 "function" "other" (Just [rep "lifted"]) Nothing
    namesake = AstExternal (eIdent "void#") 0 "absent" "other" (Just []) Nothing
    voidDecl = AstExternal voidPrimIdentity
    erased = voidDecl 0 "absent" "other" (Just []) Nothing
    top = AstBinder (bIdent "v") [] (Just True)
    formal = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)) [] Nothing
    doc externals = AstDoc "2.2" unit modul []
      [AstBindGroup False [AstBind top
        (AstClosure "reentrant" "dont-care" [] [formal]
          (AstApp (eIdent "sink") [AstVar voidPrimIdentity]) (Just [rep "lifted"]) Nothing)]]
      [] [] externals
    plans = [((LM.Identity "binding" unit modul "v" "v" Nothing Nothing, "b0"), miniPlan (workerFor "v") "b0")]

-- | An explicit empty result representation list is a known VOID
-- result for a reentrant worker. Preserve it as @Just []@ through
-- request validation and round-trip; an omitted declaration remains
-- unknown and refuses.
emptyResultAssembly :: IO ()
emptyResultAssembly = case produceModule emptyDoc docHash srcHash emptyPlans of
  Left why -> ioError (userError ("empty-result module refused: " ++ why))
  Right pm -> do
    case mrBindings (pmRequest pm) of
      [binding] -> assert "empty result reps stay explicitly known"
        (mbResultReps binding == Just [])
      _ -> ioError (userError "empty-result binding missing")
    assert "empty result request validates"
      (validateModuleRequest (pmRequest pm) == Right ())
    case parseModuleRequest (encodeModuleRequest (pmRequest pm)) of
      Left why -> ioError (userError ("empty-result request re-parse refused: " ++ why))
      Right back -> assert "empty result request round-trips" (back == pmRequest pm)
    assert "unknown result reps remain refused"
      (isLeft (produceModule unknownDoc docHash srcHash emptyPlans))
    assert "empty CAF result reps remain outside the producer scope"
      (isLeft (produceModule emptyCafDoc docHash srcHash emptyPlans))
  where
    top = AstBinder (bIdent "voidResult") [rep "lifted"] (Just True)
    formal = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0))
      [rep "lifted"] Nothing
    body = AstApp (eIdent "sink") [AstVar (binderIdent formal)]
    rhs reps = AstClosure "reentrant" "dont-care" [] [formal] body reps Nothing
    emptyDoc = AstDoc "2.2" unit modul []
      [AstBindGroup False [AstBind top (rhs (Just []))]] [] []
      [AstExternal (eIdent "sink") 1 "function" "other" (Just []) Nothing]
    unknownDoc = AstDoc "2.2" unit modul []
      [AstBindGroup False [AstBind top (rhs Nothing)]] [] []
      [AstExternal (eIdent "sink") 1 "function" "other" (Just []) Nothing]
    emptyCafDoc = AstDoc "2.2" unit modul []
      [AstBindGroup False [AstBind top
        (AstClosure "updatable" "caf" [] [] (AstApp (eIdent "sink") []) (Just []) Nothing)]] [] []
      [AstExternal (eIdent "sink") 0 "function" "other" (Just []) Nothing]
    emptyPlans =
      [ ((LM.Identity "binding" unit modul "voidResult" "v" Nothing Nothing, "b0")
        , miniPlan (workerFor "voidResult") "b0")
      ]

-- | Static character literals admit as codepoint words
-- (See Note [Static char literal] in ModuleProduce): BMP, supplementary
-- and NUL codepoints all decode, and a static @C#@ cell assembles its
-- word, while malformed literals fail closed -- a string cell and an
-- out-of-range codepoint spelling both refuse. The lane admits the
-- literal kind, never a name: no constructor or binding spelling
-- decides the word.
staticCharAssembly :: IO ()
staticCharAssembly = do
  assert "BMP char decodes to its codepoint" (staticCharLiteral "97" == Right 97)
  assert "supplementary char decodes to its codepoint" (staticCharLiteral "128512" == Right 128512)
  assert "NUL char decodes to zero" (staticCharLiteral "0" == Right 0)
  assert "in-memory single-char spelling decodes" (staticCharLiteral "a" == Right 97)
  assert "out-of-range codepoint refuses" (isLeft (staticCharLiteral "1114112"))
  assert "negative codepoint refuses" (isLeft (staticCharLiteral "-1"))
  assert "unparseable char spelling refuses" (isLeft (staticCharLiteral "nope"))
  assert "empty char spelling refuses" (isLeft (staticCharLiteral ""))
  case produceModule charDoc docHash srcHash [] of
    Left why -> ioError (userError ("char module refused: " ++ why))
    Right pm -> assert "char static assembles its codepoint word"
      (LM.StaticDef charIdent charConIdent [LM.ArgWord "97"] `elem` mrStaticDefs (pmRequest pm))
  assert "string static cell still refuses"
    (isLeft (produceModule (charDocWithArg (AstLitArg (StringLiteral "6869"))) docHash srcHash []))
  assert "out-of-range char static cell still refuses"
    (isLeft (produceModule (charDocWithArg (AstLitArg (CharLiteral "1114112"))) docHash srcHash []))
  where
    charIdent = LM.Identity "binding" unit modul "ch" "v" Nothing Nothing
    charConIdent = LM.Identity "constructor" unit modul "Ch" "d" Nothing Nothing
    charDoc = charDocWithArg (AstLitArg (CharLiteral "97"))
    charDocWithArg arg = AstDoc "2.2" unit modul []
      [AstBindGroup False [AstBind charBinder (AstConRhs "dont-care" charCon [arg] Nothing)]]
      [AstConstructor charCon charTycon 0 1 (FieldReps [rep "word"])]
      [AstTycon charTycon [(charCon, 0)]]
      []
    charBinder = AstBinder (bIdent "ch") [rep "lifted"] (Just True)
    charCon = AstIdent ConstructorEntity (Just unit) (Just modul) "d" "Ch" Nothing Nothing
    charTycon = AstIdent TyconEntity (Just unit) (Just modul) "d" "Char" Nothing Nothing

refusalRows :: IO ()
refusalRows = do
  assert "missing block plan refuses"
    (isLeft (produceModule miniDoc docHash srcHash (drop 1 miniPlans)))
  assert "bad document hash refuses"
    (isLeft (produceModule miniDoc (replicate 63 'a') srcHash miniPlans))
  assert "single-entry update refuses" (isLeft (produceModule singleEntryDoc docHash srcHash miniPlans))
  assert "undeclared constructor refuses" (isLeft (produceModule badConDoc docHash srcHash miniPlans))
  assert "static argument naming an import refuses" (isLeft (produceModule importArgDoc docHash srcHash miniPlans))
  assert "missing exported flag refuses" (isLeft (produceModule noExportDoc docHash srcHash miniPlans))
  assert "nested case refuses" (isLeft (produceModule nestedCaseDoc docHash srcHash miniPlans))
  assert "foreign operation refuses" (isLeft (produceModule foreignOpDoc docHash srcHash miniPlans))
  assert "ambiguous program entry refuses" (isLeft (produceModule twoMainsDoc docHash srcHash twoMainsPlans))
  where
    singleEntryDoc = miniDoc
      { astItems = AstString (sBinder "$s" "48656c6c6f") "48656c6c6f" : AstBindGroup False [AstBind fBinder fRhsSingle] : drop 2 (astItems miniDoc) }
    fRhsSingle = AstClosure "single-entry" "dont-care" [] [xBinder] fBody (Just [rep "int"]) Nothing
    badConDoc = miniDoc
      { astItems = AstString (sBinder "$s" "48656c6c6f") "48656c6c6f" : AstBindGroup False [AstBind fBinder fRhs] : AstBindGroup False [AstBind (AstBinder (bIdent "g") [rep "int"] (Just True)) gRhs] : AstBindGroup False [AstBind (AstBinder (bIdent "h") [rep "lifted"] (Just True)) hRhs] : AstBindGroup False [AstBind kBinder kRhs] : [AstBindGroup False [AstBind (AstBinder (bIdent "cell") [rep "lifted"] (Just True)) badCellRhs]] }
    badCellRhs = AstConRhs "dont-care" (cIdent "Nope") [AstVar (bIdent "$s")] Nothing
    importArgDoc = miniDoc
      { astItems = AstString (sBinder "$s" "48656c6c6f") "48656c6c6f" : AstBindGroup False [AstBind fBinder fRhs] : AstBindGroup False [AstBind (AstBinder (bIdent "g") [rep "int"] (Just True)) gRhs] : AstBindGroup False [AstBind (AstBinder (bIdent "h") [rep "lifted"] (Just True)) hRhs] : AstBindGroup False [AstBind kBinder kRhs] : [AstBindGroup False [AstBind (AstBinder (bIdent "cell") [rep "lifted"] (Just True)) importCellRhs]] }
    importCellRhs = AstConRhs "dont-care" mkCon [AstVar (eIdent "print")] Nothing
    noExportDoc = miniDoc
      { astItems = AstString (sBinder "$s" "48656c6c6f") "48656c6c6f" : AstBindGroup False [AstBind noExportBinder fRhs] : drop 2 (astItems miniDoc) }
    noExportBinder = AstBinder (bIdent "f") [rep "int"] Nothing
    nestedCaseDoc = miniDoc
      { astItems = AstString (sBinder "$s" "48656c6c6f") "48656c6c6f" : AstBindGroup False [AstBind fBinder fRhsNested] : drop 2 (astItems miniDoc) }
    fRhsNested = AstClosure "reentrant" "dont-care" [] [xBinder] nestedBody (Just [rep "int"]) Nothing
    nestedBody = AstCase inner rBinder (PrimAlt (rep "int")) [AstAlt DefaultAlt [] (AstLit (NumberLiteral "int" "0"))]
    inner = AstCase (AstLit (NumberLiteral "int" "1")) rBinder (PrimAlt (rep "int")) [AstAlt DefaultAlt [] (AstLit (NumberLiteral "int" "2"))]
    foreignOpDoc = miniDoc
      { astItems = AstString (sBinder "$s" "48656c6c6f") "48656c6c6f" : AstBindGroup False [AstBind fBinder fRhsForeign] : drop 2 (astItems miniDoc) }
    fRhsForeign = AstClosure "reentrant" "dont-care" [] [xBinder] foreignBody (Just [rep "int"]) Nothing
    foreignBody = AstOp (ForeignStatic "lib" "sym" "t" True) [AstVar (binderIdent xBinder)] [rep "int"] Nothing
    twoMainsDoc = AstDoc "2.2" unit modul []
      [ AstBindGroup False [AstBind mainBinder mainRhs]
      , AstBindGroup False [AstBind mainBinder mainRhs]
      ]
      [] [] []
    mainBinder = AstBinder (AstIdent BindingEntity (Just unit) (Just ":Main") "v" "main" Nothing Nothing) [rep "lifted"] (Just True)
    mainRhs = AstClosure "updatable" "caf" [] [] hBody (Just [rep "lifted"]) Nothing
    twoMainsPlans =
      [ ((LM.Identity "binding" unit ":Main" "main" "v" Nothing Nothing, "b0"), miniPlan (WorkerIdent unit ":Main" "main" "v") "b0")
      , ((LM.Identity "binding" unit ":Main" "main" "v" Nothing Nothing, "b1"), miniPlan (WorkerIdent unit ":Main" "main" "v") "b1")
      ]

-- | The parked input families route through their source-proven
-- body alternatives: the actual stdin-wakeup capture assembles all
-- seven roles (nested cases included) with binding-row agreement,
-- an altered primop still refuses at the generic lane, and the
-- assembled awaitPark alternative lowers while a resume-truncated
-- one refuses. Component check, not a compiled-Haskell
-- qualification.
parkedRoutingAssembly :: IO ()
parkedRoutingAssembly = do
  raw <- readFile "tests/e2e/fixtures/source-to-jar-demo/stdin-wakeup/Main.jstg.json"
  val <- expectRight "parked JSON" (parseJson raw)
  doc <- expectRight "parked AST" (readAstDoc val)
  produced <- expectRight "parked producer" (produceModule doc parkedDocHash parkedSrcHash [])
  let req = pmRequest produced
  expectRight "parked request validates" (validateModuleRequest req)
  let ctorNames = map (LM.identName . LM.ctorId) (mrConstructors req)
  assert "snapshot triple stays a bank contract, never a table row"
    ("(#,,#)" `notElem` ctorNames)
  assert "boxed payload constructor keeps its table row"
    ("I#" `elem` ctorNames)
  mapM_ (checkParkedRole req) parkedRoles
  let bogus = mutatePrimop "threadStatus#" "threadStatusBogus#" doc
  case produceModule bogus parkedDocHash parkedSrcHash [] of
    Left got -> assert "altered awaitPark refuses at the generic lane"
      ("nested case is outside the producer scope" `isInfixOf` got)
    Right _ -> fail "bogus-primop awaitPark unexpectedly admitted"
  awaitAlt <- case [a | a <- mrBodyAlts req, LM.identName (rbaIdent a) == "awaitPark"] of
    [a] -> pure a
    _ -> fail "awaitPark alternative"
  assert "awaitPark owns resume rows" (not (null (bodyAltResumes awaitAlt)))
  _ <- expectRight "assembled awaitPark lowers" (lowerParkedInputMethods doc req awaitAlt)
  let forged = case awaitAlt of
        RefCaseBodyAlt i l k ar ii refs caps s r rs -> RefCaseBodyAlt i l k ar ii refs caps s r (take 1 rs)
        _ -> awaitAlt
  case lowerParkedInputMethods doc req forged of
    Left _ -> pure ()
    Right _ -> fail "resume-truncated awaitPark unexpectedly lowered"
  putStrLn "ModuleProduceCheck: parked routing assembly and refusals passed"
  where
    parkedRoles = ["awaitPark", "readerChild", "$wprog", "emit", "c_write", "c_belch", "emitReady"]
    parkedDocHash = "5b6a4e0b482b3eaab3bbd4ff7c962cb8c81582e81bd74f3b1c7902181cfe4903"
    parkedSrcHash = "b825eb1bcf3cfaa1541bca155fd7c0f1a13fb667ba0d4d032561573a9015fd9f"

checkParkedRole :: ModuleRequest -> String -> IO ()
checkParkedRole req role = do
  alt <- case [a | a <- mrBodyAlts req, LM.identName (rbaIdent a) == role] of
    [a] -> pure a
    _ -> fail ("parked role without exactly one alternative: " ++ role)
  case [b | b <- mrBindings req, mbId b == rbaIdent alt] of
    [row] -> do
      assert ("parked label agrees for " ++ role) (mbLabel row == Just (rbaLabel alt))
      assert ("parked infos index agrees for " ++ role) (rbaInfoIndex alt == fromInteger (rbaLabel alt))
    _ -> fail ("parked role without exactly one binding row: " ++ role)
  let resumes = bodyAltResumes alt
  assert ("parked resumes run consecutively for " ++ role)
    (map crLabel resumes == [rbaLabel alt + 1 .. rbaLabel alt + toInteger (length resumes)])

mutatePrimop :: String -> String -> AstDoc -> AstDoc
mutatePrimop from to doc = doc { astItems = map mutateItem (astItems doc) }
  where
    mutateItem g = case g of
      AstBindGroup rec bs -> AstBindGroup rec (map mutateBind bs)
      _ -> g
    mutateBind (AstBind b rhs) = AstBind b (mutateRhs rhs)
    mutateRhs rhs = case rhs of
      AstClosure u c f args body reps dd -> AstClosure u c f args (mutateExpr body) reps dd
      _ -> rhs
    mutateExpr e = case e of
      AstOp (PrimOp n) args reps ticks ->
        if n == from then AstOp (PrimOp to) args reps ticks else e
      AstCase s b t alts -> AstCase (mutateExpr s) b t (map mutateAlt alts)
      AstLet b bs body -> AstLet b (map mutateBind bs) (mutateExpr body)
      AstLetNoEscape b bs body -> AstLetNoEscape b (map mutateBind bs) (mutateExpr body)
      AstTick t body -> AstTick t (mutateExpr body)
      _ -> e
    mutateAlt (AstAlt c bs rhs) = AstAlt c bs (mutateExpr rhs)

expectRight :: String -> Either String a -> IO a
expectRight label = either (fail . ((label ++ ": ") ++) ) pure

-- | The STM Main @$wrun*@ import wrapper contributes its saturated
-- call site to the import rows. The scalar skeleton never sees the
-- wrapper body (call-free single-block skeleton, no emitter plan),
-- so without the @$wrun*@ lane the agreed row is missing and the
-- lowering refuses the wrapper at its import-declaration gate. The
-- agreed row describes the CALL result: arity 1, @[void]@ actuals,
-- @int@ result — sourced from the WRAPPER's own declared result, not
-- the callee external's declared closure value (@lifted@, which the
-- fixture replays from the real capture). The lowering's pre-existing
-- @int@ pin stays the backstop: a forged @lifted@ result refuses, and
-- a wrapper whose declared result is not @int@ is never owed a row.
wrunImportAssembly :: IO ()
wrunImportAssembly = do
  case produceModule wrunDoc docHash srcHash [] of
    Left why -> ioError (userError ("wrun module refused: " ++ why))
    Right pm -> do
      assert "one wrun binding assembled" (length (mrBindings (pmRequest pm)) == 1)
      assert "wrun wrapper yields its exact declared import row"
        (mrImports (pmRequest pm) == [LM.Import wrunEntryKey 1 ["void"] (Just ["int"])])
  assert "wrun body over an undeclared external refuses"
    (isLeft (produceModule wrunUndeclaredDoc docHash srcHash []))
  assert "wrun wrapper whose declared result is not int refuses"
    (isLeft (produceModule wrunNonIntDoc docHash srcHash []))
  case forgedWrunImports of
    Left _ -> pure ()
    Right _ -> ioError (userError "forged wrun result was admitted")
  case produceModule wrunDroppedDoc docHash srcHash wrunDroppedPlans of
    Left why -> ioError (userError ("dropped-call module refused: " ++ why))
    Right pm -> assert "dropped call site removes the import row"
      (mrImports (pmRequest pm) == [])
  where
    wrunTop name = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing Nothing
    wrunVoid n = AstBinder
      (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just n)) [] Nothing
    wrunRhs callee = AstClosure "reentrant" "dont-care" [] [wrunVoid 0, wrunVoid 1]
      (AstApp callee [AstVar voidPrimIdentity]) (Just [rep "int"]) Nothing
    wrunItem callee = AstBindGroup False
      [AstBind (AstBinder (wrunTop "$wrunSuccess") [rep "lifted"] (Just True)) (wrunRhs callee)]
    wrunDoc = AstDoc "2.2" "main" "Main" []
      [wrunItem wrunEntryIdent] [] [] [wrunExternal]
    wrunUndeclaredDoc = AstDoc "2.2" "main" "Main" []
      [wrunItem wrunGhostIdent] [] [] [voidErasedExternal]
    -- | A forged @$wrun*@ site replays the callee's declared closure
    -- value (@lifted@) instead of the wrapper's declared CALL result
    -- (@int@): the wrapper-declaration lane refuses it instead of
    -- emitting a row the lowering's @int@ pin must reject.
    forgedWrunImports = do
      tops <- topBindings wrunDoc
      (_, skels, _, extDecl) <- skeletonPlacement tops wrunDoc
      refCalls <- refImportSites wrunDoc tops extDecl
      let forged =
            [(fun, arity, argReps, ["lifted"])
            | (fun, arity, argReps, _) <- refCalls]
      assembleImports wrunDoc extDecl skels forged
    -- | A @$wrun*@ spine whose wrapper declares a non-@int@ result is
    -- never claimed by the @$wrun*@ lane (which owes rows only to
    -- @int@-declared wrappers) and the scalar lane has no emitter
    -- plan for it: the module refuses.
    wrunNonIntRhs = AstClosure "reentrant" "dont-care" [] [wrunVoid 0, wrunVoid 1]
      (AstApp wrunEntryIdent [AstVar voidPrimIdentity]) (Just [rep "lifted"]) Nothing
    wrunNonIntDoc = AstDoc "2.2" "main" "Main" []
      [AstBindGroup False
        [AstBind (AstBinder (wrunTop "$wrunSuccess") [rep "lifted"] (Just True)) wrunNonIntRhs]]
      [] [] [wrunExternal]
    wrunDroppedDoc = AstDoc "2.2" "main" "Main" []
      [AstBindGroup False [AstBind wrunPlainBinder wrunPlainRhs]] [] [] [wrunExternal]
    wrunDroppedPlans =
      [ ((wrunTopKey "plain", "b0"), miniPlan (WorkerIdent "main" "Main" "plain" "v") "b0")
      ]
    wrunPlainBinder = AstBinder (wrunTop "plain") [rep "lifted"] (Just True)
    wrunPlainFormal = AstBinder
      (AstIdent BindingEntity Nothing Nothing "v" "x" Nothing (Just 0)) [rep "int"] Nothing
    wrunPlainRhs = AstClosure "reentrant" "dont-care" [] [wrunPlainFormal]
      (AstOp (PrimOp "+#")
        [AstVar (binderIdent wrunPlainFormal), AstLitArg (NumberLiteral "int" "1")]
        [rep "int"] Nothing)
      (Just [rep "int"]) Nothing

-- | The declared @$wentry*@ helper: arity 1, function lifecycle. The
-- declaration carries the closure VALUE reps (@lifted@, exactly as the
-- real capture declares the entry); the wrapper's own declared result
-- (@int@) is what the agreed import row replays, and what the
-- lowering's int protocol pins.
wrunEntryIdent :: AstIdent
wrunEntryIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentrySuccess" Nothing Nothing

wrunEntryKey :: LM.Identity
wrunEntryKey = LM.Identity "binding" "main" "CatchStmEntry" "$wentrySuccess" "v" Nothing Nothing

wrunExternal :: AstExternal
wrunExternal = AstExternal wrunEntryIdent 1 "function" "other" (Just [rep "lifted"]) Nothing

-- | A callee with no external declaration: the @$wrun*@ shape proof
-- needs declared-import membership, so the wrapper lane never claims
-- it and the scalar lane refuses the unnamable target.
wrunGhostIdent :: AstIdent
wrunGhostIdent = AstIdent BindingEntity (Just "b") (Just "Ext") "v" "$wentryGhost" Nothing Nothing

-- | The exact compiler-reserved erased token declaration, so the
-- refusal names the undeclared callee rather than the erased actual.
voidErasedExternal :: AstExternal
voidErasedExternal = AstExternal voidPrimIdentity 0 "absent" "other" (Just []) Nothing

wrunTopKey :: String -> LM.Identity
wrunTopKey name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing
-- | The collector agrees the parked placements: entry, resume and
-- ($wprog sat-action) private rows come from the source-proven
-- shape, labels run contiguously without overlap, and forged
-- resume rows (dropped, reordered, duplicated) refuse with the
-- parked claim. Component check, not a compiled-Haskell
-- qualification.
parkedCollectionAssembly :: IO ()
parkedCollectionAssembly = do
  raw <- readFile "tests/e2e/fixtures/source-to-jar-demo/stdin-wakeup/Main.jstg.json"
  val <- expectRight "parked JSON" (parseJson raw)
  doc <- expectRight "parked AST" (readAstDoc val)
  produced <- expectRight "parked producer" (produceModule doc parkedDocHash parkedSrcHash [])
  let req = pmRequest produced
  mapM_ (\b -> do
    label <- expectRight "parked source label" (sourceLabel doc (mbId b))
    assert ("parked source/producer label agrees for " ++ LM.prettyIdentity (mbId b))
      (mbLabel b == Just label))
    [b | b <- mrBindings req, LM.identName (mbId b) `elem` ("prog" : parkedRoles)]
  placed <- case collectEntryMethods doc req of
    Right p -> pure p
    Left why -> do
      probeRoles req
      fail ("parked collection: " ++ why)
  mapM_ (checkParkedPlaced placed) parkedRoles
  let allLabels = concatMap (\(_, _, _, inss) -> map miIndex inss) placed
  assert "parked method labels are distinct module globals"
    (length (nub allLabels) == length allLabels)
  progAlt <- case [a | a <- mrBodyAlts req, LM.identName (rbaIdent a) == "$wprog"] of
    [a] -> pure a
    _ -> fail "$wprog alternative"
  let progResumes = bodyAltResumes progAlt
  assert "$wprog owns resume rows" (not (null progResumes))
  let forge tag rows = case collectEntryMethods doc (req { mrBodyAlts = map (graftAlt rows) (mrBodyAlts req) }) of
        Left got -> assert tag ("collection parked" `isInfixOf` got)
        Right _ -> fail (tag ++ ": forged $wprog alt unexpectedly collected")
      graftAlt rows a
        | rbaIdent a == rbaIdent progAlt = case a of
            RefCaseBodyAlt i l k ar ii refs caps s r _ -> RefCaseBodyAlt i l k ar ii refs caps s r rows
            _ -> a
        | otherwise = a
  forge "dropped $wprog resume refuses" (take (length progResumes - 1) progResumes)
  forge "reordered $wprog resumes refuse" (reverse progResumes)
  forge "duplicated $wprog resume refuses" (progResumes ++ take 1 progResumes)
  putStrLn "ModuleProduceCheck: parked collection claims and refusals passed"
  where
    parkedRoles = ["awaitPark", "readerChild", "$wprog", "emit", "c_write", "c_belch", "emitReady"]
    parkedDocHash = "5b6a4e0b482b3eaab3bbd4ff7c962cb8c81582e81bd74f3b1c7902181cfe4903"
    parkedSrcHash = "b825eb1bcf3cfaa1541bca155fd7c0f1a13fb667ba0d4d032561573a9015fd9f"

checkParkedPlaced :: [(LM.Identity, Integer, Maybe Plan, [MethodInfo])] -> String -> IO ()
checkParkedPlaced placed role = do
  (label, infos) <- case [(l, inss) | (i, l, _, inss) <- placed, LM.identName i == role] of
    [(l, inss)] -> pure (l, inss)
    _ -> fail ("parked role without exactly one placement: " ++ role)
  (entry, resumes) <- case infos of
    (e : rs) -> pure (e, rs)
    [] -> fail ("parked role without methods: " ++ role)
  assert ("parked entry claims its label for " ++ role)
    (miIndex entry == fromInteger label
      && miName entry == "b" ++ show label && miKind entry == Function)
  assert ("parked rows run consecutively for " ++ role)
    (map (toInteger . miIndex) resumes == [label + 1 .. label + toInteger (length resumes)])
  case (role, reverse resumes) of
    ("$wprog", final : middle) -> assert "$wprog owns its private FUNCTION row"
      (miKind final == Function && all (== ReturnPoint) (map miKind middle))
    ("$wprog", []) -> fail "$wprog owns no rows"
    (_, []) -> pure ()
    _ -> assert ("parked resumes are return points for " ++ role)
      (all (== ReturnPoint) (map miKind resumes))

probeRoles :: ModuleRequest -> IO ()
probeRoles req = mapM_ probe (mrBindings req)
  where
    probe b = case [a | a <- mrBodyAlts req, rbaIdent a == mbId b] of
      [a] -> hPutStrLn stderr (LM.identName (mbId b) ++ " resumes=" ++ show (length (bodyAltResumes a)))
      _ -> hPutStrLn stderr (LM.identName (mbId b) ++ " no-alt")

-- | The Main @$wmain@ print driver joins its three print imports and
-- its three value statics through the producer: the nested
-- @itos@\/@unpackAppendCString#@\/@hPutStr2@ calls the scalar skeleton
-- never sees still agree through every existing import gate, and the
-- @[]@ nil, @stdout@ handle and @True@ flag still resolve to their
-- declaration-derived static kinds. One worker keeps the fixture
-- small; the sibling proof pins the multi-level shape. Source-only:
-- the document below is synthetic and hand-built (unit @main@,
-- module @Main@), mirroring the proven one-level print finale; no
-- fixture files, no JVM execution.
printWrunIdent :: AstIdent
printWrunIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "$wrunP" Nothing Nothing

printEntryIdent :: AstIdent
printEntryIdent = AstIdent BindingEntity (Just "main") (Just "PrintHelper") "v" "$wentryP" Nothing Nothing

printEntryKey :: LM.Identity
printEntryKey = LM.Identity "binding" "main" "PrintHelper" "$wentryP" "v" Nothing Nothing

printEntryExternal :: AstExternal
printEntryExternal = AstExternal printEntryIdent 1 "function" "other" (Just [rep "lifted"]) Nothing

printVoidPrim :: AstIdent
printVoidPrim = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

printVoid0 :: AstBinder
printVoid0 = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)) [] Nothing

printVoid1 :: AstBinder
printVoid1 = AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 1)) [] Nothing

printWrunItem :: AstItem
printWrunItem = AstBindGroup False [AstBind (AstBinder printWrunIdent [rep "lifted"] (Just True))
  (AstClosure "reentrant" "dont-care" [] [printVoid0, printVoid1]
    (AstApp printEntryIdent [AstVar printVoidPrim]) (Just [rep "int"]) Nothing)]

printItosIdent :: AstIdent
printItosIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Show") "v" "itos" Nothing Nothing

printItosKey :: LM.Identity
printItosKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.Show" "itos" "v" Nothing Nothing

printItosExternal :: AstExternal
printItosExternal = AstExternal printItosIdent 2 "function" "other" (Just [rep "lifted"]) Nothing

printUnpackIdent :: AstIdent
printUnpackIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.CString") "v" "unpackAppendCString#" Nothing Nothing

printUnpackKey :: LM.Identity
printUnpackKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackAppendCString#" "v" Nothing Nothing

printUnpackExternal :: AstExternal
printUnpackExternal = AstExternal printUnpackIdent 2 "function" "other" (Just [rep "lifted"]) Nothing

printHPutIdent :: AstIdent
printHPutIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.IO.Handle.Text") "v" "hPutStr2" Nothing Nothing

printHPutKey :: LM.Identity
printHPutKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing

printHPutExternal :: AstExternal
printHPutExternal = AstExternal printHPutIdent 4 "function" "other" (Just [rep "lifted"]) Nothing

printNilIdent :: AstIdent
printNilIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "[]" Nothing Nothing

printNilKey :: LM.Identity
printNilKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "[]" "v" Nothing Nothing

printNilExternal :: AstExternal
printNilExternal = AstExternal printNilIdent 0 "constructor" "con-worker" (Just [rep "lifted"]) Nothing

printStdoutIdent :: AstIdent
printStdoutIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.IO.Handle.FD") "v" "stdout" Nothing Nothing

printStdoutKey :: LM.Identity
printStdoutKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing

printStdoutExternal :: AstExternal
printStdoutExternal = AstExternal printStdoutIdent 0 "thunk" "other" (Just [rep "lifted"]) Nothing

printTrueIdent :: AstIdent
printTrueIdent = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "True" Nothing Nothing

printTrueKey :: LM.Identity
printTrueKey = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing

printTrueExternal :: AstExternal
printTrueExternal = AstExternal printTrueIdent 0 "constructor" "con-worker" (Just [rep "lifted"]) Nothing

printUnitHashVar :: AstIdent
printUnitHashVar = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "(##)" Nothing Nothing

printUnitHashCon :: AstIdent
printUnitHashCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

printUnitHashExternal :: AstExternal
printUnitHashExternal = AstExternal printUnitHashVar 0 "constructor" "con-worker" (Just []) Nothing

printMkSoloCon :: AstIdent
printMkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

printPrefixIdent :: AstIdent
printPrefixIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "mainP" Nothing Nothing

printPrefixKey :: LM.Identity
printPrefixKey = LM.Identity "binding" "main" "Main" "mainP" "v" Nothing Nothing

printPrefixItem :: AstItem
printPrefixItem = AstString (AstBinder printPrefixIdent [rep "addr"] (Just True)) "7072696e7420"

printWw :: AstIdent
printWw = AstIdent BindingEntity Nothing Nothing "v" "wwP" Nothing (Just 0)

printWild :: AstIdent
printWild = AstIdent BindingEntity Nothing Nothing "v" "wildP" Nothing (Just 0)

printSatEven :: AstIdent
printSatEven = AstIdent BindingEntity Nothing Nothing "v" "satEven" Nothing (Just 0)

printSatOdd :: AstIdent
printSatOdd = AstIdent BindingEntity Nothing Nothing "v" "satOdd" Nothing (Just 0)

printDs :: AstIdent
printDs = AstIdent BindingEntity Nothing Nothing "v" "dsP" Nothing (Just 0)

printIpv :: AstIdent
printIpv = AstIdent BindingEntity Nothing Nothing "v" "ipvP" Nothing (Just 0)

printDriverIdent :: AstIdent
printDriverIdent = AstIdent BindingEntity (Just "main") (Just "Main") "v" "$wdrvP" Nothing Nothing

printDriverRhs :: AstRhs
printDriverRhs = AstClosure "reentrant" "dont-care" [] [printVoid0]
  (AstCase (AstApp printWrunIdent [AstVar printVoidPrim, AstVar printUnitHashVar])
    (AstBinder printWild [rep "int"] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt printMkSoloCon) [AstBinder printWw [rep "int"] Nothing]
      (AstLet False
        [AstBind (AstBinder printSatEven [rep "lifted"] Nothing)
          (AstClosure "updatable" "current" [printWw] []
            (AstLet False
              [AstBind (AstBinder printSatOdd [rep "lifted"] Nothing)
                (AstClosure "single-entry" "current" [printWw] []
                  (AstApp printItosIdent [AstVar printWw, AstVar printNilIdent]) (Just [rep "lifted"]) Nothing)]
              (AstApp printUnpackIdent [AstVar printPrefixIdent, AstVar printSatOdd]))
            (Just [rep "lifted"]) Nothing)]
        (AstCase (AstApp printHPutIdent [AstVar printStdoutIdent, AstVar printSatEven, AstVar printTrueIdent, AstVar printVoidPrim])
          (AstBinder printDs [rep "lifted"] Nothing) (MultiAlt 1)
          [AstAlt (DataAlt printMkSoloCon) [AstBinder printIpv [rep "lifted"] Nothing]
            (AstCon printUnitHashCon [] [])]))])
  (Just []) Nothing

printDriverItem :: AstItem
printDriverItem = AstBindGroup False [AstBind (AstBinder printDriverIdent [rep "lifted"] (Just True)) printDriverRhs]

printDoc :: AstDoc
printDoc = AstDoc "2.2-draft" "main" "Main" []
  [printWrunItem, printPrefixItem, printDriverItem] [] []
  [ printEntryExternal
  , printUnitHashExternal
  , printItosExternal
  , printUnpackExternal
  , printHPutExternal
  , printNilExternal
  , printStdoutExternal
  , printTrueExternal
  ]

-- | The direct-tail companion: the same worker nest with an imported
-- final dispatch instead of the print finale, while the print
-- externals stay declared but unused. It pins the direct branch of
-- the print union: a direct tail owes no print row and stages no
-- print static, and the sibling contracts stay unconsulted.
printDirectTargetIdent :: AstIdent
printDirectTargetIdent = AstIdent BindingEntity (Just "main") (Just "PrintHelper") "v" "printResult" Nothing Nothing

printDirectTargetExternal :: AstExternal
printDirectTargetExternal = AstExternal printDirectTargetIdent 2 "function" "other" (Just [rep "lifted"]) Nothing

printDirectDriverRhs :: AstRhs
printDirectDriverRhs = AstClosure "reentrant" "dont-care" [] [printVoid0]
  (AstCase (AstApp printWrunIdent [AstVar printVoidPrim, AstVar printUnitHashVar])
    (AstBinder printWild [rep "int"] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt printMkSoloCon) [AstBinder printWw [rep "int"] Nothing]
      (AstApp printDirectTargetIdent [AstVar printWw, AstVar printVoidPrim])])
  (Just []) Nothing

printDirectDriverItem :: AstItem
printDirectDriverItem = AstBindGroup False [AstBind (AstBinder printDriverIdent [rep "lifted"] (Just True)) printDirectDriverRhs]

printDirectDoc :: AstDoc
printDirectDoc = AstDoc "2.2-draft" "main" "Main" []
  [printWrunItem, printDirectDriverItem] [] []
  [ printEntryExternal
  , printUnitHashExternal
  , printDirectTargetExternal
  , printItosExternal
  , printUnpackExternal
  , printHPutExternal
  , printNilExternal
  , printStdoutExternal
  , printTrueExternal
  ]

printDriverAssembly :: IO ()
printDriverAssembly = do
  assert "print void token matches the reserved erasure"
    (printVoidPrim == voidPrimIdentity)
  case produceModule printDoc docHash srcHash [] of
    Left why -> ioError (userError ("print driver module refused: " ++ why))
    Right pm -> do
      let request = pmRequest pm
      assert "print driver keeps its $wrun import row beside the three print rows"
        (mrImports request
          == [ LM.Import printEntryKey 1 ["void"] (Just ["int"])
             , LM.Import printItosKey 2 ["int", "lifted"] (Just ["lifted"])
             , LM.Import printUnpackKey 2 ["addr", "lifted"] (Just ["lifted"])
             , LM.Import printHPutKey 4 ["lifted", "lifted", "lifted", "void"] (Just ["lifted"])
             ])
      assert "print nil keeps its declaration-derived static row"
        (LM.StaticEntry printNilKey "static" `elem` mrStatics request)
      assert "print stdout keeps its declaration-derived CAF row"
        (LM.StaticEntry printStdoutKey "caf" `elem` mrStatics request)
      assert "print True keeps its declaration-derived static row"
        (LM.StaticEntry printTrueKey "static" `elem` mrStatics request)
      assert "print prefix keeps its owned address row"
        (LM.StaticEntry printPrefixKey "addr" `elem` mrStatics request)
  printTops <- expectRight "print tops" (topBindings printDoc)
  (_, printSkels, _, printExtDecl) <- expectRight "print placement" (skeletonPlacement printTops printDoc)
  printRefCalls <- expectRight "print ref calls" (refImportSites printDoc printTops printExtDecl)
  let forgedResult =
        [(fun, arity, argReps, if fun == printItosIdent then ["int"] else expected)
        | (fun, arity, argReps, expected) <- printRefCalls]
  assert "forged print result refuses"
    (isLeft (assembleImports printDoc printExtDecl printSkels forgedResult))
  let forgedArity =
        [(fun, if fun == printUnpackIdent then 3 else arity, argReps, expected)
        | (fun, arity, argReps, expected) <- printRefCalls]
  assert "forged print arity refuses"
    (isLeft (assembleImports printDoc printExtDecl printSkels forgedArity))
  let doubled =
        printRefCalls
        ++ [(fun, arity, ["lifted", "lifted", "lifted", "lifted"], expected)
           | (fun, arity, _, expected) <- printRefCalls, fun == printHPutIdent]
  assert "disagreeing print sites refuse"
    (isLeft (assembleImports printDoc printExtDecl printSkels doubled))
  let scalarDoc = miniDoc
        { astExternals = astExternals miniDoc
          ++ [ printItosExternal
             , printUnpackExternal
             , printHPutExternal
             , printNilExternal
             , printStdoutExternal
             , printTrueExternal
             ]
        }
  case produceModule scalarDoc docHash srcHash miniPlans of
    Left why -> ioError (userError ("scalar module refused: " ++ why))
    Right pm -> do
      let request = pmRequest pm
          importKeys = map LM.importId (mrImports request)
      assert "scalar module leaks no print import"
        (printItosKey `notElem` importKeys
          && printUnpackKey `notElem` importKeys
          && printHPutKey `notElem` importKeys)
      assert "scalar module leaks no print static"
        (LM.StaticEntry printNilKey "static" `notElem` mrStatics request
          && LM.StaticEntry printStdoutKey "caf" `notElem` mrStatics request
          && LM.StaticEntry printTrueKey "static" `notElem` mrStatics request)
  directTops <- expectRight "direct tops" (topBindings printDirectDoc)
  (_, _, _, directExtDecl) <- expectRight "direct placement" (skeletonPlacement directTops printDirectDoc)
  directRows <- expectRight "direct ref calls" (refImportSites printDirectDoc directTops directExtDecl)
  assert "direct-tail driver owes no print row"
    (all (\(fun, _, _, _) -> fun /= printItosIdent && fun /= printUnpackIdent && fun /= printHPutIdent) directRows)
  directKeys <- expectRight "direct value statics" (refValueStatics printDirectDoc directTops)
  assert "direct-tail driver stages no print static"
    (all (\k -> k `notElem` map LM.staticEntryId directKeys) [printNilKey, printStdoutKey, printTrueKey])
  putStrLn "ModuleProduceCheck: print driver assembly and refusals passed"

-- | STM Main case-guard exclusion: @main1@ is a unit case over the
-- saturated VOID-returning driver application, which the generic case
-- classifier structurally accepts (it validates and lays out one
-- resume). The Main lane stays authoritative: the entry pushes the
-- resume frame and enters the proven driver, so the producer must
-- route @main1@ to 'assembleMainMain1' (a plain alternative with no
-- resume rows) instead of minting a spurious @RefCaseBodyAlt@. The
-- fixtures below mirror the proven two-level driver document
-- field-for-field; only the unit tail is synthetic (a declared import
-- tail, one of the proven tail shapes), keeping every binding
-- producer-assembled with no emitter plans. The unit document carries
-- the capture's unboxed @(##)@/@Unit#@ source rows, which the generic
-- case classifier's unboxed-product proof demands.
xclTop :: String -> AstIdent
xclTop name = AstIdent BindingEntity (Just "main") (Just "Main") "v" name Nothing Nothing

xclKey :: String -> LM.Identity
xclKey name = LM.Identity "binding" "main" "Main" name "v" Nothing Nothing

xclVoid0Ident :: AstIdent
xclVoid0Ident = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)

xclVoid1Ident :: AstIdent
xclVoid1Ident = AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 1)

xclVoid0 :: AstBinder
xclVoid0 = AstBinder xclVoid0Ident [] Nothing

xclVoid1 :: AstBinder
xclVoid1 = AstBinder xclVoid1Ident [] Nothing

xclUnitHashVar :: AstIdent
xclUnitHashVar = AstIdent BindingEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "v" "(##)" Nothing Nothing

xclUnitHashCon :: AstIdent
xclUnitHashCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "(##)" Nothing Nothing

xclUnitHashExternal :: AstExternal
xclUnitHashExternal = AstExternal xclUnitHashVar 0 "constructor" "con-worker" (Just []) Nothing

xclUnitHashTycon :: AstIdent
xclUnitHashTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Unit#" Nothing Nothing

xclUnitHashConTable :: AstConstructor
xclUnitHashConTable = AstConstructor xclUnitHashCon xclUnitHashTycon 1 0 (UnboxedLayout "tuple")

xclUnitHashTyconTable :: AstTycon
xclUnitHashTyconTable = AstTycon xclUnitHashTycon [(xclUnitHashCon, 1)]

xclMkSoloCon :: AstIdent
xclMkSoloCon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "MkSolo#" Nothing Nothing

xclEntryAIdent :: AstIdent
xclEntryAIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentryA" Nothing Nothing

xclEntryBIdent :: AstIdent
xclEntryBIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentryB" Nothing Nothing

xclEntryAExternal :: AstExternal
xclEntryAExternal = AstExternal xclEntryAIdent 1 "function" "other" (Just [rep "lifted"]) Nothing

xclEntryBExternal :: AstExternal
xclEntryBExternal = AstExternal xclEntryBIdent 1 "function" "other" (Just [rep "lifted"]) Nothing

xclWrunAIdent :: AstIdent
xclWrunAIdent = xclTop "$wrunA"

xclWrunBIdent :: AstIdent
xclWrunBIdent = xclTop "$wrunB"

xclWrunAItem :: AstItem
xclWrunAItem = AstBindGroup False [AstBind (AstBinder xclWrunAIdent [rep "lifted"] (Just True))
  (AstClosure "reentrant" "dont-care" [] [xclVoid0, xclVoid1]
    (AstApp xclEntryAIdent [AstVar voidPrimIdentity]) (Just [rep "int"]) Nothing)]

xclWrunBItem :: AstItem
xclWrunBItem = AstBindGroup False [AstBind (AstBinder xclWrunBIdent [rep "lifted"] (Just True))
  (AstClosure "reentrant" "dont-care" [] [xclVoid0, xclVoid1]
    (AstApp xclEntryBIdent [AstVar voidPrimIdentity]) (Just [rep "int"]) Nothing)]

xclPrintTargetIdent :: AstIdent
xclPrintTargetIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "printResult" Nothing Nothing

xclPrintTargetExternal :: AstExternal
xclPrintTargetExternal = AstExternal xclPrintTargetIdent 3 "function" "other" (Just [rep "lifted"]) Nothing

xclWwAIdent :: AstIdent
xclWwAIdent = AstIdent BindingEntity Nothing Nothing "v" "wwA" Nothing (Just 0)

xclWwBIdent :: AstIdent
xclWwBIdent = AstIdent BindingEntity Nothing Nothing "v" "wwB" Nothing (Just 0)

xclWildAIdent :: AstIdent
xclWildAIdent = AstIdent BindingEntity Nothing Nothing "v" "wildA" Nothing (Just 0)

xclWildBIdent :: AstIdent
xclWildBIdent = AstIdent BindingEntity Nothing Nothing "v" "wildB" Nothing (Just 0)

xclDrvIdent :: AstIdent
xclDrvIdent = xclTop "$wdrv"

xclDrvKey :: LM.Identity
xclDrvKey = xclKey "$wdrv"

xclDrvRhs :: AstRhs
xclDrvRhs = AstClosure "reentrant" "dont-care" [] [xclVoid0]
  (AstCase (AstApp xclWrunAIdent [AstVar voidPrimIdentity, AstVar xclUnitHashVar])
    (AstBinder xclWildAIdent [rep "int"] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt xclMkSoloCon) [AstBinder xclWwAIdent [rep "int"] Nothing]
      (AstCase (AstApp xclWrunBIdent [AstVar voidPrimIdentity, AstVar xclUnitHashVar])
        (AstBinder xclWildBIdent [rep "int"] Nothing) (MultiAlt 0)
        [AstAlt (DataAlt xclMkSoloCon) [AstBinder xclWwBIdent [rep "int"] Nothing]
          (AstApp xclPrintTargetIdent [AstVar xclWwAIdent, AstVar xclWwBIdent, AstVar voidPrimIdentity])])])
  (Just []) Nothing

xclDrvItem :: AstItem
xclDrvItem = AstBindGroup False [AstBind (AstBinder xclDrvIdent [rep "lifted"] (Just True)) xclDrvRhs]

xclTailImportIdent :: AstIdent
xclTailImportIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "doneStep" Nothing Nothing

xclTailImportExternal :: AstExternal
xclTailImportExternal = AstExternal xclTailImportIdent 1 "function" "other" (Just [rep "lifted"]) Nothing

xclWwIdent :: AstIdent
xclWwIdent = AstIdent BindingEntity Nothing Nothing "v" "ww" Nothing (Just 0)

xclMain1Ident :: AstIdent
xclMain1Ident = xclTop "main1"

xclMain1Key :: LM.Identity
xclMain1Key = xclKey "main1"

xclMain1Rhs :: AstRhs
xclMain1Rhs = AstClosure "reentrant" "dont-care" [] [xclVoid0]
  (AstCase (AstApp xclDrvIdent [AstVar voidPrimIdentity])
    (AstBinder xclWwIdent [] Nothing) (MultiAlt 0)
    [AstAlt (DataAlt xclUnitHashCon) [] (AstApp xclTailImportIdent [AstVar voidPrimIdentity])])
  (Just [rep "lifted"]) Nothing

xclMain1Item :: AstItem
xclMain1Item = AstBindGroup False [AstBind (AstBinder xclMain1Ident [rep "lifted"] (Just True)) xclMain1Rhs]

xclMain1Doc :: AstDoc
xclMain1Doc = AstDoc "2.2-draft" "main" "Main" []
  [xclWrunAItem, xclWrunBItem, xclDrvItem, xclMain1Item]
  [xclUnitHashConTable] [xclUnitHashTyconTable]
  [ xclEntryAExternal
  , xclEntryBExternal
  , xclUnitHashExternal
  , xclPrintTargetExternal
  , xclTailImportExternal
  ]

-- | The remaining Main shapes, mirroring the proven classification
-- fixtures field-for-field: the @$wrun*@ import wrapper, the @run*@
-- forward over its owned continuation, and the @run*1@ continuation
-- with a proven import tail. Each stays out of the case guard through
-- the same exclusion clause.
xclWrunSuccessIdent :: AstIdent
xclWrunSuccessIdent = xclTop "$wrunSuccess"

xclWrunSuccessKey :: LM.Identity
xclWrunSuccessKey = xclKey "$wrunSuccess"

xclEntrySuccessIdent :: AstIdent
xclEntrySuccessIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "$wentrySuccess" Nothing Nothing

xclWrunSuccessExternal :: AstExternal
xclWrunSuccessExternal = AstExternal xclEntrySuccessIdent 1 "function" "other" (Just [rep "lifted"]) Nothing

xclWrunSuccessItem :: AstItem
xclWrunSuccessItem = AstBindGroup False [AstBind (AstBinder xclWrunSuccessIdent [rep "lifted"] (Just True))
  (AstClosure "reentrant" "dont-care" [] [xclVoid0, xclVoid1]
    (AstApp xclEntrySuccessIdent [AstVar voidPrimIdentity]) (Just [rep "int"]) Nothing)]

xclWrunDoc :: AstDoc
xclWrunDoc = AstDoc "2.2-draft" "main" "Main" [] [xclWrunSuccessItem] [] [] [xclWrunSuccessExternal]

xclRunSuccessIdent :: AstIdent
xclRunSuccessIdent = xclTop "runSuccess"

xclRunSuccessKey :: LM.Identity
xclRunSuccessKey = xclKey "runSuccess"

xclRunSuccess1Ident :: AstIdent
xclRunSuccess1Ident = xclTop "runSuccess1"

xclRunSuccess1Key :: LM.Identity
xclRunSuccess1Key = xclKey "runSuccess1"

xclEtaIdent :: AstIdent
xclEtaIdent = AstIdent BindingEntity Nothing Nothing "v" "eta" Nothing (Just 0)

xclEtaBinder :: AstBinder
xclEtaBinder = AstBinder xclEtaIdent [rep "lifted"] Nothing

xclRunSuccessRhs :: AstRhs
xclRunSuccessRhs = AstClosure "reentrant" "dont-care" [] [xclEtaBinder, xclVoid0]
  (AstApp xclRunSuccess1Ident [AstVar xclEtaIdent, AstVar voidPrimIdentity]) (Just [rep "lifted"]) Nothing

xclRunSuccessItem :: AstItem
xclRunSuccessItem = AstBindGroup False [AstBind (AstBinder xclRunSuccessIdent [rep "lifted"] (Just True)) xclRunSuccessRhs]

xclDsIdent :: AstIdent
xclDsIdent = AstIdent BindingEntity Nothing Nothing "v" "ds" Nothing (Just 0)

xclDsBinder :: AstBinder
xclDsBinder = AstBinder xclDsIdent [rep "lifted"] Nothing

xclWildIdent :: AstIdent
xclWildIdent = AstIdent BindingEntity Nothing Nothing "v" "wild" Nothing (Just 0)

xclWild1Ident :: AstIdent
xclWild1Ident = AstIdent BindingEntity Nothing Nothing "v" "wild1" Nothing (Just 0)

xclWw2Ident :: AstIdent
xclWw2Ident = AstIdent BindingEntity Nothing Nothing "v" "ww2" Nothing (Just 0)

xclSatIdent :: AstIdent
xclSatIdent = AstIdent BindingEntity Nothing Nothing "v" "runSuccess1_sat" Nothing (Just 0)

xclSatBinder :: AstBinder
xclSatBinder = AstBinder xclSatIdent [rep "lifted"] Nothing

xclICon :: AstIdent
xclICon = AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "d" "I#" Nothing Nothing

xclIntTycon :: AstIdent
xclIntTycon = AstIdent TyconEntity (Just "ghc-internal") (Just "GHC.Internal.Types") "t" "Int" Nothing Nothing

xclIntConTable :: AstConstructor
xclIntConTable = AstConstructor xclICon xclIntTycon 1 1 (FieldReps [rep "int"])

xclIntTyconTable :: AstTycon
xclIntTyconTable = AstTycon xclIntTycon [(xclICon, 1)]

xclRunSuccess1SatRhs :: AstRhs
xclRunSuccess1SatRhs = AstClosure "reentrant" "dont-care" [] [xclDsBinder, xclVoid0]
  (AstCase (AstApp xclDsIdent []) (AstBinder xclWildIdent [rep "lifted"] Nothing) (AlgAlt xclIntTycon)
    [AstAlt (DataAlt xclICon) [AstBinder xclWwIdent [rep "int"] Nothing]
      (AstCase (AstApp xclWrunSuccessIdent [AstVar voidPrimIdentity, AstVar xclUnitHashVar])
        (AstBinder xclWild1Ident [rep "int"] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt xclMkSoloCon) [AstBinder xclWw2Ident [rep "int"] Nothing]
          (AstLet False [AstBind xclSatBinder (AstConRhs "current" xclICon [AstVar xclWw2Ident] Nothing)]
            (AstCon xclMkSoloCon [AstVar xclSatIdent] []))])])
  (Just [rep "lifted"]) Nothing

xclRunSuccess1SatItem :: AstItem
xclRunSuccess1SatItem = AstBindGroup False [AstBind (AstBinder xclRunSuccess1Ident [rep "lifted"] (Just True)) xclRunSuccess1SatRhs]

xclFwdDoc :: AstDoc
xclFwdDoc = AstDoc "2.2-draft" "main" "Main" []
  [xclRunSuccessItem, xclRunSuccess1SatItem, xclWrunSuccessItem]
  [xclIntConTable] [xclIntTyconTable]
  [xclUnitHashExternal, xclWrunSuccessExternal]

xclBoxTargetIdent :: AstIdent
xclBoxTargetIdent = AstIdent BindingEntity (Just "main") (Just "CatchStmEntry") "v" "combineResult" Nothing Nothing

xclBoxTargetExternal :: AstExternal
xclBoxTargetExternal = AstExternal xclBoxTargetIdent 2 "function" "other" (Just [rep "lifted"]) Nothing

xclRunSuccess1ContImportRhs :: AstRhs
xclRunSuccess1ContImportRhs = AstClosure "reentrant" "dont-care" [] [xclDsBinder, xclVoid0]
  (AstCase (AstApp xclDsIdent []) (AstBinder xclWildIdent [rep "lifted"] Nothing) (AlgAlt xclIntTycon)
    [AstAlt (DataAlt xclICon) [AstBinder xclWwIdent [rep "int"] Nothing]
      (AstCase (AstApp xclWrunSuccessIdent [AstVar voidPrimIdentity, AstVar xclUnitHashVar])
        (AstBinder xclWild1Ident [rep "int"] Nothing) (MultiAlt 1)
        [AstAlt (DataAlt xclMkSoloCon) [AstBinder xclWw2Ident [rep "int"] Nothing]
          (AstApp xclBoxTargetIdent [AstVar xclWw2Ident, AstVar voidPrimIdentity])])])
  (Just [rep "lifted"]) Nothing

xclRunSuccess1ContImportItem :: AstItem
xclRunSuccess1ContImportItem = AstBindGroup False [AstBind (AstBinder xclRunSuccess1Ident [rep "lifted"] (Just True)) xclRunSuccess1ContImportRhs]

xclContDoc :: AstDoc
xclContDoc = AstDoc "2.2-draft" "main" "Main" []
  [xclRunSuccess1ContImportItem, xclWrunSuccessItem]
  [xclIntConTable] [xclIntTyconTable]
  [xclUnitHashExternal, xclBoxTargetExternal, xclWrunSuccessExternal]

-- | The Main case-guard exclusion pins end to end: the main1-like
-- unit-case-over-VOID-driver binding engages both the Main unit
-- shape and the generic case classifier, yet assembles through
-- 'assembleMainMain1' (a plain alternative with no resume rows);
-- every one of the five Main shapes stays out of the case guard.
main1CaseExclusion :: IO ()
main1CaseExclusion = do
  assert "main1 selects the unit-continuation shape" (mainMain1Shape xclMain1Doc xclMain1Key)
  assert "main1 unit spine is also accepted by the generic case classifier"
    (supportedCaseShape xclMain1Doc xclMain1Key)
  assert "driver selects the sequencing-driver shape, not the unit shape"
    (mainWMainShape xclMain1Doc xclDrvKey && not (mainMain1Shape xclMain1Doc xclDrvKey))
  assert "wrun wrapper selects the import-wrapper shape" (mainWRunImportShape xclWrunDoc xclWrunSuccessKey)
  assert "runSuccess selects the forward shape" (mainRunForwardShape xclFwdDoc xclRunSuccessKey)
  assert "runSuccess1 selects the continuation shape" (mainRunContinuationShape xclContDoc xclRunSuccess1Key)
  mapM_ (\(tag, xd, xi) -> assert ("Main shape stays out of the case guard: " ++ tag)
    (not (supportedCaseShape xd xi
      && not (mainWRunImportShape xd xi
        || mainRunForwardShape xd xi
        || mainRunContinuationShape xd xi
        || mainWMainShape xd xi
        || mainMain1Shape xd xi))))
    [ ("$wrunSuccess", xclWrunDoc, xclWrunSuccessKey)
    , ("runSuccess", xclFwdDoc, xclRunSuccessKey)
    , ("runSuccess1", xclContDoc, xclRunSuccess1Key)
    , ("$wdrv", xclMain1Doc, xclDrvKey)
    , ("main1", xclMain1Doc, xclMain1Key)
    ]
  case produceModule xclMain1Doc docHash srcHash [] of
    Left why -> ioError (userError ("main1 module refused: " ++ why))
    Right pm -> do
      let request = pmRequest pm
      assert "main1 request validates" (validateModuleRequest request == Right ())
      case [a | a <- mrBodyAlts request, rbaIdent a == xclMain1Key] of
        [alt] -> do
          assert "main1 avoids the case lane" (case alt of
            RefCaseBodyAlt{} -> False
            _ -> True)
          assert "main1 carries no resume rows" (null (bodyAltResumes alt))
        _ -> ioError (userError "main1 alternative missing")
  putStrLn "ModuleProduceCheck: main1 case-guard exclusion passed"
