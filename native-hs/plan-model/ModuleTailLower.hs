-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Hello tail-call producer: lowers exactly the five saturated tail-call
-- closures of the Hello document
-- (@tests/e2e/fixtures-finished-method/hello-main.jstg.json@: three strings,
-- five closures, three constructor statics) to 'FinishedMethod' values.
--
-- The admitted inputs are, in document order, @main2@ (updatable CAF, no
-- formals, applies @unpackCString#@ to the @main3@ address bytes) and the
-- four reentrant single-VOID-formal closures @main1@ (applies @hPutStr2@ to
-- @stdout@, @main2@, @True@ and @void#@), @Main.main@ (applies @main1@ to
-- @void#@), @main4@ (applies @runMainIO1@ to @main1@ and @void#@) and
-- @:Main.main@ (applies @main4@ to @void#@). Method names are @b0@..@b4@ in
-- that document order. Anything else refuses with 'Left' and produces no
-- method: non-application bodies, non-saturated argument spines, unknown
-- callees and non-closure bindings. Strings and constructor statics ride the
-- existing 'LinkMetadata' statics table and are out of scope here.
--
-- The single canonical table layout below is the scaffold contract the
-- downstream lane follows:
--
-- * @infos@ = [@main2@, @main1@, @Main.main@, @main4@, @:Main.main@],
--   so @infoMain2 = 0@, @infoMain1 = 1@, @infoMainMain = 2@,
--   @infoMain4 = 3@ and @infoColonMain = 4@;
-- * @imports@ = [@unpackCString#@, @hPutStr2@, @runMainIO1@],
--   so @importUnpack = 0@, @importHPutStr2 = 1@ and @importRunMainIO1 = 2@;
-- * @statics@, in first-use order across @b0@..@b4@ (which coincides with
--   document order of the defining bindings) = [@main3@ address bytes,
--   @stdout@, @main2@ closure, @True@ constructor],
--   so @staticMain3Addr = 0@, @staticStdout = 1@, @staticMain2 = 2@ and
--   @staticTrue = 3@;
-- * the value externals (@stdout@, @True@) ride @statics@, never
--   @imports@; @void#@ is erased with no physical representation and
--   appears in neither table.
--
-- Document and source hashes arrive as function parameters: the module join
-- supplies them and this producer never computes hashes.
module ModuleTailLower
  ( tailOwner
  , tailDescriptor
  , tailMaxLocals
  , tailEntryLabel
  , infoMain2
  , infoMain1
  , infoMainMain
  , infoMain4
  , infoColonMain
  , TailTables (..)
  , helloCallableIdentities
  , resolveTailTables
  , tailTargets
  , lowerHelloTailCalls
  , lowerTailItem
  ) where

import Control.Monad (unless, when)
import Data.List (nub)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (..)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (AstVar)
  , AstBind (AstBind)
  , AstBinder (AstBinder)
  , AstDoc
  , AstExpr (AstApp)
  , AstExternal (AstExternal)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , Entity (BindingEntity, ConstructorEntity)
  , astExternals
  , astItems
  , astModule
  , astUnit
  , binderExported
  , binderIdent
  , binderReps
  , identModule
  , identName
  )

-- | Executable method identity shared by all five Hello tail methods.
tailOwner :: String
tailOwner = "hs/main/Main"

-- | Instance @(Fiber)I@ ABI shared by all five Hello tail methods.
tailDescriptor :: String
tailDescriptor = "(Lghcjvm/rts/Fiber;)I"

-- | Receiver plus fiber: the only two physical locals the tail shapes read.
tailMaxLocals :: Int
tailMaxLocals = 2

-- | Single entry label every tail method starts from.
tailEntryLabel :: String
tailEntryLabel = "e"

-- | Runtime fiber class touched by the bank and dispatch triples.
fiberClass :: String
fiberClass = "ghcjvm.rts.Fiber"

-- | Exact @Pap.ofFunction@ triple the current Codegen emits for the @main4@
-- function-value bank write.
papClass :: String
papClass = "ghcjvm.rts.Pap"

papMethod :: String
papMethod = "ofFunction"

papDescriptor :: String
papDescriptor = "(Lghcjvm/rts/Info;)Lghcjvm/rts/Pap;"

-- | @infos@ positions, documenting the scaffold-owned info table order.
infoMain2 :: Int
infoMain2 = 0

infoMain1 :: Int
infoMain1 = 1

infoMainMain :: Int
infoMainMain = 2

infoMain4 :: Int
infoMain4 = 3

infoColonMain :: Int
infoColonMain = 4

-- | Resolved scaffold table positions, projected by full identity from
-- caller-supplied tables. Positions are never assumed: each needed entry
-- is located by exact 'LM.Identity' equality and absence, duplication or
-- a foreign table layout refuses. The @infos@ positions above stay fixed
-- because the lowered collection itself defines that table (method @bN@
-- owns @infos[N]@); only imports and statics resolve here.
data TailTables = TailTables
  { ttUnpack :: Int
  , ttHPutStr2 :: Int
  , ttRunMainIO1 :: Int
  , ttMain3Addr :: Int
  , ttStdout :: Int
  , ttMain2Val :: Int
  , ttTrueVal :: Int
  } deriving (Eq, Show)

-- | Convert a document identity to its link-metadata key. Only top-level
-- value and constructor identities convert; anything else refuses so a
-- mis-keyed table can never silently resolve.
astIdentToIdentity :: AstIdent -> Either String LM.Identity
astIdentToIdentity ident = case ident of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing ->
    Right (LM.Identity "binding" unit modul name "v" Nothing Nothing)
  AstIdent ConstructorEntity (Just unit) (Just modul) ns name Nothing Nothing ->
    Right (LM.Identity "constructor" unit modul name ns Nothing Nothing)
  _ -> Left "tail identity is not a top-level value or constructor"

-- | Project the callable import identities in document order: the
-- executable import table source of truth. The caller-supplied imports
-- table must equal this list exactly.
helloCallableIdentities :: AstDoc -> Either String [LM.Identity]
helloCallableIdentities doc = do
  exts <- mapM externalArity (astExternals doc)
  let callables = [ident | (ident, _) <- exts, ident `elem` callableWants]
      values = [ident | (ident, _) <- exts, ident `elem` valueWants]
      erased = [ident | (ident, _) <- exts, ident == wantVoid]
  unless (length callables + length values + length erased == length exts)
    (Left "tail externals contain an unclassified identity")
  unless (callables == callableWants)
    (Left "tail callable imports are not the admitted triple in document order")
  unless (values == valueWants)
    (Left "tail value externals are not stdout and True in document order")
  unless (erased == [wantVoid])
    (Left "tail erased external is not exactly void#")
  unless ([arity | (ident, arity) <- exts, ident `elem` callableWants] == [1, 4, 2])
    (Left "tail callable imports do not declare arities 1/4/2")
  pure callables
  where
    callableWants = [wantUnpack, wantHPutStr2, wantRunMainIO1]
    valueWants = [wantStdout, wantTrueVal]
    externalArity (AstExternal ident arity _ _ _ _) = do
      key <- astIdentToIdentity ident
      pure (key, arity)

-- | The value identities the five tail bodies reference, hence required
-- in the statics table: the @main3@ string bytes, the imported @stdout@
-- and @True@ values, and the own @main2@ CAF cell. These are exactly the
-- identities the bodies name, so reference and table sides cannot drift.
wantMain3Addr :: LM.Identity
wantMain3Addr = LM.Identity "binding" "main" "Main" "main3" "v" Nothing Nothing

wantStdout :: LM.Identity
wantStdout = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout" "v" Nothing Nothing

wantMain2Val :: LM.Identity
wantMain2Val = LM.Identity "binding" "main" "Main" "main2" "v" Nothing Nothing

wantTrueVal :: LM.Identity
wantTrueVal = LM.Identity "binding" "ghc-internal" "GHC.Internal.Types" "True" "v" Nothing Nothing

wantUnpack :: LM.Identity
wantUnpack = LM.Identity "binding" "ghc-internal" "GHC.Internal.CString" "unpackCString#" "v" Nothing Nothing

wantHPutStr2 :: LM.Identity
wantHPutStr2 = LM.Identity "binding" "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2" "v" Nothing Nothing

wantRunMainIO1 :: LM.Identity
wantRunMainIO1 = LM.Identity "binding" "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1" "v" Nothing Nothing

-- | The erased external: @void#@ has no physical value and appears in
-- neither the imports nor the statics table.
wantVoid :: LM.Identity
wantVoid = LM.Identity "binding" "ghc-internal" "GHC.Internal.Prim" "void#" "v" Nothing Nothing

-- | Locate one wanted identity in a scaffold table by full equality.
-- Absence refuses; duplication refuses (the reference would be
-- ambiguous). Position implies bounds.
resolveTailIndex :: String -> [LM.Identity] -> LM.Identity -> Either String Int
resolveTailIndex what table want =
  case [i | (i, got) <- zip [0 :: Int ..] table, got == want] of
    [i] -> Right i
    [] -> Left ("tail table is missing " ++ what ++ ": " ++ LM.prettyIdentity want)
    _ -> Left ("tail table duplicates " ++ what ++ ": " ++ LM.prettyIdentity want)

-- | A scaffold table must not contain the same identity twice: duplicate
-- rows would make every resolution through it ambiguous.
checkTableUnique :: String -> [LM.Identity] -> Either String ()
checkTableUnique what table =
  unless (nub (map LM.identityKey table) == map LM.identityKey table)
    (Left ("tail table duplicates an identity: " ++ what))

-- | Resolve the whole Hello table contract: the imports table must be
-- exactly the callable externals in document order (the executable
-- runtime import contract, hence the actual collection ownership),
-- the erased @void#@ must appear in neither supplied table, and
-- every needed value must resolve uniquely in the caller-supplied
-- statics table.
resolveTailTables :: AstDoc -> [LM.Identity] -> [LM.Identity] -> Either String TailTables
resolveTailTables doc importsTable staticsTable = do
  docCallables <- helloCallableIdentities doc
  unless (importsTable == docCallables)
    (Left "tail imports table is not the callable externals in document order")
  checkTableUnique "statics" staticsTable
  when (wantVoid `elem` staticsTable)
    (Left "tail statics table carries the erased void#")
  unpack <- resolveTailIndex "import unpackCString#" importsTable wantUnpack
  hPutStr2 <- resolveTailIndex "import hPutStr2" importsTable wantHPutStr2
  runMainIO1 <- resolveTailIndex "import runMainIO1" importsTable wantRunMainIO1
  main3Addr <- resolveTailIndex "static main3" staticsTable wantMain3Addr
  stdout <- resolveTailIndex "static stdout" staticsTable wantStdout
  main2Val <- resolveTailIndex "static main2" staticsTable wantMain2Val
  trueVal <- resolveTailIndex "static True" staticsTable wantTrueVal
  pure (TailTables unpack hPutStr2 runMainIO1 main3Addr stdout main2Val trueVal)

-- | The five admitted closures in document order: owning module, binder
-- name and assigned method name.
tailTargets :: [(String, String, String)]
tailTargets =
  [ ("Main", "main2", "b0")
  , ("Main", "main1", "b1")
  , ("Main", "main", "b2")
  , ("Main", "main4", "b3")
  , (":Main", "main", "b4")
  ]

-- | Read one scaffold-owned static value: @aload 0@, the module @statics@
-- field, the table index and @aaload@.
loadStatic :: Int -> [FinishedOp]
loadStatic s =
  [ FLoadRef 0
  , FGetField tailOwner "statics" "[Ljava/lang/Object;"
  , FLdcInt s
  , FArrayLoad
  ]

-- | Read one generated info record: @aload 0@, the module @infos@ array,
-- the info index and @aaload@.
infoLoad :: Int -> [FinishedOp]
infoLoad i =
  [ FLoadRef 0
  , FGetField tailOwner "infos" "[Lghcjvm/rts/Info;"
  , FLdcInt i
  , FArrayLoad
  ]

-- | Read one scaffold-owned import: @aload 0@, the module @imports@ array,
-- the import index and @aaload@.
importLoad :: Int -> [FinishedOp]
importLoad i =
  [ FLoadRef 0
  , FGetField tailOwner "imports" "[Lghcjvm/rts/Info;"
  , FLdcInt i
  , FArrayLoad
  ]

-- | Bank one reference value into fiber slot @r@: @aload 1@, the fiber @r@
-- field, the bank index, the value sequence and @aastore@.
bankWriteR :: Int -> [FinishedOp] -> [FinishedOp]
bankWriteR r valseq =
  [ FLoadRef 1
  , FGetField fiberClass "r" "[Ljava/lang/Object;"
  , FLdcInt r
  ] ++ valseq ++ [FArrayStore]

-- | Point the fiber at the next info: @aload 1@, the info sequence and the
-- fiber @next@ field write.
setNext :: [FinishedOp] -> [FinishedOp]
setNext infoseq =
  [FLoadRef 1] ++ infoseq ++ [FPutField fiberClass "next" "Lghcjvm/rts/Info;"]

-- | Tail epilogue returning @Abi.CONTINUE@ (0) as an int.
epilogue :: [FinishedOp]
epilogue = [FLdcInt 0, FIReturn]

-- | The Hello document this producer lowers: unit @main@, module @Main@.
checkHelloHeader :: AstDoc -> Either String ()
checkHelloHeader doc =
  unless (astUnit doc == "main" && astModule doc == "Main")
    (Left "Hello tail lowering expects unit main module Main")

-- | Fully qualified own-module value identity for the given binder name.
ownIdent :: AstDoc -> String -> String -> AstIdent
ownIdent doc modul name =
  AstIdent BindingEntity (Just (astUnit doc)) (Just modul) "v" name Nothing Nothing

-- | Fully qualified external value identity for the given callee or argument.
extIdent :: String -> String -> String -> AstIdent
extIdent unit modul name =
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing

-- | Top-level binder gate: an exported-present lifted binding with a
-- non-empty name in a non-empty module of this document.
checkTopBinder :: AstDoc -> AstBinder -> Either String AstIdent
checkTopBinder doc binder = case binderIdent binder of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing
    | unit == astUnit doc
    , not (null modul)
    , not (null name)
    , binderReps binder == [AstRep "lifted"]
    , binderExported binder /= Nothing -> Right (binderIdent binder)
  _ -> Left "tail binder is not an exported-present lifted top-level value"

-- | Closure shape gate: the exact update and cost-centre flags, no captured
-- free variables, lifted result representation and no dead end.
checkClosure :: String -> String -> AstRhs -> Either String ([AstBinder], AstExpr)
checkClosure update ccs rhs = case rhs of
  AstClosure update_ ccs_ free args body reps deadEnd
    | update_ == update
    , ccs_ == ccs
    , null free
    , reps == Just [AstRep "lifted"]
    , deadEnd == Nothing -> Right (args, body)
  _ -> Left "closure is not the admitted tail shape"

-- | The updatable CAF takes no formals.
checkNoArgs :: [AstBinder] -> Either String ()
checkNoArgs [] = Right ()
checkNoArgs _ = Left "updatable CAF tail closure takes no formals"

-- | Every reentrant tail closure takes exactly the one local VOID formal.
checkVoidArgs :: [AstBinder] -> Either String ()
checkVoidArgs [AstBinder (AstIdent BindingEntity Nothing Nothing "v" "void" Nothing (Just 0)) [] Nothing] =
  Right ()
checkVoidArgs _ = Left "reentrant tail closure takes exactly one VOID formal"

-- | A variable argument, never a literal: tail spines pass values along.
asVar :: AstArg -> Either String AstIdent
asVar (AstVar identity) = Right identity
asVar _ = Left "tail argument is not a variable"

-- | Saturated tail application gate: exactly the admitted callee applied to
-- exactly the admitted variable spine. Anything else, including a
-- non-application body, refuses here.
checkTailApp :: AstIdent -> [AstIdent] -> AstExpr -> Either String ()
checkTailApp callee params body = case body of
  AstApp fun args -> do
    unless (fun == callee) (Left "tail callee is not an admitted import")
    actual <- mapM asVar args
    unless (actual == params) (Left "tail arguments are not the saturated admitted spine")
  _ -> Left "tail body is not a saturated application"

-- | Mint one finished tail method: the entry label, the given code, one
-- info record and the shared executable identity.
mkTailMethod :: String -> String -> AstIdent -> String -> InfoKind -> Int -> Int -> [FinishedOp] -> Either String FinishedMethod
mkTailMethod docHash srcHash identity methodName kind arity infoIndex code =
  case identity of
    AstIdent BindingEntity (Just unit) (Just modul) "v" name Nothing Nothing ->
      Right (FinishedMethod (LM.Identity "binding" unit modul name "v" Nothing Nothing)
        tailOwner methodName tailDescriptor docHash srcHash tailMaxLocals
        [MethodInfo infoIndex kind tailEntryLabel arity 0 0 0 0 False]
        (FLabel tailEntryLabel : code))
    _ -> Left "cannot mint a tail method for a non-top value"

-- | The exact whole-document inventory this narrow specialization
-- lowers, in document order: three named strings, five singleton
-- non-recursive closures with exact binder names, three named
-- constructor statics with exact constructor identities. Strings and
-- constructor statics are validated and delegated (they ride the
-- 'LinkMetadata' statics table, never executable methods). Anything
-- else — extras, reorderings, duplicates, recursion, multi-binds —
-- refuses the whole document, so hidden closures can never hide
-- behind the five admitted ones.
data HelloInventory = HelloInventory
  { invClosures :: [(AstBinder, AstRhs)]
  }

-- | Gate one string item: exact binder name in this module, no body to
-- lower (delegated to the statics table).
checkStringItem :: AstDoc -> String -> AstItem -> Either String ()
checkStringItem doc name item = case item of
  AstString binder _ -> case binderIdent binder of
    AstIdent BindingEntity (Just unit) (Just modul) "v" found _ _
      | unit == astUnit doc && modul == "Main" && found == name -> Right ()
    _ -> Left ("Hello string item is not " ++ name)
  _ -> Left ("Hello inventory expects string " ++ name)

-- | Gate one closure item: a singleton non-recursive group whose binder
-- carries the exact admitted name in the admitted module. The closure
-- body shape itself is gated later by 'lowerShapedBind'.
checkClosureItem :: AstDoc -> String -> String -> AstItem -> Either String (AstBinder, AstRhs)
checkClosureItem doc modul name item = case item of
  AstBindGroup False [AstBind binder rhs] -> case binderIdent binder of
    AstIdent BindingEntity (Just unit) (Just modul_) "v" found _ _
      | unit == astUnit doc && modul_ == modul && found == name -> Right (binder, rhs)
    _ -> Left ("Hello closure item is not " ++ modul ++ "." ++ name)
  AstBindGroup True _ -> Left "Hello inventory holds a recursive group"
  _ -> Left ("Hello inventory expects singleton closure " ++ modul ++ "." ++ name)

-- | Gate one constructor-static item: a singleton non-recursive group
-- binding the exact name to the exact constructor application shape
-- (constructor identity and arity; arguments stay the statics table's
-- business). Delegated, never lowered.
checkConItem :: AstDoc -> String -> String -> String -> Int -> AstItem -> Either String ()
checkConItem doc name conModul conName conArity item = case item of
  AstBindGroup False [AstBind binder (AstConRhs _ con args _)] ->
    case (binderIdent binder, con) of
      (AstIdent BindingEntity (Just unit) (Just "Main") "v" found _ _, AstIdent ConstructorEntity (Just cUnit) (Just cModul) _ cName _ _)
        | unit == astUnit doc && found == name
        , cUnit == "ghc-internal" && cModul == conModul && cName == conName
        , length args == conArity -> Right ()
      _ -> Left ("Hello constructor static is not " ++ name)
  AstBindGroup True _ -> Left "Hello inventory holds a recursive group"
  _ -> Left ("Hello inventory expects constructor static " ++ name)

-- | Validate the exact ordered eleven-item inventory and project the
-- five closures in document order. Method labels @b0@..@b4@ are these
-- positions, which is also how the scalar producer assigns labels to
-- planned bindings in document order — the two agree by construction.
validateHelloInventory :: AstDoc -> Either String HelloInventory
validateHelloInventory doc = case astItems doc of
  [s0, s1, s2, g2, g1, gm, g4, gc, c3, c1, c0] -> do
    checkStringItem doc "$trModule2" s0
    checkStringItem doc "$trModule4" s1
    checkStringItem doc "main3" s2
    b2 <- checkClosureItem doc "Main" "main2" g2
    b1 <- checkClosureItem doc "Main" "main1" g1
    bm <- checkClosureItem doc "Main" "main" gm
    b4 <- checkClosureItem doc "Main" "main4" g4
    bc <- checkClosureItem doc ":Main" "main" gc
    checkConItem doc "$trModule3" "GHC.Internal.Types" "TrNameS" 1 c3
    checkConItem doc "$trModule1" "GHC.Internal.Types" "TrNameS" 1 c1
    checkConItem doc "$trModule" "GHC.Internal.Types" "Module" 2 c0
    pure (HelloInventory [b2, b1, bm, b4, bc])
  _ -> Left "Hello inventory is not exactly the eleven admitted items in order"

-- | The module info map the five tail methods share: @infos[N]@ is
-- owned by method @bN@ with the given kind and formal arity. The @main4@
-- Pap write banks @main1@'s info as a function value, so the operand
-- index must resolve here to a declared positive-arity @FUNCTION@; an
-- unrelated function existing anywhere else never admits it.
helloModuleInfos :: [(Int, InfoKind, Int)]
helloModuleInfos =
  [ (infoMain2, Thunk, 0)
  , (infoMain1, Function, 1)
  , (infoMainMain, Function, 1)
  , (infoMain4, Function, 1)
  , (infoColonMain, Function, 1)
  ]

-- | Gate one Pap function-value operand: the immediately loaded owned
-- @infos@ index must be a declared positive-arity @FUNCTION@ in the
-- module map above (a @VOID@ formal counts: it still passes one word).
checkPapTarget :: Int -> Either String ()
checkPapTarget target = case lookup target helloModuleInfos of
  Just (Function, arity) | arity >= 1 -> Right ()
  _ -> Left "Pap target is not a declared positive-arity FUNCTION info"

-- | Lower one selected binder after the top-level gate, dispatching on the
-- owning module and binder name. Only the five Hello tail closures admit;
-- every other binding refuses with 'Left' and yields no method. Table
-- positions come from the resolved scaffold tables, never assumptions.
lowerShapedBind :: TailTables -> String -> String -> String -> AstDoc -> AstBinder -> AstRhs -> Either String FinishedMethod
lowerShapedBind tables docHash srcHash methodName doc binder rhs = do
  identity <- checkTopBinder doc binder
  case (identModule identity, identName identity) of
    (Just "Main", "main2") -> do
      (formals, body) <- checkClosure "updatable" "caf" rhs
      checkNoArgs formals
      checkTailApp
        (extIdent "ghc-internal" "GHC.Internal.CString" "unpackCString#")
        [ownIdent doc "Main" "main3"]
        body
      mkTailMethod docHash srcHash identity methodName Thunk 0 infoMain2
        (bankWriteR 0 (loadStatic (ttMain3Addr tables))
          ++ setNext (importLoad (ttUnpack tables))
          ++ epilogue)
    (Just "Main", "main1") -> do
      (formals, body) <- checkClosure "reentrant" "dont-care" rhs
      checkVoidArgs formals
      checkTailApp
        (extIdent "ghc-internal" "GHC.Internal.IO.Handle.Text" "hPutStr2")
        [ extIdent "ghc-internal" "GHC.Internal.IO.Handle.FD" "stdout"
        , ownIdent doc "Main" "main2"
        , extIdent "ghc-internal" "GHC.Internal.Types" "True"
        , extIdent "ghc-internal" "GHC.Internal.Prim" "void#"
        ]
        body
      mkTailMethod docHash srcHash identity methodName Function 1 infoMain1
        (bankWriteR 0 (loadStatic (ttStdout tables))
          ++ bankWriteR 1 (loadStatic (ttMain2Val tables))
          ++ bankWriteR 2 (loadStatic (ttTrueVal tables))
          ++ setNext (importLoad (ttHPutStr2 tables))
          ++ epilogue)
    (Just "Main", "main") -> do
      (formals, body) <- checkClosure "reentrant" "dont-care" rhs
      checkVoidArgs formals
      checkTailApp
        (ownIdent doc "Main" "main1")
        [extIdent "ghc-internal" "GHC.Internal.Prim" "void#"]
        body
      mkTailMethod docHash srcHash identity methodName Function 1 infoMainMain
        (setNext (infoLoad infoMain1)
          ++ epilogue)
    (Just "Main", "main4") -> do
      (formals, body) <- checkClosure "reentrant" "dont-care" rhs
      checkVoidArgs formals
      checkTailApp
        (extIdent "ghc-internal" "GHC.Internal.TopHandler" "runMainIO1")
        [ ownIdent doc "Main" "main1"
        , extIdent "ghc-internal" "GHC.Internal.Prim" "void#"
        ]
        body
      -- The banked operand is main1's own info: bind the emitted index
      -- to the module map, not to any unrelated declared function.
      checkPapTarget infoMain1
      mkTailMethod docHash srcHash identity methodName Function 1 infoMain4
        (bankWriteR 0 (infoLoad infoMain1 ++ [FInvokeStatic papClass papMethod papDescriptor])
          ++ setNext (importLoad (ttRunMainIO1 tables))
          ++ epilogue)
    (Just ":Main", "main") -> do
      (formals, body) <- checkClosure "reentrant" "dont-care" rhs
      checkVoidArgs formals
      checkTailApp
        (ownIdent doc "Main" "main4")
        [extIdent "ghc-internal" "GHC.Internal.Prim" "void#"]
        body
      mkTailMethod docHash srcHash identity methodName Function 1 infoColonMain
        (setNext (infoLoad infoMain4)
          ++ epilogue)
    _ -> Left "binding is not one of the five Hello tail-call closures"

-- | Lower the whole Hello document: validate the exact ordered inventory,
-- resolve the scaffold tables by identity, then lower the five closures
-- to @b0@..@b4@ in document order. Strings and constructor statics are
-- validated and delegated (they ride the 'LinkMetadata' statics table);
-- a missing, duplicated, reordered, recursive or misshapen target
-- refuses the whole document.
lowerHelloTailCalls :: String -> String -> AstDoc -> [LM.Identity] -> [LM.Identity] -> Either String [FinishedMethod]
lowerHelloTailCalls docHash srcHash doc importsTable staticsTable = do
  checkHelloHeader doc
  inventory <- validateHelloInventory doc
  tables <- resolveTailTables doc importsTable staticsTable
  zipWithM (lowerOne tables) ["b0", "b1", "b2", "b3", "b4"] (invClosures inventory)
  where
    lowerOne tbl methodName (binder, rhs) =
      lowerShapedBind tbl docHash srcHash methodName doc binder rhs
    zipWithM _ _ [] = Right []
    zipWithM f (m : ms) (x : xs) = do
      y <- f m x
      ys <- zipWithM f ms xs
      pure (y : ys)
    zipWithM _ _ _ = Left "Hello inventory and method labels disagree"

-- | Lower one document item to its tail-call method under the caller-chosen
-- method name and caller-supplied scaffold tables. Strings,
-- multi-binding groups and recursive groups refuse: they have no
-- tail-call method.
lowerTailItem :: String -> String -> String -> AstDoc -> AstItem -> [LM.Identity] -> [LM.Identity] -> Either String FinishedMethod
lowerTailItem docHash srcHash methodName doc item importsTable staticsTable = do
  checkHelloHeader doc
  tables <- resolveTailTables doc importsTable staticsTable
  case item of
    AstBindGroup False [AstBind binder rhs] ->
      lowerShapedBind tables docHash srcHash methodName doc binder rhs
    AstBindGroup False _ -> Left "Hello tail group is not a single binding"
    AstBindGroup True _ -> Left "Hello tail group is recursive"
    AstString binder _ ->
      Left ("string binding has no tail-call method: " ++ identName (binderIdent binder))
