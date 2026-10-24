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
--   @staticTrue = 3@.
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
  , staticMain3Addr
  , staticStdout
  , staticMain2
  , staticTrue
  , importUnpack
  , importHPutStr2
  , importRunMainIO1
  , tailTargets
  , lowerHelloTailCalls
  , lowerTailItem
  ) where

import Control.Monad (unless)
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
  , AstBinder
  , AstDoc
  , AstExpr (AstApp)
  , AstIdent (AstIdent)
  , AstItem (AstBindGroup, AstString)
  , AstRep (AstRep)
  , AstRhs (AstClosure)
  , Entity (BindingEntity)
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

-- | @statics@ positions, documenting the scaffold-owned static table order.
staticMain3Addr :: Int
staticMain3Addr = 0

staticStdout :: Int
staticStdout = 1

staticMain2 :: Int
staticMain2 = 2

staticTrue :: Int
staticTrue = 3

-- | @imports@ positions, documenting the scaffold-owned import table order.
importUnpack :: Int
importUnpack = 0

importHPutStr2 :: Int
importHPutStr2 = 1

importRunMainIO1 :: Int
importRunMainIO1 = 2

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

-- | Locate one admitted closure by owning module and binder name. Recursive
-- groups never match: a target found only there, twice, or not at all
-- refuses.
findBind :: AstDoc -> String -> String -> Either String (AstBinder, AstRhs)
findBind doc modul name =
  case [(binder, rhs) | AstBindGroup False [AstBind binder rhs] <- astItems doc, isNamed binder] of
    [found] -> Right found
    [] -> Left ("Hello tail binding is absent: " ++ modul ++ "." ++ name)
    _ -> Left ("Hello tail binding is not unique: " ++ modul ++ "." ++ name)
  where
    isNamed binder = case binderIdent binder of
      AstIdent BindingEntity _ (Just modul_) _ name_ _ _ -> modul_ == modul && name_ == name
      _ -> False

-- | Lower one selected binder after the top-level gate, dispatching on the
-- owning module and binder name. Only the five Hello tail closures admit;
-- every other binding refuses with 'Left' and yields no method.
lowerShapedBind :: String -> String -> String -> AstDoc -> AstBinder -> AstRhs -> Either String FinishedMethod
lowerShapedBind docHash srcHash methodName doc binder rhs = do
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
        (bankWriteR 0 (loadStatic staticMain3Addr)
          ++ setNext (importLoad importUnpack)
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
        (bankWriteR 0 (loadStatic staticStdout)
          ++ bankWriteR 1 (loadStatic staticMain2)
          ++ bankWriteR 2 (loadStatic staticTrue)
          ++ setNext (importLoad importHPutStr2)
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
      mkTailMethod docHash srcHash identity methodName Function 1 infoMain4
        (bankWriteR 0 (infoLoad infoMain1 ++ [FInvokeStatic papClass papMethod papDescriptor])
          ++ setNext (importLoad importRunMainIO1)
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

-- | Lower the whole Hello document: exactly the five tail-call closures to
-- @b0@..@b4@ in document order. Strings and constructor statics are skipped
-- (they ride the 'LinkMetadata' statics table); a missing, duplicated or
-- misshapen target refuses the whole document.
lowerHelloTailCalls :: String -> String -> AstDoc -> Either String [FinishedMethod]
lowerHelloTailCalls docHash srcHash doc = do
  checkHelloHeader doc
  mapM lowerTarget tailTargets
  where
    lowerTarget (modul, name, methodName) = do
      (binder, rhs) <- findBind doc modul name
      lowerShapedBind docHash srcHash methodName doc binder rhs

-- | Lower one document item to its tail-call method under the caller-chosen
-- method name. Strings, multi-binding groups and recursive groups refuse:
-- they have no tail-call method.
lowerTailItem :: String -> String -> String -> AstDoc -> AstItem -> Either String FinishedMethod
lowerTailItem docHash srcHash methodName doc item = do
  checkHelloHeader doc
  case item of
    AstBindGroup False [AstBind binder rhs] ->
      lowerShapedBind docHash srcHash methodName doc binder rhs
    AstBindGroup False _ -> Left "Hello tail group is not a single binding"
    AstBindGroup True _ -> Left "Hello tail group is recursive"
    AstString binder _ ->
      Left ("string binding has no tail-call method: " ++ identName (binderIdent binder))
