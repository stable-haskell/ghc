-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Whole-entry literal-worker lane for the nullary constant worker in
-- the captured @CatchStmEntry@ frontend output (@$wbypassRight@).
--
-- SOURCE ONLY: this module recognizes the exact 'Jstg.Ast' shape and
-- mints a complete method through the EXISTING native scheduling\/case
-- machinery. It performs no producer\/collection\/envelope\/validator
-- edits (the parent applies the seam), never invents RTS APIs, and
-- never weakens an existing refusal.
--
-- The proven spine, derived field-for-field from the program source
-- (@tests\/primops\/fixtures\/catch-stm\/CatchStmEntry.hs@, @-O1@
-- worker\/wrapper split):
--
-- @
-- $wbypassRight void = MkSolo# [11#]
-- @
--
-- * the entry is a lifted reentrant closure of exactly one erased
--   void formal, with int result and no dead-end marker;
-- * the body is a direct @MkSolo#@ constructor application over
--   exactly one int number literal (the unboxed solo wraps a word,
--   so the literal rides the int word lane; no box is allocated);
-- * no free variables, no sat let, no primop sites at all.
--
-- No lane claims this binding today: the con-body worker lanes admit
-- only variable wraps, the literal lanes admit only CAF statics, and
-- the envelope scalar route refuses the erased formal. This lane owns
-- the nullary literal-word closure.
--
-- Lifted\/unlifted discipline: the entry binder is declared lifted
-- and the entry result rides the int word lane. The declared formal
-- arity is 1 (@["void"]@, ADR0018 counts the erased @VOID@ token)
-- while the entry method takes 0W0R (nothing rides the banks) and
-- returns the dispatcher status @Abi.RETURN@ (2).
--
-- Explicit-stack discipline: no live Haskell value waits anywhere.
-- The entry method stages the literal word into @Fiber.w[0]@ and
-- returns. The branch entry that Pap-enters this worker installed
-- its own resume; this method only delivers the word.
--
-- Method set: exactly one method under the shared entry binding, the
-- entry (@b\<E\>@, @Function@). The collection join expects the one
-- method under the one binding through
-- 'checkStmEntrySeqLiteralJoin'.
module ModuleStmEntrySeqLiteral
  ( LiteralShape (..)
  , literalShape
  , literalFacts
  , literalDiagnosis
  , literalMethodInfos
  , literalOperandRefs
  , lowerStmEntrySeqLiteralEntry
  , lowerStmEntrySeqLiteralMethods
  , proposedStmEntrySeqLiteralAdmissions
  , checkStmEntrySeqLiteralJoin
  ) where

import Control.Monad (unless)
import Text.Read (readMaybe)
import qualified LinkMetadata as LM
import FinishedMethod
  ( FinishedMethod (FinishedMethod)
  , FinishedOp (..)
  , InfoKind (Function)
  , MethodInfo (MethodInfo)
  )
import Jstg.Ast
  ( AstArg (AstVar, AstLitArg)
  , AstBind (AstBind)
  , AstBinder (..)
  , AstDoc
  , AstExpr (..)
  , AstIdent (..)
  , AstItem (AstBindGroup)
  , AstLiteral (NumberLiteral)
  , AstRep (AstRep)
  , AstRhs (AstClosure, AstConRhs)
  , Entity (BindingEntity, ConstructorEntity)
  , astItems
  , astModule
  , astUnit
  , binderIdent
  , binderReps
  )
import ModuleRequest
  ( BodyInfo (..)
  , ModuleBinding (..)
  , ModuleRequest (..)
  , RefBodyAlt (..)
  )

family :: String
family = "stm entry-seq literal"

-- | The unboxed solo constructor every single-value case in this
-- family scrutinizes: @ghc-internal:GHC.Internal.Types.d.MkSolo#@.
-- Same spelling the sibling STM lanes pin.
mkSoloCon :: AstIdent
mkSoloCon =
  AstIdent ConstructorEntity (Just "ghc-internal") (Just "GHC.Internal.Types")
    "d" "MkSolo#" Nothing Nothing

-- | The wanted identity names a top-level value of this document.
inModule :: AstDoc -> LM.Identity -> Bool
inModule doc wanted =
  LM.identEntity wanted == "binding"
  && LM.identUnit wanted == astUnit doc
  && LM.identModule wanted == astModule doc
  && LM.identNs wanted == "v"
  && not (null (LM.identName wanted))

-- | Locate one non-recursive top-level binding by full identity.
lookupTopEntry :: AstDoc -> LM.Identity -> Either String (AstBinder, AstRhs)
lookupTopEntry doc wanted = case matches of
  [] -> Left (family ++ " entry is missing from the source document")
  [(False, binder, rhs)] -> Right (binder, rhs)
  [(True, _, _)] -> Left (family ++ " source entry belongs to a recursive binding group")
  _ -> Left (family ++ " entry is not unique in the source document")
  where
    matches :: [(Bool, AstBinder, AstRhs)]
    matches =
      [ row
      | AstBindGroup rec binds <- astItems doc, row@(_, binder, _) <- map (toRow rec) binds
      , bindingIdentity (binderIdent binder) == Just wanted
      ]
    toRow :: Bool -> AstBind -> (Bool, AstBinder, AstRhs)
    toRow rec (AstBind binder rhs) = (rec, binder, rhs)

-- | A top-level value identity from a binding position.
bindingIdentity :: AstIdent -> Maybe LM.Identity
bindingIdentity (AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal)
  | not (null unit) && not (null modul) && not (null name)
  , maybe True (\n -> 0 <= n && n <= 2147483647) ordinal =
      Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
bindingIdentity _ = Nothing

-- | An erased local void formal: a @v@-namespace binder with no
-- representations.
isVoidFormal :: AstBinder -> Bool
isVoidFormal (AstBinder ident reps _) = case ident of
  AstIdent BindingEntity Nothing Nothing "v" name _ ordinal ->
    not (null name) && null reps && maybe True (\n -> 0 <= n && n <= 2147483647) ordinal
  _ -> False

-- | Facts for one literal worker: the entry and its word value.
data LiteralShape = LiteralShape
  { lsEntry :: LM.Identity
  , lsValue :: Integer
  } deriving (Eq, Show)

-- | Recognize a literal worker by its full inventory identity.
-- Generated names play no role.
literalShape :: AstDoc -> LM.Identity -> Bool
literalShape doc wanted =
  either (const False) (const True) (literalDiagnosis doc wanted)

-- | Total recognition over 'literalDiagnosis'.
literalFacts :: AstDoc -> LM.Identity -> Maybe LiteralShape
literalFacts doc wanted =
  either (const Nothing) Just (literalDiagnosis doc wanted)

-- | Diagnose one identity against the literal family: 'Right' carries
-- the entry and word value; 'Left' names the first source deviation.
literalDiagnosis :: AstDoc -> LM.Identity -> Either String LiteralShape
literalDiagnosis doc wanted = do
  unless (inModule doc wanted)
    (Left (family ++ " entry identity is outside the source module inventory"))
  (binder, rhs) <- lookupTopEntry doc wanted
  case rhs of
    AstConRhs _ _ _ _ -> Left (family ++ " entry is not a closure")
    AstClosure update _ free args body typeReps deadEnd -> do
      unless (update == "reentrant")
        (Left (family ++ " entry is not a reentrant closure"))
      unless (binderReps binder == [AstRep "lifted"])
        (Left (family ++ " entry binder is not lifted"))
      case args of
        [formal]
          | isVoidFormal formal -> Right ()
          | otherwise -> Left (family ++ " entry does not take exactly one erased void formal")
        _ -> Left (family ++ " entry does not take exactly one erased void formal")
      unless (typeReps == Just [AstRep "int"])
        (Left (family ++ " entry result is not the int word lane"))
      unless (deadEnd == Nothing)
        (Left (family ++ " entry carries a dead-end marker"))
      unless (free == [])
        (Left (family ++ " entry closes over a free variable"))
      value <- checkLiteralBody body
      Right (LiteralShape wanted value)

-- | The worker body: a direct @MkSolo#@ constructor application over
-- exactly one int number literal. Any other constructor, any other
-- argument shape, or any additional argument refuses: only the exact
-- unboxed-solo word wrap admits, so the emitted method stages a word
-- and nothing else.
checkLiteralBody :: AstExpr -> Either String Integer
checkLiteralBody body = case body of
  AstCon con [arg] [] -> do
    unless (con == mkSoloCon)
      (Left (family ++ " body is not the MkSolo# word wrap"))
    case arg of
      AstLitArg (NumberLiteral typ text)
        | typ == "int", Just value <- readMaybe text :: Maybe Integer
        , value >= negate (2 ^ (63 :: Int)), value < 2 ^ (63 :: Int) -> Right value
        | otherwise -> Left (family ++ " literal is not an int word value")
      AstLitArg _ -> Left (family ++ " literal is not an int number literal")
      AstVar _ -> Left (family ++ " body wraps a variable, not a literal")
  AstCon _ _ _ -> Left (family ++ " body is not the single literal application")
  _ -> Left (family ++ " body is not the direct constructor application")

-- ------------------------------------------------- request gates

count :: Eq a => a -> [a] -> Int
count target = length . filter (== target)

moduleSlash :: Char -> Char
moduleSlash '.' = '/'
moduleSlash c = c

ownerOf :: AstDoc -> String
ownerOf doc = "hs/" ++ astUnit doc ++ "/" ++ map moduleSlash (astModule doc)

checkHashes :: ModuleRequest -> Either String ()
checkHashes req =
  unless (not (null (mrDocHash req)) && not (null (mrSrcHash req)))
    (Left (family ++ " request lacks source and document hashes"))

checkPlacementCounts :: ModuleRequest -> RefBodyAlt -> Either String ()
checkPlacementCounts req alt =
  unless (count (rbaIdent alt) (mrInventory req) == 1
      && count (rbaIdent alt) (mrBlockEntries req) == 1
      && count alt (mrBodyAlts req) == 1)
    (Left (family ++ " source entry is not placed by the request inventory"))

checkLabelIndex :: RefBodyAlt -> Either String Int
checkLabelIndex alt = do
  unless (rbaLabel alt >= 0 && rbaLabel alt <= 2147483647
      && rbaInfoIndex alt == fromInteger (rbaLabel alt))
    (Left (family ++ " source label and info index disagree"))
  Right (fromInteger (rbaLabel alt))

-- | Only the plain alternative carries a single resumeless entry.
-- Case, let, lexical and algebraic constructors all carry claims
-- this lane never installs; they refuse here.
isPlainAlt :: RefBodyAlt -> Bool
isPlainAlt RefBodyAlt{} = True
isPlainAlt _ = False

-- | The operand reference set is empty: the literal needs no worker,
-- no import, no static. The void token is erased and never a
-- reachability edge.
literalOperandRefs :: LiteralShape -> Maybe [LM.Identity]
literalOperandRefs _ = Just []

-- | The entry @Function@ row (declared arity 1: the single erased
-- void token; no incoming lanes, no saved lanes).
literalMethodInfos :: Integer -> [MethodInfo]
literalMethodInfos entryLabel =
  [ MethodInfo (fromInteger entryLabel) Function ("b" ++ show entryLabel) 1 0 0 0 0 False
  ]

-- | The re-derived source proof with all request placement metadata:
-- the shape, the entry label and the literal value. Every lowering
-- entry point runs this prelude, so a forged alternative refuses
-- before any method is minted.
literalPrelude :: AstDoc -> ModuleRequest -> RefBodyAlt
  -> Either String (LiteralShape, Int, Integer)
literalPrelude doc req alt = do
  unless (isPlainAlt alt)
    (Left (family ++ " literal alternative is not a plain resumeless body alternative"))
  unless (mrUnit req == astUnit doc && mrModule req == astModule doc)
    (Left (family ++ " request module differs from its source document"))
  checkHashes req
  checkPlacementCounts req alt
  shape <- literalDiagnosis doc (rbaIdent alt)
  label <- checkLabelIndex alt
  unless (rbaKind alt == Function && rbaArity alt == 1
      && rbaArgSpells alt == ["void"]
      && rbaResultReps alt == ["int"]
      && rbaRefs alt == []
      && null (rbaCaptures alt))
    (Left (family ++ " body alternative disagrees with the source contract"))
  entryRow <- case [row | row <- mrBindings req, mbId row == lsEntry shape] of
    [row] -> Right row
    [] -> Left (family ++ " request has no binding placement row")
    _ -> Left (family ++ " request has duplicate binding placement rows")
  checkEntryRow alt entryRow
  Right (shape, label, lsValue shape)
  where
    checkEntryRow alt_ row = do
      unless (mbKind row == LM.KindFunction && mbLabel row == Just (rbaLabel alt_)
          && mbArity row == Just 1 && mbArgReps row == Just ["void"]
          && mbResultReps row == Just ["int"]
          && mbRefs row == [] && mbBody row == Nothing)
        (Left (family ++ " binding placement disagrees with source or body alternative"))
      case mbInfo row of
        Just metadata -> unless (biDescriptor metadata == "b" ++ show (rbaLabel alt_) ++ ".info"
            && biFormals metadata == ["void"]
            && null (biCaptures metadata) && biResume metadata == Nothing)
          (Left (family ++ " body metadata disagrees with its source closure"))
        Nothing -> Left (family ++ " binding placement lacks body metadata")

-- ------------------------------------------------- lowering

-- | Lower the entry method @b\<E\>@: stage the literal word into
-- @Fiber.w[0]@ and return the dispatcher status @Abi.RETURN@ (2).
-- The branch entry that Pap-enters this worker installed its own
-- resume point; this method delivers the word and nothing else. No
-- reserve, no push or pop, no allocation, no cast: the staged value
-- is the source literal, never a lifted box.
lowerStmEntrySeqLiteralEntry :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String FinishedMethod
lowerStmEntrySeqLiteralEntry doc req alt = do
  (shape, label, value) <- literalPrelude doc req alt
  let owner = ownerOf doc
      info = MethodInfo label Function ("b" ++ show label) 1 0 0 0 0 False
      code = [ FLabel ("b" ++ show label)
             , FLoadRef 1, FGetField "ghcjvm.rts.Fiber" "w" "[J"
             , FLdcInt 0, FLdcLong value, FArrayStoreLong
             , FLdcInt 2
             , FIReturn
             ]
  Right (FinishedMethod
    (lsEntry shape)
    owner
    ("b" ++ show label) "(Lghcjvm/rts/Fiber;)I"
    (mrDocHash req) (mrSrcHash req) 2 [info] code)

-- | Lower the whole spine: the single literal entry method under the
-- shared entry binding.
lowerStmEntrySeqLiteralMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Either String [FinishedMethod]
lowerStmEntrySeqLiteralMethods doc req alt = do
  entry <- lowerStmEntrySeqLiteralEntry doc req alt
  Right [entry]

-- | Assembly re-derivation: re-lower the bound entry through the
-- whole-spine lowering and demand exact method equality, so
-- caller-supplied methods can never slip in uncompared.
checkStmEntrySeqLiteralJoin :: AstDoc -> ModuleRequest -> RefBodyAlt -> [FinishedMethod] -> Either String ()
checkStmEntrySeqLiteralJoin doc req alt supplied = do
  fresh <- lowerStmEntrySeqLiteralMethods doc req alt
  unless (fresh == supplied)
    (Left (family ++ " supplied methods disagree with the re-derived methods"))

-- | The proposed STM admissions this spine emits: none. The entry
-- stages a word constant and returns the dispatcher status through
-- already-admitted ops, so the validator needs no new admission and
-- no new frame role.
proposedStmEntrySeqLiteralAdmissions :: [(String, String, String)]
proposedStmEntrySeqLiteralAdmissions = []
