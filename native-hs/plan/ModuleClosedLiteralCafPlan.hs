-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Bounded source-derived closed literal-CAF entries with a saturated
-- external tail.
--
-- This module proves one narrow entry-level family, read directly off the
-- actual pinned cgrun010 capture (which builds no tuple and no case at
-- all): a nullary updatable @caf@ closure whose body is a chain of one or
-- more singleton non-recursive @I#@-of-literal construction lets ending in
-- a saturated lifted-external application. Every identity, tag, field
-- layout, literal word, slot, and charge below is derived from the source
-- document and its constructor tables.
--
-- Laziness is preserved by construction, never by forcing: each @I#@
-- cell is allocated with its literal payload unevaluated as a value (no
-- primop, no unboxing, no case), and only the proven tail call reaches
-- the generic Apply consumer. Non-literal @I#@ arguments, thunk
-- closures, recursive bindings, non-@I#@ constructors, ticked
-- right-hand sides, and non-external tail callees refuse with a precise
-- diagnostic that names the missing lane.
module ModuleClosedLiteralCafPlan
  ( ClosedLiteralCaf
  , clcEntry
  , clcOwner
  , clcLiterals
  , clcTailCallee
  , clcTailCalleeArity
  , clcTailArgs
  , clcRefs
  , clcEnv
  , clcMaxLocals
  , identOf
  , toIdentity
  , intConstructor
  , intTycon
  , docBindingIdents
  , validateIntConstructor
  , closedLiteralCafShape
  , closedLiteralCafPlan
  , closedLiteralCafIndex
  , closedLiteralCafEntryInfo
  , lowerClosedLiteralCafMethods
  ) where

import Control.Monad (unless)
import qualified Data.Set as Set
import qualified LinkMetadata as LM
import FinishedMethod
import Jstg.Ast
import ModuleApplyTailLower (staticWordLiteral)
import ModuleRequest

-- Note [B3 Plan Fp Mod Perf]: see 'ModuleGlobalRefs' for the full
-- note. This module replaces the @length (nub ..)@ binder check with
-- a keyed 'Set.size' probe and the 'refsOf' per-node @(++)@ spine
-- with a single-pass difference-list walk plus keyed
-- order-preserving dedup (@O(N log N)@, byte-identical output).

-- | 'AstIdent' carries no 'Ord' instance; probe and dedup on its
-- exact identity key (See Note [B3 Plan Fp Mod Perf]).
astIdentKey :: AstIdent -> (Int, Maybe String, Maybe String, String, String, Maybe String, Maybe Integer)
astIdentKey i =
  ( entityCode (identEntity i), identUnit i, identModule i
  , identNamespace i, identName i, identParent i, identOrdinal i
  )
  where
    entityCode BindingEntity = 0
    entityCode ConstructorEntity = 1
    entityCode TyconEntity = 2

-- | Keyed order-preserving dedup, exact 'nub' output for a key that
-- is injective on the element equality
-- (See Note [B3 Plan Fp Mod Perf]).
ordNubOn :: Ord b => (a -> b) -> [a] -> [a]
ordNubOn keyOf = go Set.empty
  where
    go _ [] = []
    go seen (x : xs) =
      let k = keyOf x
      in if k `Set.member` seen
        then go seen xs
        else x : go (Set.insert k seen) xs

-- | A proven closed literal-CAF entry. Literal words are resolved at proof
-- time; slots follow source binder order. Callers cannot forge a plan.
data ClosedLiteralCaf = ClosedLiteralCaf
  LM.Identity String [(AstBinder, Integer)] AstIdent Int [AstArg] [LM.Identity] [(AstIdent, Int)] Int
  deriving (Eq, Show)

clcEntry :: ClosedLiteralCaf -> LM.Identity
clcEntry (ClosedLiteralCaf entry _ _ _ _ _ _ _ _) = entry

clcOwner :: ClosedLiteralCaf -> String
clcOwner (ClosedLiteralCaf _ owner _ _ _ _ _ _ _) = owner

-- | The proven @I#@ locals with their source literal words, in source order.
clcLiterals :: ClosedLiteralCaf -> [(AstBinder, Integer)]
clcLiterals (ClosedLiteralCaf _ _ lits _ _ _ _ _ _) = lits

clcTailCallee :: ClosedLiteralCaf -> AstIdent
clcTailCallee (ClosedLiteralCaf _ _ _ callee _ _ _ _ _) = callee

clcTailCalleeArity :: ClosedLiteralCaf -> Int
clcTailCalleeArity (ClosedLiteralCaf _ _ _ _ arity _ _ _ _) = arity

clcTailArgs :: ClosedLiteralCaf -> [AstArg]
clcTailArgs (ClosedLiteralCaf _ _ _ _ _ args _ _ _) = args

-- | Global source references owned by the entry body, mirroring the
-- producer's own reference walk over the same body.
clcRefs :: ClosedLiteralCaf -> [LM.Identity]
clcRefs (ClosedLiteralCaf _ _ _ _ _ _ refs _ _) = refs

clcEnv :: ClosedLiteralCaf -> [(AstIdent, Int)]
clcEnv (ClosedLiteralCaf _ _ _ _ _ _ _ env _) = env

clcMaxLocals :: ClosedLiteralCaf -> Int
clcMaxLocals (ClosedLiteralCaf _ _ _ _ _ _ _ _ slots) = slots

-- | Slot environment: every source local maps to one Java reference local
-- starting at slot 2. Slot 0 is the receiver and slot 1 is the Fiber; all
-- family values are lifted references, so no wide word slots occur here.
slotOf :: [(AstIdent, Int)] -> AstIdent -> Either String Int
slotOf env v =
  maybe (Left "literal CAF local has no source slot") Right (lookup v env)

-- | The exact boxed-int identity proven against the real captured
-- constructor rows (actual cgrun010: @I#@ with @Int@ tag 1).
intConstructor :: LM.Identity
intConstructor = LM.Identity "constructor" "ghc-internal" "GHC.Internal.Types" "I#" "d" Nothing Nothing

intTycon :: LM.Identity
intTycon = LM.Identity "tycon" "ghc-internal" "GHC.Internal.Types" "Int" "t" Nothing Nothing

toIdentity :: AstIdent -> Maybe LM.Identity
toIdentity ident_ = case ident_ of
  AstIdent BindingEntity (Just unit) (Just modul) "v" name parent ordinal
    | not (null unit) && not (null modul) && not (null name) ->
        Just (LM.Identity "binding" unit modul name "v" (fmap fromInteger ordinal) parent)
  AstIdent ConstructorEntity (Just unit) (Just modul) "d" name parent ordinal
    | not (null unit) && not (null modul) && not (null name) ->
        Just (LM.Identity "constructor" unit modul name "d" (fmap fromInteger ordinal) parent)
  AstIdent TyconEntity (Just unit) (Just modul) "t" name parent ordinal
    | not (null unit) && not (null modul) && not (null name) ->
        Just (LM.Identity "tycon" unit modul name "t" (fmap fromInteger ordinal) parent)
  _ -> Nothing

identOf :: LM.Identity -> AstIdent
identOf (LM.Identity entity unit modul name ns ordinal parent) = AstIdent
  (case entity of
    "binding" -> BindingEntity
    "constructor" -> ConstructorEntity
    "tycon" -> TyconEntity
    _ -> BindingEntity)
  (Just unit) (Just modul) ns name parent (fmap toInteger ordinal)

validLocal :: AstIdent -> Bool
validLocal (AstIdent BindingEntity Nothing Nothing "v" name Nothing (Just ordinal)) =
  not (null name) && ordinal >= 0 && ordinal <= 2147483647
validLocal _ = False

entryKey :: AstIdent -> Maybe LM.Identity
entryKey (AstIdent BindingEntity (Just u) (Just m) "v" n p o)
  | not (null u), not (null m), not (null n)
  , maybe True (\x -> x >= 0 && x <= 2147483647) o =
      Just (LM.Identity "binding" u m n "v" (fmap fromInteger o) p)
entryKey _ = Nothing

sourceBinding :: AstDoc -> LM.Identity -> Maybe (AstBinder, AstRhs)
sourceBinding doc ident = case [(b, r) | AstBindGroup _ binds <- astItems doc, AstBind b r <- binds,
                                    entryKey (binderIdent b) == Just ident] of
  [(b, r)] -> Just (b, r)
  _ -> Nothing

-- | Every fully-qualified top-level binding identity in source order.
docBindingIdents :: AstDoc -> [LM.Identity]
docBindingIdents doc =
  [ident | AstBindGroup _ binds <- astItems doc, AstBind b _ <- binds,
           Just ident <- [entryKey (binderIdent b)]]

-- | Admit exactly the narrow closed literal-CAF entry. Anything else
-- refuses with a diagnostic that names the missing lane; refusal is never
-- a silent fallback.
closedLiteralCafShape :: AstDoc -> LM.Identity -> Bool
closedLiteralCafShape doc ident = case closedLiteralCafPlan doc ident of
  Right _ -> True
  Left _ -> False

closedLiteralCafPlan :: AstDoc -> LM.Identity -> Either String ClosedLiteralCaf
closedLiteralCafPlan doc entry = do
  unless (LM.identEntity entry == "binding" && not (null (LM.identName entry)))
    (Left "literal CAF entry is outside the source module inventory")
  (binder, rhs) <- maybe (Left "literal CAF source binding missing") Right
    (sourceBinding doc entry)
  unless (binderReps binder == [AstRep "lifted"] && entryKey (binderIdent binder) /= Nothing)
    (Left "literal CAF entry binder is not one lifted source global")
  _ <- validateIntConstructor doc
  case rhs of
    AstClosure update ccs free formals body reps dead -> do
      unless (update == "updatable" && ccs == "caf"
          && null free && null formals && reps == Just [AstRep "lifted"] && dead /= Just True)
        (Left "literal CAF entry is outside the closed updatable caf lifted shape")
      (lets, tailExpr) <- splitLets body
      unless (not (null lets) && length lets <= 16)
        (Left "literal CAF body is outside the bounded one-to-sixteen allocation prologue family")
      checkedLets <- mapM checkLiteralLet lets
      let allBound = map fst checkedLets
      unless (Set.size (Set.fromList (map (astIdentKey . binderIdent) allBound)) == length allBound)
        (Left "literal CAF lets rebind a source identity")
      (callee, calleeArity, callArgs) <- splitTail doc tailExpr
      unless (1 <= length callArgs && length callArgs <= 4)
        (Left "literal CAF tail application is outside the one-to-four lifted argument family")
      unless (calleeArity <= length callArgs)
        (Left "literal CAF tail applies fewer arguments than the callee arity")
      let tailScope = map fst checkedLets
      mapM_ (checkValueArg doc "tail argument" tailScope) callArgs
      let owner = "hs/" ++ astUnit doc ++ "/" ++ map slash (astModule doc)
          locals = map (binderIdent . fst) checkedLets
          env = zip locals [2..]
          refs = refsOf body
          slots = 3 + length locals
      pure (ClosedLiteralCaf entry owner checkedLets callee calleeArity callArgs refs env slots)
    _ -> Left "literal CAF entry is not a source closure"
  where
    slash '.' = '/'
    slash c = c

    -- | Collect singleton non-recursive lets in source order, refusing every
    -- other scope with a lane-specific diagnostic.
    splitLets :: AstExpr -> Either String ([(AstBinder, AstRhs)], AstExpr)
    splitLets (AstLet False [AstBind b rhs] rest) = do
      (more, core) <- splitLets rest
      pure ((b, rhs) : more, core)
    splitLets (AstLet False _ _) =
      Left "literal CAF needs singleton bindings per non-recursive scope"
    splitLets (AstLet True _ _) =
      Left "recursive let is outside the literal CAF family"
    splitLets (AstLetNoEscape _ _ _) =
      Left "let-no-escape is outside the literal CAF family"
    splitLets e@(AstApp _ _) = Right ([], e)
    splitLets _ =
      Left "literal CAF body is outside the let-chain plus saturated application shape"

-- | Check one construction let: a current unticked @I#@ of exactly one
-- @INT@ literal with a lifted local binder. Any other right-hand side
-- refuses here: non-@I#@ constructors and non-literal arguments name
-- this lane, thunk closures name the thunk lane. (The 'AstRhs' type has
-- exactly these two constructors, so the match is total.)
checkLiteralLet :: (AstBinder, AstRhs) -> Either String (AstBinder, Integer)
checkLiteralLet (b, AstConRhs ccsLet con args ticks) = do
  unless (toIdentity con == Just intConstructor)
    (Left "literal CAF construction is not the source I# constructor")
  unless (ccsLet == "current" && (ticks == Nothing || ticks == Just []))
    (Left "literal CAF construction must preserve current CCS without ticks")
  unless (binderReps b == [AstRep "lifted"] && validLocal (binderIdent b))
    (Left "literal CAF local must be one lifted local identity")
  case args of
    [AstLitArg lit@(NumberLiteral "int" _)] -> do
      word <- staticWordLiteral lit
      pure (b, word)
    _ -> Left "non-literal I# argument is outside the literal CAF family"
checkLiteralLet (_, AstClosure {}) =
  Left "local thunk closure is outside the literal CAF construction lane"

-- | Split the saturated tail application. The callee must be a unique
-- lifted non-dead external of any arity; dictionary-passing applications
-- such as @(+) $fNumInt x y@ apply one function value to several
-- arguments through the generic Apply frame protocol.
splitTail :: AstDoc -> AstExpr -> Either String (AstIdent, Int, [AstArg])
splitTail doc (AstApp fun args) = do
  _ <- maybe (Left "literal CAF tail callee is not a source global value") Right (entryKey fun)
  arity <- case [a | AstExternal i a _ _ (Just [AstRep "lifted"]) dead <- astExternals doc
                , i == fun, dead /= Just True] of
    [a] -> Right (fromInteger a)
    [] -> Left "literal CAF tail callee lacks a unique lifted nondead external declaration"
    _ -> Left "literal CAF tail callee declaration is ambiguous"
  Right (fun, arity, args)
splitTail _ _ = Left "literal CAF tail is outside the saturated application family"

-- | Value operands are already-bound lifted locals in source order or
-- proven lifted external globals (dictionaries and static values load
-- from static slots); anything else refuses with its lane label.
checkValueArg :: AstDoc -> String -> [AstBinder] -> AstArg -> Either String ()
checkValueArg doc label scope (AstVar v) =
  case [binderReps b | b <- scope, binderIdent b == v] of
    [[AstRep "lifted"]] -> Right ()
    _ -> case entryKey v of
      Just _ -> case [() | AstExternal i _ _ _ (Just [AstRep "lifted"]) dead <- astExternals doc
                         , i == v, dead /= Just True] of
        [_] -> Right ()
        _ -> Left ("literal CAF " ++ label ++ " lacks a unique lifted nondead external declaration")
      Nothing -> Left ("literal CAF " ++ label ++ " is not an already-bound lifted local")
checkValueArg _ label _ _ =
  Left ("literal CAF " ++ label ++ " is not a source variable reference")

-- | Global source references owned by an entry body. This mirrors the
-- producer's own reference walk over the same body, clause for clause, so
-- the emitted metadata claim and the request row agree by construction.
refsOf :: AstExpr -> [LM.Identity]
refsOf e = ordNubOn LM.identityKey (collect e [])
  where
    -- | Single-pass difference-list walk in the exact order the old
    -- per-node @(++)@ spine produced
    -- (See Note [B3 Plan Fp Mod Perf]).
    collect :: AstExpr -> [LM.Identity] -> [LM.Identity]
    collect (AstApp fun args) acc =
      [k | v <- fun : [a | AstVar a <- args], Just k <- [entryKey v]] ++ acc
    collect (AstCon _ args _) acc = refsOfArgs args ++ acc
    collect (AstCase scrut _ _ alts) acc =
      collect scrut (foldr (\(AstAlt _ _ r) rest -> collect r rest) acc alts)
    collect (AstLet False bindings body) acc =
      foldr conRef (collect body acc) bindings
      where
        conRef (AstBind _ (AstConRhs _ _ args _)) rest = refsOfArgs args ++ rest
        conRef _ rest = rest
    collect _ acc = acc
    refsOfArgs args = [k | AstVar v <- args, Just k <- [entryKey v]]

sourceConstructorRow :: AstConstructor -> Either String LM.Constructor
sourceConstructorRow (AstConstructor ident_ _ tag _ (FieldReps reps)) = do
  identity <- maybe (Left "source constructor identity is not fully qualified") Right
    (toIdentity ident_)
  unless (0 <= tag && tag <= 2147483647)
    (Left "source constructor tag exceeds the request constructor range")
  pure (LM.Constructor identity (fromInteger tag) (map repText reps))
  where
    repText (AstRep spelling) = spelling
sourceConstructorRow (AstConstructor _ _ _ _ (UnboxedLayout shape)) =
  Left ("literal CAF table walk meets an unboxed constructor layout: " ++ shape)

-- | Prove the @I#@ constructor tag against the source tables with the
-- same discipline as the existing closed-let lane: exactly one @I#@ row
-- with tag 1 and one @INT@ field, and the @Int@ tycon binding it alone.
-- The request-table position is resolved separately by
-- 'closedLiteralCafIndex', never guessed here.
validateIntConstructor :: AstDoc -> Either String Int
validateIntConstructor doc = do
  sourceTag <- case
    [(tycon_, tag, arity, layout) | AstConstructor ident_ tycon_ tag arity layout <- astConstructors doc
      , ident_ == identOf intConstructor] of
    [(tycon_, tag, 1, FieldReps [AstRep "int"])]
      | tycon_ == identOf intTycon && tag == 1 -> Right tag
    [] -> Left "source JSTG lacks the unique I# constructor with one INT field"
    _ -> Left "source I# constructor declaration is duplicated or incompatible"
  let tyconRows = [(tags, lookup (identOf intConstructor) tags)
        | AstTycon ident_ tags <- astTycons doc, ident_ == identOf intTycon]
  unless (tyconRows == [([(identOf intConstructor, sourceTag)], Just sourceTag)])
    (Left "source Int tycon does not uniquely bind I# tag 1")
  pure (fromInteger sourceTag)

-- | Resolve the @I#@ constructor index against the request constructor
-- table. The request table must equal the full source table and place the
-- proven @I#@ row at a single position; anything else refuses.
closedLiteralCafIndex :: AstDoc -> [LM.Constructor] -> LM.Identity -> Either String Int
closedLiteralCafIndex doc table entry = do
  _ <- closedLiteralCafPlan doc entry
  expectedTable <- mapM sourceConstructorRow (astConstructors doc)
  unless (table == expectedTable)
    (Left "request constructor rows or ordering disagree with all source constructors")
  case [ix | (ix, row) <- zip [0..] table, LM.ctorId row == intConstructor] of
    [ix] | ix <= 2147483647
      , LM.ctorTag (table !! ix) == 1 && LM.ctorFieldReps (table !! ix) == ["int"] -> pure ix
    _ -> Left "request I# constructor placement disagrees with source JSTG"

-- | The single method row the consumer re-derives for a literal CAF: one
-- entry block, no resume blocks, no saved words or references.
closedLiteralCafEntryInfo :: ClosedLiteralCaf -> Integer -> MethodInfo
closedLiteralCafEntryInfo _ label =
  MethodInfo (fromInteger label) Thunk ("b" ++ show label) 0 0 0 0 0 False

-- | Emit one suspension-free closed literal-CAF method. Each @I#@ cell is
-- allocated from its source literal word and rooted in Fiber bank slot
-- space before any safe point; the proven tail call reaches the generic
-- Apply consumer with the first argument on the Java stack and the rest
-- framed. The caller supplies the source placement label; every other
-- claim is re-derived here and must agree.
lowerClosedLiteralCafMethods :: AstDoc -> ModuleRequest -> RefBodyAlt -> Integer -> Either String [FinishedMethod]
lowerClosedLiteralCafMethods doc req alt label = do
  plan <- closedLiteralCafPlan doc (rbaIdent alt)
  index <- closedLiteralCafIndex doc (mrConstructors req) (rbaIdent alt)
  let info = closedLiteralCafEntryInfo plan label
      env = clcEnv plan
      owner = clcOwner plan
      descriptor = "(Lghcjvm/rts/Fiber;)I"
  unless (rbaKind alt == Thunk && rbaArity alt == 0
      && rbaArgSpells alt == [] && rbaResultReps alt == ["lifted"]
      && null (rbaCaptures alt)
      && rbaLabel alt == label && rbaInfoIndex alt == fromInteger label
      && rbaRefs alt == clcRefs plan)
    (Left "literal CAF body alternative disagrees with source")
  let lits = clcLiterals plan
  refSlots <- mapM (slotOf env . binderIdent . fst) lits
  calleeKey <- maybe (Left "literal CAF tail callee lacks a full source identity") Right
    (toIdentity (clcTailCallee plan))
  calleeCode <- staticCode owner calleeKey (clcTailCallee plan)
  tailCodes <- mapM (valueCode owner env) (clcTailArgs plan)
  (firstCode, surplusCodes) <- case tailCodes of
    (first : rest) -> Right (first, rest)
    [] -> Left "literal CAF tail application is empty after validation"
  -- Each @I#@ cell is allocated, rooted, and charged immediately after
  -- its own constructor succeeds, before the next allocation can fail:
  -- the exact per-cell fragment of the existing constructor-let lane.
  -- One @I#@ cell is one header plus one payload word, hence 16 bytes.
  -- Roots use bank slots 0..N-1 with N <= 16, inside the 64-slot bank.
  let prologue = concat
        [ [ FNew "ghcjvm.rts.Con$W1", FDup
          , FLoadRef 0, FGetField owner "cons" "[Lghcjvm/rts/Info;"
          , FLdcInt index, FArrayLoad, FLdcLong word
          , FInvokeSpecial "ghcjvm.rts.Con$W1" "<init>" "(Lghcjvm/rts/Info;J)V"
          , FStoreRef slot
          , FLoadRef 1, FGetField fiberBank "r" "[Ljava/lang/Object;"
          , FLdcInt root, FLoadRef slot, FArrayStore
          , FLoadRef 1, FLdcLong 16
          , FInvokeStatic "ghcjvm.rts.AllocationCharge" "chargeAfterSuccess" "(Lghcjvm/rts/Fiber;J)V"
          ]
        | ((_, word), (slot, root)) <- zip lits (zip refSlots [0..])
        ]
      frames = concatMap pushFrame (reverse surplusCodes)
      -- The stack carries Fiber, callee, then the first argument; the
      -- helper returns its status int directly. This mirrors the
      -- existing lifted-apply protocol argument for argument.
      applyTail =
        [FLoadRef 1] ++ calleeCode ++ firstCode ++
        [ FInvokeStatic "ghcjvm.rts.Apply" "applyRef" "(Lghcjvm/rts/Fiber;Ljava/lang/Object;Ljava/lang/Object;)I"
        , FIReturn
        ]
      code = FLabel ("b" ++ show label)
        : reserveSpace (length surplusCodes) ++ prologue ++ frames ++ applyTail
  pure [FinishedMethod (rbaIdent alt) owner ("b" ++ show label) descriptor
    (mrDocHash req) (mrSrcHash req) (clcMaxLocals plan) [info] code]
  where
    fiberBank = "ghcjvm.rts.Fiber"

    -- One bounded outgoing-frame reservation before any allocation or
    -- Apply contact. Each framed REF argument consumes two reference
    -- slots (payload plus its ApplyFrame Info): the existing
    -- frame-reservation accounting for an all-lifted surplus spine.
    reserveSpace :: Int -> [FinishedOp]
    reserveSpace surplus =
      [ FLoadRef 1, FLdcInt 0, FLdcInt (2 * surplus)
      , FInvokeVirtual fiberBank "reserve" "(II)Z", FIfNe "literal_caf_reserved"
      , FLoadRef 1, FInvokeVirtual fiberBank "reserveFailed" "()I", FIReturn
      , FLabel "literal_caf_reserved"
      ]

    -- Every framed tail argument rides the Fiber stack with its own Apply
    -- frame marker. This is the existing lifted-apply push shape
    -- argument for argument (pushR payload plus @ref@ ApplyFrame Info),
    -- with the payload loaded from a proven local slot instead of the
    -- statics-only operand the shared helper carries.
    pushFrame :: [FinishedOp] -> [FinishedOp]
    pushFrame frag =
      [FLoadRef 1] ++ frag ++
      [ FInvokeVirtual fiberBank "pushR" "(Ljava/lang/Object;)V"
      , FLoadRef 1, FInvokeStatic "ghcjvm.rts.ApplyFrame" "ref" "()Lghcjvm/rts/Info;"
      , FInvokeVirtual fiberBank "pushInfo" "(Lghcjvm/rts/Info;)V"
      ]

    -- Operand values are in-scope lifted locals (one slot each) or proven
    -- lifted external globals (one static slot each); anything else was
    -- already refused by the plan.
    valueCode :: String -> [(AstIdent, Int)] -> AstArg -> Either String [FinishedOp]
    valueCode ownerPath slotEnv (AstVar v) = case [slot | (ident, slot) <- slotEnv, ident == v] of
      [slot] -> Right [FLoadRef slot]
      _ -> case toIdentity v of
        Just key -> staticCode ownerPath key v
        Nothing -> Left "literal CAF operand is outside the proven slot environment"
    valueCode _ _ _ = Left "literal CAF operand is not a source variable reference"

    staticCode :: String -> LM.Identity -> AstIdent -> Either String [FinishedOp]
    staticCode ownerPath key ident = do
      declaration <- case [e | e@(AstExternal i _ _ _ _ _) <- astExternals doc, i == ident] of
        [e@(AstExternal _ _ _ _ (Just [AstRep "lifted"]) dead)] | dead /= Just True -> Right e
        _ -> Left "literal CAF tail value lacks a unique lifted external declaration"
      let expectedKind = case declaration of
            AstExternal _ 0 "thunk" _ _ _ -> "caf"
            AstExternal _ 0 "constructor" _ _ _ -> "static"
            _ -> "closure"
      unless (LM.identOrd key == Nothing
          && [LM.staticEntryKind row | row <- mrStatics req, LM.staticEntryId row == key] == [expectedKind])
        (Left "literal CAF static value lifecycle disagrees with source")
      slot <- case [n | (n, row) <- zip [0..] (mrStatics req), LM.staticEntryId row == key] of
        [n] -> Right n
        _ -> Left "literal CAF tail value lacks one static slot"
      pure [FLoadRef 0, FGetField ownerPath "statics" "[Ljava/lang/Object;", FLdcInt slot, FArrayLoad]
