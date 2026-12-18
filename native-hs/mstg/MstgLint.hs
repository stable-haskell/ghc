-- SPDX-License-Identifier: Apache-2.0
-- | @MstgLint@: O(N log N) structural and invariant verifier for 'MstgModule'
-- (@-dmstg-lint@). Runs before pass 0 and after every individual
-- @MstgToDo@ pass when the pipeline enables it.
--
-- Enforced invariants: binder uniqueness and lexical scoping,
-- case-alternative binder-shape agreement (@DEFAULT@ binds at most one
-- variable, literal alternatives bind none), primop literal operand
-- agreement, representation-arity agreement across @Case@\/@Let@\/
-- @UnboxedReturn@\/@ManagedDirectCall@, constructor field rep counts,
-- @TmcLoop@ hole linearity, @INV-STACK-003@ (@ManagedSlice@ bindings are never captured
-- in heap closures\/thunks and never live across suspending, allocating
-- or foreign calls), @PureRecCall@ @1 <= maxDepth <= 64@, @SimdCountedLoop@
-- width tied to the target tile, virtual-con field budgets, and
-- non-negative @ChargeBytes@, and the @ghcjvm-local-ccall@
-- same-module export-import shape (explicit stable-export edge, two
-- @addr@ payload arguments, void state, empty physical result).
--
-- Performance: lexical scopes are 'Map.Map's from identity to the
-- enclosing binder's reps (extended by union, probed by lookup),
-- constructor\/tycon tables are 'Map.Map'\/'Set.Set's,
-- and duplicate detection is a single 'Set'-based pass. The naive list
-- version was quadratic in the top-level binder count (18,508 bindings
-- in @GHC.Internal.Classes@) and timed out the @207\/207@ boot check.
module MstgLint
  ( LintError (..)
  , lintErrors
  , lintModule
  , enforceLintBoundary
  , malformedBinderErrors
  , hasBinderShadowing
  , hasRepDrift
  , malformedBinderInput
  , joinPointErrors
  ) where

import Data.List (isPrefixOf, isSuffixOf, stripPrefix)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import MstgAst
import MstgTotal (hasDuplicate)

-- | Strict left fold over finite lists (total): the INV-QUAL-004
-- replacement for lazy left folds and the banned bare-qualified
-- spelling. Identical values on every input; the accumulator is
-- forced at each step so no thunks accumulate.
strictLeft :: (b -> a -> b) -> b -> [a] -> b
strictLeft f = go
  where
    go acc [] = acc
    go acc (x : xs) = let acc2 = f acc x in acc2 `seq` go acc2 xs

-- | Structured diagnostic: where the violation sits and what broke.
data LintError = LintError
  { lintScope :: String
  , lintMessage :: String
  } deriving (Eq, Show)

-- | Verify a module, collecting every violation (empty list means clean).
lintErrors :: MstgModule -> [LintError]
lintErrors mm =
  concatMap (lintTopItem ctx topScope) (mstgItems mm)
    ++ topDupes
    ++ tableChecks
    ++ shadowErrs
    ++ repDriftErrs
    ++ joinPointErrors mm
    ++ localCcallModuleErrors mm
  where
    -- Malformed binder inputs fail closed at the pre/post-pass
    -- boundary: an inner binder reusing an enclosing identity would be
    -- read under the wrong binding, and one identity carrying two
    -- concrete representation declarations leaves every backend
    -- without a defined lane assignment. Both are refused here so
    -- 'runMstgPipeline' rejects the module before pass 0 and after
    -- every pass.
    shadowErrs = shadowErrors mm
    repDriftErrs = repDriftErrors mm
    ctx =
      Ctx
        { ctxProfile = targetProfileFor (mstgTarget mm)
        , ctxCons = Map.fromList [(con, (tycon, layoutReps layout)) | MstgDataCon con tycon _ _ layout <- mstgDataCons mm]
        , ctxTycons = Set.fromList [tycon | MstgTyCon tycon _ <- mstgTyCons mm]
        , ctxTop = [binderIdent binder | item <- mstgItems mm, binder <- boundBindersItem item]
        , ctxSlice = sliceBinders mm
        , ctxUnit = mstgUnit mm
        , ctxModule = mstgName mm
        , ctxTopBinders =
            Map.fromList
              [ (binderIdent binder, rhs)
              | MBindGroup _ binds <- mstgItems mm
              , MstgBind binder rhs <- binds
              ]
        , ctxExtById =
            Map.fromListWith
              (++)
              [(eid, [ext]) | ext@(MstgExternal eid _ _ _ _ _) <- mstgExternals mm]
        }
    topScope =
      Map.fromList
        ( [ (binderIdent binder, Just (binderReps binder))
          | item <- mstgItems mm, binder <- boundBindersItem item
          ]
            ++ [ (ident, reps) | MstgExternal ident _ _ _ reps _ <- mstgExternals mm ]
        )
    topDupes =
      [ LintError "module" ("duplicate top-level binder: " ++ showIdent ident)
      | ident <- duplicates (ctxTop ctx)
      ]
    tableChecks = concatMap lintDataCon (mstgDataCons mm)
      ++ concatMap lintExternal (mstgExternals mm)
      ++ tableDupeErrs mm
    layoutReps (FieldReps reps) = Just reps
    layoutReps (UnboxedLayout _) = Nothing

-- | Verify a module: @Right ()@ when clean, @Left@ with every violation.
lintModule :: MstgModule -> Either [LintError] ()
lintModule mm = case lintErrors mm of
  [] -> Right ()
  errors -> Left errors

-- | The one labelled pre/post lint boundary shared by every in-tree
-- pipeline door: decode\/resume, capture, pre-optimization, post-pass,
-- and post-link-opt. The label is prefixed onto every diagnostic scope
-- (@<boundary>:<scope>@, mirroring the boundary naming in
-- 'runMstgPipeline') so a refusal names the stage that refused it
-- instead of an anonymous @[module]@ scope. Total on the lint switch:
-- enabled runs the full 'lintModule' check; disabled skips it but
-- still refuses malformed binder input (shadowing or representation
-- drift), which is a pass precondition no pass may observe -- the same
-- regime 'runMstgPipeline' applies at every pass boundary. The module
-- passes through unchanged on success.
-- See Note [W289 Pre/Post Mstg Lint Boundary].
enforceLintBoundary :: String -> Bool -> MstgModule -> Either [LintError] MstgModule
enforceLintBoundary boundary enabled mm
  | null boundary =
      Left
        [ LintError "lint-boundary"
            "empty lint boundary label refused (every boundary names its stage)"
        ]
  | otherwise = case enabled of
      False -> case malformedBinderErrors mm of
        [] -> Right mm
        errs -> Left (map (prefixBoundary boundary) errs)
      True -> case lintModule mm of
        Left errs -> Left (map (prefixBoundary boundary) errs)
        Right () -> Right mm

-- | The malformed-binder precondition as structured errors: every
-- shadowing site and every representation-drift identity in the
-- module, in 'lintErrors' order. The lint-off boundary reports these
-- exact sites (prefixed with its stage label) instead of one generic
-- refusal, so a disabled lint switch never downgrades a diagnosable
-- precondition failure into an anonymous one.
-- See Note [W290 Tightened Lint Boundaries].
malformedBinderErrors :: MstgModule -> [LintError]
malformedBinderErrors mm = shadowErrors mm ++ repDriftErrors mm

prefixBoundary :: String -> LintError -> LintError
prefixBoundary boundary err = err {lintScope = boundary ++ ":" ++ lintScope err}

-- Note [W289 Pre/Post Mstg Lint Boundary]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Before this slice every door enforced @-dmstg-lint@ (or not) on its
-- own terms: the capture and optimizer doors linted, the unified
-- decode door linted inside the phase pipe, but the in-tree resume
-- door ('loadIrModule') decoded serialized bytes with no lint at all,
-- so a corrupt or drifted @.mstg@\/@.bmstg@ that the capture door
-- would refuse entered the link unit silently; and the pre\/post-opt
-- doors reported anonymous @[module]@ scopes that named no stage.
-- Now both pipelines route every entry and exit through
-- 'enforceLintBoundary' with a stage label (@resume@, @capture@,
-- @decode@, @pre-opt@, @post-opt@, @pre-link-opt@, @post-link-opt@):
-- serialized input is untrusted and is linted unconditionally at the
-- decode\/resume doors, the configured @-fno-mstg-lint@ switch
-- governs only the opt-stage boundaries, and the malformed-binder
-- precondition holds even with lint off, exactly as in
-- 'runMstgPipeline'. Zero subprocesses: the boundary is a pure check
-- over the in-memory module.
-- See Note [W289 Pre/Post Mstg Lint Boundary].

-- Note [W290 Tightened Lint Boundaries]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- W289 labelled every capture\/opt\/decode door, but four loosenesses
-- remained and w290-g02 closes them at the shared boundary and its two
-- pipeline callers. First, the lint-off branch collapsed every
-- malformed-binder refusal into one generic message naming neither
-- the shadowing binder nor the drifted identity; it now reports the
-- exact 'malformedBinderErrors' sites, still prefixed with the stage
-- label, so @-fno-mstg-lint@ downgrades breadth (no full lint) without
-- downgrading diagnosability. Second, an empty boundary label used to
-- prefix scopes into anonymous @:<scope>@ strings; the boundary now
-- refuses fail-closed (even with lint off, even for a clean module):
-- a stage that cannot name itself may not admit modules. Third, the
-- CAS doors are boundaries like every other serialized-input door:
-- 'persist*' refuses to store a module the configured switch would
-- refuse at @pre-opt@ (label @cas-store@), and every thaw\/lookup of
-- stored bytes re-lints unconditionally at @cas-resume@, because a
-- store written under a lint-off session (or by an older binary) is
-- untrusted input exactly like a @.bmstg@ file. Fourth, the in-tree
-- merge\/link door routes its final check through the same boundary
-- at @post-link@ instead of a raw unlabelled 'lintModule' truncated
-- to five errors, and the malformed-binder precondition now holds
-- there even when the caller passes @doLint = False@ -- merging is
-- the last transformation before emission, so no caller switch may
-- smuggle an unchecked merged unit into a backend.
-- See Note [W290 Tightened Lint Boundaries].

data Ctx = Ctx
  { ctxProfile :: TargetProfile
  , ctxCons :: Map.Map MstgIdent (MstgIdent, Maybe [MstgRep])
  , ctxTycons :: Set.Set MstgIdent
  , ctxTop :: [MstgIdent]
  , ctxSlice :: Set.Set MstgIdent
  , ctxUnit :: String
  , ctxModule :: String
  , ctxTopBinders :: Map.Map MstgIdent MstgRhs
  , ctxExtById :: Map.Map MstgIdent [MstgExternal]
  }

-- | Lexical scope: the enclosing binder for each in-scope identity
-- and its declared reps ('Nothing' for externals, which carry no
-- binder declaration here). Argument validation resolves through
-- this map only, never through a module-wide first-match table: a
-- same-identity binder in an unrelated scope is not the binder the
-- use refers to. See Note [Local Ccall Export Import (lint260)].
type Scope = Map.Map MstgIdent (Maybe [MstgRep])

scopeOfBinders :: [MstgBinder] -> Scope
scopeOfBinders binders =
  Map.fromList [(binderIdent binder, Just (binderReps binder)) | binder <- binders]

-- | Duplicate elements of a list in first-duplicate order, via one
-- @O(N log N)@ 'Set.Set' pass (replaces @nub@ + @filter (==)@, which is
-- @O(N^2)@).
duplicates :: Ord a => [a] -> [a]
duplicates = go Set.empty Set.empty
  where
    go _ _ [] = []
    go seen reported (y : ys)
      | y `Set.member` seen =
          if y `Set.member` reported
            then go seen reported ys
            else y : go seen (Set.insert y reported) ys
      | otherwise = go (Set.insert y seen) reported ys

showIdent :: MstgIdent -> String
showIdent ident = miNamespace ident ++ ":" ++ miName ident ++ maybe "" (":" ++) (fmap show (miOrdinal ident))

-- Known closed vocabularies (mirror the JSTG contract).
knownUpdates, knownCcs, knownTicks :: [String]
knownUpdates = ["reentrant", "updatable", "single-entry", "jumped-to"]
knownCcs = ["current", "dont-care", "caf", "singleton"]
knownTicks = ["prof", "hpc", "breakpoint", "source"]

lintDataCon :: MstgDataCon -> [LintError]
lintDataCon (MstgDataCon con _ tag arity layout) =
  [ LintError ("datacon." ++ showIdent con) "constructor tag must be positive" | tag <= 0 ]
    ++ [LintError ("datacon." ++ showIdent con) "constructor rep arity must be non-negative" | arity < 0]
    ++ [ LintError ("datacon." ++ showIdent con) "constructor arity disagrees with field reps"
       | arityLayoutMismatch arity layout ]

-- | A 'FieldReps' layout declares the constructor's
-- representation-bearing fields. Zero-width fields (coercion and
-- @Void#@-typed type parameters, e.g. @HRefl@ with @"rep_arity"=2@
-- and @field_reps=[]@, @TrApp@, @STret@) are omitted from the rep
-- list, so its length may fall short of the declared arity but
-- never exceed it; a longer rep list (or a negative arity) leaves
-- backends keying field counts from two different tables. Unboxed
-- layouts carry no rep list to disagree with. See Note [Zero-Width
-- Constructor Fields (w297-g01)].
arityLayoutMismatch :: Integer -> MstgConLayout -> Bool
arityLayoutMismatch arity (FieldReps reps) =
  arity < 0 || toInteger (length reps) > arity
arityLayoutMismatch _ (UnboxedLayout _) = False

-- Note [Zero-Width Constructor Fields (w297-g01)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- @rep_arity@ counts every field, including erased ones; the
-- @field_reps@ list names only fields with a runtime
-- representation. Phantom\/coercion constructors therefore
-- legitimately carry fewer reps than their arity, and the sound
-- invariant is @0 <= length fieldReps <= arity@ (length is
-- non-negative by construction), with negative arity refused
-- separately. See Note [Zero-Width Constructor Fields (w297-g01)]
-- at 'arityLayoutMismatch'.

-- | Uniform-lane primops: arithmetic and comparison primops whose
-- (two) operands live in one machine lane, named
-- @<stem><Lane>#@ with a lane in 'uniformPrimLanes'. Mixed-lane
-- primops are deliberately absent: shifts take a value plus an
-- @Int#@ shift count, and array\/addr writes\/reads take an
-- @Int#@ index plus a value of the element lane, so their literal
-- operands legitimately disagree in type. See Note [Uniform-Lane
-- Primop Literals (w297-g01)].
isUniformPrimOp :: String -> Bool
isUniformPrimOp name
  | not (isSuffixOf "#" name) = False
  | otherwise = any matches uniformPrimStems
  where
    base = take (length name - 1) name
    matches stem = case stripPrefix stem base of
      Just lane -> lane `elem` uniformPrimLanes
      Nothing -> False

uniformPrimLanes :: [String]
uniformPrimLanes =
  [ "Int", "Int8", "Int16", "Int32", "Int64"
  , "Word", "Word8", "Word16", "Word32", "Word64"
  , "Float", "Double"
  ]

uniformPrimStems :: [String]
uniformPrimStems =
  [ "plus", "minus", "times", "negate", "abs", "signum"
  , "div", "mod", "quot", "rem", "quotRem", "remQuot"
  , "and", "or", "xor", "eq", "ne", "lt", "le", "gt", "ge"
  , "min", "max"
  ]

-- Note [Uniform-Lane Primop Literals (w297-g01)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The primop-literal agreement check exists to refuse drifted
-- producers that fold two lanes under one arithmetic primop
-- (e.g. @plusInt#@ on an @int@ and a @word@ literal). It is
-- scoped to uniform-lane primops ('isUniformPrimOp') only:
-- mixed-lane primops such as @writeWordArray# mba 0# 1##@,
-- @writeInt64OffAddr# a 0# v@ and @uncheckedShiftL# w 3#@ pair a
-- genuine @Int#@ index\/count with a differently-typed value
-- literal and must not be refused. See Note [Uniform-Lane Primop
-- Literals (w297-g01)] at 'isUniformPrimOp'.

-- | Module-table integrity (w286-g09): duplicate declarations make
-- every table built with 'Map.fromList' silently keep one entry, so
-- duplicate datacons\/tycons\/externals and duplicate header keys
-- (ambiguous under 'lookup') refuse fail-closed at the lint boundary.
tableDupeErrs :: MstgModule -> [LintError]
tableDupeErrs mm =
  [ LintError "module" ("duplicate datacon: " ++ showIdent con)
  | con <- duplicates [c | MstgDataCon c _ _ _ _ <- mstgDataCons mm] ]
    ++ [ LintError "module" ("duplicate tycon: " ++ showIdent ty)
       | ty <- duplicates [t | MstgTyCon t _ <- mstgTyCons mm] ]
    ++ [ LintError "module" ("duplicate external: " ++ showIdent ext)
       | ext <- duplicates [e | MstgExternal e _ _ _ _ _ <- mstgExternals mm] ]
    ++ [ LintError "module" ("duplicate header key: " ++ key)
       | key <- duplicates (map fst (mstgHeader mm)) ]

lintExternal :: MstgExternal -> [LintError]
lintExternal (MstgExternal ident arity _ _ _ _) =
  [LintError ("external." ++ showIdent ident) "external arity must be non-negative" | arity < 0]

-- Slice-binder pre-pass: binders whose value is (transitively) a
-- block-local managed slice. Saturated to a fixpoint over MVar aliases
-- and case-binder propagation.
sliceBinders :: MstgModule -> Set.Set MstgIdent
sliceBinders mm = saturate Set.empty
  where
    saturate known =
      let grown = Set.union known (Set.fromList (concatMap (sliceBind known) allBinds))
       in if Set.size grown == Set.size known then known else saturate grown
    -- Slices are usually bound by nested lets (inside function bodies),
    -- so every binding in the module is considered, not just top-level
    -- groups. Otherwise a nested @MThunk MManagedSlice@ would stay
    -- invisible and all slice-confinement checks would pass vacuously.
    -- B3: difference-list accumulation instead of @concatMap ... ++
    -- ...@ per level (identical order: group binds, then nested
    -- binds in group order, then the body; see Note [B3 Mstg Driver
    -- Perf] in 'MstgAst').
    allBinds = bindsInItems (mstgItems mm) []
    bindsInItems [] acc = acc
    bindsInItems (item : rest) acc = bindsInItem item (bindsInItems rest acc)
    bindsInItem (MBindGroup _ binds) acc = binds ++ foldr (bindsInRhs . bindRhs) acc binds
    bindsInItem (MStringItem _ _) acc = acc
    bindRhs (MstgBind _ rhs) = rhs
    bindsInRhs (MClosure _ _ _ _ body _ _) acc = bindsInExpr body acc
    bindsInRhs (MThunk body) acc = bindsInExpr body acc
    bindsInRhs (MSingleEntry body) acc = bindsInExpr body acc
    bindsInRhs _ acc = acc
    bindsInExpr expr acc = case expr of
      MLet _ binds body -> binds ++ foldr (bindsInRhs . bindRhs) (bindsInExpr body acc) binds
      MLetNoEscape _ binds body -> binds ++ foldr (bindsInRhs . bindRhs) (bindsInExpr body acc) binds
      MCase scrut _ _ alts -> bindsInExpr scrut (foldr bindsInAlt acc alts)
      MTick _ body -> bindsInExpr body acc
      MSpeculativeEval _ fast slow -> bindsInExpr fast (bindsInExpr slow acc)
      MTmcLoop _ _ nil _ _ _ -> bindsInExpr nil acc
      MSimdCountedLoop _ _ _ body -> bindsInExpr body acc
      MChargeBytes _ body -> bindsInExpr body acc
      _ -> acc
    bindsInAlt (MstgAlt _ _ rhs) acc = bindsInExpr rhs acc
    sliceBind known (MstgBind binder rhs) = case rhs of
      MThunk body -> pick body
      MSingleEntry body -> pick body
      MClosure _ _ _ [] body _ _ -> pick body
      MClosure _ _ _ _ _ _ _ -> []
      MConRhs _ _ _ _ -> []
      MSelector _ _ scrut -> [binderIdent binder | isSliceArg known scrut]
      where
        pick body = [binderIdent binder | isSlice known body]
    isSlice known expr = case expr of
      MManagedSlice _ _ _ -> True
      MVar ident -> ident `Set.member` known
      MChargeBytes _ body -> isSlice known body
      MTick _ body -> isSlice known body
      _ -> False
    isSliceArg known (MVarArg ident) = ident `Set.member` known
    isSliceArg _ (MLitArg _) = False

-- Top-level items.

lintTopItem :: Ctx -> Scope -> MstgItem -> [LintError]
lintTopItem ctx topScope item = case item of
  MBindGroup rec binds -> lintGroup ctx topScope "module" rec binds
  MStringItem binder bytes ->
    globalErrs
      ++ [LintError ("string." ++ showIdent (binderIdent binder)) "string bytes must be even-length hex" | not (isHexEven bytes)]
    where
      globalErrs =
        [LintError "module" "top-level binder must be global" | isLocalIdent (binderIdent binder)]

lintGroup :: Ctx -> Scope -> String -> Bool -> [MstgBind] -> [LintError]
lintGroup ctx scope path rec binds =
  sizeErrs ++ dupeErrs ++ shapeErrs ++ concatMap (lintBind ctx scope path rec bound) binds
  where
    bound = [binder | MstgBind binder _ <- binds]
    sizeErrs
      | null binds = [LintError path "empty binding group"]
      | not rec && length binds /= 1 = [LintError path "nonrecursive group must have exactly one binding"]
      | otherwise = []
    dupeErrs =
      [ LintError path ("duplicate binder in group: " ++ showIdent ident)
      | ident <- duplicates (map binderIdent bound)
      ]
    -- Top-level groups bind globals; nested groups (checked in
    -- lintGroupShape) bind locals, matching the JSTG scope contract.
    shapeErrs =
      [LintError path "top-level binder must be global" | any (isLocalIdent . binderIdent) [binder | MstgBind binder _ <- binds]]

lintBind :: Ctx -> Scope -> String -> Bool -> [MstgBinder] -> MstgBind -> [LintError]
lintBind ctx scope path rec bound (MstgBind binder rhs) =
  lintRhs ctx rhsScope (path ++ "." ++ showIdent (binderIdent binder)) binder rhs
  where
    rhsScope = if rec then Map.union (scopeOfBinders bound) scope else scope

-- Right-hand sides.

lintRhs :: Ctx -> Scope -> String -> MstgBinder -> MstgRhs -> [LintError]
lintRhs ctx scope path _binder rhs = case rhs of
  MClosure update ccs free args body _typeReps _deadEnd ->
    updateErrs ++ ccsErrs ++ dupeErrs ++ freeErrs ++ heapErrs
      ++ lintExpr ctx (Map.union (scopeOfBinders args) scope) True (path ++ ".body") body
    where
      -- Entry starts a fresh block-local region: positions are direct
      -- until a suspending, allocating or foreign node. A nullary closure
      -- is a heap thunk, so a slice body is materialized in the heap and
      -- rejected exactly like 'MThunk'.
      heapErrs =
        [ LintError path "managed slice materialized in heap thunk"
        | null args && isSliceBody (ctxSlice ctx) body
        ]
      argIdents = map binderIdent args
      updateErrs = [LintError path ("unknown update flag: " ++ update) | update `notElem` knownUpdates]
      ccsErrs = [LintError path ("unknown ccs: " ++ ccs) | ccs `notElem` knownCcs]
      dupeErrs =
        [ LintError path ("duplicate closure arg: " ++ showIdent ident)
        | ident <- duplicates argIdents
        ]
      freeErrs =
        [ LintError path ("closure free variable out of scope: " ++ showIdent ident)
        | ident <- free
        , isLocalIdent ident
        , Map.notMember ident scope
        ]
          ++ [ LintError path ("closure free global without module: " ++ showIdent ident)
             | ident <- free
             , not (isLocalIdent ident)
             , miModule ident == Nothing
             ]
          ++ [ LintError path ("managed slice captured in heap closure: " ++ showIdent ident)
             | ident <- free
             , ident `Set.member` ctxSlice ctx
             ]
  MConRhs _ con args _ ->
    conErrs ++ argErrs
    where
      -- The binder holds a lifted pointer to the cell, so only the
      -- argument count (not the binder reps) agrees with the fields.
      conErrs = checkCon ctx path con
      argErrs = concatMap (lintArg ctx scope False (path ++ ".con")) args ++ countErrs
      countErrs = conCountErrs ctx scope path con args "constructor argument count disagrees with field count"
  MThunk body ->
    heapSliceErrs ++ lintExpr ctx scope True (path ++ ".thunk") body
    where
      heapSliceErrs =
        [ LintError path "managed slice materialized in heap thunk"
        | isSliceBody (ctxSlice ctx) body
        ]
  MSingleEntry body ->
    heapSliceErrs ++ lintExpr ctx scope True (path ++ ".single-entry") body
    where
      heapSliceErrs =
        [ LintError path "managed slice materialized in heap thunk"
        | isSliceBody (ctxSlice ctx) body
        ]
  MSelector field con scrut ->
    conErrs ++ fieldErrs ++ lintArg ctx scope False (path ++ ".selector") scrut
    where
      conErrs = checkCon ctx path con
      fieldErrs = case Map.lookup con (ctxCons ctx) of
        Just (_, Just reps)
          | field < 0 || field >= length reps ->
              [LintError path "selector field out of range"]
          | otherwise -> []
        Just (_, Nothing) -> [LintError path "selector field over unboxed-layout constructor"]
        Nothing -> []

-- | Slice-ish right-hand sides: a bare slice, a variable already known to
-- be a slice, or a charge\/tick wrapper around one.
isSliceBody :: Set.Set MstgIdent -> MstgExpr -> Bool
isSliceBody known expr = case expr of
  MManagedSlice _ _ _ -> True
  MVar ident -> ident `Set.member` known
  MChargeBytes _ inner -> isSliceBody known inner
  MTick _ inner -> isSliceBody known inner
  _ -> False

-- Note [Flattened vs merged constructor lanes (w305)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'FieldReps' is the flattened physical lane list ('conRef' in
-- "StgToMstg" concatenates every slot's primreps, dropping void
-- slots), but an application may carry those lanes either flattened
-- (one argument per lane, rubbish included:
-- @MLitArg (RubbishLit [int,int])@ for a two-lane field) or merged
-- (one variable argument whose binder carries both lanes, the JSTG
-- bridge per-field shape). Counting arguments therefore refuses
-- legal merged/flattened applications. 'conCountErrs' instead sums
-- the lanes each argument provably carries ('argLaneMay'): a
-- rubbish literal carries exactly its rep list, any other literal
-- one lane, and a variable the non-empty reps of its lexical binder.
-- An empty-rep binder carries no lane information (the rep-drift
-- convention: empty declarations never disagree), so a site with
-- any unprovable argument falls back to the old argument count --
-- keeping every previously-clean corpus shape clean (there every
-- argument is single-lane, so lane sum and count coincide).
-- See Note [Flattened vs merged constructor lanes (w305)] at
-- 'conCountErrs'.

argLaneMay :: Scope -> MstgArg -> Maybe Int
argLaneMay scope arg = case arg of
  MLitArg (RubbishLit reps) -> Just (length reps)
  MLitArg _ -> Just 1
  MVarArg ident -> case Map.lookup ident scope of
    Just (Just reps)
      | not (null reps) -> Just (length reps)
    _ -> Nothing

conCountErrs :: Ctx -> Scope -> String -> MstgIdent -> [MstgArg] -> String -> [LintError]
conCountErrs ctx scope path con args msg = case Map.lookup con (ctxCons ctx) of
  Just (_, Just reps) -> case mapM (argLaneMay scope) args of
    Just lanes
      | sum lanes /= length reps -> [LintError path msg]
    Just _ -> []
    Nothing
      | length args /= length reps -> [LintError path msg]
      | otherwise -> []
  _ -> []

checkCon :: Ctx -> String -> MstgIdent -> [LintError]
checkCon ctx path con = case Map.lookup con (ctxCons ctx) of
  Nothing -> [LintError path ("unknown constructor: " ++ showIdent con)]
  Just _ -> []

checkTycon :: Ctx -> String -> MstgIdent -> [LintError]
checkTycon ctx path tycon
  | tycon `Set.member` ctxTycons ctx = []
  | otherwise = [LintError path ("unknown tycon: " ++ showIdent tycon)]

-- Arguments and expressions.

lintArg :: Ctx -> Scope -> Bool -> String -> MstgArg -> [LintError]
lintArg ctx scope direct path arg = case arg of
  MVarArg ident -> checkValue ctx scope direct path ident
  MLitArg lit -> lintLit path lit

checkValue :: Ctx -> Scope -> Bool -> String -> MstgIdent -> [LintError]
checkValue ctx scope direct path ident =
  scopeErrs ++ sliceErrs
  where
    -- Locals resolve lexically. Globals are link-time references (across
    -- boot-archive modules 2,063 resolve outside the defining module), so
    -- only identity well-formedness is enforced, never resolution.
    scopeErrs
      | isLocalIdent ident =
          [LintError path ("unbound variable: " ++ showIdent ident) | Map.notMember ident scope]
      | miModule ident == Nothing =
          [LintError path ("global reference without module: " ++ showIdent ident)]
      | otherwise = []
    sliceErrs =
      [ LintError path ("managed slice live across suspending/allocating position: " ++ showIdent ident)
      | ident `Set.member` ctxSlice ctx && not direct
      ]

lintLit :: String -> MstgLit -> [LintError]
lintLit path lit = case lit of
  NumberLit typ text
    | null typ || null text -> [LintError path "number literal needs type and value"]
    | not (isDecimal text) -> [LintError path "noncanonical number literal spelling"]
    | otherwise -> []
  CharLit text
    | not (isDecimal text) -> [LintError path "noncanonical character literal spelling"]
    | otherwise -> []
  StringLit bytes
    | not (isHexEven bytes) -> [LintError path "string literal bytes must be even-length hex"]
    | otherwise -> []
  NullAddrLit -> []
  FloatBits bits
    | not (isHexN 8 bits) -> [LintError path "float bits must be 8 hex characters"]
    | otherwise -> []
  DoubleBits bits
    | not (isHexN 16 bits) -> [LintError path "double bits must be 16 hex characters"]
    | otherwise -> []
  RubbishLit reps
    | any (\(MstgRep spelling) -> null spelling) reps ->
        [LintError path "rubbish literal rep needs a spelling"]
    | otherwise -> []
  LabelLit name what
    | null name || null what -> [LintError path "label literal needs name and kind"]
    | otherwise -> []

isDecimal :: String -> Bool
isDecimal "0" = True
isDecimal ('-' : rest) = nonZeroDigits rest
isDecimal text = nonZeroDigits text

nonZeroDigits :: String -> Bool
nonZeroDigits (c : cs) = c >= '1' && c <= '9' && all (\d -> d >= '0' && d <= '9') cs
nonZeroDigits _ = False

-- B3: single-pass hex validation (linear): parity\/length and
-- character validity in one traversal instead of 'length' + 'all'.
isHexEven :: String -> Bool
isHexEven = go True
  where
    go par [] = par
    go par (c : cs)
      | isHexChar c = go (not par) cs
      | otherwise = False

isHexN :: Int -> String -> Bool
isHexN n text = go n text
  where
    go 0 [] = True
    go k (c : cs)
      | k > 0 && isHexChar c = go (k - 1) cs
      | otherwise = False
    go _ _ = False

isHexChar :: Char -> Bool
isHexChar c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

lintExpr :: Ctx -> Scope -> Bool -> String -> MstgExpr -> [LintError]
lintExpr ctx scope direct path expr = case expr of
  MApp fun args ->
    checkValue ctx scope False (path ++ ".fun") fun
      ++ concatMap (lintArg ctx scope False (path ++ ".app")) args
  MVar ident -> checkValue ctx scope direct path ident
  MLit lit -> lintLit path lit
  MCon con args ->
    checkCon ctx path con ++ countErrs ++ concatMap (lintArg ctx scope False (path ++ ".con")) args
    where
      countErrs = conCountErrs ctx scope path con args "constructor argument count disagrees with field count"
  MOp op args reps tycon ->
    opErrs ++ tyconErrs ++ primLitErrs ++ localCcallErrs ++ concatMap (lintArg ctx scope opDirect (path ++ ".op")) args
    where
      opDirect = direct && isPurePrimOp op
      -- A uniform-lane machine primop applied to two number
      -- literals of different types is ill-typed: the peephole
      -- never folds it, and the mismatch is refused here so a
      -- drifted producer cannot smuggle it to a backend.
      -- Mixed-lane primops (shifts, indexed writes) are exempt;
      -- see Note [Uniform-Lane Primop Literals (w297-g01)].
      primLitErrs = case op of
        MPrimOp name | isUniformPrimOp name -> case [typ | MLitArg (NumberLit typ _) <- args] of
          (first : rest)
            | any (/= first) rest ->
                [LintError path "primop literal operand types disagree"]
          _ -> []
        _ -> []
      -- The reserved same-module convention is validated strictly
      -- (see Note [Local Ccall Export Import (lint260)]); every other
      -- static foreign operator keeps the unchanged import rule below.
      localCcallErrs = case op of
        MForeignStatic conv safety label isFn
          | conv == localCcallConvention ->
              localCcallOpErrs ctx scope path safety label isFn args reps tycon
        _ -> []
      opErrs = case op of
        MPrimOp name | null name -> [LintError path "empty primop name"]
        MPrimCall label unit | null label || null unit -> [LintError path "primcall needs label and unit"]
        MForeignStatic _ _ label _ | null label -> [LintError path "static foreign needs label"]
        _ -> []
      tyconErrs = case (op, tycon) of
        (MPrimOp "tagToEnum#", Nothing) -> [LintError path "tagToEnum# needs result tycon"]
        (MPrimOp "tagToEnum#", Just ty) -> checkTycon ctx path ty
        (_, Just ty) -> checkTycon ctx path ty
        _ -> []
  MCase scrut binder altType alts ->
    lintExpr ctx scope False (path ++ ".scrut") scrut
      ++ altTypeErrs
      ++ headErrs
      ++ concatMap (lintAlt ctx (Map.union (scopeOfBinders [binder]) scope) (path ++ ".alt")) (zip [0 :: Int ..] alts)
    where
      -- GHC never emits an empty alternative list (nothing can match)
      -- or two alternatives with one head (the second is dead and a
      -- backend matching first would shadow the intended branch, in
      -- particular a dead-end error alternative). Both refused here,
      -- except the canonical SHOW-A1 reconstructed empty case (see
      -- Note [SHOW-A1 reconstructed empty cases (wave395)] below),
      -- whose scrutinee carries the dead-end evidence.
      headErrs =
        [ LintError path "case with no alternatives"
        | null alts && not (isReconstructedEmptyCase ctx scrut binder altType)
        ]
          ++ [LintError path "duplicate case alternative head" | hasDuplicate (map altHeadKey alts)]
      altHeadKey (MstgAlt altHead _ _) = case altHead of
        MDefaultAlt -> "default"
        MDataAlt con -> "con:" ++ showIdent con
        MLitAlt lit -> "lit:" ++ show lit
      altTypeErrs = case altType of
        MAlgAlt tycon -> checkTycon ctx path tycon
        MMultiAlt arity | arity < 0 -> [LintError path "multi alt arity must be non-negative"]
        _ -> []
  MLet rec binds body ->
    groupErrs
      ++ concatMap (lintLetBind ctx scope (path ++ ".let") rec bound) binds
      ++ lintExpr ctx (Map.union (scopeOfBinders bound) scope) direct (path ++ ".let-body") body
    where
      bound = [binder | MstgBind binder _ <- binds]
      groupErrs = lintGroupShape path rec binds
  MLetNoEscape rec binds body ->
    groupErrs
      ++ concatMap (lintLetBind ctx scope (path ++ ".lne") rec bound) binds
      ++ lintExpr ctx (Map.union (scopeOfBinders bound) scope) direct (path ++ ".lne-body") body
    where
      bound = [binder | MstgBind binder _ <- binds]
      groupErrs = lintGroupShape path rec binds
  MTick tick body ->
    [LintError path ("unknown tick: " ++ tick) | tick `notElem` knownTicks]
      ++ lintExpr ctx scope direct (path ++ ".tick") body
  MDirectCall fun args reps ->
    checkValue ctx scope False (path ++ ".direct-fun") fun
      ++ laneErrs
      ++ concatMap (lintArg ctx scope False (path ++ ".direct")) args
    where
      laneErrs =
        [ LintError path "direct call result lanes exceed target budget"
        | length reps > tpMaxUnboxedLanes (ctxProfile ctx)
        ]
  MPureRecCall fun args depth reps ->
    checkValue ctx scope False (path ++ ".rec-fun") fun
      ++ depthErrs
      ++ laneErrs
      ++ concatMap (lintArg ctx scope False (path ++ ".rec")) args
    where
      depthErrs =
        [ LintError path "PureRecCall maxDepth must satisfy 1 <= maxDepth <= 64"
        | depth < 1 || depth > maxPureRecDepth
        ]
      laneErrs =
        [ LintError path "recursive call result lanes exceed target budget"
        | length reps > tpMaxUnboxedLanes (ctxProfile ctx)
        ]
  MUnboxedReturn con args ->
    checkCon ctx path con ++ countErrs ++ laneErrs
      ++ concatMap (lintArg ctx scope False (path ++ ".unboxed")) args
    where
      countErrs = conCountErrs ctx scope path con args "unboxed return arity disagrees with constructor fields"
      laneErrs =
        [ LintError path "unboxed return lanes exceed target budget"
        | length args > tpMaxUnboxedLanes (ctxProfile ctx)
        ]
  MAllocCon _ con args ->
    checkCon ctx path con ++ countErrs ++ concatMap (lintArg ctx scope False (path ++ ".alloc")) args
    where
      countErrs = conCountErrs ctx scope path con args "constructor argument count disagrees with field count"
  MAllocSelector field con scrut ->
    checkCon ctx path con ++ fieldErrs ++ lintArg ctx scope False (path ++ ".selector") scrut
    where
      fieldErrs = case Map.lookup con (ctxCons ctx) of
        Just (_, Just reps)
          | field < 0 || field >= length reps -> [LintError path "selector field out of range"]
          | otherwise -> []
        Just (_, Nothing) -> [LintError path "selector field over unboxed-layout constructor"]
        Nothing -> []
  MSpeculativeEval budget fast fallback ->
    [LintError path "speculative evaluation budget must be non-negative" | budget < 0]
      ++ lintExpr ctx scope False (path ++ ".fast") fast
      ++ lintExpr ctx scope False (path ++ ".fallback") fallback
  MRegionVirtualCon con args ->
    checkCon ctx path con ++ countErrs ++ budgetErrs
      ++ concatMap (lintArg ctx scope direct (path ++ ".virtual")) args
    where
      countErrs = conCountErrs ctx scope path con args "virtual constructor arity disagrees with constructor fields"
      budgetErrs =
        [ LintError path "virtual constructor exceeds target field budget"
        | length args > tpVirtualConBudget (ctxProfile ctx)
        ]
  MTmcLoop hole input nil cons elemFn tailFn ->
    holeErrs ++ checkCon ctx path cons ++ twoFieldErrs
      ++ checkValue ctx scope False (path ++ ".elem") elemFn
      ++ checkValue ctx scope False (path ++ ".tail") tailFn
      ++ lintArg ctx scope False (path ++ ".input") input
      ++ lintExpr ctx scope False (path ++ ".nil") nil
    where
      holeErrs =
        [ LintError path "TMC hole binder is not fresh in scope"
        | Map.member (binderIdent hole) scope
        ]
          ++ [ LintError path "TMC hole escapes into nil branch"
             | binderIdent hole `Set.member` freeVarsExprSet nil
             ]
      twoFieldErrs = case Map.lookup cons (ctxCons ctx) of
        Just (_, Just reps)
          | length reps /= 2 -> [LintError path "TMC cons constructor must have two fields"]
        Just (_, Nothing) -> [LintError path "TMC cons constructor must not be unboxed-layout"]
        _ -> []
  MManagedSlice owner off len ->
    concatMap (lintArg ctx scope direct (path ++ ".slice")) [owner, off, len]
  MSimdCountedLoop width idx bound body ->
    widthErrs ++ lintArg ctx scope False (path ++ ".bound") bound
      ++ lintExpr ctx (Map.union (scopeOfBinders [idx]) scope) False (path ++ ".loop") body
    where
      widthErrs =
        [ LintError path "SIMD loop width must equal the target tile width"
        | width /= tpSimdTile (ctxProfile ctx)
        ]
  MMakeHaskellWeak key val fin ->
    concatMap (lintArg ctx scope False (path ++ ".weak")) (key : val : maybe [] (: []) fin)
  MChargeBytes n body ->
    [LintError path "ChargeBytes must be non-negative" | n < 0]
      ++ lintExpr ctx scope direct (path ++ ".charge") body

-- Note [SHOW-A1 reconstructed empty cases (wave395)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Wave305 refused every empty alternative list, but GHC's STG
-- optimiser erases some genuinely diverging empty cases and
-- 'StgToMstg' reconstructs them (SHOW-A1, 'emitEmptyCase'): the
-- scrutinee is the already-built saturated tail application, the
-- binder is a fresh local @$jvm_empty_case@ ('localIdent', exported
-- 'Nothing') carrying the callee's concrete result reps (@have@:
-- non-empty and @boxed@-free, the P4 conjunction), and the alt type
-- is derived from those reps in 'emptyCaseAltType' (one @lifted@
-- lane -> @poly@, one other lane -> @prim@, 2+ lanes -> @multi@).
-- The trigger fires only for a saturated call to a proven
-- dead-ending callee (P5, 'isDeadEndAppSig'), so the case diverges
-- through its scrutinee and no alternative is needed.
--
-- 'isReconstructedEmptyCase' admits exactly that conjunction, as
-- far as the module itself carries the evidence, mirroring the
-- backend's 'provenDeadEndCall' admission: intra, a top-level
-- @reentrant@ closure stamped @dead_end = Just True@ (the
-- 'deadEndFieldTop' stamp, itself only minted at saturated arity)
-- whose formals match the actuals and whose declared result reps
-- ('closureTypeReps' on the callee result type) equal the binder
-- reps. For an import, require a singleton function external with
-- a dead-end stamp and the same arity. 'StgToMstg.external' computes
-- the representation of the whole Id type. For an ordinary function
-- this is lifted, even if 'importTrigger' strips the arrows and
-- records an unboxed result on the marker. For example, the call in
-- NoFib ben-raytrace's Image module has an Int# result. The lifted
-- function representation carries no evidence about that result.
-- Preserve explicit result checks for other concrete rows.
-- The two evidence tables
-- are mutually exclusive per identity in producer output: a binding
-- resolves to a top-level binder xor an interface external, never
-- both, so an identity present in 'ctxTopBinders' and 'ctxExtById'
-- at once refuses outright -- lint never picks whichever stamp
-- accepts. Within the single table present, a missing or
-- @Just False@ @dead_end@ stamp refuses exactly like an unstamped
-- returning callee. The marker ordinal must be a producer ordinal:
-- 'emptyCaseBinderId' allocates @0, 1, ...@ through @stLocalOrd@
-- (zero is the first marker and stays admitted; negative or absent
-- ordinals refuse). A zero-argument scrutinee refuses: both
-- producer triggers require saturated arity at least one (intra
-- @ciFormals >= 1@ with P3 equality; import @idArity >= 1@ with
-- RepArity equality), and the top-level stamp mirrors that
-- restriction, so no zero-argument shape is a producer restriction
-- victim. Externals are indexed once ('ctxExtById', built with
-- 'Map.fromListWith') and probed by lookup, keeping the empty-case
-- check near-linear instead of filtering the external list per case.
-- A returning callee
-- (no @Just True@ stamp), a non-@MApp@ scrutinee, a malformed
-- marker (wrong binder identity, empty or @boxed@ reps, exported
-- flag, alt-type/rep drift) and every other empty case keep the
-- refusal. Residual: import saturation here is the stored-arity
-- equality the backend admission itself demands; an import shape
-- whose RepArity differed from the stored arity would need
-- producer-side evidence this module does not carry, and is not
-- guessed at here.
-- See Note [SHOW-A1 reconstructed empty cases (wave395)].

-- | True iff this empty-alternative case is the canonical SHOW-A1
-- reconstruction: marker binder, derived alt type, and a saturated
-- application to a proven dead-ending callee (intra or import).
isReconstructedEmptyCase :: Ctx -> MstgExpr -> MstgBinder -> MstgAltType -> Bool
isReconstructedEmptyCase ctx scrut binder altType = case scrut of
  MApp fun args
    | not (null args) -> markerOk && altOk && evidence fun args
  _ -> False
  where
    reps = binderReps binder
    markerOk = case binder of
      MstgBinder ident breps Nothing ->
        miUnit ident == Nothing
          && miModule ident == Nothing
          && miNamespace ident == "v"
          && miName ident == "$jvm_empty_case"
          && miParent ident == Nothing
          && ordinalOk (miOrdinal ident)
          && not (null breps)
          && all (\r -> not (null (repSpelling r)) && repSpelling r /= "boxed") breps
      MstgBinder _ _ (Just _) -> False
    altOk = case (reps, altType) of
      ([r], MPolyAlt) -> repSpelling r == "lifted"
      ([r], MPrimAlt pr) -> pr == r && repSpelling r /= "lifted"
      (rs, MMultiAlt arity) ->
        length rs >= 2 && arity == fromIntegral (length rs)
      _ -> False
    ordinalOk (Just k) = k >= 0
    ordinalOk Nothing = False
    -- Exactly one evidence table may carry the callee identity: the
    -- producer resolves a binding to a top-level binder xor an
    -- interface external, so presence in both tables is conflicting
    -- evidence and refuses without consulting either stamp.
    -- See Note [SHOW-A1 reconstructed empty cases (wave395)].
    evidence fun args =
      case (Map.lookup fun (ctxTopBinders ctx), Map.lookup fun (ctxExtById ctx)) of
        (Just _, Just _) -> False
        (Just rhs, Nothing) -> intraEvidence rhs args
        (Nothing, Just rows) -> importEvidence rows args
        (Nothing, Nothing) -> False
    intraEvidence (MClosure "reentrant" _ _ formals _ treps (Just True)) args =
      length args == length formals && treps == Just reps
    intraEvidence _ _ = False
    importEvidence [MstgExternal _ arity "function" details extReps (Just True)] args =
      arity == fromIntegral (length args) && extRepsOk details extReps
    importEvidence _ _ = False
    -- See Note [SHOW-A1 reconstructed empty cases (wave395)].
    extRepsOk _ Nothing = True
    extRepsOk "other" (Just [MstgRep "lifted"]) = True
    extRepsOk _ (Just ers) = ers == reps

-- | One case alternative: binder uniqueness, binder-shape agreement,
-- constructor agreement, and the right-hand side under the extended
-- scope.
lintAlt :: Ctx -> Scope -> String -> (Int, MstgAlt) -> [LintError]
lintAlt ctx scope path (idx, MstgAlt altCon binders rhs) =
  dupeErrs ++ conErrs ++ repErrs ++ litErrs ++ shapeErrs
    ++ lintExpr ctx (Map.union (scopeOfBinders binders) scope) False (path ++ show idx) rhs
  where
    bound = map binderIdent binders
    dupeErrs =
      [ LintError path ("duplicate alt binder: " ++ showIdent ident)
      | ident <- duplicates bound
      ]
    conErrs = case altCon of
      MDataAlt con -> checkCon ctx path con
      _ -> []
    -- Concatenated binder reps must equal the flattened field reps:
    -- binders may be flattened (one lane each), merged (one binder
    -- carrying a multi-lane unboxed field), or include a zero-width
    -- void binder contributing no lanes. Counting binders or
    -- requiring singleton reps refuses the merged/void shapes.
    -- See Note [Flattened vs merged constructor lanes (w305)].
    repErrs = case altCon of
      MDataAlt con -> case Map.lookup con (ctxCons ctx) of
        Just (_, Just reps)
          | concatMap binderReps binders /= reps ->
              [LintError path "alt binder reps disagree with constructor field reps"]
        _ -> []
      _ -> []
    litErrs = case altCon of
      MLitAlt lit -> lintLit path lit
      _ -> []
    -- Binder-shape agreement mirrors the evaluator ('MstgEval.matchAlts'):
    -- a DEFAULT alternative binds at most one variable (the scrutinee)
    -- and a literal alternative binds none. Wider shapes would throw at
    -- match time, so they are refused at the lint boundary instead.
    shapeErrs = case altCon of
      MDefaultAlt
        | length binders > 1 ->
            [LintError path "default alternative binds at most one variable"]
        | otherwise -> []
      MLitAlt _
        | not (null binders) ->
            [LintError path "literal alternative binds no variables"]
        | otherwise -> []
      _ -> []

lintGroupShape :: String -> Bool -> [MstgBind] -> [LintError]
lintGroupShape path rec binds
  | null binds = [LintError path "empty binding group"]
  | not rec && length binds /= 1 =
      [LintError path "nonrecursive group must have exactly one binding"]
  | otherwise = dupeErrs ++ shapeErrs
  where
    bound = [binderIdent binder | MstgBind binder _ <- binds]
    dupeErrs =
      [ LintError path ("duplicate binder in group: " ++ showIdent ident)
      | ident <- duplicates bound
      ]
    shapeErrs =
      [ LintError path "nested binder must be local"
      | any (not . isLocalIdent) bound
      ]

lintLetBind :: Ctx -> Scope -> String -> Bool -> [MstgBinder] -> MstgBind -> [LintError]
lintLetBind ctx scope path rec bound (MstgBind binder rhs) =
  lintRhs ctx rhsScope (path ++ "." ++ showIdent (binderIdent binder)) binder rhs
  where
    rhsScope = if rec then Map.union (scopeOfBinders bound) scope else scope

isPurePrimOp :: MstgOp -> Bool
isPurePrimOp (MPrimOp _) = True
isPurePrimOp _ = False

-- Note [Local Ccall Export Import (lint260)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Capture rewrites a checked same-module @foreign import ccall@ of a
-- @foreign export ccall@ (both @Ptr a -> Ptr b -> IO ()@, proved at the
-- GHC frontend from @tcFExport@'s stable identifier, never from
-- advisory facts) to @MOp (MForeignStatic "ghcjvm-local-ccall" "safe"
-- symbol True) (MVarArg stable : [addr, addr, void]) [] Nothing@. The
-- explicit first argument is the dependency edge that retains the
-- stable-export top-level binder through pruning and serialized
-- replay; the payload and the empty physical result are the original
-- import site's. Serialized replay is untrusted, so lint re-proves
-- everything it can: safe\/function shape, exactly four arguments,
-- empty physical reps, no result tycon.
--
-- The stable argument is verified against the actual top-level
-- binder table of this module: exact unit and module qualification,
-- variable namespace, no parent or ordinal, the @$fstableZC@ wrapper
-- prefix (with a non-empty suffix) the linker keys foreign exports
-- on, and a defining right-hand side that is a closure with exactly
-- two physical @lifted@ parameters -- erased (empty-rep or @void@)
-- state formals allowed in addition -- plus, when its result reps
-- are known, an empty or unit-shaped physical result, so a
-- constructor, selector, thunk, one-argument or name-only forgery
-- bound under a stable-looking name is refused. The label is an
-- opaque C symbol:
-- lint never derives it from (or checks it against) the wrapper name
-- suffix, so any C alias spelling is legal and the symbol-to-stable
-- correspondence remains capture's typed link, never a guess here.
--
-- Payload and state arguments resolve through the lexical scope at
-- the site only: each @addr@ argument must be exactly the enclosing
-- binder with reps @[addr]@, and the state argument must be the
-- exact @void#@ identity @ghc-internal\/GHC.Internal.Prim@ (the only
-- form the production lowerer admits), or an enclosing binder with
-- empty reps that does not claim the @void#@ name. A same-identity
-- binder declared
-- in an unrelated scope (even one carrying @[addr]@) is not the
-- binder the use refers to and never admits the site. Slice
-- confinement and join-point escape of every argument keep flowing
-- through the ordinary @lintArg@ and join-point checks (a foreign
-- operator is not a pure primop, so its arguments are never direct
-- positions).
--
-- Reusing one export is legal: two call sites may name the same
-- label and the same stable wrapper (inlining or repeated calls).
-- Only a conflicting mapping refuses module-wide: one label bound to
-- two different wrappers, or one wrapper bound to two different
-- labels. A site whose stable reference is captured by an enclosing
-- nested binder likewise refuses. Ordinary static foreign imports
-- (@ccall@, @capi@, ...) keep the unchanged label-only rule: this
-- reserved convention string alone opts into the strict shape. Lint
-- cannot prove the GHC signature (advisory facts are never trusted);
-- capture owns it, and a forged operator that satisfies every
-- structural clause below still needs capture's typed link to exist.
-- See Note [Local Ccall Export Import (lint260)] at 'localCcallOpErrs'.

-- | The reserved convention string for checked same-module export
-- imports. See Note [Local Ccall Export Import (lint260)].
localCcallConvention :: String
localCcallConvention = "ghcjvm-local-ccall"

-- | Strict per-site shape of one @ghcjvm-local-ccall@ operator.
-- See Note [Local Ccall Export Import (lint260)].
localCcallOpErrs :: Ctx -> Scope -> String -> String -> String -> Bool -> [MstgArg] -> [MstgRep] -> Maybe MstgIdent -> [LintError]
localCcallOpErrs ctx scope path safety _label isFn args reps tycon =
  safetyErrs ++ fnErrs ++ countErrs ++ repErrs ++ tyconErrsL ++ argErrsL
  where
    safetyErrs =
      [LintError path "local ccall export import requires safe" | safety /= "safe"]
    fnErrs =
      [LintError path "local ccall export import requires a function" | not isFn]
    countErrs =
      [LintError path "local ccall export import needs stable, two addr and void state arguments" | length args /= 4]
    repErrs =
      [LintError path "local ccall export import physical reps must be empty" | not (null reps)]
    tyconErrsL =
      [LintError path "local ccall export import needs no result tycon" | isJustMay tycon]
    argErrsL = case args of
      [stableArg, addrArg1, addrArg2, voidArg] ->
        stableArgErrs stableArg ++ addrArgErrs addrArg1 ++ addrArgErrs addrArg2 ++ voidArgErrs voidArg
      _ -> []
    stableArgErrs arg = case arg of
      MLitArg _ -> [LintError path "local ccall stable export argument must be a variable reference"]
      MVarArg sid -> stableIdErrs sid
    addrArgErrs arg = case arg of
      MLitArg _ -> [LintError path "local ccall addr argument must be a variable reference"]
      MVarArg aid
        | Map.lookup aid scope == Just (Just [MstgRep "addr"]) -> []
        | otherwise ->
            [LintError path ("local ccall addr argument must carry addr reps: " ++ showIdent aid)]
    voidArgErrs arg = case arg of
      MLitArg _ -> [LintError path "local ccall state argument must be a variable reference"]
      MVarArg vid
        | isVoidStateIdent vid -> []
        -- A @void#@-named identity that is not the exact pinned token
        -- is a forgery claim, never a lexical state binder: it must
        -- not fall back through the empty-reps local path below.
        | miName vid == "void#" -> voidErr vid
        | Map.lookup vid scope == Just (Just []) -> []
        | otherwise -> voidErr vid
    voidErr vid =
      [LintError path ("local ccall state argument must be void or carry empty reps: " ++ showIdent vid)]
    stableIdErrs sid = moduleErrs ++ boundErrs ++ fnErrsS ++ shapeErrsL
      where
        sameModuleTop =
          miUnit sid == Just (ctxUnit ctx)
            && miModule sid == Just (ctxModule ctx)
            && miNamespace sid == "v"
            && miParent sid == Nothing
            && miOrdinal sid == Nothing
        moduleErrs =
          [ LintError path ("local ccall stable export must be a top-level binder of this module: " ++ showIdent sid)
          | not sameModuleTop
          ]
        boundErrs =
          [ LintError path ("local ccall stable export binder is not defined in this module: " ++ showIdent sid)
          | sameModuleTop
          , Map.notMember sid (ctxTopBinders ctx)
          ]
        fnErrsS = case Map.lookup sid (ctxTopBinders ctx) of
          Just (MClosure _ _ _ fnArgs _ fnTypeReps _) ->
            [err | sameModuleTop, err <- stableShapeErrs sid fnArgs fnTypeReps]
          Just _ ->
            [ LintError path ("local ccall stable export binder is not a top-level function: " ++ showIdent sid)
            | sameModuleTop
            ]
          Nothing -> []
        shapeErrsL =
          [ LintError path ("local ccall stable export name lacks the $fstableZC wrapper prefix: " ++ showIdent sid)
          | not ("$fstableZC" `isPrefixOf` miName sid) || miName sid == "$fstableZC"
          ]

isJustMay :: Maybe a -> Bool
isJustMay (Just _) = True
isJustMay Nothing = False

-- | The erased formal reps of a binder: no reps, or the single
-- @void@ rep. Erased formals occupy no physical lane (see
-- 'planBinderReps' in the production lowerer).
isErasedBinder :: MstgBinder -> Bool
isErasedBinder binder =
  binderReps binder == [] || binderReps binder == [MstgRep "void"]

-- | The physical (non-erased) argument reps of the stable wrapper,
-- in formal order. See Note [Local Ccall Export Import (lint260)].
physicalArgReps :: [MstgBinder] -> [MstgRep]
physicalArgReps binders =
  concatMap binderReps [binder | binder <- binders, not (isErasedBinder binder)]

-- | The physical result reps when the closure's @type_reps@ are
-- known: the declared reps with every @void@ rep dropped. See Note
-- [Local Ccall Export Import (lint260)].
physicalResultReps :: Maybe [MstgRep] -> Maybe [MstgRep]
physicalResultReps = fmap (filter (/= MstgRep "void"))

-- | Shape of the stable-export wrapper closure: exactly two
-- physical @lifted@ parameters (the two @Ptr@ formals), with erased
-- state formals allowed in addition, and -- when the result reps
-- are known -- an empty or single-@lifted@ (unit-shaped) physical
-- result. Unknown (@Nothing@) result reps are not guessed: capture
-- owns the source-type proof this IR shape cannot supply. See Note
-- [Local Ccall Export Import (lint260)].
stableShapeErrs :: MstgIdent -> [MstgBinder] -> Maybe [MstgRep] -> [LintError]
stableShapeErrs sid fnArgs fnTypeReps = argErrs ++ resultErrs
  where
    argErrs =
      [ LintError "local-ccall" ("local ccall stable export binder must have exactly two lifted parameters: "
          ++ showIdent sid ++ " (physical reps " ++ show physical ++ ")")
      | physical /= [MstgRep "lifted", MstgRep "lifted"]
      ]
    physical = physicalArgReps fnArgs
    resultErrs = case physicalResultReps fnTypeReps of
      Just phys
        | phys == [] || phys == [MstgRep "lifted"] -> []
        | otherwise ->
            [ LintError "local-ccall" ("local ccall stable export binder result reps must be empty or unit-shaped: "
                ++ showIdent sid ++ " (physical result reps " ++ show phys ++ ")") ]
      Nothing -> []

-- | The @void#@ state token exactly as the production lowerer
-- admits it (@voidTokens@ in @JvmProductionLower@; the pinned
-- ffi256 corpus external @ghc-internal\/GHC.Internal.Prim\/v\/void#@):
-- unit @ghc-internal@, module @GHC.Internal.Prim@, variable
-- namespace, no parent, no ordinal. Any other unit or module --
-- including the legacy @base\/GHC.Prim@ spelling the lowerer
-- refuses -- is a forgery and refused by 'localCcallOpErrs'; a
-- local binder carrying empty reps is admitted separately there
-- only when it does not claim the @void#@ name. See Note
-- [Local Ccall Export Import (lint260)].
voidStateIdent :: MstgIdent
voidStateIdent =
  MstgIdent (Just "ghc-internal") (Just "GHC.Internal.Prim") "v" "void#" Nothing Nothing

isVoidStateIdent :: MstgIdent -> Bool
isVoidStateIdent vid = vid == voidStateIdent

-- | Module-wide label\/wrapper agreement and shadowing for
-- @ghcjvm-local-ccall@ sites. Repeating the identical
-- @(label, wrapper)@ pair is a legal second use of one export; only
-- a conflicting mapping (one label to two wrappers, or one wrapper
-- to two labels) or a stable reference captured by a nested binder
-- refuses. See Note [Local Ccall Export Import (lint260)].
localCcallModuleErrors :: MstgModule -> [LintError]
localCcallModuleErrors mm = labelErrs ++ stableErrsL ++ shadowErrsL
  where
    ops = collectLocalCcallOps mm
    pairs = [(label, sid) | (label, Just sid, _) <- ops]
    byLabel = strictLeft insertLabel Map.empty pairs
    byStable = strictLeft insertStable Map.empty pairs
    insertLabel acc (label, sid) =
      Map.insertWith Set.union label (Set.singleton sid) acc
    insertStable acc (label, sid) =
      Map.insertWith Set.union sid (Set.singleton label) acc
    labelErrs =
      [ LintError "local-ccall" ("conflicting local ccall export label mapping: " ++ label ++ " -> " ++ showIdent first ++ " vs " ++ showIdent second)
      | (label, sids) <- Map.toList byLabel
      , (first : second : _) <- [Set.toList sids]
      ]
    stableErrsL =
      [ LintError "local-ccall" ("conflicting local ccall stable export mapping: " ++ showIdent sid ++ " -> " ++ first ++ " vs " ++ second)
      | (sid, labels) <- Map.toList byStable
      , (first : second : _) <- [Set.toList labels]
      ]
    shadowErrsL =
      [ LintError "local-ccall" ("local ccall stable export shadowed by nested binder: " ++ showIdent sid)
      | (_, Just sid, True) <- ops
      ]

-- | Every @ghcjvm-local-ccall@ site in the module as
-- @(symbol, stable reference if the first argument is a variable,
-- shadowed by an enclosing nested binder)@.
collectLocalCcallOps :: MstgModule -> [(String, Maybe MstgIdent, Bool)]
collectLocalCcallOps mm = concatMap itemE (mstgItems mm)
  where
    itemE (MBindGroup _ binds) = concatMap (bindE Set.empty) binds
    itemE (MStringItem _ _) = []
    bindE nested (MstgBind _ rhs) = rhsE nested rhs
    rhsE nested rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        exprE (nested `Set.union` Set.fromList (map binderIdent args)) body
      MThunk body -> exprE nested body
      MSingleEntry body -> exprE nested body
      MConRhs _ _ _ _ -> []
      MSelector _ _ _ -> []
    exprE nested expr = case expr of
      MOp op args _ _ -> siteE nested op args
      MCase scrut binder _ alts ->
        exprE nested scrut
          ++ concatMap (altE (Set.insert (binderIdent binder) nested)) alts
      MLet rec binds body -> letE nested rec binds body
      MLetNoEscape rec binds body -> letE nested rec binds body
      MTick _ body -> exprE nested body
      MSpeculativeEval _ fast fallback -> exprE nested fast ++ exprE nested fallback
      MTmcLoop hole _ nil _ _ _ -> exprE (Set.insert (binderIdent hole) nested) nil
      MSimdCountedLoop _ idx _ body -> exprE (Set.insert (binderIdent idx) nested) body
      MChargeBytes _ body -> exprE nested body
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MDirectCall _ _ _ -> []
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MRegionVirtualCon _ _ -> []
      MManagedSlice _ _ _ -> []
      MMakeHaskellWeak _ _ _ -> []
    siteE nested op args = case op of
      MForeignStatic conv _ label _
        | conv == localCcallConvention ->
            let ref = stableRefOf args
             in [(label, ref, isShadowedRef nested ref)]
      _ -> []
    stableRefOf (MVarArg sid : _) = Just sid
    stableRefOf _ = Nothing
    isShadowedRef nested (Just sid) = sid `Set.member` nested
    isShadowedRef _ Nothing = False
    altE nested (MstgAlt _ binders rhs) =
      exprE (nested `Set.union` Set.fromList (map binderIdent binders)) rhs
    letE nested rec binds body =
      let bound = Set.fromList [binderIdent binder | MstgBind binder _ <- binds]
          bodyNested = nested `Set.union` bound
          rhsNested = if rec then bodyNested else nested
       in concatMap (bindE rhsNested) binds ++ exprE bodyNested body

-- Malformed binder inputs: shadowing and representation drift.
--
-- A nested binder reusing an enclosing binder's exact identity
-- (namespace, name and ordinal) is malformed: scopes are identity-keyed
-- sets, so the inner binding would capture uses meant for the outer
-- one and every backend keying locals by identity would refuse the
-- duplicate. Fresh shadowing uses a fresh ordinal (a different
-- identity) and stays legal. One identity carrying two different
-- non-empty representation declarations is likewise malformed: the
-- lane assignment is undefined and optimizer tables built with
-- 'Map.fromList' would silently keep one of them. Both families fail
-- closed: 'lintErrors' reports every site and 'runMstgPipeline'
-- rejects the module, while the general passes return such modules
-- unchanged.
hasBinderShadowing :: MstgModule -> Bool
hasBinderShadowing mm = not (null (shadowErrors mm))

hasRepDrift :: MstgModule -> Bool
hasRepDrift mm = not (null (repDriftErrors mm))

malformedBinderInput :: MstgModule -> Bool
malformedBinderInput mm = hasBinderShadowing mm || hasRepDrift mm

-- | Every nested binder whose exact identity is already in scope.
shadowErrors :: MstgModule -> [LintError]
shadowErrors mm = concatMap (shadowItem topScope) (mstgItems mm)
  where
    topScope =
      Set.fromList
        ( [binderIdent binder | item <- mstgItems mm, binder <- boundBindersItem item]
            ++ [ident | MstgExternal ident _ _ _ _ _ <- mstgExternals mm]
        )
    shadowItem scope item = case item of
      MBindGroup rec binds -> shadowBinds scope rec binds
      MStringItem _ _ -> []
    shadowBinds scope rec binds =
      let bound = [binderIdent binder | MstgBind binder _ <- binds]
          rhsScope = if rec then scope `Set.union` Set.fromList bound else scope
       in concatMap (shadowBind rhsScope) binds
    shadowBind scope (MstgBind _ rhs) = shadowRhs scope rhs
    shadowRhs scope rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        let (errs, scope2) = introduce scope "closure-arg" args
         in errs ++ shadowExpr scope2 body
      MThunk body -> shadowExpr scope body
      MSingleEntry body -> shadowExpr scope body
      MConRhs _ _ _ _ -> []
      MSelector _ _ _ -> []
    shadowExpr scope expr = case expr of
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MCase scrut binder _ alts ->
        shadowExpr scope scrut ++ shadowAlts scope binder alts
      MLet rec binds body -> shadowLet scope rec binds body ".let"
      MLetNoEscape rec binds body -> shadowLet scope rec binds body ".lne"
      MTick _ body -> shadowExpr scope body
      MDirectCall _ _ _ -> []
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MSpeculativeEval _ fast fallback ->
        shadowExpr scope fast ++ shadowExpr scope fallback
      MRegionVirtualCon _ _ -> []
      MTmcLoop hole _ nil _ _ _ ->
        shadowOne scope "tmc-hole" hole ++ shadowExpr (Set.insert (binderIdent hole) scope) nil
      MManagedSlice _ _ _ -> []
      MSimdCountedLoop _ idx _ body ->
        shadowOne scope "simd-idx" idx ++ shadowExpr (Set.insert (binderIdent idx) scope) body
      MMakeHaskellWeak _ _ _ -> []
      MChargeBytes _ body -> shadowExpr scope body
    shadowAlts scope binder alts =
      let caseErrs = shadowOne scope "case-binder" binder
          scope2 = Set.insert (binderIdent binder) scope
       in caseErrs ++ concatMap (shadowAlt scope2) alts
    shadowAlt scope (MstgAlt _ binders rhs) =
      let (errs, scope2) = introduce scope "alt-binder" binders
       in errs ++ shadowExpr scope2 rhs
    shadowLet scope rec binds body tag =
      let bound = [binderIdent binder | MstgBind binder _ <- binds]
          rhsScope = if rec then scope `Set.union` Set.fromList bound else scope
          bindErrs = concatMap (shadowBind rhsScope) binds
          (dupErrs, scope2) = introduce scope tag [binder | MstgBind binder _ <- binds]
       in bindErrs ++ dupErrs ++ shadowExpr scope2 body
    introduce scope tag binders =
      strictLeft step ([], scope) binders
      where
        step (errs, sc) binder
          | binderIdent binder `Set.member` sc =
              (errs ++ [LintError tag ("binder shadows enclosing binder: " ++ showIdent (binderIdent binder))], Set.insert (binderIdent binder) sc)
          | otherwise = (errs, Set.insert (binderIdent binder) sc)
    shadowOne scope tag binder
      | binderIdent binder `Set.member` scope =
          [LintError tag ("binder shadows enclosing binder: " ++ showIdent (binderIdent binder))]
      | otherwise = []

-- | Every identity declared with two different non-empty
-- representation lists. Empty declarations carry no lane information
-- and never disagree; two concrete declarations must coincide.
repDriftErrors :: MstgModule -> [LintError]
repDriftErrors mm = case drifted of
  [] -> []
  bad ->
    [ LintError "module" ("binder rep drift: " ++ showIdent ident)
    | ident <- bad
    ]
  where
    pairs = collectRepPairs mm
    table = strictLeft insertRep Map.empty pairs
    insertRep acc (ident, reps)
      | null reps = acc
      | otherwise = Map.insertWith combine ident [reps] acc
      where
        combine new old = new ++ old
    drifted =
      [ ident
      | (ident, repLists) <- Map.toList table
      , case repLists of
          [] -> False
          (first : rest) -> any (/= first) rest
      ]

-- | Every binder/reps declaration in the module: top-level, nested,
-- closure parameters, case binders, alternative binders, TMC holes
-- and SIMD indices.
collectRepPairs :: MstgModule -> [(MstgIdent, [MstgRep])]
collectRepPairs mm = concatMap itemPairs (mstgItems mm)
  where
    itemPairs item = case item of
      MBindGroup _ binds -> concatMap bindPairs binds
      MStringItem binder _ -> [(binderIdent binder, binderReps binder)]
    bindPairs (MstgBind binder rhs) = (binderIdent binder, binderReps binder) : rhsPairs rhs
    rhsPairs rhs = case rhs of
      MClosure _ _ _ args body _ _ ->
        [(binderIdent p, binderReps p) | p <- args] ++ exprPairs body
      MThunk body -> exprPairs body
      MSingleEntry body -> exprPairs body
      MConRhs _ _ _ _ -> []
      MSelector _ _ _ -> []
    exprPairs expr = case expr of
      MApp _ _ -> []
      MVar _ -> []
      MLit _ -> []
      MCon _ _ -> []
      MOp _ _ _ _ -> []
      MCase _ binder _ alts ->
        (binderIdent binder, binderReps binder) : concatMap altPairs alts
      MLet _ binds body -> concatMap bindPairs binds ++ exprPairs body
      MLetNoEscape _ binds body -> concatMap bindPairs binds ++ exprPairs body
      MTick _ body -> exprPairs body
      MDirectCall _ _ _ -> []
      MPureRecCall _ _ _ _ -> []
      MUnboxedReturn _ _ -> []
      MAllocCon _ _ _ -> []
      MAllocSelector _ _ _ -> []
      MSpeculativeEval _ fast fallback -> exprPairs fast ++ exprPairs fallback
      MRegionVirtualCon _ _ -> []
      MTmcLoop hole _ nil _ _ _ ->
        (binderIdent hole, binderReps hole) : exprPairs nil
      MManagedSlice _ _ _ -> []
      MSimdCountedLoop _ idx _ body ->
        (binderIdent idx, binderReps idx) : exprPairs body
      MMakeHaskellWeak _ _ _ -> []
      MChargeBytes _ body -> exprPairs body
    altPairs (MstgAlt _ binders rhs) =
      [(binderIdent b, binderReps b) | b <- binders] ++ exprPairs rhs

-- Note [Join-Point Preservation]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A join point is a control label, never a first-order value (see
-- Note [Lambda lifting skips join-point captures] in 'MstgOptGeneral'):
-- it is bound by an @MLetNoEscape@ group with a @"jumped-to"@
-- closure right-hand side and invoked only by jumping to it. The
-- preservation check classifies exactly those binders (top-level
-- @"jumped-to"@ closures and non-join @MLetNoEscape@ binds are not
-- join points) and refuses every use that treats the label as data:
--
-- * a join point passed as a value argument (constructor field,
--   primop operand, call argument, selector or slice scrutinee);
-- * a parameterized join point used bare as a value;
-- * a jump (@MApp@\/@MDirectCall@\/@MPureRecCall@) whose argument
--   count disagrees with the join point's parameter count.
--
-- Saturated jumps and nullary bare jumps stay legal, as do captures
-- by still-local closures (their declared free lists are not uses).
-- Shadowing binders hide the join identity. Optimizer passes that
-- remove bindings (notably CSE) must therefore never merge, drop, or
-- rebind a join point: every violation fails closed here.
joinPointErrors :: MstgModule -> [LintError]
joinPointErrors mm = concatMap itemE (mstgItems mm)
  where
    itemE (MBindGroup _ binds) = concatMap (bindE Map.empty Set.empty) binds
    itemE (MStringItem _ _) = []
    bindE joins blocked (MstgBind _ rhs) = rhsE joins blocked rhs
    rhsE joins blocked rhs = case rhs of
      MClosure _ _ _ args body _ _ -> exprE joins (hide joins blocked (map binderIdent args)) body
      MThunk body -> exprE joins blocked body
      MSingleEntry body -> exprE joins blocked body
      MConRhs _ _ args _ -> concatMap (argE joins blocked) args
      MSelector _ _ scrut -> argE joins blocked scrut
    hide joins blocked ids = blocked `Set.union` Set.fromList [i | i <- ids, Map.member i joins]
    isJoin joins blocked v = v `Set.notMember` blocked && Map.member v joins
    argE joins blocked (MVarArg v) =
      [LintError "join-point" ("join point escapes as value: " ++ showIdent v) | isJoin joins blocked v]
    argE _ _ (MLitArg _) = []
    jumpE joins blocked fun args
      | isJoin joins blocked fun =
          (case Map.lookup fun joins of
             Just arity -> [LintError "join-point" ("join point jump arity disagrees: " ++ showIdent fun) | length args /= arity]
             Nothing -> [])
            ++ concatMap (argE joins blocked) args
      | otherwise = concatMap (argE joins blocked) args
    exprE joins blocked expr = case expr of
      MApp fun args -> jumpE joins blocked fun args
      MVar v ->
        [ LintError "join-point" ("join point with parameters used as value: " ++ showIdent v)
        | isJoin joins blocked v
        , maybe False (> 0) (Map.lookup v joins)
        ]
      MLit _ -> []
      MCon _ args -> concatMap (argE joins blocked) args
      MOp _ args _ _ -> concatMap (argE joins blocked) args
      MCase scrut binder _ alts ->
        exprE joins blocked scrut ++ concatMap (altE joins (hide joins blocked [binderIdent binder])) alts
      MLet rec binds body -> letE False rec binds body
      MLetNoEscape rec binds body -> letE True rec binds body
      MTick _ body -> exprE joins blocked body
      MDirectCall fun args _ -> jumpE joins blocked fun args
      MPureRecCall fun args _ _ -> jumpE joins blocked fun args
      MUnboxedReturn _ args -> concatMap (argE joins blocked) args
      MAllocCon _ _ args -> concatMap (argE joins blocked) args
      MAllocSelector _ _ scrut -> argE joins blocked scrut
      MSpeculativeEval _ fast fallback -> exprE joins blocked fast ++ exprE joins blocked fallback
      MRegionVirtualCon _ args -> concatMap (argE joins blocked) args
      MTmcLoop hole input nil _ elemFn tailFn ->
        argE joins blocked input ++ exprE joins (hide joins blocked [binderIdent hole]) nil
          ++ [LintError "join-point" ("join point escapes as TMC step function: " ++ showIdent elemFn) | isJoin joins blocked elemFn]
          ++ [LintError "join-point" ("join point escapes as TMC step function: " ++ showIdent tailFn) | isJoin joins blocked tailFn]
      MManagedSlice a b c -> concatMap (argE joins blocked) [a, b, c]
      MSimdCountedLoop _ idx bound body ->
        argE joins blocked bound ++ exprE joins (hide joins blocked [binderIdent idx]) body
      MMakeHaskellWeak key val fin -> concatMap (argE joins blocked) (key : val : maybe [] (: []) fin)
      MChargeBytes _ body -> exprE joins blocked body
      where
        altE joins2 blocked2 (MstgAlt _ binders rhs) =
          exprE joins2 (hide joins2 blocked2 (map binderIdent binders)) rhs
        letE isLNE rec binds body =
          let bound = [binderIdent binder | MstgBind binder _ <- binds]
              newJoins =
                Map.fromList
                  [ (binderIdent binder, length args)
                  | MstgBind binder (MClosure "jumped-to" _ _ args _ _ _) <- binds
                  ]
              joinsBody = if isLNE then Map.union joins newJoins else joins
              joinsRhs = if rec then joinsBody else joins
              blockedBody = hide joins blocked bound
           in concatMap (bindE joinsRhs blocked) binds ++ exprE joinsBody blockedBody body
