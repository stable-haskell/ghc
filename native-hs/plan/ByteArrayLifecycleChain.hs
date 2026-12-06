-- SPDX-License-Identifier: Apache-2.0
-- Copyright (c) 2026 Moritz Angermann, zw3rk pte. ltd.
-- | Native admission plus typed emission contract for the pinned-lifecycle
-- state-threaded primop case chain.
--
-- Caller prerequisites: the pinned JSTG document has passed canonical JSON,
-- schema/header/semantic validation and input resource bounds. This is a
-- worker-shape gate over the decoded typed document, not another document
-- validator. Nothing here executes a program.
--
-- Pinned source facts (retained canonical document
-- @PinnedLifecycle.jstg.json@,
-- SHA256 @f73d69386ab880775fc216bae7b60745133b3cb4c7828e3f6e875cd5ae64d495@,
-- pinned GHC 9.14 -O0): the @PinnedLifecycle.entry@ worker body is a LINEAR
-- chain of single-alternative primop @case@s, one per level, where each
-- alternative right-hand side is the next level (or the terminal
-- expression). Levels 1-31 thread state through unboxed-tuple @case@s
-- (@MkSolo#@ binds the produced value, @(##)@ binds state only); levels
-- 32-46 are pure primitive-typed @default@ cases whose value rides the case
-- binder. The terminal is the @let-no-escape $j@ fingerprint join, which
-- stays a refused milestone-2 boundary (see 'classifyLifecycleTerminal').
--
-- Against that pinned shape this module proves, per level, in the actual
-- native admission path ('classifyLifecycleChain'):
--
-- * the scrutinee is a direct @PrimOp@ whose name keys the closed
--   12-row signature table ('primSigOf'); the name is only a key, never
--   an unchecked dispatcher: every row fixes argument count and shape,
--   result representations, alternative class and emission, and any
--   deviation -- foreign primop, primcall, wrong arity, wrong literal
--   type, wrong state token, wrong result reps -- refuses naming level;
-- * constructor alternatives are FULL builtin identities
--   ('soloConIdent', 'unitConIdent' with pinned unit, module, namespace
--   and entity): a foreign same-name constructor refuses even when its
--   short name matches; the alternative layout (alt-type arity,
--   constructor choice, binder count and binder reps) must agree with
--   the row, and the case binder reps must equal the scrutinee result
--   reps. 'ChainLevel.clAlt' is therefore a PROVED fact consumed
--   downstream, not an ignored label.
--
-- Scope threading of operand variables stays with the existing producer
-- scope machinery (the downstream replay extends scope exactly as the
-- single-level path does); this module checks operand SHAPE classes only
-- (variable vs literal, literal type tag, exact state-token identity).
-- Literal VALUES are program data and never pinned here.
--
-- Typed native emission ('lifecycleEmission'): each verified row carries
-- its emission class. The two word operations reuse existing native
-- operand-fragment semantics with no new emitter: @word8ToWord#@ is the
-- @word8@-to-@word@ zero-extension with mask 255 of
-- @native-hs/plan/SizedWordCast.hs@ (@CastRow
-- @"word8ToWord#"@, @OLdcLong 255@/@OLAnd@ fragment), and @word2Int#@ is
-- identity bits (the @Word2Int@ lane, @projectWord2IntPlan@).
-- @newAlignedPinnedByteArray#@ names the charged guest-accounting wrapper
-- @ghcjvm.rts.AllocationCharge.newAlignedPinnedByteArrayCharged(Fiber,long,long)@
-- (descriptor @(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/ByteArray;@): Fiber is the
-- implicit slot-1 receiver, source VOID state is erased, and the wrapper
-- allocates THEN debits once after success (no charge-before-failure, no new
-- quota semantics). @touch#@ names the RTS fence helper
-- @ghcjvm.rts.Thunk.touch(Object)@ (descriptor @(Ljava/lang/Object;)V@),
-- which runs @Reference.reachabilityFence@ inside the RTS package so
-- generated code never names @java.lang.ref.Reference@ under the Loader
-- allowlist. Mutable @readWord8Array#@ reuses the same existing storage API
-- triple (@ByteArrayOps.indexWord8@); remaining copy/freeze/resize/sizeof
-- triples preserve existing runtime behavior. All heap/fence levels stay
-- BLOCKED ('levelBlocked') until Root admits the specified mechanical
-- writer extension: no Java semantic lowering is invented or assumed
-- here. No new IR, ABI, carrier or runtime behavior.
--
-- Integration seam (Root-owned; this module is only called, never wired,
-- from here): @ModuleProduce.skeletonPlacement@ gains one special-family
-- branch that reserves blocks for a worker admitted here, exactly like
-- the existing @lexicalShape@/algebraic branches; the branch replays each
-- level through the existing per-scrutinee checks and scope extension in
-- source order (consuming 'clSig'/'clAlt', never re-deriving them) and
-- attaches the 'LevelEmission' steps for the mechanical consumer. On
-- family refusal @skeletonPlacement@ keeps the existing behavior
-- (including the @nested case is outside the producer scope@ refusal)
-- unchanged. The exact proposed patch lives outside Git for Root review;
-- shared @ModuleProduce@/@ModuleRequest@/wiring stay Root sole-owner.
module ByteArrayLifecycleChain
  ( maxChainLevels
  , admittedChainPrimops
  , ChainAlt (..)
  , ArgShape (..)
  , StateToken (..)
  , HeapCall (..)
  , WordFragment (..)
  , LevelEmission (..)
  , PrimSig (..)
  , primSigOf
  , ChainLevel (..)
  , classifyLifecycleChain
  , lifecycleChainShape
  , soloConIdent
  , unitConIdent
  , voidTokenIdent
  , realWorldTokenIdent
  , lifecycleWordFragment
  , lifecycleEmission
  , levelBlocked
  , chainHeapCalls
  , TerminalHold (..)
  , classifyLifecycleTerminal
  ) where

import Jstg.Ast
import Control.Monad (unless)
import qualified Data.Map.Strict as Map

-- Note [B3 Lifecycle Single-Pass]
-- Single-pass lifecycle chain classification and lowering.
--
-- 'primSigOf' used to rebuild the @(name, row)@ association list on every
-- chain level and scan it linearly; 'primSigMap' builds the keyed 'Map'
-- once. 'checkArgs' paired shapes positionally through an intermediate
-- 'zip' list on top of two 'length' passes; the pairwise walk below
-- carries no intermediate list (the two 'length' calls stay: the refusal
-- names both arities). In 'ByteArrayLifecycleEmit', scope threading used
-- an association list scanned per operand ('O(levels)' per chain, i.e.
-- quadratic in chain length); 'Scope' is a 'Map' keyed by 'show', which is
-- injective on the full binder identities carried here, and newest binding
-- wins on both sides exactly as the old cons-plus-'lookup' did. The
-- fingerprint primop set and the admitted runtime triples are 'Set's
-- instead of per-level/per-call 'elem' scans. Code assembles with one
-- 'concat' traversal; straight-line recursion tails stay right-nested
-- (already linear). No new IR or runtime behavior; every refusal is
-- byte-identical to the old traversal's.

-- | Longest linear chain admitted. The retained worker threads 46 levels;
-- the bound is slack for that shape while refusing absurd inputs with a
-- named diagnostic instead of looping. Decoded documents are already
-- resource-bounded upstream, so this is a shape bound, not a validator.
-- A chain of exactly 'maxChainLevels' levels is admitted (its terminal is
-- examined at depth @maxChainLevels + 1@); a 129-level chain refuses.
maxChainLevels :: Int
maxChainLevels = 128

-- | Pinned unit/module facts from the retained document's constructor and
-- externals tables (all @ghc-internal@): unboxed-tuple constructors live
-- in @GHC.Internal.Types@, state tokens in @GHC.Internal.Prim@.
pinUnit, pinConModule, pinPrimModule :: String
pinUnit = "ghc-internal"
pinConModule = "GHC.Internal.Types"
pinPrimModule = "GHC.Internal.Prim"

-- | Exact full identity of the pinned @MkSolo#@ constructor: entity,
-- unit, module, namespace, name, and the ABSENT ord/parent the retained
-- document decodes to. Full equality (not the short name) admits.
soloConIdent :: AstIdent
soloConIdent =
  AstIdent ConstructorEntity (Just pinUnit) (Just pinConModule) "d" "MkSolo#" Nothing Nothing

-- | Exact full identity of the pinned @(##)@ constructor, same proof rule.
unitConIdent :: AstIdent
unitConIdent =
  AstIdent ConstructorEntity (Just pinUnit) (Just pinConModule) "d" "(##)" Nothing Nothing

-- | Exact full identity of the erased state token @void#@: a global
-- (ord-less) value binding in @GHC.Internal.Prim@.
voidTokenIdent :: AstIdent
voidTokenIdent =
  AstIdent BindingEntity (Just pinUnit) (Just pinPrimModule) "v" "void#" Nothing Nothing

-- | Exact full identity of the fresh state token @realWorld#@, admitted
-- only in the allocating @newAlignedPinnedByteArray#@ position.
realWorldTokenIdent :: AstIdent
realWorldTokenIdent =
  AstIdent BindingEntity (Just pinUnit) (Just pinPrimModule) "v" "realWorld#" Nothing Nothing

-- | The alternative kind of one chain level: @MkSolo#@ binds the produced
-- value (state is VOID-erased), @(##)@ binds state only, and @default@
-- carries a pure value level through its case binder. Classification
-- PROVES this against the row; downstream replay consumes it.
data ChainAlt = AltSolo | AltUnit | AltDefault
  deriving (Eq, Show)

-- | Which state token a state position admits.
data StateToken = VoidToken | RealWorldToken
  deriving (Eq, Show)

-- | Admitted operand shape classes. Variables other than the state token
-- check shape only (scope threading replays downstream); literals check
-- their type tag only (values are program data); the state token checks
-- the exact full identity. 'ArgStateAny' admits either pinned identity
-- ('void#' or 'realWorld#'): the retained worker allocates twice, at level
-- 1 with 'realWorld#' and at level 10 with the threaded 'void#' token.
data ArgShape
  = ArgVar
  | ArgState StateToken
  | ArgStateAny
  | ArgIntLit
  | ArgWord8Lit
  deriving (Eq, Show)

-- | One exact mechanical runtime call triple: owner, method name and JVM
-- descriptor of an existing @ghcjvm.rts.ByteArrayOps@ method. Quoted, not
-- invoked: emission stays blocked until Root admits the writer extension.
data HeapCall = HeapCall
  { hcOwner :: String
  , hcName :: String
  , hcDesc :: String
  } deriving (Eq, Show)

-- | Reused native word-fragment semantics for the two word operations:
-- input rep, output rep, and the zero-extension mask ('Just 255' replays
-- the @OLdcLong 255@/@OLAnd@ fragment of @SizedWordCast@; 'Nothing' is
-- identity bits). Mirrors @SizedWordCast.CastRow@ without importing its
-- JSON worker projector: the in-chain lowering adapts the fragment, and
-- the row here fixes only the fragment contract both must satisfy.
data WordFragment = WordFragment
  { wfPrim :: String
  , wfInputRep :: String
  , wfOutputRep :: String
  , wfMask :: Maybe Integer
  } deriving (Eq, Show)

-- | Typed emission class of one verified level. Word fragments replay
-- existing word ops only; the keep-alive fence carries no value traffic;
-- heap calls name exact runtime triples and stay blocked.
data LevelEmission
  = EmitWordFragment WordFragment
  | EmitKeepAlive
  | EmitHeapCall HeapCall
  deriving (Eq, Show)

-- | One verified primop row: the closed signature plus its emission. The
-- primop name keys this table and nothing else: there is no dispatcher
-- that acts on a bare name.
data PrimSig = PrimSig
  { psName :: String
  , psArgs :: [ArgShape]
  , psResultReps :: [String]
  , psAlt :: ChainAlt
  , psEmission :: LevelEmission
  } deriving (Eq, Show)

wordFragment :: String -> String -> String -> Maybe Integer -> LevelEmission
wordFragment prim inputRep outputRep mask =
  EmitWordFragment (WordFragment prim inputRep outputRep mask)

heapCall :: String -> String -> LevelEmission
heapCall name desc = EmitHeapCall (HeapCall "ghcjvm.rts.ByteArrayOps" name desc)

heapCallOwner :: String -> String -> String -> LevelEmission
heapCallOwner owner name desc = EmitHeapCall (HeapCall owner name desc)

-- | The closed admitted signature table: exactly the twelve primops
-- threaded by the retained @PinnedLifecycle.entry@ chain, in
-- first-appearance order, with per-primop arities, operand shapes,
-- result reps, alternative classes and emission classes derived from the
-- retained canonical document. Anything else refuses at its level.
primSigTable :: [PrimSig]
primSigTable =
  [ PrimSig "newAlignedPinnedByteArray#"
      [ArgIntLit, ArgIntLit, ArgStateAny] ["unlifted"] AltSolo
      (heapCallOwner "ghcjvm.rts.AllocationCharge" "newAlignedPinnedByteArrayCharged"
        "(Lghcjvm/rts/Fiber;JJ)Lghcjvm/rts/ByteArray;")
  , PrimSig "writeWord8Array#"
      [ArgVar, ArgIntLit, ArgWord8Lit, ArgState VoidToken] [] AltUnit
      (heapCall "writeWord8" "(Ljava/lang/Object;JJ)V")
  , PrimSig "copyMutableByteArray#"
      [ArgVar, ArgIntLit, ArgVar, ArgIntLit, ArgIntLit, ArgState VoidToken] [] AltUnit
      (heapCall "copy" "(Ljava/lang/Object;JLjava/lang/Object;JJ)V")
  , PrimSig "unsafeFreezeByteArray#"
      [ArgVar, ArgState VoidToken] ["unlifted"] AltSolo
      (heapCall "freeze" "(Ljava/lang/Object;)Lghcjvm/rts/ByteArray;")
  , PrimSig "readWord8Array#"
      [ArgVar, ArgIntLit, ArgState VoidToken] ["word8"] AltSolo
      (heapCall "indexWord8" "(Ljava/lang/Object;J)J")
  , PrimSig "copyByteArray#"
      [ArgVar, ArgIntLit, ArgVar, ArgIntLit, ArgIntLit, ArgState VoidToken] [] AltUnit
      (heapCall "copy" "(Ljava/lang/Object;JLjava/lang/Object;JJ)V")
  , PrimSig "resizeMutableByteArray#"
      [ArgVar, ArgIntLit, ArgState VoidToken] ["unlifted"] AltSolo
      (heapCall "resize" "(Ljava/lang/Object;J)Lghcjvm/rts/ByteArray;")
  , PrimSig "getSizeofMutableByteArray#"
      [ArgVar, ArgState VoidToken] ["int"] AltSolo
      (heapCall "sizeof" "(Ljava/lang/Object;)J")
  , PrimSig "touch#"
      [ArgVar, ArgState VoidToken] [] AltUnit
      (heapCallOwner "ghcjvm.rts.Thunk" "touch" "(Ljava/lang/Object;)V")
  , PrimSig "indexWord8Array#"
      [ArgVar, ArgIntLit] ["word8"] AltDefault
      (heapCall "indexWord8" "(Ljava/lang/Object;J)J")
  , PrimSig "word8ToWord#"
      [ArgVar] ["word"] AltDefault
      (wordFragment "word8ToWord#" "word8" "word" (Just 255))
  , PrimSig "word2Int#"
      [ArgVar] ["int"] AltDefault
      (wordFragment "word2Int#" "word" "int" Nothing)
  ]

-- | Closed signature index: one 'Map' built once instead of rebuilding
-- the association list and running a linear 'lookup' per chain level
-- (See Note [B3 Lifecycle Single-Pass]).
primSigMap :: Map.Map String PrimSig
primSigMap = Map.fromList [(psName sig, sig) | sig <- primSigTable]

-- | Closed lookup: the primop name keys exactly one verified row.
primSigOf :: String -> Maybe PrimSig
primSigOf name = Map.lookup name primSigMap

-- | The closed admitted primop set, in first-appearance order: exactly the
-- names of the signature table. Anything else refuses at its level.
admittedChainPrimops :: [String]
admittedChainPrimops = map psName primSigTable

-- | One admitted chain level: the scrutinee primop with its arguments and
-- result representation spellings (replayed downstream, never interpreted
-- here), the PROVED alternative kind with its verified signature row, the
-- level's case binder, and the alternative binders (scoped downstream by
-- the existing machinery).
data ChainLevel = ChainLevel
  { clPrim :: String
  , clArgs :: [AstArg]
  , clResultReps :: [String]
  , clAlt :: ChainAlt
  , clSig :: PrimSig
  , clCaseBinder :: AstBinder
  , clBinders :: [AstBinder]
  } deriving (Eq, Show)

-- | Source-only shape predicate over one worker body.
lifecycleChainShape :: AstExpr -> Bool
lifecycleChainShape body = case classifyLifecycleChain body of
  Right (levels, _) -> not (null levels)
  Left _ -> False

-- | Peel a linear single-alternative primop case chain with full
-- per-primop signature proof. Returns the levels in source order plus the
-- terminal expression (the first non-case, replayed downstream through the
-- existing straight-line checks). The terminal is never classified: a
-- @let-no-escape@ fingerprint join comes back as the terminal and stays a
-- downstream decision (see 'classifyLifecycleTerminal').
classifyLifecycleChain :: AstExpr -> Either String ([ChainLevel], AstExpr)
classifyLifecycleChain = go 1
  where
    go :: Int -> AstExpr -> Either String ([ChainLevel], AstExpr)
    go depth expr
      | depth > maxChainLevels + 1 =
          Left "lifecycle chain exceeds 128 linear levels"
      | otherwise = case expr of
          AstCase scrut caseBinder altType [AstAlt con binders rhs] -> do
            (name, args, reps) <- chainScrutinee depth scrut
            sig <- case primSigOf name of
              Just row -> Right row
              Nothing ->
                Left ("lifecycle chain level " ++ show depth
                  ++ " uses a primop outside the admitted set: " ++ name)
            checkArgs depth sig args
            checkResultReps depth sig reps
            checkCaseBinder depth sig caseBinder
            alt <- checkAlt depth sig altType con binders
            (rest, terminal) <- go (depth + 1) rhs
            Right (ChainLevel name args (map repSpelling reps) alt sig caseBinder binders : rest, terminal)
          AstCase _ _ _ _ ->
            Left ("lifecycle chain level " ++ show depth ++ " is not a single-alternative case")
          _ | depth == 1 -> Left "lifecycle body is not a primop case chain"
            | otherwise -> Right ([], expr)

    chainScrutinee :: Int -> AstExpr -> Either String (String, [AstArg], [AstRep])
    chainScrutinee depth scrut = case scrut of
      AstOp (PrimOp name) args reps _
        | Just _ <- primSigOf name -> Right (name, args, reps)
        | otherwise ->
            Left ("lifecycle chain level " ++ show depth
              ++ " uses a primop outside the admitted set: " ++ name)
      AstOp _ _ _ _ ->
        Left ("lifecycle chain level " ++ show depth
          ++ " scrutinee is a primcall or foreign operation")
      _ ->
        Left ("lifecycle chain level " ++ show depth ++ " scrutinee is not a primop")

    checkArgs :: Int -> PrimSig -> [AstArg] -> Either String ()
    checkArgs depth sig args = do
      let shapes = psArgs sig
      unless (length args == length shapes)
        (Left ("lifecycle chain level " ++ show depth ++ " primop " ++ psName sig
          ++ " expects " ++ show (length shapes) ++ " arguments, found " ++ show (length args)))
      -- Pairwise walk with no intermediate 'zip' list
      -- (See Note [B3 Lifecycle Single-Pass]).
      walk shapes args
      where
        walk (shape : shapes') (arg : args') = do
          checkArg depth (psName sig) (shape, arg)
          walk shapes' args'
        walk [] [] = Right ()
        walk _ _ = Right ()

    checkArg :: Int -> String -> (ArgShape, AstArg) -> Either String ()
    checkArg depth name (shape, arg) = case (shape, arg) of
      (ArgVar, AstVar _) -> Right ()
      (ArgState VoidToken, AstVar ident)
        | ident == voidTokenIdent -> Right ()
      (ArgState RealWorldToken, AstVar ident)
        | ident == realWorldTokenIdent -> Right ()
      (ArgState VoidToken, _) ->
        Left ("lifecycle chain level " ++ show depth ++ " primop " ++ name
          ++ " state token is not void#")
      (ArgState RealWorldToken, _) ->
        Left ("lifecycle chain level " ++ show depth ++ " primop " ++ name
          ++ " state token is not realWorld#")
      (ArgStateAny, AstVar ident)
        | ident == voidTokenIdent -> Right ()
        | ident == realWorldTokenIdent -> Right ()
      (ArgStateAny, _) ->
        Left ("lifecycle chain level " ++ show depth ++ " primop " ++ name
          ++ " state token is neither void# nor realWorld#")
      (ArgIntLit, AstLitArg (NumberLiteral typ _))
        | typ == "int" -> Right ()
      (ArgWord8Lit, AstLitArg (NumberLiteral typ _))
        | typ == "word8" -> Right ()
      (ArgIntLit, _) ->
        Left ("lifecycle chain level " ++ show depth ++ " primop " ++ name
          ++ " expects an int literal operand")
      (ArgWord8Lit, _) ->
        Left ("lifecycle chain level " ++ show depth ++ " primop " ++ name
          ++ " expects a word8 literal operand")
      (_, _) ->
        Left ("lifecycle chain level " ++ show depth ++ " primop " ++ name
          ++ " operand disagrees with the admitted signature")

    checkResultReps :: Int -> PrimSig -> [AstRep] -> Either String ()
    checkResultReps depth sig reps =
      unless (map repSpelling reps == psResultReps sig)
        (Left ("lifecycle chain level " ++ show depth ++ " primop " ++ psName sig
          ++ " result disagrees with the admitted signature"))

    checkCaseBinder :: Int -> PrimSig -> AstBinder -> Either String ()
    checkCaseBinder depth sig binder =
      unless (map repSpelling (binderReps binder) == psResultReps sig)
        (Left ("lifecycle chain level " ++ show depth ++ " primop " ++ psName sig
          ++ " case binder disagrees with the admitted signature"))

    -- | Prove the alternative against the row: full constructor identity
    -- (never the short name), alt-type arity/rep agreement, and exact
    -- binder count and reps. The returned 'ChainAlt' is the proof the
    -- downstream replay consumes.
    checkAlt :: Int -> PrimSig -> AstAltType -> AstAltCon -> [AstBinder] -> Either String ChainAlt
    checkAlt depth sig altType con binders = case psAlt sig of
      AltSolo -> do
        unless (altType == MultiAlt 1)
          (Left ("lifecycle chain level " ++ show depth ++ " alternative layout disagrees"
            ++ " with the admitted MkSolo# signature"))
        case con of
          DataAlt ident
            | ident == soloConIdent -> Right ()
            | otherwise ->
                Left ("lifecycle chain level " ++ show depth
                  ++ " alternative names an unadmitted constructor identity: " ++ identName ident)
          _ ->
            Left ("lifecycle chain level " ++ show depth
              ++ " alternative is not the pinned MkSolo# constructor")
        case binders of
          [binder] ->
            unless (map repSpelling (binderReps binder) == psResultReps sig)
              (Left ("lifecycle chain level " ++ show depth
                ++ " MkSolo# binder layout disagrees with the admitted signature"))
          _ ->
            Left ("lifecycle chain level " ++ show depth
              ++ " MkSolo# binder layout disagrees with the admitted signature")
        Right AltSolo
      AltUnit -> do
        unless (altType == MultiAlt 0)
          (Left ("lifecycle chain level " ++ show depth ++ " alternative layout disagrees"
            ++ " with the admitted (##) signature"))
        case con of
          DataAlt ident
            | ident == unitConIdent -> Right ()
            | otherwise ->
                Left ("lifecycle chain level " ++ show depth
                  ++ " alternative names an unadmitted constructor identity: " ++ identName ident)
          _ ->
            Left ("lifecycle chain level " ++ show depth
              ++ " alternative is not the pinned (##) constructor")
        unless (null binders)
          (Left ("lifecycle chain level " ++ show depth
            ++ " (##) binder layout disagrees with the admitted signature"))
        Right AltUnit
      AltDefault -> do
        case psResultReps sig of
          [rep] ->
            unless (altType == PrimAlt (AstRep rep))
              (Left ("lifecycle chain level " ++ show depth ++ " alternative layout disagrees"
                ++ " with the admitted default signature"))
          _ ->
            Left ("lifecycle chain level " ++ show depth ++ " admitted default signature"
              ++ " is not a single primitive representation")
        case con of
          DefaultAlt -> Right ()
          _ ->
            Left ("lifecycle chain level " ++ show depth
              ++ " pure level alternative is not default")
        unless (null binders)
          (Left ("lifecycle chain level " ++ show depth
            ++ " default binder layout disagrees with the admitted signature"))
        Right AltDefault

-- | Reused native word-fragment contract for the two word operations:
-- @word8ToWord#@ is the @word8@-to-@word@ zero-extension with mask 255
-- (the @SizedWordCast.CastRow "word8ToWord#"@ contract, replayed as the
-- @OLdcLong 255@/@OLAnd@ fragment), @word2Int#@ is identity bits (the
-- @Word2Int@ lane). Heap primops need the writer extension and answer
-- 'Nothing' here: this lookup never invents a Java semantic emitter.
lifecycleWordFragment :: String -> Maybe WordFragment
lifecycleWordFragment "word8ToWord#" = Just (WordFragment "word8ToWord#" "word8" "word" (Just 255))
lifecycleWordFragment "word2Int#" = Just (WordFragment "word2Int#" "word" "int" Nothing)
lifecycleWordFragment _ = Nothing

-- | Typed emission of one verified level: it rides the proved row, so no
-- name acts as an unchecked dispatcher. Word fragments replay existing
-- word ops only; heap/fence calls name exact runtime triples and stay blocked.
lifecycleEmission :: ChainLevel -> LevelEmission
lifecycleEmission = psEmission . clSig

-- | Whether a level needs the Root-admitted mechanical writer extension
-- before it can emit: exactly the heap-call levels (including the charged
-- allocation wrapper and the Thunk.touch fence). Word fragments need no
-- extension.
levelBlocked :: LevelEmission -> Bool
levelBlocked (EmitHeapCall _) = True
levelBlocked _ = False

-- | The 1-based levels of a classified chain whose emission stays blocked
-- on the writer extension, each with its exact required runtime triple.
-- A complete chain is emittable only when this list is empty; the
-- retained 46-level worker is therefore honestly BLOCKED, never silently
-- lowered through Java semantics.
chainHeapCalls :: [ChainLevel] -> [(Int, HeapCall)]
chainHeapCalls levels =
  [(depth, call) | (depth, level) <- zip [1..] levels
                 , EmitHeapCall call <- [lifecycleEmission level]]

-- | Terminal verdicts. BOTH refuse downstream: the distinction pins WHICH
-- follow-up the terminal needs. Recognition is a shallow join-header
-- check only -- it admits nothing and lowers nothing.
data TerminalHold
  = FingerprintJoinBlocked
  | UnexpectedTerminal
  deriving (Eq, Show)

-- | Classify the chain terminal. The retained worker's @let-no-escape $j@
-- fingerprint join (a @[lifted]@ join point taking exactly one @[int]@
-- formal) is RECOGNIZED but stays blocked: it is the named milestone-2
-- boundary, emittable only once source-proved native lowering of its
-- integer/word operations (existing word ops where possible) reproduces
-- the original fingerprint -- never a synthetic @5@/@122097059465@
-- literal and never a new normalizer. Anything else is an unexpected
-- terminal and refuses with its own diagnostic.
classifyLifecycleTerminal :: AstExpr -> TerminalHold
classifyLifecycleTerminal (AstLetNoEscape _ [AstBind binder rhs] _) =
  case rhs of
    AstClosure _ _ _ [formal] _ _ _
      | map repSpelling (binderReps binder) == ["lifted"]
      , map repSpelling (binderReps formal) == ["int"] -> FingerprintJoinBlocked
    _ -> UnexpectedTerminal
classifyLifecycleTerminal _ = UnexpectedTerminal
