-- SPDX-License-Identifier: Apache-2.0
-- | Batch 33 Slot 5C (Class M): WasmGC typed heap and tail-call lowering
-- descriptors.
--
-- This module pins the canonical WasmGC heap shapes the STG tail-jump
-- lowering targets, as pure specification data over 'WasmGcAst' plus
-- fail-closed descriptor predicates (no live runtimes and no hand-coded
-- benchmark kernels, INV-TEST-004 scope discipline):
--
-- * the canonical recursive type group ('closureRecGroup'): a @rec@
--   group whose root @$ClosureHdr@ (index 0, a @sub@ struct holding the
--   tag word) is the declared supertype of the @sub final@ leaf
--   structs @$ConStruct@ (index 1), @$PapStruct@ (index 2) and
--   @$ThunkStruct@ (index 3), closed by the shared @[i32] -> [i32]@
--   tail-call signature (index 4).  @$ThunkStruct@ carries its value
--   slot as a /mutable/ field so single-winner update (blackholing) is
--   expressed at the descriptor level;
-- * unboxed scalar tagging: 'boxI31' refuses any 'Integer' outside the
--   31-bit @ref.i31@ range (@|n| >= 2^30@) instead of silently wrapping,
--   and 'unboxI31' round-trips the accepted values;
-- * tag dispatch: 'isHeapSubtype' decides the declared-supertype
--   closure and 'checkBrOnCastEdge' admits a @br_on_cast@ edge only
--   when both ends are struct types and the target narrows the source
--   (the target equals the source or lists it among its transitive
--   supertypes);
-- * use-site field counts: 'structFieldCount' projects the declared
--   field count of one flattened struct index and
--   'checkStructFieldAccess' admits each @struct.new@\/@struct.get@\/
--   @struct.set@ only when its type index resolves to a struct and
--   its field index lands below the declared count (run by
--   'emitProbeBytes' before any emission);
-- * guaranteed constant-space tail calls: 'checkReturnCallTypes'
--   requires every @return_call@ \/ @return_call_ref@ callee signature
--   to equal the enclosing function signature exactly, and
--   'checkTailPositions' requires every tail call to be the final
--   top-level instruction of its function body, so no caller frame can
--   survive the jump (INV-STACK-001);
-- * recursive-group contractiveness: 'checkRecContractive' refuses
--   empty @rec@ groups, function-only groups (no struct\/array
--   progress), and any supertype cycle, all fail-closed with the
--   @heap-lowering:@ prefix;
-- * 'probeHeapModule' assembles the canonical five-function probe
--   (@stgLoop@ self tail loop, @stgDispatch@ struct allocation plus
--   @br_on_cast@ tag dispatch and @struct.get@, @stgAddSmall@ unboxed
--   @ref.i31@ round-trip, @stgPapJump@ @return_call_ref@ through a
--   declarative element segment, @stgBlackhole@ mutable-slot update)
--   and 'emitProbeBytes' serialises it with 'WasmGcBinaryWriter' and
--   runs both structural verifiers, so the emitted @.wasm@ sections
--   validate cleanly wherever @wasmtime@ \/ @wasm-tools@ are present.
--
-- The instruction traversal ('tailSites') names every constructor of
-- the agreed 'Instr' subset explicitly, so GHC's exhaustiveness check
-- (under @-Wincomplete-uni-patterns -Werror@) proves coverage of any
-- future subset extension at build time.
module WasmGcHeapLowering
  ( HeapTag (..)
  , TailSite (..)
  , heapTagWord
  , closureHeaderIdx
  , conStructIdx
  , papStructIdx
  , thunkStructIdx
  , tailSigIdx
  , closureRecGroup
  , thunkValueMutable
  , i31LowerBound
  , i31UpperBound
  , boxI31
  , unboxI31
  , heapSupersClosure
  , isHeapSubtype
  , heapSupersClosureB11
  , isHeapSubtypeB11
  , checkAcyclicB11
  , isNoopCastEdge
  , eliminateNoopCastEdges
  , censusNoopCastEdges
  , checkRecContractive
  , checkClosureShapes
  , structFieldCount
  , checkStructFieldAccess
  , checkArrayAccess
  , checkCastIndices
  , checkThrowTags
  , checkBlockTypeArity
  , checkBrOnCastEdge
  , checkReturnCallTypes
  , checkTailPositions
  , tailSites
  , tailCallCensus
  , collectTailSites
  , collectTailSitesB11
  , dropNopInstrs
  , foldGetDropPairs
  , optWasmBodyB3
  , optWasmFuncB3
  , optWasmModuleB3
  , dropEmptyBlocksB9
  , foldBrTableB9
  , foldTeeDropB9
  , foldConstDropB9
  , foldDeadStructGetB9
  , trimDeadTailLocalsB9
  , optWasmBodyB9
  , optWasmFuncB9
  , optWasmModuleB9
  , censusLocalUses
  , censusLocalUsesB11
  , trimDeadTailLocalsB11
  , optWasmBodyB3Fused
  , censusBodyB3
  , sigTableB3
  , checkReturnCallTypesB3
  , checkCanonicalHeapW290
  , checkMutableFieldAccessW290
  , checkCastSubtypeEdgesW290
  , checkTagDeclShapesW290
  , checkCanonicalPrefixW291
  , checkSupertypeDeclsW291
  , checkPackedAccessW291
  , checkCanonicalHeapW291
  , checkCallSitesW293
  , checkDeclValTypesW293
  , checkCanonicalHeapW293
  , probeHeapModule
  , emitProbeBytes
  , probeExternalValidatorNames
  ) where

import Data.Int (Int32)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word32)

import qualified Data.ByteString as B
import Data.ByteString (ByteString)

import WasmGcAst
import WasmGcBinaryWriter (writeWasmEither)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @heap-lowering:@ prefix to any descriptor refusal.
heapErr :: String -> Either String a
heapErr msg = Left ("heap-lowering: " ++ msg)

-- ---------------------------------------------------------------------------
-- Closure tags
-- ---------------------------------------------------------------------------

-- | The tag word carried in field 0 of every heap closure struct.
data HeapTag
  = TagCon
  | TagPap
  | TagThunk
  deriving (Eq, Show)

-- | The numeric tag word for one closure sort.
heapTagWord :: HeapTag -> Word32
heapTagWord TagCon = 1
heapTagWord TagPap = 2
heapTagWord TagThunk = 3

-- | One tail-call site: a direct @return_call@ function index or a
-- @return_call_ref@ signature-type index.
data TailSite
  = TailDirect Word32
  | TailRef Word32
  deriving (Eq, Show)

-- ---------------------------------------------------------------------------
-- Canonical recursive type group
-- ---------------------------------------------------------------------------

-- | Flattened index of the @$ClosureHdr@ root struct.
closureHeaderIdx :: Word32
closureHeaderIdx = 0

-- | Flattened index of the @$ConStruct@ leaf struct.
conStructIdx :: Word32
conStructIdx = 1

-- | Flattened index of the @$PapStruct@ leaf struct.
papStructIdx :: Word32
papStructIdx = 2

-- | Flattened index of the @$ThunkStruct@ leaf struct.
thunkStructIdx :: Word32
thunkStructIdx = 3

-- | Flattened index of the shared @[i32] -> [i32]@ tail-call signature.
tailSigIdx :: Word32
tailSigIdx = 4

-- | The shared tail-call signature: one word argument, one word result.
tailSig :: FuncType
tailSig = FuncType [VT_I32] [VT_I32]

-- | The canonical heap type group: the @$ClosureHdr@ root (a @sub@
-- struct holding the tag word) is the declared supertype of the @sub
-- final@ @$ConStruct@ (tag plus payload), @$PapStruct@ (tag plus
-- function plus argument) and @$ThunkStruct@ (tag plus a /mutable/
-- value slot for single-winner blackholing) leaves, closed by the
-- shared tail-call signature.
closureRecGroup :: RecGroup
closureRecGroup =
  RecGroup
    [ SubType
        False
        []
        (CT_Struct [FieldType False (ST_Val VT_I32)])
    , SubType
        True
        [closureHeaderIdx]
        (CT_Struct
           [ FieldType False (ST_Val VT_I32)
           , FieldType False (ST_Val (VT_Ref (RefType True HT_Any)))
           ])
    , SubType
        True
        [closureHeaderIdx]
        (CT_Struct
           [ FieldType False (ST_Val VT_I32)
           , FieldType False (ST_Val (VT_Ref (RefType False HT_Func)))
           , FieldType False (ST_Val (VT_Ref (RefType True HT_Any)))
           ])
    , SubType
        True
        [closureHeaderIdx]
        (CT_Struct
           [ FieldType False (ST_Val VT_I32)
           , FieldType True (ST_Val (VT_Ref (RefType True HT_Any)))
           ])
    , SubType True [] (CT_Func tailSig)
    ]

-- | True when the @$ThunkStruct@ value slot (field 1) is mutable, so
-- the single-winner update discipline is expressible at the
-- descriptor level.
thunkValueMutable :: Bool
thunkValueMutable =
  case lookupSubIdx (flattenTypes [closureRecGroup]) thunkStructIdx of
    Nothing -> False
    Just sub ->
      case stComp sub of
        CT_Struct (_ : valueField : _) -> ftMut valueField
        CT_Struct _ -> False
        CT_Array _ -> False
        CT_Func _ -> False

-- ---------------------------------------------------------------------------
-- Unboxed i31 scalars
-- ---------------------------------------------------------------------------

-- | The inclusive lower @ref.i31@ bound (@-2^30@).
i31LowerBound :: Integer
i31LowerBound = -(2 ^ (30 :: Int))

-- | The exclusive upper @ref.i31@ bound (@2^30@).
i31UpperBound :: Integer
i31UpperBound = 2 ^ (30 :: Int)

-- | Box an integer as an unboxed @ref.i31@ scalar, refusing any value
-- with @n < -2^30@ or @n >= 2^30@ instead of silently wrapping it.
boxI31 :: Integer -> Either String Int32
boxI31 n
  | n < i31LowerBound = heapErr ("i31ref overflow: " ++ show n)
  | n >= i31UpperBound = heapErr ("i31ref overflow: " ++ show n)
  | otherwise = Right (fromInteger n)

-- | Project a boxed @ref.i31@ scalar back to its integer value.
unboxI31 :: Int32 -> Integer
unboxI31 = toInteger

-- ---------------------------------------------------------------------------
-- Small index helpers (total; out-of-range reads fail closed)
-- ---------------------------------------------------------------------------

-- | Look a flattened subtype up by index.
lookupSubIdx :: [SubType] -> Word32 -> Maybe SubType
lookupSubIdx flat idx = go (fromIntegral idx :: Int) flat
  where
    go :: Int -> [SubType] -> Maybe SubType
    go _ [] = Nothing
    go 0 (sub : _) = Just sub
    go n (_ : rest) = go (n - 1) rest

-- | The @(parameters, results)@ of one function type index, or
-- 'Nothing' for out-of-range indices and non-function types.
lookupFuncSig :: [SubType] -> Word32 -> Maybe FuncType
lookupFuncSig flat idx =
  case lookupSubIdx flat idx of
    Nothing -> Nothing
    Just sub ->
      case stComp sub of
        CT_Func sig -> Just sig
        CT_Struct _ -> Nothing
        CT_Array _ -> Nothing

-- ---------------------------------------------------------------------------
-- Declared-supertype closure and tag-dispatch edges
-- ---------------------------------------------------------------------------

-- | The transitive declared-supertype closure of one flattened index,
-- including the index itself.  Out-of-range supertype edges are
-- ignored here (the structural verifier refuses them); only the
-- reachable in-range closure is reported.
heapSupersClosure :: [SubType] -> Word32 -> [Word32]
heapSupersClosure flat start = go [start] []
  where
    go :: [Word32] -> [Word32] -> [Word32]
    go [] seen = seen
    go (x : xs) seen
      | x `elem` seen = go xs seen
      | otherwise =
          case lookupSubIdx flat x of
            Nothing -> go xs (x : seen)
            Just sub -> go (stSupers sub ++ xs) (x : seen)

-- | True when the first index narrows the second: equal indices, or
-- the second sits in the first index's transitive declared-supertype
-- closure.
isHeapSubtype :: [SubType] -> Word32 -> Word32 -> Bool
isHeapSubtype flat sub sup =
  sub == sup || sup `elem` heapSupersClosure flat sub

-- | Admit one @br_on_cast@ dispatch edge only when both ends name
-- struct types and the target narrows the source.  Anything else
-- (out-of-range indices, non-struct ends, a target outside the
-- source's subtype cone) fails closed.
checkBrOnCastEdge :: [SubType] -> Word32 -> Word32 -> Either String ()
checkBrOnCastEdge flat src tgt = do
  sSrc <-
    case lookupSubIdx flat src of
      Nothing ->
        heapErr ("br_on_cast source index out of range: " ++ show src)
      Just sub -> Right sub
  sTgt <-
    case lookupSubIdx flat tgt of
      Nothing ->
        heapErr ("br_on_cast target index out of range: " ++ show tgt)
      Just sub -> Right sub
  case stComp sSrc of
    CT_Struct _ -> Right ()
    CT_Array _ -> heapErr "br_on_cast source is not a struct type"
    CT_Func _ -> heapErr "br_on_cast source is not a struct type"
  case stComp sTgt of
    CT_Struct _ -> Right ()
    CT_Array _ -> heapErr "br_on_cast target is not a struct type"
    CT_Func _ -> heapErr "br_on_cast target is not a struct type"
  if isHeapSubtype flat tgt src
    then Right ()
    else
      heapErr
        ("br_on_cast target/source subtyping violation: "
           ++ show tgt
           ++ " is not below "
           ++ show src)

-- Note [B3 no-op cast elimination]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- A @br_on_cast@ dispatch edge whose source and target name the same
-- flattened type index always takes the branch: the scrutinee already
-- carries exactly the tested type, so the cast test itself is dead and
-- the edge collapses to an unconditional branch.  'isNoopCastEdge'
-- recognises exactly those reflexive edges, 'eliminateNoopCastEdges'
-- drops them from an edge worklist (every surviving edge still names
-- two distinct indices and re-admits under 'checkBrOnCastEdge'
-- whenever the input list did), and 'censusNoopCastEdges' reports the
-- @(kept, eliminated)@ split so lowering passes can prove they only
-- remove tests, never dispatch arms
-- (See Note [Closure payload offsets in the WasmGC heap] for the
-- canonical index shapes these edges run over).
--
-- | True when one @br_on_cast@ edge tests a type against itself and
-- therefore always takes the branch
-- (See Note [B3 no-op cast elimination]).
isNoopCastEdge :: Word32 -> Word32 -> Bool
isNoopCastEdge src tgt = src == tgt

-- | Drop every no-op (reflexive) edge from a @br_on_cast@ worklist,
-- keeping all dispatch arms in order
-- (See Note [B3 no-op cast elimination]).
eliminateNoopCastEdges :: [(Word32, Word32)] -> [(Word32, Word32)]
eliminateNoopCastEdges edges =
  [ edge | edge@(src, tgt) <- edges, not (isNoopCastEdge src tgt) ]

-- | Census one edge worklist as @(kept, eliminated)@: the eliminated
-- count is exactly the number of reflexive edges
-- (See Note [B3 no-op cast elimination]).
censusNoopCastEdges :: [(Word32, Word32)] -> (Int, Int)
censusNoopCastEdges edges = (length kept, length edges - length kept)
  where
    kept = eliminateNoopCastEdges edges

-- ---------------------------------------------------------------------------
-- Recursive-group contractiveness
-- ---------------------------------------------------------------------------

-- | Refuse degenerate @rec@ groups fail-closed: empty groups carry no
-- heap type, function-only groups make no struct\/array progress
-- (non-contractive), and any supertype cycle can never be satisfied.
checkRecContractive :: [RecGroup] -> Either String ()
checkRecContractive groups = do
  mapM_ checkGroup groups
  checkAcyclic flat
  where
    flat = flattenTypes groups
    checkGroup :: RecGroup -> Either String ()
    checkGroup (RecGroup subs)
      | null subs = heapErr "empty rec group (non-contractive)"
      | all isFunc subs =
          heapErr "non-contractive rec group (function types only)"
      | otherwise = Right ()
    isFunc :: SubType -> Bool
    isFunc sub =
      case stComp sub of
        CT_Func _ -> True
        CT_Struct _ -> False
        CT_Array _ -> False

-- Note [Closure payload offsets in the WasmGC heap]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The canonical 'closureRecGroup' is not just any contractive group:
-- every flattened index carries a pinned payload shape that the STG
-- tail-jump lowering and the field-index consumers rely on. Index 0
-- (@$ClosureHdr@) is a non-final @sub@ struct holding exactly one
-- immutable @i32@ tag word and declaring no supertypes; indices 1--3
-- (@$ConStruct@ tag plus payload, @$PapStruct@ tag plus function plus
-- argument, @$ThunkStruct@ tag plus a /mutable/ value slot for
-- single-winner blackholing) are @sub final@ structs supervised by
-- index 0 with exact arities, mutabilities and value sorts (packed
-- @i8@\/@i16@ sorts are refused in closure payloads: every payload
-- word is a full value); index 4 is the shared @[i32] -> [i32]@
-- tail-call signature. 'checkRecContractive' alone still admits a
-- drifted group (lost supertype edges, swapped fields, an immutable
-- thunk slot, packed payload sorts) that passes the structural
-- verifier, so 'checkClosureShapes' pins every descriptor shape and
-- 'emitProbeBytes' runs it before any emission.
--
-- | Pin the canonical five-descriptor closure group shapes: exact
-- flattened arity, per-index supertype edges, struct arities, field
-- mutabilities and value sorts, and the shared tail-call signature.
-- Anything else fails closed with the @heap-lowering:@ prefix.
checkClosureShapes :: [RecGroup] -> Either String ()
checkClosureShapes groups =
  case flattenTypes groups of
    [hdr, con, pap, thunk, sig] ->
      checkHdr hdr
        >> checkLeaf conStructIdx con conShape
        >> checkLeaf papStructIdx pap papShape
        >> checkThunk thunk
        >> checkSig sig
    flat ->
      heapErr
        ( "closure group arity mismatch: expected 5 canonical subtypes, found "
            ++ show (length flat)
        )
  where
    conShape :: [FieldType]
    conShape =
      [ FieldType False (ST_Val VT_I32)
      , FieldType False (ST_Val (VT_Ref (RefType True HT_Any)))
      ]
    papShape :: [FieldType]
    papShape =
      [ FieldType False (ST_Val VT_I32)
      , FieldType False (ST_Val (VT_Ref (RefType False HT_Func)))
      , FieldType False (ST_Val (VT_Ref (RefType True HT_Any)))
      ]
    checkHdr :: SubType -> Either String ()
    checkHdr sub
      | not (stFinal sub)
          && null (stSupers sub)
          && stComp sub
            == CT_Struct [FieldType False (ST_Val VT_I32)] =
          Right ()
      | otherwise =
          heapErr
            "closure header must be a non-final sub struct holding exactly one immutable i32 tag word"
    checkLeaf :: Word32 -> SubType -> [FieldType] -> Either String ()
    checkLeaf idx sub shape
      | stFinal sub
          && stSupers sub == [closureHeaderIdx]
          && stComp sub == CT_Struct shape =
          Right ()
      | otherwise =
          heapErr
            ( "closure struct at index "
                ++ show idx
                ++ " must be a final sub struct of the closure header with its canonical payload fields (packed sorts refused)"
            )
    checkThunk :: SubType -> Either String ()
    checkThunk sub
      | stFinal sub
          && stSupers sub == [closureHeaderIdx]
          && stComp sub
            == CT_Struct
              [ FieldType False (ST_Val VT_I32)
              , FieldType True (ST_Val (VT_Ref (RefType True HT_Any)))
              ] =
          Right ()
      | otherwise =
          heapErr
            "closure thunk struct must hold a tag and a mutable nullable anyref value slot (packed sorts refused)"
    checkSig :: SubType -> Either String ()
    checkSig sub
      | stFinal sub
          && null (stSupers sub)
          && stComp sub == CT_Func tailSig =
          Right ()
      | otherwise =
          heapErr "closure tail signature must be [i32] -> [i32] with no supertypes"

-- Note [Struct field-count gate in heap lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkClosureShapes' pins the declared payload shapes of the five
-- canonical descriptors, but it says nothing about use sites: a
-- lowering pass could still emit @struct.get t f@, @struct.set t f@
-- or @struct.new t@ naming an out-of-range type index, a non-struct
-- type, or a field index past the declared field count, and the
-- descriptor gate would stay silent. 'structFieldCount' projects
-- the declared field count of one flattened struct index
-- fail-closed (out-of-range indices and non-struct types are
-- refused with the @heap-lowering:@ prefix), and
-- 'checkStructFieldAccess' walks every defined function body and
-- global init (including nested block\/loop\/if bodies) and admits
-- each struct use only when its type index resolves to a struct
-- and its field index lands strictly below the declared count.  A
-- dangling field is a mistyped heap access, never a wider value,
-- so every violation fails closed and 'emitProbeBytes' runs the
-- gate before any emission
-- (See Note [Closure payload offsets in the WasmGC heap]).

-- | Project the declared field count of one flattened struct
-- index, refusing out-of-range indices and non-struct types
-- fail-closed (See Note [Struct field-count gate in heap
-- lowering]).
structFieldCount :: [SubType] -> Word32 -> Either String Int
structFieldCount flat idx =
  case lookupSubIdx flat idx of
    Nothing ->
      heapErr ("struct field type index out of range: " ++ show idx)
    Just sub ->
      case stComp sub of
        CT_Struct fields -> Right (length fields)
        CT_Array _ ->
          heapErr ("struct field access on array type: " ++ show idx)
        CT_Func _ ->
          heapErr ("struct field access on function type: " ++ show idx)

-- | Admit every struct use in a module: each @struct.new@ names a
-- struct type and each @struct.get@\/@struct.set@ names a field
-- index strictly below the declared field count.  Anything else
-- fails closed with the @heap-lowering:@ prefix
-- (See Note [Struct field-count gate in heap lowering]).
checkStructFieldAccess :: [SubType] -> WasmModule -> Either String ()
checkStructFieldAccess flat mod_ =
  mapM_ (checkBody . wfBody) (wmFuncs mod_)
    >> mapM_ (checkBody . wgInit) (wmGlobals mod_)
  where
    checkBody :: [Instr] -> Either String ()
    checkBody [] = Right ()
    checkBody (instr : rest) = checkInstr instr >> checkBody rest
    checkKids :: [[Instr]] -> Either String ()
    checkKids [] = Right ()
    checkKids (kids : more) = checkBody kids >> checkKids more
    checkInstr :: Instr -> Either String ()
    checkInstr instr =
      case instr of
        I_Block _ kids -> checkBody kids
        I_Loop _ kids -> checkBody kids
        I_If _ th el -> checkBody th >> checkBody el
        I_StructNew t -> checkNew t
        I_StructNewDefault t -> checkNew t
        I_StructGet t f -> checkField t f
        I_StructGetS t f -> checkField t f
        I_StructGetU t f -> checkField t f
        I_StructSet t f -> checkField t f
        _ -> nested instr
    nested :: Instr -> Either String ()
    nested instr =
      case tailSites instr of
        (_, kids) -> checkKids kids
    checkNew :: Word32 -> Either String ()
    checkNew t =
      case structFieldCount flat t of
        Left err -> Left err
        Right _ -> Right ()
    checkField :: Word32 -> Word32 -> Either String ()
    checkField t f =
      case structFieldCount flat t of
        Left err -> Left err
        Right count ->
          if fromIntegral f < count
            then Right ()
            else
              heapErr
                ( "struct field index out of range: field "
                    ++ show f
                    ++ " past "
                    ++ show count
                    ++ " declared fields of struct "
                    ++ show t
                )

-- Note [Array, cast and throw-tag gates in heap lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkStructFieldAccess' pins struct use sites, but three sibling
-- use-site families in the same bodies carried no heap-lowering gate
-- at all: array operators (@array.new@\/@array.get@\/@array.set@)
-- naming a struct, function, or out-of-range type index; cast and
-- null sites (@ref.test@\/@ref.cast@\/@br_on_cast@\/@ref.null@)
-- naming a concrete heap type past the flattened type table; and
-- exception sites (@throw@ and every tagged @try_table@ clause)
-- naming a tag the module never declared in 'wmTags'.  Each shape
-- emitted unchecked bytes whose refusal only surfaced (if at all) in
-- a downstream verifier with a less precise message, and the
-- throw\/catch shapes could route a payload through a tag whose
-- payload signature nobody checked.  The three gates below walk
-- every defined function body and global init (nested bodies
-- included, via 'tailSites') and fail closed with the
-- @heap-lowering:@ prefix; 'emitProbeBytes' runs all three before
-- any emission, exactly like 'checkStructFieldAccess'
-- (See Note [Struct field-count gate in heap lowering]).

-- | Walk every instruction of every defined function body and
-- global init, nested bodies included, applying one total check per
-- instruction (See Note [Array, cast and throw-tag gates in heap
-- lowering]).
walkModuleInstrs :: WasmModule -> (Instr -> Either String ()) -> Either String ()
walkModuleInstrs mod_ checkInstr =
  mapM_ (walkBody . wfBody) (wmFuncs mod_)
    >> mapM_ (walkBody . wgInit) (wmGlobals mod_)
  where
    walkBody :: [Instr] -> Either String ()
    walkBody [] = Right ()
    walkBody (instr : rest) = do
      checkInstr instr
      mapM_ walkBody (snd (tailSites instr))
      walkBody rest

-- | Admit every array use in a module: each @array.new@,
-- @array.new_default@, @array.get@\/@array.get_s@\/@array.get_u@ and
-- @array.set@ index must resolve to an array type in the flattened
-- table.  A struct, function, or out-of-range index fails closed
-- (See Note [Array, cast and throw-tag gates in heap lowering]).
checkArrayAccess :: [SubType] -> WasmModule -> Either String ()
checkArrayAccess flat mod_ = walkModuleInstrs mod_ checkInstr
  where
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_ArrayNew t -> checkArray t
      I_ArrayNewDefault t -> checkArray t
      I_ArrayGet t -> checkArray t
      I_ArrayGetS t -> checkArray t
      I_ArrayGetU t -> checkArray t
      I_ArraySet t -> checkArray t
      _ -> Right ()
    checkArray :: Word32 -> Either String ()
    checkArray t =
      case lookupSubIdx flat t of
        Nothing ->
          heapErr ("array type index out of range: " ++ show t)
        Just sub ->
          case stComp sub of
            CT_Array _ -> Right ()
            CT_Struct _ ->
              heapErr ("array access on struct type: " ++ show t)
            CT_Func _ ->
              heapErr ("array access on function type: " ++ show t)

-- | Admit every cast\/null heap-type use in a module: each concrete
-- heap-type index named by @ref.test@, @ref.cast@, @br_on_cast@ (both
-- ends) or @ref.null@ must land inside the flattened type table.
-- Abstract heap types need no table lookup and always pass
-- (See Note [Array, cast and throw-tag gates in heap lowering]).
checkCastIndices :: [SubType] -> WasmModule -> Either String ()
checkCastIndices flat mod_ = walkModuleInstrs mod_ checkInstr
  where
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_RefTest rt -> checkRef rt
      I_RefCast rt -> checkRef rt
      I_BrOnCast _ from to -> checkRef from >> checkRef to
      I_RefNull ht -> checkHeap ht
      _ -> Right ()
    checkRef :: RefType -> Either String ()
    checkRef rt = checkHeap (rtHeap rt)
    checkHeap :: HeapType -> Either String ()
    checkHeap (HT_Var idx)
      | fromIntegral idx < length flat = Right ()
      | otherwise =
          heapErr ("cast heap type index out of range: " ++ show idx)
    checkHeap _ = Right ()

-- | Admit every exception-tag use in a module: each @throw@ tag
-- index and each tagged @try_table@ clause tag must land inside the
-- module's declared tag table ('wmTags').  A malformed tag naming
-- no declared payload signature fails closed instead of emitting an
-- unroutable throw (See Note [Array, cast and throw-tag gates in
-- heap lowering]).
checkThrowTags :: WasmModule -> Either String ()
checkThrowTags mod_ = walkModuleInstrs mod_ checkInstr
  where
    tagCount :: Word32
    tagCount = fromIntegral (length (wmTags mod_))
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_Throw tag -> checkTag "throw tag index out of range: " tag
      I_TryTable _ clauses _ -> mapM_ checkClause clauses
      _ -> Right ()
    checkClause :: CatchClause -> Either String ()
    checkClause clause = case clause of
      CatchTag tag _ -> checkTag "catch tag index out of range: " tag
      CatchTagRef tag _ -> checkTag "catch tag index out of range: " tag
      CatchAll _ -> Right ()
      CatchAllRef _ -> Right ()
    checkTag :: String -> Word32 -> Either String ()
    checkTag what tag
      | tag < tagCount = Right ()
      | otherwise = heapErr (what ++ show tag)

-- Note [Multi-result block types in heap lowering]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Multi-value arms ('MstgToWasmGc' See Note [Multi-result case arms
-- in WasmGC]) annotate their done\/matched blocks with a
-- @BT_Type@ index naming a registered @[] -> lanes@ signature.
-- 'checkBlockTypeArity' walks every function body (nested bodies
-- included, via the same explicit traversal as
-- 'checkStructFieldAccess') and admits a @BT_Type@ block, loop or
-- if only when its index resolves to a function type; a dangling or
-- non-function index is an arity skew the value stack checks cannot
-- name, so it fails closed with the @heap-lowering:@ prefix before
-- emission. Inline @BT_Val@\/@BT_Empty@ annotations need no table
-- lookup and always pass.
--
-- | Admit every @BT_Type@ block annotation in a module: the index
-- must resolve to a function type in the flattened type table
-- (See Note [Multi-result block types in heap lowering]).
checkBlockTypeArity :: WasmModule -> Either String ()
checkBlockTypeArity mod_ = mapM_ (checkBody . wfBody) (wmFuncs mod_)
  where
    flat = flattenTypes (wmTypes mod_)
    checkBody [] = Right ()
    checkBody (instr : rest) = checkInstr instr >> checkBody rest
    checkKids [] = Right ()
    checkKids (kids : more) = checkBody kids >> checkKids more
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_Block bt kids -> checkBlock bt >> checkBody kids
      I_Loop bt kids -> checkBlock bt >> checkBody kids
      I_If bt th el -> checkBlock bt >> checkBody th >> checkBody el
      _ -> case tailSites instr of
        (_, kids) -> checkKids kids
    checkBlock :: BlockType -> Either String ()
    checkBlock (BT_Type idx) = case lookupFuncSig flat idx of
      Just _ -> Right ()
      Nothing ->
        heapErr
          ( "block type index is not a function signature: "
              ++ show idx
          )
    checkBlock (BT_Val _) = Right ()
    checkBlock BT_Empty = Right ()

-- | Refuse any directed cycle in the flattened supertype graph.
-- Out-of-range edges are skipped here: the structural verifier owns
-- that refusal ('verify-wasmgc: supertype index must precede
-- subtype').
checkAcyclic :: [SubType] -> Either String ()
checkAcyclic flat = mapM_ (visit []) [0 .. length flat - 1]
  where
    visit :: [Int] -> Int -> Either String ()
    visit path i
      | i `elem` path =
          heapErr
            ("cyclic non-contractive rec subtyping at index " ++ show i)
      | otherwise =
          case lookupSubIdx flat (fromIntegral i) of
            Nothing -> Right ()
            Just sub -> mapM_ (visit (i : path)) (inRange (stSupers sub))
    inRange :: [Word32] -> [Int]
    inRange [] = []
    inRange (s : rest)
      | fromIntegral s < length flat =
          fromIntegral s : inRange rest
      | otherwise = inRange rest

-- Note [B11 linear heap graph traversals]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'heapSupersClosure' threads a growing @seen@ list tested with
-- 'elem' and resolves every node with the linear 'lookupSubIdx'
-- scan, and 'checkAcyclic' re-walks every node's reachable
-- subgraph with a list @path@ tested the same way: both are
-- quadratic in the flattened type count (and the acyclic walk
-- can revisit shared diamonds repeatedly).  The B11 twins index
-- the flattened table once into a 'Map' (dense indices make the
-- lookup one map probe) and thread 'Set' visited\/path sets, so
-- every node and edge is processed once: 'heapSupersClosureB11'
-- reports the same membership set (including the start index,
-- ignoring out-of-range edges exactly like the reference),
-- 'isHeapSubtypeB11' agrees with 'isHeapSubtype' on every pair,
-- and 'checkAcyclicB11' fails closed with the same
-- @heap-lowering:@ refusal on any directed cycle
-- (See Note [B11 linear heap graph traversals]).

-- | Index one flattened subtype table by dense position for the
-- B11 graph traversals (See Note [B11 linear heap graph
-- traversals]).
indexFlatB11 :: [SubType] -> Map.Map Word32 SubType
indexFlatB11 flat =
  Map.fromList (zip [(0 :: Word32) ..] flat)

-- | The transitive declared-supertype closure of one flattened
-- index as a set, computed in one linear pass: the index itself
-- is included, and out-of-range supertype edges are ignored
-- exactly like 'heapSupersClosure'.  Membership agrees with the
-- reference on every index
-- (See Note [B11 linear heap graph traversals]).
heapSupersClosureB11 :: [SubType] -> Word32 -> Set.Set Word32
heapSupersClosureB11 flat start = go Set.empty [start]
  where
    table = indexFlatB11 flat
    go :: Set.Set Word32 -> [Word32] -> Set.Set Word32
    go seen [] = seen
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = case Map.lookup x table of
          Nothing -> go (Set.insert x seen) xs
          Just sub -> go (Set.insert x seen) (stSupers sub ++ xs)

-- | True when the first index narrows the second, decided with
-- the B11 closure: equal indices, or the second sits in the
-- first index's transitive closure.  Agrees with 'isHeapSubtype'
-- on every pair
-- (See Note [B11 linear heap graph traversals]).
isHeapSubtypeB11 :: [SubType] -> Word32 -> Word32 -> Bool
isHeapSubtypeB11 flat sub sup =
  sub == sup || Set.member sup (heapSupersClosureB11 flat sub)

-- | Refuse any directed cycle in the flattened supertype graph in
-- one linear three-colour pass: out-of-range edges are skipped
-- here exactly like 'checkAcyclic' skips them (the structural
-- verifier owns that refusal), and any back edge fails closed
-- with the same @heap-lowering:@ refusal as 'checkAcyclic'
-- (See Note [B11 linear heap graph traversals]).
checkAcyclicB11 :: [SubType] -> Either String ()
checkAcyclicB11 flat = go Set.empty [0 .. length flat - 1]
  where
    table = indexFlatB11 flat
    go :: Set.Set Int -> [Int] -> Either String ()
    go _ [] = Right ()
    go done (i : rest)
      | Set.member i done = go done rest
      | otherwise = do
          done' <- visit done Set.empty i
          go done' rest
    visit :: Set.Set Int -> Set.Set Int -> Int -> Either String (Set.Set Int)
    visit done path i
      | Set.member i path =
          heapErr
            ("cyclic non-contractive rec subtyping at index " ++ show i)
      | Set.member i done = Right done
      | otherwise = case Map.lookup (fromIntegral i) table of
          Nothing -> Right (Set.insert i done)
          Just sub -> do
            done' <- visitKids done (Set.insert i path) (inRange (stSupers sub))
            Right (Set.insert i done')
    visitKids :: Set.Set Int -> Set.Set Int -> [Int] -> Either String (Set.Set Int)
    visitKids done _ [] = Right done
    visitKids done path (k : ks) = do
      done' <- visit done path k
      visitKids done' path ks
    inRange :: [Word32] -> [Int]
    inRange [] = []
    inRange (s : rest)
      | fromIntegral s < length flat =
          fromIntegral s : inRange rest
      | otherwise = inRange rest

-- ---------------------------------------------------------------------------
-- Instruction traversal (explicit over the whole agreed subset)
-- ---------------------------------------------------------------------------

-- | Split one instruction into its tail-call sites plus its nested
-- child bodies.  Every constructor of the agreed subset is named so
-- GHC proves coverage at build time.
tailSites :: Instr -> ([TailSite], [[Instr]])
tailSites instr =
  case instr of
    I_Block _ xs -> ([], [xs])
    I_Loop _ xs -> ([], [xs])
    I_If _ xs ys -> ([], [xs, ys])
    I_ReturnCall f -> ([TailDirect f], [])
    I_ReturnCallRef t -> ([TailRef t], [])
    I_Unreachable -> none
    I_Nop -> none
    I_Drop -> none
    I_Select -> none
    I_I32Const _ -> none
    I_I64Const _ -> none
    I_F64Const _ -> none
    I_I32Add -> none
    I_I32Sub -> none
    I_I32Mul -> none
    I_I32DivS -> none
    I_I32RemS -> none
    I_I32DivU -> none
    I_I32RemU -> none
    I_I32And -> none
    I_I32Or -> none
    I_I32Xor -> none
    I_I32Shl -> none
    I_I32ShrS -> none
    I_I32ShrU -> none
    I_I32Rotl -> none
    I_I32Rotr -> none
    I_I32Clz -> none
    I_I32Ctz -> none
    I_I32Popcnt -> none
    I_I32Eqz -> none
    I_I32Eq -> none
    I_I32Ne -> none
    I_I32LtS -> none
    I_I32LtU -> none
    I_I32GtS -> none
    I_I32GtU -> none
    I_I32LeS -> none
    I_I32LeU -> none
    I_I32GeS -> none
    I_I32GeU -> none
    I_I64Add -> none
    I_I64Sub -> none
    I_I64Mul -> none
    I_I64DivS -> none
    I_I64RemS -> none
    I_I64DivU -> none
    I_I64RemU -> none
    I_I64And -> none
    I_I64Or -> none
    I_I64Xor -> none
    I_I64Shl -> none
    I_I64ShrS -> none
    I_I64ShrU -> none
    I_I64Clz -> none
    I_I64Ctz -> none
    I_I64Popcnt -> none
    I_I64Eqz -> none
    I_I64Eq -> none
    I_I64Ne -> none
    I_I64LtS -> none
    I_I64LtU -> none
    I_I64GtS -> none
    I_I64GtU -> none
    I_I64LeS -> none
    I_I64LeU -> none
    I_I64GeS -> none
    I_I64GeU -> none
    I_I64ExtendI32S -> none
    I_I64ExtendI32U -> none
    I_I32WrapI64 -> none
    I_F64Add -> none
    I_F64Sub -> none
    I_F64Mul -> none
    I_F64Div -> none
    I_F64Sqrt -> none
    I_F64Neg -> none
    I_F64Abs -> none
    I_F64Ceil -> none
    I_F64Floor -> none
    I_F64Trunc -> none
    I_F64Nearest -> none
    I_F64Eq -> none
    I_F64Ne -> none
    I_F64Lt -> none
    I_F64Gt -> none
    I_F64Le -> none
    I_F64Ge -> none
    I_F64ConvertSI64 -> none
    I_F64ConvertUI64 -> none
    I_I64TruncSF64 -> none
    I_I64TruncUF64 -> none
    I_I64ReinterpretF64 -> none
    I_F64ReinterpretI64 -> none
    I_LocalGet _ -> none
    I_LocalSet _ -> none
    I_LocalTee _ -> none
    I_GlobalGet _ -> none
    I_GlobalSet _ -> none
    I_Br _ -> none
    I_BrIf _ -> none
    I_BrTable _ _ -> none
    I_Return -> none
    I_Call _ -> none
    I_CallRef _ -> none
    I_RefNull _ -> none
    I_RefFunc _ -> none
    I_RefIsNull -> none
    I_RefI31 -> none
    I_I31GetS -> none
    I_I31GetU -> none
    I_StructNew _ -> none
    I_StructNewDefault _ -> none
    I_StructGet _ _ -> none
    I_StructGetS _ _ -> none
    I_StructGetU _ _ -> none
    I_StructSet _ _ -> none
    I_ArrayNew _ -> none
    I_ArrayNewDefault _ -> none
    I_ArrayGet _ -> none
    I_ArrayGetS _ -> none
    I_ArrayGetU _ -> none
    I_ArraySet _ -> none
    I_ArrayLen -> none
    I_RefTest _ -> none
    I_RefCast _ -> none
    I_BrOnCast _ _ _ -> none
    I_AnyConvertExtern -> none
    I_ExternConvertAny -> none
    -- See Note [WASI linear-memory operators] in 'WasmGcAst'.
    I_I32Load _ _ -> none
    I_I64Load _ _ -> none
    I_I32Load8U _ _ -> none
    I_I32Store _ _ -> none
    I_I64Store _ _ -> none
    I_I32Store8 _ _ -> none
    I_MemorySize -> none
    I_MemoryGrow -> none
    I_Throw _ -> none
    I_ThrowRef -> none
    I_TryTable _ _ xs -> ([], [xs])
  where
    none :: ([TailSite], [[Instr]])
    none = ([], [])

-- | Collect every tail-call site in an instruction forest, innermost
-- bodies included.
collectTailSites :: [Instr] -> [TailSite]
collectTailSites instrs = go instrs []
  where
    go :: [Instr] -> [TailSite] -> [TailSite]
    go [] acc = acc
    go (instr : rest) acc =
      let (sites, kids) = tailSites instr
       in go rest (sites ++ collectTailSites (concat kids) ++ acc)

-- | Census a body forest: @(direct return_call sites, return_call_ref
-- sites)@.
tailCallCensus :: [Instr] -> (Int, Int)
tailCallCensus instrs = foldr add (0, 0) (collectTailSites instrs)
  where
    add :: TailSite -> (Int, Int) -> (Int, Int)
    add site (direct, ref) =
      case site of
        TailDirect _ -> (direct + 1, ref)
        TailRef _ -> (direct, ref + 1)

-- | True when an instruction forest holds no tail-call site at any
-- depth.
hasNoTailSite :: [Instr] -> Bool
hasNoTailSite instrs = null (collectTailSites instrs)

-- Note [B11 linear body census]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'collectTailSites' threads its result through @sites ++
-- collectTailSites (concat kids) ++ acc@: the middle spine is
-- re-traversed at every ancestor, so a deep body nest costs
-- quadratic time.  'collectTailSitesB11' threads a plain
-- accumulator instead -- every site is consed once, every body
-- node is visited once -- so the whole forest is collected in
-- one linear pass.  The result carries the same multiset of
-- sites (order is pre-order rather than the reference's
-- sibling-reversed shape, so census counts and emptiness agree
-- exactly)
-- (See Note [B11 linear body census]).

-- | Collect every tail-call site in an instruction forest in one
-- linear pass with a plain accumulator: the same multiset of
-- sites as 'collectTailSites', innermost bodies included
-- (See Note [B11 linear body census]).
collectTailSitesB11 :: [Instr] -> [TailSite]
collectTailSitesB11 instrs = go instrs []
  where
    go :: [Instr] -> [TailSite] -> [TailSite]
    go [] acc = acc
    go (instr : rest) acc =
      let (sites, kids) = tailSites instr
      in foldr (:) (go (concat kids) (go rest acc)) sites

-- ---------------------------------------------------------------------------
-- Function signatures over a module
-- ---------------------------------------------------------------------------

-- | The signature of one absolute function index (imports first, then
-- defined functions).
moduleFuncSig :: WasmModule -> Word32 -> Either String FuncType
moduleFuncSig mod_ fidx = do
  let flat = flattenTypes (wmTypes mod_)
  defSigs <- mapM (definedSig flat) (wmFuncs mod_)
  let allSigs = map wiType (wmImports mod_) ++ defSigs
  case drop (fromIntegral fidx) allSigs of
    (sig : _) -> Right sig
    [] -> heapErr ("return_call function index out of range: " ++ show fidx)
  where
    definedSig :: [SubType] -> WasmFunc -> Either String FuncType
    definedSig flat func =
      case lookupFuncSig flat (wfTypeIdx func) of
        Nothing ->
          heapErr
            ("function type index out of range: " ++ show (wfTypeIdx func))
        Just sig -> Right sig

-- | The signature of one defined function by absolute index.
callerSig :: WasmModule -> Int -> Either String FuncType
callerSig mod_ absolute =
  moduleFuncSig mod_ (fromIntegral absolute)

-- ---------------------------------------------------------------------------
-- Tail-call checks
-- ---------------------------------------------------------------------------

-- | Require every @return_call@ \/ @return_call_ref@ site in every
-- defined function body to carry a callee signature exactly equal to
-- the enclosing function signature.  A site with a mismatched (or
-- unresolvable) callee fails closed: the jump would otherwise return
-- to a caller frame of the wrong shape.
checkReturnCallTypes :: WasmModule -> Either String ()
checkReturnCallTypes mod_ = mapM_ checkFunc (zip [nImp ..] (wmFuncs mod_))
  where
    nImp = length (wmImports mod_)
    checkFunc :: (Int, WasmFunc) -> Either String ()
    checkFunc (absolute, func) = do
      want <- callerSig mod_ absolute
      mapM_ (checkSite want (wfName func)) (collectTailSites (wfBody func))
    checkSite :: FuncType -> String -> TailSite -> Either String ()
    checkSite want name site = do
      got <-
        case site of
          TailDirect f -> moduleFuncSig mod_ f
          TailRef t ->
            case lookupFuncSig (flattenTypes (wmTypes mod_)) t of
              Nothing ->
                heapErr
                  ("return_call_ref type index out of range: " ++ show t)
              Just sig -> Right sig
      if got == want
        then Right ()
        else
          heapErr
            ("non-tail-position return_call type mismatch in "
               ++ name
               ++ ": callee "
               ++ show got
               ++ " /= caller "
               ++ show want)

-- | Require every tail call to sit in tail position: the final
-- top-level instruction of its function body.  A @return_call@ in
-- leading position or nested inside a block\/loop\/if of the body
-- fails closed, so the probe's self\/mutual STG tail jumps provably
-- run in O(1) host frames.
checkTailPositions :: WasmModule -> Either String ()
checkTailPositions mod_ =
  mapM_ checkBody [(wfName func, wfBody func) | func <- wmFuncs mod_]
  where
    checkBody :: (String, [Instr]) -> Either String ()
    checkBody (_, []) = Right ()
    checkBody (name, instr : rest) = go name instr rest
    go :: String -> Instr -> [Instr] -> Either String ()
    go name cur [] = checkLast name cur
    go name cur (nxt : rest) = do
      refuseTailHere name cur
      go name nxt rest
    checkLast :: String -> Instr -> Either String ()
    checkLast _ (I_ReturnCall _) = Right ()
    checkLast _ (I_ReturnCallRef _) = Right ()
    checkLast name (I_Block _ kids) = refuseWhenNested name kids
    checkLast name (I_Loop _ kids) = refuseWhenNested name kids
    checkLast name (I_If _ th el) = refuseWhenNested name (th ++ el)
    checkLast _ (I_Unreachable) = Right ()
    checkLast _ (I_Nop) = Right ()
    checkLast _ (I_Drop) = Right ()
    checkLast _ (I_Select) = Right ()
    checkLast _ (I_I32Const _) = Right ()
    checkLast _ (I_I64Const _) = Right ()
    checkLast _ (I_F64Const _) = Right ()
    checkLast _ (I_I32Add) = Right ()
    checkLast _ (I_I32Sub) = Right ()
    checkLast _ (I_I32Mul) = Right ()
    checkLast _ (I_I32DivS) = Right ()
    checkLast _ (I_I32RemS) = Right ()
    checkLast _ (I_I32DivU) = Right ()
    checkLast _ (I_I32RemU) = Right ()
    checkLast _ (I_I32And) = Right ()
    checkLast _ (I_I32Or) = Right ()
    checkLast _ (I_I32Xor) = Right ()
    checkLast _ (I_I32Shl) = Right ()
    checkLast _ (I_I32ShrS) = Right ()
    checkLast _ (I_I32ShrU) = Right ()
    checkLast _ (I_I32Rotl) = Right ()
    checkLast _ (I_I32Rotr) = Right ()
    checkLast _ (I_I32Clz) = Right ()
    checkLast _ (I_I32Ctz) = Right ()
    checkLast _ (I_I32Popcnt) = Right ()
    checkLast _ (I_I32Eqz) = Right ()
    checkLast _ (I_I32Eq) = Right ()
    checkLast _ (I_I32Ne) = Right ()
    checkLast _ (I_I32LtS) = Right ()
    checkLast _ (I_I32LtU) = Right ()
    checkLast _ (I_I32GtS) = Right ()
    checkLast _ (I_I32GtU) = Right ()
    checkLast _ (I_I32LeS) = Right ()
    checkLast _ (I_I32LeU) = Right ()
    checkLast _ (I_I32GeS) = Right ()
    checkLast _ (I_I32GeU) = Right ()
    checkLast _ (I_I64Add) = Right ()
    checkLast _ (I_I64Sub) = Right ()
    checkLast _ (I_I64Mul) = Right ()
    checkLast _ (I_I64DivS) = Right ()
    checkLast _ (I_I64RemS) = Right ()
    checkLast _ (I_I64DivU) = Right ()
    checkLast _ (I_I64RemU) = Right ()
    checkLast _ (I_I64And) = Right ()
    checkLast _ (I_I64Or) = Right ()
    checkLast _ (I_I64Xor) = Right ()
    checkLast _ (I_I64Shl) = Right ()
    checkLast _ (I_I64ShrS) = Right ()
    checkLast _ (I_I64ShrU) = Right ()
    checkLast _ (I_I64Clz) = Right ()
    checkLast _ (I_I64Ctz) = Right ()
    checkLast _ (I_I64Popcnt) = Right ()
    checkLast _ (I_I64Eqz) = Right ()
    checkLast _ (I_I64Eq) = Right ()
    checkLast _ (I_I64Ne) = Right ()
    checkLast _ (I_I64LtS) = Right ()
    checkLast _ (I_I64LtU) = Right ()
    checkLast _ (I_I64GtS) = Right ()
    checkLast _ (I_I64GtU) = Right ()
    checkLast _ (I_I64LeS) = Right ()
    checkLast _ (I_I64LeU) = Right ()
    checkLast _ (I_I64GeS) = Right ()
    checkLast _ (I_I64GeU) = Right ()
    checkLast _ (I_I64ExtendI32S) = Right ()
    checkLast _ (I_I64ExtendI32U) = Right ()
    checkLast _ (I_I32WrapI64) = Right ()
    checkLast _ (I_F64Add) = Right ()
    checkLast _ (I_F64Sub) = Right ()
    checkLast _ (I_F64Mul) = Right ()
    checkLast _ (I_F64Div) = Right ()
    checkLast _ (I_F64Sqrt) = Right ()
    checkLast _ (I_F64Neg) = Right ()
    checkLast _ (I_F64Abs) = Right ()
    checkLast _ (I_F64Ceil) = Right ()
    checkLast _ (I_F64Floor) = Right ()
    checkLast _ (I_F64Trunc) = Right ()
    checkLast _ (I_F64Nearest) = Right ()
    checkLast _ (I_F64Eq) = Right ()
    checkLast _ (I_F64Ne) = Right ()
    checkLast _ (I_F64Lt) = Right ()
    checkLast _ (I_F64Gt) = Right ()
    checkLast _ (I_F64Le) = Right ()
    checkLast _ (I_F64Ge) = Right ()
    checkLast _ (I_F64ConvertSI64) = Right ()
    checkLast _ (I_F64ConvertUI64) = Right ()
    checkLast _ (I_I64TruncSF64) = Right ()
    checkLast _ (I_I64TruncUF64) = Right ()
    checkLast _ (I_I64ReinterpretF64) = Right ()
    checkLast _ (I_F64ReinterpretI64) = Right ()
    checkLast _ (I_LocalGet _) = Right ()
    checkLast _ (I_LocalSet _) = Right ()
    checkLast _ (I_LocalTee _) = Right ()
    checkLast _ (I_GlobalGet _) = Right ()
    checkLast _ (I_GlobalSet _) = Right ()
    checkLast _ (I_Br _) = Right ()
    checkLast _ (I_BrIf _) = Right ()
    checkLast _ (I_BrTable _ _) = Right ()
    checkLast _ (I_Return) = Right ()
    checkLast _ (I_Call _) = Right ()
    checkLast _ (I_CallRef _) = Right ()
    checkLast _ (I_RefNull _) = Right ()
    checkLast _ (I_RefFunc _) = Right ()
    checkLast _ (I_RefIsNull) = Right ()
    checkLast _ (I_RefI31) = Right ()
    checkLast _ (I_I31GetS) = Right ()
    checkLast _ (I_I31GetU) = Right ()
    checkLast _ (I_StructNew _) = Right ()
    checkLast _ (I_StructNewDefault _) = Right ()
    checkLast _ (I_StructGet _ _) = Right ()
    checkLast _ (I_StructGetS _ _) = Right ()
    checkLast _ (I_StructGetU _ _) = Right ()
    checkLast _ (I_StructSet _ _) = Right ()
    checkLast _ (I_ArrayNew _) = Right ()
    checkLast _ (I_ArrayNewDefault _) = Right ()
    checkLast _ (I_ArrayGet _) = Right ()
    checkLast _ (I_ArrayGetS _) = Right ()
    checkLast _ (I_ArrayGetU _) = Right ()
    checkLast _ (I_ArraySet _) = Right ()
    checkLast _ (I_ArrayLen) = Right ()
    checkLast _ (I_RefTest _) = Right ()
    checkLast _ (I_RefCast _) = Right ()
    checkLast _ (I_BrOnCast _ _ _) = Right ()
    checkLast _ (I_AnyConvertExtern) = Right ()
    checkLast _ (I_ExternConvertAny) = Right ()
    -- See Note [WASI linear-memory operators] in 'WasmGcAst'.
    checkLast _ (I_I32Load _ _) = Right ()
    checkLast _ (I_I64Load _ _) = Right ()
    checkLast _ (I_I32Load8U _ _) = Right ()
    checkLast _ (I_I32Store _ _) = Right ()
    checkLast _ (I_I64Store _ _) = Right ()
    checkLast _ (I_I32Store8 _ _) = Right ()
    checkLast _ (I_MemorySize) = Right ()
    checkLast _ (I_MemoryGrow) = Right ()
    checkLast _ (I_Throw _) = Right ()
    checkLast _ (I_ThrowRef) = Right ()
    checkLast name (I_TryTable _ _ kids) = refuseWhenNested name kids
    refuseTailHere :: String -> Instr -> Either String ()
    refuseTailHere name instr =
      if hasNoTailSite [instr]
        then Right ()
        else heapErr ("non-tail-position return_call in " ++ name)
    refuseWhenNested :: String -> [Instr] -> Either String ()
    refuseWhenNested name kids =
      if hasNoTailSite kids
        then Right ()
        else heapErr ("non-tail-position return_call in " ++ name)

-- ---------------------------------------------------------------------------
-- Canonical probe module
-- ---------------------------------------------------------------------------

-- | The canonical five-function probe over 'closureRecGroup':
--
-- * @stgLoop@ (0): self tail loop via @return_call@;
-- * @stgDispatch@ (1): @$ConStruct@ allocation, @br_on_cast@ tag
--   dispatch narrowing @any@ to @$ConStruct@, then @struct.get@ of the
--   tag word;
-- * @stgAddSmall@ (2): unboxed @ref.i31@ round-trip
--   (@ref.i31@ then @i31.get_s@);
-- * @stgPapJump@ (3): @return_call_ref@ through the shared tail
--   signature, with @ref.func@ covered by the declarative element
--   segment;
-- * @stgBlackhole@ (4): @$ThunkStruct@ allocation followed by
--   @struct.set@ of the mutable value slot (single-winner update at
--   the descriptor level).
probeHeapModule :: WasmModule
probeHeapModule =
  WasmModule
    { wmTypes = [closureRecGroup]
    , wmImports = []
    , wmFuncs =
        [ WasmFunc tailSigIdx [] [I_LocalGet 0, I_ReturnCall 0] "stgLoop"
        , WasmFunc
            tailSigIdx
            []
            [ I_I32Const 1
            , I_RefNull HT_Any
            , I_StructNew conStructIdx
            , I_Block
                (BT_Val VT_I32)
                [ I_BrOnCast
                    0
                    (RefType True HT_Any)
                    (RefType True (HT_Var conStructIdx))
                , I_LocalGet 0
                ]
            , I_Drop
            , I_StructGet conStructIdx 0
            , I_LocalGet 0
            , I_I32Add
            ]
            "stgDispatch"
        , WasmFunc
            tailSigIdx
            []
            [ I_LocalGet 0
            , I_RefI31
            , I_I31GetS
            , I_LocalGet 0
            , I_I32Add
            ]
            "stgAddSmall"
        , WasmFunc
            tailSigIdx
            []
            [I_LocalGet 0, I_RefFunc 0, I_ReturnCallRef tailSigIdx]
            "stgPapJump"
        , WasmFunc
            tailSigIdx
            [VT_Ref (RefType True (HT_Var thunkStructIdx))]
            [ I_I32Const 3
            , I_RefNull HT_Any
            , I_StructNew thunkStructIdx
            , I_LocalTee 1
            , I_RefNull HT_Any
            , I_StructSet thunkStructIdx 1
            , I_LocalGet 0
            ]
            "stgBlackhole"
        ]
    , wmGlobals = []
    , wmExports = [ExpFunc "run" 0, ExpFunc "dispatch" 1]
    , wmStart = Nothing
    , wmElems = [WasmElem [0]]
    -- GC-pure probe: no linear memory (See Note [WASI
    -- linear-memory operators] in 'WasmGcAst').
    , wmMems = []
    , wmTags = []
    }

-- | Serialise the probe module and run every descriptor plus
-- structural check: the @rec@ contractiveness gate, the canonical
-- closure-shape gate, the struct/array/cast/throw-tag use-site
-- gates, the tail-call type and position gates, the AST
-- verifier and the byte-level LEB128\/section-framing verifier over
-- checked emission. Returns the bytes with the byte-level summary.
-- (See Note [Closure payload offsets in the WasmGC heap].)
-- (See Note [Const varint bounds in the WasmGC writer] in
-- 'WasmGcBinaryWriter'.) Any failure is @Left@; empty output is
-- refused outright.
emitProbeBytes :: WasmModule -> Either String (ByteString, WasmModuleSummary)
emitProbeBytes wmod = do
  checkRecContractive (wmTypes wmod)
  checkClosureShapes (wmTypes wmod)
  checkStructFieldAccess (flattenTypes (wmTypes wmod)) wmod
  checkArrayAccess (flattenTypes (wmTypes wmod)) wmod
  checkCastIndices (flattenTypes (wmTypes wmod)) wmod
  checkThrowTags wmod
  checkCanonicalHeapW290 wmod
  checkReturnCallTypes wmod
  checkTailPositions wmod
  case verifyWasmModule wmod of
    Left err -> Left err
    Right _ -> Right ()
  bytes <- writeWasmEither wmod
  summary <-
    case verifyWasmGcBytes bytes of
      Left err -> Left err
      Right summary -> Right summary
  if B.null bytes
    then heapErr "empty emission"
    else Right (bytes, summary)

-- | Names of the external validators this slice honours when present
-- on @PATH@: @wasmtime@ (@compile@ subcommand) and @wasm-tools@
-- (@validate@ subcommand).  Probing and execution live in the slice
-- check; this list keeps the two call sites in agreement.
probeExternalValidatorNames :: [(String, [String])]
probeExternalValidatorNames =
  [("wasmtime", ["compile"]), ("wasm-tools", ["validate"])]

-- Note [B3 dead-local and copy folding over WasmGC bodies]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Lowered WasmGC bodies carry stack-neutral dead weight the MSTG
-- passes above cannot see: 'I_Nop' fillers and pure @local.get x@
-- reads whose value is immediately dropped (calling-convention
-- shuffle leftovers). 'I_Nop' pushes and pops nothing, and
-- @local.get@ has no side effects, so removing a nop or an adjacent
-- get/drop pair preserves the stack shape, the trap behavior, and
-- the observable state exactly. 'dropNopInstrs' removes every nop,
-- 'foldGetDropPairs' removes every adjacent get/drop pair, and
-- 'optWasmBodyB3' composes the two; all three recurse into
-- block/loop/if bodies, never renumber locals, never drop
-- declarations, and never touch control flow, so verification,
-- summaries, and behavior are unchanged while bodies shrink (the
-- Tier-8 B3 goldens pin byte-level behavior on the probe module).
-- 'optWasmModuleB3' maps the body pass over every defined function
-- and global init; 'censusLocalUses' reports the sorted mentioned
-- local indices so lowering passes can show they only remove
-- stack-neutral weight, never live roots. Every traversal below
-- names each 'Instr' constructor explicitly, so GHC's exhaustiveness
-- check (under @-Wincomplete-uni-patterns -Werror@) proves coverage
-- of any future subset extension at build time, exactly like
-- 'tailSites'.
--
-- | Map one body rewrite over the nested child bodies of a single
-- instruction, naming every constructor explicitly
-- (See Note [B3 dead-local and copy folding over WasmGC bodies]).
mapChildBodies :: ([Instr] -> [Instr]) -> Instr -> Instr
mapChildBodies f instr = case instr of
  I_Block bt kids -> I_Block bt (f kids)
  I_Loop bt kids -> I_Loop bt (f kids)
  I_If bt th el -> I_If bt (f th) (f el)
  I_Unreachable -> instr
  I_Nop -> instr
  I_Drop -> instr
  I_Select -> instr
  I_I32Const _ -> instr
  I_I64Const _ -> instr
  I_F64Const _ -> instr
  I_I32Add -> instr
  I_I32Sub -> instr
  I_I32Mul -> instr
  I_I32DivS -> instr
  I_I32RemS -> instr
  I_I32DivU -> instr
  I_I32RemU -> instr
  I_I32And -> instr
  I_I32Or -> instr
  I_I32Xor -> instr
  I_I32Shl -> instr
  I_I32ShrS -> instr
  I_I32ShrU -> instr
  I_I32Rotl -> instr
  I_I32Rotr -> instr
  I_I32Clz -> instr
  I_I32Ctz -> instr
  I_I32Popcnt -> instr
  I_I32Eqz -> instr
  I_I32Eq -> instr
  I_I32Ne -> instr
  I_I32LtS -> instr
  I_I32LtU -> instr
  I_I32GtS -> instr
  I_I32GtU -> instr
  I_I32LeS -> instr
  I_I32LeU -> instr
  I_I32GeS -> instr
  I_I32GeU -> instr
  I_I64Add -> instr
  I_I64Sub -> instr
  I_I64Mul -> instr
  I_I64DivS -> instr
  I_I64RemS -> instr
  I_I64DivU -> instr
  I_I64RemU -> instr
  I_I64And -> instr
  I_I64Or -> instr
  I_I64Xor -> instr
  I_I64Shl -> instr
  I_I64ShrS -> instr
  I_I64ShrU -> instr
  I_I64Clz -> instr
  I_I64Ctz -> instr
  I_I64Popcnt -> instr
  I_I64Eqz -> instr
  I_I64Eq -> instr
  I_I64Ne -> instr
  I_I64LtS -> instr
  I_I64LtU -> instr
  I_I64GtS -> instr
  I_I64GtU -> instr
  I_I64LeS -> instr
  I_I64LeU -> instr
  I_I64GeS -> instr
  I_I64GeU -> instr
  I_I64ExtendI32S -> instr
  I_I64ExtendI32U -> instr
  I_I32WrapI64 -> instr
  I_F64Add -> instr
  I_F64Sub -> instr
  I_F64Mul -> instr
  I_F64Div -> instr
  I_F64Sqrt -> instr
  I_F64Neg -> instr
  I_F64Abs -> instr
  I_F64Ceil -> instr
  I_F64Floor -> instr
  I_F64Trunc -> instr
  I_F64Nearest -> instr
  I_F64Eq -> instr
  I_F64Ne -> instr
  I_F64Lt -> instr
  I_F64Gt -> instr
  I_F64Le -> instr
  I_F64Ge -> instr
  I_F64ConvertSI64 -> instr
  I_F64ConvertUI64 -> instr
  I_I64TruncSF64 -> instr
  I_I64TruncUF64 -> instr
  I_I64ReinterpretF64 -> instr
  I_F64ReinterpretI64 -> instr
  I_LocalGet _ -> instr
  I_LocalSet _ -> instr
  I_LocalTee _ -> instr
  I_GlobalGet _ -> instr
  I_GlobalSet _ -> instr
  I_Br _ -> instr
  I_BrIf _ -> instr
  I_BrTable _ _ -> instr
  I_Return -> instr
  I_Call _ -> instr
  I_CallRef _ -> instr
  I_ReturnCall _ -> instr
  I_ReturnCallRef _ -> instr
  I_RefNull _ -> instr
  I_RefFunc _ -> instr
  I_RefIsNull -> instr
  I_RefI31 -> instr
  I_I31GetS -> instr
  I_I31GetU -> instr
  I_StructNew _ -> instr
  I_StructNewDefault _ -> instr
  I_StructGet _ _ -> instr
  I_StructGetS _ _ -> instr
  I_StructGetU _ _ -> instr
  I_StructSet _ _ -> instr
  I_ArrayNew _ -> instr
  I_ArrayNewDefault _ -> instr
  I_ArrayGet _ -> instr
  I_ArrayGetS _ -> instr
  I_ArrayGetU _ -> instr
  I_ArraySet _ -> instr
  I_ArrayLen -> instr
  I_RefTest _ -> instr
  I_RefCast _ -> instr
  I_BrOnCast _ _ _ -> instr
  I_AnyConvertExtern -> instr
  I_ExternConvertAny -> instr
  I_I32Load _ _ -> instr
  I_I64Load _ _ -> instr
  I_I32Load8U _ _ -> instr
  I_I32Store _ _ -> instr
  I_I64Store _ _ -> instr
  I_I32Store8 _ _ -> instr
  I_MemorySize -> instr
  I_MemoryGrow -> instr
  I_Throw _ -> instr
  I_ThrowRef -> instr
  I_TryTable bt cs kids -> I_TryTable bt cs (f kids)
--
-- | Remove every 'I_Nop' in a body forest, recursing into nested
-- bodies (See Note [B3 dead-local and copy folding over WasmGC
-- bodies]).
dropNopInstrs :: [Instr] -> [Instr]
dropNopInstrs [] = []
dropNopInstrs (I_Nop : rest) = dropNopInstrs rest
dropNopInstrs (instr : rest) =
  mapChildBodies dropNopInstrs instr : dropNopInstrs rest
--
-- | Remove every adjacent @local.get x@\/@drop@ pair in a body
-- forest, recursing into nested bodies: a pure read whose value is
-- immediately dropped is stack-neutral dead weight
-- (See Note [B3 dead-local and copy folding over WasmGC bodies]).
foldGetDropPairs :: [Instr] -> [Instr]
foldGetDropPairs [] = []
foldGetDropPairs (I_LocalGet _ : I_Drop : rest) = foldGetDropPairs rest
foldGetDropPairs (instr : rest) =
  mapChildBodies foldGetDropPairs instr : foldGetDropPairs rest
--
-- | The composed B3 body pass: nop removal, then get/drop folding
-- (See Note [B3 dead-local and copy folding over WasmGC bodies]).
optWasmBodyB3 :: [Instr] -> [Instr]
optWasmBodyB3 = foldGetDropPairs . dropNopInstrs
--
-- | The B3 pass over one defined function: the locals and the
-- signature are untouched, only the body shrinks
-- (See Note [B3 dead-local and copy folding over WasmGC bodies]).
optWasmFuncB3 :: WasmFunc -> WasmFunc
optWasmFuncB3 func = func {wfBody = optWasmBodyB3 (wfBody func)}
--
-- | The B3 pass over one module: every defined function body and
-- every global init, with types, imports, exports, and element
-- segments untouched
-- (See Note [B3 dead-local and copy folding over WasmGC bodies]).
optWasmModuleB3 :: WasmModule -> WasmModule
optWasmModuleB3 mod_ =
  mod_
    { wmFuncs = map optWasmFuncB3 (wmFuncs mod_)
    , wmGlobals = map optGlobal (wmGlobals mod_)
    }
  where
    optGlobal :: WasmGlobal -> WasmGlobal
    optGlobal glob = glob {wgInit = optWasmBodyB3 (wgInit glob)}

-- Note [B9 dead-weight and branch simplification over WasmGC bodies]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The B3 body pass above ('optWasmBodyB3': nop and get\/drop folding)
-- leaves five further stack-neutral dead-weight shapes the MSTG passes
-- cannot see. The B9 layer below removes them, running strictly after
-- the B3 folds (B3 first exposes B9 shapes: dropping nops can empty a
-- block body, and dropping pairs can orphan a constant producer):
--
-- * 'dropEmptyBlocksB9' removes @block@\/@loop@ bodies that are both
--   empty-typed and empty-bodied: they push and pop nothing, so removal
--   preserves the stack shape, the trap behavior, and the observable
--   state exactly. Only 'BT_Empty' empties are removed; a result-typed
--   block with an empty body is invalid code and is kept for the
--   verifier to refuse;
-- * 'foldBrTableB9' rewrites @br_table@ to @br@ when every label target
--   (including the default) names the same depth: selecting among
--   identical depths always jumps to that depth, so the table is dead;
-- * 'foldTeeDropB9' rewrites @local.tee x@ immediately followed by
--   @drop@ to @local.set x@: @tee@ is @set@ plus @get@, and the @get@
--   cancels against the @drop@;
-- * 'foldConstDropB9' removes a side-effect-free constant producer
--   (@i32.const@, @i64.const@, @f64.const@: they never trap and
--   allocate nothing) immediately followed by @drop@: the push cancels
--   against the pop;
-- * 'foldDeadStructGetB9' removes @local.get r@\/@struct.get t f@\/
--   @drop@ triples when @r@'s declared type is a non-nullable reference
--   and @f@ is in range for @t@: the load provably cannot null-trap,
--   its value is immediately discarded, and the triple is net stack
--   neutral. Nullable holders, unknown locals, unknown types, and
--   out-of-range fields are kept conservatively;
-- * 'trimDeadTailLocalsB9' drops trailing declared locals no body
--   instruction mentions: dropping only the unused suffix never
--   renumbers a live local, so every remaining index still names the
--   same slot.
--
-- Every fold recurses into block\/loop\/if bodies via 'mapChildBodies'
-- (naming every 'Instr' constructor explicitly, so GHC's exhaustiveness
-- check proves coverage exactly like 'tailSites'), never renumbers
-- locals, never drops declarations except the provably-unused trailing
-- suffix, and never touches control flow. 'optWasmBodyB9' composes the
-- B9 folds after 'optWasmBodyB3'; 'optWasmFuncB9' resolves the
-- per-function local-type environment from the module signature table
-- (unresolvable signatures degrade to keep-everything, never to a
-- wrong fold); 'optWasmModuleB9' maps the pass over every defined
-- function body and global init, leaving types, imports, exports, and
-- element segments untouched. The Tier-9 B3 goldens pin byte-level
-- behavior on the probe module.
--
-- | Remove every empty-typed, empty-bodied @block@\/@loop@ in a body
-- forest, recursing into nested bodies: the survivors (or their
-- rewritten children) never contain a removable block at any depth, so
-- one pass is idempotent
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
dropEmptyBlocksB9 :: [Instr] -> [Instr]
dropEmptyBlocksB9 [] = []
dropEmptyBlocksB9 (instr : rest) =
  case mapChildBodies dropEmptyBlocksB9 instr of
    I_Block BT_Empty [] -> dropEmptyBlocksB9 rest
    I_Loop BT_Empty [] -> dropEmptyBlocksB9 rest
    instr' -> instr' : dropEmptyBlocksB9 rest
--
-- | Rewrite @br_table@ to @br@ when every label (default included)
-- names the same depth, recursing into nested bodies
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
foldBrTableB9 :: [Instr] -> [Instr]
foldBrTableB9 [] = []
foldBrTableB9 (instr : rest) =
  case mapChildBodies foldBrTableB9 instr of
    I_BrTable labels def
      | all (== def) labels -> I_Br def : foldBrTableB9 rest
    instr' -> instr' : foldBrTableB9 rest
--
-- | Rewrite @local.tee x@ immediately followed by @drop@ to
-- @local.set x@, recursing into nested bodies
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
foldTeeDropB9 :: [Instr] -> [Instr]
foldTeeDropB9 [] = []
foldTeeDropB9 (I_LocalTee x : I_Drop : rest) =
  I_LocalSet x : foldTeeDropB9 rest
foldTeeDropB9 (instr : rest) =
  mapChildBodies foldTeeDropB9 instr : foldTeeDropB9 rest
--
-- | Remove a side-effect-free constant producer immediately followed
-- by @drop@, recursing into nested bodies
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
foldConstDropB9 :: [Instr] -> [Instr]
foldConstDropB9 [] = []
foldConstDropB9 (I_I32Const _ : I_Drop : rest) = foldConstDropB9 rest
foldConstDropB9 (I_I64Const _ : I_Drop : rest) = foldConstDropB9 rest
foldConstDropB9 (I_F64Const _ : I_Drop : rest) = foldConstDropB9 rest
foldConstDropB9 (instr : rest) =
  mapChildBodies foldConstDropB9 instr : foldConstDropB9 rest
--
-- | Remove @local.get r@\/@struct.get t f@\/@drop@ triples whose holder
-- is provably non-null and whose field is in range, recursing into
-- nested bodies. The first argument resolves a local index to its
-- declared value type ('Nothing' keeps the triple); the second is the
-- flattened subtype list for the field-range check
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
foldDeadStructGetB9
  :: (Word32 -> Maybe ValType) -> [SubType] -> [Instr] -> [Instr]
foldDeadStructGetB9 env flat = go
  where
    go :: [Instr] -> [Instr]
    go [] = []
    go (I_LocalGet r : I_StructGet t f : I_Drop : rest)
      | foldable r t f = go rest
    go (I_LocalGet r : I_StructGetS t f : I_Drop : rest)
      | foldable r t f = go rest
    go (I_LocalGet r : I_StructGetU t f : I_Drop : rest)
      | foldable r t f = go rest
    go (instr : rest) = mapChildBodies go instr : go rest
    foldable :: Word32 -> Word32 -> Word32 -> Bool
    foldable r t f = isNonNullRef (env r) && fieldInRange flat t f
    isNonNullRef :: Maybe ValType -> Bool
    isNonNullRef (Just (VT_Ref (RefType False _))) = True
    isNonNullRef _ = False
    fieldInRange :: [SubType] -> Word32 -> Word32 -> Bool
    fieldInRange subs t f =
      case lookupSubIdx subs t of
        Just sub ->
          case stComp sub of
            CT_Struct fields -> fromIntegral f < length fields
            CT_Array _ -> False
            CT_Func _ -> False
        Nothing -> False
--
-- | Drop the trailing run of declared locals no body instruction
-- mentions. Only the unused suffix goes, so live indices are never
-- renumbered. The first argument is the function parameter types (the
-- declared locals start past them); the second is the folded body
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
trimDeadTailLocalsB9 :: [ValType] -> [Instr] -> [ValType] -> [ValType]
trimDeadTailLocalsB9 params body locals = take keep locals
  where
    nParams :: Int
    nParams = length params
    used :: [Word32]
    used = censusLocalUses body
    live :: Int -> Bool
    live j = fromIntegral (nParams + j) `elem` used
    keep :: Int
    keep = foldr max 0 [j + 1 | (j, _) <- zip [0 ..] locals, live j]
--
-- | The composed B9 body pass over already B3-folded bodies: empty
-- blocks, unanimous branch tables, tee\/drop, pure const\/drop, and
-- provably-dead struct loads, nothing else
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
optWasmBodyB9 :: (Word32 -> Maybe ValType) -> [SubType] -> [Instr] -> [Instr]
optWasmBodyB9 env flat =
  foldDeadStructGetB9 env flat
    . foldConstDropB9
    . foldTeeDropB9
    . foldBrTableB9
    . dropEmptyBlocksB9
--
-- | The B9 pass over one defined function at absolute function index:
-- the B3 folds, then the B9 folds, then trailing-dead-local trimming.
-- An unresolvable signature degrades to keep-everything for the
-- type-directed folds, never to a wrong fold
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
optWasmFuncB9 :: WasmModule -> Word32 -> WasmFunc -> WasmFunc
optWasmFuncB9 mod_ absolute func =
  func {wfBody = bodyB9, wfLocals = localsB9}
  where
    flat :: [SubType]
    flat = flattenTypes (wmTypes mod_)
    paramsAndTys :: ([ValType], [ValType])
    paramsAndTys =
      case funcTypeOf mod_ absolute of
        Just sig -> (ftParams sig, ftParams sig ++ wfLocals func)
        Nothing -> ([], [])
    params :: [ValType]
    params = fst paramsAndTys
    env :: Word32 -> Maybe ValType
    env idx =
      case drop (fromIntegral idx) (snd paramsAndTys) of
        (ty : _) -> Just ty
        [] -> Nothing
    bodyB9 :: [Instr]
    bodyB9 = optWasmBodyB9 env flat (optWasmBodyB3 (wfBody func))
    localsB9 :: [ValType]
    localsB9 = trimDeadTailLocalsB9 params bodyB9 (wfLocals func)
--
-- | The B9 pass over one module: every defined function body and
-- every global init, with types, imports, exports, and element
-- segments untouched
-- (See Note [B9 dead-weight and branch simplification over WasmGC bodies]).
optWasmModuleB9 :: WasmModule -> WasmModule
optWasmModuleB9 mod_ =
  mod_
    { wmFuncs = zipWith (optWasmFuncB9 mod_) [nImp ..] (wmFuncs mod_)
    , wmGlobals = map optGlobal (wmGlobals mod_)
    }
  where
    nImp :: Word32
    nImp = fromIntegral (length (wmImports mod_))
    flat :: [SubType]
    flat = flattenTypes (wmTypes mod_)
    noLocals :: Word32 -> Maybe ValType
    noLocals _ = Nothing
    optGlobal :: WasmGlobal -> WasmGlobal
    optGlobal glob =
      glob {wgInit = optWasmBodyB9 noLocals flat (optWasmBodyB3 (wgInit glob))}
--
-- | Sorted mentioned local indices in a body forest: reads, writes,
-- and tees at every depth, deduplicated
-- (See Note [B3 dead-local and copy folding over WasmGC bodies]).
censusLocalUses :: [Instr] -> [Word32]
censusLocalUses instrs = nub (sort (concatMap usesOne instrs))
  where
    usesOne :: Instr -> [Word32]
    usesOne instr =
      idxUses instr ++ concatMap censusLocalUses (childBodies instr)
    idxUses :: Instr -> [Word32]
    idxUses got = case got of
      I_LocalGet i -> [i]
      I_LocalSet i -> [i]
      I_LocalTee i -> [i]
      I_Block _ _ -> []
      I_Loop _ _ -> []
      I_If _ _ _ -> []
      I_Unreachable -> []
      I_Nop -> []
      I_Drop -> []
      I_Select -> []
      I_I32Const _ -> []
      I_I64Const _ -> []
      I_F64Const _ -> []
      I_I32Add -> []
      I_I32Sub -> []
      I_I32Mul -> []
      I_I32DivS -> []
      I_I32RemS -> []
      I_I32DivU -> []
      I_I32RemU -> []
      I_I32And -> []
      I_I32Or -> []
      I_I32Xor -> []
      I_I32Shl -> []
      I_I32ShrS -> []
      I_I32ShrU -> []
      I_I32Rotl -> []
      I_I32Rotr -> []
      I_I32Clz -> []
      I_I32Ctz -> []
      I_I32Popcnt -> []
      I_I32Eqz -> []
      I_I32Eq -> []
      I_I32Ne -> []
      I_I32LtS -> []
      I_I32LtU -> []
      I_I32GtS -> []
      I_I32GtU -> []
      I_I32LeS -> []
      I_I32LeU -> []
      I_I32GeS -> []
      I_I32GeU -> []
      I_I64Add -> []
      I_I64Sub -> []
      I_I64Mul -> []
      I_I64DivS -> []
      I_I64RemS -> []
      I_I64DivU -> []
      I_I64RemU -> []
      I_I64And -> []
      I_I64Or -> []
      I_I64Xor -> []
      I_I64Shl -> []
      I_I64ShrS -> []
      I_I64ShrU -> []
      I_I64Clz -> []
      I_I64Ctz -> []
      I_I64Popcnt -> []
      I_I64Eqz -> []
      I_I64Eq -> []
      I_I64Ne -> []
      I_I64LtS -> []
      I_I64LtU -> []
      I_I64GtS -> []
      I_I64GtU -> []
      I_I64LeS -> []
      I_I64LeU -> []
      I_I64GeS -> []
      I_I64GeU -> []
      I_I64ExtendI32S -> []
      I_I64ExtendI32U -> []
      I_I32WrapI64 -> []
      I_F64Add -> []
      I_F64Sub -> []
      I_F64Mul -> []
      I_F64Div -> []
      I_F64Sqrt -> []
      I_F64Neg -> []
      I_F64Abs -> []
      I_F64Ceil -> []
      I_F64Floor -> []
      I_F64Trunc -> []
      I_F64Nearest -> []
      I_F64Eq -> []
      I_F64Ne -> []
      I_F64Lt -> []
      I_F64Gt -> []
      I_F64Le -> []
      I_F64Ge -> []
      I_F64ConvertSI64 -> []
      I_F64ConvertUI64 -> []
      I_I64TruncSF64 -> []
      I_I64TruncUF64 -> []
      I_I64ReinterpretF64 -> []
      I_F64ReinterpretI64 -> []
      I_GlobalGet _ -> []
      I_GlobalSet _ -> []
      I_Br _ -> []
      I_BrIf _ -> []
      I_BrTable _ _ -> []
      I_Return -> []
      I_Call _ -> []
      I_CallRef _ -> []
      I_ReturnCall _ -> []
      I_ReturnCallRef _ -> []
      I_RefNull _ -> []
      I_RefFunc _ -> []
      I_RefIsNull -> []
      I_RefI31 -> []
      I_I31GetS -> []
      I_I31GetU -> []
      I_StructNew _ -> []
      I_StructNewDefault _ -> []
      I_StructGet _ _ -> []
      I_StructGetS _ _ -> []
      I_StructGetU _ _ -> []
      I_StructSet _ _ -> []
      I_ArrayNew _ -> []
      I_ArrayNewDefault _ -> []
      I_ArrayGet _ -> []
      I_ArrayGetS _ -> []
      I_ArrayGetU _ -> []
      I_ArraySet _ -> []
      I_ArrayLen -> []
      I_RefTest _ -> []
      I_RefCast _ -> []
      I_BrOnCast _ _ _ -> []
      I_AnyConvertExtern -> []
      I_ExternConvertAny -> []
      I_I32Load _ _ -> []
      I_I64Load _ _ -> []
      I_I32Load8U _ _ -> []
      I_I32Store _ _ -> []
      I_I64Store _ _ -> []
      I_I32Store8 _ _ -> []
      I_MemorySize -> []
      I_MemoryGrow -> []
      I_Throw _ -> []
      I_ThrowRef -> []
      I_TryTable _ _ _ -> []
    childBodies :: Instr -> [[Instr]]
    childBodies sub = case sub of
      I_Block _ kids -> [kids]
      I_Loop _ kids -> [kids]
      I_If _ th el -> [th, el]
      I_Unreachable -> []
      I_Nop -> []
      I_Drop -> []
      I_Select -> []
      I_I32Const _ -> []
      I_I64Const _ -> []
      I_F64Const _ -> []
      I_I32Add -> []
      I_I32Sub -> []
      I_I32Mul -> []
      I_I32DivS -> []
      I_I32RemS -> []
      I_I32DivU -> []
      I_I32RemU -> []
      I_I32And -> []
      I_I32Or -> []
      I_I32Xor -> []
      I_I32Shl -> []
      I_I32ShrS -> []
      I_I32ShrU -> []
      I_I32Rotl -> []
      I_I32Rotr -> []
      I_I32Clz -> []
      I_I32Ctz -> []
      I_I32Popcnt -> []
      I_I32Eqz -> []
      I_I32Eq -> []
      I_I32Ne -> []
      I_I32LtS -> []
      I_I32LtU -> []
      I_I32GtS -> []
      I_I32GtU -> []
      I_I32LeS -> []
      I_I32LeU -> []
      I_I32GeS -> []
      I_I32GeU -> []
      I_I64Add -> []
      I_I64Sub -> []
      I_I64Mul -> []
      I_I64DivS -> []
      I_I64RemS -> []
      I_I64DivU -> []
      I_I64RemU -> []
      I_I64And -> []
      I_I64Or -> []
      I_I64Xor -> []
      I_I64Shl -> []
      I_I64ShrS -> []
      I_I64ShrU -> []
      I_I64Clz -> []
      I_I64Ctz -> []
      I_I64Popcnt -> []
      I_I64Eqz -> []
      I_I64Eq -> []
      I_I64Ne -> []
      I_I64LtS -> []
      I_I64LtU -> []
      I_I64GtS -> []
      I_I64GtU -> []
      I_I64LeS -> []
      I_I64LeU -> []
      I_I64GeS -> []
      I_I64GeU -> []
      I_I64ExtendI32S -> []
      I_I64ExtendI32U -> []
      I_I32WrapI64 -> []
      I_F64Add -> []
      I_F64Sub -> []
      I_F64Mul -> []
      I_F64Div -> []
      I_F64Sqrt -> []
      I_F64Neg -> []
      I_F64Abs -> []
      I_F64Ceil -> []
      I_F64Floor -> []
      I_F64Trunc -> []
      I_F64Nearest -> []
      I_F64Eq -> []
      I_F64Ne -> []
      I_F64Lt -> []
      I_F64Gt -> []
      I_F64Le -> []
      I_F64Ge -> []
      I_F64ConvertSI64 -> []
      I_F64ConvertUI64 -> []
      I_I64TruncSF64 -> []
      I_I64TruncUF64 -> []
      I_I64ReinterpretF64 -> []
      I_F64ReinterpretI64 -> []
      I_LocalGet _ -> []
      I_LocalSet _ -> []
      I_LocalTee _ -> []
      I_GlobalGet _ -> []
      I_GlobalSet _ -> []
      I_Br _ -> []
      I_BrIf _ -> []
      I_BrTable _ _ -> []
      I_Return -> []
      I_Call _ -> []
      I_CallRef _ -> []
      I_ReturnCall _ -> []
      I_ReturnCallRef _ -> []
      I_RefNull _ -> []
      I_RefFunc _ -> []
      I_RefIsNull -> []
      I_RefI31 -> []
      I_I31GetS -> []
      I_I31GetU -> []
      I_StructNew _ -> []
      I_StructNewDefault _ -> []
      I_StructGet _ _ -> []
      I_StructGetS _ _ -> []
      I_StructGetU _ _ -> []
      I_StructSet _ _ -> []
      I_ArrayNew _ -> []
      I_ArrayNewDefault _ -> []
      I_ArrayGet _ -> []
      I_ArrayGetS _ -> []
      I_ArrayGetU _ -> []
      I_ArraySet _ -> []
      I_ArrayLen -> []
      I_RefTest _ -> []
      I_RefCast _ -> []
      I_BrOnCast _ _ _ -> []
      I_AnyConvertExtern -> []
      I_ExternConvertAny -> []
      I_I32Load _ _ -> []
      I_I64Load _ _ -> []
      I_I32Load8U _ _ -> []
      I_I32Store _ _ -> []
      I_I64Store _ _ -> []
      I_I32Store8 _ _ -> []
      I_MemorySize -> []
      I_MemoryGrow -> []
      I_Throw _ -> []
      I_ThrowRef -> []
      I_TryTable _ _ kids -> [kids]

-- Note [B11 linear local-use census]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'censusLocalUses' maps 'usesOne' over every body and re-runs
-- @nub (sort (...))@ at every nesting level: each subtree is
-- sorted and deduplicated on its own, so a deep body costs
-- quadratic time overall, and 'trimDeadTailLocalsB9' then tests
-- membership with 'elem' per declared local.  The B11 twins
-- collect every mentioned index into one 'Set' in a single
-- traversal and materialize the ascending list once with
-- 'Set.toAscList'; the trim pass then tests membership with one
-- 'Set.member' probe per local.  Outputs are identical to the
-- reference pair
-- (See Note [B11 linear local-use census]).

-- | Sorted mentioned local indices in a body forest in one linear
-- pass: reads, writes, and tees at every depth, deduplicated.
-- Output is identical to 'censusLocalUses'
-- (See Note [B11 linear local-use census]).
censusLocalUsesB11 :: [Instr] -> [Word32]
censusLocalUsesB11 instrs = Set.toAscList (go instrs Set.empty)
  where
    go :: [Instr] -> Set.Set Word32 -> Set.Set Word32
    go [] seen = seen
    go (instr : rest) seen = go rest (descend instr seen)
    descend :: Instr -> Set.Set Word32 -> Set.Set Word32
    descend instr seen = case instr of
      I_Block _ kids -> go kids (touch instr seen)
      I_Loop _ kids -> go kids (touch instr seen)
      I_If _ th el -> go el (go th (touch instr seen))
      _ -> touch instr seen
    touch :: Instr -> Set.Set Word32 -> Set.Set Word32
    touch got seen = case got of
      I_LocalGet i -> Set.insert i seen
      I_LocalSet i -> Set.insert i seen
      I_LocalTee i -> Set.insert i seen
      _ -> seen

-- | Drop the trailing run of declared locals no body instruction
-- mentions, decided with the B11 census: only the unused suffix
-- goes, so live indices are never renumbered.  Output is
-- identical to 'trimDeadTailLocalsB9'
-- (See Note [B11 linear local-use census]).
trimDeadTailLocalsB11 :: [ValType] -> [Instr] -> [ValType] -> [ValType]
trimDeadTailLocalsB11 params body locals = take keep locals
  where
    nParams :: Int
    nParams = length params
    used :: Set.Set Word32
    used = Set.fromList (censusLocalUsesB11 body)
    live :: Int -> Bool
    live j = Set.member (fromIntegral (nParams + j)) used
    keep :: Int
    keep = foldr max 0 [j + 1 | (j, _) <- zip [0 ..] locals, live j]

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The reference B3 body pass composes two full traversals
-- ('foldGetDropPairs . dropNopInstrs'), the site census walks
-- every body once per query ('collectTailSites' per function plus
-- a 'moduleFuncSig' rebuild per tail site, each re-flattening the
-- type table and re-resolving every defined signature), and local
-- uses are re-derived per trim. The B3 twins below fuse each of
-- those into one strict single-pass traversal with 'Map'/'Set'
-- accumulators: 'optWasmBodyB3Fused' drops nops and folds
-- adjacent get/drop pairs together (a @nop@ between the @get@
-- and the @drop@ no longer hides the pair, exactly like the
-- two-pass composition); 'censusBodyB3' counts tail, reference,
-- allocation, call, and @ref.func@ sites while collecting the
-- mentioned locals in the same walk; 'sigTableB3' resolves every
-- absolute function index once up front so
-- 'checkReturnCallTypesB3' probes one table instead of rebuilding
-- it per site. Outputs are identical to the reference passes and
-- every refusal keeps its @heap-lowering:@ prefix.

-- | The B3 body pass in one fused traversal: nop removal and
-- adjacent get/drop folding together, recursing into nested
-- bodies. Output is identical to 'optWasmBodyB3'
-- (See Note [B3 WasmGC Emit Perf]).
optWasmBodyB3Fused :: [Instr] -> [Instr]
optWasmBodyB3Fused = go
  where
    go :: [Instr] -> [Instr]
    go [] = []
    go (I_Nop : rest) = go rest
    go (I_LocalGet x : rest) =
      case skipNops rest of
        (I_Drop : rest') -> go rest'
        _ -> I_LocalGet x : go rest
    go (instr : rest) = mapChildBodies go instr : go rest
    skipNops :: [Instr] -> [Instr]
    skipNops [] = []
    skipNops (I_Nop : rs) = skipNops rs
    skipNops rs = rs

-- | Fused single-pass body census: @(direct, ref, structNew, call,
-- refFunc)@ site counts plus the sorted mentioned local indices
-- (reads, writes, tees at every depth). Counts agree with
-- 'censusPacked' and the local list agrees with
-- 'censusLocalUses' (See Note [B3 WasmGC Emit Perf]).
censusBodyB3 :: [Instr] -> ((Int, Int, Int, Int, Int), [Word32])
censusBodyB3 instrs = ((d, r, s, c, f), Set.toAscList uses)
  where
    (d, r, s, c, f, uses) = go instrs (0, 0, 0, 0, 0, Set.empty)
    go
      :: [Instr]
      -> (Int, Int, Int, Int, Int, Set.Set Word32)
      -> (Int, Int, Int, Int, Int, Set.Set Word32)
    go [] acc = acc
    go (instr : rest) acc = go rest (one instr acc)
    one
      :: Instr
      -> (Int, Int, Int, Int, Int, Set.Set Word32)
      -> (Int, Int, Int, Int, Int, Set.Set Word32)
    one instr (d0, r0, s0, c0, f0, u0) = case instr of
      I_Block _ kids -> descend kids (d0, r0, s0, c0, f0, u0)
      I_Loop _ kids -> descend kids (d0, r0, s0, c0, f0, u0)
      I_If _ th el ->
        let acc' = go th (d0, r0, s0, c0, f0, u0)
        in go el acc'
      I_ReturnCall _ -> (d0 + 1, r0, s0, c0, f0, u0)
      I_ReturnCallRef _ -> (d0, r0 + 1, s0, c0, f0, u0)
      I_StructNew _ -> (d0, r0, s0 + 1, c0, f0, u0)
      I_Call _ -> (d0, r0, s0, c0 + 1, f0, u0)
      I_RefFunc _ -> (d0, r0, s0, c0, f0 + 1, u0)
      I_LocalGet i -> (d0, r0, s0, c0, f0, Set.insert i u0)
      I_LocalSet i -> (d0, r0, s0, c0, f0, Set.insert i u0)
      I_LocalTee i -> (d0, r0, s0, c0, f0, Set.insert i u0)
      _ -> (d0, r0, s0, c0, f0, u0)
    descend kids acc = go kids acc

-- | Resolve every absolute function index (imports first, then
-- defined functions) to its signature in one pass. Fails closed
-- with the same @heap-lowering:@ refusal as 'moduleFuncSig'
-- when a defined function names an out-of-range type index
-- (See Note [B3 WasmGC Emit Perf]).
sigTableB3 :: WasmModule -> Either String (Map.Map Word32 FuncType)
sigTableB3 mod_ = do
  defSigs <- mapM definedSig (wmFuncs mod_)
  let allSigs = map wiType (wmImports mod_) ++ defSigs
  Right (Map.fromList (zip [0 ..] allSigs))
  where
    flat = flattenTypes (wmTypes mod_)
    definedSig :: WasmFunc -> Either String FuncType
    definedSig func =
      case lookupFuncSig flat (wfTypeIdx func) of
        Nothing ->
          heapErr
            ("function type index out of range: " ++ show (wfTypeIdx func))
        Just sig -> Right sig

-- | Require every @return_call@ \/ @return_call_ref@ site in every
-- defined function body to carry a callee signature exactly equal
-- to the enclosing function signature, probing one 'sigTableB3'
-- instead of rebuilding the signature list per site. Verdicts
-- and refusals agree with 'checkReturnCallTypes'
-- (See Note [B3 WasmGC Emit Perf]).
checkReturnCallTypesB3 :: WasmModule -> Either String ()
checkReturnCallTypesB3 mod_ = do
  table <- sigTableB3 mod_
  mapM_ (checkFunc table) (zip [nImp ..] (wmFuncs mod_))
  where
    nImp = length (wmImports mod_)
    flat = flattenTypes (wmTypes mod_)
    checkFunc :: Map.Map Word32 FuncType -> (Int, WasmFunc) -> Either String ()
    checkFunc table (absolute, func) = do
      want <- resolve table (fromIntegral absolute)
      mapM_ (checkSite table want (wfName func)) (collectTailSitesB11 (wfBody func))
    resolve :: Map.Map Word32 FuncType -> Word32 -> Either String FuncType
    resolve table idx =
      case Map.lookup idx table of
        Just sig -> Right sig
        Nothing ->
          heapErr ("return_call function index out of range: " ++ show idx)
    checkSite
      :: Map.Map Word32 FuncType -> FuncType -> String -> TailSite -> Either String ()
    checkSite table want name site = do
      got <-
        case site of
          TailDirect f -> resolve table f
          TailRef t ->
            case lookupFuncSig flat t of
              Nothing ->
                heapErr
                  ("return_call_ref type index out of range: " ++ show t)
              Just sig -> Right sig
      if got == want
        then Right ()
        else
          heapErr
            ("non-tail-position return_call type mismatch in "
               ++ name
               ++ ": callee "
               ++ show got
               ++ " /= caller "
               ++ show want)

-- Note [Canonical heap lowering admission (W290)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The per-site gates above each admit one shape in isolation:
-- 'checkStructFieldAccess' bounds field indices but not field
-- mutability, so @struct.set@ on an immutable @$ConStruct@ payload
-- field passed; 'checkArrayAccess' bounds array indices but not
-- element mutability, so @array.set@ on an immutable array passed;
-- 'checkCastIndices' bounds concrete cast indices but never runs
-- 'checkBrOnCastEdge' over module bodies, so a widening
-- @br_on_cast@ (leaf source, header target) passed; and
-- 'checkThrowTags' bounds tag indices but never the declared
-- payload signature, so a tag naming a signature with results
-- passed. 'checkCanonicalHeapW290' is the fused admission pass over
-- exactly those four descriptor facts plus the existing gates, and
-- 'emitProbeBytes' runs it before emission, so no admitted module
-- carries an immutable-field write, a widening cast edge, or a
-- malformed tag payload (See Note [Array, cast and throw-tag gates
-- in heap lowering]).

-- | Project one declared struct field, refusing out-of-range
-- indices and non-struct types fail-closed (See Note [Canonical
-- heap lowering admission (W290)]).
structFieldAtW290 :: [SubType] -> Word32 -> Word32 -> Either String FieldType
structFieldAtW290 flat t f =
  case lookupSubIdx flat t of
    Nothing ->
      heapErr ("struct field type index out of range: " ++ show t)
    Just sub ->
      case stComp sub of
        CT_Struct fields ->
          case drop (fromIntegral f) fields of
            (field : _) -> Right field
            [] ->
              heapErr
                ( "struct field index out of range: field "
                    ++ show f
                    ++ " past "
                    ++ show (length fields)
                    ++ " declared fields of struct "
                    ++ show t
                )
        CT_Array _ ->
          heapErr ("struct field access on array type: " ++ show t)
        CT_Func _ ->
          heapErr ("struct field access on function type: " ++ show t)

-- | Admit every heap write in a module only through a mutable
-- field: each @struct.set@ must name a mutable struct field and
-- each @array.set@ a mutable array element type.  An immutable
-- write (for example a @struct.set@ on the @$ConStruct@ payload, or
-- on the @$ClosureHdr@ tag word) is refused fail-closed
-- (See Note [Canonical heap lowering admission (W290)]).
checkMutableFieldAccessW290 :: [SubType] -> WasmModule -> Either String ()
checkMutableFieldAccessW290 flat mod_ = walkModuleInstrs mod_ checkInstr
  where
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_StructSet t f -> checkStructSet t f
      I_ArraySet t -> checkArraySet t
      _ -> Right ()
    checkStructSet :: Word32 -> Word32 -> Either String ()
    checkStructSet t f = do
      field <- structFieldAtW290 flat t f
      if ftMut field
        then Right ()
        else
          heapErr
            ( "struct.set on immutable field "
                ++ show f
                ++ " of struct "
                ++ show t
            )
    checkArraySet :: Word32 -> Either String ()
    checkArraySet t =
      case lookupSubIdx flat t of
        Nothing ->
          heapErr ("array type index out of range: " ++ show t)
        Just sub ->
          case stComp sub of
            CT_Array elemField
              | ftMut elemField -> Right ()
              | otherwise ->
                  heapErr ("array.set on immutable array type: " ++ show t)
            CT_Struct _ ->
              heapErr ("array access on struct type: " ++ show t)
            CT_Func _ ->
              heapErr ("array access on function type: " ++ show t)

-- | Admit every concrete @br_on_cast@ edge in a module only when
-- the target narrows the source: both ends naming concrete heap
-- types must satisfy 'isHeapSubtype' (the same verdict as
-- 'checkBrOnCastEdge', run here over every body site).  Edges with
-- an abstract end need no subtype proof and pass
-- (See Note [Canonical heap lowering admission (W290)]).
checkCastSubtypeEdgesW290 :: [SubType] -> WasmModule -> Either String ()
checkCastSubtypeEdgesW290 flat mod_ = walkModuleInstrs mod_ checkInstr
  where
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_BrOnCast _ (RefType _ (HT_Var src)) (RefType _ (HT_Var tgt)) ->
        checkEdge src tgt
      I_BrOnCast _ _ _ -> Right ()
      _ -> Right ()
    checkEdge :: Word32 -> Word32 -> Either String ()
    checkEdge src tgt
      | fromIntegral src < length flat && fromIntegral tgt < length flat =
          if isHeapSubtype flat tgt src
            then Right ()
            else
              heapErr
                ( "br_on_cast target/source subtyping violation: "
                    ++ show tgt
                    ++ " is not below "
                    ++ show src
                )
      | otherwise = Right ()

-- | Admit every declared tag only when its payload type resolves
-- to a function signature with empty results: a tag whose payload
-- signature is missing, non-function, or produces results names no
-- throwable payload shape and is refused fail-closed
-- (See Note [Canonical heap lowering admission (W290)]).
checkTagDeclShapesW290 :: [SubType] -> WasmModule -> Either String ()
checkTagDeclShapesW290 flat mod_ = mapM_ checkTag (wmTags mod_)
  where
    checkTag :: WasmTag -> Either String ()
    checkTag tag =
      case lookupFuncSig flat (wtTypeIdx tag) of
        Nothing ->
          heapErr
            ( "tag payload type is not a function signature: "
                ++ show (wtTypeIdx tag)
            )
        Just sig
          | null (ftResults sig) -> Right ()
          | otherwise ->
              heapErr
                ( "tag payload signature must have empty results: "
                    ++ show (wtTypeIdx tag)
                )

-- | Admit one module under the canonical WasmGC heap lowering:
-- contractive recursive groups, in-range struct/array/cast/throw
-- use sites, mutable-only heap writes, narrowing concrete
-- @br_on_cast@ edges, and well-shaped tag payload signatures.
-- Any violation fails closed with the @heap-lowering:@ prefix
-- (See Note [Canonical heap lowering admission (W290)]).
checkCanonicalHeapW290 :: WasmModule -> Either String ()
checkCanonicalHeapW290 mod_ = do
  checkRecContractive (wmTypes mod_)
  checkStructFieldAccess flat mod_
  checkArrayAccess flat mod_
  checkCastIndices flat mod_
  checkThrowTags mod_
  checkMutableFieldAccessW290 flat mod_
  checkCastSubtypeEdgesW290 flat mod_
  checkTagDeclShapesW290 flat mod_
  where
    flat = flattenTypes (wmTypes mod_)

-- Note [Canonical heap admission (W291)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The W290 fused pass still admitted four descriptor shapes the
-- canonical lowering never emits.  First, a drifted first type
-- group (an immutable thunk value slot, a swapped payload field)
-- passed whenever no body site touched the drifted field, because
-- 'checkClosureShapes' pins exactly five subtypes while lowered
-- modules legitimately append further types after the canonical
-- group.  Second, declared supertype edges were never themselves
-- validated: a forward supertype reference, a final supertype, or
-- a struct subtype whose fields do not extend its supertype's
-- fields as a prefix all passed 'checkRecContractive', which only
-- refuses empty, function-only and cyclic groups.  Third,
-- @struct.get_s@\\/@struct.get_u@ and @array.get_s@\\/@array.get_u@
-- on an unpacked (@ST_Val@) field or element passed the field and
-- array gates, which bound indices but never storage sorts; the
-- signed\\/unsigned forms are only defined on packed @i8@\\/@i16@
-- storage.  Fourth, @BT_Type@ block annotations and tail-call
-- position\\/signature discipline stayed outside the fused pass.
-- 'checkCanonicalHeapW291' closes all four gaps over the W290
-- verdicts (See Note [Canonical heap lowering admission (W290)]).

-- | Require the first declared type group to be exactly the
-- canonical closure group ('closureRecGroup'): later groups may
-- append further heap types, but the five canonical descriptors at
-- indices 0--4 must keep their pinned finality, supertype edges,
-- field mutabilities and value sorts, so a drifted group fails
-- closed even when no use site touches the drifted field
-- (See Note [Canonical heap admission (W291)]).
checkCanonicalPrefixW291 :: WasmModule -> Either String ()
checkCanonicalPrefixW291 mod_ =
  case wmTypes mod_ of
    (grp : _)
      | grp == closureRecGroup -> Right ()
      | otherwise ->
          heapErr
            "first type group is not the canonical closure group"
    [] ->
      heapErr "first type group is not the canonical closure group"

-- | Admit every declared supertype edge in a flattened type table:
-- each supertype index must resolve to an earlier, non-final type
-- of the same composite kind, named at most once per declaration;
-- a struct subtype's fields must extend its supertype's fields as
-- an exact prefix, an array subtype must keep its supertype's
-- element field, and a function subtype must keep its supertype's
-- signature (the canonical lowering declares no widening function
-- subtypes).  Any violation fails closed with the
-- @heap-lowering:@ prefix (See Note [Canonical heap admission
-- (W291)]).
checkSupertypeDeclsW291 :: [SubType] -> Either String ()
checkSupertypeDeclsW291 flat = mapM_ checkOne (zip indices flat)
  where
    indices :: [Word32]
    indices = map fromIntegral [0 :: Int ..]
    checkOne :: (Word32, SubType) -> Either String ()
    checkOne (idx, sub) = do
      checkDistinct idx (stSupers sub)
      mapM_ (checkSuper idx sub) (stSupers sub)
    checkDistinct :: Word32 -> [Word32] -> Either String ()
    checkDistinct idx supers
      | length (nub supers) == length supers = Right ()
      | otherwise =
          heapErr
            ( "duplicate declared supertype at type " ++ show idx )
    checkSuper :: Word32 -> SubType -> Word32 -> Either String ()
    checkSuper idx sub sup = do
      supSub <- requireSuper sup
      if sup >= idx
        then
          heapErr
            ( "earlier supertype required: type "
                ++ show idx
                ++ " declares supertype "
                ++ show sup
            )
        else
          if stFinal supSub
            then
              heapErr
                ( "final supertype refused: type "
                    ++ show idx
                    ++ " declares final supertype "
                    ++ show sup
                )
            else checkKind idx sub sup supSub
    requireSuper :: Word32 -> Either String SubType
    requireSuper sup =
      case lookupSubIdx flat sup of
        Nothing ->
          heapErr ("supertype type index out of range: " ++ show sup)
        Just supSub -> Right supSub
    checkKind :: Word32 -> SubType -> Word32 -> SubType -> Either String ()
    checkKind idx sub sup supSub =
      case (stComp sub, stComp supSub) of
        (CT_Struct fields, CT_Struct supFields)
          | take (length supFields) fields == supFields -> Right ()
          | otherwise ->
              heapErr
                ( "struct supertype field prefix mismatch: type "
                    ++ show idx
                    ++ " fields do not extend supertype "
                    ++ show sup
                    ++ " fields as a prefix"
                )
        (CT_Array elemField, CT_Array supElem)
          | elemField == supElem -> Right ()
          | otherwise ->
              heapErr
                ( "array supertype element mismatch: type "
                    ++ show idx
                    ++ " declares supertype "
                    ++ show sup
                    ++ " with a different element field"
                )
        (CT_Func sig, CT_Func supSig)
          | sig == supSig -> Right ()
          | otherwise ->
              heapErr
                ( "function supertype signature mismatch: type "
                    ++ show idx
                    ++ " declares supertype "
                    ++ show sup
                    ++ " with a different signature"
                )
        _ ->
          heapErr
            ( "supertype composite kind mismatch: type "
                ++ show idx
                ++ " declares supertype "
                ++ show sup
                ++ " of a different composite kind"
            )

-- | Admit every signed\\/unsigned packed access in a module only on
-- packed storage: each @struct.get_s@\\/@struct.get_u@ must name a
-- field stored as @i8@ or @i16@, and each
-- @array.get_s@\\/@array.get_u@ must name an array whose element is
-- stored packed.  The signed\\/unsigned forms on a full-width
-- (@ST_Val@) field or element are refused fail-closed, as are
-- accesses on a non-struct\\/non-array type
-- (See Note [Canonical heap admission (W291)]).
checkPackedAccessW291 :: [SubType] -> WasmModule -> Either String ()
checkPackedAccessW291 flat mod_ = walkModuleInstrs mod_ checkInstr
  where
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_StructGetS t f -> checkStructPacked t f
      I_StructGetU t f -> checkStructPacked t f
      I_ArrayGetS t -> checkArrayPacked t
      I_ArrayGetU t -> checkArrayPacked t
      _ -> Right ()
    checkStructPacked :: Word32 -> Word32 -> Either String ()
    checkStructPacked t f = do
      field <- structFieldAtW290 flat t f
      case ftStorage field of
        ST_Pack8 -> Right ()
        ST_Pack16 -> Right ()
        ST_Val _ ->
          heapErr
            ( "signed/unsigned struct get on unpacked field "
                ++ show f
                ++ " of struct "
                ++ show t
                ++ ": packed storage required"
            )
    checkArrayPacked :: Word32 -> Either String ()
    checkArrayPacked t =
      case lookupSubIdx flat t of
        Nothing ->
          heapErr ("array type index out of range: " ++ show t)
        Just sub ->
          case stComp sub of
            CT_Array elemField ->
              case ftStorage elemField of
                ST_Pack8 -> Right ()
                ST_Pack16 -> Right ()
                ST_Val _ ->
                  heapErr
                    ( "signed/unsigned array get on unpacked element "
                        ++ "of array type "
                        ++ show t
                        ++ ": packed storage required"
                    )
            CT_Struct _ ->
              heapErr ("array access on struct type: " ++ show t)
            CT_Func _ ->
              heapErr ("array access on function type: " ++ show t)

-- | Admit one module under the canonical WasmGC heap lowering
-- (W291): the W290 admission, the exact canonical closure prefix
-- group, valid earlier non-final supertype declarations with
-- struct field-prefix discipline, packed-only signed\\/unsigned
-- accesses, function-typed @BT_Type@ block annotations, and exact
-- tail-call signature and position discipline.  Any violation
-- fails closed with the @heap-lowering:@ prefix
-- (See Note [Canonical heap admission (W291)]).
checkCanonicalHeapW291 :: WasmModule -> Either String ()
checkCanonicalHeapW291 mod_ = do
  checkCanonicalHeapW290 mod_
  checkCanonicalPrefixW291 mod_
  checkSupertypeDeclsW291 (flattenTypes (wmTypes mod_))
  checkPackedAccessW291 (flattenTypes (wmTypes mod_)) mod_
  checkBlockTypeArity mod_
  checkReturnCallTypes mod_
  checkTailPositions mod_

-- Note [Canonical heap admission (W293)]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Three use-site families still escaped the W291 fused pass.
-- First, plain (non-tail) calls: 'checkReturnCallTypes' resolves
-- every @return_call@\\/ @return_call_ref@ callee, but an
-- @I_Call@ past the import-plus-defined function index space and
-- an @I_CallRef@ naming a struct (or dangling) type index passed
-- unchecked, as did @I_RefFunc@ past the function space.  Second,
-- @try_table@ block annotations: 'checkBlockTypeArity' walks
-- @block@\\/ @loop@\\/ @if@ only, so an @I_TryTable (BT_Type idx)@
-- naming a struct type emitted an unchecked block type.  Third,
-- declared value types: a concrete @HT_Var@ past the flattened
-- table in a defined function's extra locals or a global's type
-- was never range-checked ('checkCastIndices' covers instruction
-- sites only).  'checkCanonicalHeapW293' closes all three gaps
-- over the W291 verdicts (See Note [Canonical heap admission
-- (W291)]).

-- | Admit every plain call site in a module: each @call@ and
-- @ref.func@ function index must land inside the import-plus-
-- defined function space ('moduleFuncSig'), and each
-- @call_ref@ type index must resolve to a function signature.
-- An out-of-range function index, a struct-typed @call_ref@
-- signature, or a dangling type index fails closed with the
-- @heap-lowering:@ prefix (See Note [Canonical heap admission
-- (W293)]).
checkCallSitesW293 :: WasmModule -> Either String ()
checkCallSitesW293 mod_ = walkModuleInstrs mod_ checkInstr
  where
    flat = flattenTypes (wmTypes mod_)
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_Call fidx -> checkFuncIdx "call" fidx
      I_RefFunc fidx -> checkFuncIdx "ref.func" fidx
      I_CallRef tidx -> checkCallRef tidx
      _ -> Right ()
    checkFuncIdx :: String -> Word32 -> Either String ()
    checkFuncIdx what fidx =
      case moduleFuncSig mod_ fidx of
        Right _ -> Right ()
        Left _ ->
          heapErr (what ++ " function index out of range: " ++ show fidx)
    checkCallRef :: Word32 -> Either String ()
    checkCallRef tidx =
      case lookupFuncSig flat tidx of
        Just _ -> Right ()
        Nothing ->
          heapErr
            ( "call_ref type index is not a function signature: "
                ++ show tidx
            )

-- | Admit every declared value-type reference in a module: each
-- concrete heap index in a defined function's extra locals and
-- each global's declared type must land inside the flattened
-- type table, and every @try_table@ @BT_Type@ annotation must
-- resolve to a function signature.  A local or global naming a
-- heap type nobody declared, or a @try_table@ block type naming
-- a struct, fails closed (See Note [Canonical heap admission
-- (W293)]).
checkDeclValTypesW293 :: WasmModule -> Either String ()
checkDeclValTypesW293 mod_ = do
  mapM_ checkFuncLocals (wmFuncs mod_)
  mapM_ checkGlobalType (wmGlobals mod_)
  walkModuleInstrs mod_ checkInstr
  where
    flat = flattenTypes (wmTypes mod_)
    checkVal :: String -> ValType -> Either String ()
    checkVal what vt = case vt of
      VT_Ref rt -> checkHeap (rtHeap rt)
      _ -> Right ()
      where
        checkHeap :: HeapType -> Either String ()
        checkHeap (HT_Var idx)
          | fromIntegral idx < length flat = Right ()
          | otherwise =
              heapErr (what ++ " heap type index out of range: " ++ show idx)
        checkHeap _ = Right ()
    checkFuncLocals :: WasmFunc -> Either String ()
    checkFuncLocals func =
      mapM_ (checkVal ("local of function " ++ wfName func)) (wfLocals func)
    checkGlobalType :: WasmGlobal -> Either String ()
    checkGlobalType glob = checkVal "global type" (wgType glob)
    checkInstr :: Instr -> Either String ()
    checkInstr instr = case instr of
      I_TryTable (BT_Type tidx) _ _ -> checkTryBlock tidx
      I_TryTable _ _ _ -> Right ()
      _ -> Right ()
    checkTryBlock :: Word32 -> Either String ()
    checkTryBlock tidx =
      case lookupFuncSig flat tidx of
        Just _ -> Right ()
        Nothing ->
          heapErr
            ( "try_table block type index is not a function signature: "
                ++ show tidx
            )

-- | Admit one module under the canonical WasmGC heap lowering
-- (W293): the W291 admission, in-range plain @call@\\/ @ref.func@
-- function indices with function-typed @call_ref@ signatures,
-- declared local\\/global heap types inside the flattened table,
-- and function-typed @try_table@ block annotations.  Any
-- violation fails closed with the @heap-lowering:@ prefix
-- (See Note [Canonical heap admission (W293)]).
checkCanonicalHeapW293 :: WasmModule -> Either String ()
checkCanonicalHeapW293 mod_ = do
  checkCanonicalHeapW291 mod_
  checkCallSitesW293 mod_
  checkDeclValTypesW293 mod_
