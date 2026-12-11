{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Canonical WasmGC @rec@ type-group closure layout over real MSTG lowering.
--
-- 'layoutClosureModule' lowers a closed 'MstgModule' through the genuine
-- 'MstgToWasmGc.compileModule' pipeline (never a hand-written emitter) and
-- exposes the canonical closure encoding as data: the leading @rec@ group
-- holding the @FUN@ (@$Closure@, index 0) and @THUNK@ (@$Thunk@, index 1)
-- struct descriptors, per-tycon @CON@ (@$Ty_@\/@$Con_@) descriptors, the
-- RTT\/subtyping edges (@stSupers@), and the tail-call lowering census
-- (@return_call@\/@return_call_ref@ sites from 'MstgToWasmGc').
--
-- 'emitAndVerify' serialises with 'WasmGcBinaryWriter.writeWasm' and runs
-- both structural verifiers ('WasmGcVerifier.verifyWasmModule' on the AST
-- and 'WasmGcVerifier.verifyWasmGcBytes' on the LEB128\/section framing),
-- failing closed with the uniform @refuse-wasmgc:@\/@verify-wasmgc:@
-- prefixes. 'probeExternalValidatorNames' reports which external
-- validators (@wasmtime@, @wasm-tools@) are present on @PATH@; execution
-- lives in the slice check so this module stays pure.
module WasmGcClosureLayout
  ( ClosureKind (..)
  , ClosureDesc (..)
  , ClosureLayout (..)
  , AdtConDesc (..)
  , AdtGroupDesc (..)
  , DispatchCensus (..)
  , closureKindCounts
  , fieldHistogram
  , censusPacked
  , layoutCensusB3
  , layoutClosureModule
  , emitAndVerify
  , probeExternalValidatorNames
  , maxClosureFields
  , checkClosureFieldCounts
  , adtGroupsOf
  , dispatchCensus
  , callTableIdxs
  , checkCallTable
  , checkModuleFieldLayout
  , checkCanonicalLayout
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as B
import Data.List (nub, sort)
import Data.Word (Word32)

import MstgAst
  ( MstgConLayout (..)
  , MstgDataCon (..)
  , MstgIdent
  , MstgModule (..)
  , MstgTyCon (..)
  , TargetProfile
  )
import MstgToWasmGc (compileModule)
import WasmGcAst
  ( CatchClause (..)
  , CompositeType (..)
  , FieldType (..)
  , HeapType (..)
  , Instr (..)
  , RefType (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  , WasmElem (..)
  , WasmFunc (..)
  , WasmModule (..)
  , WasmModuleSummary (..)
  , checkSubTypeLayout
  , flattenTypes
  )
import WasmGcBinaryWriter (writeWasmEither)
import WasmGcVerifier (verifyWasmGcBytes, verifyWasmModule)

-- | Closure descriptor kinds in the canonical @rec@ group encoding:
-- 'CK_Fun' covers @FUN@ descriptors (the root @$Closure@ struct at
-- flattened index 0 and every plain function signature), 'CK_Con' covers
-- @CON@ descriptors (per-tycon @$Ty_@\/@$Con_@ structs, @$MutVar@, and
-- bulk-data arrays such as @ByteArr@), and 'CK_Thunk' covers the @THUNK@
-- descriptor (@$Thunk@ at flattened index 1).
data ClosureKind
  = CK_Fun
  | CK_Con
  | CK_Thunk
  deriving (Eq, Show)

-- | One flattened subtype viewed as a closure descriptor: its index,
-- kind, struct\/array field count (0 for function signatures), and
-- declared supertype edges (the RTT\/subtyping backbone).
data ClosureDesc = ClosureDesc
  { cdIndex :: Word32
  , cdKind :: ClosureKind
  , cdFields :: Int
  , cdSupers :: [Word32]
  } deriving (Eq, Show)

-- | Canonical layout census for one lowered module.
data ClosureLayout = ClosureLayout
  { clRecGroups :: Int
  , clFlatTypes :: Int
  , clDescs :: [ClosureDesc]
  , clTailCalls :: Int
  , clTailRefCalls :: Int
  , clStructNews :: Int
  , clElemFuncs :: [Word32]
  } deriving (Eq, Show)

-- | Classify one flattened subtype. Indices 0 and 1 are the root @$Closure@
-- (@FUN@) and @$Thunk@ (@THUNK@) descriptors; every other struct or array
-- is a @CON@ descriptor and every function signature is @FUN@.
classify :: Word32 -> SubType -> ClosureDesc
classify idx sub =
  ClosureDesc idx kind fields (stSupers sub)
  where
    fields = case stComp sub of
      CT_Struct fs -> length fs
      CT_Array _ -> 1
      CT_Func _ -> 0
    kind = case stComp sub of
      CT_Func _ -> CK_Fun
      CT_Array _ -> CK_Con
      CT_Struct _
        | idx == 0 -> CK_Fun
        | idx == 1 -> CK_Thunk
        | otherwise -> CK_Con

-- | Count tail-call and allocation sites in one instruction tree.
census :: [Instr] -> (Int, Int, Int)
census = foldr (add . one) (0, 0, 0)
  where
    add (a, b, c) (x, y, z) = (a + x, b + y, c + z)
    one :: Instr -> (Int, Int, Int)
    one instr = case instr of
      I_ReturnCall _ -> (1, 0, 0)
      I_ReturnCallRef _ -> (0, 1, 0)
      I_StructNew _ -> (0, 0, 1)
      I_Block _ xs -> census xs
      I_Loop _ xs -> census xs
      I_If _ xs ys -> add (census xs) (census ys)
      I_TryTable _ _ xs -> census xs
      _ -> (0, 0, 0)

-- Note [B3 closure packing census]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The 'census' triple counts only tail-call and allocation sites. The B3
-- packing census ('censusPacked') additionally counts plain 'I_Call' and
-- 'I_RefFunc' sites so element-segment coverage and call density fall out
-- of one traversal, while 'closureKindCounts' and 'fieldHistogram' pack
-- the descriptor census into kind totals and a sorted field-count
-- histogram for density checks. All three are pure projections of the
-- repaired path: they never alter lowering or emission.
-- See Note [B3 closure packing census].
--
-- | Count @(FUN, CON, THUNK)@ descriptors in a layout
-- (See Note [B3 closure packing census]).
closureKindCounts :: ClosureLayout -> (Int, Int, Int)
closureKindCounts lay = foldr add (0, 0, 0) (map cdKind (clDescs lay))
  where
    add :: ClosureKind -> (Int, Int, Int) -> (Int, Int, Int)
    add CK_Fun (funs, cons, thunks) = (funs + 1, cons, thunks)
    add CK_Con (funs, cons, thunks) = (funs, cons + 1, thunks)
    add CK_Thunk (funs, cons, thunks) = (funs, cons, thunks + 1)

-- | Sorted @(fieldCount, multiplicity)@ histogram over the layout
-- descriptors (See Note [B3 closure packing census]).
fieldHistogram :: ClosureLayout -> [(Int, Int)]
fieldHistogram lay = countRuns (sort (map cdFields (clDescs lay)))
  where
    countRuns :: [Int] -> [(Int, Int)]
    countRuns [] = []
    countRuns (n : ns) =
      let (same, rest) = span (== n) ns
       in (n, 1 + length same) : countRuns rest

-- | Packed site census over an instruction tree: tail calls, tail
-- reference calls, struct allocations, plain calls, and @ref.func@
-- sites, recursing through block\/loop\/if bodies exactly like
-- 'census' (See Note [B3 closure packing census]).
censusPacked :: [Instr] -> (Int, Int, Int, Int, Int)
censusPacked = foldr (add . one) (0, 0, 0, 0, 0)
  where
    add :: (Int, Int, Int, Int, Int) -> (Int, Int, Int, Int, Int) -> (Int, Int, Int, Int, Int)
    add (a, b, c, d, e) (x, y, z, u, v) = (a + x, b + y, c + z, d + u, e + v)
    one :: Instr -> (Int, Int, Int, Int, Int)
    one instr = case instr of
      I_ReturnCall _ -> (1, 0, 0, 0, 0)
      I_ReturnCallRef _ -> (0, 1, 0, 0, 0)
      I_StructNew _ -> (0, 0, 1, 0, 0)
      I_Call _ -> (0, 0, 0, 1, 0)
      I_RefFunc _ -> (0, 0, 0, 0, 1)
      I_Block _ xs -> censusPacked xs
      I_Loop _ xs -> censusPacked xs
      I_If _ xs ys -> add (censusPacked xs) (censusPacked ys)
      I_TryTable _ _ xs -> censusPacked xs
      _ -> (0, 0, 0, 0, 0)

-- Note [B3 WasmGC Emit Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'closureKindCounts' folds the descriptor list once and
-- 'fieldHistogram' sorts it again for the histogram: two
-- traversals of the same list. 'layoutCensusB3' fuses both into
-- one strict pass, threading the @(FUN, CON, THUNK)@ totals and
-- the field-count multiplicities through a single strict tail
-- recursion; the histogram materializes in ascending order from
-- that one pass.
-- Outputs agree with the two reference projections on every
-- layout.

-- | Fused single-pass layout census: @(FUN, CON, THUNK)@ totals
-- plus the ascending @(fieldCount, multiplicity)@ histogram,
-- agreeing with 'closureKindCounts' and 'fieldHistogram'
-- (See Note [B3 WasmGC Emit Perf]).
layoutCensusB3 :: ClosureLayout -> ((Int, Int, Int), [(Int, Int)])
layoutCensusB3 lay = ((funs, cons, thunks), hist)
  where
    (funs, cons, thunks, counts) = go (clDescs lay) 0 0 0 []
    go :: [ClosureDesc] -> Int -> Int -> Int -> [Int] -> (Int, Int, Int, [Int])
    go [] !f !c !t !hs = (f, c, t, hs)
    go (desc : rest) !f !c !t !hs =
      case cdKind desc of
        CK_Fun -> go rest (f + 1) c t (cdFields desc : hs)
        CK_Con -> go rest f (c + 1) t (cdFields desc : hs)
        CK_Thunk -> go rest f c (t + 1) (cdFields desc : hs)
    hist = countRuns (sort counts)
    countRuns [] = []
    countRuns (n : ns) =
      let (same, rest) = span (== n) ns
       in (n, 1 + length same) : countRuns rest

-- | Lower a closed module through the real MSTG pipeline and summarise
-- its canonical closure layout. Compile failures pass through with the
-- uniform @refuse-wasmgc:@ prefix (fail closed, never a partial layout).
layoutClosureModule
  :: TargetProfile -> MstgModule -> MstgIdent -> Either String (WasmModule, ClosureLayout)
layoutClosureModule profile mod_ entry = do
  wmod <- compileModule profile mod_ entry
  let flat = flattenTypes (wmTypes wmod)
      descs = zipWith classify [0 ..] flat
      (tc, trc, sn) = census (concatMap wfBody (wmFuncs wmod))
      elems = concatMap weFuncIdxs (wmElems wmod)
  Right
    ( wmod
    , ClosureLayout
        (length (wmTypes wmod))
        (length flat)
        descs
        tc
        trc
        sn
        elems
    )

-- | Serialise a lowered module and run both structural verifiers: the AST
-- check and the byte-level LEB128\/section-framing check over checked
-- emission (See Note [Const varint bounds in the WasmGC writer] in
-- 'WasmGcBinaryWriter'). Returns the bytes with the byte-level
-- summary. Structural failures carry the uniform @verify-wasmgc:@
-- prefix; out-of-range integer literals fail closed with the
-- @writer:@ prefix; empty output is refused outright.
emitAndVerify :: WasmModule -> Either String (ByteString, WasmModuleSummary)
emitAndVerify wmod = do
  _ <- verifyWasmModule wmod
  bytes <- writeWasmEither wmod
  summary <- verifyWasmGcBytes bytes
  if B.null bytes
    then Left "verify-wasmgc: empty emission"
    else Right (bytes, summary)

-- | Names of the external validators this slice honours when present on
-- @PATH@: @wasmtime@ (@compile@ subcommand) and @wasm-tools@
-- (@validate@ subcommand). Probing and execution live in the slice
-- check; this list keeps the two call sites in agreement.
probeExternalValidatorNames :: [(String, [String])]
probeExternalValidatorNames =
  [("wasmtime", ["compile"]), ("wasm-tools", ["validate"])]

-- Note [Closure field-packing gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'layoutClosureModule' exposes the lowered descriptor census as
-- data, but nothing in the pipeline refuses a packed layout that
-- drifted off its dense encoding: an empty descriptor list, a
-- sparse or duplicated flattened index, a negative or absurd field
-- count, or a group with no @FUN@ descriptor would all lower and
-- verify without complaint while the field-index consumers
-- ('WasmGcHeapLowering.checkStructFieldAccess' and the tail-call
-- census) read the wrong slots. 'maxClosureFields' bounds one
-- descriptor's field count (generous: the canonical descriptors
-- carry at most three payload words, so anything past the bound is
-- a packing bug, never a real closure), and
-- 'checkClosureFieldCounts' pins the dense packing fail-closed:
-- the descriptors must be non-empty, carry dense ascending indices
-- @0..n-1@, keep every field count inside @0..maxClosureFields@,
-- and name at least one @FUN@ descriptor.  Every violation is
-- refused with the @refuse-wasmgc:@ prefix, so a drifted packing
-- can never reach emission.

-- | The largest field count one packed closure descriptor may
-- carry: the canonical descriptors hold at most three payload
-- words, so anything past this bound is a packing bug
-- (See Note [Closure field-packing gate]).
maxClosureFields :: Int
maxClosureFields = 256

-- | Pin the dense descriptor packing of one lowered layout:
-- non-empty descriptors, dense ascending flattened indices,
-- field counts inside @0..maxClosureFields@, and at least one
-- @FUN@ descriptor.  Every violation fails closed with the
-- @refuse-wasmgc:@ prefix
-- (See Note [Closure field-packing gate]).
checkClosureFieldCounts :: ClosureLayout -> Either String [Int]
checkClosureFieldCounts lay
  | null descs = Left "refuse-wasmgc: empty closure descriptor group"
  | map cdIndex descs /= [0 .. fromIntegral (length descs - 1)] =
      Left "refuse-wasmgc: sparse closure descriptor indices"
  | otherwise = do
      counts <- mapM checkOne descs
      requireFun
      Right counts
  where
    descs :: [ClosureDesc]
    descs = clDescs lay
    checkOne :: ClosureDesc -> Either String Int
    checkOne desc
      | cdFields desc < 0 =
          Left
            ("refuse-wasmgc: negative closure field count at index "
              ++ show (cdIndex desc))
      | cdFields desc > maxClosureFields =
          Left
            ("refuse-wasmgc: closure field count out of range at index "
              ++ show (cdIndex desc))
      | otherwise = Right (cdFields desc)
    requireFun :: Either String ()
    requireFun =
      if any ((== CK_Fun) . cdKind) descs
        then Right ()
        else Left "refuse-wasmgc: closure layout names no FUN descriptor"

-- Note [W262 ADT subtyping groups and call table]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The leading @rec@ group of a lowered module encodes every
-- multi-constructor ADT as a subtyping family: a per-tycon base
-- struct (@$Ty_\<name\>@: supertype @[0]@, one immutable @i32@ tag
-- field) and one constructor struct per heap constructor
-- (supertype @[base]@, tag field first, then payload fields).
-- 'adtGroupsOf' reads that family back against the real MSTG
-- declarations (tycon order is the base order, constructor order
-- is the flattened order) and refuses fail closed on any drift: a
-- missing base, a constructor whose supertype edge was dropped or
-- retargeted, a tag field that is not first, a field count that
-- disagrees with the declared arity, or duplicate\/negative tags.
-- 'dispatchCensus' counts the typed-dispatch sites
-- (@br_on_cast@, @br_table@, @struct.get@, @ref.func@) the lowering
-- emitted and refuses out-of-range type indices or label depths.
-- 'checkCallTable' pins the indirect-call table: every
-- @ref.func@ in every body must name a defined function covered
-- by the declarative element segment. All refusals carry the
-- @refuse-wasmgc:@ prefix.
-- See Note [W262 ADT subtyping groups and call table].

-- | One heap constructor of an ADT group: MSTG identity, flattened
-- type index, stored tag, total struct field count (tag word plus
-- payload), and declared supertype edges.
data AdtConDesc = AdtConDesc
  { acCon :: MstgIdent
  , acIdx :: Word32
  , acTag :: Integer
  , acFields :: Int
  , acSupers :: [Word32]
  } deriving (Eq, Show)

-- | One per-tycon ADT family in the leading @rec@ group: the tycon,
-- its base struct index, and its constructor subtypes in
-- declaration order.
data AdtGroupDesc = AdtGroupDesc
  { agTycon :: MstgIdent
  , agBaseIdx :: Word32
  , agCons :: [AdtConDesc]
  } deriving (Eq, Show)

-- | Typed-dispatch site census over every function body.
data DispatchCensus = DispatchCensus
  { dcBrOnCast :: Int
  , dcBrTable :: Int
  , dcStructGet :: Int
  , dcRefFunc :: Int
  } deriving (Eq, Show)

i32TagField :: FieldType
i32TagField = FieldType False (ST_Val VT_I32)

-- | Read the ADT subtyping families of a lowered module against
-- its MSTG declarations (See Note [W262 ADT subtyping groups and
-- call table]). Fails closed with @refuse-wasmgc:@ on any drift.
adtGroupsOf :: MstgModule -> WasmModule -> Either String [AdtGroupDesc]
adtGroupsOf mod_ wmod = do
  let flat = flattenTypes (wmTypes wmod)
      bases =
        [ idx
        | (idx, sub) <- zip [0 ..] flat
        , idx >= 2
        , stSupers sub == [0]
        , stComp sub == CT_Struct [i32TagField]
        ]
      tys = mstgTyCons mod_
  case length bases == length tys of
    True -> Right ()
    False ->
      Left
        ( "refuse-wasmgc: adt base count disagrees with declared tycons: "
            ++ show (length bases)
            ++ " bases, "
            ++ show (length tys)
            ++ " tycons"
        )
  mapM (groupOf flat) (zip bases tys)
  where
    groupOf flat (baseIdx, MstgTyCon ty pairs) = do
      heapCons <- mapM heapDeclOf pairs
      let declared = [(con, tag, arity) | Just (con, tag, arity) <- heapCons]
          members =
            [ (idx, sub)
            | (idx, sub) <- zip [0 ..] flat
            , stSupers sub == [baseIdx]
            ]
      case length members == length declared of
        True -> Right ()
        False ->
          Left
            ( "refuse-wasmgc: constructor subtype count disagrees for tycon: "
                ++ show ty
            )
      descs <- mapM (descOf baseIdx) (zip declared members)
      checkGroupTags descs
      Right (AdtGroupDesc ty baseIdx descs)
    -- Heap constructors only: unboxed declarations carry no heap
    -- subtype and drop out (Nothing); undeclared names refuse.
    heapDeclOf (con, _pairTag) = case lookupDecl con of
      Nothing ->
        Left ("refuse-wasmgc: undeclared constructor in adt layout: " ++ show con)
      Just (MstgDataCon _ _ tag arity (FieldReps _)) -> Right (Just (con, tag, arity))
      Just (MstgDataCon _ _ _ _ (UnboxedLayout _)) -> Right Nothing
    lookupDecl con =
      case [d | d@(MstgDataCon dc _ _ _ _) <- mstgDataCons mod_, dc == con] of
        (d : _) -> Just d
        [] -> Nothing
    descOf baseIdx ((con, tag, arity), (idx, sub)) = do
      fields <- case stComp sub of
        CT_Struct fs -> Right fs
        _ ->
          Left
            ( "refuse-wasmgc: constructor subtype is not a struct: "
                ++ show con
            )
      case fields of
        (firstField : _)
          | firstField == i32TagField -> Right ()
          | otherwise ->
              Left
                ( "refuse-wasmgc: constructor tag field is not first: "
                    ++ show con
                )
        [] ->
          Left
            ( "refuse-wasmgc: constructor struct has no tag field: "
                ++ show con
            )
      case length fields == fromIntegral arity + 1 of
        True -> Right ()
        False ->
          Left
            ( "refuse-wasmgc: constructor field count disagrees with arity: "
                ++ show con
            )
      case stSupers sub == [baseIdx] of
        True -> Right ()
        False ->
          Left
            ( "refuse-wasmgc: constructor supertype edge drifted: "
                ++ show con
            )
      Right (AdtConDesc con idx tag (length fields) (stSupers sub))
    checkGroupTags heapCons = do
      mapM_ checkTag heapCons
      case length (nub (map acTag heapCons)) == length heapCons of
        True -> Right ()
        False -> Left "refuse-wasmgc: duplicate constructor tags in adt layout"
      where
        checkTag desc
          | acTag desc < 0 =
              Left ("refuse-wasmgc: negative constructor tag in adt layout: " ++ show (acCon desc))
          | otherwise = Right ()

-- | Count typed-dispatch sites in every function body, refusing
-- out-of-range type indices, label depths, or function indices
-- (See Note [W262 ADT subtyping groups and call table]).
dispatchCensus :: WasmModule -> Either String DispatchCensus
dispatchCensus wmod = do
  counts <- mapM (censusBody 0) (map wfBody (wmFuncs wmod))
  let (casts, tables, gets, refs) =
        foldr addCounts (0, 0, 0, 0) counts
  Right (DispatchCensus casts tables gets refs)
  where
    addCounts (a, b, c, d) (x, y, z, w) = (a + x, b + y, c + z, d + w)
    flat = flattenTypes (wmTypes wmod)
    nTypes = fromIntegral (length flat) :: Word32
    nFuncs = fromIntegral (length (wmImports wmod) + length (wmFuncs wmod)) :: Word32
    checkHeap rt = case rtHeap rt of
      HT_Var idx
        | idx < nTypes -> Right ()
        | otherwise ->
            Left ("refuse-wasmgc: dispatch heap type index out of range: " ++ show idx)
      _ -> Right ()
    checkLabel depth lab
      | lab < fromIntegral depth = Right ()
      | otherwise =
          Left ("refuse-wasmgc: dispatch label out of range: " ++ show lab)
    clauseLabel clause = case clause of
      CatchTag _ lab -> lab
      CatchAll lab -> lab
      CatchTagRef _ lab -> lab
      CatchAllRef lab -> lab
    censusBody :: Int -> [Instr] -> Either String (Int, Int, Int, Int)
    censusBody _depth [] = Right (0, 0, 0, 0)
    censusBody depth (instr : rest) = do
      (a, b, c, d) <- censusOne depth instr
      (a', b', c', d') <- censusBody depth rest
      Right (a + a', b + b', c + c', d + d')
    censusOne depth instr = case instr of
      I_Block _ xs -> censusBody (depth + 1) xs
      I_Loop _ xs -> censusBody (depth + 1) xs
      I_TryTable _ clauses xs -> do
        mapM_ (checkLabel depth . clauseLabel) clauses
        censusBody (depth + 1) xs
      I_If _ xs ys -> do
        (a, b, c, d) <- censusBody (depth + 1) xs
        (a', b', c', d') <- censusBody (depth + 1) ys
        Right (a + a', b + b', c + c', d + d')
      I_BrOnCast lab rt1 rt2 -> do
        checkLabel depth lab
        checkHeap rt1
        checkHeap rt2
        Right (1, 0, 0, 0)
      I_BrTable labs def -> do
        checkLabel depth def
        mapM_ (checkLabel depth) labs
        Right (0, 1, 0, 0)
      I_StructGet _ _ -> Right (0, 0, 1, 0)
      I_StructGetS _ _ -> Right (0, 0, 1, 0)
      I_StructGetU _ _ -> Right (0, 0, 1, 0)
      I_RefFunc f
        | f < nFuncs -> Right (0, 0, 0, 1)
        | otherwise ->
            Left ("refuse-wasmgc: ref.func index out of range: " ++ show f)
      _ -> Right (0, 0, 0, 0)

-- | The indirect-call table: declarative element-segment function
-- indices in first-use order, deduplicated.
callTableIdxs :: WasmModule -> [Word32]
callTableIdxs wmod =
  foldr (\idx acc -> case idx `elem` acc of True -> acc; False -> idx : acc) []
    (concatMap weFuncIdxs (wmElems wmod))

-- | Pin the call table: every @ref.func@ in every body must name
-- an in-range function covered by the element segment. Returns
-- the covered indices (See Note [W262 ADT subtyping groups and
-- call table]).
checkCallTable :: WasmModule -> Either String [Word32]
checkCallTable wmod = do
  _ <- dispatchCensus wmod
  let covered = callTableIdxs wmod
      nFuncs = fromIntegral (length (wmImports wmod) + length (wmFuncs wmod)) :: Word32
      refs = concatMap (refFuncsIn . wfBody) (wmFuncs wmod)
  mapM_ (checkOne covered nFuncs) refs
  Right covered
  where
    refFuncsIn = concatMap one
      where
        one (I_RefFunc idx) = [idx]
        one (I_Block _ xs) = concatMap one xs
        one (I_Loop _ xs) = concatMap one xs
        one (I_If _ xs ys) = concatMap one xs ++ concatMap one ys
        one (I_TryTable _ _ xs) = concatMap one xs
        one _ = []
    checkOne covered nFuncs idx
      | idx >= nFuncs =
          Left ("refuse-wasmgc: ref.func index out of range: " ++ show idx)
      | idx `elem` covered = Right ()
      | otherwise =
          Left
            ( "refuse-wasmgc: ref.func without call-table cover: "
                ++ show idx
            )

-- Note [W288 canonical closure layout gate]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- 'checkClosureFieldCounts' pins dense indices and field-count
-- bounds, but a layout could still pass with a drifted @rec@ head
-- (index 0 not the @$Closure@ @FUN@ root, index 1 not the @$Thunk@
-- descriptor) or supertype edges pointing at itself, forward, or
-- out of range -- exactly the slots the field-index consumers
-- read. 'checkCanonicalLayout' layers those canonical invariants
-- over the field-count gate: head kind @CK_Fun@ at index 0,
-- @CK_Thunk@ at index 1 when present, and every supertype edge
-- strictly below its own index, in range, and duplicate-free.
-- 'checkModuleFieldLayout' applies the AST-level gate
-- ('checkSubTypeLayout' in 'WasmGcAst') to every flattened subtype
-- of a module. All refusals carry the @refuse-wasmgc:@ prefix.

-- | Apply the AST field-layout gate to every flattened subtype
-- (See Note [W288 canonical closure layout gate]).
checkModuleFieldLayout :: WasmModule -> Either String ()
checkModuleFieldLayout wmod =
  mapM_ (uncurry checkSubTypeLayout) (zip [0 ..] (flattenTypes (wmTypes wmod)))

-- | Pin the canonical head kinds and supertype edges of one
-- lowered layout over the field-count gate (See Note [W288
-- canonical closure layout gate]).
checkCanonicalLayout :: ClosureLayout -> Either String [Int]
checkCanonicalLayout lay = do
  counts <- checkClosureFieldCounts lay
  checkHead
  mapM_ checkDesc descs
  Right counts
  where
    descs = clDescs lay
    nTypes = fromIntegral (length descs) :: Word32
    checkHead = case descs of
      (headDesc : secondDescs)
        | cdKind headDesc /= CK_Fun ->
            Left "refuse-wasmgc: canonical closure root is not FUN"
        | otherwise -> case secondDescs of
            (secondDesc : _)
              | cdKind secondDesc /= CK_Thunk ->
                  Left "refuse-wasmgc: canonical index 1 is not THUNK"
            _ -> Right ()
      [] -> Left "refuse-wasmgc: empty closure descriptor group"
    checkDesc desc = mapM_ (checkSuper desc) (cdSupers desc) >> checkDup desc
    checkSuper desc sup
      | sup >= cdIndex desc =
          Left ("refuse-wasmgc: closure supertype not below own index: " ++ show (cdIndex desc))
      | sup >= nTypes =
          Left ("refuse-wasmgc: closure supertype out of range: " ++ show sup)
      | otherwise = Right ()
    checkDup desc
      | length (nub (cdSupers desc)) /= length (cdSupers desc) =
          Left ("refuse-wasmgc: duplicate closure supertypes at index: " ++ show (cdIndex desc))
      | otherwise = Right ()
