-- SPDX-License-Identifier: Apache-2.0
-- | Batch 35 Slot 5A (Class M): WIT Component Model interface verifier
-- and multi-module WasmGC dynamic-linking descriptors.
--
-- A deterministic subset of the Component Model binary format binding
-- our WasmGC core modules ('WasmGcAst') and the 'WasmGcWasiHostBridge'
-- host imports, plus the import\/export type-compatibility checker
-- used when several WasmGC modules are composed dynamically.  Pure
-- specification\/emitter module only: no live runtimes and no
-- hand-coded benchmark kernels (INV-TEST-004 scope discipline).
--
-- * Deterministic Component Model binary sections: the component
--   magic (@0x00 'a' 's' 'm' 0x0d 0x00 0x01 0x00@, layer @0x0d@
--   version @1@, distinct from the core-module @0x01 0x00 0x00 0x00@
--   version) followed by sections framed as @id + u32 length +
--   payload@ in strictly ascending id order (See Note [Deterministic
--   section order]): core-module (@1@, a vector of length-prefixed
--   core binaries each carrying core magic), instance (@5@),
--   component-type (@7@), canon (@8@, lift\/lower entries),
--   component-import (@10@), and component-export (@11@).  Every
--   decoder refuses truncation, overrun, out-of-order or duplicate
--   sections, unknown section ids, dangling type\/function indices,
--   empty names, and duplicate imports with a @wit-component:@
--   refusal.
-- * Multi-module import\/export compatibility: 'checkRecCongruence'
--   requires dynamically composed WasmGC modules to agree on their
--   shared @rec@-group shapes ('layoutHash' pins the @ClosureHdr@ \/
--   @ConStruct@ \/ @ThunkStruct@ subtype layout including mutability
--   and supertype edges), and 'checkResourceOwners' requires one
--   owning instance per resource id.
-- * Fail-closed negative checks: wrong component layer\/version
--   magic, core-vs-component type index escape ('checkTypeRefIn'),
--   cyclic component instantiation graphs ('checkInstanceGraph'),
--   un-lifted raw @i31ref@ values or linear pointers crossing a WIT
--   boundary without a @cabi_realloc@ grant ('checkBoundaryCrossing';
--   See Note [Un-lifted boundary values]), and mismatched resource
--   handle owners across instances.
--
-- Note [Deterministic section order]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Sections are emitted in strictly ascending id order and each id
-- appears at most once (core modules share one section as a vector),
-- so encoding is a pure function of the 'ComponentUnit' and
-- byte-identical across runs.  The decoder enforces the same order,
-- which keeps re-encoding a decoded component an exact round-trip.
--
-- Note [Un-lifted boundary values]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Raw guest values ('RawI31', 'RawPtr') may cross a WIT boundary only
-- with a 'CabiGrant' witnessing the @cabi_realloc@ lift that
-- materialized them: scalar lifts carry 'GrantScalar' and pointer
-- lifts carry a covering 'GrantRegion'.  Already-canonical values
-- ('LiftedBytes', 'LiftedHandle') cross freely; handle ownership is
-- checked separately by 'checkResourceOwners' (INV-HEAP-005: only
-- opaque ids cross, never raw guest references).
module WasmGcWitComponent
  ( compMagic
  , coreMagic
  , compMagicLen
  , secCoreModule
  , secInstance
  , secCompType
  , secCanon
  , secImport
  , secExport
  , canonLiftSort
  , canonLowerSort
  , WitPrim (..)
  , WitFuncType (..)
  , WitImport (..)
  , WitExport (..)
  , CanonOp (..)
  , CanonEntry (..)
  , ComponentUnit (..)
  , DecodedComponent (..)
  , CabiGrant (..)
  , BoundaryVal (..)
  , TypeSpace (..)
  , TypeRef (..)
  , witErr
  , canonSortByte
  , canonSortOfByte
  , bridgeImportNames
  , checkBridgeImport
  , layoutHash
  , checkRecCongruence
  , checkTypeRefIn
  , checkInstanceGraph
  , checkBoundaryCrossing
  , checkResourceOwners
  , encodeComponent
  , decodeComponent
  , checkComponentMagic
  , checkInstanceGraphB3
  , toImportsB3
  , toExportsB3
  ) where

import Data.Bits (xor)
import Data.Char (chr, ord)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word8, Word32)

import qualified Data.ByteString as BS
import Data.ByteString (ByteString)

import qualified WasmGcLeb128 as L
import WasmGcAst
  ( CompositeType (..)
  , FieldType (..)
  , FuncType (..)
  , HeapType (..)
  , RecGroup (..)
  , RefType (..)
  , StorageType (..)
  , SubType (..)
  , ValType (..)
  , flattenTypes
  )
import WasmGcHeapLowering (boxI31)
import WasmGcWasiHostBridge (hostContracts)

-- ---------------------------------------------------------------------------
-- Error prefix
-- ---------------------------------------------------------------------------

-- | Attach the @wit-component:@ prefix to any verifier refusal.
witErr :: String -> Either String a
witErr msg = Left ("wit-component: " ++ msg)

-- ---------------------------------------------------------------------------
-- Magic and section ids
-- ---------------------------------------------------------------------------

-- | The Component Model binary magic: @0x00 'a' 's' 'm'@ plus layer
-- @0x0d@ and version @0x01 0x00@.
compMagic :: [Word8]
compMagic = [0x00, 0x61, 0x73, 0x6D, 0x0D, 0x00, 0x01, 0x00]

-- | The core Wasm module magic this slice binds: @0x00 'a' 's' 'm'@
-- plus version @0x01 0x00 0x00 0x00@.  Embedded core binaries must
-- carry this prefix; a component header never does.
coreMagic :: [Word8]
coreMagic = [0x00, 0x61, 0x73, 0x6D, 0x01, 0x00, 0x00, 0x00]

-- | The byte length of either magic header.
compMagicLen :: Int
compMagicLen = 8

-- | The core-module section id (@core:module@).
secCoreModule :: Word8
secCoreModule = 1

-- | The instance section id.
secInstance :: Word8
secInstance = 5

-- | The component-type section id.
secCompType :: Word8
secCompType = 7

-- | The canonical-lift\/lower section id.
secCanon :: Word8
secCanon = 8

-- | The component-import section id.
secImport :: Word8
secImport = 10

-- | The component-export section id.
secExport :: Word8
secExport = 11

-- | The canon sort byte for @canon.lift@.
canonLiftSort :: Word8
canonLiftSort = 0

-- | The canon sort byte for @canon.lower@.
canonLowerSort :: Word8
canonLowerSort = 1

-- ---------------------------------------------------------------------------
-- WIT interface descriptors
-- ---------------------------------------------------------------------------

-- | The WIT value shapes this slice lifts across boundaries: 32-bit
-- integers, UTF-8 strings, byte sequences, @result@ cells, and owned
-- or borrowed handles to one resource table entry.
data WitPrim
  = WP_U32
  | WP_String
  | WP_ListU8
  | WP_Result
  | WP_Own Word32
  | WP_Borrow Word32
  deriving (Eq, Show)

-- | One WIT function signature: parameter and result value shapes.
data WitFuncType = WitFuncType
  { wftParams :: [WitPrim]
  , wftResults :: [WitPrim]
  } deriving (Eq, Show)

-- | One component import: the host interface, the function name, and
-- its signature.
data WitImport = WitImport
  { wiIface :: String
  , wiFunc :: String
  , wiType :: WitFuncType
  } deriving (Eq, Show)

-- | One component export: the guest interface, the function name, and
-- its signature.
data WitExport = WitExport
  { weIface :: String
  , weFunc :: String
  , weType :: WitFuncType
  } deriving (Eq, Show)

-- | The canonical ABI direction of one canon entry.
data CanonOp
  = CanonLift
  | CanonLower
  deriving (Eq, Show)

-- | One canon entry: the lift\/lower direction, the function index in
-- the concatenated import\/export function space, and the component
-- type index of its signature.
data CanonEntry = CanonEntry
  { ceOp :: CanonOp
  , ceFuncIdx :: Word32
  , ceTypeIdx :: Word32
  } deriving (Eq, Show)

-- | One component unit to encode: embedded core modules, instance
-- instantiations @(name, core-module index)@, imports, exports, and
-- canon entries.
data ComponentUnit = ComponentUnit
  { cuCoreModules :: [ByteString]
  , cuInstances :: [(String, Word32)]
  , cuImports :: [WitImport]
  , cuExports :: [WitExport]
  , cuCanon :: [CanonEntry]
  } deriving (Eq, Show)

-- | A decoded component: the same shapes as 'ComponentUnit' plus the
-- resolved component-type vector shared by imports, exports, and
-- canon entries.
data DecodedComponent = DecodedComponent
  { dcCoreModules :: [ByteString]
  , dcInstances :: [(String, Word32)]
  , dcTypes :: [WitFuncType]
  , dcCanon :: [CanonEntry]
  , dcImports :: [WitImport]
  , dcExports :: [WitExport]
  } deriving (Eq, Show)

-- | The sort byte of one canon direction.
canonSortByte :: CanonOp -> Word8
canonSortByte CanonLift = canonLiftSort
canonSortByte CanonLower = canonLowerSort

-- | Decode one canon sort byte, refusing anything outside lift\/lower.
canonSortOfByte :: Word8 -> Either String CanonOp
canonSortOfByte byte
  | byte == canonLiftSort = Right CanonLift
  | byte == canonLowerSort = Right CanonLower
  | otherwise = witErr ("unknown canon sort " ++ show byte)

-- ---------------------------------------------------------------------------
-- WASI host bridge binding
-- ---------------------------------------------------------------------------

-- | The @(interface, function)@ pairs the 'WasmGcWasiHostBridge'
-- grants, projected out of its capability contracts.
bridgeImportNames :: [(String, String)]
bridgeImportNames = [ (iface, func) | (iface, func, _) <- hostContracts ]

-- | Admit exactly the bridged host imports; any other interface or
-- function is refused rather than defaulted.
checkBridgeImport :: (String, String) -> Either String ()
checkBridgeImport want
  | want `elem` bridgeImportNames = Right ()
  | otherwise =
      witErr ("unknown component import outside WASI host contracts: "
        ++ show want)

-- ---------------------------------------------------------------------------
-- Shared rec-group structural congruence
-- ---------------------------------------------------------------------------

-- | The FNV-1a 32-bit offset basis pinning the layout hash.
fnvOffset :: Word32
fnvOffset = 2166136261

-- | The FNV-1a 32-bit prime pinning the layout hash.
fnvPrime :: Word32
fnvPrime = 16777619

-- | Fold one byte into a running FNV-1a hash (Word32 arithmetic wraps
-- deterministically).
fnvStep :: Word32 -> Word8 -> Word32
fnvStep acc byte = (acc `xor` fromIntegral byte) * fnvPrime

-- | Fold a byte list into a hash from the offset basis.
fnvFold :: [Word8] -> Word32
fnvFold bytes = go fnvOffset bytes
  where
    go :: Word32 -> [Word8] -> Word32
    go acc [] = acc
    go acc (byte : rest) = go (fnvStep acc byte) rest

-- | Encode one word as four little-endian bytes.
le32Bytes :: Word32 -> [Word8]
le32Bytes word =
  [ fromIntegral (word `mod` 0x100)
  , fromIntegral ((word `div` 0x100) `mod` 0x100)
  , fromIntegral ((word `div` 0x10000) `mod` 0x100)
  , fromIntegral ((word `div` 0x1000000) `mod` 0x100)
  ]

-- | The tag byte of one heap type.
heapTagByte :: HeapType -> [Word8]
heapTagByte HT_Any = [0]
heapTagByte HT_Eq = [1]
heapTagByte HT_I31 = [2]
heapTagByte HT_Struct = [3]
heapTagByte HT_Array = [4]
heapTagByte HT_Func = [5]
heapTagByte HT_NoFunc = [6]
heapTagByte HT_Extern = [7]
heapTagByte HT_NoExtern = [8]
heapTagByte HT_Exn = [10]
heapTagByte (HT_Var idx) = [9] ++ le32Bytes idx

-- | The tag bytes of one value type.
valTagBytes :: ValType -> [Word8]
valTagBytes VT_I32 = [0]
valTagBytes VT_I64 = [1]
valTagBytes VT_F64 = [2]
valTagBytes (VT_Ref ref) =
  [3]
    ++ [if rtNullable ref then 1 else 0]
    ++ heapTagByte (rtHeap ref)

-- | The tag bytes of one storage type.
storageTagBytes :: StorageType -> [Word8]
storageTagBytes (ST_Val val) = [0] ++ valTagBytes val
storageTagBytes ST_Pack8 = [1]
storageTagBytes ST_Pack16 = [2]

-- | The tag bytes of one field: mutability plus storage shape.
fieldTagBytes :: FieldType -> [Word8]
fieldTagBytes field =
  [if ftMut field then 1 else 0] ++ storageTagBytes (ftStorage field)

-- | The tag bytes of one function signature.
funcTagBytes :: FuncType -> [Word8]
funcTagBytes sig =
  [0]
    ++ le32Bytes (fromIntegral (length (ftParams sig)))
    ++ concatMap valTagBytes (ftParams sig)
    ++ le32Bytes (fromIntegral (length (ftResults sig)))
    ++ concatMap valTagBytes (ftResults sig)

-- | The tag bytes of one composite type.
compTagBytes :: CompositeType -> [Word8]
compTagBytes (CT_Struct fields) =
  [0]
    ++ le32Bytes (fromIntegral (length fields))
    ++ concatMap fieldTagBytes fields
compTagBytes (CT_Array field) = [1] ++ fieldTagBytes field
compTagBytes (CT_Func sig) = [2] ++ funcTagBytes sig

-- | The layout bytes of one subtype: finality, supertype edges, and
-- composite shape.  Mutability is included, so a @ThunkStruct@ value
-- slot flipped immutable hashes differently.
layoutBytes :: SubType -> [Word8]
layoutBytes sub =
  [if stFinal sub then 1 else 0]
    ++ le32Bytes (fromIntegral (length (stSupers sub)))
    ++ concatMap le32Bytes (stSupers sub)
    ++ compTagBytes (stComp sub)

-- | The deterministic structural layout hash of one subtype definition.
layoutHash :: SubType -> Word32
layoutHash sub = fnvFold (layoutBytes sub)

-- | Tag flattened subtypes with their indices.
zipIdx :: [a] -> [(Word32, a)]
zipIdx items = go 0 items
  where
    go :: Word32 -> [a] -> [(Word32, a)]
    go _ [] = []
    go idx (item : rest) = (idx, item) : go (idx + 1) rest

-- | Require two flattened @rec@-group shapes to agree index by
-- index: same length (empty shapes share nothing and are refused)
-- and equal layout hashes at every position, so dynamically composed
-- WasmGC modules agree on @ClosureHdr@ \/ @ConStruct@ \/
-- @ThunkStruct@ subtype layouts and resource ownership before any
-- cross-module reference is admitted.
checkRecCongruence :: [RecGroup] -> [RecGroup] -> Either String ()
checkRecCongruence left right
  | null flatL && null flatR =
      witErr "empty rec groups share no heap shape"
  | length flatL /= length flatR =
      witErr ("shared rec-group length mismatch: "
        ++ show (length flatL) ++ " against " ++ show (length flatR))
  | otherwise = mapM_ checkPair (zip (zipIdx flatL) (zipIdx flatR))
  where
    flatL = flattenTypes left
    flatR = flattenTypes right
    checkPair :: ((Word32, SubType), (Word32, SubType)) -> Either String ()
    checkPair ((idx, subL), (_, subR))
      | layoutHash subL == layoutHash subR = Right ()
      | otherwise =
          witErr ("shared rec-group layout hash mismatch at index "
            ++ show idx)

-- ---------------------------------------------------------------------------
-- Core-vs-component type index spaces
-- ---------------------------------------------------------------------------

-- | The index space a type reference is resolved in.
data TypeSpace
  = SpaceCore
  | SpaceComp
  deriving (Eq, Show)

-- | A type reference naming its home space explicitly.
data TypeRef
  = CoreTypeRef Word32
  | CompTypeRef Word32
  deriving (Eq, Show)

-- | Resolve one type reference in one space, failing closed on
-- cross-space escape (a core section naming a component index or vice
-- versa) and on out-of-range indices.
checkTypeRefIn :: TypeSpace -> Word32 -> Word32 -> TypeRef -> Either String ()
checkTypeRefIn SpaceCore coreCount _ (CoreTypeRef idx)
  | idx < coreCount = Right ()
  | otherwise =
      witErr ("core type index out of range: " ++ show idx)
checkTypeRefIn SpaceCore _ _ (CompTypeRef idx) =
  witErr ("component type index escapes into core space: " ++ show idx)
checkTypeRefIn SpaceComp _ compCount (CompTypeRef idx)
  | idx < compCount = Right ()
  | otherwise =
      witErr ("component type index out of range: " ++ show idx)
checkTypeRefIn SpaceComp _ _ (CoreTypeRef idx) =
  witErr ("core type index escapes into component space: " ++ show idx)

-- ---------------------------------------------------------------------------
-- Component instantiation graph
-- ---------------------------------------------------------------------------

-- | Look up the children of one declared instance (total: undeclared
-- names are refused before traversal, so a miss carries no children).
lookupChildren :: [(String, [String])] -> String -> [String]
lookupChildren [] _ = []
lookupChildren ((name, kids) : rest) want
  | name == want = kids
  | otherwise = lookupChildren rest want

-- Note [B3 WasmGC Host FFI Perf]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- The host-FFI slice walks (placeholder collection, snippet
-- validation, import planning, signature interning, table packing,
-- instance-graph checks) threaded growing seen-lists tested with
-- 'elem', deduped with 'nub', or re-scanned per element, and
-- concatenated subtrees with '(++)': quadratic in the site, arm,
-- and import counts.  The B3 entry points keep every order,
-- encoding, and refusal byte-identical while running fused
-- single-pass traversals: strict 'Set'/'Map' membership replaces
-- the seen-list scans, difference-list accumulators replace the
-- '(++)' spines, and 'Builder' framing replaces repeated
-- concatenation, so the whole slice runs in O(N log N)
-- (See Note [B3 WasmGC Host FFI Perf]).

-- | Project decoded import triples to 'WitImport' bindings in one
-- fused pass.  Output is identical to the local projection in
-- 'decodeComponent' (See Note [B3 WasmGC Host FFI Perf]).
toImportsB3 :: [(String, String, WitFuncType)] -> [WitImport]
toImportsB3 = map (\(iface, func, ftype) -> WitImport iface func ftype)

-- | Project decoded export triples to 'WitExport' bindings in one
-- fused pass.  Output is identical to the local projection in
-- 'decodeComponent' (See Note [B3 WasmGC Host FFI Perf]).
toExportsB3 :: [(String, String, WitFuncType)] -> [WitExport]
toExportsB3 = map (\(iface, func, ftype) -> WitExport iface func ftype)

-- | Require a well-formed instantiation graph in one indexed
-- pass: non-empty unique instance names, every child declared,
-- and no instantiation cycle (a cycle could never finish
-- elaborating).  Contract and refusals match
-- 'checkInstanceGraph' (See Note [B3 WasmGC Host FFI Perf]).
checkInstanceGraphB3 :: [(String, [String])] -> Either String ()
checkInstanceGraphB3 edges = do
  mapM_ checkName names
  checkDupB3 names
  mapM_ checkChild edges
  mapM_ (visit Set.empty) names
  where
    names :: [String]
    names = [ name | (name, _) <- edges ]
    kidsOf :: Map.Map String [String]
    kidsOf = Map.fromList edges
    declared :: Set.Set String
    declared = Set.fromList names
    checkName :: String -> Either String ()
    checkName "" = witErr "empty instance name"
    checkName _ = Right ()
    checkDupB3 :: [String] -> Either String ()
    checkDupB3 names_ = case [ n | n <- names_, Map.findWithDefault 0 n counts > 1 ] of
      [] -> Right ()
      (dup : _) -> witErr ("duplicate instance " ++ show dup)
      where
        counts :: Map.Map String Int
        counts = Map.fromListWith (+) [(n, 1) | n <- names_]
    checkChild :: (String, [String]) -> Either String ()
    checkChild (_, kids) = mapM_ requireDeclared kids
    requireDeclared :: String -> Either String ()
    requireDeclared kid
      | Set.member kid declared = Right ()
      | otherwise = witErr ("instance instantiates undeclared " ++ show kid)
    visit :: Set.Set String -> String -> Either String ()
    visit path name
      | Set.member name path =
          witErr ("cyclic component instantiation at " ++ show name)
      | otherwise = mapM_ (visit (Set.insert name path)) (lookupB3 name)
    lookupB3 :: String -> [String]
    lookupB3 name = Map.findWithDefault [] name kidsOf

-- | Require a well-formed instantiation graph: non-empty unique
-- instance names, every child declared, and no instantiation cycle
-- (a cycle could never finish elaborating).
checkInstanceGraph :: [(String, [String])] -> Either String ()
checkInstanceGraph edges = do
  mapM_ checkName names
  checkDup names
  mapM_ checkChild edges
  mapM_ (visit []) names
  where
    names = [ name | (name, _) <- edges ]
    checkName :: String -> Either String ()
    checkName "" = witErr "empty instance name"
    checkName _ = Right ()
    checkDup :: [String] -> Either String ()
    checkDup [] = Right ()
    checkDup (name : rest)
      | name `elem` rest = witErr ("duplicate instance " ++ show name)
      | otherwise = checkDup rest
    checkChild :: (String, [String]) -> Either String ()
    checkChild (_, kids) = mapM_ requireDeclared kids
    requireDeclared :: String -> Either String ()
    requireDeclared kid
      | kid `elem` names = Right ()
      | otherwise = witErr ("instance instantiates undeclared " ++ show kid)
    visit :: [String] -> String -> Either String ()
    visit path name
      | name `elem` path =
          witErr ("cyclic component instantiation at " ++ show name)
      | otherwise = mapM_ (visit (name : path)) (lookupChildren edges name)

-- ---------------------------------------------------------------------------
-- Boundary values and cabi_realloc grants
-- ---------------------------------------------------------------------------

-- | A @cabi_realloc@ grant witnessing a canonical lift: either a
-- linear-memory region or a scalar lift with no region.
data CabiGrant
  = GrantRegion Word32 Word32
  | GrantScalar
  deriving (Eq, Show)

-- | A value presented at a WIT boundary: raw guest values plus the
-- already-canonical lifted shapes.
data BoundaryVal
  = RawI31 Integer
  | RawPtr Word32 Word32
  | LiftedBytes [Word8]
  | LiftedHandle Word32
  deriving (Eq, Show)

-- | True when a grant region covers @[ptr, ptr + len)@; Integer
-- arithmetic keeps 32-bit wraparound from slipping through.
coversRegion :: Word32 -> Word32 -> Word32 -> Word32 -> Bool
coversRegion base len ptr want =
  toInteger base <= toInteger ptr
    && toInteger ptr + toInteger want <= toInteger base + toInteger len

-- | Admit one boundary crossing (See Note [Un-lifted boundary
-- values]): lifted values cross freely, raw pointers need a covering
-- region grant, and raw @i31ref@ scalars need an in-range value plus
-- a scalar-lift grant.  Anything else fails closed.
checkBoundaryCrossing :: [CabiGrant] -> BoundaryVal -> Either String ()
checkBoundaryCrossing _ (LiftedBytes _) = Right ()
checkBoundaryCrossing _ (LiftedHandle _) = Right ()
checkBoundaryCrossing grants (RawPtr ptr len)
  | any isCover grants = Right ()
  | otherwise =
      witErr "un-lifted linear pointer crosses WIT boundary without cabi_realloc"
  where
    isCover :: CabiGrant -> Bool
    isCover (GrantRegion base regionLen) =
      coversRegion base regionLen ptr len
    isCover GrantScalar = False
checkBoundaryCrossing grants (RawI31 n) = do
  case boxI31 n of
    Right _ -> Right ()
    Left _ -> witErr ("raw i31ref out of range: " ++ show n)
  if any isScalar grants
    then Right ()
    else witErr "un-lifted i31ref crosses WIT boundary without cabi_realloc"
  where
    isScalar :: CabiGrant -> Bool
    isScalar GrantScalar = True
    isScalar (GrantRegion _ _) = False

-- ---------------------------------------------------------------------------
-- Resource handle ownership
-- ---------------------------------------------------------------------------

-- | Require one owning instance per resource id across the composed
-- instances: the same id claimed by two different owners fails
-- closed so a handle can never alias two owners.
checkResourceOwners :: [(String, Word32)] -> Either String ()
checkResourceOwners [] = Right ()
checkResourceOwners ((owner, rid) : rest) = do
  mapM_ (checkAgainst owner rid) rest
  checkResourceOwners rest
  where
    checkAgainst :: String -> Word32 -> (String, Word32) -> Either String ()
    checkAgainst ownerA ridA (ownerB, ridB)
      | ridA == ridB && ownerA /= ownerB =
          witErr ("mismatched resource handle owner for id "
            ++ show ridA ++ ": " ++ show ownerA
            ++ " against " ++ show ownerB)
      | otherwise = Right ()

-- ---------------------------------------------------------------------------
-- Cursor readers
-- ---------------------------------------------------------------------------

-- | Read one byte at an offset, failing closed on truncation.
atOff :: ByteString -> Int -> Either String Word8
atOff bs off
  | off < 0 = witErr "truncated immediate"
  | off >= BS.length bs = witErr "truncated immediate"
  | otherwise = Right (BS.index bs off)

-- | Read an unsigned LEB128, relabelling codec failures as verifier
-- refusals.
readU32At :: ByteString -> Int -> Either String (Word32, Int)
readU32At bs off = case L.decodeU32 bs off of
  Right pair -> Right pair
  Left err -> witErr ("bad u32 (" ++ err ++ ")")

-- ---------------------------------------------------------------------------
-- ASCII WIT name codec
-- ---------------------------------------------------------------------------

-- | Encode one WIT identifier (interface, function, or instance
-- name) as @u32 length + bytes@, refusing non-ASCII code points
-- instead of silently truncating them.
encodeWitName :: String -> Either String [Word8]
encodeWitName name = do
  bytes <- mapM encodeChar name
  Right (L.encodeU32 (fromIntegral (length bytes)) ++ bytes)
  where
    encodeChar :: Char -> Either String Word8
    encodeChar ch
      | ord ch < 0x80 = Right (fromIntegral (ord ch))
      | otherwise =
          witErr ("non-ASCII WIT name code point " ++ show (ord ch))

-- | Decode one @u32 length + bytes@ name inside a bounded slice,
-- refusing truncation, overrun, and non-ASCII bytes.
decodeWitNameAt :: ByteString -> Int -> Int -> Either String (String, Int)
decodeWitNameAt bs end off = do
  (len, afterLen) <- readU32At bs off
  let final = afterLen + fromIntegral len
  if final > end
    then witErr "truncated WIT name"
    else do
      chars <- mapM (decodeByte end) [afterLen .. final - 1]
      Right (chars, final)
  where
    decodeByte :: Int -> Int -> Either String Char
    decodeByte _ idx = do
      byte <- atOff bs idx
      if byte < 0x80
        then Right (chr (fromIntegral byte))
        else witErr "non-ASCII WIT name byte"

-- ---------------------------------------------------------------------------
-- Component magic
-- ---------------------------------------------------------------------------

-- | Check the 8-byte component header: component magic accepted, the
-- core-module magic refused as a layer error (a core binary is not a
-- component), and anything else refused as a version error.
checkComponentMagic :: ByteString -> Either String ()
checkComponentMagic bs
  | BS.length bs < compMagicLen = witErr "truncated component header"
  | take compMagicLen (BS.unpack bs) == compMagic = Right ()
  | take compMagicLen (BS.unpack bs) == coreMagic =
      witErr "core module magic in component layer (want 0x0d layer)"
  | otherwise = witErr "wrong component layer/version magic"

-- ---------------------------------------------------------------------------
-- Binary encoder
-- ---------------------------------------------------------------------------

-- | The tag bytes of one WIT primitive.
encodePrim :: WitPrim -> [Word8]
encodePrim WP_U32 = [0]
encodePrim WP_String = [1]
encodePrim WP_ListU8 = [2]
encodePrim WP_Result = [3]
encodePrim (WP_Own rid) = [4] ++ L.encodeU32 rid
encodePrim (WP_Borrow rid) = [5] ++ L.encodeU32 rid

-- | Encode one WIT function signature: parameter count, parameters,
-- result count, results.
encodeFuncType :: WitFuncType -> [Word8]
encodeFuncType ftype =
  L.encodeU32 (fromIntegral (length (wftParams ftype)))
    ++ concatMap encodePrim (wftParams ftype)
    ++ L.encodeU32 (fromIntegral (length (wftResults ftype)))
    ++ concatMap encodePrim (wftResults ftype)

-- | Collect the component-type vector in first-appearance order
-- across imports then exports, deduplicated.
collectTypes :: [WitImport] -> [WitExport] -> [WitFuncType]
collectTypes imports exports = dedup (map wiType imports ++ map weType exports)
  where
    dedup :: [WitFuncType] -> [WitFuncType]
    dedup [] = []
    dedup (ftype : rest)
      | ftype `elem` rest = dedup rest
      | otherwise = ftype : dedup rest

-- | The index of one signature in the component-type vector,
-- fail-closed when absent (cannot happen for collected types).
indexOfType :: [WitFuncType] -> WitFuncType -> Either String Word32
indexOfType vec want = go 0 vec
  where
    go :: Word32 -> [WitFuncType] -> Either String Word32
    go _ [] = witErr "signature missing from component-type vector"
    go idx (ftype : rest)
      | ftype == want = Right idx
      | otherwise = go (idx + 1) rest

-- | Encode one import or export entry: interface name, function name,
-- and component-type index.
encodeNamedFunc
  :: [WitFuncType] -> (String, String, WitFuncType) -> Either String [Word8]
encodeNamedFunc vec (iface, func, ftype) = do
  if null iface
    then witErr "empty WIT interface name"
    else Right ()
  if null func
    then witErr "empty WIT function name"
    else Right ()
  typeIdx <- indexOfType vec ftype
  ifaceBytes <- encodeWitName iface
  funcBytes <- encodeWitName func
  Right (ifaceBytes ++ funcBytes ++ L.encodeU32 typeIdx)

-- | Encode one instance entry: instance name plus core-module index.
encodeInstance :: Int -> (String, Word32) -> Either String [Word8]
encodeInstance coreCount (name, modIdx) = do
  if null name
    then witErr "empty instance name"
    else Right ()
  if fromIntegral modIdx < coreCount
    then Right ()
    else witErr ("instance core-module index out of range: " ++ show modIdx)
  nameBytes <- encodeWitName name
  Right (nameBytes ++ L.encodeU32 modIdx)

-- | Encode one canon entry: sort byte, function index (into the
-- concatenated import\/export function space), and type index.
encodeCanonEntry
  :: Int -> Int -> CanonEntry -> Either String [Word8]
encodeCanonEntry funcCount typeCount entry = do
  if fromIntegral (ceFuncIdx entry) < funcCount
    then Right ()
    else witErr ("canon function index out of range: "
      ++ show (ceFuncIdx entry))
  if fromIntegral (ceTypeIdx entry) < typeCount
    then Right ()
    else witErr ("canon type index out of range: "
      ++ show (ceTypeIdx entry))
  Right ([canonSortByte (ceOp entry)]
    ++ L.encodeU32 (ceFuncIdx entry)
    ++ L.encodeU32 (ceTypeIdx entry))

-- | Encode one core-module blob: @u32 length + bytes@, refusing blobs
-- without core magic.
encodeCoreBlob :: ByteString -> Either String [Word8]
encodeCoreBlob blob
  | BS.length blob < compMagicLen = witErr "truncated core module blob"
  | take compMagicLen (BS.unpack blob) == coreMagic =
      Right (L.encodeU32 (fromIntegral (BS.length blob)) ++ BS.unpack blob)
  | otherwise = witErr "core module blob without core magic"

-- | Encode one full section as @id + u32 length + payload@.
encodeSection :: Word8 -> [Word8] -> [Word8]
encodeSection sid payload =
  [sid] ++ L.encodeU32 (fromIntegral (length payload)) ++ payload

-- | Encode the section payload vector framing: @u32 count + items@.
encodeVecOf :: [Either String [Word8]] -> Either String [Word8]
encodeVecOf items = do
  payloads <- sequence items
  Right (L.encodeU32 (fromIntegral (length payloads)) ++ concat payloads)

-- | Encode one component unit deterministically
-- (See Note [Deterministic section order]): component magic plus
-- sections @1@, @5@, @7@, @8@, @10@, @11@ in ascending order,
-- omitting the empty optional sections. A unit with no core modules
-- is refused.
encodeComponent :: ComponentUnit -> Either String ByteString
encodeComponent unit = do
  if null (cuCoreModules unit)
    then witErr "component without core modules"
    else Right ()
  let vec = collectTypes (cuImports unit) (cuExports unit)
      funcCount = length (cuImports unit) + length (cuExports unit)
      typeCount = length vec
      coreCount = length (cuCoreModules unit)
  corePayload <-
    encodeVecOf (map encodeCoreBlob (cuCoreModules unit))
  instPayload <-
    encodeVecOf (map (encodeInstance coreCount) (cuInstances unit))
  typePayload <-
    encodeVecOf (map (Right . encodeFuncType) vec)
  canonPayload <-
    encodeVecOf
      (map (encodeCanonEntry funcCount typeCount) (cuCanon unit))
  importPayload <-
    encodeVecOf
      (map (\imp -> encodeNamedFunc vec (wiIface imp, wiFunc imp, wiType imp))
        (cuImports unit))
  exportPayload <-
    encodeVecOf
      (map (\ex -> encodeNamedFunc vec (weIface ex, weFunc ex, weType ex))
        (cuExports unit))
  let sections =
        [encodeSection secCoreModule corePayload]
        ++ optSection secInstance instPayload (cuInstances unit)
        ++ [encodeSection secCompType typePayload]
        ++ optSection secCanon canonPayload (cuCanon unit)
        ++ optSection secImport importPayload (cuImports unit)
        ++ optSection secExport exportPayload (cuExports unit)
  Right (BS.pack (compMagic ++ concat sections))
  where
    optSection :: Word8 -> [Word8] -> [a] -> [[Word8]]
    optSection sid payload items
      | null items = []
      | otherwise = [encodeSection sid payload]

-- ---------------------------------------------------------------------------
-- Binary decoder
-- ---------------------------------------------------------------------------

-- | The section ids this slice accepts.
knownSectionIds :: [Word8]
knownSectionIds =
  [secCoreModule, secInstance, secCompType, secCanon, secImport, secExport]

-- | Split the section area into @(id, payload)@ pairs, enforcing
-- strictly ascending ids (See Note [Deterministic section order])
-- and refusing truncation, overrun, and unknown ids.
parseSections
  :: ByteString -> Int -> Maybe Word8 -> Either String [(Word8, ByteString)]
parseSections bs off prev
  | off == BS.length bs = Right []
  | off > BS.length bs = witErr "component section table overrun"
  | otherwise = do
      sid <- atOff bs off
      (len, afterLen) <- readU32At bs (off + 1)
      let end = afterLen + fromIntegral len
      if end > BS.length bs
        then witErr "truncated component section"
        else case prev of
          Just prevId | sid <= prevId ->
            witErr "out-of-order component section"
          _ ->
            if sid `elem` knownSectionIds
              then do
                let payload = BS.take (fromIntegral len) (BS.drop afterLen bs)
                rest <- parseSections bs end (Just sid)
                Right ((sid, payload) : rest)
              else witErr ("unknown component section " ++ show sid)

-- | Decode a @u32 count + items@ vector inside a bounded slice end.
decodeVecAt
  :: (ByteString -> Int -> Int -> Either String (a, Int))
  -> ByteString
  -> Int
  -> Int
  -> Either String [a]
decodeVecAt dec bs end off = do
  (count, afterCount) <- readU32At bs off
  go afterCount count
  where
    go cur 0
      | cur <= end = Right []
      | otherwise = witErr "component vector overrun"
    go cur remaining = do
      (item, next) <- dec bs end cur
      if next > end
        then witErr "truncated component vector item"
        else do
          items <- go next (remaining - 1)
          Right (item : items)

-- | Decode one WIT primitive at an offset inside a bounded end.
decodePrimAt :: ByteString -> Int -> Int -> Either String (WitPrim, Int)
decodePrimAt bs end off = do
  tag <- sliceByte bs end off
  case tag of
    0 -> Right (WP_U32, off + 1)
    1 -> Right (WP_String, off + 1)
    2 -> Right (WP_ListU8, off + 1)
    3 -> Right (WP_Result, off + 1)
    4 -> do
      (rid, next) <- readBoundedU32 bs end (off + 1)
      Right (WP_Own rid, next)
    5 -> do
      (rid, next) <- readBoundedU32 bs end (off + 1)
      Right (WP_Borrow rid, next)
    _ -> witErr ("unknown WIT primitive tag " ++ show tag)
  where
    sliceByte :: ByteString -> Int -> Int -> Either String Word8
    sliceByte bytes sliceEnd idx
      | idx < 0 || idx >= sliceEnd || idx >= BS.length bytes =
          witErr "truncated WIT primitive"
      | otherwise = Right (BS.index bytes idx)
    readBoundedU32 :: ByteString -> Int -> Int -> Either String (Word32, Int)
    readBoundedU32 bytes sliceEnd idx = do
      (word, next) <- readU32At bytes idx
      if next > sliceEnd
        then witErr "truncated WIT primitive"
        else Right (word, next)

-- | Decode a primitive vector (@u32 count + tags@) at an offset.
decodePrimVecAt
  :: ByteString -> Int -> Int -> Either String ([WitPrim], Int)
decodePrimVecAt bs end off = do
  (count, afterCount) <- readU32At bs off
  go afterCount count
  where
    go :: Int -> Word32 -> Either String ([WitPrim], Int)
    go cur 0
      | cur <= end = Right ([], cur)
      | otherwise = witErr "component vector overrun"
    go cur remaining = do
      (prim, next) <- decodePrimAt bs end cur
      if next > end
        then witErr "truncated component vector item"
        else do
          (prims, final) <- go next (remaining - 1)
          Right (prim : prims, final)

-- | Decode one WIT function signature at an offset inside a bounded end.
decodeFuncTypeAt
  :: ByteString -> Int -> Int -> Either String (WitFuncType, Int)
decodeFuncTypeAt bs end off = do
  (params, afterParams) <- decodePrimVecAt bs end off
  (results, afterResults) <- decodePrimVecAt bs end afterParams
  Right (WitFuncType params results, afterResults)

-- | Decode one @(interface, function, type index)@ entry, resolving
-- the type index against the component-type vector.
decodeNamedFuncAt
  :: [WitFuncType]
  -> ByteString
  -> Int
  -> Int
  -> Either String ((String, String, WitFuncType), Int)
decodeNamedFuncAt vec bs end off = do
  (iface, afterIface) <- decodeWitNameAt bs end off
  (func, afterFunc) <- decodeWitNameAt bs end afterIface
  (typeIdx, afterIdx) <- readU32At bs afterFunc
  if afterIdx > end
    then witErr "truncated component entry"
    else if null iface
      then witErr "empty WIT interface name"
      else if null func
        then witErr "empty WIT function name"
        else case indexType vec typeIdx of
          Nothing -> witErr "dangling component type index"
          Just ftype -> Right ((iface, func, ftype), afterIdx)
  where
    indexType :: [WitFuncType] -> Word32 -> Maybe WitFuncType
    indexType [] _ = Nothing
    indexType (ftype : _) 0 = Just ftype
    indexType (_ : rest) idx = indexType rest (idx - 1)

-- | Decode one length-prefixed core blob, refusing blobs without
-- core magic.
decodeCoreBlobAt
  :: ByteString -> Int -> Int -> Either String (ByteString, Int)
decodeCoreBlobAt bs end off = do
  (len, afterLen) <- readU32At bs off
  let final = afterLen + fromIntegral len
  if final > end
    then witErr "truncated core module blob"
    else do
      let blob = BS.take (fromIntegral len) (BS.drop afterLen bs)
      if BS.length blob < compMagicLen
        then witErr "truncated core module blob"
        else if take compMagicLen (BS.unpack blob) == coreMagic
          then Right (blob, final)
          else witErr "core module blob without core magic"

-- | Decode one instance entry @(name, core-module index)@ against the
-- embedded core-module count.
decodeInstanceAt
  :: Int
  -> ByteString
  -> Int
  -> Int
  -> Either String ((String, Word32), Int)
decodeInstanceAt coreCount bs end off = do
  (name, afterName) <- decodeWitNameAt bs end off
  (modIdx, afterIdx) <- readU32At bs afterName
  if afterIdx > end
    then witErr "truncated component entry"
    else if null name
      then witErr "empty instance name"
      else if fromIntegral modIdx < coreCount
        then Right ((name, modIdx), afterIdx)
        else witErr "instance core-module index out of range"

-- | Decode one canon entry, checking the sort byte, the function
-- index against the import\/export function space, and the type
-- index against the component-type vector.
decodeCanonAt
  :: Int
  -> Int
  -> ByteString
  -> Int
  -> Int
  -> Either String (CanonEntry, Int)
decodeCanonAt funcCount typeCount bs end off = do
  sortByte <- atOff bs off
  op <- canonSortOfByte sortByte
  (funcIdx, afterFunc) <- readU32At bs (off + 1)
  (typeIdx, afterType) <- readU32At bs afterFunc
  if afterType > end
    then witErr "truncated component entry"
    else if fromIntegral funcIdx < funcCount
      then
        if fromIntegral typeIdx < typeCount
          then Right (CanonEntry op funcIdx typeIdx, afterType)
          else witErr "dangling canon type index"
      else witErr "canon function index out of range"

-- | Decode a full section payload as a vector with an item decoder.
decodeSectionVec
  :: (ByteString -> Int -> Int -> Either String (a, Int))
  -> ByteString
  -> Either String [a]
decodeSectionVec dec payload =
  decodeVecAt dec payload (BS.length payload) 0

-- | Slot accumulator for the decoded sections.
data Slots = Slots
  { slotCore :: Maybe [ByteString]
  , slotInst :: Maybe [(String, Word32)]
  , slotTypes :: Maybe [WitFuncType]
  , slotCanon :: Maybe [CanonEntry]
  , slotImports :: Maybe [(String, String, WitFuncType)]
  , slotExports :: Maybe [(String, String, WitFuncType)]
  } deriving (Eq, Show)

-- | The empty slot accumulator.
emptySlots :: Slots
emptySlots =
  Slots Nothing Nothing Nothing Nothing Nothing Nothing

-- | Fold one section into the accumulator, refusing duplicates.
-- The canon branch takes the pre-pass import\/export function count
-- (see 'decodeComponent'): the canon section precedes the import and
-- export sections in ascending order, so the accumulated slots cannot
-- know the function space yet.
fillSlot :: Int -> Slots -> (Word8, ByteString) -> Either String Slots
fillSlot funcTotal slots (sid, payload)
  | sid == secCoreModule = case slotCore slots of
      Just _ -> witErr "duplicate core-module section"
      Nothing -> do
        blobs <- decodeSectionVec decodeCoreBlobAt payload
        Right (slots { slotCore = Just blobs })
  | sid == secInstance = case slotInst slots of
      Just _ -> witErr "duplicate instance section"
      Nothing -> do
        coreCount <- requireCore slots
        insts <- decodeSectionVec (decodeInstanceAt coreCount) payload
        Right (slots { slotInst = Just insts })
  | sid == secCompType = case slotTypes slots of
      Just _ -> witErr "duplicate component-type section"
      Nothing -> do
        ftypes <- decodeSectionVec decodeFuncTypeAt payload
        Right (slots { slotTypes = Just ftypes })
  | sid == secCanon = case slotCanon slots of
      Just _ -> witErr "duplicate canon section"
      Nothing -> do
        ftypes <- requireTypes slots
        entries <- decodeSectionVec
          (decodeCanonAt funcTotal (length ftypes)) payload
        Right (slots { slotCanon = Just entries })
  | sid == secImport = case slotImports slots of
      Just _ -> witErr "duplicate import section"
      Nothing -> do
        ftypes <- requireTypes slots
        imps <- decodeSectionVec (decodeNamedFuncAt ftypes) payload
        checkNoDupImports imps
        Right (slots { slotImports = Just imps })
  | sid == secExport = case slotExports slots of
      Just _ -> witErr "duplicate export section"
      Nothing -> do
        ftypes <- requireTypes slots
        exps <- decodeSectionVec (decodeNamedFuncAt ftypes) payload
        checkNoDupExports exps
        Right (slots { slotExports = Just exps })
  | otherwise = witErr ("unknown component section " ++ show sid)
  where
    requireCore :: Slots -> Either String Int
    requireCore acc = case slotCore acc of
      Nothing -> witErr "instance section precedes core-module section"
      Just blobs -> Right (length blobs)
    requireTypes :: Slots -> Either String [WitFuncType]
    requireTypes acc = case slotTypes acc of
      Nothing -> witErr "section precedes component-type section"
      Just ftypes -> Right ftypes
    checkNoDupImports :: [(String, String, WitFuncType)] -> Either String ()
    checkNoDupImports [] = Right ()
    checkNoDupImports ((iface, func, _) : rest)
      | any (samePair iface func) rest =
          witErr ("duplicate component import " ++ show (iface, func))
      | otherwise = checkNoDupImports rest
    checkNoDupExports :: [(String, String, WitFuncType)] -> Either String ()
    checkNoDupExports [] = Right ()
    checkNoDupExports ((iface, func, _) : rest)
      | any (samePair iface func) rest =
          witErr ("duplicate component export " ++ show (iface, func))
      | otherwise = checkNoDupExports rest
    samePair :: String -> String -> (String, String, WitFuncType) -> Bool
    samePair iface func (ifaceB, funcB, _) =
      iface == ifaceB && func == funcB

-- | Look up one section payload by id (total: at most one
-- section per id survives 'parseSections').
lookupSection :: Word8 -> [(Word8, ByteString)] -> Maybe ByteString
lookupSection _ [] = Nothing
lookupSection want ((sid, payload) : rest)
  | want == sid = Just payload
  | otherwise = lookupSection want rest

-- | Decode one component binary into its sections, enforcing magic,
-- framing, cross-section bounds, and duplicate\/dangling checks.  The
-- import\/export function space is counted in a strict pre-pass
-- because the canon section precedes both in ascending order.
decodeComponent :: ByteString -> Either String DecodedComponent
decodeComponent bs = do
  checkComponentMagic bs
  sections <- parseSections bs compMagicLen Nothing
  ftypes <- case lookupSection secCompType sections of
    Nothing -> witErr "component without component-type section"
    Just payload -> decodeSectionVec decodeFuncTypeAt payload
  funcTotal <- preFuncCount ftypes sections
  slots <- foldSlots emptySlots funcTotal sections
  case (slotCore slots, slotTypes slots) of
    (Nothing, _) -> witErr "component without core-module section"
    (_, Nothing) -> witErr "component without component-type section"
    (Just blobs, Just preTypes) ->
      if preTypes == ftypes
        then Right
          (DecodedComponent
            blobs
            (orEmpty (slotInst slots))
            ftypes
            (orEmpty (slotCanon slots))
            (toImports (orEmpty (slotImports slots)))
            (toExports (orEmpty (slotExports slots))))
        else witErr "component-type section decoded inconsistently"
  where
    preFuncCount
      :: [WitFuncType] -> [(Word8, ByteString)] -> Either String Int
    preFuncCount preTypes sections = do
      imps <- preEntries secImport
      exps <- preEntries secExport
      Right (length imps + length exps)
      where
        preEntries
          :: Word8 -> Either String [(String, String, WitFuncType)]
        preEntries sid = case lookupSection sid sections of
          Nothing -> Right []
          Just payload ->
            decodeSectionVec (decodeNamedFuncAt preTypes) payload
    foldSlots
      :: Slots -> Int -> [(Word8, ByteString)] -> Either String Slots
    foldSlots acc _ [] = Right acc
    foldSlots acc funcTotal (section : rest) = do
      accNext <- fillSlot funcTotal acc section
      foldSlots accNext funcTotal rest
    orEmpty :: Maybe [a] -> [a]
    orEmpty Nothing = []
    orEmpty (Just items) = items
    toImports :: [(String, String, WitFuncType)] -> [WitImport]
    toImports [] = []
    toImports ((iface, func, ftype) : rest) =
      WitImport iface func ftype : toImports rest
    toExports :: [(String, String, WitFuncType)] -> [WitExport]
    toExports [] = []
    toExports ((iface, func, ftype) : rest) =
      WitExport iface func ftype : toExports rest

