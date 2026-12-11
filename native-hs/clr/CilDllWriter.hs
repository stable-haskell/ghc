{-# LANGUAGE CPP #-}
-- SPDX-License-Identifier: Apache-2.0
-- | Deterministic pure-Haskell ECMA-335 PE32/PE32+ CIL binary emitter.
--
-- 'writeDll' turns a 'CilAst.CilAssembly' into a complete .NET
-- @.dll@ image with zero host tool calls (@INV-COMP-006@): DOS stub,
-- PE32+ headers (x64 machine), CLI header (@COR20@), metadata root
-- (@BSJB@, version @v4.0.30319@), @#~@ tables, @#Strings@, @#US@,
-- @#GUID@ and @#Blob@ heaps, and Tiny/Fat CIL method bodies laid out
-- in @.text@. 'writeDllAnyCpu' emits the same CLI/metadata/CIL
-- payload as an AnyCPU PE32 image (@Machine 0x014c@, @Magic 0x010b@,
-- single @.text@ section, @CorFlags ILONLY@, data directory 14 = CLI
-- header and every other directory zero) that CoreCLR loads on both
-- x64 and ARM64 hosts. Output is deterministic: metadata tables follow
-- ECMA-335 II.22 (sorted where required), heaps are interned in
-- traversal order, the @#GUID@ is a content hash of the assembly
-- name bytes, and every timestamp is a fixed constant.
--
-- ECMA-335 references: II.6 (assembly identity), II.22 (metadata
-- tables), II.23 (blobs), II.24.2 (heaps and coded indexes), II.25.3
-- (CLI header), II.25.4 (method bodies), III (CIL opcodes).
module CilDllWriter
  ( writeDll
  , writeDllAnyCpu
  , writeDllWith
  , PeFlavor (..)
  , pinvokeFlagsCdecl
  , pinvokeFlagsCdeclSafe
  , checkPInvokeDecl
  , checkTableRowBound
  , checkCliTableBounds
  , maxCliTableRows
  , compactBlobTableB3
  , canonicalBlobTableB3
  , blobDedupSavingsB3
  , scanStarts
  , supportedExt
  , supportedExtSet
  , frameworkExtSet
  , isSupportedExtName
  , extAllowed
  , walkType
  , walkTypeAcc
  , walkMVarsAcc
  , writeRuntimeConfig
  , ClrHostFfiPolicy (..)
  , ExtAssemblySpec (..)
  , defaultClrHostFfiPolicy
  , dotnet10FrameworkAssembly
  , writeDllAnyCpuWithExts
  , writeDllWithPolicy
  , EhRegion (..)
  , writeDllWithEh
  , writeDllAnyCpuWithEh
  , writeDllWithPolicyEh
  , peTimeDateStamp
  , contentGuid
  , ldcR4Bytes
  , ldcR8Bytes
  ) where

import CilAst
  ( CallSite (..)
  , CilAssembly (..)
  , CilEntryPoint (..)
  , CilField (..)
  , CilInstr (..)
  , CilLocal (..)
  , CilMethod (..)
  , CilPInvoke (..)
  , CilType (..)
  , CilTypeDef (..)
  , CilTypeRef (..)
  , CilVersion (..)
  , ConvKind (..)
  , ElemKind (..)
  , FieldRefSite (..)
  , IndKind (..)
  , Label (..)
  , isVoidType
  , rtByte
  , rtSuppressGCTransitionAttr
  , rtSystemType
  , rtTitleAttr
  , rtUnmanagedCallersOnlyAttr
  )
import CilBlobSig
  ( MemberRefParent (..)
  , ResolutionScope (..)
  , TypeDefOrRef (..)
  , TypeRefResolver
  , encodeMemberRefParent
  , encodeResolutionScope
  , canonicalBlobsB3
  , concatBlobsB7
  , dedupBlobsB3
  , encodeCompressedUInt
  , encodeSigCount
  , encodeCustomAttributeString
  , encodeCustomAttributeTypeArray
  , encodeFieldSig
  , encodeLocalVarSig
  , encodeMethodDefSig
  , encodeMethodRefSig
  , encodeTypeDefOrRef
  , encodeTypeSig
  , encodeUtf16LE
  , encodeUtf8
  , spliceBytesB7
  )
import qualified Data.ByteString as BS
import Data.Bits ((.&.), (.|.), bit, complement, shiftL, shiftR, xor)
import Data.Int (Int32, Int64)
import Data.List (sort, sortBy)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import qualified Data.Set as Set
import Data.Word (Word8, Word32, Word64)
import GHC.Float (castDoubleToWord64, castFloatToWord32)

-- ------------------------------------------------------------ constants

-- | Fixed TimeDateStamp (deterministic: zero host timestamps).
peTimeDateStamp :: Word32
peTimeDateStamp = 0

-- | PE32+ section/file alignment.
peSectionAlignment :: Word32
peSectionAlignment = 0x1000

-- | PE32+ file alignment.
peFileAlignment :: Word32
peFileAlignment = 0x200

-- | RVA of the @.text@ section.
peTextRVA :: Word32
peTextRVA = 0x2000

-- | Default image base for x64 DLL images.
peImageBase :: Word64
peImageBase = 0x140000000

-- | Default image base for AnyCPU PE32 DLL images.
peImageBase32 :: Word32
peImageBase32 = 0x400000

-- | CLI header flags: @COMIMAGE_FLAGS_ILONLY@.
cliFlagsILOnly :: Word32
cliFlagsILOnly = 0x00000001

-- | Metadata root version string (CLR v4).
metadataVersionString :: String
metadataVersionString = "v4.0.30319"

-- | External assembly scope allowed on Day-1, with its version.
mscorlibName :: String
mscorlibName = "mscorlib"

-- | .NET 10 framework assemblies that carry type-forwarded core types.
-- @System.Runtime@ owns @System.Object@/@String@/@Byte@/@Exception@/
-- @Diagnostics.Stopwatch@/interop attributes; @System.Console@ owns
-- @System.Console@. Both ship version @10.0.0.0@ with the shared
-- framework public key token @b03f5f7f11d50a3a@.
extSysRuntime, extSysConsole, extSysNumerics :: String
extSysRuntime = "System.Runtime"
extSysConsole = "System.Console"
extSysNumerics = "System.Runtime.Numerics"

-- | Every external assembly scope the writer accepts.
supportedExts :: [String]
supportedExts = [mscorlibName, extSysRuntime, extSysConsole, extSysNumerics]

-- Note [B3 CLR Emit Perf]
-- B3 keeps PE/CLI emission byte-identical while moving the hot paths
-- from quadratic list scans to single-pass @O(N log N)@ traversals
-- (INV-QUAL-006: every rule is general-purpose, no benchmark-name
-- special-casing anywhere in this section):
--
-- * strict-set membership: 'supportedExtSet' \/ 'frameworkExtSet'
--   replace the per-reference @`elem`@ scans over 'supportedExts'
--   (and the per-call @map Just supportedExts@ allocation in
--   'supportedExt') with one shared @O(log N)@ 'Set' probe via
--   'isSupportedExtName';
-- * fused type-tree walks: 'walkTypeAcc' \/ 'walkMVarsAcc' thread an
--   accumulator instead of @(++)@-chaining per-node lists, and
--   'collectRefs' builds the reference list once (the legacy shape
--   rebuilt it three times: two validation filters plus the packing
--   binding);
-- * fused byte splices: 'callToken' and 'collectMethodSpecKeys'
--   build instantiation blobs with 'concatBlobsB7' (one fused pass,
--   no @(++)@ chain over per-argument blobs), and 'encodeBody'
--   packs per-instruction chunks with 'BS.concat' over packed
--   pieces instead of materializing one giant intermediate @[Word8]@;
-- * sibling modules follow the same contract (each @See Note@
--   below points here): 'CilBlobSig.canonicalBlobsB3' sorts with
--   @O(N log N)@ 'Data.List.sort' instead of insertion sort,
--   'ClrFfiLowering.dedupStubsB3' dedups in a strict-set single
--   pass instead of an @elem@ scan, 'ClrAotSingleCapOpt' counts
--   and strips barriers in fused strict folds, 'CilAst' fuses
--   chunk splices and collects labels in one strict-set pass, and
--   'CabalClrSources' threads difference lists plus one strict
--   flag map.
--
-- Every helper is output-identical to the shape it replaces (first
-- occurrence wins, same traversal order, same bytes); the
-- @PerfClrEmitB3Check@ agreement legs pin that identity, the scaling
-- legs pin the allocation drop, and the refusal legs pin the
-- fail-closed behavior.
supportedExtSet :: Set.Set String
supportedExtSet = Set.fromList supportedExts

-- | The non-legacy framework scopes that select the type-forwarded
-- title parent (a strict set: @O(log N)@, no per-call list).
frameworkExtSet :: Set.Set String
frameworkExtSet = Set.fromList [extSysRuntime, extSysConsole, extSysNumerics]

-- | True when the named external assembly is admitted: the locked
-- Day-1 set plus every policy-authorized assembly (strict-set single
-- probe, no per-call list allocation; See Note [B3 CLR Emit Perf]).
isSupportedExtName :: ClrHostFfiPolicy -> String -> Bool
isSupportedExtName policy name =
  Set.member name supportedExtSet || extAllowed policy name

-- | Supported external reference under the policy: the locked
-- Day-1 set (@mscorlib@ plus the .NET 10 framework scopes) plus
-- every assembly explicitly authorized by the policy. With the
-- default policy this is exactly the Day-1 check.
supportedExt :: ClrHostFfiPolicy -> CilTypeRef -> Bool
supportedExt policy r = case ctrAssembly r of
  Nothing -> False
  Just name -> isSupportedExtName policy name

-- | One explicitly authorized external assembly: its metadata name,
-- four-part version, and public-key-token blob.
data ExtAssemblySpec = ExtAssemblySpec
  { easName :: String
  , easVersion :: (Word32, Word32, Word32, Word32)
  , easToken :: [Word8]
  } deriving (Eq, Show)

-- | Opt-in managed host-VM FFI policy (ADR 0032 §3). 'chfpExtraAssemblies'
-- lists external .NET assemblies admitted beyond the locked Day-1 set
-- ('supportedExts'). The empty policy reproduces Day-1 behavior exactly.
newtype ClrHostFfiPolicy = ClrHostFfiPolicy
  { chfpExtraAssemblies :: [ExtAssemblySpec]
  } deriving (Eq, Show)

-- | The default (locked) policy: no extra assemblies admitted.
defaultClrHostFfiPolicy :: ClrHostFfiPolicy
defaultClrHostFfiPolicy = ClrHostFfiPolicy []

-- | A .NET 10 shared-framework assembly reference: version @10.0.0.0@
-- with the shared framework public-key token @b03f5f7f11d50a3a@.
dotnet10FrameworkAssembly :: String -> ExtAssemblySpec
dotnet10FrameworkAssembly name =
  ExtAssemblySpec name (10, 0, 0, 0)
    [0xB0, 0x3F, 0x5F, 0x7F, 0x11, 0xD5, 0x0A, 0x3A]

-- | True when the named assembly is explicitly authorized by the policy.
extAllowed :: ClrHostFfiPolicy -> String -> Bool
extAllowed policy name =
  any ((== name) . easName) (chfpExtraAssemblies policy)

-- | Assembly version for an @AssemblyRef@ row under the policy: custom
-- specs first, then the Day-1 table.
extAssemblyVersionWith
  :: ClrHostFfiPolicy -> String -> (Word32, Word32, Word32, Word32)
extAssemblyVersionWith policy name =
  case [easVersion s | s <- chfpExtraAssemblies policy, easName s == name] of
    (v : _) -> v
    [] -> extAssemblyVersion name

-- | Assembly public-key-token blob for an @AssemblyRef@ row under the
-- policy: custom specs first, then the Day-1 table.
extAssemblyPktWith :: ClrHostFfiPolicy -> String -> [Word8]
extAssemblyPktWith policy name =
  case [easToken s | s <- chfpExtraAssemblies policy, easName s == name] of
    (t : _) -> t
    [] -> extAssemblyPkt name

-- | Assembly version for an @AssemblyRef@ row: @4.0.0.0@ for the legacy
-- scope, @10.0.0.0@ for the .NET 10 framework assemblies.
extAssemblyVersion :: String -> (Word32, Word32, Word32, Word32)
extAssemblyVersion name
  | name == mscorlibName = (4, 0, 0, 0)
  | otherwise = (10, 0, 0, 0)

-- | Assembly public-key-token blob for an @AssemblyRef@ row: the ECMA
-- key for the legacy scope, the shared framework token
-- @b03f5f7f11d50a3a@ for the .NET 10 assemblies.
extAssemblyPkt :: String -> [Word8]
extAssemblyPkt name
  | name == mscorlibName = [0xB7, 0x7A, 0x5C, 0x56, 0x19, 0x34, 0xE0, 0x89]
  | otherwise = [0xB0, 0x3F, 0x5F, 0x7F, 0x11, 0xD5, 0x0A, 0x3A]

-- | Assembly-title attribute parent for an assembly: assemblies whose
-- code references a .NET 10 framework scope use the type-forwarded
-- @System.Runtime@ parent (leaving zero @mscorlib@ rows); every other
-- assembly keeps the legacy @mscorlib@ parent byte-for-byte.
-- Note [Interop title parent]
-- The assembly-title attribute parent must be chosen identically in
-- 'collectRefs' and 'buildModel' (both call 'titleAttrFor'): the
-- interop attributes ('SuppressGCTransition',
-- 'UnmanagedCallersOnly') name @System.Runtime@ scopes, so an
-- assembly whose only framework references come from those
-- attributes still takes the type-forwarded @System.Runtime@
-- parent. Choosing from code references alone in one call and the
-- full external set in the other flips the parent and fails model
-- building with @unlinked memberref parent@, so both calls consider
-- code plus interop-attribute references.
-- | Title-attribute parent under the policy: the type-forwarded
-- @System.Runtime@ parent only when the code references a locked
-- .NET 10 framework scope ('frameworkExtSet'). A policy-authorized
-- cross-module assembly (for example a sibling @.dll@ linked via
-- @AssemblyRef@/@MemberRef@) must NOT select it: doing so would
-- fabricate a spurious @System.Runtime@ @AssemblyRef@ whose only
-- member is the assembly-title attribute, even though every core
-- type the assembly uses (for example its @mscorlib@ base) already
-- links through the legacy scope. Policy extras therefore keep the
-- legacy @mscorlib@ title parent, which 'collectRefs' always adds
-- to the reference set, so the parent is linked on both paths.
-- See Note [Interop title parent] for which reference set is passed.
titleAttrFor :: ClrHostFfiPolicy -> [CilTypeRef] -> CilTypeRef
titleAttrFor _policy refs
  | any isFramework (map ctrAssembly refs) = rtTitleAttr
  | otherwise = sysTitleAttr
  where
    isFramework :: Maybe String -> Bool
    isFramework Nothing = False
    isFramework (Just a) = Set.member a frameworkExtSet

-- | @PInvokeMap@ flags for an unsafe cdecl leaf downcall with the
-- C charset: @NoMangle | CharSetAnsi | CallConvCdecl@.
pinvokeFlagsCdecl :: Word32
pinvokeFlagsCdecl = 0x0001 .|. 0x0002 .|. 0x0200

-- | @PInvokeMap@ flags for a safe cdecl leaf downcall: the unsafe
-- cdecl bits plus @SupportsLastError@ (@0x0040@), so the caller can
-- observe @Marshal.GetLastPInvokeError@ after a safe transition.
-- See Note [Static PInvoke Foreign Calls] in "JstgToCil".
pinvokeFlagsCdeclSafe :: Word32
pinvokeFlagsCdeclSafe = pinvokeFlagsCdecl .|. 0x0040

-- | Validate one P/Invoke declaration before it reaches an
-- @ImplMap@ row: flags (see 'checkPInvokeFlags'), non-empty module
-- and entry names, and no NUL byte in either name (the @#Strings@
-- heap is NUL-terminated, so a NUL would silently truncate the
-- import the runtime resolves).
checkPInvokeDecl :: CilPInvoke -> Either String ()
checkPInvokeDecl pinv = do
  check (not (null (piModule pinv))) "empty pinvoke module"
  check (not (null (piEntry pinv))) "empty pinvoke entry point"
  check ('\0' `notElem` piModule pinv) "NUL byte in pinvoke module"
  check ('\0' `notElem` piEntry pinv) "NUL byte in pinvoke entry point"
  checkPInvokeFlags (piFlags pinv)

-- | Every @PInvokeMap@ attribute bit ECMA-335 II.23.1.8 defines:
-- @NoMangle@ (0x0001), @CharSet@ mask (0x0007), @BestFit@ mask
-- (0x0030), @SupportsLastError@ (0x0040), @CallConv@ mask (0x0700),
-- and @ThrowOnUnmappableChar@ mask (0x3000). Any other bit has no
-- CoreCLR meaning and refuses fail-closed instead of emitting an
-- unverifiable @ImplMap@ row.
knownPInvokeMask :: Word32
knownPInvokeMask = 0x3777

-- | Validate @PInvokeMap@ mapping flags (ECMA-335 II.22.20, II.23.1.8)
-- before they reach the 16-bit @ImplMap.MappingFlags@ column:
-- unknown bits, out-of-range calling conventions (@0x0600@/@0x0700@),
-- doubly-set best-fit (@0x0030@) or unmappable (@0x3000@) masks, and
-- values wider than 16 bits (which 'u16' would silently truncate)
-- all refuse. @0x0000@ (charset-not-specified, @Winapi@ convention)
-- stays valid: it is what every existing Day-1 row encodes.
checkPInvokeFlags :: Word32 -> Either String ()
checkPInvokeFlags flags = do
  check (flags <= 0xFFFF) "pinvoke flags exceed 16-bit MappingFlags"
  check (flags .&. complement knownPInvokeMask == 0)
    "pinvoke flags carry unknown PInvokeMap bits"
  check ((flags .&. 0x0700) <= 0x0500)
    "pinvoke flags carry an invalid calling convention"
  check ((flags .&. 0x0030) /= 0x0030)
    "pinvoke flags set both best-fit mapping bits"
  check ((flags .&. 0x3000) /= 0x3000)
    "pinvoke flags set both unmappable-char mapping bits"

-- | @#Strings@ index 0 is the empty string (ECMA-335 II.24.2.3).
emptyHeapStart :: Word32
emptyHeapStart = 1

-- --------------------------------------------------- little-endian sinks

-- | Little-endian 16-bit value (input must fit in 16 bits).
u16 :: Word32 -> [Word8]
u16 v = [fromIntegral (v .&. 0xFF), fromIntegral ((v `shiftR` 8) .&. 0xFF)]

-- | Little-endian 32-bit value.
u32 :: Word32 -> [Word8]
u32 v =
  [ fromIntegral (v .&. 0xFF)
  , fromIntegral ((v `shiftR` 8) .&. 0xFF)
  , fromIntegral ((v `shiftR` 16) .&. 0xFF)
  , fromIntegral ((v `shiftR` 24) .&. 0xFF)
  ]

-- | Little-endian 64-bit value.
u64 :: Word64 -> [Word8]
u64 v = concatMap byteAt [0, 8, 16, 24, 32, 40, 48, 56]
  where
    byteAt :: Int -> [Word8]
    byteAt s = [fromIntegral ((v `shiftR` s) .&. 0xFF)]

-- | Little-endian 32-bit two's complement.
i32 :: Int32 -> [Word8]
i32 v = u32 (fromIntegral v)

-- | Little-endian 64-bit two's complement.
i64 :: Int64 -> [Word8]
i64 v = u64 (fromIntegral v)

-- | Align a value up to a power-of-two boundary.
alignUp :: Word32 -> Word32 -> Word32
alignUp v a = ((v + a - 1) `div` a) * a

-- Note [Total Scan Starts]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- Table row starts ('emitTables' parameter starts and per-'CilTypeDef'
-- field/method starts) and metadata stream offsets ('emitMetadataRoot')
-- are prefix sums with the final total dropped. The direct spelling
-- @init (scanl (+) base counts)@ is partial ('init' on @[]@), so all
-- three sites go through 'scanStarts': taking exactly @length counts@
-- prefix sums is 'init' on the always-non-empty 'scanl' result and
-- @[]@ on empty input, preserving the exact offsets of the shape it
-- replaces (See Note [B3 CLR Emit Perf]).
scanStarts :: Int -> [Int] -> [Int]
scanStarts base counts = take (length counts) (scanl (+) base counts)

-- ---------------------------------------------------------- heap builder

-- | Interning heaps for @#Strings@, @#US@ and @#Blob@. Offsets start
-- at 1: index/offset 0 is the reserved empty entry of each heap.
data HeapB = HeapB
  { hbStrMap :: Map.Map String Word32
  , hbStrNext :: Word32
  , hbUSMap :: Map.Map String Word32
  , hbUSNext :: Word32
  , hbBlobMap :: Map.Map [Word8] Word32
  , hbBlobNext :: Word32
  } deriving (Show)

-- | Empty heaps (offset 1 is free; 0 is the empty entry).
emptyHeapB :: HeapB
emptyHeapB = HeapB Map.empty emptyHeapStart Map.empty emptyHeapStart
  Map.empty emptyHeapStart

-- | Intern a @#Strings@ entry (UTF-8, NUL-terminated). Entries are
-- NUL-terminated, so an embedded NUL would silently truncate the heap
-- name CoreCLR resolves (type, method, module, or import name) and
-- refuses fail-closed here: this is the single funnel every @#Strings@
-- name passes through. (@#US@ user strings stay length-prefixed and
-- may carry NULs, so 'internUS' is untouched.)
internStr :: String -> HeapB -> Either String (Word32, HeapB)
internStr s hb
  | '\0' `elem` s = Left "CilDllWriter: NUL byte in #Strings entry"
  | otherwise = case Map.lookup s (hbStrMap hb) of
      Just off -> Right (off, hb)
      Nothing ->
        let off = hbStrNext hb
            size = fromIntegral (length (encodeUtf8 s) + 1) :: Word32
        in Right (off, hb { hbStrMap = Map.insert s off (hbStrMap hb)
                          , hbStrNext = off + size
                          })

-- | Intern a @#US@ entry (compressed length of UTF-16LE bytes + 1,
-- then the bytes, then a 0/1 trailer byte per ECMA-335 II.24.2.4).
internUS :: String -> HeapB -> (Word32, HeapB)
internUS s hb = case Map.lookup s (hbUSMap hb) of
  Just off -> (off, hb)
  Nothing ->
    let units = encodeUtf16LE s
        n = fromIntegral (length units) :: Word32
        -- Tier7 single-pass splice (See Note [Tier7 B3 Blob Builders]
        -- in 'CilBlobSig'): no intermediate prefix/body/suffix lists.
        entry = spliceBytesB7 (encodeCompressedUInt (n + 1)) units
          [if even (length units) then 0x00 else 0x01]
        off = hbUSNext hb
    in (off, hb { hbUSMap = Map.insert s off (hbUSMap hb)
                , hbUSNext = off + fromIntegral (length entry)
                })

-- | Intern a @#Blob@ entry (compressed length prefix).
internBlob :: [Word8] -> HeapB -> (Word32, HeapB)
internBlob bs hb = case Map.lookup bs (hbBlobMap hb) of
  Just off -> (off, hb)
  Nothing ->
    let entry = spliceBytesB7
          (encodeCompressedUInt (fromIntegral (length bs))) bs []
        off = hbBlobNext hb
    in (off, hb { hbBlobMap = Map.insert bs off (hbBlobMap hb)
                , hbBlobNext = off + fromIntegral (length entry)
                })

-- | Materialize a heap image: @total@ bytes with the offset-0 entry
-- zero-filled and each interned entry splatted at its offset. Gaps
-- cannot occur (offsets were allocated densely), but any gap reads as
-- zero, matching the heap readers.
materialize :: Word32 -> [(Word32, [Word8])] -> BS.ByteString
materialize total entries = BS.concat (go 0 (sortBy (comparing fst) entries))
  where
    go :: Word32 -> [(Word32, [Word8])] -> [BS.ByteString]
    go pos [] = [BS.replicate (fromIntegral (total - pos)) 0x00]
    go pos ((off, bs) : rest) =
      BS.replicate (fromIntegral (off - pos)) 0x00
        : BS.pack bs
        : go (off + fromIntegral (length bs)) rest

-- | @#Strings@ heap entries: UTF-8 plus NUL terminator.
stringEntries :: HeapB -> [(Word32, [Word8])]
stringEntries hb =
  [(off, spliceBytesB7 (encodeUtf8 s) [] [0x00])
    | (s, off) <- Map.toList (hbStrMap hb)]

-- | @#US@ heap entries: compressed length, UTF-16LE, trailer byte.
usEntries :: HeapB -> [(Word32, [Word8])]
usEntries hb = [(off, entry s) | (s, off) <- Map.toList (hbUSMap hb)]
  where
    entry :: String -> [Word8]
    entry s =
      let units = encodeUtf16LE s
      in spliceBytesB7
        (encodeCompressedUInt (fromIntegral (length units) + 1))
        units [if even (length units) then 0x00 else 0x01]

-- | @#Blob@ heap entries: compressed length prefix plus raw bytes.
blobEntries :: HeapB -> [(Word32, [Word8])]
blobEntries hb =
  [(off, spliceBytesB7
      (encodeCompressedUInt (fromIntegral (length bs))) bs [])
    | (bs, off) <- Map.toList (hbBlobMap hb)]

-- ------------------------------------------------------------ checking

-- | Refuse with a @CilDllWriter:@-prefixed message unless @True@.
check :: Bool -> String -> Either String ()
check True _ = Right ()
check False msg = Left ("CilDllWriter: " ++ msg)

-- | Framework type references for primitives that may appear in
-- instruction type-token positions (@box int32@ etc.).
sysInt32, sysInt64, sysSingle, sysDouble :: CilTypeRef
sysInt32 = CilTypeRef (Just mscorlibName) "System" "Int32"
sysInt64 = CilTypeRef (Just mscorlibName) "System" "Int64"
sysSingle = CilTypeRef (Just mscorlibName) "System" "Single"
sysDouble = CilTypeRef (Just mscorlibName) "System" "Double"

-- | More primitive token refs.
sysBoolean, sysChar, sysString, sysTitleAttr :: CilTypeRef
sysBoolean = CilTypeRef (Just mscorlibName) "System" "Boolean"
sysChar = CilTypeRef (Just mscorlibName) "System" "Char"
sysString = CilTypeRef (Just mscorlibName) "System" "String"
sysTitleAttr =
  CilTypeRef (Just mscorlibName) "System.Reflection" "AssemblyTitleAttribute"

-- | Full name of a type definition.
typeFullName :: CilTypeDef -> (String, String)
typeFullName td = (tdNamespace td, tdName td)

-- | Method lookup key: (namespace, type, method).
methodKey :: CilTypeDef -> CilMethod -> (String, String, String)
methodKey td m = (tdNamespace td, tdName td, metName m)

-- | Field lookup key: (namespace, type, field).
fieldKey :: CilTypeDef -> CilField -> (String, String, String)
fieldKey td f = (tdNamespace td, tdName td, fldName f)

-- | All 'CilTypeRef' occurrences in a type tree, preorder (single
-- fused pass via 'walkTypeAcc': no per-node @(++)@; See Note [B3 CLR
-- Emit Perf]).
walkType :: CilType -> [CilTypeRef]
walkType ty = walkTypeAcc ty []

-- | Accumulator behind 'walkType': preorder, output-identical to the
-- legacy @(++)@ recursion.
walkTypeAcc :: CilType -> [CilTypeRef] -> [CilTypeRef]
walkTypeAcc ty acc = case ty of
  TClass r -> r : acc
  TValueType r -> r : acc
  TSzArray e -> walkTypeAcc e acc
  -- A managed pointer names no extra row itself, but its pointee
  -- may (e.g. @TByRef (TClass r)@ in a call signature).
  TByRef e -> walkTypeAcc e acc
  TGenericInst h args -> walkTypeAcc h (foldr walkTypeAcc acc args)
  -- Scalar and otherwise row-free leaves (INV-QUAL-004: no catch-all
  -- wildcard on the sum type; every constructor is named).
  TVoid -> acc
  TInt32 -> acc
  TInt64 -> acc
  TNativeInt -> acc
  TFloat32 -> acc
  TFloat64 -> acc
  TBool -> acc
  TChar -> acc
  TUInt8 -> acc
  TString -> acc
  TObject -> acc
  TMVar _ -> acc

-- | References that must exist as TypeRef rows because a type appears
-- in an instruction type-token position. Primitives map to their
-- @System.*@ boxes; 'TSzArray' needs its element token (@newarr@).
tokenRefsOf :: CilType -> [CilTypeRef]
tokenRefsOf ty = case ty of
  TVoid -> []
  TInt32 -> [sysInt32]
  TInt64 -> [sysInt64]
  -- @native int@ never appears in an instruction type-token position
  -- (it only occurs in the delegate @.ctor@ signature blob).
  TNativeInt -> []
  TFloat32 -> [sysSingle]
  TFloat64 -> [sysDouble]
  TBool -> [sysBoolean]
  TChar -> [sysChar]
  TString -> [sysString]
  TObject -> [CilTypeRef (Just mscorlibName) "System" "Object"]
  TUInt8 -> [rtByte]
  TClass r -> [r]
  TValueType r -> [r]
  TSzArray e -> tokenRefsOf e
  -- A managed pointer never appears in an instruction type-token
  -- position; recurse so a class pointee still names its row.
  TByRef e -> tokenRefsOf e
  TGenericInst h args -> walkTypeAcc h (foldr walkTypeAcc [] args)
  TMVar _ -> []

-- | True for types that need a TypeSpec row in token position.
isCompoundType :: CilType -> Bool
isCompoundType ty = case ty of
  TGenericInst _ _ -> True
  TSzArray _ -> True
  _ -> False

-- | All 'TMVar' indexes occurring in a type tree (single fused pass
-- via 'walkMVarsAcc': no per-node @(++)@; See Note [B3 CLR Emit
-- Perf]).
walkMVars :: CilType -> [Word32]
walkMVars ty = walkMVarsAcc ty []

-- | Accumulator behind 'walkMVars': output-identical to the legacy
-- @(++)@ recursion.
walkMVarsAcc :: CilType -> [Word32] -> [Word32]
walkMVarsAcc ty acc = case ty of
  TSzArray e -> walkMVarsAcc e acc
  TGenericInst h args -> walkMVarsAcc h (foldr walkMVarsAcc acc args)
  TMVar i -> i : acc
  -- Everything else carries no 'TMVar' by the legacy shape
  -- (INV-QUAL-004: no catch-all wildcard; every constructor named).
  -- A managed pointer is opaque here exactly as before.
  TClass _ -> acc
  TValueType _ -> acc
  TByRef _ -> acc
  TVoid -> acc
  TInt32 -> acc
  TInt64 -> acc
  TNativeInt -> acc
  TFloat32 -> acc
  TFloat64 -> acc
  TBool -> acc
  TChar -> acc
  TUInt8 -> acc
  TString -> acc
  TObject -> acc

-- | True when no 'TMVar' occurs anywhere in the type.
noMVars :: CilType -> Bool
noMVars = null . walkMVars

-- | First-occurrence-order deduplication (deterministic).
dedup :: Ord a => [a] -> [a]
dedup = go Set.empty
  where
    go :: Ord a => Set.Set a -> [a] -> [a]
    go _ [] = []
    go seen (x : xs)
      | Set.member x seen = go seen xs
      | otherwise = x : go (Set.insert x seen) xs

-- ------------------------------------------------------------ B3 packing
--
-- Note [B3 Signature Packing]
-- B3 packs the @#Blob@ heap inputs before interning: identical
-- signature blobs intern once, so heap offsets stay dense and the
-- interning fold skips redundant work. 'compactBlobTableB3' keeps
-- first-occurrence order (byte-identical to the un-deduplicated
-- traversal, the same guarantee as the local 'dedup'), while
-- 'canonicalBlobTableB3' sorts the survivors for row-order-free
-- tables (@TypeSpec@, @StandAloneSig@). 'blobDedupSavingsB3' counts
-- saved blob entries (never negative). All three are thin,
-- general-purpose wrappers over 'CilBlobSig' so the packing rule
-- has exactly one definition site (See Note [B3 Blob Dedup]).

-- | First-occurrence blob-table compaction (byte-identical offsets).
compactBlobTableB3 :: [[Word8]] -> [[Word8]]
compactBlobTableB3 = dedupBlobsB3

-- | Canonical blob-table order for row-order-free tables.
canonicalBlobTableB3 :: [[Word8]] -> [[Word8]]
canonicalBlobTableB3 = canonicalBlobsB3

-- | Saved blob entries from B3 packing (never negative).
blobDedupSavingsB3 :: [[Word8]] -> Int
blobDedupSavingsB3 blobs = length blobs - length (dedupBlobsB3 blobs)

-- | Validate the assembly shape: names, versions, duplicates,
-- per-type/per-method checks. Returns the type map for callers.
-- | Assembly validation under the policy: external call/field targets
-- must live in the Day-1 set or an explicitly authorized policy
-- assembly.
checkAssembly
  :: ClrHostFfiPolicy
  -> CilAssembly
  -> Either String (Map.Map (String, String) CilTypeDef)
checkAssembly policy asm = do
  check (not (null (caName asm))) "empty assembly name"
  check (not (null (caTypes asm))) "empty type list"
  checkVersion asm
  checkCliTableBounds asm
  let tds = caTypes asm
      names = map typeFullName tds
  check (length names == length (dedup names)) "duplicate type full name"
  let typeMap = Map.fromList [(typeFullName td, td) | td <- tds]
      memberIdx = Map.fromList [(typeFullName td, indexMembers td) | td <- tds]
  mapM_ (checkType policy typeMap memberIdx) tds
  case caEntryPoint asm of
    Nothing -> Right ()
    Just ep -> checkEntryPoint typeMap ep
  Right typeMap

-- | Version components must fit in 16 bits (metadata @u16@ columns).
checkVersion :: CilAssembly -> Either String ()
checkVersion asm = mapM_ fits
  [ ("major", verMajor v), ("minor", verMinor v)
  , ("build", verBuild v), ("revision", verRevision v)
  ]
  where
    v = caVersion asm
    fits :: (String, Word32) -> Either String ()
    fits (what, n) =
      check (n <= 0xFFFF) ("bad assembly version " ++ what)

-- | Maximum rows in any ECMA-335 @#~@ table: the tilde header stores
-- row counts as @u32@, but coded/routine indexes and the verifier
-- contract cap a table at the 24-bit RID space ('checkCount' in
-- 'emitTables' enforces the same bound late; this early refusal
-- fails before any model/heap construction on an oversized input).
maxCliTableRows :: Int
maxCliTableRows = 0xFFFFFF

-- | Refuse one CLI table whose row count exceeds 'maxCliTableRows'.
checkTableRowBound :: String -> Int -> Either String ()
checkTableRowBound what n =
  check (n <= maxCliTableRows)
    ("CLI table " ++ what ++ " row count " ++ show n
      ++ " exceeds maximum row bound " ++ show maxCliTableRows)

-- | Early PE/CLI bounds refusal over the assembly shape: every
-- modelled table row count, plus the per-method @u16@ width bounds
-- the Param sequence numbers and local indexes live in. A method
-- with more than 65535 parameters otherwise emits a wrapped Param
-- sequence (@coded16@ truncation in 'paramRow') and a silently
-- corrupt row index space.
checkCliTableBounds :: CilAssembly -> Either String ()
checkCliTableBounds asm = do
  checkTableRowBound "TypeDef" (1 + length (caTypes asm))
  checkTableRowBound "MethodDef" (length allMethods)
  checkTableRowBound "Field" (length allFields)
  checkTableRowBound "Param" (length allParams)
  mapM_ checkMethodBounds allMethods
  where
    allMethods = [m | td <- caTypes asm, m <- tdMethods td]
    allFields = [f | td <- caTypes asm, f <- tdFields td]
    allParams = [pp | m <- allMethods, pp <- metParams m]
    checkMethodBounds m = do
      check (length (metParams m) <= 0xFFFF)
        ("method " ++ metName m ++ " param count "
          ++ show (length (metParams m))
          ++ " exceeds u16 param sequence bound 65535")
      check (length (metLocals m) <= 0xFFFF)
        ("method " ++ metName m ++ " local count "
          ++ show (length (metLocals m))
          ++ " exceeds u16 local index bound 65535")

-- | The entry point must name a defined static managed method.
checkEntryPoint
  :: Map.Map (String, String) CilTypeDef -> CilEntryPoint -> Either String ()
checkEntryPoint typeMap ep = do
  td <- maybe (Left ("CilDllWriter: unknown entry point type "
      ++ epNamespace ep ++ "." ++ epType ep))
    Right (Map.lookup (epNamespace ep, epType ep) typeMap)
  m <- maybe (Left ("CilDllWriter: unknown entry point method "
      ++ epMethod ep)) Right
    (lookupMethod td (epMethod ep))
  check (metStatic m) "entry point method must be static"
  -- The CLR host resolves the entry token only for @void Main()@ or
  -- @void Main(string[])@; any other shape verifies structurally yet
  -- fails to launch under @dotnet@, so it refuses here instead. This
  -- matters for joint multi-module assemblies whose dedicated entry
  -- type is synthesized by the lowerer (see Note [Boot Assembly
  -- Entry] in "JstgToCil"), never by hand.
  check (metReturn m == TVoid
    && (null (metParams m)
      || metParams m == [("args", TSzArray TString)]))
    "entry point method must be void Main() or void Main(string[])"
  case metPInvoke m of
    Nothing -> Right ()
    Just _ -> Left "CilDllWriter: entry point method must be managed"

-- | Look a method up by name in a type definition.
lookupMethod :: CilTypeDef -> String -> Maybe CilMethod
lookupMethod td name =
  case filter (\m -> metName m == name) (tdMethods td) of
    [m] -> Just m
    _ -> Nothing

-- | Per-type member index for call\/field validation. A linear scan
-- per instruction is quadratic on the 18,508-method
-- @GHC.Internal.Classes@ code class (every call site re-scans every
-- method); the index keeps the whole 207-module verification linear.
data MemberIndex = MemberIndex
  { miMethods :: !(Map.Map String CilMethod)
  , miFields :: !(Map.Map String CilField)
  } deriving (Show)

-- | Build the member index for one type definition.
indexMembers :: CilTypeDef -> MemberIndex
indexMembers td = MemberIndex
  (Map.fromList [(metName m, m) | m <- tdMethods td])
  (Map.fromList [(fldName f, f) | f <- tdFields td])

-- | Type validation under the policy.
checkType
  :: ClrHostFfiPolicy
  -> Map.Map (String, String) CilTypeDef
  -> Map.Map (String, String) MemberIndex
  -> CilTypeDef -> Either String ()
checkType policy typeMap memberIdx td = do
  check (not (null (tdName td)))
    ("empty type name in namespace " ++ tdNamespace td)
  check (not (null (tdMethods td)))
    ("empty method list in type " ++ show (typeFullName td))
  let mnames = map metName (tdMethods td)
  check (length mnames == length (dedup mnames))
    ("duplicate method name in type " ++ show (typeFullName td))
  let fnames = map fldName (tdFields td)
  check (length fnames == length (dedup fnames))
    ("duplicate field name in type " ++ show (typeFullName td))
  mapM_ checkField (tdFields td)
  let localSet = Map.keysSet typeMap
  mapM_ (checkMethod policy localSet memberIdx td) (tdMethods td)

-- | Field names must be non-empty and types non-void.
checkField :: CilField -> Either String ()
checkField f = do
  check (not (null (fldName f))) "empty field name"
  check (not (isVoidType (fldType f))) "void field type"
  checkTypeDepth (fldType f)

-- | Maximum structural nesting of a signature type tree. The blob
-- encoder and the verifier both recurse over the type tree, so an
-- adversarially / accidentally deep @TSzArray@/@TByRef@/
-- @TGenericInst@ nest must refuse at validation instead of exhausting
-- the stack during emission. Mirrors @PeCliVerifier.maxSigDepth@.
maxWriterTypeDepth :: Int
maxWriterTypeDepth = 64

checkTypeDepth :: CilType -> Either String ()
checkTypeDepth = go 0
  where
    go :: Int -> CilType -> Either String ()
    go depth t
      | depth > maxWriterTypeDepth =
          Left ("CilDllWriter: signature type exceeds maximum nesting depth "
            ++ show maxWriterTypeDepth)
      | otherwise = case t of
          TSzArray e -> go (depth + 1) e
          TByRef e -> go (depth + 1) e
          TGenericInst h args -> go depth h >> mapM_ (go (depth + 1)) args
          TVoid -> Right ()
          TInt32 -> Right ()
          TInt64 -> Right ()
          TNativeInt -> Right ()
          TFloat32 -> Right ()
          TFloat64 -> Right ()
          TBool -> Right ()
          TChar -> Right ()
          TUInt8 -> Right ()
          TString -> Right ()
          TObject -> Right ()
          TClass _ -> Right ()
          TValueType _ -> Right ()
          TMVar _ -> Right ()

-- Note [Tier-3 Runtime Delegate Bodies]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
-- Every method housed in a @MulticastDelegate@ subclass that is not a
-- @P\/Invoke@ leaf (the Tier-3 @ffi-downcall-upcall:callback@ @CbDel@
-- @.ctor@\/@Invoke@ pair) is runtime-provided: ECMA-335 II.14.6
-- mandates @ImplFlags = runtime@ with @RVA = 0@ and an empty body.
-- 'isRuntimeManaged' therefore classifies by shape alone (delegate
-- home, no leaf); 'checkMethod' then refuses every non-conforming
-- shape fail-closed (non-instance, non-empty body, locals,
-- 'metUnmanagedCallersOnly'). Classifying by body contents instead
-- would let a body-bearing @.ctor@ slide into the ordinary-method arm,
-- where validation passes it and the image silently misdescribes the
-- runtime-provided method -- the exact silent-drop 'writeDllWith'
-- performs on classified methods it excludes from body layout.
--
-- | Validate one method under the policy: signature, locals, then every
-- instruction. A 'metPInvoke' method is an unmanaged-leaf downcall: it
-- must be static and non-virtual with an empty body and no locals. A
-- runtime method of a @MulticastDelegate@ subclass ('isRuntimeManaged')
-- is the dual case: an instance method with an empty body and no locals
-- whose implementation the runtime provides (ECMA-335 II.14.6, see
-- Note [Tier-3 Runtime Delegate Bodies]).
checkMethod
  :: ClrHostFfiPolicy
  -> Set.Set (String, String)
  -> Map.Map (String, String) MemberIndex
  -> CilTypeDef
  -> CilMethod
  -> Either String ()
checkMethod policy localSet memberIdx parent m = do
  check (not (null (metName m))) "empty method name"
  mapM_ checkSigType (map snd (metParams m))
  mapM_ checkSigType (map locType (metLocals m))
  check (noMVars (metReturn m)) "mvar outside generic signature"
  checkTypeDepth (metReturn m)
  check (not (metUnmanagedCallersOnly m) || metStatic m)
    "uco method must be static"
  check (not (metUnmanagedCallersOnly m) || not (metVirtual m))
    "uco method must be non-virtual"
  check (not (metUnmanagedCallersOnly m) || metPInvoke m == Nothing)
    "uco method must not be pinvoke"
  case metPInvoke m of
    Nothing
      | isRuntimeManaged parent m -> do
          check (not (metStatic m)) "runtime method must be an instance method"
          check (null (metBody m)) "runtime method must have no body"
          check (null (metLocals m)) "runtime method must have no locals"
          check (not (metUnmanagedCallersOnly m))
            "runtime method must not be unmanaged-callers-only"
      | otherwise -> do
          checkLabels (metBody m)
          checkTailTerminal (metBody m)
          mapM_ (checkInstr policy localSet memberIdx m) (metBody m)
    Just pinv -> do
      check (metStatic m) "pinvoke method must be static"
      check (not (metVirtual m)) "pinvoke method must be non-virtual"
      check (null (metBody m)) "pinvoke method must have no body"
      check (null (metLocals m)) "pinvoke method must have no locals"
      checkPInvokeDecl pinv
  where
    checkSigType :: CilType -> Either String ()
    checkSigType t = do
      check (not (isVoidType t)) "void type outside return position"
      check (noMVars t) "mvar outside generic signature"
      checkTypeDepth t

-- | Label discipline: no duplicate definitions, every branch target
-- defined, no dangling label at the end, no branch into nothing.
checkLabels :: [CilInstr] -> Either String ()
checkLabels body = do
  let defs = [n | ILabel (Label n) <- body]
  check (length defs == length (dedup defs)) "duplicate label"
  let defSet = Set.fromList defs
  mapM_ (checkTarget defSet) body
  case reverse body of
    (ILabel (Label n) : _) ->
      Left ("CilDllWriter: dangling label " ++ n)
    _ -> Right ()
  where
    checkTarget :: Set.Set String -> CilInstr -> Either String ()
    checkTarget defSet instr = case instr of
      IBr l -> need defSet l
      IBrTrue l -> need defSet l
      IBrFalse l -> need defSet l
      IBeq l -> need defSet l
      IBge l -> need defSet l
      IBgeUn l -> need defSet l
      IBgt l -> need defSet l
      IBgtUn l -> need defSet l
      IBle l -> need defSet l
      IBleUn l -> need defSet l
      IBlt l -> need defSet l
      IBltUn l -> need defSet l
      IBneUn l -> need defSet l
      ISwitch ls -> mapM_ (need defSet) ls
      IVolatile inner -> checkTarget defSet inner
      ITail inner -> checkTarget defSet inner
      _ -> Right ()
    need :: Set.Set String -> Label -> Either String ()
    need defSet (Label n) =
      check (Set.member n defSet) ("unresolved branch label " ++ n)

-- | Instruction validation under the policy.
checkInstr
  :: ClrHostFfiPolicy
  -> Set.Set (String, String)
  -> Map.Map (String, String) MemberIndex
  -> CilMethod
  -> CilInstr
  -> Either String ()
checkInstr policy localSet memberIdx m instr =
  let nargs = fromIntegral (length (metParams m))
        + (if metStatic m then 0 else 1) :: Word32
      nlocs = fromIntegral (length (metLocals m)) :: Word32
      argOk n = check (n <= 0xFFFF) "argument index out of range"
        >> check (n < nargs) "argument index out of range"
      locOk n = check (n <= 0xFFFF) "local index out of range"
        >> check (n < nlocs) "local index out of range"
  in case instr of
    ILabel _ -> Right ()
    INop -> Right ()
    ILdcI4 _ -> Right ()
    ILdcI8 _ -> Right ()
    ILdcR4 _ -> Right ()
    ILdcR8 _ -> Right ()
    ILdStr _ -> Right ()
    ILdNull -> Right ()
    ILdArg n -> argOk n
    ILdLoc n -> locOk n
    IStLoc n -> locOk n
    IStArg n -> argOk n
    ILdArgA n -> argOk n
    ILdLocA n -> locOk n
    ILdInd _ -> Right ()
    IStInd _ -> Right ()
    ILdFld site -> checkFieldSite policy localSet memberIdx site
    ILdFldA site -> checkFieldSite policy localSet memberIdx site
    IStFld site -> checkFieldSite policy localSet memberIdx site
    ILdSFld site -> checkFieldSite policy localSet memberIdx site
    IStSFld site -> checkFieldSite policy localSet memberIdx site
    INewObj site -> checkCallSite policy localSet memberIdx True site
    ICall site -> checkCallSite policy localSet memberIdx False site
    ICallVirt site -> do
      check (csHasThis site) "callvirt needs an instance site"
      checkCallSite policy localSet memberIdx False site
    ILdftn site -> checkCallSite policy localSet memberIdx False site
    IRet -> Right ()
    IAdd -> Right ()
    ISub -> Right ()
    IMul -> Right ()
    IAddOvf -> Right ()
    ISubOvf -> Right ()
    IMulOvf -> Right ()
    IAddOvfUn -> Right ()
    ISubOvfUn -> Right ()
    IMulOvfUn -> Right ()
    IDiv -> Right ()
    IDivUn -> Right ()
    IRem -> Right ()
    IRemUn -> Right ()
    IAnd -> Right ()
    IOr -> Right ()
    IXor -> Right ()
    IShl -> Right ()
    IShr -> Right ()
    IShrUn -> Right ()
    INeg -> Right ()
    INot -> Right ()
    ICeq -> Right ()
    ICgt -> Right ()
    ICgtUn -> Right ()
    IClt -> Right ()
    ICltUn -> Right ()
    IConv _ -> Right ()
    IBr _ -> Right ()
    IBrTrue _ -> Right ()
    IBrFalse _ -> Right ()
    IBeq _ -> Right ()
    IBge _ -> Right ()
    IBgeUn _ -> Right ()
    IBgt _ -> Right ()
    IBgtUn _ -> Right ()
    IBle _ -> Right ()
    IBleUn _ -> Right ()
    IBlt _ -> Right ()
    IBltUn _ -> Right ()
    IBneUn _ -> Right ()
    ISwitch _ -> Right ()
    IDup -> Right ()
    IPop -> Right ()
    IBox t -> checkTokenType t
    IUnboxAny t -> checkTokenType t
    ICastClass t -> checkTokenType t
    IIsInst t -> checkTokenType t
    INewArr t -> checkTokenType t
    ILdLen -> Right ()
    ILdElemA t -> checkTokenType t
    ILdElem _ -> Right ()
    IStElem _ -> Right ()
    IThrow -> Right ()
    IVolatile inner -> checkPrefix inner >> checkInstr policy localSet memberIdx m inner
    ITail inner -> checkPrefix inner >> checkInstr policy localSet memberIdx m inner
      >> checkTailCall m inner
  where
    checkPrefix :: CilInstr -> Either String ()
    checkPrefix inner = case inner of
      ILabel _ -> Left "CilDllWriter: prefix on label"
      IVolatile _ -> Left "CilDllWriter: nested prefix"
      ITail _ -> Left "CilDllWriter: nested prefix"
      _ -> Right ()
    -- | A @tail.@ prefix must wrap a managed call whose return type
    -- matches the enclosing method's: any other callee (including
    -- @newobj@) or a crossed return boundary is unverifiable (see
    -- Note [Tail call protected contexts] in 'JstgToCil'). A plain
    -- @call@ under the prefix must additionally be a direct static
    -- call (@hasThis@ false): the @$clrDirect@ workers are static
    -- methods, and an instance-shaped plain @call@ token (which
    -- 'checkCallSite' cannot resolve for external parents) would
    -- encode an unverifiable @this@-less instance call.
    checkTailCall :: CilMethod -> CilInstr -> Either String ()
    checkTailCall meth inner = case inner of
      ICall site -> check (not (csHasThis site))
        "CilDllWriter: tail. call must target a static method"
        >> matchReturn site
      ICallVirt site -> matchReturn site
      _ -> Left "CilDllWriter: tail prefix on non-call"
      where
        matchReturn :: CallSite -> Either String ()
        matchReturn site
          | csReturn site == metReturn meth = Right ()
          | otherwise = Left "CilDllWriter: tail call return type mismatch"
    checkTokenType :: CilType -> Either String ()
    checkTokenType t =
      check (not (isVoidType t)) "void type in token position"

-- | Every @tail.@ prefix must be immediately returned from (ECMA-335
-- I.12.4.2.8.2.3): a prefix anywhere else encodes but never verifies,
-- so the writer refuses it instead of emitting an unverifiable image.
checkTailTerminal :: [CilInstr] -> Either String ()
checkTailTerminal [] = Right ()
checkTailTerminal (ITail _ : IRet : rest) = checkTailTerminal rest
checkTailTerminal (ITail _ : _) =
  Left "CilDllWriter: non-terminal or misplaced tail prefix"
checkTailTerminal (_ : rest) = checkTailTerminal rest

-- | Field-access-site validation under the policy.
checkFieldSite
  :: ClrHostFfiPolicy
  -> Set.Set (String, String)
  -> Map.Map (String, String) MemberIndex
  -> FieldRefSite
  -> Either String ()
checkFieldSite policy localSet memberIdx site = do
  check (not (null (frName site))) "empty field name"
  check (not (isVoidType (frFieldType site))) "void field type"
  case ctrAssembly (frType site) of
    Nothing -> do
      let key = (ctrNamespace (frType site), ctrName (frType site))
      check (Set.member key localSet)
        ("unknown local field parent " ++ show key)
      idx <- maybe (Left "CilDllWriter: internal error") Right
        (Map.lookup key memberIdx)
      f <- maybe (Left ("CilDllWriter: unknown field " ++ frName site))
        Right (Map.lookup (frName site) (miFields idx))
      check (fldType f == frFieldType site) "field type mismatch"
    Just ext ->
      check (isSupportedExtName policy ext)
        ("unsupported external assembly " ++ ext)

-- | Call-site validation under the policy. @isNewObj@ selects @.ctor@
-- discipline.
checkCallSite
  :: ClrHostFfiPolicy
  -> Set.Set (String, String)
  -> Map.Map (String, String) MemberIndex
  -> Bool
  -> CallSite
  -> Either String ()
checkCallSite policy localSet memberIdx isNewObj site = do
  check (not (null (csMethod site))) "empty method name"
  let genArgs = csGenericArgs site
  checkSiteType True (csReturn site)
  mapM_ (checkSiteType False) (csParams site ++ genArgs)
  let mvars = concatMap walkMVars (csReturn site : csParams site)
  if null genArgs
    then check (null mvars) "mvar outside generic call"
    else do
      check (not isNewObj) "generic newobj unsupported"
      mapM_ (\i -> check (i < fromIntegral (length genArgs))
        "mvar index out of range") mvars
  case ctrAssembly (csType site) of
    Nothing -> do
      check (null genArgs) "generic local call unsupported"
      let key = (ctrNamespace (csType site), ctrName (csType site))
      check (Set.member key localSet)
        ("unknown local call target " ++ show key)
      idx <- maybe (Left "CilDllWriter: internal error") Right
        (Map.lookup key memberIdx)
      let want = if isNewObj then ".ctor" else csMethod site
      m <- maybe (Left ("CilDllWriter: unknown method " ++ want)) Right
        (Map.lookup want (miMethods idx))
      check (csHasThis site == not (metStatic m)) "hasThis mismatch"
      check (length (csParams site) == length (metParams m))
        "parameter count mismatch"
      check (csReturn site == metReturn m) "return type mismatch"
      whenNewObj site
    Just ext -> do
      check (isSupportedExtName policy ext)
        ("unsupported external assembly " ++ ext)
      whenNewObj site
  where
    checkSiteType :: Bool -> CilType -> Either String ()
    checkSiteType isRet t = do
      check (not (isVoidType t) || isRet)
        "void type outside return position"
      checkGenericArgs t
    checkGenericArgs :: CilType -> Either String ()
    checkGenericArgs t = case t of
      TGenericInst _ args -> do
        check (not (null args)) "empty generic instantiation"
        mapM_ checkGenericArgs args
      TSzArray e -> checkGenericArgs e
      _ -> Right ()
    whenNewObj :: CallSite -> Either String ()
    whenNewObj s =
      if isNewObj
        then do
          check (csMethod s == ".ctor") "newobj target must be .ctor"
          check (isVoidType (csReturn s)) "newobj must return void"
          check (csHasThis s) "newobj needs an instance site"
        else Right ()

-- --------------------------------------------- reference collection

-- | A type in an instruction type-token position: its refs plus an
-- optional TypeSpec need (compound operands).
tokenPosRefs :: CilType -> ([CilTypeRef], [CilType])
tokenPosRefs t =
  (dedup (walkType t ++ tokenRefsOf t)
  , [t | isCompoundType t])

-- | Collect every referenced 'CilTypeRef' in deterministic traversal
-- order: extends, fields, method signatures, locals, then body order.
-- Local refs must name defined types; external refs must live in one
-- of 'supportedExts'. The assembly-title attribute parent follows
-- 'titleAttrFor' (legacy @mscorlib@ unless the code references a .NET
-- 10 framework scope); P/Invoke methods contribute their interop
-- attribute refs. Returns the distinct refs plus compound types that
-- need TypeSpec rows.
-- | Reference collection under the policy.
collectRefs
  :: ClrHostFfiPolicy
  -> CilAssembly
  -> Map.Map (String, String) CilTypeDef
  -> Either String ([CilTypeRef], [CilType])
collectRefs policy asm typeMap = do
  let localSet = Map.keysSet typeMap
      tds = caTypes asm
      -- Single traversal (See Note [B3 CLR Emit Perf]): the legacy
      -- shape rebuilt this list three times (two validation filters
      -- plus the packing binding below).
      codeRefs = allRefs tds
      -- The title parent must agree with the recomputation in
      -- 'buildModel' ('titleAttrFor' over the full external set):
      -- interop attributes ('SuppressGCTransition',
      -- 'UnmanagedCallersOnly') name @System.Runtime@ scopes, so an
      -- assembly whose only framework refs come from those
      -- attributes still takes the type-forwarded parent. Choosing
      -- from code refs alone flips the parent between the two calls
      -- and fails model building with @unlinked memberref parent@.
      interopAttrs = pinvokeAttrRefs tds ++ ucoAttrRefs tds
      titleAttr = titleAttrFor policy (codeRefs ++ interopAttrs)
      attrRefs = titleAttr : interopAttrs
  check (all (definedLocal localSet) (filter isLocal codeRefs))
    "unknown local type reference"
  check (all (supportedExt policy) (filter (not . isLocal) codeRefs))
    "unsupported external assembly"
  check (all (supportedExt policy) attrRefs) "unsupported external assembly"
  Right (dedup (codeRefs ++ attrRefs), dedup (allSpecs tds))
  where
    isLocal :: CilTypeRef -> Bool
    isLocal r = ctrAssembly r == Nothing
    definedLocal :: Set.Set (String, String) -> CilTypeRef -> Bool
    definedLocal localSet r =
      Set.member (ctrNamespace r, ctrName r) localSet
    pinvokeAttrRefs :: [CilTypeDef] -> [CilTypeRef]
    pinvokeAttrRefs ds
      | any needsSuppressGcTransition (concatMap tdMethods ds) =
          [rtSuppressGCTransitionAttr]
      | otherwise = []
    -- | The attribute parent for methods callable from native code.
    ucoAttrRefs :: [CilTypeDef] -> [CilTypeRef]
    ucoAttrRefs ds
      | any metUnmanagedCallersOnly (concatMap tdMethods ds) =
          [rtUnmanagedCallersOnlyAttr, rtSystemType]
      | otherwise = []
    allRefs :: [CilTypeDef] -> [CilTypeRef]
    allRefs ds = concatMap refsOfType ds
    refsOfType :: CilTypeDef -> [CilTypeRef]
    refsOfType td =
      tdExtends td : concatMap (walkType . fldType) (tdFields td)
        ++ concatMap refsOfMethod (tdMethods td)
    refsOfMethod :: CilMethod -> [CilTypeRef]
    refsOfMethod m =
      walkType (metReturn m)
        ++ concatMap (walkType . snd) (metParams m)
        ++ concatMap (walkType . locType) (metLocals m)
        ++ concatMap refsOfInstr (metBody m)
    refsOfInstr :: CilInstr -> [CilTypeRef]
    refsOfInstr instr = case instr of
      IBox t -> fst (tokenPosRefs t)
      IUnboxAny t -> fst (tokenPosRefs t)
      ICastClass t -> fst (tokenPosRefs t)
      IIsInst t -> fst (tokenPosRefs t)
      INewArr t -> fst (tokenPosRefs t)
      ILdElemA t -> fst (tokenPosRefs t)
      ILdFld site -> frType site : walkType (frFieldType site)
      ILdFldA site -> frType site : walkType (frFieldType site)
      IStFld site -> frType site : walkType (frFieldType site)
      ILdSFld site -> frType site : walkType (frFieldType site)
      IStSFld site -> frType site : walkType (frFieldType site)
      INewObj site -> callRefs site
      ICall site -> callRefs site
      ICallVirt site -> callRefs site
      ILdftn site -> callRefs site
      IVolatile inner -> refsOfInstr inner
      ITail inner -> refsOfInstr inner
      _ -> []
    callRefs :: CallSite -> [CilTypeRef]
    callRefs site =
      csType site : walkType (csReturn site)
        ++ concatMap walkType (csParams site)
        ++ concatMap walkType (csGenericArgs site)
    allSpecs :: [CilTypeDef] -> [CilType]
    allSpecs ds = concatMap specsOfType ds
    specsOfType :: CilTypeDef -> [CilType]
    specsOfType td = concatMap specsOfMethod (tdMethods td)
    specsOfMethod :: CilMethod -> [CilType]
    specsOfMethod m = concatMap specsOfInstr (metBody m)
    specsOfInstr :: CilInstr -> [CilType]
    specsOfInstr instr = case instr of
      IBox t -> snd (tokenPosRefs t)
      IUnboxAny t -> snd (tokenPosRefs t)
      ICastClass t -> snd (tokenPosRefs t)
      IIsInst t -> snd (tokenPosRefs t)
      INewArr t -> snd (tokenPosRefs t)
      ILdElemA t -> snd (tokenPosRefs t)
      IVolatile inner -> specsOfInstr inner
      ITail inner -> specsOfInstr inner
      _ -> []

-- ---------------------------------------------------------- link tables

-- | ECMA-335 table numbers (II.22) for the tables we emit.
tModule, tTypeRef, tTypeDef, tField :: Word32
tModule = 0x00
tTypeRef = 0x01
tTypeDef = 0x02
tField = 0x04

-- | More table numbers.
tMethodDef, tParam, tMemberRef, tCustomAttr :: Word32
tMethodDef = 0x06
tParam = 0x08
tMemberRef = 0x0A
tCustomAttr = 0x0C

-- | Remaining table numbers.
tStandAloneSig, tTypeSpec, tAssembly, tAssemblyRef, tMethodSpec :: Word32
tStandAloneSig = 0x11
tTypeSpec = 0x1B
tAssembly = 0x20
tAssemblyRef = 0x23
tMethodSpec = 0x2B

-- | Interop table numbers (ECMA-335 II.22): @ModuleRef@ and @ImplMap@.
tModuleRef, tImplMap :: Word32
tModuleRef = 0x1A
tImplMap = 0x1C

-- | Metadata token prefixes (high byte = table number).
tokTypeDef, tokTypeRef, tokField, tokMethodDef :: Word32 -> Word32
tokTypeDef r = 0x02000000 .|. r
tokTypeRef r = 0x01000000 .|. r
tokField r = 0x04000000 .|. r
tokMethodDef r = 0x06000000 .|. r

-- | More token constructors.
tokMemberRef, tokTypeSpec, tokMethodSpec, tokStandAloneSig :: Word32 -> Word32
tokMemberRef r = 0x0A000000 .|. r
tokTypeSpec r = 0x1B000000 .|. r
tokMethodSpec r = 0x2B000000 .|. r
tokStandAloneSig r = 0x11000000 .|. r

-- | User-string token: @0x70000000 | heap offset@.
tokUserString :: Word32 -> Word32
tokUserString off = 0x70000000 .|. off

-- | Everything the body encoder needs: row/token maps and heaps.
data Link = Link
  { lkTypedefRow :: Map.Map (String, String) Word32
  , lkMethodRow :: Map.Map (String, String, String) Word32
  , lkFieldRow :: Map.Map (String, String, String) Word32
  , lkTypeRefRow :: Map.Map CilTypeRef Word32
  , lkMemberRefTok :: Map.Map (Word32, String, [Word8]) Word32
  , lkMethodSpecTok :: Map.Map (Word32, [Word8]) Word32
  , lkTypeSpecTok :: Map.Map [Word8] Word32
  , lkStandAloneRow :: Map.Map [Word8] Word32
  , lkUSOffset :: Map.Map String Word32
  , lkHeap :: HeapB
  , lkTypeMap :: Map.Map (String, String) CilTypeDef
  } deriving (Show)

-- | Build the 'TypeDefOrRef' resolver from the row maps.
mkResolver :: Link -> TypeRefResolver
mkResolver lk ref = case ctrAssembly ref of
  Nothing -> case Map.lookup (ctrNamespace ref, ctrName ref)
    (lkTypedefRow lk) of
      Just row -> Right (TDORTypeDef row)
      Nothing -> Left "CilDllWriter: unlinked local type"
  Just _ -> case Map.lookup ref (lkTypeRefRow lk) of
    Just row -> Right (TDORTypeRef row)
    Nothing -> Left "CilDllWriter: unlinked external type"

-- | Token for a type in instruction operand position. Compound types
-- resolve through the TypeSpec table; primitives through their
-- @System.*@ TypeRef rows.
typeToken :: Link -> CilType -> Either String Word32
typeToken lk ty = case ty of
  TClass r -> refToken lk r
  TValueType r -> refToken lk r
  TInt32 -> refToken lk sysInt32
  TInt64 -> refToken lk sysInt64
  TFloat32 -> refToken lk sysSingle
  TFloat64 -> refToken lk sysDouble
  TBool -> refToken lk sysBoolean
  TChar -> refToken lk sysChar
  TUInt8 -> refToken lk rtByte
  TString -> refToken lk sysString
  TObject -> refToken lk (CilTypeRef (Just mscorlibName) "System" "Object")
  TVoid -> Left "CilDllWriter: void has no type token"
  -- A managed pointer is a call-signature annotation only; it can
  -- never name a type token (no @box@/@castclass@/@newarr@ over @&@).
  TByRef _ -> Left "CilDllWriter: byref has no type token"
  TMVar _ -> Left "CilDllWriter: mvar has no type token"
  TNativeInt -> Left "CilDllWriter: native int has no type token"
  TSzArray _ -> specToken lk ty
  TGenericInst _ _ -> specToken lk ty
  where
    specToken :: Link -> CilType -> Either String Word32
    specToken l t = do
      blob <- encodeTypeSig (mkResolver l) t
      maybe (Left "CilDllWriter: missing typespec") (Right . tokTypeSpec)
        (Map.lookup blob (lkTypeSpecTok l))

-- | TypeDef or TypeRef token for a 'CilTypeRef'.
refToken :: Link -> CilTypeRef -> Either String Word32
refToken lk ref = case ctrAssembly ref of
  Nothing -> maybe (Left "CilDllWriter: unlinked local type")
    (Right . tokTypeDef)
    (Map.lookup (ctrNamespace ref, ctrName ref) (lkTypedefRow lk))
  Just _ -> maybe (Left "CilDllWriter: unlinked external type")
    (Right . tokTypeRef) (Map.lookup ref (lkTypeRefRow lk))

-- | Method token for a call site: local MethodDef, external
-- MemberRef, generic-external MethodSpec.
callToken :: Link -> Bool -> CallSite -> Either String Word32
callToken lk isNewObj site = case ctrAssembly (csType site) of
  Nothing -> do
    let key = (ctrNamespace (csType site), ctrName (csType site)
              , if isNewObj then ".ctor" else csMethod site)
    row <- maybe (Left "CilDllWriter: unlinked method") Right
      (Map.lookup key (lkMethodRow lk))
    Right (tokMethodDef row)
  Just _ -> do
    parent <- refToken lk (csType site)
    -- ECMA-335 II.24.2.8 @MemberRefParent@: 3 tag bits, @TypeRef@ = 1.
    let parentCoded = (parent .&. 0x00FFFFFF) `shiftL` 3 .|. 1
    sig <- encodeMethodRefSig (mkResolver lk) (csHasThis site)
      (fromIntegral (length (csGenericArgs site)))
      (csReturn site) (csParams site)
    mref <- maybe (Left "CilDllWriter: unlinked memberref") Right
      (Map.lookup (parentCoded, csMethod site, sig) (lkMemberRefTok lk))
    if null (csGenericArgs site)
      then Right mref
      else do
        argBlobs <- mapM (encodeTypeSig (mkResolver lk))
          (csGenericArgs site)
        -- ECMA-335 II.23.2.15: @GENERICINST@ (0x0A) prefix, matching
        -- the 'collectMethodSpecKeys' instantiation blobs. Fused
        -- single-pass splice (See Note [B3 CLR Emit Perf]): no
        -- @(++)@ chain over per-argument blobs.
        countBytes <- encodeSigCount
          (fromIntegral (length (csGenericArgs site)))
        let inst = concatBlobsB7
              ([[0x0A], countBytes] ++ argBlobs) []
        maybe (Left "CilDllWriter: unlinked methodspec") Right
          (Map.lookup (mref, inst) (lkMethodSpecTok lk))

-- | Field token for a field access site.
fieldToken :: Link -> FieldRefSite -> Either String Word32
fieldToken lk site = case ctrAssembly (frType site) of
  Nothing -> maybe (Left "CilDllWriter: unlinked field")
    (Right . tokField)
    (Map.lookup (ctrNamespace (frType site), ctrName (frType site)
      , frName site) (lkFieldRow lk))
  Just _ -> do
    parent <- refToken lk (frType site)
    -- ECMA-335 II.24.2.8 @MemberRefParent@: 3 tag bits, @TypeRef@ = 1.
    let parentCoded = (parent .&. 0x00FFFFFF) `shiftL` 3 .|. 1
    sig <- encodeFieldSig (mkResolver lk) (frFieldType site)
    maybe (Left "CilDllWriter: unlinked memberref") Right
      (Map.lookup (parentCoded, frName site, sig) (lkMemberRefTok lk))

-- --------------------------------------------------- method bodies

-- | Strip 'ILabel' pseudo-ops: label-to-instruction-index map plus the
-- real instruction stream. Duplicate/dangling labels were refused in
-- validation.
stripLabels :: [CilInstr] -> (Map.Map String Int, [CilInstr])
stripLabels body = go body 0 Map.empty []
  where
    go :: [CilInstr] -> Int -> Map.Map String Int -> [CilInstr]
      -> (Map.Map String Int, [CilInstr])
    go [] _ defs acc = (defs, reverse acc)
    go (ILabel (Label n) : rest) idx defs acc =
      go rest idx (Map.insert n idx defs) acc
    go (instr : rest) idx defs acc = go rest (idx + 1) defs (instr : acc)

-- | The branch targets of an instruction (unwrapped prefixes).
branchTargets :: CilInstr -> [Label]
branchTargets instr = case instr of
  IBr l -> [l]
  IBrTrue l -> [l]
  IBrFalse l -> [l]
  IBeq l -> [l]
  IBge l -> [l]
  IBgeUn l -> [l]
  IBgt l -> [l]
  IBgtUn l -> [l]
  IBle l -> [l]
  IBleUn l -> [l]
  IBlt l -> [l]
  IBltUn l -> [l]
  IBneUn l -> [l]
  ISwitch ls -> ls
  IVolatile inner -> branchTargets inner
  ITail inner -> branchTargets inner
  _ -> []

-- | True for the single-target conditional/unconditional branches
-- (which have short forms); 'ISwitch' is always long.
isShortBranch :: CilInstr -> Bool
isShortBranch instr = case instr of
  ISwitch _ -> False
  IVolatile inner -> isShortBranch inner
  ITail inner -> isShortBranch inner
  _ -> not (null (branchTargets instr))

-- | Encoded size of one instruction. @longs@ holds the indexes of
-- branch instructions using the long form.
instrSize :: Set.Set Int -> Int -> CilInstr -> Int
instrSize longs idx instr = case instr of
  IVolatile inner -> 2 + instrSize longs idx inner
  ITail inner -> 2 + instrSize longs idx inner
  ILabel _ -> 0
  INop -> 1
  ILdcI4 v
    | v == -1 -> 1
    | 0 <= v && v <= 8 -> 1
    | -128 <= v && v <= 127 -> 2
    | otherwise -> 5
  ILdcI8 _ -> 9
  ILdcR4 _ -> 5
  ILdcR8 _ -> 9
  ILdStr _ -> 5
  ILdNull -> 1
  ILdArg n -> argSize n
  ILdLoc n -> argSize n
  IStLoc n -> argSize n
  IStArg n -> if n <= 0xFF then 2 else 4
  ILdArgA n -> if n <= 0xFF then 2 else 4
  ILdLocA n -> if n <= 0xFF then 2 else 4
  ILdInd _ -> 1
  IStInd _ -> 1
  ILdFld _ -> 5
  ILdFldA _ -> 5
  IStFld _ -> 5
  ILdSFld _ -> 5
  IStSFld _ -> 5
  INewObj _ -> 5
  ICall _ -> 5
  ICallVirt _ -> 5
  ILdftn _ -> 6
  IRet -> 1
  IAdd -> 1
  ISub -> 1
  IMul -> 1
  IAddOvf -> 1
  ISubOvf -> 1
  IMulOvf -> 1
  IAddOvfUn -> 1
  ISubOvfUn -> 1
  IMulOvfUn -> 1
  IDiv -> 1
  IDivUn -> 1
  IRem -> 1
  IRemUn -> 1
  IAnd -> 1
  IOr -> 1
  IXor -> 1
  IShl -> 1
  IShr -> 1
  IShrUn -> 1
  INeg -> 1
  INot -> 1
  ICeq -> 2
  ICgt -> 2
  ICgtUn -> 2
  IClt -> 2
  ICltUn -> 2
  IConv _ -> 1
  IBr _ -> branchSize
  IBrTrue _ -> branchSize
  IBrFalse _ -> branchSize
  IBeq _ -> branchSize
  IBge _ -> branchSize
  IBgeUn _ -> branchSize
  IBgt _ -> branchSize
  IBgtUn _ -> branchSize
  IBle _ -> branchSize
  IBleUn _ -> branchSize
  IBlt _ -> branchSize
  IBltUn _ -> branchSize
  IBneUn _ -> branchSize
  ISwitch ls -> 5 + 4 * length ls
  IDup -> 1
  IPop -> 1
  IBox _ -> 5
  IUnboxAny _ -> 5
  ICastClass _ -> 5
  IIsInst _ -> 5
  INewArr _ -> 5
  ILdLen -> 1
  ILdElemA _ -> 5
  ILdElem _ -> 1
  IStElem _ -> 1
  IThrow -> 1
  where
    argSize :: Word32 -> Int
    argSize n
      | n <= 3 = 1
      | n <= 0xFF = 2
      | otherwise = 4
    branchSize :: Int
    branchSize = if Set.member idx longs then 5 else 2

-- | Resolve branch forms to a fixpoint: start all-short, grow the
-- branches whose 1-byte delta does not reach, repeat. Growth is
-- monotone, so this terminates after at most @n+1@ passes. Returns
-- per-instruction offsets, sizes, and the long-form branch set.
layoutSizes
  :: [CilInstr] -> Map.Map String Int
  -> Either String (Map.Map Int Int, Map.Map Int Int, Set.Set Int)
layoutSizes real defs = go Set.empty 0
  where
    n = length real
    indexed = zip [0 ..] real
    go :: Set.Set Int -> Int -> Either String (Map.Map Int Int, Map.Map Int Int, Set.Set Int)
    go longs iter = do
      check (iter <= n + 1) "branch layout failed to converge"
      let sizesList = [instrSize longs idx i | (idx, i) <- indexed]
          offsetsList = take n (scanl (+) 0 sizesList)
          sizes = Map.fromDistinctAscList (zip [0 ..] sizesList)
          offsets = Map.fromDistinctAscList (zip [0 ..] offsetsList)
          grown = Set.fromList
            [idx | (idx, i) <- indexed
                 , isShortBranch i
                 , not (fitsShort offsets idx i)]
          longs' = Set.union longs grown
      if longs' == longs
        then Right (offsets, sizes, longs)
        else go longs' (iter + 1)
    fitsShort :: Map.Map Int Int -> Int -> CilInstr -> Bool
    fitsShort offsets idx instr =
      all (targetFits offsets idx) (branchTargets instr)
    targetFits :: Map.Map Int Int -> Int -> Label -> Bool
    targetFits offsets idx (Label name) =
      case Map.lookup name defs of
        Nothing -> True
        Just t ->
          let d = (offsets Map.! t) - (offsets Map.! idx + 2)
          in -128 <= d && d <= 127

-- | Exact IEEE-754 bit encoding of a @ldc.r4@ instruction
-- (ECMA-335 III.3.29): opcode @0x22@ followed by the little-endian
-- 32-bit pattern. The bit cast is exact for every value, including
-- NaN payloads, signaling NaNs, infinities and signed zeros, so a
-- float constant round-trips bit-for-bit through 'encodeInstr'.
ldcR4Bytes :: Float -> [Word8]
ldcR4Bytes v = 0x22 : u32 (castFloatToWord32 v)

-- | Exact IEEE-754 bit encoding of a @ldc.r8@ instruction
-- (ECMA-335 III.3.30): opcode @0x23@ followed by the little-endian
-- 64-bit pattern, with the same bit-exactness guarantee as
-- 'ldcR4Bytes' (NaN payloads survive emission unchanged).
ldcR8Bytes :: Double -> [Word8]
ldcR8Bytes v = 0x23 : u64 (castDoubleToWord64 v)

-- | Encode one instruction to bytes (offsets/sizes from 'layoutSizes').
encodeInstr
  :: Link -> [CilInstr] -> Map.Map String Int -> Map.Map Int Int -> Map.Map Int Int
  -> Set.Set Int -> Set.Set Int -> Int -> CilInstr
  -> Either String [Word8]
encodeInstr lk real defs offsets sizes longs leaves idx instr = case instr of
  ILabel _ -> Right []
  INop -> Right [0x00]
  ILdcI4 v
    | v == -1 -> Right [0x15]
    | 0 <= v && v <= 8 -> Right [0x16 + fromIntegral v]
    | -128 <= v && v <= 127 -> Right [0x1F, fromIntegral v]
    | otherwise -> Right (0x20 : i32 v)
  ILdcI8 v -> Right (0x21 : i64 v)
  ILdcR4 v -> Right (ldcR4Bytes v)
  ILdcR8 v -> Right (ldcR8Bytes v)
  ILdStr s -> do
    off <- maybe (Left "CilDllWriter: missing user string") Right
      (Map.lookup s (lkUSOffset lk))
    Right (0x72 : u32 (tokUserString off))
  ILdNull -> Right [0x14]
  ILdArg v -> Right (encArg 0x02 0x0E [0xFE, 0x09] v)
  ILdLoc v -> Right (encArg 0x06 0x11 [0xFE, 0x0C] v)
  IStLoc v -> Right (encArg 0x0A 0x13 [0xFE, 0x0E] v)
  IStArg v -> Right (encArgS 0x10 [0xFE, 0x0B] v)
  ILdArgA v -> Right (encArgS 0x0F [0xFE, 0x0A] v)
  ILdLocA v -> Right (encArgS 0x12 [0xFE, 0x0D] v)
  ILdInd k -> Right [encInd k]
  IStInd k -> Right [encStInd k]
  ILdFld site -> (0x7B :) . u32 <$> fieldToken lk site
  ILdFldA site -> (0x7C :) . u32 <$> fieldToken lk site
  IStFld site -> (0x7D :) . u32 <$> fieldToken lk site
  ILdSFld site -> (0x7E :) . u32 <$> fieldToken lk site
  IStSFld site -> (0x80 :) . u32 <$> fieldToken lk site
  INewObj site -> (0x73 :) . u32 <$> callToken lk True site
  ICall site -> (0x28 :) . u32 <$> callToken lk False site
  ICallVirt site -> (0x6F :) . u32 <$> callToken lk False site
  -- ECMA-335 III: @ldftn@ is @0xFE 0x06@ (a @MethodDefOrRef@ token).
  ILdftn site -> (\tok -> 0xFE : 0x06 : u32 tok) <$> callToken lk False site
  IRet -> Right [0x2A]
  IAdd -> Right [0x58]
  ISub -> Right [0x59]
  IMul -> Right [0x5A]
  IAddOvf -> Right [0xD6]
  IAddOvfUn -> Right [0xD7]
  IMulOvf -> Right [0xD8]
  IMulOvfUn -> Right [0xD9]
  ISubOvf -> Right [0xDA]
  ISubOvfUn -> Right [0xDB]
  IDiv -> Right [0x5B]
  IDivUn -> Right [0x5C]
  IRem -> Right [0x5D]
  IRemUn -> Right [0x5E]
  IAnd -> Right [0x5F]
  IOr -> Right [0x60]
  IXor -> Right [0x61]
  IShl -> Right [0x62]
  IShr -> Right [0x63]
  IShrUn -> Right [0x64]
  INeg -> Right [0x65]
  INot -> Right [0x66]
  ICeq -> Right [0xFE, 0x01]
  ICgt -> Right [0xFE, 0x02]
  ICgtUn -> Right [0xFE, 0x03]
  IClt -> Right [0xFE, 0x04]
  ICltUn -> Right [0xFE, 0x05]
  IConv c -> Right [encConv c]
  IBr l
    | Set.member idx leaves -> encBranch 0xDE 0xDD l
    | otherwise -> encBranch 0x2B 0x38 l
  IBrTrue l -> encBranch 0x2D 0x3A l
  IBrFalse l -> encBranch 0x2C 0x39 l
  IBeq l -> encBranch 0x2E 0x3B l
  IBge l -> encBranch 0x2F 0x3C l
  IBgeUn l -> encBranch 0x34 0x41 l
  IBgt l -> encBranch 0x30 0x3D l
  IBgtUn l -> encBranch 0x35 0x42 l
  IBle l -> encBranch 0x31 0x3E l
  IBleUn l -> encBranch 0x36 0x43 l
  IBlt l -> encBranch 0x32 0x3F l
  IBltUn l -> encBranch 0x37 0x44 l
  IBneUn l -> encBranch 0x33 0x40 l
  ISwitch ls -> do
    deltas <- mapM (switchDelta ls) ls
    Right ([0x45] ++ u32 (fromIntegral (length ls)) ++ concatMap i32 deltas)
  IDup -> Right [0x25]
  IPop -> Right [0x26]
  IBox t -> (0x8C :) . u32 <$> typeToken lk t
  IUnboxAny t -> (0xA5 :) . u32 <$> typeToken lk t
  ICastClass t -> (0x74 :) . u32 <$> typeToken lk t
  IIsInst t -> (0x75 :) . u32 <$> typeToken lk t
  INewArr t -> (0x8D :) . u32 <$> typeToken lk t
  ILdLen -> Right [0x8E]
  ILdElemA t -> (0x8F :) . u32 <$> typeToken lk t
  ILdElem k -> Right [encLdElem k]
  IStElem k -> Right [encStElem k]
  IThrow -> Right [0x7A]
  IVolatile inner -> (\bs -> 0xFE : 0x13 : bs) <$> recurse inner
  ITail inner -> (\bs -> 0xFE : 0x14 : bs) <$> recurse inner
  where
    recurse :: CilInstr -> Either String [Word8]
    recurse inner =
      encodeInstr lk real defs offsets sizes longs leaves idx inner
    encArg :: Word8 -> Word8 -> [Word8] -> Word32 -> [Word8]
    encArg base short full v
      | v <= 3 = [base + fromIntegral v]
      | v <= 0xFF = [short, fromIntegral v]
      | otherwise = full ++ u16 v
    encArgS :: Word8 -> [Word8] -> Word32 -> [Word8]
    encArgS short full v
      | v <= 0xFF = [short, fromIntegral v]
      | otherwise = full ++ u16 v
    encBranch :: Word8 -> Word8 -> Label -> Either String [Word8]
    encBranch shortOp longOp (Label name) = do
      t <- maybe (Left "CilDllWriter: missing label") Right
        (Map.lookup name defs)
      let endOff = offsets Map.! idx + sizes Map.! idx
          delta = fromIntegral (offsets Map.! t - endOff) :: Int32
      if Set.member idx longs
        then Right (longOp : i32 delta)
        else Right [shortOp, fromIntegral delta]
    switchDelta :: [Label] -> Label -> Either String Int32
    switchDelta _ (Label name) = do
      t <- maybe (Left "CilDllWriter: missing label") Right
        (Map.lookup name defs)
      let endOff = offsets Map.! idx + sizes Map.! idx
      Right (fromIntegral (offsets Map.! t - endOff))

-- | Single-byte @ldind.*@ opcode (ECMA-335 III).
encInd :: IndKind -> Word8
encInd k = case k of
  IndI1 -> 0x46
  IndU1 -> 0x47
  IndI2 -> 0x48
  IndU2 -> 0x49
  IndI4 -> 0x4A
  IndU4 -> 0x4B
  IndI8 -> 0x4C
  IndI -> 0x4D
  IndR4 -> 0x4E
  IndR8 -> 0x4F
  IndRef -> 0x50

-- | Single-byte @stind.*@ opcode (ECMA-335 III).
encStInd :: IndKind -> Word8
encStInd k = case k of
  IndI1 -> 0x52
  IndU1 -> 0x52
  IndI2 -> 0x53
  IndU2 -> 0x53
  IndI4 -> 0x54
  IndU4 -> 0x54
  IndI8 -> 0x55
  IndI -> 0xDF
  IndR4 -> 0x56
  IndR8 -> 0x57
  IndRef -> 0x51

-- | Single-byte @conv.*@ opcode (ECMA-335 III).
encConv :: ConvKind -> Word8
encConv c = case c of
  ConvI1 -> 0x67
  ConvI2 -> 0x68
  ConvI4 -> 0x69
  ConvI8 -> 0x6A
  ConvR4 -> 0x6B
  ConvR8 -> 0x6C
  ConvU4 -> 0x6D
  ConvU8 -> 0x6E
  ConvU2 -> 0xD1
  ConvU1 -> 0xD2
  ConvRUn -> 0x76
  ConvOvfI4 -> 0xB7
  ConvOvfU4 -> 0xB8
  ConvOvfI8 -> 0xB9
  ConvOvfU8 -> 0xBA
  ConvOvfI4Un -> 0x84
  ConvOvfU4Un -> 0x88
  ConvOvfI8Un -> 0x85
  ConvOvfU8Un -> 0x89

-- | Single-byte @ldelem.*@ opcode (ECMA-335 III).
encLdElem :: ElemKind -> Word8
encLdElem k = case k of
  ElemI1 -> 0x90
  ElemU1 -> 0x91
  ElemI2 -> 0x92
  ElemU2 -> 0x93
  ElemI4 -> 0x94
  ElemU4 -> 0x95
  ElemI8 -> 0x96
  ElemI -> 0x97
  ElemR4 -> 0x98
  ElemR8 -> 0x99
  ElemRef -> 0x9A

-- | Single-byte @stelem.*@ opcode (ECMA-335 III).
encStElem :: ElemKind -> Word8
encStElem k = case k of
  ElemI -> 0x9B
  ElemI1 -> 0x9C
  ElemU1 -> 0x9C
  ElemI2 -> 0x9D
  ElemU2 -> 0x9D
  ElemI4 -> 0x9E
  ElemU4 -> 0x9E
  ElemI8 -> 0x9F
  ElemR4 -> 0xA0
  ElemR8 -> 0xA1
  ElemRef -> 0xA2

-- ------------------------------------------------- stack analysis

-- | Stack effect of one instruction: @(pops, pushes, endsBlock)@.
-- Prefixes are transparent. Call arities come from the site.
stackEffect :: CilInstr -> (Int, Int, Bool)
stackEffect instr = case instr of
  ILabel _ -> (0, 0, False)
  INop -> (0, 0, False)
  ILdcI4 _ -> (0, 1, False)
  ILdcI8 _ -> (0, 1, False)
  ILdcR4 _ -> (0, 1, False)
  ILdcR8 _ -> (0, 1, False)
  ILdStr _ -> (0, 1, False)
  ILdNull -> (0, 1, False)
  ILdArg _ -> (0, 1, False)
  ILdLoc _ -> (0, 1, False)
  IStLoc _ -> (1, 0, False)
  IStArg _ -> (1, 0, False)
  ILdArgA _ -> (0, 1, False)
  ILdLocA _ -> (0, 1, False)
  ILdInd _ -> (1, 1, False)
  IStInd _ -> (2, 0, False)
  ILdFld _ -> (1, 1, False)
  ILdFldA _ -> (1, 1, False)
  IStFld _ -> (2, 0, False)
  ILdSFld _ -> (0, 1, False)
  IStSFld _ -> (1, 0, False)
  INewObj site -> (length (csParams site), 1, False)
  ICall site -> (callPops site, callPushes site, False)
  ICallVirt site -> (callPops site, callPushes site, False)
  ILdftn _ -> (0, 1, False)
  IRet -> (0, 0, True)
  IAdd -> (2, 1, False)
  ISub -> (2, 1, False)
  IMul -> (2, 1, False)
  IAddOvf -> (2, 1, False)
  ISubOvf -> (2, 1, False)
  IMulOvf -> (2, 1, False)
  IAddOvfUn -> (2, 1, False)
  ISubOvfUn -> (2, 1, False)
  IMulOvfUn -> (2, 1, False)
  IDiv -> (2, 1, False)
  IDivUn -> (2, 1, False)
  IRem -> (2, 1, False)
  IRemUn -> (2, 1, False)
  IAnd -> (2, 1, False)
  IOr -> (2, 1, False)
  IXor -> (2, 1, False)
  IShl -> (2, 1, False)
  IShr -> (2, 1, False)
  IShrUn -> (2, 1, False)
  INeg -> (1, 1, False)
  INot -> (1, 1, False)
  ICeq -> (2, 1, False)
  ICgt -> (2, 1, False)
  ICgtUn -> (2, 1, False)
  IClt -> (2, 1, False)
  ICltUn -> (2, 1, False)
  IConv _ -> (1, 1, False)
  IBr _ -> (0, 0, True)
  IBrTrue _ -> (1, 0, False)
  IBrFalse _ -> (1, 0, False)
  IBeq _ -> (2, 0, False)
  IBge _ -> (2, 0, False)
  IBgeUn _ -> (2, 0, False)
  IBgt _ -> (2, 0, False)
  IBgtUn _ -> (2, 0, False)
  IBle _ -> (2, 0, False)
  IBleUn _ -> (2, 0, False)
  IBlt _ -> (2, 0, False)
  IBltUn _ -> (2, 0, False)
  IBneUn _ -> (2, 0, False)
  ISwitch _ -> (1, 0, False)
  IDup -> (1, 2, False)
  IPop -> (1, 0, False)
  IBox _ -> (1, 1, False)
  IUnboxAny _ -> (1, 1, False)
  ICastClass _ -> (1, 1, False)
  IIsInst _ -> (1, 1, False)
  INewArr _ -> (1, 1, False)
  ILdLen -> (1, 1, False)
  ILdElemA _ -> (2, 1, False)
  ILdElem _ -> (2, 1, False)
  IStElem _ -> (3, 0, False)
  IThrow -> (1, 0, True)
  IVolatile inner -> stackEffect inner
  ITail inner -> stackEffect inner
  where
    callPops :: CallSite -> Int
    callPops site = length (csParams site)
      + (if csHasThis site then 1 else 0)
    callPushes :: CallSite -> Int
    callPushes site = if isVoidType (csReturn site) then 0 else 1

-- | Forward dataflow over the real instruction stream: computes the
-- maximum evaluation-stack depth and refuses underflow, unbalanced
-- merges, bad @ret@ depth, and fall-through past the last
-- instruction. Unreachable instructions still encode but are skipped.
-- | Seeded variant: EH handler entries seed at depth 1 (the thrown
-- exception, ECMA-335 III handler entry) alongside offset 0.
analyzeStackSeeds
  :: [(Int, Int)] -> CilMethod -> [CilInstr] -> Map.Map String Int
  -> Either String Int
analyzeStackSeeds seeds m real defs =
  go (Map.fromList seeds) (map fst seeds) 0
  where
    n = length real
    realMap = Map.fromDistinctAscList (zip [0 ..] real)
    hasRet = not (isVoidType (metReturn m))
    go :: Map.Map Int Int -> [Int] -> Int -> Either String Int
    go _ [] peak = Right peak
    go depths (idx : work) peak
      | idx < 0 || idx >= n = Left "CilDllWriter: bad branch target"
      | otherwise = case Map.lookup idx depths of
          Nothing -> go depths work peak
          Just depth -> do
            let instr = realMap Map.! idx
                (pops, pushes, ends) = stackEffect instr
            check (depth >= pops) "stack underflow"
            let depthAfter = depth - pops
                peak' = max peak (depthAfter + pushes)
            case instr of
              IRet -> do
                check (depthAfter == (if hasRet then 1 else 0))
                  "stack mismatch at ret"
                go depths work peak'
              IThrow -> go depths work peak'
              IBr (Label t) -> jump t depthAfter peak'
              IBrTrue (Label t) -> jumpFall t depthAfter peak'
              IBrFalse (Label t) -> jumpFall t depthAfter peak'
              IBeq (Label t) -> jumpFall t depthAfter peak'
              IBge (Label t) -> jumpFall t depthAfter peak'
              IBgeUn (Label t) -> jumpFall t depthAfter peak'
              IBgt (Label t) -> jumpFall t depthAfter peak'
              IBgtUn (Label t) -> jumpFall t depthAfter peak'
              IBle (Label t) -> jumpFall t depthAfter peak'
              IBleUn (Label t) -> jumpFall t depthAfter peak'
              IBlt (Label t) -> jumpFall t depthAfter peak'
              IBltUn (Label t) -> jumpFall t depthAfter peak'
              IBneUn (Label t) -> jumpFall t depthAfter peak'
              ISwitch ls -> do
                (depths1, work1) <- mergeFall (idx + 1) depthAfter
                (depths2, work2) <- mergeLabels ls depthAfter depths1 work1
                go depths2 work2 peak'
              _ | ends -> go depths work peak'
                | otherwise -> do
                    (depths1, work1) <-
                      mergeFall (idx + 1) (depthAfter + pushes)
                    go depths1 work1 peak'
      where
        jump :: String -> Int -> Int -> Either String Int
        jump t d peakNow = do
          (depths1, work1) <- mergeLabels [Label t] d depths work
          go depths1 work1 peakNow
        jumpFall :: String -> Int -> Int -> Either String Int
        jumpFall t d peakNow = do
          (depths1, work1) <- mergeFall (idx + 1) d
          (depths2, work2) <- mergeLabels [Label t] d depths1 work1
          go depths2 work2 peakNow
        mergeFall :: Int -> Int -> Either String (Map.Map Int Int, [Int])
        mergeFall target d
          | target >= n =
              Left "CilDllWriter: fall-through past last instruction"
          | otherwise = mergeAt target d depths work
        mergeLabels
          :: [Label] -> Int -> Map.Map Int Int -> [Int]
          -> Either String (Map.Map Int Int, [Int])
        mergeLabels [] _ ds w = Right (ds, w)
        mergeLabels (Label t : ts) d ds w = do
          ti <- maybe (Left "CilDllWriter: missing label") Right
            (Map.lookup t defs)
          (ds1, w1) <- mergeAt ti d ds w
          mergeLabels ts d ds1 w1
        mergeAt
          :: Int -> Int -> Map.Map Int Int -> [Int]
          -> Either String (Map.Map Int Int, [Int])
        mergeAt target d ds w = case Map.lookup target ds of
          Nothing -> Right (Map.insert target d ds, target : w)
          Just d0
            | d0 == d -> Right (ds, w)
            | otherwise -> Left "CilDllWriter: unbalanced stack at merge"

-- ------------------------------------------------- EH regions (w265-09)
--
-- Note [Binary EH Clauses]
-- ~~~~~~~~~~~~~~~~~~~~~~~~
-- 'CilAst' models no @leave@ instruction, so a binary EH clause is
-- expressed label-wise by 'EhRegion': the try range runs from
-- 'ehTryStart' to 'ehHandlerStart', the handler from there to
-- 'ehEnd', and the unconditional @IBr ehEnd@ ending each range
-- encodes as @leave[.s]@ (ECMA-335 III @leave@ 0xDD\/0xDE, same
-- operand sizes as @br@). The clause rides in a fat header
-- (@MoreSects@ flag 0x8, never Tiny) plus a small EH section
-- (fat when an offset\/length overflows the small form). Ranges
-- must be non-empty, in bounds, and properly nested-or-disjoint
-- (handlers disjoint from every range); anything else refuses
-- closed here and again in 'PeCliVerifier' (see Note [EH Clause
-- Validation] there). Catch tokens resolve through 'refToken', so
-- the catch type joins the external\/local rows before modelling.
data EhRegion = EhRegion
  { ehTryStart :: Label
  , ehHandlerStart :: Label
  , ehEnd :: Label
  , ehCatchType :: CilTypeRef
  , ehFlags :: Word32
  } deriving (Eq, Show)

-- | One resolved clause: @(flags, tryOff, tryLen, handlerOff,
-- handlerLen, catchType)@ in post-layout code offsets.
type EhResolved = (Word32, Int, Int, Int, Int, CilTypeRef)

-- | Resolve region labels to code ranges, validating the leave
-- shape, non-emptiness, ordering, and flags fail-closed.
resolveEhRegion
  :: [CilInstr] -> Map.Map String Int -> Int -> Map.Map Int Int
  -> EhRegion -> Either String (EhResolved, [Int], [Int])
resolveEhRegion real defs codeLen offsets reg = do
  check (ehFlags reg == 0) "EH clause flags must be 0 (catch type) in CilDllWriter"
  tryIdx <- labelIdx (ehTryStart reg)
  handlerIdx <- labelIdx (ehHandlerStart reg)
  endIdx <- labelIdx (ehEnd reg)
  check (tryIdx < handlerIdx) "EH try range is empty or inverted"
  check (handlerIdx < endIdx) "EH handler range is empty or inverted"
  check (endIdx <= length real) "EH end label past method body"
  checkLeave (handlerIdx - 1) "try"
  checkLeave (endIdx - 1) "handler"
  tryOff <- offsetAt tryIdx
  handlerOff <- offsetAt handlerIdx
  endOff <- offsetAt endIdx
  let tryLen = handlerOff - tryOff
      handlerLen = endOff - handlerOff
  check (tryLen > 0) "EH try range is empty"
  check (handlerLen > 0) "EH handler range is empty"
  check (tryOff + tryLen <= codeLen && handlerOff + handlerLen <= codeLen)
    "EH range exceeds code size"
  Right ((ehFlags reg, tryOff, tryLen, handlerOff, handlerLen
    , ehCatchType reg), ehLeavesOf real tryIdx endIdx (ehEnd reg)
    , [handlerIdx])
  where
    labelIdx :: Label -> Either String Int
    labelIdx (Label n) = maybe
      (Left ("CilDllWriter: EH region label not defined: " ++ n))
      Right (Map.lookup n defs)
    offsetAt :: Int -> Either String Int
    offsetAt idx
      | idx >= length real = Right codeLen
      | otherwise = maybe
          (Left ("CilDllWriter: EH layout offset missing at index "
            ++ show idx))
          Right (Map.lookup idx offsets)
    checkLeave :: Int -> String -> Either String ()
    checkLeave idx what = case instrAt real idx of
      Just (IBr l)
        | l == ehEnd reg -> Right ()
      _ -> Left ("CilDllWriter: EH " ++ what
        ++ " block must end with IBr to the region end (encodes as leave)")

-- | Total instruction lookup by index (INV-QUAL-004: no partial
-- indexing, no fallback sentinel that could mask a bad index).
instrAt :: [CilInstr] -> Int -> Maybe CilInstr
instrAt _ idx | idx < 0 = Nothing
instrAt [] _ = Nothing
instrAt (x : _) 0 = Just x
instrAt (_ : xs) idx = instrAt xs (idx - 1)

-- | Every @IBr@ to the region end issued from inside the try or
-- handler range encodes as @leave[.s]@ (ECMA-335 III: exiting a
-- protected region by a plain branch is invalid). The boundary
-- exits at @handlerIdx-1@\/@endIdx-1@ alone are not enough: an
-- inner exit (for example the recursive-call path of a try body
-- that stores its result and leaves) must leave too, so the leaf
-- set is every such branch in @[tryIdx, endIdx)@. Branches to the
-- end label from outside the region stay plain branches.
ehLeavesOf :: [CilInstr] -> Int -> Int -> Label -> [Int]
ehLeavesOf real tryIdx endIdx end =
  [ i | (i, ins) <- zip [tryIdx ..] (drop tryIdx real)
      , i < endIdx, ins == IBr end ]

-- | Proper nesting-or-disjointness of clause ranges (ECMA-335
-- II.25.4.9): try ranges nest or are disjoint; a handler range
-- meets no other try\/handler range (its own try included).
checkEhResolved :: [EhResolved] -> Either String ()
checkEhResolved clauses = mapM_ (uncurry pair) pairs
  where
    pairs = [(a, b) | (i, a) <- zip [0 :: Int ..] clauses
                    , (j, b) <- zip [0 :: Int ..] clauses, i < j]
    range :: (Int, Int) -> (Int, Int) -> Bool
    range (o1, l1) (o2, l2) = o1 < o2 + l2 && o2 < o1 + l1
    nested :: (Int, Int) -> (Int, Int) -> Bool
    nested (o1, l1) (o2, l2) =
      (o1 <= o2 && o2 + l2 <= o1 + l1) || (o2 <= o1 && o1 + l1 <= o2 + l2)
    pair (_, t1, tl1, h1, hl1, _) (_, t2, tl2, h2, hl2, _) = do
      check (not (range (t1, tl1) (t2, tl2)) || nested (t1, tl1) (t2, tl2))
        "CilDllWriter: EH try ranges partially overlap"
      check (not (range (h1, hl1) (t2, tl2)) && not (range (t2, tl2) (h1, hl1)))
        "CilDllWriter: EH handler range overlaps another try range"
      check (not (range (h1, hl1) (h2, hl2)))
        "CilDllWriter: EH handler ranges overlap"
      check (not (range (t1, tl1) (h1, hl1)) && not (range (t2, tl2) (h2, hl2)))
        "CilDllWriter: EH handler overlaps its own try range"

-- | Encode the EH data section for resolved clauses (small form
-- when every offset\/length fits, fat form otherwise).
encodeEhSection :: Link -> [EhResolved] -> Either String [Word8]
encodeEhSection lk clauses = do
  toks <- mapM (refToken lk . ehCatchOf) clauses
  let small = all fits clauses && 4 + 12 * length clauses <= 0xFF
  if small
    then Right ([0x01, fromIntegral (4 + 12 * length clauses), 0, 0]
      ++ concatMap clauseSmall (zip clauses toks))
    else Right ([0x41]
      ++ [fromIntegral ((4 + 24 * length clauses) `mod` 256)
        , fromIntegral ((4 + 24 * length clauses) `div` 256 `mod` 256)
        , fromIntegral ((4 + 24 * length clauses) `div` 65536 `mod` 256)]
      ++ concatMap clauseFat (zip clauses toks))
  where
    ehCatchOf (_, _, _, _, _, ct) = ct
    fits (f, t, tl, h, hl, _) =
      f <= 0xFFFF && t <= 0xFFFF && tl <= 0xFF && h <= 0xFFFF && hl <= 0xFF
    clauseSmall ((f, t, tl, h, hl, _), tok) =
      u16 f ++ u16 (fromIntegral t) ++ [fromIntegral tl]
        ++ u16 (fromIntegral h) ++ [fromIntegral hl] ++ u32 tok
    clauseFat ((f, t, tl, h, hl, _), tok) =
      u32 f ++ u32 (fromIntegral t) ++ u32 (fromIntegral tl)
        ++ u32 (fromIntegral h) ++ u32 (fromIntegral hl) ++ u32 tok

-- | Encode one method: layout, bytes, computed maxStack (verified
-- against 'metMaxStack' when pinned); resolves 'EhRegion' labels
-- against the
-- final layout, seeds handlers at depth 1, and encodes region-end
-- branches as @leave@ (see Note [Binary EH Clauses]).
encodeBodyFull
  :: Link -> CilMethod -> [EhRegion]
  -> Either String (BS.ByteString, Int, [EhResolved], Set.Set Int)
encodeBodyFull lk m regions = do
  let (defs, real) = stripLabels (metBody m)
  check (not (null real)) "empty method body"
  (offsets, sizes, longs) <- layoutSizes real defs
  let codeLen = sum [sizes Map.! i | i <- [0 .. length real - 1]]
  resolved <- mapM (resolveEhRegion real defs codeLen offsets) regions
  checkEhResolved (map thrResolved resolved)
  let leaves = Set.fromList (concatMap thrLeaves resolved)
      handlerSeeds = [(idx, 1) | (_, _, idxs) <- resolved, idx <- idxs]
  chunks <- mapM (encodeOne lk real defs offsets sizes longs leaves)
    (zip [0 ..] real)
  -- Pack per-instruction chunks directly (See Note [B3 CLR Emit
  -- Perf]): no giant intermediate @[Word8]@ via @concat@.
  let packed = BS.concat (map BS.pack chunks)
  peak <- packed `seq` analyzeStackSeeds ((0, 0) : handlerSeeds) m real defs
  case metMaxStack m of
    Nothing -> Right (packed, peak, map thrResolved resolved, leaves)
    Just h -> do
      check (h == peak) "maxStack mismatch"
      Right (packed, peak, map thrResolved resolved, leaves)
  where
    thrResolved (c, _, _) = c
    thrLeaves (_, ls, _) = ls
    encodeOne
      :: Link -> [CilInstr] -> Map.Map String Int -> Map.Map Int Int -> Map.Map Int Int
      -> Set.Set Int -> Set.Set Int -> (Int, CilInstr) -> Either String [Word8]
    encodeOne l realInstrs d o s ls lv (idx, instr) =
      encodeInstr l realInstrs d o s ls lv idx instr

-- ------------------------------------------------- model assembly

-- | Everything derived from the validated assembly before byte
-- emission: row assignments, signature blobs, heap contents.
data Model = Model
  { moTypedefRow :: Map.Map (String, String) Word32
  , moTypeRefRow :: Map.Map CilTypeRef Word32
  , moMethodRow :: Map.Map (String, String, String) Word32
  , moFieldRow :: Map.Map (String, String, String) Word32
  , moTypeDefs :: [CilTypeDef]
  , moLink :: Link
  , moAllMethods :: [(CilTypeDef, CilMethod)]
  , moAllFields :: [(CilTypeDef, CilField)]
  , moExternals :: [CilTypeRef]
  , moAsmRefNames :: [String]
  , moTitleAttr :: CilTypeRef
  , moMemberKeys :: [(Word32, String, [Word8])]
  , moMethodSpecKeys :: [(Word32, [Word8])]
  , moStandAloneBlobs :: [[Word8]]
  , moTypeSpecBlobs :: [[Word8]]
  , moMethodSigBlobs :: [[Word8]]
  , moFieldSigBlobs :: [[Word8]]
  , moCustomAttrBlob :: [Word8]
  , moCustomAttrs :: [(Word32, Word32, [Word8])]
  , moPktBlobs :: [[Word8]]
  , moModuleRefs :: [String]
  , moHeap :: HeapB
  } deriving (Show)

-- | FNV-1a 64-bit content hash (non-cryptographic, deterministic).
fnv1a64 :: [Word8] -> Word64
fnv1a64 bytes = goHash 14695981039346656037 bytes
  where
    step :: Word64 -> Word8 -> Word64
    step h b = (h `xor` fromIntegral b) * 1099511628211
    -- | Total strict byte loop replacing the former 'Data.List.foldl''
    -- site; identical output on every input.
    goHash :: Word64 -> [Word8] -> Word64
    goHash acc [] = acc
    goHash acc (b : bs) =
      let acc' = step acc b
      in acc' `seq` goHash acc' bs

-- | Build the model: rows, blobs, heaps. All traversals are
-- definition order, so the result is deterministic.
-- | Model build under the policy (AssemblyRef version/token blobs
-- follow the policy).
buildModel
  :: ClrHostFfiPolicy
  -> CilAssembly
  -> Map.Map (String, String) CilTypeDef
  -> [CilTypeRef]
  -> [CilType]
  -> Either String Model
buildModel policy asm typeMap refs specTypes = do
  let tds = caTypes asm
      typedefRow =
        Map.fromList (zip (map typeFullName tds) [2 ..])
      -- Note [Deterministic Cross-Module Tables]
      -- External references resolve canonically, not by discovery
      -- order: 'CilTypeRef' ordering is (assembly scope, namespace,
      -- name), so TypeRef rows group by ResolutionScope and sort
      -- within it, and AssemblyRef rows sort by assembly name. Every
      -- downstream consumer (resolver, MemberRef parents, title
      -- attribute) looks rows up in 'typeRefRow' / 'asmRefRow' maps,
      -- so permuting body-traversal discovery order cannot change
      -- any coded index, token, or heap offset. See Note
      -- [Deterministic Cross-Module Tables] in 'collectMemberKeys'
      -- for the MemberRef half of the same rule.
      externals = sort [r | r <- refs, ctrAssembly r /= Nothing]
      typeRefRow = Map.fromList (zip externals [1 ..])
      asmRefNames = sort (dedup [a | Just a <- map ctrAssembly externals])
      -- See Note [Interop title parent]: 'externals' already carries
      -- the interop-attribute references, matching 'collectRefs'.
      titleAttr = titleAttrFor policy externals
      allMethods = [(td, m) | td <- tds, m <- tdMethods td]
      methodRow = Map.fromList
        (zip (map (uncurry methodKey) allMethods) [1 ..])
      allFields = [(td, f) | td <- tds, f <- tdFields td]
      fieldRow = Map.fromList
        (zip (map (uncurry fieldKey) allFields) [1 ..])
      pinvokes = [(td, m) | (td, m) <- allMethods, isPInvoke m]
      moduleRefs = sort (dedup [piModule pinv | (_, m) <- pinvokes
                                      , Just pinv <- [metPInvoke m]])
      lk0 = Link typedefRow methodRow fieldRow typeRefRow Map.empty
        Map.empty Map.empty Map.empty Map.empty emptyHeapB typeMap
      resolver = mkResolver lk0
  methodSigBlobs <- mapM (methodSig resolver) allMethods
  fieldSigBlobs <- mapM (fieldSig resolver) allFields
  memberKeys <- collectMemberKeys typeRefRow resolver allMethods
    titleAttr (any (needsSuppressGcTransition . snd) allMethods)
  let memberRow = Map.fromList (zip memberKeys [1 ..])
  methodSpecKeys <-
    collectMethodSpecKeys typeRefRow memberRow resolver allMethods
  standAloneBlobs <- mapM (standAlone resolver) allMethods
  typeSpecBlobs <- mapM (encodeTypeSig resolver) specTypes
  customAttrs <- collectCustomAttrs titleAttr resolver typeRefRow memberRow
    methodRow allMethods pinvokes (caName asm)
  let customAttrBlob = encodeCustomAttributeString (caName asm)
      pktBlobs = map (extAssemblyPktWith policy) asmRefNames
      strs = ["<Module>", caName asm] ++ asmRefNames
        ++ concat
          [[ctrNamespace r, ctrName r] | r <- externals]
        ++ concat
          [[tdNamespace td, tdName td] | td <- tds]
        ++ [fldName f | (_, f) <- allFields]
        ++ [metName m | (_, m) <- allMethods]
        ++ [pn | (_, m) <- allMethods, (pn, _) <- metParams m
               , not (null pn)]
        ++ [kn | (_, kn, _) <- memberKeys]
        ++ moduleRefs
        ++ [piEntry pinv | (_, m) <- pinvokes, Just pinv <- [metPInvoke m]]
      usStrs = dedup
        [s | (_, m) <- allMethods, s <- usOfBody (metBody m)]
      -- Signature blobs deduplicated up front (first-occurrence
      -- order): repeated method\/field signatures across a large
      -- assembly intern once, so heap offsets stay dense and the
      -- interning fold skips redundant work. Output is
      -- byte-identical: interning only assigns on first encounter
      -- and 'sortBy' is stable, so every surviving offset matches
      -- the un-deduplicated traversal.
      saBlobs = canonicalBlobTableB3 standAloneBlobs
      tsBlobs = canonicalBlobTableB3 typeSpecBlobs
      blobs = compactBlobTableB3 methodSigBlobs
        ++ compactBlobTableB3 fieldSigBlobs
        ++ [sig | (_, _, sig) <- memberKeys]
        ++ saBlobs
        ++ [inst | (_, inst) <- methodSpecKeys]
        ++ tsBlobs
        ++ [customAttrBlob]
        ++ [blob | (_, _, blob) <- customAttrs]
        ++ pktBlobs
  hbStrs <- internStrings (map Left strs ++ map Right usStrs) emptyHeapB
  let hb = hbStrs `internBlobs` blobs
      lk = Link typedefRow methodRow fieldRow typeRefRow
        (Map.map tokMemberRef memberRow)
        (Map.map tokMethodSpec
          (Map.fromList (zip methodSpecKeys [1 ..])))
        (Map.map tokTypeSpec (Map.fromList (zip tsBlobs [1 ..])))
        (Map.fromList (zip saBlobs [1 ..]))
        (hbUSMap hb) hb typeMap
  Right Model
    { moTypedefRow = typedefRow
    , moTypeRefRow = typeRefRow
    , moMethodRow = methodRow
    , moFieldRow = fieldRow
    , moTypeDefs = tds
    , moLink = lk
    , moAllMethods = allMethods
    , moAllFields = allFields
    , moExternals = externals
    , moAsmRefNames = asmRefNames
    , moTitleAttr = titleAttr
    , moMemberKeys = memberKeys
    , moMethodSpecKeys = methodSpecKeys
    , moStandAloneBlobs = canonicalBlobTableB3 standAloneBlobs
    , moTypeSpecBlobs = canonicalBlobTableB3 typeSpecBlobs
    , moMethodSigBlobs = methodSigBlobs
    , moFieldSigBlobs = fieldSigBlobs
    , moCustomAttrBlob = customAttrBlob
    , moCustomAttrs = customAttrs
    , moPktBlobs = pktBlobs
    , moModuleRefs = moduleRefs
    , moHeap = hb
    }
  where
    methodSig
      :: TypeRefResolver -> (CilTypeDef, CilMethod) -> Either String [Word8]
    methodSig resolver (_, m) =
      encodeMethodDefSig resolver (not (metStatic m)) 0
        (metReturn m) (map snd (metParams m))
    fieldSig
      :: TypeRefResolver -> (CilTypeDef, CilField) -> Either String [Word8]
    fieldSig resolver (_, f) = encodeFieldSig resolver (fldType f)
    standAlone
      :: TypeRefResolver -> (CilTypeDef, CilMethod) -> Either String [Word8]
    standAlone resolver (_, m) =
      encodeLocalVarSig resolver (metLocals m)
    -- | Intern every @#Strings@/@#US@ name, failing closed on the
    -- first NUL-carrying @#Strings@ entry (see 'internStr').
    internStrings :: [Either String String] -> HeapB -> Either String HeapB
    internStrings items hb0 = goStrings (Right hb0) items
      where
        -- | Total strict intern loop replacing the former
        -- 'Data.List.foldl'' site; identical heap on every input.
        goStrings :: Either String HeapB -> [Either String String]
          -> Either String HeapB
        goStrings acc [] = acc
        goStrings acc (item : rest) =
          let acc' = internOne acc item
          in acc' `seq` goStrings acc' rest
    internOne :: Either String HeapB -> Either String String
      -> Either String HeapB
    internOne (Left why) _ = Left why
    internOne (Right hb) item = case item of
      Left s -> snd <$> internStr s hb
      Right s -> Right (snd (internUS s hb))
    internBlobs :: HeapB -> [[Word8]] -> HeapB
    internBlobs hb0 blobs = goBlobs hb0 blobs
      where
        -- | Total strict blob loop replacing the former
        -- 'Data.List.foldl'' site; identical heap on every input.
        goBlobs :: HeapB -> [[Word8]] -> HeapB
        goBlobs hb [] = hb
        goBlobs hb (bs : rest) =
          let hb' = snd (internBlob bs hb)
          in hb' `seq` goBlobs hb' rest

-- | User strings in a body, traversal order (through prefixes).
usOfBody :: [CilInstr] -> [String]
usOfBody = concatMap usOf
  where
    usOf :: CilInstr -> [String]
    usOf instr = case instr of
      ILdStr s -> [s]
      IVolatile inner -> usOf inner
      ITail inner -> usOf inner
      _ -> []

-- | True for an unmanaged-leaf downcall declaration.
isPInvoke :: CilMethod -> Bool
isPInvoke m = case metPInvoke m of
  Nothing -> False
  Just _ -> True

-- | True for a P/Invoke leaf whose signature is entirely blittable
-- (no objects, strings, arrays, or delegates): only such leaves may
-- carry @SuppressGCTransitionAttribute@. A leaf that calls back into
-- the runtime (for example a delegate parameter for reverse
-- P/Invoke) must keep the GC transition; the documented consequences
-- of invalid use are GC starvation, immediate runtime termination,
-- or data corruption.
needsSuppressGcTransition :: CilMethod -> Bool
needsSuppressGcTransition m = case metPInvoke m of
  Nothing -> False
  Just _ -> all isBlittable (metReturn m : map snd (metParams m))
  where
    isBlittable :: CilType -> Bool
    isBlittable t = case t of
      TVoid -> True
      TInt32 -> True
      TInt64 -> True
      TNativeInt -> True
      TFloat32 -> True
      TFloat64 -> True
      TUInt8 -> True
      TBool -> False
      TChar -> False
      TString -> False
      TObject -> False
      TClass _ -> False
      TValueType _ -> False
      TSzArray _ -> False
      -- A managed pointer is not blittable: a @ref@ P/Invoke
      -- parameter keeps the GC transition (fail safe, never
      -- suppress).
      TByRef _ -> False
      TGenericInst _ _ -> False
      TMVar _ -> False

-- | True for the methods of a @System.MulticastDelegate@ subclass
-- that the runtime must provide (the @.ctor(object, native int)@ and
-- @Invoke@ pair): ECMA-335 II.14.6 mandates @ImplFlags = runtime@
-- (@0x0003@) with @RVA = 0@ and an empty body, exactly like the
-- P/Invoke leaves but without any @ImplMap@ row. The predicate
-- classifies by shape only (delegate home, no 'metPInvoke' leaf):
-- 'checkMethod' refuses the non-conforming shapes fail-closed (see
-- Note [Tier-3 Runtime Delegate Bodies]), so every method classified
-- here that reaches emission is genuinely bodiless with @RVA = 0@.
isRuntimeManaged :: CilTypeDef -> CilMethod -> Bool
isRuntimeManaged td m =
  ctrNamespace (tdExtends td) == "System"
  && ctrName (tdExtends td) == "MulticastDelegate"
  && metPInvoke m == Nothing

-- | @SuppressGCTransitionAttribute@ value blob: prolog plus zero
-- fixed and zero named arguments.
suppressGcBlob :: [Word8]
suppressGcBlob = [0x01, 0x00, 0x00, 0x00]

-- | MemberRef keys in body-traversal order plus the custom-attribute
-- constructors: (parent coded MemberRefParent, name, signature blob).
-- The title-attribute @.ctor@ uses the assembly's title parent; when a
-- blittable P/Invoke leaf exists ('needsSuppressGcTransition')
-- @SuppressGCTransitionAttribute.ctor()@ joins in
-- (@DllImportAttribute@ is a pseudo-custom attribute encoded via
-- @MethodDef.PinvokeImpl@ + @ImplMap@ per ECMA-335 II.21.2.1); when
-- 'metUnmanagedCallersOnly' methods exist
-- @UnmanagedCallersOnlyAttribute.ctor()@ joins in the same way.
collectMemberKeys
  :: Map.Map CilTypeRef Word32
  -> TypeRefResolver
  -> [(CilTypeDef, CilMethod)]
  -> CilTypeRef
  -> Bool
  -> Either String [(Word32, String, [Word8])]
collectMemberKeys typeRefRow resolver allMethods titleAttr hasPInvoke = do
  keys <- concat <$> mapM keysOfMethod allMethods
  attrSig <- encodeMethodRefSig resolver True 0 TVoid [TString]
  attrParent <- parentCoded titleAttr
  check (attrParent /= 0) "missing assembly attribute parent"
  extra <- if hasPInvoke
    then do
      gcSig <- encodeMethodRefSig resolver True 0 TVoid []
      gcParent <- parentCoded rtSuppressGCTransitionAttr
      check (gcParent /= 0) "missing SuppressGCTransition attribute parent"
      Right [(gcParent, ".ctor", gcSig)]
    else Right []
  ucoExtra <- if any (metUnmanagedCallersOnly . snd) allMethods
    then do
      ucoSig <- encodeMethodRefSig resolver True 0 TVoid
        [TSzArray (TClass rtSystemType)]
      ucoParent <- parentCoded rtUnmanagedCallersOnlyAttr
      check (ucoParent /= 0) "missing UnmanagedCallersOnly attribute parent"
      Right [(ucoParent, ".ctor", ucoSig)]
    else Right []
  -- Note [Deterministic Cross-Module Tables]
  -- MemberRef rows sort by (parent coded index, name, signature),
  -- never by body discovery order: 'memberRow' tokens are rebuilt
  -- from this sorted list in 'buildModel', so call/fast-token sites
  -- resolve to the same rows regardless of traversal order, and
  -- cross-module links audit identically under 'PeCliVerifier'.
  Right (sort (dedup (keys ++ [(attrParent, ".ctor", attrSig)] ++ extra ++ ucoExtra)))
  where
    keysOfMethod
      :: (CilTypeDef, CilMethod) -> Either String [(Word32, String, [Word8])]
    keysOfMethod (_, m) = concat <$> mapM keysOf (metBody m)
    keysOf :: CilInstr -> Either String [(Word32, String, [Word8])]
    keysOf instr = case instr of
      INewObj site -> siteKey site
      ICall site -> siteKey site
      ICallVirt site -> siteKey site
      ILdftn site -> siteKey site
      ILdFld site -> fieldKeyOf site
      ILdFldA site -> fieldKeyOf site
      IStFld site -> fieldKeyOf site
      ILdSFld site -> fieldKeyOf site
      IStSFld site -> fieldKeyOf site
      IVolatile inner -> keysOf inner
      ITail inner -> keysOf inner
      _ -> Right []
    siteKey :: CallSite -> Either String [(Word32, String, [Word8])]
    siteKey site = case ctrAssembly (csType site) of
      Nothing -> Right []
      Just _ -> do
        parent <- parentCoded (csType site)
        sig <- encodeMethodRefSig resolver (csHasThis site)
          (fromIntegral (length (csGenericArgs site)))
          (csReturn site) (csParams site)
        Right [(parent, csMethod site, sig)]
    fieldKeyOf :: FieldRefSite -> Either String [(Word32, String, [Word8])]
    fieldKeyOf site = case ctrAssembly (frType site) of
      Nothing -> Right []
      Just _ -> do
        parent <- parentCoded (frType site)
        sig <- encodeFieldSig resolver (frFieldType site)
        Right [(parent, frName site, sig)]
    parentCoded :: CilTypeRef -> Either String Word32
    parentCoded ref = case Map.lookup ref typeRefRow of
      Just row -> encodeMemberRefParent (MRPTypeRef row)
      Nothing -> Left "CilDllWriter: unlinked memberref parent"

-- | CustomAttribute rows for the assembly: the title attribute owned
-- by the Assembly plus, per P/Invoke MethodDef row, the
-- @DllImport@ and @SuppressGCTransition@ attributes, plus one
-- @UnmanagedCallersOnly@ attribute per 'metUnmanagedCallersOnly'
-- MethodDef row. Each row is
-- (parent coded @HasCustomAttribute@, type coded
-- @CustomAttributeType@, value blob), sorted by (parent, type) so the
-- table keeps its sorted order with any MethodDef row layout.
collectCustomAttrs
  :: CilTypeRef
  -> TypeRefResolver
  -> Map.Map CilTypeRef Word32
  -> Map.Map (Word32, String, [Word8]) Word32
  -> Map.Map (String, String, String) Word32
  -> [(CilTypeDef, CilMethod)]
  -> [(CilTypeDef, CilMethod)]
  -> String
  -> Either String [(Word32, Word32, [Word8])]
collectCustomAttrs titleAttr resolver typeRefRow memberRow methodRow
    allMethods pinvokes asmName = do
  attrSig <- encodeMethodRefSig resolver True 0 TVoid [TString]
  titleMref <- lookupMRef titleAttr ".ctor" attrSig
  let titleParent = (1 `shiftL` 5) .|. 14
      titleType = (titleMref `shiftL` 3) .|. 3
      titleBlob = encodeCustomAttributeString asmName
  pinvokeRows <- mapM pinvokeAttrs pinvokes
  ucoRows <- mapM ucoAttrs (filter (metUnmanagedCallersOnly . snd) allMethods)
  Right (sortPairs ((titleParent, titleType, titleBlob)
    : concat pinvokeRows ++ concat ucoRows))
  where
    sortPairs :: [(Word32, Word32, [Word8])] -> [(Word32, Word32, [Word8])]
    sortPairs = sortBy (\(a1, t1, _) (a2, t2, _) -> compare (a1, t1) (a2, t2))
    parentCoded :: CilTypeRef -> Either String Word32
    parentCoded ref = case Map.lookup ref typeRefRow of
      Just row -> encodeMemberRefParent (MRPTypeRef row)
      Nothing -> Left "CilDllWriter: unlinked attribute parent"
    lookupMRef :: CilTypeRef -> String -> [Word8] -> Either String Word32
    lookupMRef ref name sig = do
      parent <- parentCoded ref
      maybe (Left "CilDllWriter: missing attribute ctor") Right
        (Map.lookup (parent, name, sig) memberRow)
    pinvokeAttrs
      :: (CilTypeDef, CilMethod) -> Either String [(Word32, Word32, [Word8])]
    pinvokeAttrs (td, m)
      | not (needsSuppressGcTransition m) = Right []
      | otherwise = do
        row <- maybe (Left "CilDllWriter: unlinked pinvoke method") Right
          (Map.lookup (methodKey td m) methodRow)
        gcSig <- encodeMethodRefSig resolver True 0 TVoid []
        gcMref <- lookupMRef rtSuppressGCTransitionAttr ".ctor" gcSig
        let parent = (row `shiftL` 5) .|. 0
        Right [(parent, (gcMref `shiftL` 3) .|. 3, suppressGcBlob)]
    ucoAttrs
      :: (CilTypeDef, CilMethod) -> Either String [(Word32, Word32, [Word8])]
    ucoAttrs (td, m) = do
      row <- maybe (Left "CilDllWriter: unlinked uco method") Right
        (Map.lookup (methodKey td m) methodRow)
      ucoSig <- encodeMethodRefSig resolver True 0 TVoid
        [TSzArray (TClass rtSystemType)]
      ucoMref <- lookupMRef rtUnmanagedCallersOnlyAttr ".ctor" ucoSig
      let parent = (row `shiftL` 5) .|. 0
      -- Explicit cdecl calling convention: ldftn-obtained pointers to
      -- parameterless-attribute methods are rejected by the runtime
      -- verifier, so the convention must be spelled out.
      Right [(parent, (ucoMref `shiftL` 3) .|. 3, ucoBlob)]
      where
        ucoBlob = encodeCustomAttributeTypeArray
          [ "System.Runtime.CompilerServices.CallConvCdecl, System.Runtime"
              ++ ", Version=10.0.0.0, Culture=neutral"
              ++ ", PublicKeyToken=b03f5f7f11d50a3a"
          ]

-- | MethodSpec keys: (memberref token, instantiation blob), sorted by
-- (token, blob) per the sorted-tables rule.
collectMethodSpecKeys
  :: Map.Map CilTypeRef Word32
  -> Map.Map (Word32, String, [Word8]) Word32
  -> TypeRefResolver
  -> [(CilTypeDef, CilMethod)]
  -> Either String [(Word32, [Word8])]
collectMethodSpecKeys typeRefRow memberRow resolver allMethods = do
  keys <- concat <$> mapM keysOfMethod allMethods
  Right (sortBy compare (dedup keys))
  where
    keysOfMethod
      :: (CilTypeDef, CilMethod) -> Either String [(Word32, [Word8])]
    keysOfMethod (_, m) = concat <$> mapM keysOf (metBody m)
    keysOf :: CilInstr -> Either String [(Word32, [Word8])]
    keysOf instr = case instr of
      INewObj site -> specKey site
      ICall site -> specKey site
      ICallVirt site -> specKey site
      IVolatile inner -> keysOf inner
      ITail inner -> keysOf inner
      _ -> Right []
    specKey :: CallSite -> Either String [(Word32, [Word8])]
    specKey site
      | null (csGenericArgs site) = Right []
      | otherwise = case ctrAssembly (csType site) of
          Nothing -> Right []
          Just _ -> do
            row <- maybe (Left "CilDllWriter: unlinked typeref") Right
              (Map.lookup (csType site) typeRefRow)
            parent <- encodeMemberRefParent (MRPTypeRef row)
            sig <- encodeMethodRefSig resolver (csHasThis site)
              (fromIntegral (length (csGenericArgs site)))
              (csReturn site) (csParams site)
            mrefRow <- maybe
              (Left "CilDllWriter: unlinked methodspec parent") Right
              (Map.lookup (parent, csMethod site, sig) memberRow)
            argBlobs <- mapM (encodeTypeSig resolver) (csGenericArgs site)
            -- ECMA-335 II.23.2.15: a MethodSpec instantiation blob is
            -- @GENERICINST@ (0x0A), the argument count, then the types.
            -- Fused single-pass splice (See Note [B3 CLR Emit Perf]):
            -- no @(++)@ chain over per-argument blobs.
            countBytes <- encodeSigCount
              (fromIntegral (length (csGenericArgs site)))
            let inst = concatBlobsB7
                  ([[0x0A], countBytes] ++ argBlobs) []
            Right [(tokMemberRef mrefRow, inst)]

-- ------------------------------------------------- table emission

-- | A 2-byte table/coded index (all our tables stay small).
coded16 :: Word32 -> Either String [Word8]
coded16 v = do
  check (v <= 0xFFFF) "table index overflow"
  Right (u16 v)

-- | TypeDef flags: Public/Sealed/Abstract (class semantics = 0).
typeDefFlags :: CilTypeDef -> Word32
typeDefFlags td =
  (if tdPublic td then 0x00000001 else 0x00000000)
    .|. (if tdSealed td then 0x00000100 else 0x00000000)
    .|. (if tdAbstract td then 0x00000080 else 0x00000000)

-- | Field flags: visibility, Static, InitOnly.
fieldFlags :: CilField -> Word32
fieldFlags f =
  (if fldPublic f then 0x0006 else 0x0001)
    .|. (if fldStatic f then 0x0010 else 0x0000)
    .|. (if fldInitOnly f then 0x0020 else 0x0000)

-- | Method flags: visibility, HideBySig, Static, Virtual/NewSlot,
-- SpecialName/RTSpecialName for @.ctor@/@.cctor@.
--
-- A virtual method named @Finalize@ clears @NewSlot@: ECMA-335 only
-- treats it as the @System.Object.Finalize@ override (and the GC
-- only calls it as a finalizer) when it reuses the base slot. Every
-- other virtual method keeps @NewSlot@.
methodFlags :: CilMethod -> Word32
methodFlags m =
  (if metPublic m then 0x0006 else 0x0001)
    .|. 0x0080
    .|. (if metStatic m then 0x0010 else 0x0000)
    .|. (if metVirtual m then 0x0040 .|. (if metName m == "Finalize" then 0x0000 else 0x0100) else 0x0000)
    .|. (if metName m == ".ctor" || metName m == ".cctor"
      then 0x0800 .|. 0x1000 else 0x0000)

-- | Look up an interned @#Strings@ offset (total: interned above).
heapStr :: HeapB -> String -> Either String Word32
heapStr hb s = maybe (Left "CilDllWriter: missing string") Right
  (Map.lookup s (hbStrMap hb))

-- | Look up an interned @#Blob@ offset (total: interned above).
heapBlob :: HeapB -> [Word8] -> Either String Word32
heapBlob hb b = maybe (Left "CilDllWriter: missing blob") Right
  (Map.lookup b (hbBlobMap hb))

-- | Emit all metadata tables. @rvas@ runs parallel to
-- 'moAllMethods'. Returns the @#~@ stream bytes, sizing simple and
-- coded table indices to 2 or 4 bytes per ECMA-335 II.24.2.6.
-- | Table emission under the policy (AssemblyRef version cells
-- follow the policy).
emitTables
  :: ClrHostFfiPolicy
  -> CilAssembly
  -> Model
  -> [Word32]
  -> Either String BS.ByteString
emitTables policy asm model rvas = do
  let hb = moHeap model
      asmName = caName asm
      fldStarts = starts (moAllFields model) (moTypeDefs model)
      methStarts = starts (moAllMethods model) (moTypeDefs model)
      paramCounts = [length (metParams (snd pr)) | pr <- moAllMethods model]
      paramStarts = scanStarts 1 paramCounts
      nModule = 1 :: Int
      nTypeRef = length (moExternals model)
      nTypeDef = 1 + length (moTypeDefs model)
      nField = length (moAllFields model)
      nMethodDef = length (moAllMethods model)
      nParam = sum paramCounts
      nMemberRef = length (moMemberKeys model)
      nCustomAttr = length (moCustomAttrs model)
      nStandAlone = length (moStandAloneBlobs model)
      nTypeSpec = length (moTypeSpecBlobs model)
      nAssembly = 1 :: Int
      nAssemblyRef = length (moAsmRefNames model)
      nMethodSpec = length (moMethodSpecKeys model)
      nModuleRef = length (moModuleRefs model)
      nImplMap = length [m | (_, m) <- moAllMethods model, isPInvoke m]
      rowsOf :: Word8 -> Int
      rowsOf t = case t of
        0 -> nModule
        1 -> nTypeRef
        2 -> nTypeDef
        4 -> nField
        6 -> nMethodDef
        8 -> nParam
        10 -> nMemberRef
        12 -> nCustomAttr
        17 -> nStandAlone
        26 -> nModuleRef
        27 -> nTypeSpec
        28 -> nImplMap
        32 -> nAssembly
        35 -> nAssemblyRef
        43 -> nMethodSpec
        _ -> 0
      ridW :: Word8 -> Int
      ridW t = if rowsOf t < 65536 then 2 else 4
      codedW :: Int -> [Word8] -> Int
      codedW tagBits ts =
        let mx = strictMaxRows (map rowsOf ts)
        in if mx * ((1 :: Int) `shiftL` tagBits) < 65536 then 2 else 4
      -- Total strict maximum row count with a 0 floor (INV-QUAL-004:
      -- no partial 'maximum'): identical to @maximum (0 : rows)@ on
      -- every input; the accumulator is forced at each step so no
      -- thunks accumulate (See Note [B3 CLR Emit Perf]).
      strictMaxRows :: [Int] -> Int
      strictMaxRows = go 0
        where
          go acc [] = acc
          go acc (x : xs) =
            let acc2 = if x > acc then x else acc
             in acc2 `seq` go acc2 xs
      wTypeDefOrRef = codedW 2 [2, 1, 27]
      wResScope = codedW 2 [0, 3, 35, 1]
      wMemRefParent = codedW 3 [2, 1, 3, 6, 27]
      wMethodDefOrRef = codedW 1 [6, 10]
      wHasCustomAttr = codedW 5
        [6, 4, 1, 2, 8, 9, 10, 0, 14, 23, 20, 17, 26, 27, 32, 33, 39, 40, 38, 41, 43]
      wCustomAttrType = codedW 3 [6, 10]
      wMemberForwarded = codedW 1 [4, 6]
      wImportScope = ridW 26
      wFieldRid = ridW 4
      wMethodRid = ridW 6
      wParamRid = ridW 8
      asmRefRow = Map.fromList (zip (moAsmRefNames model) [1 ..])
      moduleRefRow = Map.fromList (zip (moModuleRefs model) [1 ..])
      encW :: Int -> Word32 -> Either String [Word8]
      encW 2 v = coded16 v
      encW _ v = Right (u32 v)
  strModule <- heapStr hb "<Module>"
  check (length (moAllMethods model) == length rvas) "internal error"
  check (length (moAllMethods model) == length (moMethodSigBlobs model))
    "internal error"
  check (length (moAllFields model) == length (moFieldSigBlobs model))
    "internal error"
  -- Note [Deterministic TypeDef/MethodDef Alignment]
  -- FieldList/MethodList/ParamList starts are 1-based prefix sums over
  -- members grouped in TypeDef declaration order (see 'starts' and
  -- 'scanStarts'): every start must lie in @[1, rows+1]@ (the sentinel
  -- one past the last row, used by the trailing TypeDef) and the
  -- sequence must be non-decreasing, so a grouping drift fails closed
  -- here instead of emitting misaligned TypeDef/MethodDef rows that
  -- 'PeCliVerifier' would reject downstream.
  let checkStarts :: String -> Int -> [Int] -> Either String ()
      checkStarts what hi ss = do
        mapM_ (\s -> check (1 <= s && s <= hi + 1)
          (what ++ " start out of range")) ss
        check (mono ss) (what ++ " starts not monotone")
        where
          mono [] = True
          mono [_] = True
          mono (a : b : rest) = a <= b && mono (b : rest)
  checkStarts "FieldList" nField fldStarts
  checkStarts "MethodList" nMethodDef methStarts
  checkStarts "ParamList" nParam paramStarts
  typedefRows <- mapM (typedefRowBytes encW wTypeDefOrRef wFieldRid wMethodRid)
    (zip3 (moTypeDefs model) fldStarts methStarts)
  modExt <- encW wTypeDefOrRef 0
  modFl <- encW wFieldRid 1
  modMl <- encW wMethodRid 1
  let moduleRowBytes =
        u32 0 ++ u32 strModule ++ u32 0 ++ modExt ++ modFl ++ modMl
  typerefRows <- mapM (typerefRowBytes encW wResScope asmRefRow)
    (moExternals model)
  fieldRows <- mapM fieldRowBytes (zip (moAllFields model)
    (moFieldSigBlobs model))
  methodRows <- mapM (methodRowBytes encW wParamRid)
    (zip3 (moAllMethods model) (moMethodSigBlobs model)
      (zip rvas paramStarts))
  paramRows <- mapM paramRowBytes (moAllMethods model)
  memberRows <- mapM (memberRowBytes encW wMemRefParent) (moMemberKeys model)
  customRows <- mapM (customAttrRowBytes encW wHasCustomAttr wCustomAttrType)
    (moCustomAttrs model)
  saRows <- mapM (heapBlob hb) (moStandAloneBlobs model)
  tsRows <- mapM (heapBlob hb) (moTypeSpecBlobs model)
  pktIdxs <- mapM (heapBlob hb) (moPktBlobs model)
  asmNameIdx <- heapStr hb asmName
  asmRefRows <- mapM asmRefRowBytes (zip (moAsmRefNames model) pktIdxs)
  moduleRows <- mapM moduleRefRowBytes (moModuleRefs model)
  let pinvokeMethods = sortBy
        (comparing pinvokeSortKey)
        [(td, m) | (td, m) <- moAllMethods model, isPInvoke m]
      -- Deterministic ImplMap row order (see Note [Static PInvoke
      -- Foreign Calls] in "JstgToCil"): by (module, entry), then by
      -- MethodDef row as tiebreak for aliases of one import.
      pinvokeSortKey (td, m) = case metPInvoke m of
        Just pinv -> (piModule pinv, piEntry pinv,
          Map.findWithDefault 0 (methodKey td m) (moMethodRow model))
        Nothing -> ("", "", 0)
  implRows <- mapM (implMapRowBytes encW wMemberForwarded wImportScope
    moduleRefRow (moMethodRow model)) pinvokeMethods
  msRows <- mapM (methodSpecRowBytes encW wMethodDefOrRef) (moMethodSpecKeys model)
  let tables =
        [ (tModule, [u16 0 ++ u32 strModule ++ u32 1 ++ u32 0 ++ u32 0])
        , (tTypeRef, typerefRows)
        , (tTypeDef, moduleRowBytes : typedefRows)
        , (tField, fieldRows)
        , (tMethodDef, methodRows)
        , (tParam, concat paramRows)
        , (tMemberRef, memberRows)
        , (tCustomAttr, customRows)
        , (tStandAloneSig, map u32 saRows)
        , (tModuleRef, moduleRows)
        , (tTypeSpec, map u32 tsRows)
        , (tImplMap, implRows)
        , (tAssembly, [assemblyRowBytes asmNameIdx])
        , (tAssemblyRef, asmRefRows)
        , (tMethodSpec, msRows)
        ]
      present = [(n, rows) | (n, rows) <- tables, not (null rows)]
  mapM_ (checkCount . length . snd) present
  let valid = goMask (0 :: Word64) present
      -- Total strict mask loop replacing the former 'Data.List.foldl''
      -- site; identical bitmask on every input.
      goMask :: Word64 -> [(Word32, a)] -> Word64
      goMask mask [] = mask
      goMask mask ((n, _) : rest) =
        let mask' = mask .|. bit (fromIntegral n)
        in mask' `seq` goMask mask' rest
      sorted = (bit (fromIntegral tCustomAttr)
        .|. (if null implRows then 0 else bit (fromIntegral tImplMap))) :: Word64
      counts = concatMap (\(_, rows) -> u32 (fromIntegral (length rows)))
        present
      hdr = BS.pack (u32 0 ++ [0x02, 0x00] ++ [0x07] ++ [0x00]
        ++ u64 valid ++ u64 sorted ++ counts)
      rowChunks = [BS.pack r | (_, rows) <- present, r <- rows]
  Right (BS.concat (hdr : rowChunks))
  where
    checkCount :: Int -> Either String ()
    checkCount c = check (c <= 0x00FFFFFF) "table too large"
    starts :: [(CilTypeDef, b)] -> [CilTypeDef] -> [Int]
    starts members typedefs =
      let byTd = Map.fromListWith (+)
            [(typeFullName td', 1 :: Int) | (td', _) <- members]
      in scanStarts 1
          [Map.findWithDefault 0 (typeFullName td) byTd | td <- typedefs]
    typedefRowBytes
      :: (Int -> Word32 -> Either String [Word8]) -> Int -> Int -> Int
      -> (CilTypeDef, Int, Int) -> Either String [Word8]
    typedefRowBytes encW wTdr wFl wMl (td, fl0, ml0) = do
      let hb = moHeap model
      extCoded <- encodeTypeDefOrRef
        (if ctrAssembly (tdExtends td) == Nothing
          then case Map.lookup
            (ctrNamespace (tdExtends td), ctrName (tdExtends td))
            (moTypedefRow model) of
              Just row -> TDORTypeDef row
              Nothing -> TDORTypeDef 0
          else case Map.lookup (tdExtends td) (moTypeRefRow model) of
            Just row -> TDORTypeRef row
            Nothing -> TDORTypeDef 0)
      nameIdx <- heapStr hb (tdName td)
      nsIdx <- heapStr hb (tdNamespace td)
      fl <- encW wFl (fromIntegral fl0)
      ml <- encW wMl (fromIntegral ml0)
      ext <- encW wTdr extCoded
      Right (u32 (typeDefFlags td) ++ u32 nameIdx ++ u32 nsIdx
        ++ ext ++ fl ++ ml)
    typerefRowBytes
      :: (Int -> Word32 -> Either String [Word8])
      -> Int
      -> Map.Map String Word32
      -> CilTypeRef
      -> Either String [Word8]
    typerefRowBytes encW wRs asmRow ref = do
      let hb = moHeap model
      nameIdx <- heapStr hb (ctrName ref)
      nsIdx <- heapStr hb (ctrNamespace ref)
      rs <- case ctrAssembly ref of
        Just extAsm -> case Map.lookup extAsm asmRow of
          Just row -> encodeResolutionScope (RSAssemblyRef row) >>= encW wRs
          Nothing -> Left "CilDllWriter: unlinked assemblyref"
        Nothing -> Left "CilDllWriter: local typeref in typeref table"
      Right (rs ++ u32 nameIdx ++ u32 nsIdx)
    fieldRowBytes
      :: ((CilTypeDef, CilField), [Word8]) -> Either String [Word8]
    fieldRowBytes ((_, f), sig) = do
      let hb = moHeap model
      nameIdx <- heapStr hb (fldName f)
      sigIdx <- heapBlob hb sig
      Right (u16 (fieldFlags f) ++ u32 nameIdx ++ u32 sigIdx)
    methodRowBytes
      :: (Int -> Word32 -> Either String [Word8]) -> Int
      -> ((CilTypeDef, CilMethod), [Word8], (Word32, Int))
      -> Either String [Word8]
    methodRowBytes encW wPl ((td, m), sig, (rva, pl0)) = do
      let hb = moHeap model
          (implFlags, extraFlags) = case metPInvoke m of
            Nothing
              | isRuntimeManaged td m -> (0x0003, 0)
              | otherwise -> (0, 0)
            Just _ -> (0x0080, 0x2000)
      nameIdx <- heapStr hb (metName m)
      sigIdx <- heapBlob hb sig
      pl <- encW wPl (fromIntegral pl0)
      Right (u32 rva ++ u16 implFlags ++ u16 (methodFlags m .|. extraFlags)
        ++ u32 nameIdx ++ u32 sigIdx ++ pl)
    paramRowBytes :: (CilTypeDef, CilMethod) -> Either String [[Word8]]
    paramRowBytes (_, m) =
      mapM paramRow (zip [(1 :: Int) ..] (metParams m))
    paramRow :: (Int, (String, CilType)) -> Either String [Word8]
    paramRow (seqNo, (pname, _)) = do
      let hb = moHeap model
      nameIdx <- if null pname then Right 0 else heapStr hb pname
      sq <- coded16 (fromIntegral seqNo)
      Right (u16 0 ++ sq ++ u32 nameIdx)
    memberRowBytes
      :: (Int -> Word32 -> Either String [Word8]) -> Int
      -> (Word32, String, [Word8]) -> Either String [Word8]
    memberRowBytes encW wMrp (parent, name, sig) = do
      let hb = moHeap model
      nameIdx <- heapStr hb name
      sigIdx <- heapBlob hb sig
      pc <- encW wMrp parent
      Right (pc ++ u32 nameIdx ++ u32 sigIdx)
    customAttrRowBytes
      :: (Int -> Word32 -> Either String [Word8]) -> Int -> Int
      -> (Word32, Word32, [Word8]) -> Either String [Word8]
    customAttrRowBytes encW wHca wCat (parentCoded, typeCoded, blob) = do
      let hb = moHeap model
      parent <- encW wHca parentCoded
      typ <- encW wCat typeCoded
      valIdx <- heapBlob hb blob
      Right (parent ++ typ ++ u32 valIdx)
    moduleRefRowBytes :: String -> Either String [Word8]
    moduleRefRowBytes name = do
      nameIdx <- heapStr (moHeap model) name
      Right (u32 nameIdx)
    implMapRowBytes
      :: (Int -> Word32 -> Either String [Word8])
      -> Int
      -> Int
      -> Map.Map String Word32
      -> Map.Map (String, String, String) Word32
      -> (CilTypeDef, CilMethod)
      -> Either String [Word8]
    implMapRowBytes encW wMf wIs modRow methRow (td, m) =
      case metPInvoke m of
        Nothing -> Left "CilDllWriter: non-pinvoke method in ImplMap"
        Just pinv -> do
          let hb = moHeap model
          methRid <- maybe (Left "CilDllWriter: unlinked pinvoke method")
            Right (Map.lookup (methodKey td m) methRow)
          modRid <- maybe (Left "CilDllWriter: unlinked moduleref") Right
            (Map.lookup (piModule pinv) modRow)
          entryIdx <- heapStr hb (piEntry pinv)
          -- ECMA-335 II.22.20 & II.24.2.6: MappingFlags (u16),
          -- MemberForwarded (Field=0, MethodDef=1), ImportName (#Strings),
          -- ImportScope (simple RID into ModuleRef table 0x1A).
          mf <- encW wMf ((methRid `shiftL` 1) .|. 1)
          scope <- encW wIs modRid
          Right (u16 (piFlags pinv) ++ mf ++ u32 entryIdx ++ scope)
    methodSpecRowBytes
      :: (Int -> Word32 -> Either String [Word8]) -> Int
      -> (Word32, [Word8]) -> Either String [Word8]
    methodSpecRowBytes encW wMdr (mrefTok, inst) = do
      let hb = moHeap model
          methCoded = ((mrefTok .&. 0x00FFFFFF) `shiftL` 1) .|. 1
      mc <- encW wMdr methCoded
      instIdx <- heapBlob hb inst
      Right (mc ++ u32 instIdx)
    assemblyRowBytes :: Word32 -> [Word8]
    assemblyRowBytes nameIdx =
      u32 0x00008003
        ++ u16 (verMajor ver) ++ u16 (verMinor ver)
        ++ u16 (verBuild ver) ++ u16 (verRevision ver)
        ++ u32 0 ++ u32 0 ++ u32 nameIdx ++ u32 0
      where
        ver = caVersion asm
    asmRefRowBytes :: (String, Word32) -> Either String [Word8]
    asmRefRowBytes (name, pktIdx) = do
      nameIdx <- heapStr (moHeap model) name
      let (maj, mn, bld, rev) = extAssemblyVersionWith policy name
      Right (u16 maj ++ u16 mn ++ u16 bld ++ u16 rev ++ u32 0
        ++ u32 pktIdx ++ u32 nameIdx ++ u32 0 ++ u32 0)

-- ---------------------------------------------- metadata root and heaps

-- | Content-hashed @#GUID@: two FNV-1a hashes over the assembly name
-- bytes (deterministic stand-in for a generated GUID).
contentGuid :: String -> [Word8]
contentGuid name = u64 h1 ++ u64 h2
  where
    bs = encodeUtf8 name
    h1 = fnv1a64 bs
    h2 = fnv1a64 (0xFE : bs)

-- | Pad a stream name: NUL-terminated, 4-byte aligned.
paddedName :: String -> [Word8]
paddedName s =
  let bs = spliceBytesB7 (encodeUtf8 s) [] [0x00]
      pad = (4 - length bs `mod` 4) `mod` 4
  in bs ++ replicate pad 0x00

-- | Assemble the metadata root (BSJB): header, stream headers, and
-- 4-aligned stream data. Offsets are relative to the root start.
emitMetadataRoot
  :: BS.ByteString -> BS.ByteString -> [Word8] -> BS.ByteString -> BS.ByteString
  -> BS.ByteString
emitMetadataRoot tilde strs guidList blob us =
  BS.concat ([BS.pack header, BS.pack streamHeaders] ++ streamData)
  where
    guid = BS.pack guidList
    verBytes = spliceBytesB7 (encodeUtf8 metadataVersionString) [] [0x00]
    verPad = (4 - length verBytes `mod` 4) `mod` 4
    verPadded = verBytes ++ replicate verPad 0x00
    streams =
      [ ("#~", tilde)
      , ("#Strings", strs)
      , ("#US", us)
      , ("#GUID", guid)
      , ("#Blob", blob)
      ]
    headerSize = 16 + length verPadded + 4
    headersSize =
      sum [8 + length (paddedName name) | (name, _) <- streams]
    offsets = scanStarts (headerSize + headersSize)
      (map (alignStream . BS.length . snd) streams)
    alignStream :: Int -> Int
    alignStream n = n + (4 - n `mod` 4) `mod` 4
    header = u32 0x424A5342 ++ u16 1 ++ u16 1 ++ u32 0
      ++ u32 (fromIntegral (length verPadded)) ++ verPadded
      ++ u16 0 ++ u16 (fromIntegral (length streams))
    streamHeaders = concat
      [ u32 (fromIntegral off) ++ u32 (fromIntegral (BS.length bytes))
        ++ paddedName name
      | ((name, bytes), off) <- zip streams offsets
      ]
    streamData = concatMap (padStream . snd) streams
    padStream :: BS.ByteString -> [BS.ByteString]
    padStream bs = [bs, BS.replicate ((4 - BS.length bs `mod` 4) `mod` 4) 0x00]

-- ------------------------------------------------------------- PE image

-- | Option-list directory entry: RVA/size pairs, only #5 (reloc) and
-- #14 (CLI header) are populated.
dataDirs :: Word32 -> Word32 -> [[Word8]]
dataDirs relocRVA textRVA =
  [ if i == 5 then u32 relocRVA ++ u32 12
    else if i == 14 then u32 textRVA ++ u32 72
    else u32 0 ++ u32 0
  | i <- [(0 :: Int) .. 15] ]

-- | AnyCPU data directories: every directory is zero except #14, the
-- CLI header. CoreCLR needs no @mscoree.dll@ import table or
-- @.reloc@ section for an @ILONLY@ image.
dataDirsAnyCpu :: Word32 -> [[Word8]]
dataDirsAnyCpu textRVA =
  [ if i == 14 then u32 textRVA ++ u32 72
    else u32 0 ++ u32 0
  | i <- [(0 :: Int) .. 15] ]

-- | PE flavor selected by the public entry points.
data PeFlavor = Pe64 | PeAnyCpu
  deriving (Eq, Show)

-- | Section header (40 bytes).
sectionHeader
  :: String -> Word32 -> Word32 -> Word32 -> Word32 -> Word32 -> [Word8]
sectionHeader name vsize vaddr rawsize rawptr chars =
  take 8 (encodeUtf8 name ++ repeat 0x00)
    ++ u32 vsize ++ u32 vaddr ++ u32 rawsize ++ u32 rawptr
    ++ u32 0 ++ u32 0 ++ u16 0 ++ u16 0 ++ u32 chars

-- | Assemble the full PE file in the requested flavor. @textPad@
-- already contains the method bodies plus alignment padding up to
-- @metaOff@.
emitPE
  :: PeFlavor
  -> [Word8]
  -> BS.ByteString
  -> BS.ByteString
  -> Word32
  -> BS.ByteString
emitPE Pe64 = emitPE64
emitPE PeAnyCpu = emitPE32

-- | Assemble the full PE32+ file (x64, two sections).
emitPE64 :: [Word8] -> BS.ByteString -> BS.ByteString -> Word32 -> BS.ByteString
emitPE64 cliBytes textPad metaBytes metaOff =
  BS.concat
    [ BS.pack headersPadded
    , BS.pack cliBytes
    , textPad
    , metaBytes
    , BS.replicate (fromIntegral rawText - textContentLen) 0x00
    , BS.pack relocRaw
    ]
  where
    textContentLen = length cliBytes + BS.length textPad + BS.length metaBytes
    textVSize = metaOff + fromIntegral (BS.length metaBytes)
    rawText = alignUp (fromIntegral textContentLen) peFileAlignment
    relocContent =
      u32 peTextRVA ++ u32 12 ++ u16 0 ++ u16 0
    relocRVA = alignUp (peTextRVA + textVSize) peSectionAlignment
    sizeOfImage = alignUp (relocRVA + 12) peSectionAlignment
    rawRelocPtr = peFileAlignment + rawText
    dos = [0x4D, 0x5A] ++ replicate 58 0x00 ++ u32 0x80
      ++ replicate 64 0x00
    peSig = [0x50, 0x45, 0x00, 0x00]
    coff = u16 0x8664 ++ u16 2 ++ u32 peTimeDateStamp
      ++ u32 0 ++ u32 0 ++ u16 0xF0 ++ u16 0x2022
    opt = u16 0x020B ++ [14, 0]
      ++ u32 rawText ++ u32 peFileAlignment ++ u32 0 ++ u32 0
      ++ u32 peTextRVA ++ u64 peImageBase
      ++ u32 peSectionAlignment ++ u32 peFileAlignment
      ++ u16 6 ++ u16 0 ++ u16 0 ++ u16 0 ++ u16 6 ++ u16 0
      ++ u32 0 ++ u32 sizeOfImage ++ u32 peFileAlignment ++ u32 0
      ++ u16 3 ++ u16 0x8160
      ++ u64 0x100000 ++ u64 0x1000 ++ u64 0x100000 ++ u64 0x1000
      ++ u32 0 ++ u32 16
      ++ concat (dataDirs relocRVA peTextRVA)
    textSec = sectionHeader ".text" textVSize peTextRVA rawText
      peFileAlignment 0x60000020
    relocSec = sectionHeader ".reloc" 12 relocRVA peFileAlignment
      rawRelocPtr 0x42000040
    headers = dos ++ peSig ++ coff ++ opt ++ textSec ++ relocSec
    headersPadded = headers
      ++ replicate (fromIntegral peFileAlignment - length headers) 0x00
    relocRaw = relocContent
      ++ replicate (fromIntegral peFileAlignment - length relocContent) 0x00

-- | Assemble the full AnyCPU PE32 file: @Machine 0x014c@,
-- @Magic 0x010b@, a single @.text@ section at @vaddr 0x2000@, data
-- directory 14 = CLI header and every other directory zero.
emitPE32 :: [Word8] -> BS.ByteString -> BS.ByteString -> Word32 -> BS.ByteString
emitPE32 cliBytes textPad metaBytes metaOff =
  BS.concat
    [ BS.pack headersPadded
    , BS.pack cliBytes
    , textPad
    , metaBytes
    , BS.replicate (fromIntegral rawText - textContentLen) 0x00
    ]
  where
    textContentLen = length cliBytes + BS.length textPad + BS.length metaBytes
    textVSize = metaOff + fromIntegral (BS.length metaBytes)
    rawText = alignUp (fromIntegral textContentLen) peFileAlignment
    sizeOfImage = alignUp (peTextRVA + textVSize) peSectionAlignment
    dos = [0x4D, 0x5A] ++ replicate 58 0x00 ++ u32 0x80
      ++ replicate 64 0x00
    peSig = [0x50, 0x45, 0x00, 0x00]
    coff = u16 0x014C ++ u16 1 ++ u32 peTimeDateStamp
      ++ u32 0 ++ u32 0 ++ u16 0xE0 ++ u16 0x2022
    opt = u16 0x010B ++ [14, 0]
      ++ u32 rawText ++ u32 0 ++ u32 0 ++ u32 0
      ++ u32 peTextRVA ++ u32 peTextRVA ++ u32 peImageBase32
      ++ u32 peSectionAlignment ++ u32 peFileAlignment
      ++ u16 6 ++ u16 0 ++ u16 0 ++ u16 0 ++ u16 6 ++ u16 0
      ++ u32 0 ++ u32 sizeOfImage ++ u32 peFileAlignment ++ u32 0
      ++ u16 3 ++ u16 0x8160
      ++ u32 0x100000 ++ u32 0x1000 ++ u32 0x100000 ++ u32 0x1000
      ++ u32 0 ++ u32 16
      ++ concat (dataDirsAnyCpu peTextRVA)
    textSec = sectionHeader ".text" textVSize peTextRVA rawText
      peFileAlignment 0x60000020
    headers = dos ++ peSig ++ coff ++ opt ++ textSec
    headersPadded = headers
      ++ replicate (fromIntegral peFileAlignment - length headers) 0x00

-- ---------------------------------------------------------- public API

-- | Encode a .NET assembly as a PE32+/CIL @.dll@ image. See the module
-- header for the format contract. Malformed inputs refuse with 'Left'.
writeDll :: CilAssembly -> Either String BS.ByteString
writeDll = writeDllWith Pe64

-- | Encode a .NET assembly as an AnyCPU PE32/CIL @.dll@ image (the
-- @emitAnyCpuNet10PE@ shape): identical CLI header, metadata, and CIL
-- payload to 'writeDll', wrapped for CoreCLR on x64 and ARM64 hosts.
writeDllAnyCpu :: CilAssembly -> Either String BS.ByteString
writeDllAnyCpu = writeDllWith PeAnyCpu

-- | Opt-in AnyCPU encoder for managed host-VM FFI (ADR 0032 §3): each
-- named external assembly is admitted as a .NET 10 shared-framework
-- reference (version @10.0.0.0@, token @b03f5f7f11d50a3a@) in addition
-- to the locked Day-1 set. Anything else is still refused fail-closed.
writeDllAnyCpuWithExts :: [String] -> CilAssembly -> Either String BS.ByteString
writeDllAnyCpuWithExts exts asm = writeDllWithPolicy PeAnyCpu policy asm
  where
    policy = ClrHostFfiPolicy (map dotnet10FrameworkAssembly exts)

-- | Encode a .NET assembly in the requested PE flavor. Unmanaged-leaf
-- (@P/Invoke@) methods and runtime-provided delegate methods
-- ('isRuntimeManaged', ECMA-335 II.14.6) emit no body and take RVA 0.
writeDllWith :: PeFlavor -> CilAssembly -> Either String BS.ByteString
writeDllWith flavor asm = writeDllWithPolicy flavor defaultClrHostFfiPolicy asm

-- | Policy-parameterized assembly encoder: external references outside
-- the Day-1 set are admitted only when explicitly authorized by the
-- policy (ADR 0032 §3). The default policy reproduces 'writeDllWith'
-- byte-for-byte.
writeDllWithPolicy
  :: PeFlavor -> ClrHostFfiPolicy -> CilAssembly -> Either String BS.ByteString
writeDllWithPolicy flavor policy asm =
  writeDllWithPolicyEh flavor policy [] asm

-- | Encode with binary EH clauses (see Note [Binary EH Clauses]):
-- each @(namespace, type, method)@ key must name a managed method
-- exactly once; catch types join the modelled references so their
-- tokens resolve. Unknown or duplicate keys refuse closed.
writeDllWithEh
  :: PeFlavor -> [((String, String, String), [EhRegion])]
  -> CilAssembly -> Either String BS.ByteString
writeDllWithEh flavor ehMap asm =
  writeDllWithPolicyEh flavor defaultClrHostFfiPolicy ehMap asm

-- | AnyCPU flavour of 'writeDllWithEh'.
writeDllAnyCpuWithEh
  :: [((String, String, String), [EhRegion])]
  -> CilAssembly -> Either String BS.ByteString
writeDllAnyCpuWithEh = writeDllWithEh PeAnyCpu

-- | Policy-parameterized EH-aware encoder (the engine behind
-- 'writeDllWithPolicy', which passes no regions).
writeDllWithPolicyEh
  :: PeFlavor -> ClrHostFfiPolicy
  -> [((String, String, String), [EhRegion])]
  -> CilAssembly -> Either String BS.ByteString
writeDllWithPolicyEh flavor policy ehMap asm = do
  typeMap <- checkAssembly policy asm
  (refs0, specTypes) <- collectRefs policy asm typeMap
  let catchRefs = [ehCatchType r | (_, rs) <- ehMap, r <- rs]
      localSet = Map.keysSet typeMap
  check (all (\(r :: CilTypeRef) -> case ctrAssembly r of
      Nothing -> Set.member (ctrNamespace r, ctrName r) localSet
      Just _ -> supportedExt policy r) catchRefs)
    "EH catch type reference unsupported or undefined"
  let refs = dedup (refs0 ++ catchRefs
        ++ [titleAttrFor policy (refs0 ++ catchRefs)])
  check (length (dedup (map fst ehMap)) == length ehMap)
    "duplicate EH region method key"
  model <- buildModel policy asm typeMap refs specTypes
  check (all (\(k, _) -> any (\(td, m) -> methodKey td m == k)
        (moAllMethods model)) ehMap)
    "EH region key names no method in assembly"
  let lk = moLink model
      hb = moHeap model
      managed =
        [ (td, m)
        | (td, m) <- moAllMethods model
        , not (isPInvoke m)
        , not (isRuntimeManaged td m)
        ]
      regionsFor td m =
        [rs | (k, rs) <- ehMap, k == methodKey td m]
  bodies <- mapM (\(td, m) -> encodeBodyFull lk m
    (concat (regionsFor td m))) managed
  headers <- mapM (bodyHeader lk) (zip managed bodies)
  let placed = layoutBodies headers
      rvaMap = Map.fromList
        [(methodKey td m, peTextRVA + off)
        | ((td, m), (off, _)) <- zip managed placed]
      rvas = [Map.findWithDefault 0 (methodKey td m) rvaMap
             | (td, m) <- moAllMethods model]
  tildeBytes <- emitTables policy asm model rvas
  let strs = materialize (hbStrNext hb) (stringEntries hb)
      us = materialize (hbUSNext hb) (usEntries hb)
      guid = contentGuid (caName asm)
      blob = materialize (hbBlobNext hb) (blobEntries hb)
      meta = emitMetadataRoot tildeBytes strs guid blob us
      metaOff = alignUp (fromIntegral (bodyEnd placed)) 4
      metaRVA = peTextRVA + metaOff
      cliBytes = emitCLI metaRVA (fromIntegral (BS.length meta))
        (moMethodRow model) (caEntryPoint asm)
      textPad = BS.concat
        (padBodies cliSize placed
          ++ [BS.replicate (fromIntegral metaOff - bodyEnd placed) 0x00])
  entryCheck (moMethodRow model) (caEntryPoint asm)
  Right (emitPE flavor cliBytes textPad meta metaOff)
  where
    cliSize :: Int
    cliSize = 72
    bodyEnd :: [(Word32, BS.ByteString)] -> Int
    bodyEnd [] = cliSize
    -- Total: the final placed body end ('cliSize' when empty), reached
    -- through the reversed spine instead of partial 'last'.
    bodyEnd pds = case reverse pds of
      ((off, bytes) : _) -> fromIntegral off + BS.length bytes
      [] -> cliSize
    padBodies :: Int -> [(Word32, BS.ByteString)] -> [BS.ByteString]
    padBodies _ [] = []
    padBodies pos ((off, bytes) : rest) =
      BS.replicate (fromIntegral off - pos) 0x00
        : bytes
        : padBodies (fromIntegral off + BS.length bytes) rest
    layoutBodies :: [([Word8], BS.ByteString)] -> [(Word32, BS.ByteString)]
    layoutBodies = go (fromIntegral cliSize)
      where
        go :: Word32 -> [([Word8], BS.ByteString)] -> [(Word32, BS.ByteString)]
        go _ [] = []
        go off ((hdr, code) : rest) =
          let bytes = BS.append (BS.pack hdr) code
              next = alignUp (off + fromIntegral (BS.length bytes)) 4
          in bytes `seq` ((off, bytes) : go next rest)
    bodyHeader
      :: Link -> ((CilTypeDef, CilMethod)
        , (BS.ByteString, Int, [EhResolved], Set.Set Int))
      -> Either String ([Word8], BS.ByteString)
    bodyHeader l ((_, m), (code, peak, clauses, _leaves)) = do
      let codeLen = BS.length code
      check (peak <= 0xFFFF) "maxstack overflow"
      check (codeLen <= 0x3FFFFFFF) "method body too large"
      tok <- localTokOf l m
      let tiny = null clauses && null (metLocals m)
            && codeLen < 64 && peak <= 8
      if tiny
        then Right ([0x02 .|. fromIntegral (codeLen `shiftL` 2)], code)
        else if null clauses
          then Right (u16 (0x3003 .|. (if metInitLocals m then 0x0010 else 0))
            ++ u16 (fromIntegral peak)
            ++ u32 (fromIntegral codeLen) ++ u32 tok, code)
          else do
            ehBytes <- encodeEhSection l clauses
            let padLen = (4 - codeLen `mod` 4) `mod` 4
                hdr = u16 (0x3003 .|. 0x8
                    .|. (if metInitLocals m then 0x0010 else 0))
                  ++ u16 (fromIntegral peak)
                  ++ u32 (fromIntegral codeLen) ++ u32 tok
            Right (hdr, BS.append code
              (BS.pack (replicate padLen 0x00 ++ ehBytes)))
    localTokOf :: Link -> CilMethod -> Either String Word32
    localTokOf l m
      | null (metLocals m) = Right 0
      | otherwise = do
          blob <- encodeLocalVarSig (mkResolver l) (metLocals m)
          row <- maybe (Left "CilDllWriter: unlinked standalonesig") Right
            (Map.lookup blob (lkStandAloneRow l))
          Right (tokStandAloneSig row)
    entryCheck
      :: Map.Map (String, String, String) Word32
      -> Maybe CilEntryPoint -> Either String ()
    entryCheck methodRow entry = case entry of
      Nothing -> Right ()
      Just ep -> case Map.lookup
        (epNamespace ep, epType ep, epMethod ep) methodRow of
          Just _ -> Right ()
          Nothing -> Left "CilDllWriter: unlinked entry point"

-- | CLI header (@COR20@, ECMA-335 II.25.3): runtime version 2.5,
-- ILONLY, optional entry-point token.
emitCLI :: Word32 -> Word32 -> Map.Map (String, String, String) Word32
  -> Maybe CilEntryPoint -> [Word8]
emitCLI metaRVA metaSize methodRow entry =
  u32 72 ++ u16 2 ++ u16 5 ++ u32 metaRVA ++ u32 metaSize
    ++ u32 cliFlagsILOnly ++ u32 entryTok ++ replicate 48 0x00
  where
    entryTok :: Word32
    entryTok = case entry of
      Nothing -> 0
      Just ep -> case Map.lookup
        (epNamespace ep, epType ep, epMethod ep) methodRow of
          Just row -> tokMethodDef row
          Nothing -> 0

-- | @<name>.runtimeconfig.json@ text pinning .NET 10 with
-- @rollForward: LatestMajor@. The assembly name selects the file
-- name; the content is runtime-fixed.
writeRuntimeConfig :: String -> String
writeRuntimeConfig _asmName =
  "{\n"
    ++ "  \"runtimeOptions\": {\n"
    ++ "    \"tfm\": \"net10.0\",\n"
    ++ "    \"framework\": {\n"
    ++ "      \"name\": \"Microsoft.NETCore.App\",\n"
    ++ "      \"version\": \"10.0.0\"\n"
    ++ "    },\n"
    ++ "    \"rollForward\": \"LatestMajor\"\n"
    ++ "  }\n"
    ++ "}\n"
